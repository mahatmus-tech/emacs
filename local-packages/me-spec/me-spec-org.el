;;; me-spec-org.el --- Org tasks linked to OpenSpec changes -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (org "9.6"))
;; Keywords: outlines, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The third part of the me-spec package: it ties Org to the OpenSpec store.
;;
;; - An `openspec:' link.  "openspec:CHANGE" asks for one of the change's
;;   files and shows it rendered; "openspec:CHANGE#ID" shows one item, such
;;   as a decision or task, like `me/spec-lookup'.  An archived change is
;;   found by its bare name.  `C-c C-l' completes the change name.
;; - The OPENSPEC property of a task heading lists the changes the task
;;   delivers, separated by spaces.  `me/spec-org-link-change' adds one;
;;   `me/spec-org-open-change' opens it, on the heading or on its agenda line.
;; - `me/spec-org-linked' groups the agenda headings by the changes they
;;   name; the cockpit lists them under each change, and RET goes there.
;; - `me/spec-org-deliveries' turns them into deliveries: each change with
;;   open linked tasks, its task progress and its nearest deadline.  The
;;   cockpit shows them first, nearest deadline on top.
;; - `me/spec-org-agenda-annotate', on `org-agenda-finalize-hook', ends the
;;   agenda line of a linked task with "[spec DONE/TOTAL]" per change.
;; - `me/spec-org-propose' starts a change from a task: it types a one-line
;;   "/openspec-propose" with the task's title and place into a Claude
;;   session the user picks, without submitting it.

;;; Code:

(require 'me-spec)
(require 'me-spec-agents)
(require 'org)

(declare-function org-agenda-with-point-at-orig-entry "org-agenda"
                  (string &rest body))

(defconst me/spec-org-property "OPENSPEC"
  "Property of an Org heading that lists the OpenSpec changes of the task.")

(defcustom me/spec-org-task-file nil ;> where `me/spec-org-create-task' adds a task; the host config points it at its inbox
  "Org file that receives the tasks `me/spec-org-create-task' creates.
When nil, `org-default-notes-file' is used."
  :type '(choice (const :tag "org-default-notes-file" nil) file)
  :group 'org)

(defcustom me/spec-org-task-keyword "INBOX" ;> keyword of a created task: the inbox's own, so it goes through the usual triage
  "TODO keyword of the headings `me/spec-org-create-task' creates."
  :type 'string
  :group 'org)

(defun me/spec-org--change-dir (change)
  "Return the directory of CHANGE in the store, or nil.
An active change is preferred; otherwise the archived directory whose
name is the date prefix followed by CHANGE."
  (let* ((store (me/spec--store))
         (active (expand-file-name (concat "changes/" change) store))
         (archive (expand-file-name "changes/archive" store)))
    (cond ((and (not (string-empty-p change))
                (not (equal change "archive"))
                (file-directory-p active))
           active)
          ((file-directory-p archive)
           (let ((name (seq-find
                        (lambda (name)
                          (string-match-p
                           (concat "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}-"
                                   (regexp-quote change) "\\'")
                           name))
                        (reverse (me/spec--subdirs archive)))))
             (and name (expand-file-name name archive)))))))

(defun me/spec-org--open (change &optional id)
  "Show item ID of CHANGE, or, without ID, a file of CHANGE chosen by the user.
Signal a `user-error' when the change or the item does not exist."
  (let ((dir (or (me/spec-org--change-dir change)
                 (user-error "Não há change %s no OpenSpec" change))))
    (if id
        (let* ((owner (file-relative-name
                       dir (expand-file-name "changes" (me/spec--store))))
               (item (seq-find (lambda (item) (equal (plist-get item :id) id))
                               (me/spec--items (list :changes (list owner))))))
          (unless item
            (user-error "Não há item %s em %s" id change))
          (me/spec--show-item (plist-put (copy-sequence item) :owner change)))
      (let ((files (me/spec--artifact-files dir 'change)))
        (unless files
          (user-error "%s não tem artefatos" change))
        (let ((rel (me/spec--read-ordered
                    (format "Arquivo de %s: " change)
                    (mapcar (lambda (file) (cons file file)) files))))
          (me/spec--show-file (format "%s/%s" change rel)
                              (expand-file-name rel dir)))))))

(defun me/spec-org--follow (path _arg)
  "Follow the `openspec:' link PATH, either CHANGE or CHANGE#ID."
  (let ((parts (split-string path "#")))
    (me/spec-org--open (car parts) (cadr parts))))

(defun me/spec-org--read-change (prompt)
  "Read the name of an active change with PROMPT.
The changes of the current worktree and branch come first."
  (let* ((context (me/spec--context))
         (scope (me/spec--scope (car context) (cdr context)))
         (owners (seq-filter (lambda (entry) (eq (plist-get entry :kind) 'change))
                             (me/spec--artifact-owners scope))))
    (unless owners
      (user-error "Nenhuma change ativa no OpenSpec"))
    (me/spec--read-ordered prompt
                           (mapcar (lambda (entry)
                                     (cons (plist-get entry :name)
                                           (plist-get entry :name)))
                                   owners))))

(defun me/spec-org--complete (&optional _arg)
  "Return an `openspec:' link to a change read from the user."
  (concat "openspec:" (me/spec-org--read-change "Change do OpenSpec: ")))

(org-link-set-parameters "openspec"
                         :follow #'me/spec-org--follow
                         :complete #'me/spec-org--complete)

(defmacro me/spec-org--at-entry (&rest body)
  "Run BODY on the Org heading at point, or on the entry of the agenda line."
  (declare (indent 0) (debug t))
  `(if (derived-mode-p 'org-agenda-mode)
       (org-agenda-with-point-at-orig-entry nil ,@body)
     (save-excursion
       (org-back-to-heading t)
       ,@body)))

;;;###autoload
(defun me/spec-org-link-change ()
  "Add an OpenSpec change to the OPENSPEC property of the task at point.
Works on an Org heading and on an agenda line."
  (interactive)
  (let ((change (me/spec-org--read-change "Ligar a task à change: ")))
    (me/spec-org--at-entry
      (org-entry-add-to-multivalued-property nil me/spec-org-property change))
    (message "Ligada à %s" change)))

;;;###autoload
(defun me/spec-org-open-change ()
  "Open the OpenSpec change of the task at point.
With several changes in its OPENSPEC property, ask which.  Works on an Org
heading and on an agenda line."
  (interactive)
  (let ((changes (me/spec-org--at-entry
                   (org-entry-get-multivalued-property nil me/spec-org-property))))
    (unless changes
      (user-error "Esta task não tem a propriedade %s" me/spec-org-property))
    (me/spec-org--open
     (if (cdr changes)
         (me/spec--read-ordered "Change: "
                                (mapcar (lambda (c) (cons c c)) changes))
       (car changes)))))

(defun me/spec-org-linked ()
  "Return the agenda headings that name OpenSpec changes, grouped by change.
The result is ((CHANGE (TITLE . MARKER)...)...).  TITLE is the heading
with its keyword.  The headings keep their file
order.  An agenda file that cannot be read gives no heading."
  (let (result)
    (dolist (file (ignore-errors (org-agenda-files t)))
      (ignore-errors
        (with-current-buffer (find-file-noselect file)
          (org-with-wide-buffer
           (goto-char (point-min))
           (let ((re (org-re-property me/spec-org-property)))
             (while (re-search-forward re nil t)
               (save-excursion
                 (org-back-to-heading t)
                 (let ((title (substring-no-properties ;. org-indent and fontification props would leak into the cockpit
                               (org-get-heading t t t t)))
                       (keyword (org-get-todo-state))
                       (marker (point-marker)))
                   (dolist (change (org-entry-get-multivalued-property
                                    nil me/spec-org-property))
                     (push (cons (if keyword (concat keyword " " title) title)
                                 marker)
                           (alist-get change result nil nil #'equal)))))))))))
    (mapcar (lambda (entry) (cons (car entry) (nreverse (cdr entry))))
            (nreverse result))))

(defun me/spec-org--progress (change)
  "Return (DONE . TOTAL) checkbox tasks of CHANGE, or nil when it does not exist.
Both tasks.md and tasks.done.md are counted."
  (when-let* ((dir (me/spec-org--change-dir change)))
    (let ((done 0) (total 0))
      (dolist (name '("tasks.done.md" "tasks.md"))
        (let ((file (expand-file-name name dir)))
          (when (file-readable-p file)
            (dolist (item (me/spec--parse-tasks file change))
              (setq total (1+ total))
              (when (string-prefix-p "[x]" (plist-get item :title))
                (setq done (1+ done)))))))
      (cons done total))))

(defun me/spec-org--due (marker)
  "Return the deadline of the heading at MARKER, else its scheduled time, or nil."
  (with-current-buffer (marker-buffer marker)
    (org-with-wide-buffer
     (goto-char marker)
     (or (org-get-deadline-time (point)) (org-get-scheduled-time (point))))))

(defun me/spec-org--open-p (marker)
  "Return non-nil when the heading at MARKER is not in a done state."
  (with-current-buffer (marker-buffer marker)
    (org-with-wide-buffer
     (goto-char marker)
     (not (org-entry-is-done-p)))))

(defun me/spec-org-deliveries (&optional shown-p)
  "Return the deliveries: changes with open linked Org tasks, nearest first.
Each is a plist (:change NAME :progress (DONE . TOTAL) :due TIME :tasks
TASKS), TASKS being plists (:title TITLE :marker MARKER :due TIME) of
the open linked headings, nearest due first.  A task's due time is its
deadline, else its scheduled time; :due of a change is the nearest one,
nil when no task has a date.  Changes without a date come last, by name.
With SHOWN-P, a function of a heading's marker, only the headings it
accepts count."
  (let ((before (lambda (a b)
                  (cond ((and a b) (time-less-p a b))
                        (a t)))))
    (sort
     (delq nil
           (mapcar
            (lambda (entry)
              (let ((tasks
                     (sort (delq nil
                                 (mapcar (lambda (task)
                                           (when (and (me/spec-org--open-p (cdr task))
                                                      (or (null shown-p)
                                                          (funcall shown-p (cdr task))))
                                             (list :title (car task)
                                                   :marker (cdr task)
                                                   :due (me/spec-org--due (cdr task)))))
                                         (cdr entry)))
                           (lambda (a b) (funcall before (plist-get a :due)
                                                  (plist-get b :due))))))
                (when tasks
                  (list :change (car entry)
                        :progress (me/spec-org--progress (car entry))
                        :due (plist-get (car tasks) :due)
                        :tasks tasks))))
            (me/spec-org-linked)))
     (lambda (a b)
       (let ((da (plist-get a :due)) (db (plist-get b :due)))
         (if (or da db)
             (funcall before da db)
           (string< (plist-get a :change) (plist-get b :change))))))))

(defun me/spec-org-agenda-annotate ()
  "End each agenda line of a linked task with the progress of its changes.
The text is \"[spec DONE/TOTAL]\", one count per change of the OPENSPEC
property; the change names are in its help-echo.  Meant for
`org-agenda-finalize-hook'.  Progress is read once per change per call."
  (let ((cache (make-hash-table :test 'equal))
        (inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((marker (get-text-property (point) 'org-hd-marker))
                    ((buffer-live-p (marker-buffer marker)))
                    (changes (with-current-buffer (marker-buffer marker)
                               (org-with-wide-buffer
                                (goto-char marker)
                                (org-entry-get-multivalued-property
                                 nil me/spec-org-property))))
                    (counts (delq nil
                                  (mapcar
                                   (lambda (change)
                                     (when-let* ((p (with-memoization
                                                        (gethash change cache)
                                                      (me/spec-org--progress change))))
                                       (format "%d/%d" (car p) (cdr p))))
                                   changes))))
          (end-of-line)
          (insert (propertize (format "  [spec %s]" (string-join counts " "))
                              'face 'shadow
                              'help-echo (string-join changes " "))))
        (forward-line 1)))))

;;;###autoload
(defun me/spec-org-create-task (change)
  "Add an Org task for CHANGE to `me/spec-org-task-file', linked to it.
The heading is \"KEYWORD CHANGE\" with the CREATED and OPENSPEC
properties, appended to the file, which is then saved.  When a heading
already names CHANGE, go there instead and add nothing."
  (interactive (list (me/spec-org--read-change "Criar task para a change: ")))
  (if-let* ((existing (cadr (assoc change (me/spec-org-linked)))))
      (progn (me/spec-org-goto (cdr existing))
             (message "%s já tem uma task" change))
    (let ((file (or me/spec-org-task-file org-default-notes-file)))
      (with-current-buffer (find-file-noselect file)
        (org-with-wide-buffer
         (goto-char (point-max))
         (unless (bolp) (insert "\n"))
         (insert (format "\n* %s %s\n:PROPERTIES:\n:CREATED: %s\n:%s: %s\n:END:\n"
                         me/spec-org-task-keyword change
                         (format-time-string (org-time-stamp-format t t))
                         me/spec-org-property change)))
        (save-buffer))
      (message "Task de %s criada em %s" change (abbreviate-file-name file)))))

;;;###autoload
(defun me/spec-org-propose ()
  "Start an OpenSpec change from the task at point in a Claude session.
Type \"/openspec-propose TITLE (task Org: FILE:LINE; ...)\" into the
session the user picks among the open ones, those that need the user
first, and show it; nothing is submitted.  The text is one line, since a
newline would submit it in a terminal.  Works on an Org heading and on
an agenda line."
  (interactive)
  (let* ((place (me/spec-org--at-entry
                  (list (substring-no-properties (org-get-heading t t t t))
                        (abbreviate-file-name (or (buffer-file-name (buffer-base-buffer))
                                                  (buffer-name)))
                        (line-number-at-pos))))
         (agent (me/spec-agents--choose "Propor na sessão: ")))
    (me/spec-agents-send
     agent
     (format "/openspec-propose %s (task Org: %s:%d; leia o heading e o arquivo da task antes)"
             (nth 0 place) (nth 1 place) (nth 2 place)))))

(defun me/spec-org-goto (marker)
  "Show the Org heading at MARKER, unfolded."
  (pop-to-buffer (marker-buffer marker))
  (with-current-buffer (marker-buffer marker) ;. the selected window shows it, so its point follows
    (goto-char marker)
    (org-fold-show-context)))

(provide 'me-spec-org)
;;; me-spec-org.el ends here
