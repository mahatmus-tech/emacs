;;; me-spec-cockpit.el --- An overview of the OpenSpec store -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (magit-section "3.3"))
;; Keywords: tools, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The second view of the me-spec package: a read-only buffer that shows
;; where the OpenSpec work stands.  The "Features" section has one entry
;; per feature with its supervisor status (running, or stopped and why),
;; its round, and its open goal items, pending questions and deferred
;; candidates.  The "Changes" section has one entry per active change with
;; its task progress, open tasks and the Org tasks whose OPENSPEC property
;; names it (see me-spec-org.el).  The feature and changes of the
;; current worktree and branch come first and expanded.
;;
;; `RET' on an entry shows its rendered source with the me-spec view.  The
;; package only reads the store; `g' reads it again.

;;; Code:

(require 'me-spec)
(require 'me-spec-org)
(require 'me-spec-agents)
(require 'project)
(require 'magit-section)

;;; Readers

;; Each reader takes the directory of a feature or change and returns plain
;; data, so the buffer code below only formats it.  A file that is missing
;; gives nil, never an error, and a block that does not match is skipped.

(defun me/spec-cockpit--state (feature-dir)
  "Return the state file of FEATURE-DIR as an alist of (KEY . VALUE).
The file holds key=value lines (phase, round, changes, reason); lines
without an equals sign are skipped.  Return nil when the file is missing."
  (let ((file (expand-file-name "state" feature-dir)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let (pairs)
          (while (not (eobp))
            (when (looking-at "\\([^=\n]+\\)=\\(.*\\)$")
              (push (cons (string-trim (match-string-no-properties 1))
                          (string-trim (match-string-no-properties 2)))
                    pairs))
            (forward-line 1))
          (nreverse pairs))))))

(defun me/spec-cockpit--goal (feature-dir)
  "Return (:open ITEMS :deferred ITEMS) read from goal.md of FEATURE-DIR.
An open item is a \"### Gn. title\" block whose first \"- Status:\" line
says open; a deferred item is a \"- DFn. text\" line, its title cut at
\". Source:\".  A deferred line is kept only while it waits for the
user: its Status is candidate or propose drafted, or it has no Status.
Each item is a plist (:id ID :title TITLE).  A missing file gives nil
for both."
  (let ((file (expand-file-name "goal.md" feature-dir))
        open deferred)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (me/spec--search-outside-fence "^### \\(G[0-9]+\\)\\. \\(.*\\)$")
          (let* ((id (match-string-no-properties 1))
                 (title (string-trim (match-string-no-properties 2)))
                 (block-end (save-excursion
                              (end-of-line)
                              (if (me/spec--search-outside-fence "^###? ")
                                  (match-beginning 0)
                                (point-max)))))
            (when (save-excursion
                    (and (re-search-forward "^- Status: *\\(\\S-+\\)" block-end t)
                         (equal (match-string-no-properties 1) "open")))
              (push (list :id id :title title) open))))
        (goto-char (point-min))
        (while (me/spec--search-outside-fence "^- \\(DF[0-9]+\\)\\. \\(.*\\)$")
          (let* ((id (match-string-no-properties 1))
                 (text (string-trim (match-string-no-properties 2)))
                 (cut (string-match "\\. Source:" text))
                 (status (and (string-match "Status: *\\(.*\\)\\'" text)
                              (match-string 1 text))))
            (when (or (null status)
                      (string-prefix-p "candidate" status)
                      (string-prefix-p "propose drafted" status))
              (push (list :id id :title (if cut (substring text 0 cut) text))
                    deferred))))))
    (list :open (nreverse open) :deferred (nreverse deferred))))

(defun me/spec-cockpit--pending (feature-dir feature)
  "Return the question items of FEATURE that wait for the user.
They are read from decisions.md in FEATURE-DIR.  A question waits when
its block has the line \"- Answer: pending\", or when the supervisor or
Claude decided it and the user has not reviewed it (\"- Answer: decided
by ..., pending the user's review\"); such an item carries :review t.
Each item is a plist as described in the \"Parsing\" section of
`me-spec'.  A missing file gives nil."
  (let ((file (expand-file-name "decisions.md" feature-dir)))
    (when (file-readable-p file)
      (delq nil
            (mapcar
             (lambda (item)
               (when (eq (plist-get item :kind) 'question)
                 (let ((text (me/spec--item-markdown item)))
                   (cond ((string-match-p "^- Answer: pending" text) item)
                         ((string-match-p ;. the supervisor, or Claude in a session, decided it
                           "^- Answer: decided by .*pending the user's review"
                           text)
                          (append item (list :review t)))))))
             (me/spec--parse-decisions file feature))))))

(defun me/spec-cockpit--tasks (change-dir change)
  "Return (:done N :total N :open ITEMS) for CHANGE, read from CHANGE-DIR.
The counts cover the checkbox tasks of tasks.md and tasks.done.md.  The
open items are the unchecked tasks of tasks.md, in file order, as
plists described in the \"Parsing\" section of `me-spec'."
  (let ((done 0) (total 0) open)
    (dolist (name '("tasks.done.md" "tasks.md"))
      (let ((file (expand-file-name name change-dir)))
        (when (file-readable-p file)
          (dolist (item (me/spec--parse-tasks file change))
            (setq total (1+ total))
            (if (string-prefix-p "[x]" (plist-get item :title))
                (setq done (1+ done))
              (when (equal name "tasks.md")
                (push item open)))))))
    (list :done done :total total :open (nreverse open))))

(defun me/spec-cockpit--parse-units (text)
  "Return the feature names of the supervisor units listed in TEXT.
TEXT is the output of `systemctl --user list-units' with --plain and
--no-legend: the first field of each line is a unit name, and the
units named opsx-supervise-NAME.service give NAME."
  (let (names)
    (dolist (line (split-string text "\n" t))
      (let ((unit (car (split-string line "[ \t]+" t))))
        (when (and unit
                   (string-match "\\`opsx-supervise-\\(.+\\)\\.service\\'" unit))
          (push (match-string 1 unit) names))))
    (nreverse names)))

(defun me/spec-cockpit--running ()
  "Return the names of the features whose supervisor unit is active.
Ask systemd once, from the home directory: the cockpit buffer inherits
the `default-directory' of the buffer it was opened from, which may be
a worktree removed since, and a process cannot start in a missing
directory.  Return nil when that fails, for instance with no systemctl
or no user session bus."
  (condition-case nil
      (let ((default-directory (expand-file-name "~/")))
        (me/spec-cockpit--parse-units
         (mapconcat #'identity
                    (process-lines "systemctl" "--user" "list-units"
                                   "--type=service" "--state=active" "--plain"
                                   "--no-legend" "opsx-supervise-*")
                    "\n")))
    (error nil)))

(defun me/spec-cockpit--status (state running-p)
  "Return the status text of a feature from its STATE alist and RUNNING-P.
That is \"running\" when RUNNING-P, else \"stopped: REASON\" when the
phase is stop (REASON is ? when empty), else \"phase PHASE\", else
\"no state\"."
  (let ((phase (cdr (assoc "phase" state)))
        (reason (cdr (assoc "reason" state))))
    (cond (running-p "running")
          ((equal phase "stop")
           (concat "stopped: " (if (member reason '(nil "")) "?" reason)))
          ((and phase (not (string-empty-p phase)))
           (concat "phase " phase))
          (t "no state"))))

;;; Buffer

(defconst me/spec-cockpit-buffer-name "*OpenSpec Cockpit*"
  "Name of the cockpit buffer.")

(defvar me/spec-cockpit-sprint-days 14 ;> length of the sprint window `s' opens when given no number
  "Days ahead that `me/spec-cockpit-sprint' shows when called without a number.")

(defvar-local me/spec-cockpit--sprint-end nil
  "Time up to which Deliveries are shown, or nil to show them all.
Set by `me/spec-cockpit-sprint'; kept across `g'.")

(defvar-local me/spec-cockpit--scope nil
  "Scope of the buffer the cockpit was opened from.
It is the plist `me/spec--scope' returns; every refresh uses it to put
the current worktree's feature and changes first.")

(defun me/spec-cockpit--order (first all)
  "Return the names in ALL with those of FIRST that are in ALL put first.
The order inside each group is kept."
  (append (seq-filter (lambda (name) (member name all)) first)
          (seq-remove (lambda (name) (member name first)) all)))

(defun me/spec-cockpit--insert-feature (name dir running hide)
  "Insert the section of feature NAME, whose directory is DIR.
RUNNING is the list of the features whose supervisor unit is active.
The section starts collapsed when HIDE is non-nil."
  (let* ((state (me/spec-cockpit--state dir))
         (goal (me/spec-cockpit--goal dir))
         (pending (me/spec-cockpit--pending dir name))
         (status (me/spec-cockpit--status state (member name running)))
         (round (cdr (assoc "round" state))))
    (magit-insert-section (feature name hide)
      (magit-insert-heading
        (concat "  " (propertize name 'face 'bold)
                "  " (propertize status 'face
                                 (cond ((equal status "running") 'success)
                                       ((string-prefix-p "stopped" status) 'warning)
                                       (t 'shadow)))
                (format "  round %s  G:%d Q:%d"
                        (if (member round '(nil "")) "-" round)
                        (length (plist-get goal :open))
                        (length pending))))
      (dolist (item (plist-get goal :open))
        (magit-insert-section (goal (cons name (plist-get item :id)))
          (insert (format "    %s  %s\n"
                          (plist-get item :id) (plist-get item :title)))))
      (dolist (item pending)
        (magit-insert-section (question item)
          (insert (format "    %s  %s" (plist-get item :id) (plist-get item :title))
                  (if (plist-get item :review) ;. decided by the supervisor, not yet reviewed by the user
                      (propertize "  (review)" 'face 'warning)
                    "")
                  "\n")))
      (dolist (item (plist-get goal :deferred))
        (magit-insert-section (deferred (cons name (plist-get item :id)))
          (insert (propertize (format "    %s  %s\n"
                                      (plist-get item :id)
                                      (plist-get item :title))
                              'face 'shadow)))))))

(defun me/spec-cockpit--insert-change (name dir hide &optional org-tasks)
  "Insert the section of change NAME, whose directory is DIR.
The section starts collapsed when HIDE is non-nil.  ORG-TASKS is the
list of (TITLE . MARKER) of the Org headings linked to the change."
  (let ((tasks (me/spec-cockpit--tasks dir name)))
    (magit-insert-section (change name hide)
      (magit-insert-heading
        (format "  %s  %d/%d tasks" (propertize name 'face 'bold)
                (plist-get tasks :done) (plist-get tasks :total)))
      (dolist (item (plist-get tasks :open))
        (magit-insert-section (task item)
          (insert (format "    %s  %s\n" (plist-get item :id)
                          (string-remove-prefix "[ ] "
                                                (plist-get item :title))))))
      (dolist (task org-tasks)
        (magit-insert-section (orgtask (cdr task))
          (insert (propertize "    org  " 'face 'shadow) (car task) "\n"))))))

(defun me/spec-cockpit--insert-delivery (delivery)
  "Insert the section of DELIVERY, a plist from `me/spec-org-deliveries'.
The heading shows the change, its task progress and its nearest due
date, in the warning face when that date has passed; the body lists the
open linked Org tasks with their dates."
  (let* ((progress (plist-get delivery :progress))
         (due (plist-get delivery :due))
         (late (and due (time-less-p due (current-time)))))
    (magit-insert-section (delivery (plist-get delivery :change))
      (magit-insert-heading
        (format "  %s  %s  %s" (propertize (plist-get delivery :change) 'face 'bold)
                (if progress (format "%d/%d tasks" (car progress) (cdr progress))
                  "no tasks")
                (if due
                    (propertize (format-time-string "due %F" due)
                                'face (if late 'warning 'shadow))
                  (propertize "no date" 'face 'shadow))))
      (dolist (task (plist-get delivery :tasks))
        (magit-insert-section (orgtask (plist-get task :marker))
          (insert "    " (plist-get task :title)
                  (if-let* ((d (plist-get task :due)))
                      (propertize (format-time-string "  %F" d) 'face 'shadow)
                    "")
                  "\n"))))))

(defun me/spec-cockpit--insert (store scope running)
  "Insert the cockpit of the OpenSpec STORE in the current buffer.
SCOPE is the plist `me/spec--scope' returns and RUNNING the list of the
features whose supervisor unit is active.  The features and changes of
SCOPE come first and expanded, the others follow collapsed; when SCOPE
matched nothing every entry is collapsed."
  (let* ((features-dir (expand-file-name "features" store))
         (changes-dir (expand-file-name "changes" store))
         (matched (plist-get scope :matched))
         (hot-features (and matched (plist-get scope :features)))
         (hot-changes (and matched (plist-get scope :changes)))
         (features (me/spec-cockpit--order
                    hot-features
                    (seq-remove (lambda (name) (string-prefix-p "_" name))
                                (me/spec--subdirs features-dir))))
         (changes (me/spec-cockpit--order
                   hot-changes
                   (seq-remove (lambda (name) (equal name "archive"))
                               (me/spec--subdirs changes-dir))))
         (linked (me/spec-org-linked)))
    (magit-insert-section (cockpit)
      (insert (propertize "OpenSpec cockpit" 'face 'bold) "\n"
              (propertize
               (format "%s  %s  RET open · g refresh · s sprint · t task · a apply · w worktree · TAB fold · q quit\n"
                       store (format-time-string "%H:%M"))
               'face 'shadow)
              "\n")
      (when-let* ((agents (me/spec-agents)))
        (magit-insert-section (agents nil nil)
          (magit-insert-heading "Agents")
          (dolist (agent agents)
            (let ((state (plist-get agent :state)))
              (magit-insert-section (agent (plist-get agent :buffer))
                (insert "  " (propertize (plist-get agent :name) 'face 'bold) "  "
                        (propertize (symbol-name state) 'face
                                    (pcase state ('waiting 'warning) ('finished 'success)
                                           (_ 'shadow)))
                        "  " (abbreviate-file-name (plist-get agent :dir)) "\n")))))
        (insert "\n"))
      (when-let* ((all (me/spec-org-deliveries))
                  (deliveries
                   (or (seq-filter (lambda (delivery)
                                     (or (null me/spec-cockpit--sprint-end)
                                         (and (plist-get delivery :due)
                                              (not (time-less-p me/spec-cockpit--sprint-end
                                                                (plist-get delivery :due))))))
                                   all)
                       (and me/spec-cockpit--sprint-end :empty))))
        (when (eq deliveries :empty) (setq deliveries nil))
        (magit-insert-section (deliveries nil nil)
          (magit-insert-heading
            (if me/spec-cockpit--sprint-end
                (concat "Deliveries until "
                        (format-time-string "%F" me/spec-cockpit--sprint-end)
                        (propertize "  (s: all)" 'face 'shadow))
              "Deliveries"))
          (dolist (delivery deliveries)
            (me/spec-cockpit--insert-delivery delivery))
          (unless deliveries ;. an empty window keeps its heading, so s still shows how to leave it
            (insert (propertize "    nothing due in this window\n" 'face 'shadow))))
        (insert "\n"))
      (magit-insert-section (features nil nil)
        (magit-insert-heading "Features")
        (dolist (name features)
          (me/spec-cockpit--insert-feature
           name (expand-file-name name features-dir) running
           (not (member name hot-features)))))
      (insert "\n")
      (magit-insert-section (changes nil nil)
        (magit-insert-heading "Changes")
        (dolist (name changes)
          (me/spec-cockpit--insert-change
           name (expand-file-name name changes-dir)
           (not (member name hot-changes))
           (cdr (assoc name linked))))))))

(defun me/spec-cockpit-refresh ()
  "Read the OpenSpec store again and redraw the cockpit.
Folded sections stay folded and point stays on its line number.  Outside
the cockpit buffer signal a `user-error' and leave the buffer alone."
  (interactive)
  (unless (derived-mode-p 'me/spec-cockpit-mode)
    (user-error "Not in the OpenSpec cockpit"))
  (let ((inhibit-read-only t)
        (line (line-number-at-pos)))
    (erase-buffer)
    (me/spec-cockpit--insert (me/spec--store) me/spec-cockpit--scope
                             (me/spec-cockpit--running))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun me/spec-cockpit-visit ()
  "Show the rendered source of the entry at point.
A question or a task opens its own block; a feature, goal item or
deferred line opens the feature's goal.md; a change or a delivery opens
its tasks.md;
an Org task goes to its heading; an agent switches to its buffer.
When that file does not exist (a feature with only a state file, a change
whose tasks all moved to tasks.done.md) signal a `user-error'."
  (interactive)
  (let* ((section (magit-current-section))
         (type (and section (oref section type)))
         (value (and section (oref section value)))
         (store (me/spec--store)))
    (pcase type
      ((or 'question 'task)
       (me/spec--show-item value))
      ('orgtask
       (me/spec-org-goto value))
      ('agent
       (pop-to-buffer value))
      ((or 'feature 'goal 'deferred)
       (let* ((name (if (consp value) (car value) value))
              (file (expand-file-name (format "features/%s/goal.md" name)
                                      store)))
         (unless (file-readable-p file)
           (user-error "No goal.md for %s" name))
         (me/spec--show-file (format "%s/goal.md" name) file)))
      ((or 'change 'delivery)
       (let ((file (expand-file-name "tasks.md"
                                     (or (me/spec-org--change-dir value)
                                         (expand-file-name value store)))))
         (unless (file-readable-p file)
           (user-error "No tasks.md for %s" value))
         (me/spec--show-file (format "%s/tasks.md" value) file)))
      (_ (user-error "Nothing to open here")))))

(defun me/spec-cockpit-sprint (&optional days)
  "Show only the Deliveries due within DAYS from today, or all of them again.
With a numeric prefix argument, DAYS is that number.  Without one, a
window of `me/spec-cockpit-sprint-days' is opened, or, when a window is
already set, it is cleared.  A delivery without a date is left out of
the window."
  (interactive "P")
  (setq me/spec-cockpit--sprint-end
        (cond (days (time-add nil (days-to-time (prefix-numeric-value days))))
              (me/spec-cockpit--sprint-end nil)
              (t (time-add nil (days-to-time me/spec-cockpit-sprint-days)))))
  (me/spec-cockpit-refresh))

(defun me/spec-cockpit-create-task ()
  "Create the Org task of the change or delivery at point, then redraw.
See `me/spec-org-create-task'; a change that already has a task shows
it instead.  Elsewhere signal a `user-error'."
  (interactive)
  (let* ((section (magit-current-section))
         (type (and section (oref section type))))
    (unless (memq type '(change delivery))
      (user-error "Not on a change"))
    (me/spec-org-create-task (oref section value))
    (when (derived-mode-p 'me/spec-cockpit-mode)
      (me/spec-cockpit-refresh))))

(defvar me/spec-cockpit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'me/spec-cockpit-visit)
    (define-key map "g" #'me/spec-cockpit-refresh)
    (define-key map "s" #'me/spec-cockpit-sprint)
    (define-key map "t" #'me/spec-cockpit-create-task)
    (define-key map "a" #'me/spec-cockpit-apply)
    (define-key map "w" #'me/spec-cockpit-worktree)
    (define-key map "q" #'quit-window)
    map)
  "Keymap of `me/spec-cockpit-mode'.")

(defun me/spec-cockpit-apply ()
  "Type /openspec-apply-change for the change or task at point into a session.
On a task, the text names that task alone.  The session is read with
`me/spec-agents--choose'; nothing is submitted."
  (interactive)
  (let* ((section (magit-current-section))
         (task (and (eq (oref section type) 'task) (oref section value)))
         (change-section (if task (oref section parent) section))
         (change (and (memq (oref change-section type) '(change delivery))
                      (oref change-section value))))
    (unless change
      (user-error "Not on a change or one of its tasks"))
    (me/spec-agents-send
     (me/spec-agents--choose "Apply in session: ")
     (if task
         (format "/openspec-apply-change %s (só a task %s: %s)" change
                 (plist-get task :id)
                 (string-remove-prefix "[ ] " (plist-get task :title)))
       (format "/openspec-apply-change %s" change)))))

(declare-function project-prompt-project-dir "project" (&optional prompt))
(declare-function project-remember-project "project" (pr &optional no-write))
(declare-function tabspaces-switch-or-create-workspace "tabspaces" (&optional workspace))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(declare-function claude-code-ide "claude-code-ide" ())

(defun me/spec-cockpit--change-at-point ()
  "Return the name of the change at point: its section, a task or delivery of it."
  (let* ((section (magit-current-section))
         (section (if (eq (oref section type) 'task) (oref section parent) section)))
    (or (and (memq (oref section type) '(change delivery)) (oref section value))
        (user-error "Not on a change or one of its tasks"))))

(defun me/spec-cockpit--open-worktree (dir)
  "Open DIR in a tab named after it, with Magit and a Claude session.
The tab comes from `tabspaces-switch-or-create-workspace', which asks
nothing; `tabspaces-open-or-create-project-and-workspace' would run the
project switch commands, and the first of them prompts for a file."
  (when-let* ((project (project-current nil dir)))
    (project-remember-project project))
  (tabspaces-switch-or-create-workspace
   (file-name-nondirectory (directory-file-name dir)))
  (let ((default-directory dir))
    (magit-status-setup-buffer dir)
    (claude-code-ide)))

(defun me/spec-cockpit-worktree (change repo)
  "Work on CHANGE in its own git worktree of REPO, with a tab and a Claude session.
The worktree is REPO's sibling directory named CHANGE, on branch CHANGE,
made from REPO's current commit (or from the branch when it exists).  An
existing worktree there is reused."
  (interactive (list (me/spec-cockpit--change-at-point)
                     (project-prompt-project-dir)))
  (let* ((repo (file-name-as-directory (expand-file-name repo)))
         (dir (file-name-as-directory
               (expand-file-name change (file-name-directory (directory-file-name repo))))))
    (unless (file-directory-p dir)
      (let* ((default-directory repo)
             (branch-p (zerop (call-process "git" nil nil nil "show-ref" "--verify" "--quiet"
                                            (concat "refs/heads/" change))))
             (args (if branch-p
                       (list "worktree" "add" dir change)
                     (list "worktree" "add" "-b" change dir))))
        (with-temp-buffer
          (unless (zerop (apply #'call-process "git" nil t nil args))
            (user-error "Git worktree add failed: %s" (string-trim (buffer-string)))))))
    (me/spec-cockpit--open-worktree dir)))

(define-derived-mode me/spec-cockpit-mode magit-section-mode "Cockpit"
  "Major mode of the OpenSpec cockpit buffer.
TAB folds the section at point, RET shows its source, g reads the store
again, s limits Deliveries to a sprint window (`me/spec-cockpit-sprint'),
t creates the Org task of the change at point, a types
/openspec-apply-change for the change or task at point into a Claude
session (`me/spec-cockpit-apply'), w opens the change in its own git
worktree, tab and Claude session (`me/spec-cockpit-worktree') and q
quits the window.
The buffer never writes to the store; t writes only the Org task file.")

;;;###autoload
(defun me/spec-cockpit ()
  "Show the OpenSpec cockpit: features with their supervisor runs, and changes.
The features and changes of the current worktree and branch come first
and expanded.  Opening again forgets the folds the user made, so the new
scope's entries start expanded; `g' keeps them.  See `me/spec-cockpit-mode'
for the keys."
  (interactive)
  (me/spec--store)
  (let* ((context (me/spec--context))
         (scope (me/spec--scope (car context) (cdr context)))
         (buffer (get-buffer-create me/spec-cockpit-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'me/spec-cockpit-mode)
        (me/spec-cockpit-mode))
      (setq me/spec-cockpit--scope scope)
      ;; The cache of folded sections wins over the HIDE argument of
      ;; `magit-insert-section', so an old fold would outlive the new scope.
      (setq magit-section-visibility-cache nil))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (me/spec-cockpit-refresh))))

(provide 'me-spec-cockpit)
;;; me-spec-cockpit.el ends here
