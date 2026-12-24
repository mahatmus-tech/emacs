;;; me-panel-task.el --- Change the Org task at point from a panel -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The keys of me-panel that change the Org task at point.  It loads Org,
;; so me-panel only has autoloads for it and the panels open without it.
;;
;; A panel says which tasks are at point with `me/panel-task-function'.
;; Before anything is written the heading is checked against what the
;; panel drew, because a write on the wrong task is worse than a second
;; key press.

;;; Code:

(require 'org)
(require 'org-refile)
(require 'org-clock)
(require 'org-capture)
(require 'seq)
(require 'subr-x)
(require 'me-panel)
(require 'cl-lib)

;;; The task at point

(defun me/panel-task--title (text ref)
  "Return TEXT, a heading or what a panel drew of it, in a form to compare.
That is without the TODO keyword, the links' addresses, the statistics
cookie, extra spaces and the team's ID REF at its start."
  (let* ((text (org-link-display-format (substring-no-properties text)))
         (text (replace-regexp-in-string "\\[[0-9]*\\(?:/[0-9]*\\|%\\)\\]" "" text))
         (text (string-join (split-string text) " ")))
    (when (string-match (concat "\\`" (regexp-opt org-todo-keywords-1) "\\(?: \\|\\'\\)") text)
      (setq text (substring text (match-end 0))))
    (while (and ref (not (string-empty-p ref)) (string-prefix-p ref text)) ;. the daily writes the ID before a heading that may already start with it
      (setq text (replace-regexp-in-string "\\`[ \t:-]+" "" (substring text (length ref)))))
    text))

(defun me/panel-task--choose ()
  "Return the (TITLE . PLACE) at point to act on; ask when there are several."
  (let ((tasks (and me/panel-task-function (funcall me/panel-task-function))))
    (cond
     ((null tasks) (me/panel-task--none))
     ((null (cdr tasks)) (car tasks))
     (t (let (choices)
          (dolist (task tasks)
            (let ((name (car task))
                  (n 1))
              (while (assoc name choices) ;. two tasks of one title stay apart
                (setq name (format "%s <%d>" (car task) (cl-incf n))))
              (push (cons name task) choices)))
          (setq choices (nreverse choices))
          (cdr (assoc (completing-read "Task: " choices nil t) choices)))))))

(defun me/panel-task--none ()
  "Say that there is no Org task at point, and where the key typed went."
  (let ((hint (me/panel--key-hint (key-description (vector last-command-event)))))
    (user-error "Não há task do Org aqui%s" (if hint (concat "; " hint) ""))))

(defun me/panel-task--fresh (buffer)
  "Make BUFFER hold what its file holds, or signal a `user-error'.
A file changed on disk is read again when the buffer has no unsaved
edits; with them, nothing can be written without losing one of the two."
  (with-current-buffer buffer
    (unless (verify-visited-file-modtime buffer)
      (let ((name (file-name-nondirectory buffer-file-name)))
        (cond ((not (file-exists-p buffer-file-name))
               (user-error "O arquivo %s não existe mais" name))
              ((buffer-modified-p)
               (user-error "%s tem edições não salvas e mudou no disco; resolva no arquivo" name))
              (t (revert-buffer t t t)))))))

(defun me/panel-task--resolve (title place)
  "Return a marker on the heading TITLE at PLACE, checked for writing.
PLACE is a marker or a (FILE . POS).  Signal a `user-error' when the
heading is archived, comes from the calendar or is no longer there."
  (let* ((buffer (cond ((markerp place) (marker-buffer place))
                       ((find-buffer-visiting (car place))) ;. `find-file-noselect' asks a question about a file changed on disk
                       (t (find-file-noselect (car place)))))
         (file (cond ((not (markerp place)) (car place))
                     (buffer (buffer-file-name (or (buffer-base-buffer buffer) buffer))))))
    (when (and file (string-suffix-p "_archive" file))
      (user-error "Task arquivada: mude no arquivo, se for preciso"))
    (unless buffer
      (me/panel-task--moved))
    (me/panel-task--fresh (or (buffer-base-buffer buffer) buffer))
    (with-current-buffer buffer
      (org-with-wide-buffer
       (let ((pos (if (markerp place) (marker-position place) (cdr place))))
         (unless (and (<= pos (point-max))
                      (progn (goto-char pos) (bolp))
                      (org-at-heading-p)
                      (let ((ref (org-entry-get nil "TASK_REF")))
                        (equal (me/panel-task--title title ref)
                               (me/panel-task--title (org-get-heading t t t t) ref))))
           (me/panel-task--moved))
         (when (member "ARCHIVE" (org-get-tags))
           (user-error "Task arquivada: mude no arquivo, se for preciso"))
         (when (org-entry-get nil "entry-id") ;. the next synchronization of org-gcal writes over it
           (user-error "Evento do calendário: mude no calendário"))
         (point-marker))))))

(defun me/panel-task--moved ()
  "Draw the panels again and ask for the key once more."
  (me/panel-redraw-all)
  (user-error "A task mudou de lugar; repita a tecla"))

;;; The marked tasks

(defun me/panel-task-toggle-mark ()
  "Mark the task at point, or unmark it; refuse one that cannot be changed."
  (pcase-let* ((task (me/panel-task--choose))
               (`(,title . ,place) task)
               (marked (seq-find (lambda (mark) (me/panel--same-task-p mark task))
                                 me/panel--marks)))
    (if marked
        (setq me/panel--marks (delq marked me/panel--marks))
      (me/panel-task--resolve title place)
      (setq me/panel--marks (append me/panel--marks (list task))))))

(defun me/panel-task--marked ()
  "Return the marked tasks as (TITLE . MARKER), each one checked, or nil.
A mark that cannot be changed signals a `user-error' that names it, so
nothing is asked nor written."
  (mapcar (lambda (mark)
            (condition-case error
                (let ((marker (me/panel-task--resolve (car mark) (cdr mark))))
                  (set-marker-insertion-type marker t) ;. what another task of the batch writes before the heading goes before the marker too
                  (cons (car mark) marker))
              (user-error (user-error "%s: %s" (car mark) (cadr error)))))
          me/panel--marks))

;;; The note

;; Org asks for a note in a window of its own, in a later command.  These
;; are internal names of Org, used here only: a new Org that renames them
;; fails the tests of this file, not the user's files.

(defun me/panel-task--note-prompt ()
  "Return the question for the note Org wants now."
  (pcase org-log-note-purpose
    ('state (format "Nota da mudança de %s para %s: "
                    (or org-log-note-previous-state "sem estado")
                    (or org-log-note-state "sem estado")))
    ('reschedule "Motivo do reagendamento: ")
    ('redeadline "Motivo do novo prazo: ")
    ('delschedule "Motivo de tirar o agendamento: ")
    ('deldeadline "Motivo de tirar o prazo: ")
    (_ "Nota: ")))

(defun me/panel-task--drop-note ()
  "Forget the note Org was going to ask."
  (remove-hook 'post-command-hook 'org-add-log-note)
  (setq org-log-setup nil))

(defvar me/panel-task--note nil
  "The note typed during the current action, kept for its other tasks.")

(defun me/panel-task--store-note ()
  "Ask in one line for the note Org wants, if any, and store it now."
  (when org-log-setup
    (me/panel-task--drop-note)
    (let ((text (if (memq org-log-note-how '(time state)) "" ;. only the log line
                  (or me/panel-task--note
                      (setq me/panel-task--note
                            (read-string (me/panel-task--note-prompt)))))))
      (setq org-log-note-window-configuration (current-window-configuration))
      (move-marker org-log-note-return-to (point))
      (with-current-buffer (generate-new-buffer " *me-panel-note*") ;. Org kills it
        (insert text)
        (org-store-log-note)))))

;;; The clock

(defun me/panel-task--clock (buffers)
  "Return the running clock when it is in one of BUFFERS, to start it again."
  (when (and (org-clock-is-active) (memq (marker-buffer org-clock-marker) buffers))
    (list (marker-buffer org-clock-marker)
          (marker-position org-clock-hd-marker)
          (marker-position org-clock-marker)
          org-clock-start-time)))

(defun me/panel-task--restore-clock (clock)
  "Make CLOCK, of `me/panel-task--clock', run again from its former start."
  (pcase-let ((`(,buffer ,heading ,line ,start) clock))
    (cond
     ((not (org-clock-is-active)) ;. DONE and CANCELED stop it
      (with-current-buffer buffer
        (org-with-wide-buffer
         (goto-char heading)
         (let ((org-clock-in-resume t) ;. takes up the line that is open again
               (org-clock-auto-clock-resolution nil)
               (inhibit-message t))
           (org-clock-in)))))
     ((equal start org-clock-start-time) ;. refile took the markers along
      (move-marker org-clock-marker line buffer)
      (move-marker org-clock-hd-marker heading buffer)))))

;;; The action

(defvar me/panel-task--last nil
  "The last action, for `me/panel-undo': (TITLE GROUP TICKS SAVED CLOCK).
TICKS is an alist (BUFFER . TICK) of the buffers it changed, as it left
them, SAVED the ones it saved and CLOCK the clock it found running.")

(defun me/panel-task--save (buffers)
  "Save BUFFERS, which had no unsaved edits before."
  (dolist (buffer buffers)
    (with-current-buffer buffer
      (when (buffer-modified-p)
        (let ((inhibit-message t))
          (save-buffer))))))

(defun me/panel-task--each (markers function)
  "Call FUNCTION on each task at MARKERS; return (WORDS . CHANGED).
WORDS are what the last call returned and CHANGED how many calls wrote
something.  With several tasks an error names the one it happened at."
  (let ((changed 0) said)
    (dolist (marker markers (cons said changed))
      (let ((name (and (cdr markers) ;. only a batch names it; one task may be a line of any file
                       (org-with-point-at marker
                         (me/panel-task--shown (org-get-heading t t t t) marker))))
            (tick (buffer-chars-modified-tick (marker-buffer marker))))
        (condition-case error
            (org-with-point-at marker
              (setq said (funcall function))
              (me/panel-task--store-note))
          (error (if (cdr markers)
                     (user-error "%s: %s" name (error-message-string error))
                   (signal (car error) (cdr error)))))
        (unless (= tick (buffer-chars-modified-tick (marker-buffer marker)))
          (cl-incf changed))))))

(defun me/panel-task--act (title marker function &optional buffers forget extra)
  "Call FUNCTION on the task TITLE at MARKER, save, draw and say what was done.
FUNCTION returns the words for what it did.  BUFFERS are the other
buffers it may change.  An error or \\`C-g' leaves every buffer as it
was; a buffer that had unsaved edits is changed but not saved.  The
action is kept for `me/panel-undo' unless FORGET is non-nil.

MARKER may be a list, the marked tasks: FUNCTION is called at each one,
TITLE is not used, the marks go when all succeeded and the message says
how many changed, EXTRA more for those moved along with another."
  (let* ((batch (listp marker))
         (markers (if batch marker (list marker)))
         (panel (current-buffer))
         (me/panel-task--note nil)
         (buffers (delete-dups (append (mapcar #'marker-buffer markers)
                                       (copy-sequence buffers))))
         (dirty (seq-filter #'buffer-modified-p buffers))
         (clean (seq-difference buffers dirty))
         (ticks (mapcar #'buffer-chars-modified-tick buffers))
         (clock (me/panel-task--clock buffers))
         (group (mapcan #'prepare-change-group buffers))
         result done)
    (unwind-protect
        (progn
          (activate-change-group group)
          (let ((org-loop-over-headlines-in-active-region nil))
            (setq result (me/panel-task--each markers function)))
          (setq done t))
      (unless done
        (me/panel-task--drop-note)
        (cancel-change-group group)
        (when clock (me/panel-task--restore-clock clock))))
    (accept-change-group group)
    (me/panel-task--save clean)
    (when batch
      (let ((n (+ (cdr result) (or extra 0))))
        (setq title (format "%d task%s" n (if (= n 1) "" "s"))))
      (with-current-buffer panel
        (setq me/panel--marks nil)))
    (unless (or forget
                (equal ticks (mapcar #'buffer-chars-modified-tick buffers))) ;. nothing changed
      (setq me/panel-task--last
            (list title group
                  (mapcar (lambda (buffer) (cons buffer (buffer-chars-modified-tick buffer)))
                          buffers)
                  clean clock)))
    (me/panel-redraw-all)
    (when batch ;. after the redraw: the rows drawn before point to places that are gone
      (with-current-buffer panel
        (when me/panel-marks-function
          (funcall me/panel-marks-function))))
    (message "%s: %s%s" title (car result)
             (if dirty " (não salvo: o arquivo tinha edições suas)" ""))))

(defun me/panel-task--untouched-p (ticks group)
  "Non-nil when nothing happened to the buffers of TICKS since the action.
GROUP is its change group, which needs the undo history still there."
  (and (seq-every-p (pcase-lambda (`(,buffer . ,tick))
                      (and (buffer-live-p buffer)
                           (with-current-buffer buffer
                             (and (= tick (buffer-chars-modified-tick))
                                  (verify-visited-file-modtime)))))
                    ticks)
       (seq-every-p (pcase-lambda (`(,buffer . ,tail))
                      (let ((list (buffer-local-value 'buffer-undo-list buffer)))
                        (while (and (consp list) (not (eq list tail)))
                          (setq list (cdr list)))
                        (eq list tail)))
                    group)))

;;;###autoload
(defun me/panel-undo ()
  "Undo the last action a panel did on a task."
  (interactive)
  (pcase-let ((`(,title ,group ,ticks ,saved ,clock)
               (or me/panel-task--last (user-error "Nada a desfazer"))))
    (unless (me/panel-task--untouched-p ticks group)
      (user-error "O arquivo mudou depois da ação; nada foi desfeito"))
    (cancel-change-group group)
    (when clock (me/panel-task--restore-clock clock))
    (dolist (buffer saved)
      (with-current-buffer buffer
        (set-buffer-modified-p t)))
    (me/panel-task--save saved)
    (setq me/panel-task--last nil)
    (me/panel-redraw-all)
    (message "%s: ação desfeita" title)))

;;; The commands

;; With marks a command acts on all of them: it asks its value once and
;; then gives it to each task.  Without, it asks as Org does.

(defun me/panel-task--run (one several)
  "Act on the marked tasks, or on the task at point, and save.
ONE is called on the task at point.  With marks, SEVERAL is called once
with their (TITLE . MARKER) list, to ask the value, and returns the
function for each task."
  (if me/panel--marks
      (let ((tasks (me/panel-task--marked)))
        (me/panel-task--act nil (mapcar #'cdr tasks) (funcall several tasks)))
    (pcase-let* ((`(,title . ,place) (me/panel-task--choose))
                 (marker (me/panel-task--resolve title place)))
      (me/panel-task--act (me/panel-task--shown title marker) marker one))))

(defun me/panel-task--shown (title marker)
  "Return TITLE, of the heading at MARKER, without its keyword and ID."
  (org-with-point-at marker
    (me/panel-task--title title (org-entry-get nil "TASK_REF"))))

(defun me/panel-task--state-said ()
  "Return the words for the state of the task at point."
  (format "estado %s" (or (org-get-todo-state) "nenhum")))

(defun me/panel-task--common-states (tasks)
  "Return the states every one of TASKS, (TITLE . MARKER), can have."
  (seq-reduce (lambda (states task)
                (let ((own (buffer-local-value 'org-todo-keywords-1
                                               (marker-buffer (cdr task)))))
                  (seq-filter (lambda (state) (member state own)) states)))
              (cdr tasks)
              (buffer-local-value 'org-todo-keywords-1 (marker-buffer (cdar tasks)))))

;;;###autoload
(defun me/panel-task-state ()
  "Change the state of the marked tasks, or of the Org task at point."
  (interactive)
  (me/panel-task--run
   (lambda ()
     (call-interactively #'org-todo)
     (me/panel-task--state-said))
   (lambda (tasks)
     (let ((state (completing-read "Estado: "
                                   (or (me/panel-task--common-states tasks)
                                       (user-error "As tasks marcadas não têm um estado em comum"))
                                   nil t)))
       (lambda ()
         (unless (equal state (org-get-todo-state))
           (org-todo state))
         (format "estado %s" state))))))

(defun me/panel-task--date (command name property prompt)
  "Call COMMAND, which sets the date NAME kept in PROPERTY.
PROMPT asks the date of several tasks."
  (let ((said (lambda ()
                (if-let* ((stamp (org-entry-get nil property)))
                    (format "%s %s" name stamp)
                  (format "sem %s" name)))))
    (me/panel-task--run
     (lambda ()
       (call-interactively command) ;. it reads the prefix argument: \\`C-u' removes the date
       (funcall said))
     (lambda (_)
       (let* ((remove current-prefix-arg)
              (date (unless remove (org-read-date nil nil nil prompt))))
         (lambda ()
           (funcall command remove date)
           (funcall said)))))))

;;;###autoload
(defun me/panel-task-schedule ()
  "Schedule the marked tasks or the one at point; with \\`C-u', remove the date."
  (interactive)
  (me/panel-task--date #'org-schedule "agendamento" "SCHEDULED" "Agendar: "))

;;;###autoload
(defun me/panel-task-deadline ()
  "Set the deadline of the marked tasks or of the one at point.
With \\`C-u', remove it."
  (interactive)
  (me/panel-task--date #'org-deadline "prazo" "DEADLINE" "Prazo: "))

;;;###autoload
(defun me/panel-task-priority ()
  "Change the priority of the marked tasks or of the Org task at point."
  (interactive)
  (let ((said (lambda ()
                (if-let* ((priority (org-entry-get nil "PRIORITY")))
                    (format "prioridade %s" priority)
                  "prioridade mudada"))))
    (me/panel-task--run
     (lambda ()
       (call-interactively #'org-priority)
       (funcall said))
     (lambda (_)
       (let ((char (read-char-exclusive
                    (format "Prioridade %c-%c, espaço remove: "
                            org-priority-highest org-priority-lowest))))
         (lambda ()
           (org-priority (if (eq char ?\s) 'remove (upcase char)))
           (funcall said)))))))

;;;###autoload
(defun me/panel-task-note ()
  "Add a note to the marked tasks or to the Org task at point."
  (interactive)
  (let ((note (lambda ()
                (org-add-note)
                "nota registrada")))
    (me/panel-task--run note (lambda (_) note))))

(defun me/panel-task--destination (marker)
  "Ask where to refile the task at MARKER; return (RFLOC . BUFFER)."
  (let* ((rfloc (org-with-point-at marker
                  (let ((org-refile-allow-creating-parent-nodes nil)) ;. a new parent would be written outside the group
                    (org-refile-get-location "Refile"))))
         (file (or (nth 1 rfloc) (user-error "Não é um destino")))
         (target (or (find-buffer-visiting file) (find-file-noselect file))))
    (unless (verify-visited-file-modtime target) ;. the position in RFLOC is of the old text
      (me/panel-task--fresh target)
      (user-error "O destino mudou no disco; repita a tecla"))
    (cons rfloc target)))

(defun me/panel-task--refile (rfloc)
  "Move the task at point to RFLOC and return the words for it."
  (org-refile nil nil rfloc)
  (format "movida para %s" (car rfloc)))

(defun me/panel-task--below-p (marker markers)
  "Non-nil when the heading at MARKER is below the one of another of MARKERS."
  (seq-some (lambda (other)
              (and (eq (marker-buffer other) (marker-buffer marker))
                   (< other marker)
                   (org-with-point-at other
                     (< marker (save-excursion (org-end-of-subtree t t))))))
            markers))

(defun me/panel-task--refile-marked ()
  "Move the marked tasks to one target, keeping their order.
A task below another marked one moves with it."
  (let* ((all (mapcar #'cdr (me/panel-task--marked)))
         (files (delete-dups (mapcar #'marker-buffer all)))
         (markers (seq-sort-by (lambda (marker)
                                 (+ (* (seq-position files (marker-buffer marker)) (expt 2 40))
                                    (marker-position marker)))
                               #'<
                               (seq-remove (lambda (marker) (me/panel-task--below-p marker all)) all)))
         (destination (me/panel-task--destination (car markers)))
         (rfloc (car destination))
         (target (with-current-buffer (cdr destination) ;. each move shifts the target
                   (and (nth 3 rfloc) (copy-marker (nth 3 rfloc) t)))))
    (me/panel-task--act nil (if org-reverse-note-order (nreverse markers) markers)
                        (lambda ()
                          (me/panel-task--refile
                           (list (nth 0 rfloc) (nth 1 rfloc) (nth 2 rfloc)
                                 (and target (marker-position target)))))
                        (list (cdr destination)) nil
                        (- (length all) (length markers)))))

;;;###autoload
(defun me/panel-task-refile ()
  "Refile the marked tasks, or the one at point, to one of the refile targets."
  (interactive)
  (if me/panel--marks
      (me/panel-task--refile-marked)
    (pcase-let* ((`(,title . ,place) (me/panel-task--choose))
                 (marker (me/panel-task--resolve title place))
                 (shown (me/panel-task--shown title marker))
                 (`(,rfloc . ,target) (me/panel-task--destination marker))) ;. asked first, so the change group holds the target's buffer too
      (me/panel-task--act shown marker
                          (lambda () (me/panel-task--refile rfloc))
                          (list target)))))

;;;###autoload
(defun me/panel-task-clock ()
  "Start the clock on the Org task at point, or stop it when it runs there."
  (interactive)
  (pcase-let* ((`(,title . ,place) (me/panel-task--choose))
               (marker (me/panel-task--resolve title place))
               (clocked (and (org-clock-is-active) (marker-buffer org-clock-marker))))
    (when clocked
      (me/panel-task--fresh clocked))
    (let ((here (and clocked
                     (eq (marker-buffer org-clock-hd-marker) (marker-buffer marker))
                     (= org-clock-hd-marker marker))))
      (me/panel-task--act (me/panel-task--shown title marker) marker
                          (lambda ()
                            (if here
                                (progn (org-clock-out) "relógio parado")
                              (org-clock-in)
                              "relógio iniciado"))
                          (and clocked (list clocked))
                          'forget))))

;;;###autoload
(defun me/panel-capture ()
  "Capture a new task with `org-capture'; the panels draw again when it ends."
  (interactive)
  (call-interactively #'org-capture))

(add-hook 'org-capture-after-finalize-hook #'me/panel-redraw-all)

(provide 'me-panel-task)
;;; me-panel-task.el ends here
