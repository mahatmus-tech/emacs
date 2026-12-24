;;; me-meeting.el --- Meeting notes and the daily summary -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Keywords: outlines, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; Three commands on top of the work agenda:
;;
;; `me/meeting-open' gives a calendar event (an org-gcal heading, which has
;; an entry-id property) a meeting note under
;; roam/<subject>/meetings/YYYY/MM/, built from one template.  The subject
;; folder is the TASK_DIR property or work/<company>, as in `me-task'.  The note
;; records the event in its MEETING_EVENT property; the event heading is
;; left untouched, because org-gcal rewrites it on every sync.
;;
;; `me/meeting-actions-to-inbox' turns the open checklist items of the
;; note's actions section into TODO headings in the Inbox of the company's
;; agenda file, linked back to the note.
;;
;; `me/daily' shows what to say in the team's daily: what was closed or
;; logged since the previous workday, what is next today with the day's
;; meetings, and what is waiting.
;;
;; The company comes from the "#+PROPERTY: TASK_PROFILE" line of an agenda
;; file, as in `me-task'.  The package expects the host configuration to
;; define `me/org-file'; see custom.el.

;;; Code:

(require 'org)
(require 'org-id)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'me-task)

(declare-function me/org-file "custom" (relative))
(declare-function me/panel-mode "me-panel" (&optional arg))
(declare-function me/panel-header "me-panel" (name &rest parts))
(declare-function me/panel-show-marks "me-panel" ())
(declare-function me/panel-scope-p "me-panel" (scope))
(declare-function me/panel-scope-of-heading "me-panel" (&optional fallback))
(declare-function org-fold-show-context "org-fold" (&optional key))
(defvar me/panel-visit-function)
(defvar me/panel-move-function)
(defvar me/panel-verb-menu)
(defvar me/panel-task-function)
(defvar me/panel-marks-function)
(defvar me/panel-scope)
(defvar me/panel-redraw-function)

(defvar me/meeting-template-file "roam/_templates/meeting_template.org" ;> the meeting note skeleton, relative to `me/org-directory'
  "Template of a meeting note, relative to `me/org-directory'.
Its placeholders are {{ID}}, {{EVENT_ID}}, {{TITLE}}, {{PROFILE}},
{{DATE}} and {{WHEN}}.")

(defvar me/meeting-actions-heading "Ações" ;> the section of a note whose open checklist items become Inbox TODOs
  "Title of the level-1 heading of a meeting note that lists its actions.")

(defvar me/meeting-inbox-heading "Inbox" ;> the level-1 heading of the agenda file that receives the actions
  "Title of the level-1 heading that receives the actions of a meeting.")

(defvar me/daily-next-keywords '("NEXT") ;> states listed under today in the daily
  "TODO keywords of the tasks listed as today's work in the daily.")

(defvar me/daily-log-skip-regexp "\\`\\(?:Task criada\\|Enviada ao \\|Atualizada no \\)" ;> bookkeeping lines the org-task skill writes; nobody says them in a daily
  "Regexp of the task Log lines the daily leaves out.")

(defvar me/daily-waiting-keywords '("WAIT") ;> states listed as blocked in the daily
  "TODO keywords of the tasks listed as blocked in the daily.")

;;; Meeting notes

(defun me/meeting--find (directory event-id)
  "Return the note in DIRECTORY whose MEETING_EVENT is EVENT-ID, or nil.
Subdirectories count."
  (when (file-directory-p directory)
    (seq-find (lambda (file)
                (with-temp-buffer
                  (insert-file-contents file nil 0 2000)
                  (re-search-forward
                   (concat "^:MEETING_EVENT:[ \t]+" (regexp-quote event-id) "[ \t]*$") nil t)))
              (directory-files-recursively directory "\\.org\\'"))))

(defun me/meeting--create (event-id profile)
  "Create the note of the event heading at point and return its path.
EVENT-ID is the entry-id of the heading and PROFILE its company."
  (let* ((title (org-get-heading t t t t))
         (stamp (save-excursion
                  (and (re-search-forward "<\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[^>\n]*>"
                                          (save-excursion (org-end-of-subtree t) (point)) t)
                       (match-string-no-properties 0))))
         (date (if stamp (substring stamp 1 11) (format-time-string "%Y-%m-%d")))
         (rel (me/task-dated-file profile "meetings" date title))
         (file (me/org-file rel)))
    (when (file-exists-p file)
      (user-error "Já há outra nota de reunião com este nome: %s" rel))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert-file-contents (me/org-file me/meeting-template-file))
      (dolist (pair `(("{{ID}}" . ,(org-id-new))
                      ("{{EVENT_ID}}" . ,event-id)
                      ("{{TITLE}}" . ,title)
                      ("{{PROFILE}}" . ,profile)
                      ("{{DATE}}" . ,date)
                      ("{{WHEN}}" . ,(if stamp (concat "[" (substring stamp 1 -1) "]") ""))))
        (goto-char (point-min))
        (while (search-forward (car pair) nil t)
          (replace-match (cdr pair) t t))))
    file))

;;;###autoload
(defun me/meeting-open ()
  "Open the meeting note of the calendar event at point, creating it when missing.
Work on an event heading and on an event line of an agenda buffer."
  (interactive)
  (let* ((marker (cond ((derived-mode-p 'org-agenda-mode)
                        (or (org-get-at-bol 'org-hd-marker)
                            (user-error "Não há evento nesta linha")))
                       ((derived-mode-p 'org-mode) (point-marker))
                       (t (user-error "Este buffer não é Org nem agenda"))))
         (file (org-with-point-at marker
                 (org-back-to-heading t)
                 (let* ((event-id (or (org-entry-get nil "entry-id")
                                      (user-error "Não é um evento do calendário: o título não tem entry-id")))
                        (profile (or (org-entry-get nil "TASK_PROFILE" t)
                                     (user-error "Sem TASK_PROFILE: adicione \"#+PROPERTY: TASK_PROFILE <empresa>\" a este arquivo"))))
                   (or (me/meeting--find (me/org-file (file-name-concat (me/task-subject-directory profile) "meetings"))
                                         event-id)
                       (me/meeting--create event-id profile))))))
    (find-file file)))

(defun me/meeting--inbox-file (profile)
  "Return the agenda file of PROFILE that has the Inbox heading."
  (or (seq-find (lambda (file)
                  (with-temp-buffer
                    (insert-file-contents file)
                    (and (re-search-forward
                          (concat "^#\\+PROPERTY:[ \t]+TASK_PROFILE[ \t]+" (regexp-quote profile) "[ \t]*$")
                          nil t)
                         (progn (goto-char (point-min))
                                (re-search-forward
                                 (concat "^\\* " (regexp-quote me/meeting-inbox-heading) "[ \t]*$")
                                 nil t)))))
                (org-agenda-files))
      (user-error "Nenhum arquivo da agenda de %s tem o título \"* %s\"" profile me/meeting-inbox-heading)))

(defun me/meeting--add-todo (file text note-id note-title)
  "Add a TODO with TEXT as the last child of the Inbox in FILE; return its ID.
The body links the note NOTE-ID, shown as NOTE-TITLE."
  (let ((id (org-id-new))
        (stamp (let ((system-time-locale "C")) (format-time-string "[%Y-%m-%d %a %H:%M]"))))
    (with-current-buffer (find-file-noselect file)
      (org-with-wide-buffer
       (goto-char (point-min))
       (re-search-forward (concat "^\\* " (regexp-quote me/meeting-inbox-heading) "[ \t]*$"))
       (org-end-of-subtree t)
       (unless (bolp) (insert "\n"))
       (insert "\n** TODO " text "\n:PROPERTIES:\n:CREATED: " stamp "\n:ID:       " id
               "\n:END:\nReunião: [[id:" note-id "][" note-title "]]\n"))
      (save-buffer))
    id))

;;;###autoload
(defun me/meeting-actions-to-inbox ()
  "Send the open actions of this meeting note to the Inbox of its company.
Each unchecked item of the actions section becomes a TODO heading and the
item becomes a link to it, so a second run sends only new items."
  (interactive)
  (let* ((profile (or (org-entry-get (point-min) "MEETING_PROFILE")
                      (user-error "Não é uma nota de reunião: falta a propriedade MEETING_PROFILE")))
         (note-id (org-entry-get (point-min) "ID"))
         (note-title (or (cadar (org-collect-keywords '("TITLE"))) (buffer-name)))
         (inbox (me/meeting--inbox-file profile))
         (count 0))
    (org-with-wide-buffer
     (goto-char (point-min))
     (unless (re-search-forward
              (concat "^\\* " (regexp-quote me/meeting-actions-heading) "[ \t]*$") nil t)
       (user-error "Esta nota não tem o título \"* %s\"" me/meeting-actions-heading))
     (let ((end (copy-marker (save-excursion (org-end-of-subtree t) (point)) t)))
       (while (re-search-forward "^[ \t]*- \\[ \\] \\(.*[^ \t\n].*\\)$" end t)
         (let ((text (string-trim (match-string-no-properties 1)))
               (from (match-beginning 1))
               (to (copy-marker (match-end 1))))
           (unless (string-match-p "\\[\\[id:" text)
             (let ((id (me/meeting--add-todo inbox text note-id note-title)))
               (goto-char from)
               (delete-region from to)
               (insert "[[id:" id "][" text "]]")
               (setq count (1+ count))))))))
    (when (buffer-modified-p) (save-buffer))
    (message "%d %s para %s" count (if (= count 1) "ação enviada" "ações enviadas")
             (file-name-nondirectory inbox))))

;;; Daily

(defun me/daily--default-start (&optional day)
  "Return the start of the workday (Monday to Friday) before DAY as a time.
DAY is a time; nil is today."
  (let* ((now (decode-time day))
         (back (pcase (decoded-time-weekday now) (1 3) (0 2) (_ 1))))
    (encode-time (list 0 0 0 (- (decoded-time-day now) back)
                       (decoded-time-month now) (decoded-time-year now) nil -1 nil))))

(defun me/daily--file-profile (file)
  "Return the value of the TASK_PROFILE line of FILE, or nil."
  (with-temp-buffer
    (insert-file-contents file)
    (and (re-search-forward "^#\\+PROPERTY:[ \t]+TASK_PROFILE[ \t]+\\(.*[^ \t\n]\\)" nil t)
         (match-string 1))))

(defun me/daily--profile-files ()
  "Return the agenda files that have a TASK_PROFILE line."
  (seq-filter #'me/daily--file-profile (org-agenda-files)))

(defun me/daily--log-lines (file since)
  "Return the texts of the Log lines of the task FILE dated SINCE or later.
SINCE is a date as YYYY-MM-DD."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let (lines)
        (when (re-search-forward "^\\* Log[ \t]*$" nil t)
          (let ((end (save-excursion (if (re-search-forward "^\\* " nil t) (match-beginning 0) (point-max)))))
            (while (re-search-forward
                    "^- \\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[^]]*\\] \\(.+\\)$" end t)
              (unless (or (string< (match-string 1) since)
                          (string-match-p me/daily-log-skip-regexp (match-string 2)))
                (push (match-string 2) lines)))))
        (nreverse lines)))))

;; Not `org-map-entries' on the file list: an archive file is not visited in
;; Org mode by a bare Emacs, and the summary must not leave buffers behind.
(defun me/daily--map-file (file function)
  "Call FUNCTION on each heading of FILE, with point on the heading.
Read the buffer that visits FILE when there is one, so unsaved edits
count; read a temporary buffer otherwise."
  (let ((buffer (find-buffer-visiting file)))
    (if (and buffer (with-current-buffer buffer (derived-mode-p 'org-mode)))
        (with-current-buffer buffer
          (org-with-wide-buffer (org-map-entries function)))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((org-inhibit-startup t))
          (delay-mode-hooks (org-mode)))
        (org-map-entries function)))))

(defun me/daily-inbox-count (scope) ;> the board and the day panel both say it: the inbox has no TASK_PROFILE
  "Return how many open tasks of SCOPE the inbox file holds."
  (length (me/daily-inbox-tasks scope)))

(defun me/daily-inbox-tasks (scope)
  "Return the open tasks of SCOPE in the inbox file, the late ones first.
Each is (:title :place :state :scheduled :deadline), PLACE the (FILE . POS)
of the heading and the dates the timestamps as written.  Those scheduled
or due before today come first, by date; the others keep the file order.
Every state that is not a done one counts, so the captures still to be
processed do too, which the dashboard model leaves out."
  (let* ((inbox (me/org-file "agenda/inbox.org"))
         (file (seq-find (lambda (f) (file-equal-p f inbox)) (org-agenda-files)))
         (me/panel-scope scope)
         (today (concat "<" (or (bound-and-true-p me/dashboard-today) (format-time-string "%F")))) ;. the day panel's tests set that day
         tasks)
    (when file
      (let ((profile (me/daily--file-profile file)))
        (me/daily--map-file
         file
         (lambda ()
           (let ((state (org-get-todo-state)))
             (when (and state
                        (not (member state org-done-keywords))
                        (me/panel-scope-p (me/panel-scope-of-heading profile)))
               (push (list :title (org-get-heading t t t t) :place (cons file (point)) :state state
                           :scheduled (org-entry-get nil "SCHEDULED")
                           :deadline (org-entry-get nil "DEADLINE"))
                     tasks)))))))
    (let ((late (lambda (task) ;. "<YYYY-MM-DD" sorts as the date; ~ after every one
                  (let ((date (car (sort (delq nil (list (plist-get task :scheduled)
                                                         (plist-get task :deadline)))
                                         #'string<))))
                    (if (and date (string< (substring date 0 11) today)) date "~")))))
      (sort (nreverse tasks) ;. `sort' on a list is stable
            (lambda (a b) (string< (funcall late a) (funcall late b)))))))

(defun me/daily--collect (start &optional day)
  "Return the daily items since the time START, as a plist.
What is next and the events are those of the time DAY, today when nil.
The keys are :done, :log, :next, :waiting and :events; each value is a
list of items without the list marker.  A :log item is a task title
followed by its Log lines as a nested list.  Each item carries the
property `me/daily-target', the (FILE . POS) of its heading, and
`me/daily-title', that heading with the team's ID.  With
me-panel loaded, only the headings of the active `me/panel-scope'
count."
  (let* ((scoped (require 'me-panel nil t)) ;. before the first read: a scope set in local.el holds on the first daily too
         (since (format-time-string "%Y-%m-%d" start))
         (today (format-time-string "%Y-%m-%d" day))
         (files (me/daily--profile-files))
         (archives (seq-filter #'file-exists-p (mapcar (lambda (f) (concat f "_archive")) files)))
         done log next waiting events)
    (dolist (file (append files archives))
      (let ((profile (me/daily--file-profile (string-remove-suffix "_archive" file)))) ;. the archive has no line of its own
        (me/daily--map-file
         file
         (lambda ()
           (when (or (not scoped) (me/panel-scope-p (me/panel-scope-of-heading profile)))
             (let* ((ref (org-entry-get nil "TASK_REF"))
                    (title (concat (if ref (concat ref " ") "") (org-get-heading t t t t)))
                    (state (org-get-todo-state))
                    (closed (org-entry-get nil "CLOSED"))
                    (task-file (org-entry-get nil "TASK_FILE"))
                    (due (seq-some (lambda (property)
                                     (when-let* ((stamp (org-entry-get nil property)))
                                       (not (string< today (substring stamp 1 11)))))
                                   '("SCHEDULED" "DEADLINE")))
                    (target (cons file (point)))
                    (item (lambda (text) (propertize text 'me/daily-target target 'me/daily-title title))))
               (cond
                ((org-entry-get nil "entry-id")
                 (save-excursion
                   (when (re-search-forward
                          (concat "<" today "[^>\n]*?\\([0-9]\\{1,2\\}:[0-9]\\{2\\}\\(?:-[0-9]\\{1,2\\}:[0-9]\\{2\\}\\)?\\)?>")
                          (save-excursion (outline-next-heading) (point)) t)
                     (push (funcall item (concat (or (match-string 1) "dia todo") " " title)) events))))
                (t
                 (when (and closed (not (time-less-p (org-time-string-to-time closed) start)))
                   (push (funcall item (concat state " " title)) done))
                 (when task-file
                   (when-let* ((lines (me/daily--log-lines (me/org-file task-file) since)))
                     (push (funcall item (concat title (mapconcat (lambda (line) (concat "\n  - " line)) lines ""))) log)))
                 (cond ((member state me/daily-waiting-keywords) (push (funcall item title) waiting))
                       ((and state (not (member state org-done-keywords))
                             (or due (member state me/daily-next-keywords)))
                        (push (funcall item title) next)))))))))))
    (list :done (nreverse done) :log (nreverse log) :next (nreverse next)
          :waiting (nreverse waiting) :events (sort events #'string<))))

(defun me/daily--text (start &optional day)
  "Return the daily summary of DAY since the time START, as Org text.
DAY is a time; nil is today."
  (let ((items (me/daily--collect start day))
        (bullets (lambda (lines)
                   (if lines (mapconcat (lambda (line) (concat "- " line "\n")) lines "") "- nada\n"))))
    (concat "#+title: Daily " (format-time-string "%Y-%m-%d" day) "\n\n"
            "* Desde " (format-time-string "%Y-%m-%d" start) "\n"
            (funcall bullets (append (plist-get items :done) (plist-get items :log)))
            "\n* Hoje\n"
            (funcall bullets (plist-get items :next))
            "\n** Reuniões\n"
            (funcall bullets (plist-get items :events))
            "\n* Impedimentos\n"
            (funcall bullets (plist-get items :waiting)))))

(defvar-local me/daily--start nil
  "The first day, as a time, of the period this daily buffer shows.")

(defvar-local me/daily--day nil
  "The day, as a time, this daily buffer is for; nil for today.")

(defun me/daily--header ()
  "Name the daily, its day when not today and the scope in the header line."
  (me/panel-header (propertize "Daily" 'face 'bold)
                   (and me/daily--day
                        (not (equal (format-time-string "%F" me/daily--day) (format-time-string "%F")))
                        (format-time-string "   para %d/%m" me/daily--day)))
  (me/panel-show-marks)) ;. the end of every drawing

(defun me/daily--redraw ()
  "Write the daily of this buffer again, keeping point."
  (interactive) ;. `g' calls it as a command
  (let ((inhibit-read-only t)
        (point (point)))
    (erase-buffer)
    (insert (me/daily--text me/daily--start me/daily--day))
    (goto-char (min point (point-max)))
    (me/daily--header)))

;;; The rows of the daily buffer

(defun me/daily--rows ()
  "Return where each row of the lists starts, in the order of the buffer."
  (let ((pos (point-min))
        starts)
    (while (setq pos (text-property-not-all pos (point-max) 'me/daily-target nil))
      (push pos starts)
      (setq pos (or (next-single-property-change pos 'me/daily-target) (point-max))))
    (nreverse starts)))

(defun me/daily--move (step)
  "Go to the next row when STEP is 1, to the previous when -1."
  (when-let* ((rows (me/daily--rows))
              (to (if (> step 0)
                      (seq-find (lambda (pos) (> pos (point))) rows)
                    (car (last (seq-filter (lambda (pos) (< pos (point))) rows))))))
    (goto-char to)))

(defun me/daily--visit ()
  "Show the heading of the task or event of the row at point."
  (pcase-let* ((bol (line-beginning-position))
               (from (text-property-not-all bol (line-end-position) 'me/daily-target nil))
               (`(,file . ,pos) (or (and from (get-text-property from 'me/daily-target))
                                    (user-error "Nada para abrir aqui"))))
    (pop-to-buffer (find-file-noselect file))
    (widen)
    (goto-char pos)
    (when (derived-mode-p 'org-mode) ;. an archive may be visited in another mode
      (org-fold-show-context 'agenda))))

(defun me/daily--tasks ()
  "Return the task or event of the row at point, for the shared task keys."
  (when-let* ((from (text-property-not-all (line-beginning-position) (line-end-position)
                                           'me/daily-target nil)))
    (list (cons (get-text-property from 'me/daily-title)
                (get-text-property from 'me/daily-target)))))

(defun me/daily-choose-start ()
  "Ask for the first day of the period and write the daily from it."
  (interactive)
  (me/daily--show t me/daily--day))

(transient-define-prefix me/daily-verbs () ;> x in the daily
  "Comandos que só o daily tem."
  [["Daily"
    ("d" "escolher o primeiro dia" me/daily-choose-start)]])

(define-derived-mode me/daily-mode org-mode "Daily" ;> the daily: read-only Org, its rows open their source
  "Major mode of the `*Daily*' buffer.
With me-panel it has the keys of every panel (`me/panel-mode'): \\`n' and
\\`p' go from one row to the next, \\`RET', \\`o' and \\`SPC' open its
heading, \\`g' reads the files again for the same period and
\\`x' \\`d' asks for another first day."
  (setq buffer-read-only t)
  (when (require 'me-panel nil t) ;. the tab line of the panels, v to the next one and S for the scope; optional, so the package stands alone
    (setq-local me/panel-redraw-function #'me/daily--redraw
                me/panel-visit-function #'me/daily--visit
                me/panel-task-function #'me/daily--tasks
                me/panel-marks-function #'me/panel-show-marks
                me/panel-move-function #'me/daily--move
                me/panel-verb-menu 'me/daily-verbs)
    (me/panel-mode 1)))

;;;###autoload
(defun me/daily (&optional ask)
  "Show the summary for the team's daily.
List what was closed or logged since the previous workday, what is next
today with the day's meetings, and what is waiting.  With the prefix
argument ASK, ask for the first day of the period."
  (interactive "P")
  (me/daily--show ask nil))

(defun me/daily-of (day) ;> RET on the page of tomorrow of Zerar
  "Show the daily as it reads on DAY, a time."
  (me/daily--show nil day))

(defun me/daily--show (ask day)
  "Show the daily of DAY, today when nil; ASK for the first day of the period."
  (let ((start (if ask
                   (org-read-date nil t nil "Desde: ")
                 (me/daily--default-start day))))
    (with-current-buffer (get-buffer-create "*Daily*")
      (let ((inhibit-read-only t)
            (text (me/daily--text start day)))
        (erase-buffer)
        (insert text)
        (me/daily-mode)
        (goto-char (point-min)))
      (setq me/daily--start start
            me/daily--day day)
      (pop-to-buffer (current-buffer))
      (when (bound-and-true-p me/panel-mode)
        (me/daily--header))))) ;. after the buffer is shown, so it notes the width of its window

(provide 'me-meeting)
;;; me-meeting.el ends here
