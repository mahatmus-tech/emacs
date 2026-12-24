;;; me-day.el --- The day panel -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: calendar, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; `me/day' shows the current day in one window: the time, what is
;; happening, what comes next, what to work on and what waits for the
;; user.  This file reads the data from the Org agenda files, the
;; dashboard model and the agent sessions, and shows the drawing of
;; me-day-draw.el.  It never writes to an Org file.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'seq)
(require 'subr-x)
(require 'me-panel)
(require 'me-dashboard)
(require 'me-meeting)
(require 'me-day-draw)
(require 'transient)

;;; Time

(defvar me/day-now nil ;> "HH:MM" standing in for the current time, for tests
  "When non-nil, the day panel treats this \"HH:MM\" as the current time.")

(defun me/day--minute ()
  "Return the current time as minutes since midnight."
  (pcase-let ((`(,hour ,minute)
               (mapcar #'string-to-number
                       (split-string (or me/day-now (format-time-string "%H:%M")) ":"))))
    (+ (* 60 hour) minute)))

;;; Events and closed tasks

(defconst me/day--stamp-regexp ;> one active timestamp: date, then hour and end hour when timed
  (concat "<\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)"
          "\\(?: [^]>0-9 +-]+\\)?"
          "\\(?: \\([0-9]\\{1,2\\}:[0-9]\\{2\\}\\)\\(?:-\\([0-9]\\{1,2\\}:[0-9]\\{2\\}\\)\\)?\\)?"
          "[^>\n]*>"))

(defun me/day--stamp-minute (hour)
  "Return the \"H:MM\" string HOUR as minutes since midnight, or nil."
  (when (and hour (string-match "\\`\\([0-9]+\\):\\([0-9]+\\)\\'" hour))
    (+ (* 60 (string-to-number (match-string 1 hour)))
       (string-to-number (match-string 2 hour)))))

(defun me/day--parse-stamp (text date)
  "Return what the first timestamp of TEXT says about the day DATE.
That is (all-day), (START . END) in minutes since midnight, or nil."
  (when (string-match (concat me/day--stamp-regexp
                              "\\(?:--" me/day--stamp-regexp "\\)?")
                      text)
    (pcase-let* (;; all the groups first: reading an hour changes the match data
                 (`(,first ,from ,to ,last ,back)
                  (mapcar (lambda (group) (match-string group text)) '(1 2 3 4 5)))
                 (start (me/day--stamp-minute from))
                 (end (me/day--stamp-minute to))
                 (until (me/day--stamp-minute back)))
      (cond
       ((not last)
        (when (equal first date)
          (cond ((not start) (list 'all-day))
                ((not end) (cons start (min 1440 (+ start 30))))
                (t (cons start (if (< end start) 1440 end)))))) ;. past midnight
       ((or (string< date first) (string< last date)) nil)
       ((and start until)
        (if (= 0 start until)
            (and (string< date last) (list 'all-day))
          (let ((from (if (equal date first) start 0))
                (to (if (equal date last) until 1440)))
            (and (< from to) (cons from to)))))
       ((not (or start until)) (list 'all-day))))))

(defun me/day--file-has (file regexp)
  "Return non-nil when the text of FILE, or of its buffer, matches REGEXP."
  (let ((buffer (find-buffer-visiting file)))
    (cond (buffer
           (with-current-buffer buffer
             (org-with-wide-buffer
              (goto-char (point-min))
              (re-search-forward regexp nil t))))
          ((file-readable-p file)
           (with-temp-buffer
             (insert-file-contents file)
             (re-search-forward regexp nil t))))))

(defun me/day--event-text ()
  "Return the text that says when the event of the heading at point is.
That is what follows SCHEDULED on the planning line; else the entry from
the org-gcal drawer on; else, without one, the entry after the planning
line and the properties.  A DEADLINE is never the time of an event."
  (save-excursion
    (let ((heading (point))
          (end (save-excursion (outline-next-heading) (point))))
      (forward-line)
      (if (and (looking-at-p org-planning-line-re)
               (re-search-forward org-scheduled-regexp (line-end-position) t))
          (buffer-substring-no-properties (match-end 0) (line-end-position))
        (goto-char heading)
        (if (re-search-forward "^[ \t]*:org-gcal:[ \t]*$" end t)
            (goto-char (match-beginning 0))
          (goto-char heading)
          (org-end-of-meta-data))
        (buffer-substring-no-properties (min (point) end) end)))))

(defun me/day--events (scope)
  "Return (ALL-DAY . EVENTS), the calendar events of today in SCOPE.
ALL-DAY is a list of titles and EVENTS a list of plists (:title :start
:end :target) by start.  A calendar heading is one with an entry-id
property.  The files that hold events are visited, so that TARGET lives."
  (let ((date (me/dashboard--today))
        (me/panel-scope scope)
        all-day events)
    (dolist (file (org-agenda-files))
      (when (me/day--file-has file "entry-id")
        (unless (find-buffer-visiting file)
          (find-file-noselect file))
        (let ((profile (me/daily--file-profile file)))
          (me/daily--map-file
           file
           (lambda ()
             (when (and (org-entry-get nil "entry-id")
                        (not (equal (org-get-todo-state) "CANCELED"))
                        (me/panel-scope-p (me/panel-scope-of-heading profile)))
               (let ((span (me/day--parse-stamp (me/day--event-text) date))
                     (title (org-get-heading t t t t)))
                 (cond ((eq (car span) 'all-day) (push title all-day))
                       (span (push (list :title title :start (car span) :end (cdr span)
                                         :target (point-marker))
                                   events))))))))))
    (cons (nreverse all-day)
          (seq-sort-by (lambda (e) (plist-get e :start)) #'< (nreverse events)))))

(defun me/day--closed (scope)
  "Return the tasks of SCOPE closed today, as plists by the hour.
Each is (:title :minute :target).  The archives count.  TARGET is a
marker when the file is visited, else nil."
  (let* ((date (me/dashboard--today))
         (line (concat "CLOSED: \\[" date))
         (me/panel-scope scope)
         (files (org-agenda-files))
         closed)
    (dolist (file (append files (seq-filter #'file-exists-p
                                            (mapcar (lambda (f) (concat f "_archive")) files))))
      (when (me/day--file-has file line)
        ;; the archive has no profile line of its own
        (let ((profile (me/daily--file-profile (string-remove-suffix "_archive" file))))
          (me/daily--map-file
           file
           (lambda ()
             (let ((stamp (org-entry-get nil "CLOSED")))
               (when (and stamp
                          (not (equal (org-get-todo-state) "CANCELED")) ;. `org-log-done' stamps it too
                          (string-match (concat "\\`\\[" date "[^]]* \\([0-9]+:[0-9]+\\)") stamp))
                 (let ((minute (me/day--stamp-minute (match-string 1 stamp))))
                   (when (me/panel-scope-p (me/panel-scope-of-heading profile))
                     (push (list :title (me/dashboard--title) :minute minute
                                 :target (and buffer-file-name (point-marker)))
                           closed))))))))))
    (seq-sort-by (lambda (c) (plist-get c :minute)) #'< (nreverse closed))))

;;; Hidden tasks

(defvar me/day-hidden-file (expand-file-name "var/me-day-hidden.eld" user-emacs-directory) ;> the tasks the user put off until tomorrow
  "File that holds the queue tasks hidden today, as (DATE KEY...).")

(defun me/day--hidden ()
  "Return the keys of the tasks hidden today.
A missing or unreadable file, or one of another day, hides nothing."
  (ignore-errors
    (let ((content (with-temp-buffer
                     (insert-file-contents me/day-hidden-file)
                     (read (current-buffer)))))
      (and (equal (car content) (me/dashboard--today))
           (cdr content)))))

(defun me/day--hide (key)
  "Leave the task of KEY out of the queue until tomorrow."
  (let ((content (cons (me/dashboard--today)
                       (append (me/day--hidden) (list key)))))
    (make-directory (file-name-directory me/day-hidden-file) t)
    (with-temp-file me/day-hidden-file
      (let (print-length print-level)
        (prin1 content (current-buffer))))))

;;; Queue

(defun me/day--reason (kind value)
  "Return why a task is in the queue, as the panel says it.
KIND is `scheduled' or `deadline', with VALUE the days since that date;
`milestone', with VALUE the days until its deadline; `priority'; or
`next', with VALUE the name of the project."
  (pcase kind
    ('scheduled (pcase value
                  (0 "agendada para hoje")
                  (1 "agendada para ontem")
                  (_ (format "agendada há %d dias" value))))
    ('deadline (pcase value
                 (0 "vence hoje")
                 (1 "venceu ontem")
                 (_ (format "venceu há %d dias" value))))
    ('milestone (let ((days (if (= (abs value) 1) "1 dia" (format "%d dias" (abs value)))))
                  (cond ((= value 0) "marco vence hoje")
                        ((> value 0) (concat "marco vence em " days))
                        (t (concat "marco venceu há " days)))))
    ('priority "prioridade A")
    ('next (concat "próxima de " value))))

(defun me/day--candidates (project hidden today)
  "Return the tasks of the dashboard PROJECT that could be done TODAY.
Each comes as (TASK SCHEDULED DEADLINE).  Left out: waiting tasks, the
headings of milestones, the keys in HIDDEN and the tasks scheduled for a
later day whose deadline has not come."
  (let ((milestones (mapcar (lambda (m) (plist-get m :marker))
                            (plist-get project :milestones))))
    (delq nil
          (mapcar
           (lambda (task)
             (let ((marker (plist-get task :marker)))
               (unless (or (equal (plist-get task :state) "WAIT")
                           (member marker milestones)
                           (member (me/day--key task) hidden))
                 (let ((scheduled (org-with-point-at marker
                                    (me/org-milestone--date "SCHEDULED")))
                       (deadline (org-with-point-at marker
                                   (me/org-milestone--date "DEADLINE"))))
                   (unless (and scheduled (string< today scheduled)
                                (not (and deadline (not (string< today deadline)))))
                     (list task scheduled deadline))))))
           (plist-get project :tasks)))))

(defun me/day--key (task)
  "Return the name of the dashboard TASK in the hidden file.
The whole file name, the headings above it and its title, so that only
tasks of one title under the same heading share it."
  (string-join (append (list (plist-get task :file))
                       (plist-get task :path)
                       (list (plist-get task :title)))
               "::"))

(defun me/day--rank (candidate project suggested today)
  "Return (RANK SORT-KEY REASON) for CANDIDATE of PROJECT, or nil.
CANDIDATE is from `me/day--candidates' and SUGGESTED the one that stands
for the project when nothing else puts it in the queue.  TODAY is a date."
  (pcase-let* ((`(,task ,scheduled ,deadline) candidate)
               (date (car (sort (delq nil (list scheduled deadline)) #'string<)))
               (days (lambda (day) (- (me/dashboard--day-number today)
                                      (me/dashboard--day-number day))))
               (late (car (seq-sort-by
                           (lambda (m) (plist-get m :deadline)) #'string<
                           (seq-filter
                            (lambda (m)
                              (and (memq (plist-get m :risk) '(late risk))
                                   ;. the whole path: two fronts can each have one of the same name
                                   (let ((full (append (plist-get m :path) (list (plist-get m :title)))))
                                     (equal full (seq-take (plist-get task :path) (length full))))))
                            (plist-get project :milestones))))))
    (cond
     ((and date (not (string< today date)))
      (list 1 date (if (and deadline (not (string< today deadline))) ;. a deadline that has come says more than an older schedule
                       (me/day--reason 'deadline (funcall days deadline))
                     (me/day--reason 'scheduled (funcall days scheduled)))))
     (late
      (list 2 (plist-get late :deadline)
            (me/day--reason 'milestone (- (funcall days (plist-get late :deadline))))))
     ((eql (plist-get task :priority) ?A)
      (list 3 "" (me/day--reason 'priority nil)))
     ((eq candidate suggested)
      (list 4 "" (me/day--reason 'next (plist-get project :label)))))))

(defun me/day--queue (data _scope hidden)
  "Return (QUEUE . MORE-TODAY) from the dashboard DATA, without HIDDEN.
DATA is already of the scope in use.  QUEUE holds up to 5 plists (:title
:project :reason :target :key), at most 2 of a project, by the first
rule each task matches: due today or before; under a milestone late or at
risk; priority A; the next task of a project that closed something in the
last 14 days.  MORE-TODAY counts the tasks due that did not fit."
  (let ((today (me/dashboard--today))
        ranked queue (more 0)
        (taken (make-hash-table :test #'equal)))
    (dolist (area (plist-get data :areas))
      (dolist (project (plist-get area :projects))
        (let* ((candidates (me/day--candidates project hidden today))
               (suggested (and (not (plist-get area :other))
                               (> (plist-get project :closed14) 0)
                               (or (seq-find (lambda (c) (equal (plist-get (car c) :state) "NEXT"))
                                             candidates)
                                   (car candidates)))))
          (dolist (candidate candidates)
            (when-let* ((rank (me/day--rank candidate project suggested today)))
              (push (append rank (list (plist-get project :label) (car candidate)))
                    ranked))))))
    (dolist (item (sort (nreverse ranked) ;. stable: the order of the dashboard breaks ties
                        (lambda (a b)
                          (if (= (nth 0 a) (nth 0 b))
                              (string< (nth 1 a) (nth 1 b))
                            (< (nth 0 a) (nth 0 b))))))
      (pcase-let ((`(,rank ,_ ,reason ,label ,task) item))
        (if (and (< (length queue) 5) (< (gethash label taken 0) 2))
            (progn
              (puthash label (1+ (gethash label taken 0)) taken)
              (push (list :title (plist-get task :title) :project label :reason reason
                          :target (plist-get task :marker) :key (me/day--key task))
                    queue))
          (when (= rank 1) (cl-incf more)))))
    (cons (nreverse queue) more)))

;;; What needs the user and what runs

(declare-function me/spec-agents "me-spec-agents" ())
(declare-function me/spec-runs "me-spec-agents" ())
(declare-function me/spec-cockpit-waiting "me-spec-cockpit" ())
(defvar me/spec-store)

(defun me/day--path-in-scope-p (dir)
  "Return non-nil when the directory DIR is of the active scope."
  (me/panel-scope-p (or (me/panel-scope-of-path dir) me/panel-scope-default)))

(defun me/day--openspec-needs () ;> one row per kind of thing the cockpit holds for the user, never one per item
  "Return the rows of what waits in the OpenSpec store, or nil.
They are of the active `me/panel-scope'.  Without a store there is none;
an error reading it is only logged, so the panel always opens."
  (when-let* (((require 'me-spec-cockpit nil t))
              ((bound-and-true-p me/spec-store))
              ((file-directory-p me/spec-store))
              (waiting (with-demoted-errors "Day panel, OpenSpec: %S"
                         (me/spec-cockpit-waiting))))
    (cl-loop for (key one many detail) in
             '((:questions "pergunta" "perguntas" "OpenSpec · esperam sua resposta")
               (:changes "change" "changes" "OpenSpec · só faltam tarefas suas"))
             for count = (plist-get waiting key)
             when (> count 0)
             collect (list :title (format "%d %s" count (if (= count 1) one many))
                           :detail detail :level 'notice :count count
                           :target 'me/spec-cockpit))))

(defun me/day--needs (projects scope)
  "Return what waits for the user, from the agent sessions and PROJECTS.
Each is (:title :detail :level :target): the sessions of SCOPE that wait
for an answer, the OpenSpec questions and changes, the sessions that
finished, then the waiting tasks.  A row that stands for several things
also has :count."
  (let* ((me/panel-scope scope)
         (agents (and (require 'me-spec-agents nil t) (me/spec-agents)))
         (rows (lambda (state level detail)
                 (cl-loop for agent in agents
                          for dir = (plist-get agent :dir)
                          when (and (eq (plist-get agent :state) state)
                                    (me/day--path-in-scope-p dir))
                          collect (list :title (file-name-nondirectory (directory-file-name dir))
                                        :detail detail :level level
                                        :target (plist-get agent :buffer))))))
    (append (funcall rows 'waiting 'alert "agente espera você")
            (me/day--openspec-needs)
            (funcall rows 'finished 'notice "agente terminou")
            (cl-loop for project in projects
                     nconc (cl-loop for task in (plist-get project :tasks)
                                    when (equal (plist-get task :state) "WAIT")
                                    collect (list :title (plist-get task :title)
                                                  :detail (concat "WAIT · " (plist-get project :label))
                                                  :level 'quiet
                                                  :target (plist-get task :marker)))))))

(defun me/day--runs (scope)
  "Return the headless runs of SCOPE active now, as (:title :start).
Steps with the same title are one, from the earliest start; one that
started before today starts at midnight."
  (let ((me/panel-scope scope)
        (today (me/dashboard--today))
        runs)
    (dolist (step (and (require 'me-spec-agents nil t) (me/spec-runs)))
      (when (me/day--path-in-scope-p (plist-get step :cwd))
        (let* ((kind (plist-get step :kind))
               (title (or (plist-get step :change) (plist-get step :feature)
                          (nth 1 (assq kind (bound-and-true-p me/spec-runs--steps)))
                          (symbol-name kind)))
               (time (plist-get step :start))
               (start (if (string< (format-time-string "%F" time) today)
                          0
                        (+ (* 60 (string-to-number (format-time-string "%H" time)))
                           (string-to-number (format-time-string "%M" time)))))
               (run (seq-find (lambda (r) (equal (plist-get r :title) title)) runs)))
          (if run
              (plist-put run :start (min start (plist-get run :start)))
            (push (list :title title :start start) runs)))))
    (seq-sort-by (lambda (r) (plist-get r :start)) #'< (nreverse runs))))

;;; Deliveries, sprint and activity

(defun me/day--milestone-detail (milestone)
  "Return what the panel says about the deadline of MILESTONE."
  (if-let* ((deadline (plist-get milestone :deadline)))
      (let* ((left (me/dashboard--days-left deadline))
             (days (if (= (abs left) 1) "1 dia" (format "%d dias" (abs left)))))
        (cond ((< left 0) (concat "atrasado há " days))
              ((= left 0) "vence hoje")
              ((eq (plist-get milestone :risk) 'risk) (concat days " · em risco"))
              (t (concat days " · no ritmo"))))
    "sem prazo"))

(defun me/day--milestones (projects)
  "Return the unfinished milestones of PROJECTS, late and at risk first.
Those with neither a deadline nor a done task are left out."
  (let* ((open (seq-filter (lambda (m)
                             (and (not (eq (plist-get m :risk) 'done))
                                  (or (plist-get m :deadline) (> (plist-get m :done) 0))))
                           (mapcan (lambda (p) (copy-sequence (plist-get p :milestones)))
                                   projects)))
         (key (lambda (m)
                (format "%d%s" (pcase (plist-get m :risk) ('late 0) ('risk 1) (_ 2))
                        (or (plist-get m :deadline) "~"))))) ;. ~ sorts after every date
    (mapcar (lambda (m)
              (list :title (plist-get m :title)
                    :done (plist-get m :done) :total (plist-get m :total)
                    :detail (me/day--milestone-detail m)
                    :alert (and (memq (plist-get m :risk) '(late risk)) t)
                    :target (plist-get m :marker)))
            (seq-sort-by key #'string< open))))

(defun me/day--sprint (data projects)
  "Return (:day N :closed N) of the sprint of the dashboard DATA, or nil.
The count is over PROJECTS.  Nil too while the first sprint is to come."
  (when-let* ((range (plist-get data :sprint))
              (today (me/dashboard--today))
              ((not (string< today (car range)))))
    (list :day (1+ (- (me/dashboard--day-number today)
                      (me/dashboard--day-number (car range))))
          :closed (cl-loop for p in projects sum (plist-get p :closed-sprint)))))

(defun me/day--heat (projects)
  "Return the tasks of PROJECTS closed on each day of the last 12 weeks.
84 numbers from the Monday of 11 weeks ago; nil for a day after today."
  (let* ((counts (me/dashboard--activity projects))
         (today (me/dashboard--day-number (me/dashboard--today)))
         (first (- today (mod (1- today) 7) 77))) ;. day number 1 was a Monday
    (cl-loop for day from first repeat 84
             collect (and (<= day today) (gethash day counts 0)))))

;;; The model and its cache

(defvar me/day--model nil ;> (SIGNATURE . MODEL) of the last read of the files
  "What was last read from the Org files, with the state they were in.")

(defun me/day--signature (scope)
  "Return a value that changes when the files read for SCOPE do."
  (let ((files (org-agenda-files)))
    (list (me/dashboard--today) scope
          (mapcar (lambda (file)
                    (list file
                          (when-let* ((buffer (find-buffer-visiting file))) ;. the buffer too: a new one can have the same tick, and the cached markers died with the old
                            (list buffer (buffer-chars-modified-tick buffer)))
                          (file-attribute-modification-time (file-attributes file))))
                  (append files (seq-filter #'file-exists-p
                                            (mapcar (lambda (f) (concat f "_archive")) files)))))))

(defun me/day--read (scope)
  "Return the model of SCOPE, reading the files only after they changed."
  (unless (equal (car me/day--model) (me/day--signature scope))
    (let* ((data (me/dashboard-data scope)) ;. first: it visits the files, so the markers read after it live
           (model (list :events (me/day--events scope)
                        :closed (me/day--closed scope)
                        :inbox (me/daily-inbox-count scope)
                        :data data)))
      ;; the signature after the read, which visits files
      (setq me/day--model (cons (me/day--signature scope) model))))
  (cdr me/day--model))

(defun me/day-data (&optional scope)
  "Return the data of the day in SCOPE, the plist `me/day-draw' takes.
Its keys are listed in the commentary of me-day-draw.el."
  (let* ((model (me/day--read scope))
         (data (plist-get model :data))
         (projects (me/dashboard--projects data))
         (queue (me/day--queue data scope (me/day--hidden))))
    (list :minute (me/day--minute)
          :date (me/dashboard--today)
          :all-day (car (plist-get model :events))
          :events (cdr (plist-get model :events))
          :runs (me/day--runs scope)
          :closed (plist-get model :closed)
          :queue (car queue)
          :more-today (cdr queue)
          :inbox (plist-get model :inbox)
          :no-next (let ((own (seq-filter (lambda (p) (plist-get p :area)) projects))) ;. files outside the areas are not projects
                     (and own (not (seq-some (lambda (p) (plist-get p :next)) own))))
          :needs (me/day--needs projects scope)
          :milestones (me/day--milestones projects)
          :sprint (me/day--sprint data projects)
          :heat (me/day--heat projects))))

;;; The text under the drawing

(defun me/day--section (title lines)
  "Return TITLE over the indented LINES, or nil when there is no line.
A line with the property `me/day-selected' is marked with `>'."
  (when lines
    (concat "\n" title "\n"
            (mapconcat (lambda (line)
                         (concat (if (and (> (length line) 0)
                                          (get-text-property 0 'me/day-selected line))
                                     "> "
                                   "  ")
                                 line))
                       lines "\n")
            "\n")))

(defun me/day--text (data &optional selected)
  "Return the day of DATA as text, with every item the drawing may leave out.
The rows of the item SELECTED, a (TARGET . TITLE), are marked."
  (let* ((current (cdr (me/day--current data)))
         (next (me/day--next-event data))
         (sprint (plist-get data :sprint))
         (row (lambda (&rest parts) (string-join (delq nil parts) "  ")))
         (mark (lambda (item line)
                 (if (equal selected (cons (plist-get item :target) (plist-get item :title)))
                     (propertize line 'me/day-selected t)
                   line))))
    (concat
     (format "%s  %s\n" (me/day--date-text (plist-get data :date))
             (me/day--clock (plist-get data :minute)))
     (when current (format "Agora: %s\n" (plist-get current :title)))
     (if next
         (format "Próximo: %s às %s\n" (plist-get next :title)
                 (me/day--clock (plist-get next :start)))
       "Sem mais eventos hoje\n")
     (me/day--section "Dia inteiro" (plist-get data :all-day))
     (me/day--section
      "Agenda"
      (mapcar (lambda (e)
                (funcall mark e (funcall row (concat (me/day--clock (plist-get e :start)) "-"
                                                     (me/day--clock (plist-get e :end)))
                                         (plist-get e :title))))
              (plist-get data :events)))
     (me/day--section
      "Agentes"
      (mapcar (lambda (r) (funcall row (me/day--clock (plist-get r :start)) (plist-get r :title)))
              (plist-get data :runs)))
     (me/day--section
      "Fila"
      (seq-map-indexed (lambda (q i)
                         (funcall mark q (funcall row (format "%d." (1+ i)) (plist-get q :title)
                                                  (plist-get q :project) (plist-get q :reason))))
                       (plist-get data :queue)))
     (format "\nMais para hoje: %d  Inbox: %d%s\n"
             (plist-get data :more-today) (plist-get data :inbox)
             (if (plist-get data :no-next) "  sem NEXT" ""))
     (me/day--section
      "Precisa de você"
      (mapcar (lambda (n) (funcall mark n (funcall row (plist-get n :title) (plist-get n :detail))))
              (plist-get data :needs)))
     (me/day--section
      "Entregas"
      (mapcar (lambda (m)
                (funcall mark m (funcall row (plist-get m :title)
                                         (format "%d/%d" (plist-get m :done) (plist-get m :total))
                                         (plist-get m :detail))))
              (plist-get data :milestones)))
     (me/day--section
      "Feitas hoje"
      (mapcar (lambda (c) (funcall mark c (funcall row (me/day--clock (plist-get c :minute))
                                                    (plist-get c :title))))
              (plist-get data :closed)))
     (when sprint
       (format "\nSprint: dia %d, %d fechadas\n"
               (plist-get sprint :day) (plist-get sprint :closed))))))

;;; The panel

(defvar-local me/day--image nil ;. kept to flush it: every redraw makes a new image
  "The image the buffer of the panel shows, or nil.")

(defvar-local me/day--areas nil
  "The clickable areas of the drawing, each (X Y W H TARGET TITLE).")

(defvar-local me/day--targets []
  "What each area of the drawing opens, by the number of the area.")

(defvar-local me/day--data nil
  "The data the panel was last drawn from.")

(defvar-local me/day--selected nil
  "(TARGET . TITLE) of the selected item, or nil.
Not the number of its area: the rows move from one drawing to the next.")

(defvar-local me/day--height nil
  "The pixel height of the window the panel was drawn for, or nil.")

(declare-function me/panel--redraw-soon "me-panel" (&rest _))
(declare-function image-flush "image.c" (spec &optional frame)) ;. not in a build without a window system, as in CI

(defun me/day--size ()
  "Return (WIDTH . HEIGHT) of the drawing, before `me/panel-scale'."
  (if-let* ((window (get-buffer-window nil t)))
      (let ((scale (me/panel-scale)))
        (cons (floor (window-body-width window t) scale) ;. floor: the image scaled back is never a pixel larger than the window
              (floor (window-body-height window t) scale)))
    '(1920 . 1080)))

(defun me/day--map (areas)
  "Return the image map of AREAS, with the ids me-day-0, me-day-1, ..."
  (seq-map-indexed
   (pcase-lambda (`(,x ,y ,w ,h ,_ ,title) i)
     (list (cons 'rect (cons (cons x y) (cons (+ x w) (+ y h))))
           (intern (format "me-day-%d" i))
           (list 'help-echo title 'pointer 'hand)))
   areas))

(defun me/day-refresh (&optional fresh)
  "Draw the panel of the current buffer again.
The Org files are read again only after they changed; with FRESH
non-nil, as when called as a command, in any case."
  (interactive (list t))
  (unless (derived-mode-p 'me/day-mode) ;. it erases the buffer: never any other one
    (user-error "Só o painel do dia pode ser redesenhado"))
  (when fresh
    (setq me/day--model nil))
  (me/day--render (me/day-data me/panel-scope)))

(defun me/day--closed-p (item data)
  "Non-nil when ITEM, a (TARGET . TITLE), is a task closed today in DATA."
  (seq-some (lambda (task) (equal item (cons (plist-get task :target) (plist-get task :title))))
            (plist-get data :closed)))

(defun me/day--render (data)
  "Draw DATA on the panel of the current buffer, keeping the selection."
  (when (and me/day--selected ;. a task closed since the last drawing is gone, though its dot is drawn
             (me/day--closed-p me/day--selected data)
             (not (me/day--closed-p me/day--selected me/day--data)))
    (setq me/day--selected nil))
  (let* (;; the header before the size: on the first drawing it takes a line off the window
         (_ (me/panel-header (propertize "Dia" 'face 'bold) "   "
                             (me/day--date-text (plist-get data :date)) "   ? teclas"))
         (size (me/day--size))
         (drawing (me/day-draw (append (list :selected me/day--selected) data)
                               (car size) (cdr size) (me/day-colors)))
         (areas (cdr drawing))
         (display (get-text-property 0 'display (me/panel-image (car drawing) (me/day--map areas))))
         (inhibit-read-only t))
    (when me/day--image
      (ignore-errors (image-flush me/day--image t))) ;. [fix]: it signals on a frame without a window system
    (setq me/day--areas areas)
    (unless (member me/day--selected (me/day--items data))
      (setq me/day--selected nil))
    (erase-buffer)
    (insert (me/day--text data me/day--selected))
    (when display
      (put-text-property (point-min) (point-max) 'display display))
    (goto-char (point-min))
    (setq me/day--image display
          me/day--data data
          me/day--targets (vconcat (mapcar (lambda (area) (nth 4 area)) areas))
          me/day--height (when-let* ((window (get-buffer-window nil t)))
                           (window-body-height window t)))))

;;; The selected item

(defun me/day--items (data)
  "Return the items of the drawing of DATA that open, each (TARGET . TITLE).
In the order of the areas: queue, what needs the user, deliveries, timeline."
  (seq-uniq
   (cl-loop for area in (nthcdr (if (me/day--current data) 1 0) me/day--areas) ;. the current item at the top repeats a row
            when (nth 4 area) collect (cons (nth 4 area) (nth 5 area)))))

(defun me/day--select (item)
  "Select ITEM, mark it and show its whole title."
  (setq me/day--selected item)
  (me/day--render me/day--data) ;. from what was read: moving reads no file
  (message "%s" (cdr item)))

(defun me/day--move (step)
  "Select the item STEP places from the selected one, going round."
  (let* ((items (or (me/day--items me/day--data) (user-error "Nada para selecionar")))
         (at (seq-position items me/day--selected)))
    (me/day--select (nth (mod (cond (at (+ at step)) ((> step 0) 0) (t -1))
                              (length items))
                         items))))

(defun me/day-jump ()
  "Select an item of the panel, chosen by its title."
  (interactive)
  (let* ((items (or (me/day--items me/day--data) (user-error "Nada para selecionar")))
         (choices nil))
    (dolist (item items)
      (let ((name (cdr item))
            (n 1))
        (while (assoc name choices) ;. two items of one title stay apart
          (setq name (format "%s <%d>" (cdr item) (cl-incf n))))
        (push (cons name item) choices)))
    (setq choices (nreverse choices))
    (me/day--select (cdr (assoc (completing-read "Ir para: " choices nil t) choices)))))

(defun me/day--refit (window)
  "Draw the panel in WINDOW again when what is drawn no longer fits.
That is a window of another height, or a minute or date that has passed:
a window that shows the buffer again runs this too, and the timer skipped
it while hidden.  For `window-size-change-functions'; `me/panel-mode'
watches the width."
  (with-current-buffer (window-buffer window)
    (unless (and (equal me/day--height (window-body-height window t))
                 (equal (plist-get me/day--data :minute) (me/day--minute))
                 (equal (plist-get me/day--data :date) (me/dashboard--today)))
      (me/panel--redraw-soon))))

;;; Opening, hiding and keys

(declare-function org-fold-show-context "org-fold" (&optional key))

(defun me/day--open (target)
  "Show TARGET, a marker or a buffer, in another window.
A command is called instead, to show what it shows."
  (cond ((and (markerp target) (marker-buffer target))
         (pop-to-buffer (marker-buffer target))
         (widen)
         (goto-char target)
         (org-fold-show-context 'agenda)
         (recenter))
        ((buffer-live-p target) (pop-to-buffer target))
        ((and (symbolp target) (commandp target)) (call-interactively target))
        (t (message "Nada para abrir aqui"))))

(defun me/day--visit ()
  "Show the selected item, else the event in progress or the first of the queue."
  (me/day--open (if me/day--selected
                    (car me/day--selected)
                  (plist-get (cdr (me/day--current me/day--data)) :target))))

(defun me/day--tasks ()
  "Return the task of the selected item, for the shared task keys.
The drawing has no point to speak for it, so one must be selected."
  (let ((item (or me/day--selected (user-error "Selecione uma task com n, p ou j"))))
    (when (markerp (car item))
      (list (cons (cdr item) (car item))))))

(defun me/day-open-queue ()
  "Open the task of the queue whose number is the key typed."
  (interactive)
  (let* ((number (- last-command-event ?0))
         (task (nth (1- number) (plist-get me/day--data :queue))))
    (unless task
      (user-error "Não há tarefa %d na fila" number))
    (me/day--open (plist-get task :target))))

(defun me/day-open-mouse (event)
  "Open what the area of the drawing clicked by EVENT stands for."
  (interactive "e")
  (let ((start (event-start event)))
    (select-window (posn-window start)) ;. the targets are of the buffer clicked
    (when-let* ((area (posn-area start))
                (number (string-to-number (string-remove-prefix "me-day-" (symbol-name area))))
                ((< number (length me/day--targets))))
      (me/day--open (aref me/day--targets number)))))

(defun me/day-hide ()
  "Ask for a task of the queue and hide it until tomorrow."
  (interactive)
  (let* ((queue (or (plist-get me/day--data :queue) (user-error "A fila está vazia")))
         (choices (seq-map-indexed (lambda (task i)
                                     (format "%d. %s" (1+ i) (plist-get task :title)))
                                   queue))
         (selected (seq-position queue me/day--selected
                                 (lambda (task item)
                                   (equal item (cons (plist-get task :target) (plist-get task :title))))))
         (choice (completing-read "Esconder até amanhã: " choices nil t nil nil
                                  (nth (or selected 0) choices))))
    (me/day--hide (plist-get (nth (1- (string-to-number choice)) queue) :key))
    (me/day-refresh)))

(transient-define-prefix me/day-verbs () ;> x in the day panel
  "Comandos que só o painel do dia tem."
  [["Dia"
    ("x" "esconder até amanhã" me/day-hide)]])

(defvar-keymap me/day-mode-map
  :doc "Keymap of `me/day-mode'.
The other keys are those of `me/panel-mode-map'."
  "1" #'me/day-open-queue
  "2" #'me/day-open-queue
  "3" #'me/day-open-queue
  "4" #'me/day-open-queue
  "5" #'me/day-open-queue)

(dotimes (i 40) ;> one click per area of the drawing, which has at most 40
  (let ((area (intern (format "me-day-%d" i))))
    (define-key me/day-mode-map (vector area 'mouse-1) #'me/day-open-mouse)
    (define-key me/day-mode-map (vector area 'down-mouse-1) #'ignore)))

(define-derived-mode me/day-mode special-mode "Day" ;> the day as one drawing that fills the window
  "Major mode of the `*Day*' buffer.
The keys are those of every panel (`me/panel-mode'): \\`n', \\`p' and
\\`j' select an item, which \\`RET', \\`o' and \\`SPC' open.  \\`1' to
\\`5' open a task of the queue and \\`x' hides one (`me/day-verbs')."
  (setq-local cursor-type nil
              mode-line-format nil
              truncate-lines t
              left-fringe-width 0
              right-fringe-width 0
              left-margin-width 0
              right-margin-width 0
              me/panel-redraw-function #'me/day-refresh
              me/panel-task-function #'me/day--tasks
              me/panel-visit-function #'me/day--visit
              me/panel-move-function #'me/day--move
              me/panel-jump-function #'me/day-jump
              me/panel-verb-menu 'me/day-verbs)
  (display-line-numbers-mode -1) ;. the global mode takes `special-mode' too; its gutter would push the drawing out
  (add-hook 'window-size-change-functions #'me/day--refit nil t)
  (me/panel-mode 1))

;;; Timer

(defvar me/day--timer nil ;. one for the session, started with the panel
  "Timer that redraws the day panel every minute, or nil.")

(declare-function me/panel--redraw "me-panel" (buffer))

(defun me/day--tick ()
  "Redraw the day panel when it is shown and the user is not busy.
With no panel buffer left, the timer stops."
  (let ((buffer (get-buffer "*Day*")))
    (cond ((not buffer)
           (when (timerp me/day--timer)
             (cancel-timer me/day--timer))
           (setq me/day--timer nil))
          ((and (get-buffer-window buffer 'visible)
                (not (active-minibuffer-window))
                (not (input-pending-p)))
           (with-demoted-errors "Day panel: %S"
             (me/panel--redraw buffer))))))

(defun me/day--start-timer ()
  "Redraw the day panel on every whole minute from now on."
  (unless (timerp me/day--timer)
    (setq me/day--timer (run-at-time t 60 #'me/day--tick)))) ;. t: on a multiple of 60 s, so the clock turns with the minute

;;;###autoload
(defun me/day () ;> open (or refresh) the *Day* buffer
  "Show the day panel."
  (interactive)
  (let ((buffer (get-buffer-create "*Day*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'me/day-mode) (me/day-mode)))
    (pop-to-buffer-same-window buffer) ;. before the drawing, which is made for the size of its window
    (set-window-buffer (selected-window) buffer) ;. again, so the fringes and margins of the buffer apply
    (me/day-refresh)
    (me/day--start-timer)))

(provide 'me-day)
;;; me-day.el ends here
