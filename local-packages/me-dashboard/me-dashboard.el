;;; me-dashboard.el --- Project dashboard over Org agenda files -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.6") (magit-section "3.3"))
;; Keywords: outlines, calendar, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A dashboard for Org agenda files organized as areas, projects, fronts
;; and milestones.  One model (`me/dashboard-data') feeds three views:
;;
;;   - `me/dashboard': a `magit-section' buffer with SVG progress bars,
;;     a milestone timeline and a burn-up sparkline per project;
;;   - an HTML block, written by the `me-dashboard' dynamic block and
;;     exported by `me/dashboard-export';
;;   - the "D" agenda view, from `me/org-agenda-dashboard-entries'.
;;
;; The package expects the host configuration to define `me/org-directory',
;; `me/org-file' and the `me/org-agenda-category-*' functions (they map
;; categories to files); see custom.el in this repository.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-element)
(require 'svg)
(require 'magit-section)
(require 'transient)
(require 'me-panel)

(defgroup me-dashboard nil
  "Project dashboard over Org agenda files."
  :group 'org
  :prefix "me/dashboard-")

(defvar me/org-directory)
(declare-function me/org-file "custom" (relative))
(declare-function me/org-agenda--categories "custom" ())
(declare-function me/org-agenda-category-children "custom" (key))
(declare-function me/org-agenda-category-for-file "custom" (file))

(defvar me/org-agenda-crosscutting-tags nil ;> tags that cut across projects (e.g. one shared by two workstreams) — the Dashboard view gets a block each
  "Empty by default — set in `local.el' (gitignored, see local.el.example).")

(defun me/org-milestone-progress () ;> (done . total) over the TODO-state headings below the heading at point
  "Return (DONE . TOTAL) for TODO descendants of the heading at point."
  (let ((stats (me/dashboard--subtree-stats)))
    (cons (nth 0 stats) (nth 1 stats))))

(defun me/dashboard--finished-p (done total) ;> true when there is work and all of it is done
  "Return non-nil when DONE of TOTAL tasks means finished."
  (and (> total 0) (= done total)))

(defun me/org-milestone--date (property) ;> PROPERTY of the heading at point as "YYYY-MM-DD", nil when unset or unparsable
  "Return the date in the org timestamp property PROPERTY of the entry at point."
  (when-let* ((value (org-entry-get nil property)))
    (when (string-match org-ts-regexp-both value)
      (format-time-string "%F" (org-time-string-to-time (match-string 0 value))))))

;; Name of the front that collects tasks with no level-1 parent.
(defconst me/dashboard--loose-label "Loose tasks") ;. a value: folds and the jump table hold it; `me/dashboard--shown' is what a reader sees

(defun me/dashboard--shown (label) ;> the Portuguese of a name the dashboard made up; a name from Org stays
  "Return LABEL as the dashboard shows it.
The names it makes up itself are translated here only, at drawing time:
the label stays as it was for folds, filters and the history."
  (cond ((equal label me/dashboard--loose-label) "Tasks soltas")
        ((equal label "Other") "Outros")
        ((string-suffix-p " (general)" label)
         (concat (string-remove-suffix " (general)" label) " (geral)"))
        (t label)))

(defvar me/org-sprint-start nil ;> "YYYY-MM-DD" of a sprint's first day (a Monday) — sprints last 14 days; set in local.el
  "Nil by default: the dashboard then omits the sprint band and the sprint counts.")

(defvar me/dashboard-history-file "agenda/dashboard-history.csv" ;> daily done/total per project, relative to `me/org-directory'; nil disables the snapshot
  "Append-only CSV with the header date,project,done,total,closed14.")

(defvar me/dashboard-today nil ;> "YYYY-MM-DD" standing in for today — lets tests simulate another day; nil means the real date
  "When non-nil, the dashboard treats this date as today.")

(defun me/dashboard--today () ;> today as "YYYY-MM-DD", honouring `me/dashboard-today'
  "Return today's date string."
  (or me/dashboard-today (format-time-string "%F")))

(defun me/dashboard--day-number (date) ;> "YYYY-MM-DD" → absolute day number (arithmetic on dates)
  "Return the absolute day number of DATE, a \"YYYY-MM-DD\" string."
  (time-to-days (date-to-time (concat date " 00:00"))))

(defun me/dashboard--day-string (number) ;> absolute day number → "YYYY-MM-DD"
  "Return the \"YYYY-MM-DD\" string of the absolute day NUMBER."
  (require 'calendar)
  (pcase-let ((`(,month ,day ,year) (calendar-gregorian-from-absolute number)))
    (format "%04d-%02d-%02d" year month day)))

(defun me/dashboard--sprint-range () ;> (first . last) day of the sprint containing today, rolled from `me/org-sprint-start'; nil when unset
  "Return the current 14-day sprint as (START . END) date strings, or nil."
  (when me/org-sprint-start
    (let* ((anchor (me/dashboard--day-number me/org-sprint-start))
           (today (me/dashboard--day-number (me/dashboard--today)))
           (first (+ anchor (* 14 (max 0 (floor (- today anchor) 14))))))
      (cons (me/dashboard--day-string first) (me/dashboard--day-string (+ first 13))))))

(defun me/dashboard--clean (text) ;> TEXT without statistics cookie or text properties
  "Return TEXT stripped of its [n/m] / [n%] cookie, org links (label kept)
and properties."
  (let ((plain (replace-regexp-in-string "\\[\\[[^]]*\\]\\[\\([^]]*\\)\\]\\]" "\\1" ;. [[url][label]] → label
                                         (substring-no-properties text))))
    (string-trim (replace-regexp-in-string "\\[[0-9]*\\(?:/[0-9]*\\|%\\)\\]" ""
                                           (replace-regexp-in-string "\\[\\[\\([^]]*\\)\\]\\]" "\\1" plain)))))

(defun me/dashboard--title () ;> heading at point without TODO keyword, tags, cookie or text properties
  "Return the clean title of the heading at point."
  (me/dashboard--clean (org-get-heading t t t t)))

(defun me/dashboard--subtree-stats (&optional scope) ;> (done total earliest-closed-date) over the TODO descendants of the heading at point
  "Return (DONE TOTAL EARLIEST) for TODO descendants of the heading at point.
With SCOPE, count only the descendants of that scope."
  (let ((level (org-current-level)) (done 0) (total 0) earliest)
    (org-map-entries
     (lambda ()
       (when (> (org-current-level) level)
         (when-let* ((state (org-get-todo-state))
                     ((or (null scope) (equal scope (me/panel-scope-of-heading)))))
           (cl-incf total)
           (when (member state org-done-keywords)
             (cl-incf done)
             (when-let* ((closed (me/org-milestone--date "CLOSED")))
               (when (or (null earliest) (string< closed earliest)) (setq earliest closed)))))))
     nil 'tree)
    (list done total earliest)))

(defun me/dashboard--scan-file (file &optional scope) ;> one pass over FILE: counts, fronts, milestones, next action, active tasks
  "Return a plist describing the org FILE for the dashboard.
Keys: :done :total :wait :next :fronts :milestones :tasks.  With SCOPE,
only the headings of that scope are counted and listed, and :mixed says
whether the file holds more than one scope."
  (with-current-buffer (or (find-buffer-visiting file) ;. else a file changed on disk asks a question
                           (find-file-noselect file))
    (org-with-wide-buffer
     (let ((done 0) (total 0) (wait 0)
            next fronts front loose milestones tasks seen mixed)
       (org-map-entries
        (lambda ()
          (let* ((level (org-current-level))
                 (state (org-get-todo-state))
                 (title (me/dashboard--title))
                 (path (mapcar #'me/dashboard--clean (org-get-outline-path)))
                 (own (and scope (me/panel-scope-of-heading)))) ;. nil without a scope, so it then equals SCOPE: every heading counts
            (when own
              (cond ((null seen) (setq seen own))
                    ((not (equal own seen)) (setq mixed t))))
            (when (= level 1) ;. a front is structure: it is kept when it holds a counted task, whatever its own scope
              (setq front (list title 0 0 (point-marker)))
              (push front fronts))
            (when (and state (equal own scope))
              (let ((donep (member state org-done-keywords)))
                (cl-incf total)
                (when donep (cl-incf done))
                (cond ((and (> level 1) front) ;. counts toward the front it sits under
                       (cl-incf (nth 2 front))
                       (when donep (cl-incf (nth 1 front))))
                      (t ;. a level-1 task, or one above the first level-1 heading: joins "Loose tasks"
                       (unless loose (setq loose (list me/dashboard--loose-label 0 0 nil)))
                       (cl-incf (nth 2 loose))
                       (when donep (cl-incf (nth 1 loose)))))
                (when (equal state "WAIT") (cl-incf wait))
                (when (and (equal state "NEXT") (null next))
                  (setq next (list :title title :marker (point-marker))))
                (when (member state '("TODO" "NEXT" "WAIT"))
                  (push (list :state state
                              :priority (nth 3 (org-heading-components))
                              :title title :path path :file file
                              :tags (mapcar #'substring-no-properties (org-get-tags))
                              :marker (point-marker))
                        tasks))))
            (when (member "milestone" (org-get-tags nil t)) ;. local tag: no dependence on inheritance settings
              (pcase-let ((`(,mdone ,mtotal ,earliest) (me/dashboard--subtree-stats scope)))
                (unless (and scope (= mtotal 0)) ;. no task of the scope under it: not a milestone of that company
                  (push (list :title title :file file :path path
                              :front (and (> level 1) (car path)) ;. nil when the milestone is itself a front
                              :closed (and (member state org-done-keywords) t) ;. marked done: finished, whatever is under it
                              :deadline (me/org-milestone--date "DEADLINE")
                              :start (or (me/org-milestone--date "START") earliest
                                         (me/org-milestone--date "CREATED"))
                              :done mdone :total mtotal :marker (point-marker))
                        milestones))))))
        nil)
       (list :done done :total total
             :wait wait :next next :mixed mixed
             :fronts (seq-filter (lambda (f) (> (nth 2 f) 0))
                                 (append (nreverse fronts) (and loose (list loose))))
             :milestones (nreverse milestones) :tasks (nreverse tasks))))))

(defun me/dashboard--risk (milestone closed14) ;> late / risk / ok / done / nil (undated) for a milestone given its project's 14-day closed count
  "Return the risk state of MILESTONE, a plist with :deadline :done :total.
CLOSED14 is the project's count of tasks closed in the last 14 days."
  (let ((deadline (plist-get milestone :deadline))
        (remaining (- (plist-get milestone :total) (plist-get milestone :done))))
    (cond ((me/org-milestone-finished-p milestone) 'done)
          ((null deadline) nil)
          ((string< deadline (me/dashboard--today)) 'late)
          (t (let ((days (max 1 (- (me/dashboard--day-number deadline)
                                   (me/dashboard--day-number (me/dashboard--today))))))
               (if (> remaining (* (/ closed14 14.0) days)) 'risk 'ok))))))

;; ---- the forecast at the present pace

(defun me/dashboard--short-day (date) ;> "YYYY-MM-DD" → "dd/mm"
  "Return DATE as day/month."
  (concat (substring date 8) "/" (substring date 5 7)))

(defun me/dashboard--forecast-days (open per-day) ;> whole days to close OPEN tasks at PER-DAY, rounded up; nil when the pace is not above zero
  "Return the days OPEN tasks take at PER-DAY tasks a day, or nil."
  (when (> per-day 0)
    (ceiling (- (/ open per-day) 1e-9)))) ;. [fix]: 3 open at 3/14 a day is 14.000000000000002 days

(defun me/dashboard--forecast-text (days) ;> "fim em 09/01", "fim em mais de 1 ano" or, for nil, "não termina"
  "Return the words of a forecast of DAYS days from today."
  (cond ((null days) "não termina")
        ((> days 365) "fim em mais de 1 ano")
        (t (let* ((today (me/dashboard--today))
                  (end (me/dashboard--day-string (+ (me/dashboard--day-number today) days))))
             (concat "fim em " (me/dashboard--short-day end)
                     (unless (equal (substring end 0 4) (substring today 0 4))
                       (concat "/" (substring end 0 4))))))))

(defun me/dashboard--milestone-forecast (milestone closed14) ;> forecast text of a late, at risk or undated MILESTONE with open tasks, else nil
  "Return when MILESTONE ends at the pace of its project, or nil.
The pace is CLOSED14 tasks in 14 days, the one of `me/dashboard--risk'."
  (let ((open (- (plist-get milestone :total) (plist-get milestone :done))))
    (when (and (> open 0) (memq (plist-get milestone :risk) '(late risk nil)))
      (me/dashboard--forecast-text (me/dashboard--forecast-days open (/ closed14 14.0))))))

(defun me/dashboard--closed-days (file &optional scope) ;> the day each task of FILE and of its archive was closed: what the activity heatmap counts
  "Return the day, \"YYYY-MM-DD\", each task of FILE and its archive was closed.
A cancelled task does not count.  SCOPE is that of `me/dashboard--ended-days'."
  (car (me/dashboard--ended-days file scope)))

(defun me/dashboard--ended-days (file &optional scope) ;> (closed . cancelled) days of FILE and its archive, from one pass
  "Return (CLOSED . CANCELLED), the days the tasks of FILE ended.
Each is a list of \"YYYY-MM-DD\", one for each task closed, or cancelled.
The archive (FILE_archive) is read too, so a task archived after it was
closed still counts.  A file that a buffer visits is read from the buffer,
whole, so an unsaved edit counts.
With SCOPE, only the headings of that scope count."
  (let (days cancelled profile)
    (dolist (source (list file (concat file "_archive")))
      (when (file-exists-p source)
        (with-temp-buffer
          (if-let* ((buffer (find-buffer-visiting source)))
              (insert (with-current-buffer buffer
                        (org-with-wide-buffer
                         (buffer-substring-no-properties (point-min) (point-max)))))
            (insert-file-contents source))
          (goto-char (point-min))
          (if (not scope) ;. a text search: parsing Org is only worth it to tell the scopes apart
              (while (re-search-forward
                      "^[ \t]*CLOSED: \\[\\([0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\)" nil t)
                (let ((day (match-string 1)))
                  (if (save-excursion
                        (forward-line -1) ;. Org keeps the CLOSED line right under its heading
                        (looking-at-p "\\*+ CANCELED\\(?:[ \t]\\|$\\)"))
                      (push day cancelled)
                    (push day days))))
            (when (and (equal source file) ;. the archive has no #+PROPERTY line: its headings fall back to the one of FILE
                       (re-search-forward "^#\\+PROPERTY:[ \t]+TASK_PROFILE[ \t]+\\(.*[^ \t\n]\\)" nil t))
              (setq profile (match-string-no-properties 1)))
            (let ((org-inhibit-startup t))
              (delay-mode-hooks (org-mode)))
            (org-map-entries
             (lambda ()
               (when-let* ((closed (me/org-milestone--date "CLOSED"))
                           ((equal scope (me/panel-scope-of-heading profile))))
                 (if (equal (org-get-todo-state) "CANCELED")
                     (push closed cancelled)
                   (push closed days)))))))))
    (cons days cancelled)))

(defun me/dashboard--closed-since (days first &optional last) ;> DAYS from FIRST on, up to LAST
  "Return how many of the date strings DAYS are FIRST or later.
With LAST, those after it do not count."
  (seq-count (lambda (day) (not (or (string< day first) (and last (string< last day)))))
             days))

(defun me/dashboard--project (label file &optional scope &rest props) ;> scan FILE and wrap it as a project plist labelled LABEL; nil when the file is missing
  "Return a project plist labelled LABEL for FILE.
Return nil when FILE is missing or has nothing to show, under SCOPE
nothing of that scope.  PROPS are extra keys merged into the plist."
  (when (file-exists-p file)
    (let* ((scan (me/dashboard--scan-file file scope))
           (ended (me/dashboard--ended-days file scope))
           (days (car ended)) ;. the one source of every closed count
           (closed14 (me/dashboard--closed-since
                      days (me/dashboard--day-string
                            (- (me/dashboard--day-number (me/dashboard--today)) 13))))
           (sprint (me/dashboard--sprint-range))
           (milestones (mapcar (lambda (m)
                                 (let ((m (append m (list :project label :risk (me/dashboard--risk m closed14)))))
                                   (append m (list :forecast (me/dashboard--milestone-forecast m closed14)))))
                               (plist-get scan :milestones))))
      (when (or (> (plist-get scan :total) 0) milestones)
        (append (list :label label :file file :closed-days days :cancelled-days (cdr ended) :closed14 closed14
                      :closed-sprint (if sprint
                                         (me/dashboard--closed-since days (car sprint) (cdr sprint))
                                       0))
                props (plist-put (copy-sequence scan) :milestones milestones))))))

(defvar me/dashboard--rows-cache nil
  "(FILE MTIME . ROWS) of the last read of the history file.")

(defun me/dashboard--history-rows () ;> parsed history file as a list of (date project done total), oldest first; nil when disabled or missing
  "Return the rows of `me/dashboard-history-file' without its header."
  (when me/dashboard-history-file
    (let ((file (me/org-file me/dashboard-history-file)))
      (when (file-exists-p file)
        (let ((mtime (file-attribute-modification-time (file-attributes file))))
          (if (and me/dashboard--rows-cache
                   (equal (car me/dashboard--rows-cache) file)
                   (equal (cadr me/dashboard--rows-cache) mtime))
              (cddr me/dashboard--rows-cache) ;. one read per build: the file only changes when a snapshot appends
            (with-temp-buffer
              (insert-file-contents file)
              (let (rows)
                (dolist (line (cdr (split-string (buffer-string) "\n" t)))
                  (let ((f (split-string line ",")))
                    (when (>= (length f) 4)
                      (push (list (nth 0 f) (nth 1 f)
                                  (string-to-number (nth 2 f)) (string-to-number (nth 3 f)))
                            rows))))
                (setq rows (nreverse rows))
                (setq me/dashboard--rows-cache (cons file (cons mtime rows)))
                rows))))))))

(defun me/dashboard--ends-with-newline-p (file)
  "Return non-nil when FILE is empty or its last character is a newline."
  (let ((size (file-attribute-size (file-attributes file))))
    (or (zerop size)
        (with-temp-buffer
          (insert-file-contents file nil (1- size) size)
          (eq (char-after (point-min)) ?\n)))))

(defun me/dashboard--snapshot (areas) ;> append today's done/total/closed14 row for each project of AREAS that has none yet
  "Append one history row per project for today, unless it already has one.
AREAS is the list from `me/dashboard-data'.  Do nothing while
`me/dashboard-today' simulates another day."
  (when (and me/dashboard-history-file (null me/dashboard-today))
    (let* ((file (me/org-file me/dashboard-history-file))
           (today (me/dashboard--today))
           (seen (mapcar #'cadr (seq-filter (lambda (r) (equal (car r) today))
                                            (me/dashboard--history-rows))))
           (lines nil))
      (dolist (area areas)
        (dolist (p (plist-get area :projects))
          (let ((label (replace-regexp-in-string "," " " (plist-get p :label))))
            (unless (member label seen)
              (push (format "%s,%s,%d,%d,%d\n" today label (plist-get p :done)
                            (plist-get p :total) (plist-get p :closed14))
                    lines)))))
      (when lines
        (make-directory (file-name-directory file) t)
        (unless (file-exists-p file)
          (write-region "date,project,done,total,closed14\n" nil file nil 'silent))
        (write-region (concat (and (not (me/dashboard--ends-with-newline-p file)) "\n")
                              (apply #'concat (nreverse lines)))
                      nil file t 'silent)))))

(defun me/dashboard-snapshot () ;> today's history rows without opening the dashboard: for an idle timer, so the burn-up has no hole on a day the dashboard stayed closed
  "Append today's history rows when the history file has none for today.
Meant for a repeating idle timer: the agenda files are scanned once a
day, the other calls only look at the history file.  An error is only
logged.  See `me/dashboard--snapshot'."
  (interactive)
  (with-demoted-errors "Dashboard snapshot: %S"
    (when (and me/dashboard-history-file (null me/dashboard-today)
               (not (assoc (me/dashboard--today) (me/dashboard--history-rows))))
      (me/dashboard--snapshot (plist-get (me/dashboard-data) :areas)))))

(defun me/dashboard--record (data) ;> the history rows of a build: always over every scope
  "Append today's history rows after building the model DATA.
The history holds the numbers of every scope, so a scoped DATA is not
used: the files are scanned once more, and only when today has no row."
  (if (plist-get data :scope)
      (me/dashboard-snapshot)
    (me/dashboard--snapshot (plist-get data :areas))))

(defun me/dashboard--history (project) ;> last 30 snapshots (one per day it was opened) of (date done total) for PROJECT, oldest first
  "Return the burn-up series of PROJECT (a label) from the snapshot file."
  (let ((label (replace-regexp-in-string "," " " project))
        (by-date nil))
    (dolist (r (me/dashboard--history-rows))
      (when (equal (nth 1 r) label)
        (setf (alist-get (nth 0 r) by-date nil nil #'equal) (list (nth 2 r) (nth 3 r)))))
    (last (sort by-date (lambda (a b) (string< (car a) (car b)))) 30)))

;; ---- the balance: what came in against what went out, from the history and the CLOSED lines

(defun me/dashboard--base-day (&optional days) ;> day the balance counts from: last history day DAYS (14) ago or more, else the first before today
  "Return the base day of the balance, or nil without a row before today.
DAYS is how far back it looks, 14 when nil."
  (let* ((today (me/dashboard--today))
         (limit (me/dashboard--day-string (- (me/dashboard--day-number today) (or days 14))))
         (days (mapcar #'car (me/dashboard--history-rows)))
         (old (seq-filter (lambda (day) (not (string< limit day))) days)))
    (car (if old
             (last (sort old #'string<))
           (sort (seq-filter (lambda (day) (string< day today)) days) #'string<)))))

(defun me/dashboard--project-balance (project base) ;> (:from :before :open :closed :cancelled :in) of one project since BASE; nil without a row or when mixed
  "Return the balance of PROJECT since the day BASE, or nil.
It counts from the last history row of the project on or before BASE,
else from its first one before today.  A file of more than one scope has
none: its history counts every scope.  :in may be negative here."
  (when (and base (not (plist-get project :mixed)))
    (let ((label (replace-regexp-in-string "," " " (plist-get project :label)))
          (today (me/dashboard--today))
          old first)
      (dolist (row (me/dashboard--history-rows)) ;. oldest first
        (when (and (equal (nth 1 row) label) (string< (car row) today))
          (unless first (setq first row))
          (unless (string< base (car row)) (setq old row))))
      (when-let* ((row (or old first)))
        (let ((from (car row))
              (before (- (nth 3 row) (nth 2 row)))
              (open (- (plist-get project :total) (plist-get project :done)))
              (closed (me/dashboard--closed-since (plist-get project :closed-days) (car row)))
              (cancelled (me/dashboard--closed-since (plist-get project :cancelled-days) (car row))))
          (list :from from :before before :open open :closed closed :cancelled cancelled
                :in (+ (- open before) closed cancelled)))))))

(defun me/dashboard--balance (projects &optional days) ;> the balances of PROJECTS summed, :in cut at zero after the sum; nil when none has one
  "Return the balance of PROJECTS since the base day, or nil.
The keys are those of `me/dashboard--project-balance', :from being the
base day, plus :left-out, the number of files of more than one scope.
DAYS is that of `me/dashboard--base-day'."
  (when-let* ((base (me/dashboard--base-day days))
              (balances (delq nil (mapcar (lambda (p) (me/dashboard--project-balance p base))
                                          projects))))
    (let ((sum (lambda (key) (me/dashboard--sum balances key))))
      (list :from base
            :before (funcall sum :before) :open (funcall sum :open)
            :closed (funcall sum :closed) :cancelled (funcall sum :cancelled)
            :in (max 0 (funcall sum :in)) ;. after the sum: a moved task is one more here and one less there
            :left-out (seq-count (lambda (p) (plist-get p :mixed)) projects)))))

(defun me/dashboard--change (projects) ;> change of the open count of PROJECTS since the base day; nil without a balance
  "Return how the open tasks of PROJECTS changed since the base day, or nil."
  (when-let* ((balance (me/dashboard--balance projects)))
    (- (plist-get balance :open) (plist-get balance :before))))

(defun me/dashboard--debt-forecast (balance) ;> when the open tasks of BALANCE end at its net pace; nil with nothing open
  "Return the forecast of the open tasks of BALANCE, or nil when none is open."
  (let ((open (plist-get balance :open))
        (fall (- (plist-get balance :before) (plist-get balance :open)))
        (days (- (me/dashboard--day-number (me/dashboard--today))
                 (me/dashboard--day-number (plist-get balance :from)))))
    (cond ((= open 0) nil)
          ((<= fall 0) "não termina nesse ritmo") ;. new tasks keep coming: the net pace, not the closed one
          (t (me/dashboard--forecast-text
              (me/dashboard--forecast-days open (/ fall (float days))))))))

(defun me/dashboard-data (&optional scope) ;> the whole dashboard model: areas → projects → fronts, milestones, signals; one scan feeds buffer and HTML
  "Return (:areas AREAS :today DATE :sprint RANGE :scope SCOPE).
Each area is a plist with :label and :projects.  With SCOPE, the areas,
projects and numbers are those of that scope only."
  (let (areas listed)
    (dolist (cat (me/org-agenda--categories))
      (unless (nth 5 cat) ;. top-level entries are the areas
        (let* ((children (me/org-agenda-category-children (nth 0 cat)))
               (own (me/org-file (nth 2 cat)))
               projects)
          (dolist (child children)
            (let ((file (me/org-file (nth 2 child))))
              (push file listed)
              (when-let* ((p (me/dashboard--project (nth 1 child) file scope :area (nth 1 cat))))
                (push p projects))))
          (push own listed)
          (when-let* ((p (me/dashboard--project (if children (format "%s (general)" (nth 1 cat)) (nth 1 cat))
                                                own scope :area (nth 1 cat) :own t)))
            (push p projects))
          (when projects
            (push (list :label (nth 1 cat) :projects (nreverse projects)) areas)))))
    (let (others)
      (dolist (file (org-agenda-files)) ;; files outside the category list (inbox, someday…)
        (unless (seq-find (lambda (l) (file-equal-p l file)) listed)
          (when-let* ((p (me/dashboard--project
                          (with-current-buffer (or (find-buffer-visiting file)
                                                   (find-file-noselect file))
                            (org-with-wide-buffer (org-get-category (point-min))))
                          file scope :area nil)))
            (push p others))))
      (when others
        (push (list :label "Other" :projects (nreverse others) :other t) areas)))
    (setq areas (nreverse areas))
    (list :areas areas :today (me/dashboard--today) :sprint (me/dashboard--sprint-range)
          :scope scope)))

;; ---- dashboard SVG renderers: each returns an `svg' object, shared by the buffer (`svg-image') and the HTML block (`svg-print')

(defun me/dashboard--palette (&optional html) ;> (:fg :track :grid) colours; HTML output uses currentColor so the theme decides
  "Return the neutral colours as a plist.
With HTML non-nil they are theme-relative; otherwise they come from the
current theme."
  (if html
      '(:fg "currentColor" :track "#8884" :grid "#8883")
    (let ((dark (eq (frame-parameter nil 'background-mode) 'dark)))
      (list :fg (face-foreground 'default nil t)
            :track (if dark "#2a2a2a" "#e0e0e0") :grid (if dark "#303030" "#dddddd")))))

(defun me/dashboard--bar-svg (done total width height color &optional track) ;> pill bar filled to DONE/TOTAL; TOTAL 0 draws only the track
  "Return an svg of a WIDTH×HEIGHT progress bar in COLOR over TRACK.
The bar fills DONE of TOTAL."
  (require 'svg)
  (let ((svg (svg-create width height))
        (fraction (if (> total 0) (/ (float done) total) 0.0)))
    (svg-rectangle svg 0 0 width height :rx (/ height 2.0) :fill (or track "#8884"))
    (when (> fraction 0)
      (svg-rectangle svg 0 0 (max (* fraction width) height) height
                     :rx (/ height 2.0) :fill color))
    svg))

(defun me/dashboard--ring-svg (done total size color &optional track fg) ;> donut with the percentage in the middle
  "Return an svg ring of SIZE px showing DONE/TOTAL in COLOR."
  (require 'svg)
  (let* ((svg (svg-create size size))
         (c (/ size 2.0)) (r (- c 5)) (len (* 2 float-pi r))
         (fraction (if (> total 0) (/ (float done) total) 0.0)))
    (svg-circle svg c c r :fill "none" :stroke (or track "#8884") :stroke-width 7)
    (when (> fraction 0)
      (svg-circle svg c c r :fill "none" :stroke color :stroke-width 7
                  :stroke-dasharray (format "%.2f %.2f" (* len fraction) len)
                  :stroke-linecap "round" :transform (format "rotate(-90 %s %s)" c c)))
    (svg-text svg (format "%d%%" (round (* 100 fraction)))
              :x c :y (+ c (/ size 12.0)) :text-anchor "middle" :font-size (/ size 4.2)
              :font-weight "600" :fill (or fg "currentColor"))
    svg))

(defun me/dashboard--date-label (day) ;> absolute day number → "d/m"
  "Return DAY (absolute day number) as d/m."
  (let ((s (me/dashboard--day-string day)))
    (format "%d/%d" (string-to-number (substring s 8)) (string-to-number (substring s 5 7)))))

(defun me/dashboard--timeline-range (milestones today) ;> (LO . HI) absolute days a timeline of MILESTONES spans: earliest start (clamped to 60 days back) −3, latest deadline +5
  "Return the day-number range shared by every timeline of MILESTONES.
TODAY is a date string and extends the range."
  (let* ((today-n (me/dashboard--day-number today))
         (rows (seq-filter (lambda (m) (plist-get m :deadline)) milestones))
         (starts (mapcar (lambda (m) (me/dashboard--day-number (or (plist-get m :start) (plist-get m :deadline)))) rows))
         (ends (mapcar (lambda (m) (me/dashboard--day-number (plist-get m :deadline))) rows)))
    (cons (- (max (- today-n 60) (apply #'min today-n starts)) 3)
          (+ (apply #'max today-n ends) 5))))

(defun me/dashboard--timeline-svg (milestones width today &optional sprint colors range) ;> one bar per dated unfinished milestone, start→deadline, filled by progress; nil when none
  "Return the timeline svg of MILESTONES.
Each milestone is a plist with :title :start :deadline :done :total :risk.
WIDTH is the image width in pixels.
TODAY and the SPRINT (START . END) are date strings; COLORS is a
`me/dashboard--palette' plist; RANGE is a (LO . HI) day-number span from
`me/dashboard--timeline-range', so several charts share one scale."
  (require 'svg)
  (let ((rows (seq-filter (lambda (m) (and (plist-get m :deadline)
                                           (not (eq (plist-get m :risk) 'done))))
                          milestones)))
    (when rows
      (let* ((colors (or colors (me/dashboard--palette)))
             (fg (plist-get colors :fg)) (grid (plist-get colors :grid))
             (today-n (me/dashboard--day-number today))
             (edge (- today-n 60)) ;. left clamp: older starts get cut at 60 days back
             (day (lambda (date) (me/dashboard--day-number date)))
             (range (or range (me/dashboard--timeline-range rows today)))
             (lo (car range)) (hi (cdr range))
             (left (+ 24 (* 8.8 (min 34 (apply #'max (mapcar (lambda (m) (length (plist-get m :title))) rows))))))
             (right 90) (row-h 30) (top 28)
             (height (+ top (* (length rows) row-h) 16))
             (svg (svg-create width height))
             (x (lambda (n) (+ left (* (/ (float (- n lo)) (- hi lo)) (- width left right))))))
        (when sprint ;. translucent band for the current sprint
          (let ((x0 (funcall x (max lo (funcall day (car sprint)))))
                (x1 (funcall x (min hi (1+ (funcall day (cdr sprint)))))))
            (when (> x1 x0)
              (svg-rectangle svg x0 (- top 8) (- x1 x0) (- height top -4 12)
                             :fill (alist-get 'plan me/panel-colors)
                             :opacity 0.12))))
        (cl-loop for n from lo to hi
                 when (= (mod n 7) 1) ;. Mondays
                 do (svg-line svg (funcall x n) (- top 8) (funcall x n) (- height 12) :stroke grid)
                 and do (svg-text svg (me/dashboard--date-label n)
                                  :x (+ (funcall x n) 3) :y (- top 12) :fill fg :opacity 0.7 :font-size 13))
        (cl-loop for m in rows for i from 0
                 do (let* ((y (+ top (* i row-h)))
                           (risk (plist-get m :risk))
                           (color (me/dashboard--risk-color risk))
                           (title (plist-get m :title))
                           (end-n (funcall day (plist-get m :deadline)))
                           (x1 (funcall x (max lo end-n))) ;. an old deadline stays on the scale, never over a title
                           (start (plist-get m :start))
                           (start-n (and start (funcall day start)))
                           (x0 (and start-n (funcall x (max lo start-n))))
                           (total (plist-get m :total)))
                      (svg-text svg (if (> (length title) 34) (concat (substring title 0 33) "…") title)
                                :x (- left 10) :y (+ y 15) :text-anchor "end" :fill fg :font-size 14)
                      (when (and x0 (> x1 x0))
                        (svg-rectangle svg x0 (+ y 4) (- x1 x0) 14 :rx 4 :fill color :opacity 0.25)
                        (when (and (> total 0) (> (plist-get m :done) 0))
                          (svg-rectangle svg x0 (+ y 4) (* (- x1 x0) (/ (float (plist-get m :done)) total))
                                         14 :rx 4 :fill color))
                        (when (< start-n edge) ;. clamped: mark the cut
                          (svg-line svg x0 (+ y 2) x0 (+ y 20) :stroke fg :stroke-width 2)))
                      (when (< end-n lo) ;. the same mark: it began, and ended, before the chart
                        (svg-line svg x1 (+ y 2) x1 (+ y 20) :stroke fg :stroke-width 2))
                      (svg-path svg `((moveto ((,x1 . ,(+ y 3)))) (lineto ((,(+ x1 8) . ,(+ y 11))))
                                      (lineto ((,x1 . ,(+ y 19)))) (lineto ((,(- x1 8) . ,(+ y 11))))
                                      (closepath))
                                :fill color)
                      (svg-text svg (format "%d/%d%s" (plist-get m :done) total
                                            (pcase risk ('risk " · em risco") ('late " · atrasado") (_ "")))
                                :x (+ x1 14) :y (+ y 15) :fill color :font-size 13)))
        (let ((tx (funcall x today-n)))
          (svg-line svg tx (- top 8) tx (- height 12) :stroke (alist-get 'late me/panel-colors) :stroke-dasharray "3 3")
          (svg-text svg "hoje" :x (+ tx 3) :y (- height 2) :fill (alist-get 'late me/panel-colors) :font-size 13))
        svg))))

(defun me/dashboard--sparkline-svg (series &optional width height color colors) ;> done (solid) over total (thin) from SERIES of (date done total); nil under 2 points
  "Return a burn-up sparkline svg of SERIES.
Return nil when SERIES has fewer than two points.  WIDTH and HEIGHT
default to 100 and 24.  COLOR draws the line; COLORS is the palette."
  (when (>= (length series) 2)
    (require 'svg)
    (let* ((width (or width 100)) (height (or height 24))
           (colors (or colors (me/dashboard--palette)))
           (svg (svg-create width height))
           (days (mapcar (lambda (p) (me/dashboard--day-number (car p))) series))
           (d0 (car days)) (span (max 1 (- (car (last days)) d0)))
           (peak (max 1 (apply #'max (mapcar #'caddr series))))
           (pt (lambda (n v) (cons (+ 1 (* (/ (float (- n d0)) span) (- width 2)))
                                   (- height 1 (* (/ (float v) peak) (- height 2)))))))
      (svg-polyline svg (cl-mapcar (lambda (n p) (funcall pt n (caddr p))) days series)
                    :fill "none" :stroke (plist-get colors :fg) :stroke-width 1 :opacity 0.5)
      (svg-polyline svg (cl-mapcar (lambda (n p) (funcall pt n (cadr p))) days series)
                    :fill "none" :stroke (or color (alist-get 'done me/panel-colors))
                    :stroke-width 2)
      svg)))

;; ---- dashboard totals and cross-cutting groups: one definition for the buffer and the HTML block

(defconst me/dashboard-heatmap-weeks 16 ;> weeks the activity heatmap goes back, the current one included
  "Number of weeks, columns, of the activity heatmap.")

(defun me/dashboard--activity (projects) ;> hash: absolute day number → tasks closed that day, over PROJECTS and their archives
  "Return a hash table from absolute day number to tasks closed that day.
It counts the :closed-days of every project plist of PROJECTS."
  (let ((counts (make-hash-table)))
    (dolist (project projects)
      (dolist (day (plist-get project :closed-days))
        (let ((number (me/dashboard--day-number day)))
          (puthash number (1+ (gethash number counts 0)) counts))))
    counts))

(defun me/dashboard--heatmap-svg (counts today &optional sprint weeks) ;> a square per day, a column per week with Monday on top, greener with more tasks closed; the sprint's days outlined
  "Return (SVG . CELLS), the heatmap of COUNTS up to the day TODAY.
COUNTS is the hash table of `me/dashboard--activity'.  The grid has
WEEKS columns (`me/dashboard-heatmap-weeks' by default), the last one
the week of TODAY; a day of SPRINT, a (FIRST . LAST) pair of days, has
an outline and TODAY a stronger one.  CELLS is a list of (X Y SIZE
TEXT), the place of each day in SVG and its \"YYYY-MM-DD: N fechadas\"."
  (let* ((weeks (or weeks me/dashboard-heatmap-weeks))
         (cell 11) (step 13)
         (last (me/dashboard--day-number today))
         (first (- last (% (+ last 6) 7) (* 7 (1- weeks)))) ;. the Monday WEEKS - 1 weeks before this week's
         (lo (and sprint (me/dashboard--day-number (car sprint))))
         (hi (and sprint (me/dashboard--day-number (cdr sprint))))
         (palette (me/dashboard--palette))
         (color (alist-get 'done me/panel-colors))
         (svg (svg-create (- (* weeks step) 2) (- (* 7 step) 2)))
         cells)
    (cl-loop for day from first to last
             for n = (gethash day counts 0)
             for x = (* step (/ (- day first) 7))
             for y = (* step (% (- day first) 7))
             do (apply #'svg-rectangle svg x y cell cell :rx 2
                       :fill (if (> n 0) color (plist-get palette :track))
                       :fill-opacity (cond ((= n 0) 1) ((= n 1) 0.35) ((= n 2) 0.55) ((< n 5) 0.8) (t 1))
                       (cond ((= day last)
                              (list :stroke (plist-get palette :fg) :stroke-width 1.5))
                             ((and lo (<= lo day hi))
                              (list :stroke (plist-get palette :fg) :stroke-width 1 :stroke-opacity 0.45))))
                (push (list x y cell (format "%s: %d %s" (me/dashboard--day-string day) n
                                    (if (= n 1) "fechada" "fechadas")))
                      cells))
    (cons svg (nreverse cells))))

(defun me/dashboard--sprint-counts (counts sprint &optional sprints) ;> tasks closed in each of the last SPRINTS sprints, oldest first, the current one last
  "Return the tasks closed in each of the last SPRINTS (6) sprints.
COUNTS is the hash table of `me/dashboard--activity' and SPRINT the
\(FIRST . LAST) days of the current sprint.  Oldest first."
  (let ((first (me/dashboard--day-number (car sprint)))
        (length (1+ (- (me/dashboard--day-number (cdr sprint))
                       (me/dashboard--day-number (car sprint))))))
    (mapcar (lambda (back)
              (cl-loop for day from (- first (* back length)) below (- first (* (1- back) length))
                       sum (gethash day counts 0)))
            (number-sequence (1- (or sprints 6)) 0 -1))))

(defun me/dashboard--projects (data) ;> flat list of every project plist of DATA
  "Return all the projects of the dashboard DATA, area by area."
  (mapcan (lambda (a) (copy-sequence (plist-get a :projects))) (plist-get data :areas)))

(defun me/dashboard--totals (projects) ;> header numbers for PROJECTS: open / at-risk-or-late milestones, closed in sprint, waiting, projects without NEXT
  "Return a plist (:open :risk :sprint :wait :no-next) summing PROJECTS."
  (let ((open 0) (risk 0) (sprint 0) (wait 0) (no-next 0))
    (dolist (p projects)
      (cl-incf sprint (plist-get p :closed-sprint))
      (cl-incf wait (plist-get p :wait))
      (unless (or (plist-get p :next) (null (plist-get p :area))) (cl-incf no-next)) ;. files outside the areas (inbox) are not projects
      (dolist (m (plist-get p :milestones))
        (unless (eq (plist-get m :risk) 'done) (cl-incf open))
        (when (memq (plist-get m :risk) '(risk late)) (cl-incf risk))))
    (list :open open :risk risk :sprint sprint :wait wait :no-next no-next)))

(defun me/dashboard--crosscutting (data) ;> alist TAG → active tasks of every project carrying TAG, in `me/org-agenda-crosscutting-tags' order
  "Return ((TAG . TASKS) ...) for the cross-cutting tags that have tasks.
DATA is the plist from `me/dashboard-data'."
  (let ((projects (me/dashboard--projects data)) result)
    (dolist (tag me/org-agenda-crosscutting-tags)
      (let (tasks)
        (dolist (p projects)
          (dolist (task (plist-get p :tasks))
            (when (member tag (plist-get task :tags))
              (push (append (list :project (plist-get p :label)) task) tasks))))
        (when tasks (push (cons tag (nreverse tasks)) result))))
    (nreverse result)))

(defun me/dashboard--sum (projects key) ;> total of the numeric KEY over PROJECTS
  "Return the sum of KEY over the project plists PROJECTS."
  (apply #'+ (mapcar (lambda (p) (plist-get p key)) projects)))

(defun me/dashboard--front-layout (project) ;> fronts with their milestones; a front that is itself a milestone shows as one row
  "Return (ROWS . REST) for PROJECT.
Each of ROWS is (FRONT MILESTONES SELF): the milestones under FRONT and the
milestone that is the front itself, or nil.  REST lists the milestones that
no front claims."
  (let ((milestones (plist-get project :milestones)) placed rows)
    (dolist (front (plist-get project :fronts))
      (let* ((name (nth 0 front))
             (ms (seq-filter (lambda (m) (equal (plist-get m :front) name)) milestones))
             (self (seq-find (lambda (m) (and (null (plist-get m :front))
                                              (equal (plist-get m :title) name)))
                             milestones)))
        (setq placed (append placed ms (and self (list self))))
        (push (list front ms self) rows)))
    (cons (nreverse rows) (seq-remove (lambda (m) (memq m placed)) milestones))))

(defun me/dashboard--deadline-text (m) ;> "10-16 · faltam 3d", "10-10" once late or finished (the badge says how late), or "sem prazo"
  "Return the deadline and days left of the milestone plist M.
A finished or late milestone has its date only."
  (if-let* ((deadline (plist-get m :deadline)))
      (let ((left (me/dashboard--days-left deadline)))
        (if (or (eq (plist-get m :risk) 'done) (< left 0))
            (substring deadline 5)
          (format "%s · faltam %dd" (substring deadline 5) left)))
    "sem prazo"))

(defun me/dashboard--late-text (m) ;> "atrasado 48d"
  "Return the badge text of the late milestone plist M."
  (format "atrasado %dd" (- (me/dashboard--days-left (plist-get m :deadline)))))

(defun me/dashboard--open-text (m) ;> " · 2 abertas" under a finished milestone: one marked done may hide them
  "Return how many tasks are still open under the milestone plist M, or \"\"."
  (let ((open (- (plist-get m :total) (plist-get m :done))))
    (if (> open 0) (format " · %d %s" open (if (= open 1) "aberta" "abertas")) "")))

(defun me/dashboard--days-left (deadline) ;> whole days from today to DEADLINE, negative when past
  "Return the days between today and the \"YYYY-MM-DD\" DEADLINE."
  (- (me/dashboard--day-number deadline) (me/dashboard--day-number (me/dashboard--today))))

;; ---- dashboard buffer (magit-section + svg.el)

(defvar-local me/dashboard--targets nil ;> buffer-local hash: section value (string) → marker or file, read by RET
  "Where each dashboard row jumps to.")

(defun me/dashboard--risk-face (risk) ;> face for a risk state
  "Return the face used for the risk state RISK."
  (pcase risk ('late 'error) ('risk 'warning) (_ 'shadow))) ;. green is for finished work: on time, or with no deadline, asks for nothing

(defun me/dashboard--risk-color (risk) ;> hex colour for a risk state (ok when nil)
  "Return the colour of RISK from `me/panel-colors'."
  (alist-get (pcase risk ('risk 'wait) ('late 'late) ('done 'done) (_ 'plan))
             me/panel-colors))

(defun me/dashboard--target (key target) ;> remember where the row KEY jumps to; returns KEY so it doubles as the section value
  "Store TARGET under KEY in the buffer's jump table and return KEY."
  (when target (puthash key target me/dashboard--targets))
  key)

(defun me/dashboard--task-row (title marker &rest strings)
  "Return STRINGS joined, marked as the row of the task TITLE at MARKER.
The task keys read the mark, not the jump table: two tasks of one title
under a tag share a key there, and a write must not reach the wrong one."
  (propertize (apply #'concat strings) 'me/dashboard-task (cons title marker)))

(defun me/dashboard--tasks ()
  "Return the task of the row on this line, for the shared task keys."
  (when-let* ((task (get-text-property (line-beginning-position) 'me/dashboard-task)))
    (list task)))

(defconst me/dashboard-bar-column 48 ;> the text column where the front/milestone bars start, unless the window is narrow
  "Least column of the progress bars, in a window wide enough for it.")

(defvar me/dashboard--column me/dashboard-bar-column ;> the column of the bars in the buffer being drawn; :align-to keeps it straight whatever the glyph widths
  "Column of the progress bars, bound while the buffer is drawn.")

(defun me/dashboard--column (projects) ;> longest row title of PROJECTS, never past 60 columns short of the window
  "Return the column of the bars for the rows of PROJECTS.
It holds the longest title, is at least `me/dashboard-bar-column' and
leaves 60 columns of the window for the bar and what follows it.  In a
window too narrow for both it starts further left, but not before 26."
  (let ((longest 0))
    (dolist (project projects)
      (dolist (front (plist-get project :fronts))
        (setq longest (max longest (+ 6 (string-width (nth 0 front))))))
      (dolist (m (plist-get project :milestones))
        (setq longest (max longest (+ 10 (string-width (plist-get m :title))))))) ;. indent 6, "◆ " and the gap
    (max 26 (min (max me/dashboard-bar-column longest) (- (me/panel-columns) 60)))))

(defun me/dashboard--bar-image (done total color &optional height) ;> bar image, 120 px wide
  "Return the inline bar of DONE/TOTAL in COLOR, HEIGHT pixels tall."
  (me/panel-image
   (me/dashboard--bar-svg done total 120 (or height 10) color (plist-get (me/dashboard--palette) :track))))

(defun me/dashboard--line (indent title done total color &optional tail face) ;> "  title ····· [bar]  13/21  tail", bar at a fixed column
  "Return a row string indented by INDENT.
It holds TITLE in FACE, a progress bar in COLOR at the bar column,
DONE/TOTAL, then TAIL."
  (concat (make-string indent ?\s)
          (propertize (me/panel-fit title (- me/dashboard--column indent 2))
                      'face (or face 'default) 'font-lock-face (or face 'default))
          (me/panel-align me/dashboard--column)
          (me/dashboard--bar-image done total color)
          (format " %3d/%-3d" done total)
          (if tail (concat "  " tail) "")))

(defun me/dashboard--head-line (indent label face &optional done total color stats) ;> area/project heading: coloured name, bar right after it, then the numbers
  "Return a heading string indented by INDENT.
It holds LABEL in FACE, then with TOTAL a bar in COLOR, DONE/TOTAL and
STATS."
  (concat (make-string indent ?\s)
          (propertize label 'face face 'font-lock-face face)
          (when total
            (concat "  "
                    (when color (concat (me/dashboard--bar-image done total color 12) " "))
                    (propertize (format "%d/%d" done total) 'face 'default 'font-lock-face 'default)
                    (and stats (concat "  " stats))))))

(defun me/dashboard--signals (closed14 sprint wait &optional change) ;> "14d: 7 · sprint: 3 · saldo: +2 · em espera: 1", zeros left out
  "Return the signals of the counts CLOSED14, SPRINT and WAIT.
CHANGE is that of the open count since the base day of the balance."
  (propertize
   (string-join
    (delq nil (list (if (> closed14 0) (format "14d: %d" closed14) "nada fechado em 14 dias")
                    (and (> sprint 0) (format "sprint: %d" sprint))
                    (and change (/= change 0) (format "saldo: %+d" change))
                    (and (> wait 0) (format "em espera: %d" wait))))
    " · ")
   'face 'shadow 'font-lock-face 'shadow))

(defun me/dashboard--milestone-line (m indent) ;> milestone row: ◆ title, bar, deadline, days left, risk
  "Return the buffer row for the milestone plist M, indented by INDENT."
  (let* ((risk (plist-get m :risk))
         (face (me/dashboard--risk-face risk))
         (tail (concat (propertize (concat (me/dashboard--deadline-text m)
                                           (pcase risk
                                             ('risk " · ")
                                             ('late " ")
                                             ('done (concat " · concluído" (me/dashboard--open-text m)))
                                             (_ "")))
                                   'face face)
                       (pcase risk ;. the two states that ask for you are badges
                         ('risk (me/panel-badge "em risco" face))
                         ('late (me/panel-badge (me/dashboard--late-text m) face))
                         (_ ""))
                       (if-let* ((forecast (plist-get m :forecast)))
                           (propertize (concat " · " forecast) 'face 'shadow)
                         ""))))
    (me/dashboard--line indent (concat (let ((icon (me/panel-icon (alist-get 'milestone me/panel-type-icons))))
                                         (if (string-empty-p icon) "◆ " icon)) ;. the diamond where no icon can be drawn
                                       (plist-get m :title))
                        (plist-get m :done) (plist-get m :total)
                        (me/dashboard--risk-color risk)
                        tail)))

(defun me/dashboard--insert-milestone (label front m indent) ;> one milestone section; FRONT is nil for one that no front claims
  "Insert the row of the milestone M of FRONT in the project LABEL at INDENT."
  (magit-insert-section (milestone (me/dashboard--target (format "ms|%s|%s|%s" label (or front "") (plist-get m :title))
                                                         (plist-get m :marker))
                                   nil)
    (insert (me/dashboard--task-row
             (plist-get m :title) (plist-get m :marker)
             (me/dashboard--milestone-line m indent) "\n"))))

(defun me/dashboard--insert-front (label row) ;> a front section with the milestones of ROW under it
  "Insert the section of ROW, (FRONT MILESTONES SELF), of the project LABEL."
  (pcase-let* ((`(,front ,ms ,self) row)
               (name (nth 0 front)))
    (magit-insert-section (front (me/dashboard--target (format "front|%s|%s" label name) (nth 3 front)) nil)
      (magit-insert-heading
        (if self
            (me/dashboard--milestone-line self 4)
          (me/dashboard--line 4 (me/dashboard--shown name) (nth 1 front) (nth 2 front)
                              (if (me/dashboard--finished-p (nth 1 front) (nth 2 front))
                                  (me/dashboard--risk-color 'done)
                                "#8a8f98"))))
      (dolist (m ms)
        (me/dashboard--insert-milestone label name m 6)))))

(defun me/dashboard--milestone-done-p (m) ;> true when the milestone plist M is finished
  "Non-nil when the milestone plist M is finished."
  (eq (plist-get m :risk) 'done))

(defun me/dashboard--split (layout) ;> (OPEN . DONE): the rows of LAYOUT still worked on, and the finished fronts and milestones
  "Split LAYOUT, from `me/dashboard--front-layout', in open and finished.
Return (OPEN . DONE).  OPEN is (ROWS . LOOSE) as in LAYOUT, without what
is finished.  DONE is (ROWS . MILESTONES): the fronts with all done and no
unfinished milestone under them, and each other finished milestone as
\(FRONT-NAME . MILESTONE)."
  (let (open closed milestones)
    (pcase-dolist (`(,front ,ms ,self) (car layout))
      (if (and (if self
                   (me/dashboard--milestone-done-p self)
                 (me/dashboard--finished-p (nth 1 front) (nth 2 front)))
               (seq-every-p #'me/dashboard--milestone-done-p ms))
          (push (list front ms self) closed)
        (dolist (m (seq-filter #'me/dashboard--milestone-done-p ms))
          (push (cons (nth 0 front) m) milestones))
        (push (list front (seq-remove #'me/dashboard--milestone-done-p ms) self) open)))
    (dolist (m (seq-filter #'me/dashboard--milestone-done-p (cdr layout)))
      (push (cons nil m) milestones))
    (cons (cons (nreverse open) (seq-remove #'me/dashboard--milestone-done-p (cdr layout)))
          (cons (nreverse closed) (nreverse milestones)))))

(defun me/dashboard--burn-up (series used) ;> the burn-up at the end of a project heading, never cut by the edge of the window
  "Return the image SERIES for a heading that has USED characters already.
Without room for both, its label is left out, and then the image too."
  (let ((room (- (me/panel-columns) used 2 10)) ;. two spaces, and an image of 100 px: about 10 characters at any text scale
        (label "evolução "))
    (if (< room 0)
        ""
      (concat "  "
              (and (>= room (length label))
                   (propertize label 'face 'shadow 'font-lock-face 'shadow))
              (me/panel-image series)))))

(defun me/dashboard--insert-project (project) ;> project section: heading with signals and burn-up, next action, open work, then the finished one folded
  "Insert the section of PROJECT."
  (let* ((label (plist-get project :label))
         (key (me/dashboard--target (format "project|%s" label) (plist-get project :file)))
         (next (plist-get project :next))
         (series (and (not (plist-get project :mixed)) ;. the history counts every scope of the file
                      (me/dashboard--sparkline-svg (me/dashboard--history label) 100 14))))
    (pcase-let ((`((,open . ,loose) . (,closed . ,milestones))
                 (me/dashboard--split (me/dashboard--front-layout project))))
      (magit-insert-section (project key nil)
        (magit-insert-heading
          (let ((heading
                 (concat
                  (me/dashboard--head-line
                   2 (me/dashboard--shown label) 'me/panel-name (plist-get project :done) (plist-get project :total)
                   (me/dashboard--risk-color nil)
                   (me/dashboard--signals (plist-get project :closed14) (plist-get project :closed-sprint)
                                          (plist-get project :wait) (me/dashboard--change (list project))))
                  (and (not next) (plist-get project :area) ;. files outside the areas (inbox) are not projects
                       (propertize "  sem NEXT" 'face 'warning 'font-lock-face 'warning)))))
            (concat heading
                    (and series ;. the bar counts as one character and takes 12
                         (me/dashboard--burn-up series (+ (string-width heading) 11))))))
        (when next
          (magit-insert-section (next (me/dashboard--target (format "next|%s" label) (plist-get next :marker)) nil)
            (insert (me/dashboard--task-row
                     (plist-get next :title) (plist-get next :marker)
                     "    " (propertize "NEXT" 'face 'success) " "
                     (plist-get next :title) "\n"))))
        (dolist (row open)
          (me/dashboard--insert-front label row))
        (dolist (m loose) ;. milestones that are themselves a front
          (me/dashboard--insert-milestone label nil m 4))
        (when (or closed milestones)
          (magit-insert-section (finished (format "finished|%s" label) t)
            (magit-insert-heading
              (propertize (format "    concluídos %d"
                                  (+ (length milestones)
                                     (apply #'+ (mapcar (lambda (row) (1+ (length (nth 1 row)))) closed))))
                          'face 'shadow 'font-lock-face 'shadow))
            (dolist (row closed)
              (me/dashboard--insert-front label row))
            (pcase-dolist (`(,front . ,m) milestones)
              (me/dashboard--insert-milestone label front m 6))))))))

(defvar-local me/dashboard--areas nil ;> labels of the areas the buffer shows (a); nil shows all
  "Labels of the areas this dashboard buffer shows; nil shows every area.")

(defun me/dashboard--visible (data) ;> DATA cut down to the areas of the filter, so totals, timeline and tags follow it
  "Return DATA with only the areas named in `me/dashboard--areas'.
Without a filter return DATA itself."
  (if me/dashboard--areas
      (plist-put (copy-sequence data) :areas
                 (seq-filter (lambda (area) (member (plist-get area :label) me/dashboard--areas))
                             (plist-get data :areas)))
    data))

(defun me/dashboard--header (data) ;> title, sprint and totals in the header line: they stay in place while the buffer scrolls
  "Show the title, the sprint and the totals of DATA in the header line."
  (let ((totals (me/dashboard--totals (me/dashboard--projects data)))
        (sprint (plist-get data :sprint)))
    (me/panel-header
     (propertize "Dashboard" 'face 'bold)
     (and me/dashboard--areas ;. a filter is on: the numbers after it are of these areas only
          (concat "   " (propertize (concat "áreas: " (mapconcat #'me/dashboard--shown me/dashboard--areas ", "))
                                    'face 'warning)))
     "   " ;. what asks for you comes first and the dates last: a narrow window cuts the end
     (propertize (format "em risco ou atrasados %d" (plist-get totals :risk)) ;. the count that asks for you stands out
                 'face (and (> (plist-get totals :risk) 0) 'warning)) ;. [fix]: not `default', which `text-scale-adjust' remaps: the count would be bigger than the rest of the header
     (format " · marcos abertos %d · sem NEXT %d · em espera %d · fechadas na sprint %d"
             (plist-get totals :open) (plist-get totals :no-next)
             (plist-get totals :wait) (plist-get totals :sprint))
     (and sprint (format "   sprint %s → %s" (car sprint) (cdr sprint)))
     "   " (plist-get data :today))))

(defun me/dashboard--insert-timeline (data) ;> timeline image plus the undated milestones listed underneath
  "Insert the timeline section of DATA."
  (let* ((milestones (mapcan (lambda (p) (copy-sequence (plist-get p :milestones)))
                             (me/dashboard--projects data)))
         (image (me/dashboard--timeline-svg milestones (min 880 (* 10 (- (me/panel-columns) 4))) ;. 10 px of an image are about one character, at any text scale: a narrow window gets a narrower timeline
                                             (plist-get data :today) (plist-get data :sprint)))
         (undated (seq-filter (lambda (m) (and (null (plist-get m :deadline))
                                               (not (eq (plist-get m :risk) 'done))))
                              milestones)))
    (when (or image undated)
      (magit-insert-section (timeline "timeline" nil)
			    (magit-insert-heading (propertize (concat (me/panel-icon ?\U000f066c) "Linha do tempo") ;. nf-md-chart_gantt
						      'face 'me/panel-section 'font-lock-face 'me/panel-section))
			    (when image (insert "  " (me/panel-image image) "\n"))
			    (dolist (m undated)
			      (insert (propertize "  sem prazo: " 'face 'shadow) (plist-get m :title) "\n"))
			    (insert "\n")))))

(defun me/dashboard--heatmap-image (svg cells) ;> the heatmap as an image whose squares answer the mouse: a tooltip with the day and its count
  "Return a space displaying SVG, with a tooltip for each of CELLS.
CELLS is the list `me/dashboard--heatmap-svg' returns with SVG."
  (me/panel-image svg (mapcar (pcase-lambda (`(,x ,y ,size ,text))
                                `((rect . ((,x . ,y) . (,(+ x size) . ,(+ y size))))
                                  ,text (help-echo ,text)))
                              cells)))

(defun me/dashboard--insert-balance (balance &optional no-forecast) ;> the two lines of the BALANCE: what came in and out, and when the debt ends
  "Insert the lines of BALANCE, from `me/dashboard--balance'.
A part that does not fit the window goes to the next line.
With NO-FORECAST, the line of the forecast is left out."
  (let* ((cancelled (plist-get balance :cancelled))
         (mixed (plist-get balance :left-out))
         (label (format "  saldo desde %s  " (me/dashboard--short-day (plist-get balance :from))))
         (column (string-width label))
         (parts (delq nil (list (format "entraram %d" (plist-get balance :in))
                                (format "fechadas %d" (plist-get balance :closed))
                                (and (> cancelled 0) (format "canceladas %d" cancelled))
                                (format "abertas %d → %d" (plist-get balance :before) (plist-get balance :open))
                                (and (> mixed 0) (format "fora %d %s" mixed
                                                         (if (= mixed 1) "arquivo misto" "arquivos mistos"))))))
         (width column))
    (insert (propertize label 'face 'shadow) (car parts))
    (cl-incf width (string-width (car parts)))
    (dolist (part (cdr parts))
      (if (< (+ width 3 (string-width part)) (me/panel-columns))
          (progn (insert " · " part)
                 (cl-incf width (+ 3 (string-width part))))
        (insert "\n" (make-string column ?\s) part) ;. a narrow window: under the numbers
        (setq width (+ column (string-width part)))))
    (insert "\n")
    (when-let* (((not no-forecast))
                (forecast (me/dashboard--debt-forecast balance)))
      (insert (propertize "  previsão           " 'face 'shadow) forecast "\n"))))

(defun me/dashboard--insert-activity (data) ;> heatmap of the tasks closed per day, the count of each of the last sprints and the balance
  "Insert the activity section of DATA: heatmap, sprint counts and balance."
  (let* ((counts (me/dashboard--activity (me/dashboard--projects data)))
         (sprint (plist-get data :sprint))
         (balance (me/dashboard--balance (me/dashboard--projects data))))
    (when (or (> (hash-table-count counts) 0) balance)
      (pcase-let ((`(,svg . ,cells) (me/dashboard--heatmap-svg counts (plist-get data :today) sprint)))
        (magit-insert-section (activity "activity" nil)
          (magit-insert-heading
            (propertize (concat (me/panel-icon ?\U000f00ef) "Atividade") ;. nf-md-calendar_check
                        'face 'me/panel-section 'font-lock-face 'me/panel-section)
            (propertize (format "  tasks fechadas por dia, %d semanas" me/dashboard-heatmap-weeks)
                        'face 'shadow))
          (insert "  " (me/dashboard--heatmap-image svg cells) "\n")
          (when sprint
            (let ((closed (me/dashboard--sprint-counts counts sprint)))
              (insert (propertize "  fechadas por sprint  " 'face 'shadow)
                      (mapconcat #'number-to-string (butlast closed) " · ")
                      (propertize " · agora " 'face 'shadow)
                      (propertize (number-to-string (car (last closed))) 'face 'bold)
                      "\n")))
          (when balance (me/dashboard--insert-balance balance))
          (insert "\n"))))))

(defun me/dashboard--insert-crosscutting (data) ;> one section per cross-cutting tag listing its active tasks
  "Insert the cross-cutting tag sections of DATA."
  (dolist (group (me/dashboard--crosscutting data))
    (magit-insert-section (tag (format "tag|%s" (car group)) nil)
			  (magit-insert-heading (propertize (concat (me/panel-icon ?\U000f04fc) (format "#%s" (car group))) 'face 'bold) ;. nf-md-tag_outline
						(propertize (format "  %d %s" (length (cdr group)) (if (cdr (cdr group)) "tasks" "task"))
                    'face 'shadow))
			  (dolist (task (cdr group))
			    (magit-insert-section (task (me/dashboard--target (format "task|%s|%s" (car group) (plist-get task :title))
									      (plist-get task :marker)) nil)
						  (insert (me/dashboard--task-row
							   (plist-get task :title) (plist-get task :marker)
							   (format "    %-5s %s " (plist-get task :state) (plist-get task :title))
							   (propertize (format "(%s)" (me/dashboard--shown (plist-get task :project))) 'face 'shadow) "\n"))))
			  (insert "\n"))))

(defun me/dashboard--insert-area (area) ;> area section: its name, with the sum of its projects when they are several
  "Insert the section of AREA and of its projects."
  (let ((projects (plist-get area :projects)))
    (magit-insert-section (area (format "area|%s" (plist-get area :label)) nil)
      (magit-insert-heading
        (apply #'me/dashboard--head-line 0 (me/dashboard--shown (plist-get area :label)) 'me/panel-section
               (and (cdr projects) ;. one project: its heading says the numbers
                    (list (me/dashboard--sum projects :done) (me/dashboard--sum projects :total) nil
                          (me/dashboard--signals (me/dashboard--sum projects :closed14)
                                                 (me/dashboard--sum projects :closed-sprint)
                                                 (me/dashboard--sum projects :wait)
                                                 (me/dashboard--change projects))))))
      (mapc #'me/dashboard--insert-project projects)
      (insert "\n"))))

(defun me/dashboard-refresh (&optional data) ;> rebuild the buffer from the current files; folds and point survive
  "Rebuild the dashboard in the current buffer from DATA or a fresh scan."
  (interactive)
  (let* ((inhibit-read-only t)
         (data (me/dashboard--visible (or data (me/dashboard-data me/panel-scope))))) ;. the daily snapshot was taken before, over every area
    (me/panel-keeping-point
      (clrhash me/dashboard--targets)
      (erase-buffer)
      (let ((me/dashboard--column (me/dashboard--column (me/dashboard--projects data))))
        (magit-insert-section (dashboard nil nil)
          (me/dashboard--header data)
          (me/dashboard--insert-timeline data)
          (dolist (area (plist-get data :areas))
            (me/dashboard--insert-area area))
          (me/dashboard--insert-activity data)
          (me/dashboard--insert-crosscutting data)))
      (let ((pos (point-min))) ;; font-lock refontifies this buffer from `font-lock-face', so mirror every plain `face'
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'face nil (point-max)))
                (face (get-text-property pos 'face)))
            (when (and face (not (get-text-property pos 'font-lock-face)))
              (put-text-property pos next 'font-lock-face face))
            (setq pos next)))))
    (let ((magit-section-cache-visibility nil)) ;. [fix]: magit-section only records HIDE; the folds are drawn by a show pass from the root, which magit-mode runs after its own refresh
      (magit-section-show magit-root-section)))
  (me/panel-show-marks))

(defun me/dashboard-filter-area () ;> / a: show only some areas (hide Home before sharing the screen), as the checkboxes of the HTML page do
  "Ask for the areas to show, separated by commas; an empty answer shows all.
The totals, the timeline and the tag sections follow the areas shown."
  (interactive)
  (let* ((data (me/dashboard-data me/panel-scope))
         (names (mapcar (lambda (area)
                          (let ((label (plist-get area :label)))
                            (cons (me/dashboard--shown label) label)))
                        (plist-get data :areas))))
    (setq me/dashboard--areas
          (mapcar (lambda (name) (cdr (assoc name names)))
                  (completing-read-multiple "Áreas (vazio = todas): " names nil t)))
    (me/dashboard-refresh data)))

(defun me/dashboard-clear () ;> c: every area again; the scope stays
  "Show every area of the dashboard again."
  (interactive)
  (setq me/dashboard--areas nil)
  (me/dashboard-refresh))

(defun me/dashboard-visit () ;> the visit function: RET, o and SPC choose the window
  "Show the org heading, or the file, behind the dashboard row at point."
  (interactive)
  (let* ((section (magit-current-section))
         (target (and section (gethash (oref section value) me/dashboard--targets))))
    (cond ((markerp target)
           (pop-to-buffer (marker-buffer target))
           (widen)
           (goto-char target)
           (org-fold-show-context 'agenda)
           (recenter))
          ((stringp target) (pop-to-buffer (find-file-noselect target)))
          (t (user-error "Nada para abrir aqui")))))

(transient-define-prefix me/dashboard-filters () ;> / in the dashboard
  "Filtros do dashboard."
  [["Filtros"
    ("a" "áreas a mostrar" me/dashboard-filter-area)]])

(transient-define-prefix me/dashboard-verbs () ;> x in the dashboard
  "Comandos que só o dashboard tem."
  [["Dashboard"
    ("e" "exportar em HTML" me/dashboard-export)]])

(define-derived-mode me/dashboard-mode magit-section-mode "Dashboard" ;> read-only panel of projects, milestones and risk
  "Major mode of the `*Dashboard*' buffer.
The keys are those of every panel (`me/panel-mode').  Of its own it has
the areas to show, \\`/ a' (`me/dashboard-filter-area'), and the export,
\\`x e' (`me/dashboard-export').  The totals stay in the header line."
  (setq-local me/dashboard--targets (make-hash-table :test 'equal)
              me/panel-visit-function #'me/dashboard-visit
              me/panel-filter-menu 'me/dashboard-filters
              me/panel-clear-function #'me/dashboard-clear
              me/panel-verb-menu 'me/dashboard-verbs
              me/panel-task-function #'me/dashboard--tasks
              me/panel-marks-function #'me/panel-show-marks
              me/panel-redraw-function #'me/dashboard-refresh) ;. the bars are scaled for one font and the timeline made for one width
  (me/panel-mode 1))

(autoload 'me/board "me-board" nil t) ;> the task board lives in me-board.el of this package; v b opens it

;;;###autoload
(defun me/dashboard () ;> open (or refresh) the *Dashboard* buffer
  "Show the project dashboard."
  (interactive)
  (require 'magit-section)
  (require 'svg)
  (let ((buffer (get-buffer-create "*Dashboard*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'me/dashboard-mode) (me/dashboard-mode)))
    (pop-to-buffer-same-window buffer) ;. before the drawing, which is made for the width of its window
    (let ((data (me/dashboard-data me/panel-scope)))
      (me/dashboard--record data) ;. a snapshot per day: opening the dashboard is the trigger, `g' is not
      (me/dashboard-refresh data))))

(defun me/org-milestone-finished-p (milestone) ;> true when marked done, or with TODO descendants all done
  "Return non-nil when the milestone plist MILESTONE is finished."
  (or (plist-get milestone :closed)
      (me/dashboard--finished-p (plist-get milestone :done) (plist-get milestone :total))))

(defun me/org-agenda-group-key (item) ;> org-super-agenda :auto-map key: "Area / Project / outline path" of the agenda ITEM
  "Return the group header for agenda ITEM.
Built from its file's category and outline path."
  (when-let* ((marker (get-text-property 0 'org-marker item)))
    (with-current-buffer (marker-buffer marker)
      (org-with-wide-buffer
       (goto-char marker)
       (let* ((cat (me/org-agenda-category-for-file (buffer-file-name (org-base-buffer (current-buffer)))))
              (parent (and cat (assoc (nth 5 cat) (me/org-agenda--categories))))
              (head (cond (parent (list (nth 1 parent) (nth 1 cat)))
                          (cat (list (nth 1 cat)))
                          (t (list (org-get-category))))))
         (mapconcat #'identity (append head (org-get-outline-path)) " / "))))))

(defun me/org-agenda-skip-finished-milestone () ;> agenda skip function: hide a milestone whose TODO descendants are all done
  "Return the next heading's position if the milestone at point is finished.
Return nil otherwise."
  (let ((progress (me/org-milestone-progress)))
    (when (me/dashboard--finished-p (car progress) (cdr progress))
      (save-excursion (or (outline-next-heading) (point-max))))))

;;;###autoload
(defun me/org-agenda-milestone-prefix () ;> %(…) prefix for milestone lines: "done/total  dd/mm", "—" when undated
  "Return \"DONE/TOTAL DEADLINE\" for the milestone heading at point."
  (let ((progress (me/org-milestone-progress))
        (deadline (me/org-milestone--date "DEADLINE")))
    (format "%2d/%-2d %s" (car progress) (cdr progress)
            (if deadline
                (format-time-string "%d/%m" (date-to-time (concat deadline " 00:00")))
              "  —  "))))

;;;###autoload
(defun me/org-agenda-toggle-group () ;> TAB on a super-agenda group header: hide/show the task lines under it
  "Collapse or expand the group whose header line is at point."
  (interactive)
  (if (save-excursion (forward-line 1) (invisible-p (point)))
      (outline-show-subtree)
    (outline-hide-subtree)))

;;;###autoload
(defun me/org-agenda-dashboard-setup () ;> finalize hook: outline folding in the Dashboard buffer only (agenda redo resets it)
  "Enable header folding when the current agenda buffer is the Dashboard."
  (when (equal (buffer-name) "*Org Agenda: Dashboard*")
    (setq-local outline-regexp "^ [^ ]" ;. a group header is the only line starting with exactly one space
                outline-level (lambda () 1))
    (outline-minor-mode 1)))

;;;###autoload
(defun me/org-agenda-dashboard-entries () ;> the "D" Dashboard entry of org-agenda-custom-commands, as a one-element list
  "Build the Dashboard `org-agenda-custom-commands' entry.
Blocks: upcoming milestones, active tasks grouped by outline path, and one
block per tag in `me/org-agenda-crosscutting-tags'."
  (list
   `("D" "Dashboard"
     ((tags "milestone"
            ((org-agenda-overriding-header "Próximos marcos")
             (org-agenda-skip-function 'me/org-agenda-skip-finished-milestone)
             (org-agenda-sorting-strategy '(ts-up))
             (org-agenda-prefix-format '((tags . "  %-10:c %(me/org-agenda-milestone-prefix) ")))))
      (todo "TODO|NEXT|WAIT"
            ((org-agenda-overriding-header "Tasks ativas")
             (org-super-agenda-groups '((:auto-map me/org-agenda-group-key)))
             (org-agenda-sorting-strategy '(priority-down todo-state-up))))
      ,@(mapcar (lambda (tag)
                  `(tags-todo ,tag
                              ((org-agenda-overriding-header ,(format "Tag: %s" tag))
                               (org-super-agenda-groups nil))))
                me/org-agenda-crosscutting-tags))
     ((org-agenda-buffer-name "*Org Agenda: Dashboard*")))))

;; ---- dashboard HTML block: `#+BEGIN: me-dashboard' emits one export block from the same model as the buffer

(defun me/dashboard--html-svg (svg) ;> SVG object → inline <svg> markup (no file written)
  "Return the XML text of the svg object SVG."
  (with-temp-buffer (svg-print svg) (buffer-string)))

(defun me/dashboard--esc (text) ;> HTML-escape TEXT
  "Return TEXT escaped for HTML."
  (xml-escape-string (or text "")))

(defconst me/dashboard-html-style ;> scoped under .me-dashboard so it coexists with the export theme; colours inherit from the theme
  (concat
   (apply #'format ".me-dashboard{--line:#8884;--soft:#8881;--ok:%s;--risk:%s;--late:%s;--done:%s}\n"
          (mapcar #'cdr me/panel-colors))
   ".me-dashboard [hidden]{display:none!important}
.me-dashboard svg{vertical-align:middle;max-width:100%}
.me-dashboard .md-filter{margin:0 0 1rem;display:flex;flex-wrap:wrap;gap:1rem;font-size:.9em}
.me-dashboard .md-kpis{display:grid;grid-template-columns:repeat(auto-fit,minmax(130px,1fr));gap:.75rem;margin-bottom:1.5rem}
.me-dashboard .md-kpi{border:1px solid var(--line);background:var(--soft);border-radius:8px;padding:.6rem .8rem}
.me-dashboard .md-kpi b{display:block;font-size:1.7em;line-height:1.1}
.me-dashboard .md-kpi small{opacity:.7}
.me-dashboard .md-area>h2{margin:1.5rem 0 .5rem}
.me-dashboard .md-card{border:1px solid var(--line);background:var(--soft);border-radius:10px;padding:.8rem 1rem;margin:0 0 1rem}
.me-dashboard .md-head{display:flex;gap:1rem;align-items:center}
.me-dashboard .md-head h3{margin:0}
.me-dashboard .md-sig{font-size:.85em;opacity:.75}
.me-dashboard .md-next{margin:.5rem 0;font-size:.9em}
.me-dashboard .md-warn{color:var(--risk)}
.me-dashboard .md-row{display:grid;grid-template-columns:minmax(10rem,1fr) 170px 4.5rem minmax(7rem,auto);gap:.6rem;align-items:center;padding:.15rem 0;font-size:.92em}
.me-dashboard details>summary{cursor:pointer}
.me-dashboard details.md-front>summary.md-row{list-style:none}
.me-dashboard details.md-front>summary.md-row::before{content:'▸';position:absolute;margin-left:-1rem;opacity:.5}
.me-dashboard details.md-front[open]>summary.md-row::before{content:'▾'}
.me-dashboard .md-badge{border-radius:99px;padding:0 .5rem;font-size:.8em;border:1px solid currentColor}
.me-dashboard .md-risk{color:var(--risk)}.me-dashboard .md-late{color:var(--late)}
.me-dashboard .md-ok{color:var(--ok)}.me-dashboard .md-done{color:var(--done)}
.me-dashboard ul.md-tasks{list-style:none;margin:.3rem 0 .6rem 1rem;padding:0;font-size:.88em}
.me-dashboard ul.md-tasks li{padding:.1rem 0}
.me-dashboard .md-st{display:inline-block;min-width:3.2rem;opacity:.7;font-size:.85em}
.me-dashboard .md-path{opacity:.55;font-size:.85em}
.me-dashboard .md-timeline{margin:0 0 1rem;overflow-x:auto}")
  "CSS of the dashboard export block.")

(defconst me/dashboard-html-script ;> area filter: unticking an area hides its [data-area] elements and recomputes the KPI totals from the visible cards
  "(function(){document.querySelectorAll('.me-dashboard').forEach(function(r){
var boxes=r.querySelectorAll('.md-filter input');
function upd(){var on={},t={open:0,risk:0,sprint:0,wait:0,nonext:0};
boxes.forEach(function(b){on[b.value]=b.checked});
r.querySelectorAll('[data-area]').forEach(function(e){e.hidden=!on[e.dataset.area]});
r.querySelectorAll('.md-card').forEach(function(c){if(!c.hidden)for(var k in t)t[k]+=+c.dataset[k]});
for(var k in t){var e=r.querySelector('[data-total=\"'+k+'\"]');if(e)e.textContent=t[k]}}
boxes.forEach(function(b){b.addEventListener('change',upd)});upd()})})();"
  "Inline script of the dashboard export block.")

(defun me/dashboard--html-tasks (tasks) ;> <ul> of active TASKS with state, priority and the outline path below the front
  "Return the HTML list of TASKS."
  (concat "<ul class=\"md-tasks\">"
          (mapconcat
           (lambda (task)
             (let ((rest (cdr (plist-get task :path))))
               (format "<li data-area=\"%s\"><span class=\"md-st\">%s</span>%s%s%s</li>"
                       (me/dashboard--esc (plist-get task :area))
                       (plist-get task :state)
                       (if (plist-get task :priority) (format "[#%c] " (plist-get task :priority)) "")
                       (me/dashboard--esc (plist-get task :title))
                       (if rest (format " <span class=\"md-path\">%s</span>"
                                        (me/dashboard--esc (mapconcat #'identity rest " › ")))
                         ""))))
           tasks "")
          "</ul>"))

(defun me/dashboard--html-row (title done total color tail) ;> grid row: title, bar, done/total, tail
  "Return one progress row: TITLE, bar for DONE of TOTAL in COLOR, then TAIL."
  (concat (format "<span>%s</span>" title)
          (me/dashboard--html-svg (me/dashboard--bar-svg done total 160 10 color))
          (format "<span>%d/%d</span>" done total)
          (format "<span>%s</span>" (or tail ""))))

(defun me/dashboard--html-deadline (m) ;> "10-16 · 3d left [at risk]" for milestone M
  "Return the deadline, days left and risk badge of the milestone plist M as HTML."
  (let ((risk (plist-get m :risk)))
    (format "%s%s"
            (me/dashboard--deadline-text m)
            (pcase risk
              ('risk " <span class=\"md-badge md-risk\">em risco</span>")
              ('late (format " <span class=\"md-badge md-late\">%s</span>" (me/dashboard--late-text m)))
              ('done (concat " <span class=\"md-badge md-done\">concluído</span>"
                             (me/dashboard--open-text m)))
              (_ "")))))

(defun me/dashboard--html-milestone (m) ;> milestone row with deadline, days left and risk badge
  "Return the HTML row of the milestone plist M."
  (format "<div class=\"md-row\">%s</div>"
          (me/dashboard--html-row
           (concat "◆ " (me/dashboard--esc (plist-get m :title)))
           (plist-get m :done) (plist-get m :total) (me/dashboard--risk-color (plist-get m :risk))
           (me/dashboard--html-deadline m))))

(defun me/dashboard--html-project (project) ;> one card: ring, signals, next action, rows, sparkline, task lists
  "Return the HTML card of PROJECT."
  (let* ((label (plist-get project :label))
         (area (or (plist-get project :area) "Other"))
         (done (plist-get project :done)) (total (plist-get project :total))
         (milestones (plist-get project :milestones))
         (worst (cond ((seq-find (lambda (m) (eq (plist-get m :risk) 'late)) milestones) 'late)
                      ((seq-find (lambda (m) (eq (plist-get m :risk) 'risk)) milestones) 'risk)
                      ((me/dashboard--finished-p done total) 'done)))
         (totals (me/dashboard--totals (list project)))
         (colors (me/dashboard--palette t))
         (tasks (mapcar (lambda (task) (append (list :area area) task)) (plist-get project :tasks)))
         (layout (me/dashboard--front-layout project)))
    (concat
     (format "<article class=\"md-card\" data-area=\"%s\" data-open=\"%d\" data-risk=\"%d\" data-sprint=\"%d\" data-wait=\"%d\" data-nonext=\"%d\">\n"
             (me/dashboard--esc area) (plist-get totals :open) (plist-get totals :risk)
             (plist-get totals :sprint) (plist-get totals :wait) (plist-get totals :no-next))
     (format "<div class=\"md-head\">%s<div><h3>%s</h3><div class=\"md-sig\">fechadas em 14d %d · na sprint %d · em espera %d</div></div></div>\n"
             (me/dashboard--html-svg (me/dashboard--ring-svg done total 64 (me/dashboard--risk-color worst)
                                                             (plist-get colors :track) "currentColor"))
             (me/dashboard--esc (me/dashboard--shown label))
             (plist-get project :closed14) (plist-get project :closed-sprint) (plist-get project :wait))
     (cond ((plist-get project :next)
            (format "<div class=\"md-next\">próxima: %s</div>\n" (me/dashboard--esc (plist-get (plist-get project :next) :title))))
           ((plist-get project :area) "<div class=\"md-next md-warn\">sem NEXT</div>\n")
           (t ""))
     (mapconcat
      (pcase-lambda (`(,front ,ms ,self))
        (let* ((name (nth 0 front))
               (mine (seq-filter (lambda (task) (equal (or (car (plist-get task :path)) me/dashboard--loose-label) name)) tasks))
               (row (and self (plist-get self :title))))
          (concat
           (if mine
               (format "<details class=\"md-front\"><summary class=\"md-row\">%s</summary>%s</details>\n"
                       (me/dashboard--html-row (me/dashboard--esc (or row (me/dashboard--shown name))) (nth 1 front) (nth 2 front)
                                               (me/dashboard--risk-color (and self (plist-get self :risk)))
                                               (and self (me/dashboard--html-deadline self)))
                       (me/dashboard--html-tasks mine))
             (format "<div class=\"md-row\">%s</div>\n"
                     (me/dashboard--html-row (me/dashboard--esc (me/dashboard--shown name)) (nth 1 front) (nth 2 front)
                                             (me/dashboard--risk-color nil) nil)))
           (mapconcat (lambda (m) (concat (me/dashboard--html-milestone m) "\n")) ms ""))))
      (car layout) "")
     (mapconcat (lambda (m) (concat (me/dashboard--html-milestone m) "\n")) (cdr layout) "")
     (if-let* (((not (plist-get project :mixed))) ;. the history counts every scope of the file
               (series (me/dashboard--sparkline-svg (me/dashboard--history label) 160 28 nil colors)))
         (format "<div class=\"md-sig\">evolução %s</div>\n" (me/dashboard--html-svg series))
       "")
     (if tasks
         (format "<details><summary>tasks ativas (%d)</summary>%s</details>\n" (length tasks)
                 (mapconcat
                  (lambda (group)
                    (format "<h4>%s</h4>%s" (me/dashboard--esc (me/dashboard--shown (car group))) (me/dashboard--html-tasks (cdr group))))
                  (let (groups)
                    (dolist (task tasks)
                      (let* ((front (or (car (plist-get task :path)) me/dashboard--loose-label))
                             (cell (assoc front groups)))
                        (if cell (setcdr cell (append (cdr cell) (list task)))
                          (setq groups (append groups (list (list front task)))))))
                    groups)
                  ""))
       "")
     "</article>\n")))

(defun me/dashboard--html (data) ;> the whole export block body for DATA
  "Return the HTML of the dashboard DATA."
  (let* ((areas (plist-get data :areas))
         (projects (me/dashboard--projects data))
         (totals (me/dashboard--totals projects))
         (today (plist-get data :today))
         (sprint (plist-get data :sprint))
         (colors (me/dashboard--palette t))
         (all (mapcan (lambda (p) (copy-sequence (plist-get p :milestones))) projects))
         (range (and (seq-find (lambda (m) (plist-get m :deadline)) all)
                     (me/dashboard--timeline-range all today))))
    (concat
     (format "<div class=\"me-dashboard\">\n<style>%s</style>\n" me/dashboard-html-style)
     (format "<p class=\"md-sig\">%s%s%s</p>\n" today
             (if sprint (format " · sprint %s → %s" (car sprint) (cdr sprint)) "")
             (if-let* ((scope (plist-get data :scope))) ;. the page says it is not the whole of the work
                 (format " · escopo: %s" (me/dashboard--esc scope))
               ""))
     "<div class=\"md-filter\">"
     (mapconcat (lambda (a) (format "<label><input type=\"checkbox\" value=\"%s\" checked> %s</label>"
                                    (me/dashboard--esc (plist-get a :label))
                                    (me/dashboard--esc (me/dashboard--shown (plist-get a :label)))))
                areas "")
     "</div>\n<div class=\"md-kpis\">"
     (mapconcat (lambda (k) (format "<div class=\"md-kpi\"><b data-total=\"%s\">%d</b><small>%s</small></div>"
                                    (car k) (plist-get totals (nth 1 k)) (nth 2 k)))
                '(("open" :open "marcos abertos") ("risk" :risk "em risco ou atrasados")
                  ("sprint" :sprint "fechadas na sprint") ("wait" :wait "em espera")
                  ("nonext" :no-next "sem NEXT"))
                "")
     "</div>\n"
     (mapconcat
      (lambda (area)
        (let* ((label (plist-get area :label))
               (ms (mapcan (lambda (p) (copy-sequence (plist-get p :milestones))) (plist-get area :projects)))
               (image (me/dashboard--timeline-svg ms 880 today sprint colors range)))
          (format "<section class=\"md-area\" data-area=\"%s\"><h2>%s</h2>\n%s%s</section>\n"
                  (me/dashboard--esc label) (me/dashboard--esc (me/dashboard--shown label))
                  (if image (format "<div class=\"md-timeline\">%s</div>\n" (me/dashboard--html-svg image)) "")
                  (mapconcat #'me/dashboard--html-project (plist-get area :projects) ""))))
      areas "")
     (mapconcat
      (lambda (group)
        (format "<section><h2>#%s</h2>%s</section>\n" (me/dashboard--esc (car group))
                (me/dashboard--html-tasks
                 (mapcar (lambda (task)
                           (let ((p (seq-find (lambda (p) (equal (plist-get p :label) (plist-get task :project))) projects)))
                             (append (list :area (or (plist-get p :area) "Other")) task)))
                         (cdr group)))))
      (me/dashboard--crosscutting data) "")
     (format "<script>%s</script>\n</div>" me/dashboard-html-script))))

(defvar me/dashboard-file "agenda/dashboard.org" ;> the document holding the `me-dashboard' dynamic block, relative to `me/org-directory'
  "Org file that `me/dashboard-export' updates and exports.")

(defvar me/dashboard--export-data nil
  "Model `me/dashboard-export' scanned, reused by the dynamic block it updates.")

;;;###autoload
(defun org-dblock-write:me-dashboard (_params) ;> dynamic block: the dashboard as one export block (KPIs, timelines, project cards, task lists, area filter)
  "Write the dashboard HTML into the dynamic block at point."
  (require 'svg)
  (insert "#+begin_export html\n"
          (me/dashboard--html (or me/dashboard--export-data (me/dashboard-data)))
          "\n#+end_export\n"))

;;;###autoload
(defun me/dashboard-export () ;> update the dashboard.org block and export it to HTML (same as C-c C-e h h there)
  "Refresh the dynamic block of the dashboard document and export it."
  (interactive)
  (let ((file (me/org-file me/dashboard-file)))
    (unless (file-exists-p file)
      (user-error "Sem documento do dashboard em %s" file))
    (let ((me/dashboard--export-data (me/dashboard-data me/panel-scope)))
      (me/dashboard--record me/dashboard--export-data)
      (with-current-buffer (find-file-noselect file)
        (org-update-all-dblocks)
        (save-buffer)
        (let ((out (org-html-export-to-html)))
          (message "Dashboard exportado para %s" out)
          out)))))

(provide 'me-dashboard)
;;; me-dashboard.el ends here
