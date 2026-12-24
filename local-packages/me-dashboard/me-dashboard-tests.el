;;; me-dashboard-tests.el --- Tests for me-dashboard -*- lexical-binding: t -*-

;; Run:  make test LOADPATH="-L <dir with magit-section>"

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-dashboard)

(defmacro me-dashboard-tests--with-config (org-text &rest body)
  "Run BODY with a temp org root holding proj.org with ORG-TEXT.
`me/org-file' and the category functions are stubbed: one area, \"Work\",
backed by proj.org.  The history file is agenda/history.csv in the root."
  (declare (indent 1))
  `(let* ((root (make-temp-file "me-dash" t))
          (me/org-directory root)
          (me/dashboard-history-file "history.csv")
          (me/dashboard-today nil)
          (me/org-sprint-start nil)
          (me/dashboard--rows-cache nil)
          (proj (expand-file-name "proj.org" root)))
     (unwind-protect
         (progn
           (with-temp-file proj (insert ,org-text))
           (let ((org-agenda-files (list proj))
                 (org-inhibit-startup t))
             (cl-letf (((symbol-function 'me/org-file)
                        (lambda (rel) (expand-file-name rel root)))
                       ((symbol-function 'me/org-agenda--categories)
                        (lambda () '(("work" "Work" "proj.org" nil nil nil))))
                       ((symbol-function 'me/org-agenda-category-children)
                        (lambda (_) nil))
                       ((symbol-function 'me/org-agenda-category-for-file)
                        (lambda (_) nil)))
               ,@body)))
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b) (string-prefix-p root (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory root t))))

(defun me-dashboard-tests--areas ()
  "A one-project areas list for the snapshot tests."
  '((:label "Work" :projects ((:label "Proj" :done 1 :total 2 :closed14 0)))))

(defun me-dashboard-tests--lines (file)
  "Lines of FILE."
  (with-temp-buffer (insert-file-contents file) (split-string (buffer-string) "\n" t)))

(ert-deftest me-dashboard-tasks-above-first-heading-are-loose ()
  (me-dashboard-tests--with-config "** TODO orphan\n* Front\n** TODO inside\n"
    (let* ((data (me/dashboard-data))
           (project (car (plist-get (car (plist-get data :areas)) :projects)))
           (fronts (plist-get project :fronts)))
      (should (= (plist-get project :total) 2))
      (should (equal (assoc me/dashboard--loose-label fronts)
                     (list me/dashboard--loose-label 0 1 nil)))
      (should (equal (cdr (assoc "Front" fronts)) (list 0 1 (nth 3 (assoc "Front" fronts))))))))

(ert-deftest me-dashboard-snapshot-adds-missing-newline ()
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (let ((file (me/org-file me/dashboard-history-file)))
      (with-temp-file file
        (insert "date,project,done,total,closed14\n2020-01-01,Old,1,2,0"))
      (let ((me/dashboard-today nil))
        (me/dashboard--snapshot (me-dashboard-tests--areas)))
      (let ((lines (me-dashboard-tests--lines file)))
        (should (= (length lines) 3))
        (should (equal (nth 1 lines) "2020-01-01,Old,1,2,0"))
        (should (= (length (split-string (nth 2 lines) ",")) 5))))))

(ert-deftest me-dashboard-simulated-day-writes-no-row ()
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (let ((file (me/org-file me/dashboard-history-file))
          (me/dashboard-today "2030-01-02"))
      (me/dashboard--snapshot (me-dashboard-tests--areas))
      (should-not (file-exists-p file)))))

(ert-deftest me-dashboard-snapshot-is-once-a-day ()
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (let ((file (me/org-file me/dashboard-history-file)))
      (me/dashboard--snapshot (me-dashboard-tests--areas))
      (let ((n (length (me-dashboard-tests--lines file))))
        (should (= n 2))
        (me/dashboard--snapshot (me-dashboard-tests--areas))
        (should (= (length (me-dashboard-tests--lines file)) n))))))

(ert-deftest me-dashboard-data-writes-nothing ()
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (me/dashboard-data)
    (should-not (file-exists-p (me/org-file me/dashboard-history-file)))))

(ert-deftest me-dashboard-export-without-document-is-an-error ()
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (let ((me/dashboard-file "missing/dashboard.org"))
      (should-error (me/dashboard-export) :type 'user-error)
      (should-not (file-exists-p (me/org-file me/dashboard-file))))))

(ert-deftest me-dashboard-finished-predicate ()
  (should (me/dashboard--finished-p 3 3))
  (should-not (me/dashboard--finished-p 0 0))
  (should-not (me/dashboard--finished-p 2 3)))

(ert-deftest me-dashboard-keys-follow-the-grammar ()
  "The dashboard takes no shared key and its own are behind x and /."
  (map-keymap-internal ;. the mode's own keys, not those of its parent
   (lambda (event _command)
     (should-not (keymap-lookup me/panel-mode-map (key-description (vector event)))))
   me/dashboard-mode-map)
  (should (transient-get-suffix 'me/dashboard-filters "a")) ;. a was "a"
  (should (transient-get-suffix 'me/dashboard-verbs "e")) ;. e was "e"
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (with-temp-buffer
      (me/dashboard-mode)
      (pcase-dolist (`(,key . ,command)
                     '(("RET" . me/panel-visit) ("g" . me/panel-refresh) ("q" . quit-window)
                       ("?" . me/panel-menu) ("/" . me/panel-filter) ("x" . me/panel-verbs)
                       ("a" . me/panel-free-key) ("b" . me/panel-free-key)
                       ("e" . me/panel-answer) ("v b" . me/panel-go-board))) ;. b is now v b
        (when (equal key "v b")
          (fset 'me/board (if (fboundp 'me/board) (symbol-function 'me/board) #'ignore)))
        (should (equal (list key (key-binding (kbd key))) (list key command))))
      (should (eq me/panel-filter-menu 'me/dashboard-filters))
      (should (eq me/panel-verb-menu 'me/dashboard-verbs)))))

(ert-deftest me-dashboard-opens-here-or-beside ()
  "RET opens the heading in the dashboard's window, o in another one."
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (save-window-excursion
      (delete-other-windows)
      (unwind-protect
          (progn
            (me/dashboard)
            (switch-to-buffer "*Dashboard*")
            (goto-char (point-min))
            (search-forward "Front")
            (me/panel-visit)
            (should (= (length (window-list)) 1))
            (should (equal (buffer-file-name) proj))
            (should (looking-at-p "\\* Front"))
            (switch-to-buffer "*Dashboard*")
            (me/panel-visit-other)
            (should (= (length (window-list)) 2))
            (should (equal (buffer-file-name) proj))
            (should (get-buffer-window "*Dashboard*")))
        (when (get-buffer "*Dashboard*") (kill-buffer "*Dashboard*"))))))

(ert-deftest me-dashboard-clear-shows-every-area ()
  "C removes the area filter and leaves the scope alone."
  (me-dashboard-tests--with-config "* Front\n** TODO a\n"
    (let ((me/panel-scope "pessoal"))
      (with-temp-buffer
        (me/dashboard-mode)
        (setq me/dashboard--areas '("Home"))
        (me/dashboard-refresh)
        (should-not (string-search "Front" (buffer-string)))
        (me/panel-clear)
        (should-not me/dashboard--areas)
        (should (string-search "Front" (buffer-string)))
        (should (equal me/panel-scope "pessoal"))))))

(ert-deftest me-dashboard-area-filter ()
  "The area filter keeps the named areas and leaves the data alone without one."
  (let ((data '(:today "2020-01-01" :areas ((:label "Work") (:label "Home")))))
    (with-temp-buffer
      (should (eq (me/dashboard--visible data) data))
      (setq me/dashboard--areas '("Home"))
      (should (equal (plist-get (me/dashboard--visible data) :areas) '((:label "Home"))))
      (should (equal (length (plist-get data :areas)) 2)))))

(ert-deftest me-dashboard-activity ()
  "Closed days come from the file and its archive; the heatmap has a cell per day."
  (let* ((dir (make-temp-file "me-dashboard-activity" t))
         (file (expand-file-name "work.org" dir)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* DONE a\n  CLOSED: [2020-01-07 Tue 10:00]\n* TODO b\n"
                    "* DONE c\nCLOSED: [2020-01-07 Tue 11:00] SCHEDULED: <2020-01-01 Wed>\n"))
          (with-temp-file (concat file "_archive")
            (insert "* DONE old\n  CLOSED: [2019-12-30 Mon 09:00]\n"))
          (should (equal (sort (me/dashboard--closed-days file) #'string<)
                         '("2019-12-30" "2020-01-07" "2020-01-07")))
          (let* ((counts (me/dashboard--activity
                          (list (list :closed-days (me/dashboard--closed-days file)))))
                 (heatmap (me/dashboard--heatmap-svg counts "2020-01-08" '("2020-01-06" . "2020-01-19") 2))
                 (cells (cdr heatmap)))
            (should (equal (gethash (me/dashboard--day-number "2020-01-07") counts) 2))
            (should (equal (length cells) 10)) ;. Monday 2019-12-30 to Wednesday 2020-01-08
            (should (equal (car cells) '(0 0 11 "2019-12-30: 1 closed")))
            (should (equal (nth 8 cells) '(13 13 11 "2020-01-07: 2 closed")))
            (should (equal (me/dashboard--sprint-counts counts '("2020-01-06" . "2020-01-19") 2)
                           '(1 2)))))
      (delete-directory dir t))))

(ert-deftest me-dashboard-snapshot-once-a-day ()
  "The snapshot command writes today's rows once, without the dashboard."
  (me-dashboard-tests--with-config "* Front\n** TODO a\n** DONE b\n"
    (let ((file (me/org-file me/dashboard-history-file))
          (scans 0))
      (me/dashboard-snapshot)
      (should (file-exists-p file))
      (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
        (should (string-match-p (format "^%s,[^,\n]+,1,2,[0-9]+$" (me/dashboard--today)) text))
        (cl-letf* ((data (symbol-function 'me/dashboard-data))
                   ((symbol-function 'me/dashboard-data)
                    (lambda () (setq scans (1+ scans)) (funcall data))))
          (me/dashboard-snapshot)) ;. today is there: no scan, no new row
        (should (= scans 0))
        (should (equal text (with-temp-buffer (insert-file-contents file) (buffer-string))))))))

(defconst me-dashboard-tests--scoped-files
  '(("work.org" . "#+PROPERTY: TASK_PROFILE acme
* Front A
** TODO a1
** DONE a2
** Release :milestone:
*** DONE r1
*** TODO r2
*** TODO other
:PROPERTIES:
:TASK_PROFILE: globex
:END:
* Front B
:PROPERTIES:
:TASK_PROFILE: globex
:END:
** TODO b1
")
    ("mixed.org" . "* Chores
** TODO wash
** DONE send invoice
:PROPERTIES:
:TASK_PROFILE: acme
:END:
* Trips
** TODO book
** Pack :milestone:
*** TODO bag
")
    ("home.org" . "* House
** TODO paint
"))
  "A company file, a personal file with one company heading and a personal file.")

(defmacro me-dashboard-tests--with-scoped-files (&rest body)
  "Run BODY in a temp org root holding `me-dashboard-tests--scoped-files'.
Each file is an area named after it."
  (declare (indent 0))
  `(let* ((root (make-temp-file "me-dash-scope" t))
          (me/dashboard-history-file "history.csv")
          (me/dashboard-today nil)
          (me/org-sprint-start nil)
          (me/dashboard--rows-cache nil)
          (me/panel-scope nil)
          (files (mapcar (lambda (file) (expand-file-name (car file) root))
                         me-dashboard-tests--scoped-files)))
     (unwind-protect
         (progn
           (dolist (file me-dashboard-tests--scoped-files)
             (with-temp-file (expand-file-name (car file) root) (insert (cdr file))))
           (let ((org-agenda-files files)
                 (org-inhibit-startup t))
             (cl-letf (((symbol-function 'me/org-file)
                        (lambda (rel) (expand-file-name rel root)))
                       ((symbol-function 'me/org-agenda--categories)
                        (lambda () (mapcar (lambda (file)
                                             (list (car file) (file-name-base (car file)) (car file) nil nil nil))
                                           me-dashboard-tests--scoped-files)))
                       ((symbol-function 'me/org-agenda-category-children) #'ignore)
                       ((symbol-function 'me/org-agenda-category-for-file) #'ignore))
               ,@body)))
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b) (string-prefix-p root (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory root t))))

(defun me-dashboard-tests--summary (data)
  "Return (AREA DONE TOTAL FRONTS MILESTONES) of each one-project area of DATA."
  (mapcar (lambda (area)
            (let ((project (car (plist-get area :projects))))
              (list (plist-get area :label)
                    (plist-get project :done) (plist-get project :total)
                    (mapcar (lambda (front) (seq-take front 3)) (plist-get project :fronts))
                    (mapcar (lambda (m) (list (plist-get m :title) (plist-get m :done) (plist-get m :total)))
                            (plist-get project :milestones)))))
          (plist-get data :areas)))

(ert-deftest me-dashboard-scope-counts-only-its-headings ()
  "Under a scope the areas, numbers, fronts and milestones are of that scope."
  (me-dashboard-tests--with-scoped-files
    (should (equal (me-dashboard-tests--summary (me/dashboard-data "acme"))
                   '(("work" 2 4 (("Front A" 2 4)) (("Release" 1 2))) ;. a1 a2 r1 r2: not "other", not b1
                     ("mixed" 1 1 (("Chores" 1 1)) nil)))) ;. the one company heading; home is absent
    (should (equal (mapcar (lambda (row) (seq-take row 3))
                           (me-dashboard-tests--summary (me/dashboard-data)))
                   '(("work" 2 6) ("mixed" 1 4) ("home" 0 1))))
    (should-not (plist-get (me/dashboard-data "nobody") :areas))
    (should (string-search "scope: acme"
                           (me/dashboard--html (me/dashboard-data "acme"))))
    (should-not (string-search "scope:" (me/dashboard--html (me/dashboard-data))))
    (should-not (string-search "paint" (me/dashboard--html (me/dashboard-data "acme"))))))

(ert-deftest me-dashboard-scope-snapshot-keeps-every-project ()
  "A history written while a scope is active has every project's whole numbers."
  (me-dashboard-tests--with-scoped-files
    (setq me/panel-scope "acme")
    (me/dashboard--record (me/dashboard-data me/panel-scope))
    (should (equal (mapcar (lambda (row) (seq-take (cdr row) 3)) (me/dashboard--history-rows))
                   '(("work" 2 6) ("mixed" 1 4) ("home" 0 1))))))

(ert-deftest me-dashboard-scope-buffer ()
  "The buffer shows the scope's projects, and only the header under an empty one."
  (me-dashboard-tests--with-scoped-files
    (with-temp-buffer
      (me/dashboard-mode)
      (setq me/panel-scope "acme")
      (me/dashboard-refresh)
      (should (string-search "scope: acme" header-line-format))
      (should (string-search "Chores" (buffer-string)))
      (should-not (string-search "House" (buffer-string)))
      (setq me/panel-scope "nobody")
      (me/dashboard-refresh)
      (should (string-search "open milestones 0" header-line-format))
      (should-not (string-search "Chores" (buffer-string))))))

(ert-deftest me-dashboard-scope-closed-days ()
  "Under a scope the heatmap counts its headings, of the file and the archive."
  (let* ((dir (make-temp-file "me-dashboard-closed" t))
         (file (expand-file-name "work.org" dir))
         (mine ":PROPERTIES:\n:TASK_PROFILE: pessoal\n:END:\n"))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "#+PROPERTY: TASK_PROFILE acme\n"
                    "* DONE a\nCLOSED: [2020-01-07 Tue 10:00]\n"
                    "* DONE b\nCLOSED: [2020-01-08 Wed 10:00]\n" mine))
          (with-temp-file (concat file "_archive")
            (insert "* DONE old\nCLOSED: [2019-12-30 Mon 09:00]\n"
                    "* DONE other\nCLOSED: [2019-12-31 Tue 09:00]\n" mine))
          (cl-flet ((days (&optional scope)
                      (sort (me/dashboard--closed-days file scope) #'string<)))
            (should (equal (days "acme") '("2019-12-30" "2020-01-07")))
            (should (equal (days "pessoal") '("2019-12-31" "2020-01-08")))
            (should (equal (days) '("2019-12-30" "2019-12-31" "2020-01-07" "2020-01-08")))))
      (delete-directory dir t))))

(ert-deftest me-dashboard-closed-days-leave-out-cancelled ()
  "A cancelled task has a CLOSED line too, but it is not work done."
  (let* ((dir (make-temp-file "me-dashboard-cancelled" t))
         (file (expand-file-name "work.org" dir))
         (org-todo-keywords '((sequence "TODO" "|" "DONE" "CANCELED"))))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "#+PROPERTY: TASK_PROFILE acme\n"
                    "* DONE a\nCLOSED: [2020-01-07 Tue 10:00]\n"
                    "* CANCELED b\nCLOSED: [2020-01-08 Wed 10:00]\n"))
          (with-temp-file (concat file "_archive")
            (insert "* CANCELED old\nCLOSED: [2019-12-30 Mon 09:00]\n"))
          (should (equal (me/dashboard--closed-days file) '("2020-01-07")))
          (should (equal (me/dashboard--closed-days file "acme") '("2020-01-07")))
          (let* ((me/dashboard-today "2020-01-08")
                 (me/org-sprint-start "2020-01-06")
                 (project (me/dashboard--project "Work" file)))
            (should (equal 1 (plist-get project :closed14)))
            (should (equal 1 (plist-get project :closed-sprint)))
            (should (equal 2 (plist-get project :done))))) ;. progress still counts it: a milestone must be able to end
      (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest me-dashboard-scope-hides-mixed-burn-up ()
  "Under a scope a file of several scopes draws no burn-up; one of a single scope does."
  (me-dashboard-tests--with-scoped-files
    (with-temp-file (me/org-file me/dashboard-history-file)
      (insert "date,project,done,total,closed14\n"
              "2020-01-01,mixed,0,4,0\n2020-01-02,mixed,1,4,0\n"
              "2020-01-01,home,0,1,0\n2020-01-02,home,0,1,0\n"))
    (cl-flet ((burn-ups (scope)
                (with-temp-buffer
                  (me/dashboard-mode)
                  (setq me/panel-scope scope)
                  (me/dashboard-refresh)
                  (list (how-many "burn-up" (point-min) (point-max))
                        (1- (length (split-string (me/dashboard--html (me/dashboard-data scope))
                                                  "burn-up ")))))))
      (should (equal (burn-ups nil) '(2 2)))
      (should (equal (burn-ups "pessoal") '(1 1)))))) ;. home only: mixed also has a company heading

;;; Closed counts

(ert-deftest me-dashboard-closed-counts-have-one-source ()
  "The header, Activity and the 14 days count the archive and unsaved edits."
  (let ((org-todo-keywords '((sequence "TODO" "|" "DONE" "CANCELED"))))
    (me-dashboard-tests--with-config
        (concat "#+PROPERTY: TASK_PROFILE acme\n"
                "* DONE a\nCLOSED: [2020-01-07 Tue 10:00]\n"
                "* CANCELED b\nCLOSED: [2020-01-07 Tue 10:00]\n"
                "* TODO c\n"
                "* DONE theirs\nCLOSED: [2020-01-07 Tue 10:00]\n"
                ":PROPERTIES:\n:TASK_PROFILE: globex\n:END:\n")
      (setq me/dashboard-today "2020-01-08"
            me/org-sprint-start "2020-01-06")
      (with-temp-file (concat proj "_archive")
        (insert "* DONE old\nCLOSED: [2020-01-06 Mon 09:00]\n"
                "* CANCELED dropped\nCLOSED: [2020-01-06 Mon 09:00]\n"
                "* DONE before\nCLOSED: [2019-12-30 Mon 09:00]\n"))
      (cl-flet ((counts (&optional scope)
                  (let ((project (car (plist-get (car (plist-get (me/dashboard-data scope) :areas))
                                                 :projects))))
                    (list (plist-get project :closed-sprint) (plist-get project :closed14))))
                (shown (scope) ;. the header total and the current sprint of Activity
                  (with-temp-buffer
                    (me/dashboard-mode)
                    (let ((me/panel-scope scope))
                      (me/dashboard-refresh))
                    (list (and (string-match "closed in sprint \\([0-9]+\\)" header-line-format)
                               (match-string 1 header-line-format))
                          (progn (goto-char (point-min))
                                 (and (re-search-forward "closed per sprint.* now \\([0-9]+\\)" nil t)
                                      (match-string 1)))))))
        (should (equal (counts) '(3 4)))
        (with-current-buffer (find-file-noselect proj)
          (goto-char (point-min))
          (search-forward "* TODO c")
          (replace-match "* DONE c\nCLOSED: [2020-01-08 Wed 09:00]" t t))
        (should (equal (counts) '(4 5)))
        (should (equal (shown nil) '("4" "4")))
        (should (equal (counts "acme") '(3 4)))
        (should (equal (shown "acme") '("3" "3")))))))

;;; Finished milestones

(ert-deftest me-dashboard-milestone-marked-done-is-finished ()
  "A DONE milestone is finished with open tasks; its row says how many."
  (me-dashboard-tests--with-config
      (concat "* Front\n"
              "** DONE Release :milestone:\nDEADLINE: <2020-01-01 Wed>\n"
              "*** DONE a\n*** DONE b\n*** DONE c\n*** DONE d\n*** DONE e\n*** TODO f\n"
              "** Pending :milestone:\nDEADLINE: <2020-01-01 Wed>\n"
              "*** DONE g\n*** DONE h\n*** DONE i\n*** DONE j\n*** DONE k\n*** TODO l\n")
    (setq me/dashboard-today "2020-01-08")
    (let* ((data (me/dashboard-data))
           (project (car (plist-get (car (plist-get data :areas)) :projects)))
           (milestones (plist-get project :milestones))
           (release (car milestones))
           (totals (me/dashboard--totals (list project)))
           (row (with-temp-buffer
                  (me/dashboard-mode)
                  (me/dashboard--milestone-line release 4)))
           (html (me/dashboard--html-deadline release))
           (timeline (me/dashboard--html-svg
                      (me/dashboard--timeline-svg milestones 800 "2020-01-08"))))
      (should (equal (mapcar (lambda (m) (plist-get m :risk)) milestones) '(done late)))
      (should (equal (list (plist-get totals :open) (plist-get totals :risk)) '(1 1)))
      (should (string-search "Pending" timeline))
      (should-not (string-search "Release" timeline))
      (dolist (text (list row html))
        (should (string-search "01-01" text))
        (should (string-search "done" text))
        (should (string-search "1 open" text))
        (should-not (string-search "late" (downcase text)))))))

;;; The task keys

(defun me-dashboard-tests--tasks ()
  "Return the (LINE . TITLES) of each row of the buffer with a task."
  (let (rows)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((tasks (funcall me/panel-task-function)))
          (push (cons (string-trim (buffer-substring-no-properties
                                    (line-beginning-position) (line-end-position)))
                      (mapcar #'car tasks))
                rows))
        (forward-line 1)))
    (nreverse rows)))

(ert-deftest me-dashboard-rows-with-a-task ()
  "Milestones, next actions and the tasks of a tag; no area, project or front."
  (let ((me/org-agenda-crosscutting-tags '("shared"))
        (org-todo-keywords '((sequence "TODO" "NEXT" "WAIT" "|" "DONE" "CANCELED"))))
    (me-dashboard-tests--with-config
        "* Front A\n** NEXT Seguir\n** TODO Release :milestone:\n*** TODO r1\n** TODO Junta :shared:\n"
      (with-temp-buffer
        (me/dashboard-mode)
        (me/dashboard-refresh)
        (let ((rows (me-dashboard-tests--tasks)))
          (should (equal (mapcar #'cdr rows) '(("Seguir") ("Release") ("Junta"))))
          (should (string-prefix-p "NEXT Seguir" (car (nth 0 rows))))
          (should (string-search "Release" (car (nth 1 rows))))
          (should (string-prefix-p "TODO  Junta" (car (nth 2 rows)))))
        (goto-char (point-min))
        (search-forward "Seguir")
        (let ((real (symbol-function 'org-priority)))
          (cl-letf (((symbol-function 'org-priority)
                     (lambda (&rest _) (interactive) (funcall real ?A))))
            (let ((inhibit-message t)) (me/panel-task-priority))))
        (should (string-search "** NEXT [#A] Seguir" (me-dashboard-tests--text proj)))))))

(defun me-dashboard-tests--text (file)
  "Return the text of FILE on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(provide 'me-dashboard-tests)
;;; me-dashboard-tests.el ends here
