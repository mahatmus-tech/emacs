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

(ert-deftest me-dashboard-keys-are-in-the-menu ()
  "Every key of the dashboard is in the menu ? opens."
  (map-keymap-internal ;. the mode's own keys, not those of its parent
   (lambda (_key command)
     (unless (memq command '(me/dashboard-menu quit-window)) ;. q closes the menu itself
       (should (transient-get-suffix 'me/dashboard-menu command))))
   me/dashboard-mode-map))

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

(provide 'me-dashboard-tests)
;;; me-dashboard-tests.el ends here
