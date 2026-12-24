;;; me-spec-cockpit-tests.el --- Tests for me-spec-cockpit -*- lexical-binding: t -*-

;; Run:  make check-packages (from the repository root)

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-spec-cockpit)

(defmacro me-spec-cockpit-tests--with-store (var &rest body)
  "Run BODY with VAR bound to a temp store directory.
`me/spec-store' is bound to it too.  The directory is deleted
afterwards."
  (declare (indent 1))
  `(let* ((,var (make-temp-file "me-spec-cockpit" t))
          (me/spec-store ,var))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun me-spec-cockpit-tests--write (root rel content)
  "Write CONTENT to REL under ROOT, creating directories, and return the path."
  (let ((file (expand-file-name rel root)))
    (make-directory (file-name-directory file) t)
    (write-region content nil file nil 'silent)
    file))

(ert-deftest me-spec-cockpit-state ()
  "The state file gives key/value pairs; a missing file gives nil."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write
     store "features/f2/state" "phase=stop\nround=02\nchanges=\nreason=goal-met\n")
    (let ((state (me/spec-cockpit--state (expand-file-name "features/f2" store))))
      (should (equal (cdr (assoc "phase" state)) "stop"))
      (should (equal (cdr (assoc "round" state)) "02"))
      (should (equal (cdr (assoc "reason" state)) "goal-met")))
    (should-not (me/spec-cockpit--state (expand-file-name "features/none" store)))))

(ert-deftest me-spec-cockpit-goal ()
  "Open goal items and deferred candidates come from goal.md."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write
     store "features/f1/goal.md"
     (concat "# Goal\n\n## Items\n\n"
             "### G1. One\n- Status: open\n\n"
             "### G2. Two\n- Status: met\n\n"
             "## Deferred\n\n"
             "- DF1. Later thing. Source: Q2. Status: candidate\n"
             "- DF2. Drafted. Source: Q3. Status: propose drafted\n"
             "- DF3. Queued. Source: Q4. Status: queued as 03-x.md\n"
             "- DF4. Done. Source: Q5. Status: done 2026-12-11\n"
             "- DF5. No status. Source: Q6\n"))
    (let ((goal (me/spec-cockpit--goal (expand-file-name "features/f1" store))))
      (should (equal (plist-get goal :open) '((:id "G1" :title "One"))))
      (should (equal (plist-get goal :deferred)
                     '((:id "DF1" :title "Later thing")
                       (:id "DF2" :title "Drafted")
                       (:id "DF5" :title "No status")))))
    (let ((goal (me/spec-cockpit--goal (expand-file-name "features/none" store))))
      (should-not (plist-get goal :open))
      (should-not (plist-get goal :deferred)))))

(ert-deftest me-spec-cockpit-pending ()
  "Only the questions whose answer is pending are returned."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write
     store "features/f1/decisions.md"
     (concat "# Decisions\n\n"
             "## Q1. A?\n\n- Answer: yes\n\n"
             "## Q2. B?\n\n- Answer: pending\n\n"
             "## Q3. C?\n\n- Answer: decided by the supervisor, pending the user's review\n"
             "- Decision: D3 (2026-12-11, supervisor): do C.\n\n"
             "## Q4. D?\n\n- Answer: decided by Claude, pending the user's review\n"))
    (let ((items (me/spec-cockpit--pending
                  (expand-file-name "features/f1" store) "f1")))
      (should (equal (mapcar (lambda (item) (plist-get item :id)) items)
                     '("Q2" "Q3" "Q4")))
      (should (plist-get (nth 2 items) :review))
      (should-not (plist-get (car items) :review))
      (should (plist-get (cadr items) :review)))
    (should-not (me/spec-cockpit--pending
                 (expand-file-name "features/none" store) "none"))))

(ert-deftest me-spec-cockpit-tasks ()
  "Progress counts tasks.md and tasks.done.md; open tasks come from tasks.md."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write
     store "changes/c1/tasks.done.md"
     (concat "## 1. Done\n\n"
             "- [x] 1.1 First\n- [x] 1.2 Second\n- [x] 1.3 Third\n"))
    (me-spec-cockpit-tests--write
     store "changes/c1/tasks.md"
     (concat "## 2. Todo\n\n"
             "- [x] 2.1 Fourth\n- [ ] 2.2 Fifth\n- [ ] 2.3 Sixth (user)\n"))
    (let ((tasks (me/spec-cockpit--tasks
                  (expand-file-name "changes/c1" store) "c1")))
      (should (= (plist-get tasks :done) 4))
      (should (= (plist-get tasks :total) 6))
      (should (equal (mapcar (lambda (item) (plist-get item :id))
                             (plist-get tasks :open))
                     '("2.2" "2.3"))))))

(ert-deftest me-spec-cockpit-parse-units ()
  "The feature names are read from the active supervisor units."
  (should (equal (me/spec-cockpit--parse-units
                  (concat "opsx-supervise-f1.service loaded active running x\n"
                          "other.service loaded active running y\n"))
                 '("f1")))
  (should-not (me/spec-cockpit--parse-units "")))

(ert-deftest me-spec-cockpit-status ()
  "The status is running, stopped with its reason, the phase, or no state."
  (should (equal (me/spec-cockpit--status '(("phase" . "stop")) t) "running"))
  (should (equal (me/spec-cockpit--status
                  '(("phase" . "stop") ("reason" . "goal-met")) nil)
                 "stopped: goal-met"))
  (should (equal (me/spec-cockpit--status '(("phase" . "run")) nil) "phase run"))
  (should (equal (me/spec-cockpit--status nil nil) "no state")))

(ert-deftest me-spec-cockpit-status-text ()
  "A known status is translated at drawing time; an unknown one is kept."
  (pcase-dolist (`(,status . ,text) '(("running" . "rodando")
                                      ("no state" . "sem estado")
                                      ("stopped: needs-user" . "precisa de você")
                                      ("stopped: autopilot:my-change:review-cap" . "limite de revisões")
                                      ("stopped: something-new" . "parada: something-new")
                                      ("phase run" . "fase run")
                                      ("odd" . "odd")))
    (should (equal (me/spec-cockpit--status-text status) text))))

(ert-deftest me-spec-cockpit-running-missing-dir ()
  "A removed `default-directory' does not hide the running supervisors."
  (let ((default-directory (file-name-as-directory
                            (make-temp-file "me-spec-cockpit-gone" t))))
    (delete-directory default-directory)
    (cl-letf (((symbol-function 'process-lines)
               (lambda (&rest _)
                 (if (file-accessible-directory-p default-directory)
                     '("opsx-supervise-f1.service loaded active running x")
                   (error "no dir")))))
      (should (equal (me/spec-cockpit--running) '("f1"))))))

(defun me-spec-cockpit-tests--populate (store)
  "Write features fa and fb and changes ca and cb under STORE.
Feature fa belongs to worktree /tmp/wt-a, branch ba and change ca; it has
one open goal G1, one pending question Q1 and the state phase=run.  Feature
fb has the state phase=stop with reason cap.  Each change has one open task."
  (me-spec-cockpit-tests--write
   store "features/fa/goal.md"
   (concat "# Goal\n\n- Worktree: /tmp/wt-a\n- Branch: ba\n- Changes: `ca`\n\n"
           "### G1. Open one\n- Status: open\n"))
  (me-spec-cockpit-tests--write
   store "features/fa/decisions.md"
   "# Decisions\n\n## Q1. Pending thing?\n\n- Answer: pending\n")
  (me-spec-cockpit-tests--write store "features/fa/state" "phase=run\nround=01\n")
  (me-spec-cockpit-tests--write
   store "features/fb/state" "phase=stop\nround=02\nreason=cap\n")
  (dolist (change '("ca" "cb"))
    (me-spec-cockpit-tests--write
     store (format "changes/%s/tasks.md" change)
     "## 1. Todo\n\n- [ ] 1.1 Do it\n")))

(defun me-spec-cockpit-tests--section (type name)
  "Return the section of TYPE whose value is NAME in the current buffer."
  (let (found)
    (cl-labels ((walk (section)
                  (when (and (eq (oref section type) type)
                             (equal (oref section value) name))
                    (setq found section))
                  (mapc #'walk (oref section children))))
      (walk magit-root-section))
    found))

(defun me-spec-cockpit-tests--insert (store)
  "Insert the cockpit of STORE in the current buffer, in scope of fa and ca."
  (me/spec-cockpit-mode)
  (let ((inhibit-read-only t))
    (me/spec-cockpit--insert store (me/spec--scope "/tmp/wt-a/" "ba") '("fa"))))

(ert-deftest me-spec-cockpit-insert ()
  "The buffer lists features and changes, the current context expanded."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (with-temp-buffer
      (me-spec-cockpit-tests--insert store)
      (let ((text (buffer-string)))
        (should (< (string-match "^  fa " text) (string-match "^  fb " text)))
        (should (< (string-match "^  ca " text) (string-match "^  cb " text)))
        (should (string-match-p "^  fa .*▶ run .*1 pergunta · 1 objetivo · rodada 1$" text))
        (should (string-match-p "parada: cap" text))
        (should (string-match-p "^  fb .*parada: cap .*rodada 2$" text))
        (should (string-match-p "^  ca .* 0/1" text)))
      (should (oref (me-spec-cockpit-tests--section 'feature "fb") hidden))
      (should (invisible-p (oref (me-spec-cockpit-tests--section 'change "cb") content)))
      (should-not (invisible-p (oref (me-spec-cockpit-tests--section 'change "ca") content)))
      (should-not (oref (me-spec-cockpit-tests--section 'feature "fa") hidden)))))

(ert-deftest me-spec-cockpit-insert-unselected-window ()
  "Drawn in a window that is not selected, the rows keep their order."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (with-temp-buffer
      (save-window-excursion
        (delete-other-windows)
        (set-window-buffer (split-window) (current-buffer))
        (me-spec-cockpit-tests--insert store)
        (should (string-prefix-p " Cockpit" header-line-format)) ;. the totals are in the header line
        (should (< (string-match "^Features" (buffer-string))
                   (string-match "^Changes" (buffer-string))))))))

(ert-deftest me-spec-cockpit-watch ()
  "The watch redraws a shown cockpit only when a store file changed."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (let ((me/spec-cockpit--watch-timer (timer-create)) (draws 0))
      (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                ((symbol-function 'me/spec-runs) (lambda () nil)) ;. the machine's own runs would redraw it each minute
                ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                ((symbol-function 'me/spec-org-linked) (lambda () nil))
                ((symbol-function 'me/spec-cockpit--running) (lambda () nil))
                ((symbol-function 'input-pending-p) #'ignore))
        (with-current-buffer (get-buffer-create me/spec-cockpit-buffer-name)
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer (current-buffer))
                (me/spec-cockpit-mode)
                (setq me/spec-cockpit--scope (list :matched nil))
                (me/spec-cockpit-refresh)
                (cl-letf* ((refresh (symbol-function 'me/spec-cockpit-refresh))
                           ((symbol-function 'me/spec-cockpit-refresh)
                            (lambda () (cl-incf draws) (funcall refresh))))
                  (me/spec-cockpit--watch)
                  (should (= draws 0))
                  (set-file-times (expand-file-name "changes/ca/tasks.md" store)
                                  (time-add nil 60))
                  (me/spec-cockpit--watch)
                  (should (= draws 1))
                  (me/spec-cockpit--watch)
                  (should (= draws 1))))
            (kill-buffer me/spec-cockpit-buffer-name)))))))

(ert-deftest me-spec-cockpit-edit ()
  "e on a question lands after its Answer label; elsewhere it refuses."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
              ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
              ((symbol-function 'me/spec-org-linked) (lambda () nil)))
      (save-window-excursion
        (with-temp-buffer
          (me-spec-cockpit-tests--insert store)
          (goto-char (point-min))
          (should-error (me/spec-cockpit-edit) :type 'user-error)
          (re-search-forward "Q1 ")
          (me/spec-cockpit-edit)
          (unwind-protect
              (progn
                (should (equal (file-name-nondirectory buffer-file-name) "decisions.md"))
                (should (looking-at "pending$")))
            (kill-buffer)))))))

;;; The task keys

(defmacro me-spec-cockpit-tests--with-delivery (var titles &rest body)
  "Run BODY in a cockpit whose delivery of ca has one task per title of TITLES.
Bind VAR to the Org file of the tasks and `store' to the store.  Point is
on the delivery."
  (declare (indent 2))
  `(me-spec-cockpit-tests--with-store store
     (let* ((,var (me-spec-cockpit-tests--write
                   store "inbox.org" (mapconcat (lambda (title) (format "* TODO %s\n" title)) ,titles "")))
            (buffer (find-file-noselect ,var)))
       (unwind-protect
           (let ((tasks (with-current-buffer buffer
                          (mapcar (lambda (title)
                                    (goto-char (point-min))
                                    (re-search-forward title)
                                    (forward-line 0)
                                    (list :title (concat "TODO " title) :marker (point-marker)))
                                  ,titles))))
             (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                       ((symbol-function 'me/spec-org-linked) (lambda () nil))
                       ((symbol-function 'me/spec-org-deliveries)
                        (lambda () (list (list :change "ca" :progress '(0 . 1) :tasks tasks))))
                       ((symbol-function 'org-deadline)
                        (lambda (&rest _) (interactive) (org-add-planning-info 'deadline "2026-12-20"))))
               (with-temp-buffer
                 (me/spec-cockpit-mode)
                 (setq me/spec-cockpit--scope (list :matched nil))
                 (let ((inhibit-read-only t))
                   (me/spec-cockpit--insert store (list :matched nil) nil))
                 (goto-char (point-min))
                 (re-search-forward "^Entregas")
                 (forward-line 1)
                 (let ((inhibit-message t))
                   ,@body))))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer)))))

(defun me-spec-cockpit-tests--disk (file)
  "Return the text of FILE on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest me-spec-cockpit-deadline ()
  "d on a delivery with one task sets that task's deadline."
  (me-spec-cockpit-tests--with-delivery org '("One")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (error "One task must not ask"))))
      (me/panel-task-deadline))
    (should (string-match-p "DEADLINE: <2026-12-20" (me-spec-cockpit-tests--disk org)))))

(ert-deftest me-spec-cockpit-delivery-with-two-tasks-asks-which ()
  (me-spec-cockpit-tests--with-delivery org '("One" "Two")
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ choices &rest _) (setq offered (mapcar #'car choices)) (cadr offered))))
        (me/panel-task-deadline))
      (should (equal offered '("TODO One" "TODO Two")))
      (should (string-match-p "\\`\\* TODO One\n\\* TODO Two\nDEADLINE: <2026-12-20"
                              (me-spec-cockpit-tests--disk org))))))

(ert-deftest me-spec-cockpit-org-task-row-has-the-task-keys ()
  (me-spec-cockpit-tests--with-delivery org '("One" "Two")
    (re-search-forward "Two")
    (should (equal (mapcar #'car (funcall me/panel-task-function)) '("TODO Two")))
    (me/panel-task-deadline)
    (should (string-match-p "\\* TODO Two\nDEADLINE: " (me-spec-cockpit-tests--disk org)))))

(ert-deftest me-spec-cockpit-task-keys-leave-the-store-alone ()
  "A line of tasks.md is not an Org task."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (let ((file (expand-file-name "changes/ca/tasks.md" store)))
      (cl-letf (((symbol-function 'me/spec-agents) #'ignore)
                ((symbol-function 'me/spec-runs) #'ignore)
                ((symbol-function 'me/spec-org-deliveries) #'ignore)
                ((symbol-function 'me/spec-org-linked) #'ignore))
        (with-temp-buffer
          (me-spec-cockpit-tests--insert store)
          (let ((before (me-spec-cockpit-tests--disk file))
                (last-command-event ?t))
            (goto-char (point-min))
            (while (not (eq (oref (magit-current-section) type) 'task))
              (should-not (eobp))
              (forward-line 1))
            (should (string-search "Não há task do Org aqui; t: agora é x t"
                                   (cadr (should-error (me/panel-task-state) :type 'user-error))))
            (should (equal (me-spec-cockpit-tests--disk file) before))))))))

(ert-deftest me-spec-cockpit-delivery-long-title ()
  "A long task title with a date stops before the date column."
  (me-spec-cockpit-tests--with-store store
    (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
              ((symbol-function 'me/spec-org-linked) (lambda () nil))
              ((symbol-function 'me/spec-org-deliveries)
               (lambda () (list (list :change "ca" :progress '(0 . 1) :due (encode-time '(0 0 0 14 12 2026))
                                      :tasks (list (list :title (concat "INBOX " (make-string 200 ?x))
                                                         :due (encode-time '(0 0 0 14 12 2026)))))))))
      (with-temp-buffer
        (me/spec-cockpit-mode)
        (setq me/spec-cockpit--scope (list :matched nil))
        (let ((inhibit-read-only t))
          (me/spec-cockpit--insert store (list :matched nil) nil))
        (goto-char (point-min))
        (re-search-forward "^      INBOX x")
        (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
          (should (string-match-p "x… 12-14\\'" line))
          (should (<= (string-width (car (split-string line "… "))) (- (me/spec-cockpit--bar-column) 3))))))))

(ert-deftest me-spec-cockpit-finished-and-supervisor ()
  "A feature whose goal was met moves to Finished; r, h work on its lines."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (me-spec-cockpit-tests--write store "features/fd/state" "phase=stop\nround=01\nreason=goal-met\n")
    (me-spec-cockpit-tests--write store "features/fd/handback.md" "# Hand-back\n")
    (let (sent shown)
      (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                ((symbol-function 'me/spec-org-linked) (lambda () nil))
                ((symbol-function 'me/spec-agents--choose) (lambda (&rest _) (list :name "s")))
                ((symbol-function 'me/spec-agents-send) (lambda (_agent text) (setq sent text)))
                ((symbol-function 'me/spec--show-file) (lambda (title _file) (setq shown title))))
        (with-temp-buffer
          (me-spec-cockpit-tests--insert store)
          (let ((text (buffer-string)))
            (should (string-match-p "^Features  2" text))
            (should (string-match-p "^Concluídas  1  meta atingida" text)))
          (goto-char (point-min))
          (re-search-forward "^  fd ")
          (me/spec-cockpit-supervise (me/spec-cockpit--feature-at-point))
          (should (equal sent "/opsx-supervisor fd"))
          (me/spec-cockpit-handback "fd")
          (should (equal shown "fd/handback.md"))
          (should-error (me/spec-cockpit-handback "fa") :type 'user-error)
          (should-error (me/spec-cockpit-stop-supervisor "fd") :type 'user-error)
          (goto-char (point-min))
          (should-error (me/spec-cockpit--feature-at-point) :type 'user-error))))))

(ert-deftest me-spec-cockpit-review-marker ()
  "A question the supervisor decided is counted and marked for review."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write
     store "features/fr/decisions.md"
     (concat "# Decisions\n\n"
             "## Q1. Open?\n\n- Answer: pending\n\n"
             "## Q2. Decided?\n\n- Answer: decided by the supervisor, pending the user's review\n"))
    (me-spec-cockpit-tests--write store "features/fr/state" "phase=stop\nround=01\n")
    (with-temp-buffer
      (me/spec-cockpit-mode)
      (let ((inhibit-read-only t))
        (me/spec-cockpit--insert store (list :matched t :features '("fr")) nil))
      (let ((text (buffer-string)))
        (should (string-match-p "^  fr .*2 perguntas · rodada 1$" text))
        (should (string-match-p "^      Q2    Decided\\?  revisar$" text))
        (should (string-match-p "^      Q1    Open\\?$" text))))))

(ert-deftest me-spec-cockpit-visit ()
  "RET shows a question or a task item, or the file of a feature or change."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (with-temp-buffer
      (me-spec-cockpit-tests--insert store)
      (let (item file)
        (goto-char (point-min))
        (re-search-forward "^ +Q1 ")
        (cl-letf (((symbol-function 'me/spec--show-item)
                   (lambda (it) (setq item it))))
          (me/spec-cockpit-visit))
        (should (equal (plist-get item :id) "Q1"))
        (goto-char (point-min))
        (re-search-forward "^  ca ") ;. one space: the bar after it is an image only where Emacs has SVG support
        (cl-letf (((symbol-function 'me/spec--show-file)
                   (lambda (_title f) (setq file f))))
          (me/spec-cockpit-visit))
        (should (string-suffix-p "changes/ca/tasks.md" file))))))

(ert-deftest me-spec-cockpit-visit-missing-file ()
  "RET on a feature without goal.md or a change without tasks.md is a user-error."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write
     store "features/fb/state" "phase=stop\nreason=cap\n")
    (me-spec-cockpit-tests--write
     store "changes/cc/tasks.done.md" "## 1. Done\n\n- [x] 1.1 Done\n")
    (with-temp-buffer
      (me/spec-cockpit-mode)
      (let ((inhibit-read-only t))
        (me/spec-cockpit--insert store nil nil))
      (let (called)
        (cl-letf (((symbol-function 'me/spec--show-file)
                   (lambda (&rest _) (setq called t))))
          (goto-char (point-min))
          (re-search-forward "^  fb ")
          (should (string-match-p
                   "fb não tem goal.md"
                   (cadr (should-error (me/spec-cockpit-visit)
                                       :type 'user-error))))
          (goto-char (point-min))
          (re-search-forward "^  cc ")
          (should (string-match-p
                   "cc não tem tasks.md"
                   (cadr (should-error (me/spec-cockpit-visit)
                                       :type 'user-error)))))
        (should-not called)))))

(ert-deftest me-spec-cockpit-refresh-outside ()
  "Refreshing outside the cockpit buffer is a user-error and wipes nothing."
  (with-temp-buffer
    (fundamental-mode)
    (insert "keep me")
    (should-error (me/spec-cockpit-refresh) :type 'user-error)
    (should (equal (buffer-string) "keep me"))))

(ert-deftest me-spec-cockpit-command ()
  "The command opens the cockpit buffer in its mode with both sections."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (let ((default-directory (file-name-as-directory store)))
              (cl-letf (((symbol-function 'me/spec-cockpit--running)
                         (lambda () nil)))
                (me/spec-cockpit)))
            (let ((buffer (get-buffer "*OpenSpec Cockpit*")))
              (should buffer)
              (with-current-buffer buffer
                (should (derived-mode-p 'me/spec-cockpit-mode))
                (should (string-match-p "Features" (buffer-string)))
                (should (string-match-p "Changes" (buffer-string)))))))
      (when (get-buffer "*OpenSpec Cockpit*")
        (kill-buffer "*OpenSpec Cockpit*")))))

(ert-deftest me-spec-cockpit-reopen-expands-scope ()
  "Reopening from another scope expands its entries; `g' keeps the user's folds."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (let ((scope '(:matched t :features ("fa") :changes nil)))
      (unwind-protect
          (save-window-excursion
            (with-temp-buffer
              (let ((default-directory (file-name-as-directory store)))
                (cl-letf (((symbol-function 'me/spec-cockpit--running)
                           (lambda () nil))
                          ((symbol-function 'me/spec--scope)
                           (lambda (&rest _) scope)))
                  (me/spec-cockpit)
                  (with-current-buffer "*OpenSpec Cockpit*"
                    (magit-section-hide
                     (me-spec-cockpit-tests--section 'feature "fa"))
                    (let ((fb (me-spec-cockpit-tests--section 'feature "fb")))
                      (magit-section-show fb)
                      (magit-section-hide fb))
                    (me/spec-cockpit-refresh)
                    (should (oref (me-spec-cockpit-tests--section 'feature "fa")
                                  hidden)))
                  (setq scope '(:matched t :features ("fb") :changes nil))
                  (me/spec-cockpit)
                  (with-current-buffer "*OpenSpec Cockpit*"
                    (should-not (oref (me-spec-cockpit-tests--section
                                       'feature "fb")
                                      hidden))
                    (should (oref (me-spec-cockpit-tests--section 'feature "fa")
                                  hidden))
                    (should (eq (me-spec-cockpit-tests--section 'feature "fb")
                                (car (seq-filter
                                      (lambda (section)
                                        (eq (oref section type) 'feature))
                                      (oref (me-spec-cockpit-tests--section
                                             'features nil)
                                            children))))))))))
        (when (get-buffer "*OpenSpec Cockpit*")
          (kill-buffer "*OpenSpec Cockpit*"))))))

(ert-deftest me-spec-cockpit-live-round-and-reports ()
  "A running round shows its phase and change; reports list what stayed open."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write store "features/fl/state" "phase=run\nround=02\nchanges=ca,cb\nreason=\n")
    (me-spec-cockpit-tests--write store "features/fl/goal.md" "# Goal\n")
    (me-spec-cockpit-tests--write
     store "features/fl/rounds/02-ca.autopilot.md"
     (concat "# Autopilot report: ca\n\n- verdict:\n\n```\nverdict=fold\nopen-questions:\n- old.clj:1 fixed later\n"
             "outside-the-diff:\n```\n- verdict:\n\n```\nverdict=clean\ndropped:\n- x nit\nopen-questions:\n"
             "- a.clj:9 tie order\noutside-the-diff:\n- b.clj:3 other window\n```\n\n"
             "- commit: abc\n- result: autopilot result=clean reason=ok commit=abc report=x\n"))
    (me-spec-cockpit-tests--write store "features/fl/rounds/02-cb.autopilot.md" "# Autopilot report: cb\n\n- mode: branch\n")
    (me-spec-cockpit-tests--write
     store "changes/ca/design.md"
     "# Design\n\n## Decisions taken without the user\n\n- **Lead one**: why.\n- Plain two\n\n## Risks\n\n- not this\n")
    (me-spec-cockpit-tests--write store "changes/cb/tasks.md" "## 1. G\n\n- [x] 1.1 Done\n- [ ] 1.2 Next\n")
    (let ((data (me/spec-cockpit--feature-data "fl" (expand-file-name "features/fl" store) '("fl"))))
      (should (equal (seq-take (plist-get data :live) 6) '(:phase "run" :change "cb" :index 2)))
      (should (equal (plist-get (plist-get (plist-get data :live) :tasks) :done) 1))
      (let ((ca (car (plist-get data :reports))))
        (should (equal (plist-get (plist-get ca :report) :open) '("a.clj:9 tie order")))
        (should (equal (plist-get (plist-get ca :report) :outside) '("b.clj:3 other window")))
        (should (equal (plist-get ca :decisions) '("Lead one" "Plain two"))))
      (should-not (plist-get (plist-get (nth 1 (plist-get data :reports)) :report) :result)))
    (let ((data (me/spec-cockpit--feature-data "fl" (expand-file-name "features/fl" store) nil)))
      (should-not (plist-get data :live))
      (with-temp-buffer
        (magit-section-mode)
        (let ((inhibit-read-only t))
          (me/spec-cockpit--insert-report (nth 1 (plist-get data :reports))))
        (should (string-match-p "■ sem resultado" (buffer-string)))))
    (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
              ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
              ((symbol-function 'me/spec-org-linked) (lambda () nil)))
      (with-temp-buffer
        (me/spec-cockpit-mode)
        (let ((inhibit-read-only t))
          (me/spec-cockpit--insert store (list :matched t :features '("fl")) '("fl")))
        (let ((text (buffer-string)))
          (should (string-match-p "^  fl .*▶ run 2/2 .*rodada 2$" text))
          (should (string-match-p "^      ▶ cb .*  1/2" text))
          (should (string-match-p "^      autopilot ca .*✓ limpo  abertos 1 · fora 1 · decisões 2$" text))
          (should (string-match-p "^        \\? a.clj:9 tie order$" text))
          (should (string-match-p "^        ↗ b.clj:3 other window$" text))
          (should (string-match-p "^        ◇ Lead one$" text))
          (should (string-match-p "^      autopilot cb .*◐ rodando" text)))
        (let (shown)
          (cl-letf (((symbol-function 'me/spec--show-file) (lambda (title _file) (setq shown title))))
            (goto-char (point-min))
            (re-search-forward "^        \\? ")
            (me/spec-cockpit-visit)
            (should (equal shown "02-ca.autopilot.md"))
            (re-search-forward "^        ◇ ")
            (me/spec-cockpit-visit)
            (should (equal shown "design.md"))))))))

(ert-deftest me-spec-cockpit-notion ()
  "N types an org-task request for the linked task; no task points to t."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write store "changes/cn/tasks.md" "## 1. G\n\n- [ ] 1.1 Open\n")
    (me-spec-cockpit-tests--write store "changes/cz/tasks.md" "## 1. G\n\n- [ ] 1.1 Open\n")
    (let* ((org (me-spec-cockpit-tests--write store "t.org" "* TODO Ship cn\n* TODO Other\n"))
           (marker (with-current-buffer (find-file-noselect org)
                     (goto-char (point-min)) (point-marker)))
           sent)
      (unwind-protect
          (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                    ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                    ((symbol-function 'me/spec-org-linked)
                     (lambda () (list (cons "cn" (list (cons "TODO Ship cn" marker))))))
                    ((symbol-function 'me/spec-agents--choose) (lambda (&rest _) (list :name "s")))
                    ((symbol-function 'me/spec-agents-send) (lambda (_agent text) (setq sent text))))
            (with-temp-buffer
              (me-spec-cockpit-tests--insert store)
              (goto-char (point-min))
              (re-search-forward "^  cn ")
              (me/spec-cockpit-notion)
              (should (equal sent (format "Use a skill org-task para enviar ao Notion, ou atualizar lá, a task \"Ship cn\" (%s:1), ligada à change cn."
                                          (abbreviate-file-name org))))
              (setq sent nil)
              (re-search-forward "^      org ")
              (me/spec-cockpit-notion)
              (should (string-match-p "\"Ship cn\" .*change cn\\.$" sent))
              (goto-char (point-min))
              (re-search-forward "^  cz ")
              (should-error (me/spec-cockpit-notion) :type 'user-error)))
        (kill-buffer (marker-buffer marker))))))

(ert-deftest me-spec-cockpit-accept-and-propose ()
  "y accepts a supervisor decision in decisions.md; p asks for a propose text."
  (me-spec-cockpit-tests--with-store store
    (let ((file (me-spec-cockpit-tests--write
                 store "features/fy/decisions.md"
                 (concat "# Decisions\n\n"
                         "## Q1. Open?\n\n- Answer: pending\n\n"
                         "## Q2. Decided?\n\n- Answer: decided by the supervisor, pending the user's review\n"
                         "- Decision: D2 (2026-12-11, supervisor): keep it\n"))))
      (me-spec-cockpit-tests--write store "features/fy/state" "phase=stop\nround=01\nreason=cap\n")
      (me-spec-cockpit-tests--write store "features/fy/goal.md"
                                    "# Goal\n\n## Deferred\n\n- DF1. Later thing. Source: F01.2. Status: candidate\n")
      (let (sent)
        (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                  ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                  ((symbol-function 'me/spec-org-linked) (lambda () nil))
                  ((symbol-function 'me/spec-agents--choose) (lambda (&rest _) (list :name "s")))
                  ((symbol-function 'me/spec-agents-send) (lambda (_agent text) (setq sent text))))
          (with-temp-buffer
            (me/spec-cockpit-mode)
            (let ((inhibit-read-only t))
              (me/spec-cockpit--insert store (list :matched t :features '("fy")) nil))
            (goto-char (point-min))
            (re-search-forward "^      Q1 ")
            (should-error (me/spec-cockpit-accept) :type 'user-error)
            (re-search-forward "^      Q2 ")
            (me/spec-cockpit-accept)
            (should (string-match-p (format-time-string "^- Answer: accepted by the user (%F)$")
                                    (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should (string-match-p "^- Decision: D2" (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should-not (string-match-p "Q2 " (buffer-string)))
            (goto-char (point-min))
            (re-search-forward "^        DF1 ")
            (me/spec-cockpit-propose-deferred)
            (should (equal sent "/opsx-supervisor fy: redija o texto de /openspec-propose para o DF1 (Later thing)")))))
      (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer)))))

(ert-deftest me-spec-cockpit-accept-round-block ()
  "A round block with several decisions shows their count; y takes one at a time."
  (me-spec-cockpit-tests--with-store store
    (let ((file (me-spec-cockpit-tests--write
                 store "features/fr/decisions.md"
                 (concat "# Decisions\n\n"
                         "## Q7. Round 03 (2026-12-09)\n\n"
                         "- D8: first rule\n- Answer: decided by the supervisor, pending the user's review.\n\n"
                         "- D9: second rule\n- Answer: the user, 2026-12-09.\n\n"
                         "- D10: third rule\n- Answer: decided by the supervisor, pending the user's review.\n"))))
      (me-spec-cockpit-tests--write store "features/fr/state" "phase=stop\nround=03\nreason=cap\n")
      (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                ((symbol-function 'me/spec-org-linked) (lambda () nil)))
        (with-temp-buffer
          (me/spec-cockpit-mode)
          (let ((inhibit-read-only t))
            (me/spec-cockpit--insert store (list :matched t :features '("fr")) nil))
          (goto-char (point-min))
          (re-search-forward "^      Q7 .*revisar 2$")
          (let ((item (oref (magit-current-section) value)))
            (should (equal (me/spec-cockpit--accept-item item) "D8 aceita (Q7); mais 1 para revisar"))
            (should (equal (me/spec-cockpit--accept-item item) "D10 aceita (Q7)")))
          (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should (= 2 (me/spec-cockpit--count-reviews
                          (replace-regexp-in-string "accepted by the user ([-0-9]+)"
                                                    "decided by x, pending the user's review" text))))
            (should (= 0 (me/spec-cockpit--count-reviews text))))))
      (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer)))))

(ert-deftest me-spec-cockpit-idle-section ()
  "A feature without a state file goes to the folded Idle section."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write store "features/fi/goal.md" "# Goal\n")
    (me-spec-cockpit-tests--write store "features/fi/decisions.md" "# D\n\n## Q1. Open?\n\n- Answer: pending\n")
    (me-spec-cockpit-tests--write store "features/fs/state" "phase=stop\nround=01\nreason=cap\n")
    (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
              ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
              ((symbol-function 'me/spec-org-linked) (lambda () nil)))
      (with-temp-buffer
        (me/spec-cockpit-mode)
        (let ((inhibit-read-only t))
          (me/spec-cockpit--insert store nil nil))
        (let ((text (buffer-string)))
          (should (string-match-p "perguntas 1 ·" header-line-format)) ;. the totals count every question
          (should (string-match-p "^Features  1$" text))
          (should (string-match-p "^Paradas  1  sem estado do supervisor · 1 pergunta$" text)))
        (should (oref (me-spec-cockpit-tests--section 'idle nil) hidden))))))

(ert-deftest me-spec-cockpit-decisions-since-round ()
  "Decisions already committed before the round started are left out."
  (skip-unless (executable-find "git"))
  (me-spec-cockpit-tests--with-store store
    (let ((design (me-spec-cockpit-tests--write
                   store "changes/cg/design.md"
                   "# D\n\n## Decisions taken without the user\n\n- **Old one**: x.\n"))
          (default-directory store)
          (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t" "GIT_COMMITTER_NAME=t"
                                         "GIT_COMMITTER_EMAIL=t@t" "GIT_AUTHOR_DATE=2026-01-01T00:00:00"
                                         "GIT_COMMITTER_DATE=2026-01-01T00:00:00")
                                       process-environment)))
      (call-process "git" nil nil nil "init" "-q")
      (call-process "git" nil nil nil "add" ".")
      (call-process "git" nil nil nil "commit" "-q" "-m" "c")
      (write-region "# D\n\n## Decisions taken without the user\n\n- **Old one**: x.\n- **New one**: y.\n"
                    nil design nil 'silent)
      (clrhash me/spec-cockpit--committed-cache)
      (should (equal (me/spec-cockpit--decisions "cg") '("Old one" "New one")))
      (should (equal (me/spec-cockpit--decisions "cg" (encode-time '(0 0 0 2 1 2026 nil nil t)))
                     '("New one")))
      (should (equal (me/spec-cockpit--decisions "cg" (encode-time '(0 0 0 1 1 2025 nil nil t)))
                     '("Old one" "New one"))))))

(ert-deftest me-spec-cockpit-prewarm-steps ()
  "Prewarm runs one step per idle moment and stops after the last."
  (let (scheduled)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (_secs _repeat _fn &rest args) (push (car args) scheduled)))
              ((symbol-function 'me/spec-org-linked) (lambda () nil))
              ((symbol-function 'me/spec-cockpit--insert) (lambda (&rest _) nil))
              ((symbol-function 'me/spec--store) (lambda () "/tmp")))
      (me/spec-cockpit-prewarm)
      (me/spec-cockpit-prewarm 1)
      (me/spec-cockpit-prewarm 2))
    (should (equal scheduled '(2 1)))))

;;; Merge requests and closing a delivery

(ert-deftest me-spec-cockpit-mr-parse-and-text ()
  "The script output gives the unpushed count and the merge request; the row says what waits."
  (should-not (me/spec-cockpit--mr-parse ""))
  (should (equal (me/spec-cockpit--mr-parse "unpushed=3\n") '(:unpushed 3 :mr nil)))
  (should (equal (me/spec-cockpit--mr-parse "unpushed=-1\n") '(:unpushed nil :mr nil)))
  (let ((data (me/spec-cockpit--mr-parse
               (concat "unpushed=1\n{\"iid\":12,\"state\":\"opened\",\"draft\":false,\"url\":\"https://g/12\","
                       "\"notes\":4,\"merge\":\"mergeable\",\"pipeline\":\"success\"}\n"))))
    (should (equal (plist-get (plist-get data :mr) :url) "https://g/12"))
    (should (equal (substring-no-properties (me/spec-cockpit--mr-text data))
                   "MR !12 aberto · pipeline success · pronto para merge · 4 notas · 1 commit sem push"))
    (should (me/spec-cockpit--mr-pending-p data)))
  (should (equal (substring-no-properties (me/spec-cockpit--mr-text '(:unpushed 2 :mr nil)))
                 "sem MR · 2 commits sem push"))
  (should (equal (substring-no-properties
                  (me/spec-cockpit--mr-text
                   '(:unpushed 0 :mr (:iid 5 :state "opened" :draft t :merge "discussions_not_resolved" :notes 0))))
                 "MR !5 rascunho · discussions not resolved"))
  (let ((merged '(:unpushed 0 :mr (:iid 7 :state "merged" :merge "not_open" :notes 1))))
    (should (equal (substring-no-properties (me/spec-cockpit--mr-text merged)) "MR !7 mergeado · 1 notas"))
    (should-not (me/spec-cockpit--mr-pending-p merged)))
  (should-not (me/spec-cockpit--mr-pending-p '(:unpushed nil :mr nil)))
  (should-not (me/spec-cockpit--mr-text nil)))

(ert-deftest me-spec-cockpit-mr-row-keys-and-finished ()
  "A goal-met feature with work to push stays under Features; o opens, P types the push."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write
     store "features/fg/goal.md"
     (format "# Goal\n\n- Worktree: %s\n- Branch: `feat/g`\n- Changes: `cg`\n" store))
    (me-spec-cockpit-tests--write store "features/fg/state" "phase=stop\nround=01\nreason=goal-met\n")
    (me-spec-cockpit-tests--write store "changes/cg/tasks.md" "## 1. Done\n\n- [x] 1.1 It\n")
    (let ((me/spec-cockpit--mrs (make-hash-table :test 'equal))
          (target (cons store "feat/g"))
          opened sent)
      (puthash target (cons (current-time) '(:unpushed 2 :mr nil)) me/spec-cockpit--mrs)
      (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                ((symbol-function 'me/spec-runs) (lambda () nil))
                ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                ((symbol-function 'me/spec-org-linked) (lambda () nil))
                ((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url)))
                ((symbol-function 'me/spec-agents--choose) (lambda (&rest _) (list :name "s")))
                ((symbol-function 'me/spec-agents-send) (lambda (_agent text) (setq sent text))))
        (with-temp-buffer
          (me/spec-cockpit-mode)
          (let ((inhibit-read-only t))
            (me/spec-cockpit--insert store (list :matched nil) nil))
          (let ((text (buffer-string)))
            (should (string-match-p "^Features  1" text))
            (should-not (string-match-p "^Concluídas" text))
            (should (string-match-p "^      sem MR · 2 commits sem push$" text)))
          (goto-char (point-min))
          (re-search-forward "sem MR")
          (should-error (me/spec-cockpit-open-mr) :type 'user-error)
          (me/spec-cockpit-push)
          (should (equal sent (format "Faz o push do branch feat/g (worktree %s) e abre o MR no GitLab, com a descrição da task ligada (skill org-task)."
                                      (abbreviate-file-name store))))
          (puthash target (cons (current-time)
                                '(:unpushed 0 :mr (:iid 9 :state "opened" :url "https://g/9" :notes 0)))
                   me/spec-cockpit--mrs)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (me/spec-cockpit--insert store (list :matched nil) nil))
          (goto-char (point-min))
          (re-search-forward "^  fg")
          (me/spec-cockpit-open-mr)
          (should (equal opened "https://g/9"))
          (me/spec-cockpit-push)
          (should (string-match-p "o MR !9 já está aberto" sent))
          (puthash target (cons (current-time) '(:unpushed 0 :mr (:iid 9 :state "merged" :notes 0)))
                   me/spec-cockpit--mrs)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (me/spec-cockpit--insert store (list :matched nil) nil))
          (should (string-match-p "^Concluídas  1" (buffer-string))))))))

(ert-deftest me-spec-cockpit-close ()
  "C marks the change's open Org tasks DONE, saves them and types archive plus Notion."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--write store "changes/ca/tasks.md" "## 1. Done\n\n- [x] 1.1 It\n")
    (let* ((org (me-spec-cockpit-tests--write store "inbox.org" "* TODO One\n* TODO Other\n"))
           (buffer (find-file-noselect org))
           (marker (with-current-buffer buffer (point-min-marker)))
           asked sent)
      (unwind-protect
          (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                    ((symbol-function 'me/spec-runs) (lambda () nil))
                    ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                    ((symbol-function 'me/spec-org-linked) (lambda () (list (list "ca" (cons "TODO One" marker)))))
                    ((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) t))
                    ((symbol-function 'me/spec-agents--choose) (lambda (&rest _) (list :name "s")))
                    ((symbol-function 'me/spec-agents-send) (lambda (_agent text) (setq sent text))))
            (with-temp-buffer
              (me/spec-cockpit-mode)
              (setq me/spec-cockpit--scope (list :matched nil))
              (me/spec-cockpit-close "ca")
              (should (equal asked "Fechar ca: 1 task Org como DONE e arquivar e atualizar o Notion? "))
              (should (string-prefix-p "* DONE One\n* TODO Other" (with-current-buffer buffer (buffer-string))))
              (should-not (buffer-modified-p buffer))
              (should (equal sent (format "/openspec-archive-change ca (depois, use a skill org-task para atualizar no Notion a task \"One\" (%s:1), já marcada DONE no org)"
                                          (abbreviate-file-name org))))))
        (kill-buffer buffer)))))

(ert-deftest me-spec-cockpit-keys-follow-the-grammar ()
  "The cockpit takes no shared key and its own are behind x, / and the decisions."
  (map-keymap-internal ;. the mode's own keys, not those of its parent
   (lambda (event _command)
     (should-not (keymap-lookup me/panel-mode-map (key-description (vector event)))))
   me/spec-cockpit-mode-map)
  (pcase-dolist (`(,key . ,command) ;. under the letter each had
                 '(("a" . me/spec-cockpit-apply) ("d" . me/spec-cockpit-diff)
                   ("w" . me/spec-cockpit-worktree) ("t" . me/spec-cockpit-create-task)
                   ("A" . me/spec-cockpit-archive) ("C" . me/spec-cockpit-close)
                   ("r" . me/spec-cockpit-supervise) ("k" . me/spec-cockpit-stop-supervisor)
                   ("h" . me/spec-cockpit-handback) ("f" . me/spec-cockpit-propose-deferred)
                   ("o" . me/spec-cockpit-open-mr) ("P" . me/spec-cockpit-push)
                   ("N" . me/spec-cockpit-notion)
                   ("R" . me/spec-cockpit-resume) ("l" . me/spec-cockpit-last-reply)))
    (let ((row (transient-get-suffix 'me/spec-cockpit-verbs key)))
      (should (eq (plist-get (if (numberp (car row)) (nth 2 row) (cdr row)) :command)
                  command))))
  (dolist (key '("F" "s"))
    (should (transient-get-suffix 'me/spec-cockpit-filters key)))
  (should-not (ignore-errors (transient-get-suffix 'me/spec-cockpit-verbs "D"))) ;. d is its key now
  (with-temp-buffer
    (me/spec-cockpit-mode)
    (pcase-dolist (`(,key . ,command)
                   '(("RET" . me/panel-visit) ("o" . me/panel-visit-other)
                     ("SPC" . me/panel-preview) ("g" . me/panel-refresh) ("q" . quit-window)
                     ("?" . me/panel-menu) ("/" . me/panel-filter) ("c" . me/panel-clear)
                     ("x" . me/panel-verbs) ("y" . me/panel-accept) ("e" . me/panel-answer)
                     ("m" . me/panel-mark) ("U" . me/panel-unmark-all)
                     ("d" . me/panel-task-deadline) ("s" . me/panel-task-schedule)
                     ("t" . me/panel-task-state) ("w" . me/panel-task-refile)
                     ("h" . me/panel-free-key) ("p" . me/panel-previous-item)))
      (should (equal (list key (key-binding (kbd key))) (list key command))))
    (should (equal me/panel-decide-functions
                   '(:accept me/spec-cockpit-accept :answer me/spec-cockpit-edit
                             :mark me/spec-cockpit-mark :unmark me/spec-cockpit-unmark-all)))
    (let ((last-command-event ?d))
      (should (string-prefix-p "d: agora é x d, diff"
                               (cadr (should-error (me/panel-free-key) :type 'user-error)))))))

(ert-deftest me-spec-cockpit-clear-shows-every-item ()
  "C ends the focus view and the sprint window and keeps the scope."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (cl-letf (((symbol-function 'me/spec-agents) #'ignore)
              ((symbol-function 'me/spec-runs) #'ignore)
              ((symbol-function 'me/spec-org-deliveries) #'ignore)
              ((symbol-function 'me/spec-org-linked) #'ignore))
      (with-temp-buffer
        (me/spec-cockpit-mode)
        (let ((me/panel-scope "pessoal"))
          (setq me/spec-cockpit--focus t
                me/spec-cockpit--sprint-end (current-time))
          (me/spec-cockpit-refresh)
          (me/panel-clear)
          (should-not me/spec-cockpit--focus)
          (should-not me/spec-cockpit--sprint-end)
          (should (equal me/panel-scope "pessoal"))
          (should (string-match-p "^      G1    Open one$" (buffer-string))))))))

(ert-deftest me-spec-cockpit-opens-here-beside-and-preview ()
  "RET, o and SPC open a question; an agent already shown stays in its window."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (let ((session (generate-new-buffer "*cockpit-session*"))
          (panel (generate-new-buffer "*cockpit-test*")))
      (unwind-protect
          (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                    ((symbol-function 'me/spec-runs) (lambda () nil))
                    ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                    ((symbol-function 'me/spec-org-linked) (lambda () nil)))
            (save-window-excursion
              (delete-other-windows)
              (switch-to-buffer panel)
              (me/spec-cockpit-mode)
              (me/spec-cockpit-refresh)
              (goto-char (point-min))
              (re-search-forward "^ +Q1 ")
              (let ((window (selected-window)))
                (me/panel-preview)
                (should (eq (selected-window) window))
                (should (eq (window-buffer window) panel))
                (should (= (length (window-list)) 2))
                (me/panel-preview)
                (should (= (length (window-list)) 2))
                (me/panel-visit-other)
                (should-not (eq (selected-window) window))
                (should (string-search "Pending thing" (buffer-string)))
                (delete-other-windows window)
                (select-window window)
                (me/panel-visit)
                (should (= (length (window-list)) 1))
                (should (string-search "Pending thing" (buffer-string))))
              (switch-to-buffer panel)
              (let ((inhibit-read-only t))
                (erase-buffer)
                (magit-insert-section (root)
                  (magit-insert-section (agent session) (insert "session\n"))))
              (goto-char (point-min))
              (let ((window (selected-window))
                    (other (split-window)))
                (set-window-buffer other session)
                (me/panel-preview)
                (should (eq (selected-window) window))
                (me/panel-visit)
                (should (eq (selected-window) other))
                (should (= (length (window-list)) 2)))))
        (kill-buffer session)
        (kill-buffer panel)))))

(ert-deftest me-spec-cockpit-refresh-follows-the-entry ()
  "After a redraw point is on the same change, though a line was added above it."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (cl-letf (((symbol-function 'me/spec-runs) (lambda () nil))
              ((symbol-function 'me/spec-agents) (lambda () nil)))
      (with-temp-buffer
        (me/spec-cockpit-mode)
        (me/spec-cockpit-refresh)
        (goto-char (point-min))
        (re-search-forward "^Changes")
        (magit-section-forward)
        (let ((change (oref (magit-current-section) value))
              (line (line-number-at-pos)))
          (me-spec-cockpit-tests--write store "features/aaa-new/state" "phase=stop\nround=01\n")
          (me/spec-cockpit-refresh)
          (should (equal (oref (magit-current-section) value) change))
          (should (> (line-number-at-pos) line)))))))

(ert-deftest me-spec-cockpit-yours-and-focus ()
  "A change with only user tasks left has its own section; F keeps what waits."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (me-spec-cockpit-tests--write store "changes/cy/tasks.md"
                                  "## 1. T\n\n- [x] 1.1 Done\n- [ ] 1.2 (user) Look at it\n")
    (me-spec-cockpit-tests--write store "changes/cm/tasks.md"
                                  "## 1. T\n\n- [ ] 1.1 Code\n- [ ] 1.2 (user) Check\n")
    (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
              ((symbol-function 'me/spec-runs) (lambda () nil))
              ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
              ((symbol-function 'me/spec-org-linked) (lambda () nil)))
      (with-temp-buffer
        (me/spec-cockpit-mode)
        (me/spec-cockpit-refresh)
        (let ((text (buffer-string)))
          (should (string-match-p "changes abertas 3 · suas 1 · " header-line-format))
          (should-not (string-match-p "foco" header-line-format))
          (should (string-match-p "^Changes  3$" text))
          (should (string-match-p "^Esperam você  1  só faltam as suas tasks$" text))
          (should (string-match-p "^      G1    Open one$" text)))
        (should (oref (me-spec-cockpit-tests--section 'yours nil) hidden))
        (me/spec-cockpit-focus)
        (let ((text (buffer-string)))
          (should (string-match-p "foco: o que espera por você" header-line-format))
          (should (string-match-p "^Features  1" text)) ;. fa has a question; fb has nothing for the user
          (should (string-match-p "^      Q1    Pending thing\\?$" text))
          (should-not (string-match-p "G1    Open one" text))
          (should (string-match-p "^Changes  1$" text))
          (should (string-match-p "^      1\\.2   você Check$" text))
          (should-not (string-match-p "1\\.1   Code" text))
          (should (string-match-p "^      1\\.2   você Look at it$" text)))
        (should-not (oref (me-spec-cockpit-tests--section 'yours nil) hidden))
        (me/spec-cockpit-focus)
        (should (string-match-p "^Changes  3$" (buffer-string)))))))

(defun me-spec-cockpit-tests--heading (title &optional scope)
  "Add the heading TITLE of SCOPE to the current Org buffer and return its marker."
  (goto-char (point-max))
  (let ((start (point)))
    (insert "* TODO " title "\n"
            (if scope (format ":PROPERTIES:\n:TASK_PROFILE: %s\n:END:\n" scope) ""))
    (copy-marker start)))

(ert-deftest me-spec-cockpit-scope-rules ()
  "A change takes its linked heading's scope, else its worktree's, else its name's."
  (let ((me/panel-scope-paths '(("~/repos/acme/" . "acme")))
        (me/panel-scope-change-patterns '(("\\`payments-" . "acme")
                                          ("\\`linked-" . "pessoal")))
        (features '((:name "f1" :target ("~/repos/acme/wt" . "b") :changes ("in-worktree"))
                    (:name "f2" :changes ("add-dota2" "payments-x")))))
    (cl-letf (((symbol-function 'me/spec-cockpit--worktree-dir) #'ignore))
      (with-temp-buffer
        (org-mode)
        (let ((linked `(("linked-x" ("TODO Work" . ,(me-spec-cockpit-tests--heading
                                                     "Work" "acme"))))))
          (should (equal (me/spec-cockpit--change-scope "linked-x" linked features)
                         "acme"))
          (should (equal (me/spec-cockpit--change-scope "in-worktree" linked features)
                         "acme"))
          (should (equal (me/spec-cockpit--change-scope "payments-backoffice-x" linked features)
                         "acme"))
          (should (equal (me/spec-cockpit--change-scope "add-dota2" linked features)
                         "pessoal"))
          (should (equal (me/spec-cockpit--feature-scope (cadr features) linked features)
                         "acme"))
          (should (equal (me/spec-cockpit--run-scope '(:feature "f1") linked features)
                         "acme"))
          (should (equal (me/spec-cockpit--run-scope '(:change "add-dota2") linked features)
                         "pessoal")))))
    (should (equal (me/spec-cockpit--agent-scope '(:dir "~/repos/acme/x/")) "acme"))
    (should (equal (me/spec-cockpit--agent-scope '(:dir "~/.emacs.d/")) "pessoal"))))

(ert-deftest me-spec-cockpit-scope ()
  "Under a scope the totals, the sections and the linked headings are only its own."
  (me-spec-cockpit-tests--with-store store
    (dolist (change '("payments-refund" "dotfiles-cleanup"))
      (me-spec-cockpit-tests--write
       store (format "changes/%s/tasks.md" change) "## 1. T\n\n- [ ] 1.1 Do it\n"))
    (let ((me/panel-scope "acme")
          (me/panel-scope-change-patterns '(("\\`payments-" . "acme"))))
      (with-temp-buffer
        (org-mode)
        (let ((linked `(("payments-refund"
                         ("TODO Refund work" . ,(me-spec-cockpit-tests--heading
                                                 "Refund work" "acme"))
                         ("TODO Home note" . ,(me-spec-cockpit-tests--heading "Home note")))
                        ("dotfiles-cleanup"
                         ("TODO Dotfiles" . ,(me-spec-cockpit-tests--heading "Dotfiles"))))))
          (cl-letf (((symbol-function 'me/spec-agents) #'ignore)
                    ((symbol-function 'me/spec-runs) #'ignore)
                    ((symbol-function 'me/spec-cockpit--worktree-dir) #'ignore)
                    ((symbol-function 'me/spec-org-linked) (lambda () linked)))
            (with-temp-buffer
              (me/spec-cockpit-mode)
              (setq me/spec-cockpit--marked '("dotfiles-cleanup"))
              (me/spec-cockpit-refresh)
              (should (eq (key-binding "S") #'me/panel-scope-set))
              (should (string-search "changes abertas 1 · " header-line-format))
              (should (string-search "entregas 1 · " header-line-format))
              (should (string-search "escopo: acme" header-line-format))
              (should-not (string-search "marcadas" header-line-format))
              (should (string-search "payments-refund" (buffer-string)))
              (should (string-search "Refund work" (buffer-string)))
              (should-not (string-search "Home note" (buffer-string)))
              (should-not (string-search "dotfiles-cleanup" (buffer-string)))
              (let ((me/panel-scope "globex"))
                (me/spec-cockpit-refresh)
                (should (string-search "changes abertas 0 · " header-line-format))
                (should (string-search "entregas 0 · " header-line-format))
                (should-not (string-search "payments-refund" (buffer-string)))))))))))

;;; Marks

(ert-deftest me-spec-cockpit-marks-tasks-and-changes-apart ()
  "M marks an Org task row, else the change; g keeps both and U clears both."
  (me-spec-cockpit-tests--with-store store
    (dolist (change '("linked" "shipped"))
      (me-spec-cockpit-tests--write
       store (format "changes/%s/tasks.md" change) "## 1. T\n\n- [ ] 1.1 Do it\n"))
    (let* ((file (me-spec-cockpit-tests--write store "org/work.org" "* TODO One\n* TODO Two\n"))
           (org (find-file-noselect file))
           (one (with-current-buffer org (copy-marker (point-min))))
           (two (with-current-buffer org
                  (goto-char (point-min))
                  (forward-line 1)
                  (copy-marker (point)))))
      (unwind-protect
          (cl-letf (((symbol-function 'me/spec-agents) #'ignore)
                    ((symbol-function 'me/spec-runs) #'ignore)
                    ((symbol-function 'me/spec-cockpit--running) #'ignore)
                    ((symbol-function 'me/spec-cockpit--worktree-dir) #'ignore)
                    ((symbol-function 'me/spec-org-linked)
                     (lambda () `(("linked" ("TODO One" . ,one)))))
                    ((symbol-function 'me/spec-org-deliveries)
                     (lambda () `((:change "shipped" :progress (0 . 1)
                                           :tasks ((:title "TODO Two" :marker ,two)))))))
            (with-temp-buffer
              (me/spec-cockpit-mode)
              (setq me/spec-cockpit--scope (list :matched nil))
              (me/spec-cockpit-refresh)
              (cl-flet ((press (key row)
                          (goto-char (point-min))
                          (re-search-forward row)
                          (beginning-of-line)
                          (call-interactively (key-binding key)))
                        (dots ()
                          (sort (mapcar (lambda (overlay)
                                          (save-excursion
                                            (goto-char (overlay-start overlay))
                                            (string-trim (buffer-substring-no-properties
                                                          (point) (line-end-position)))))
                                        (seq-filter (lambda (overlay) (overlay-get overlay 'me/panel-mark))
                                                    (overlays-in (point-min) (point-max))))
                                #'string<)))
                (press "m" "TODO One")
                (press "m" "TODO Two")
                (should (= (length (dots)) 2))
                (should (string-search "● 2 marcadas" header-line-format))
                (should-not me/spec-cockpit--marked)
                (press "m" "^  linked ")
                (press "m" "^  shipped ") ;. a delivery: the change, not its tasks
                (should (equal me/spec-cockpit--marked '("linked" "shipped")))
                (should (= (length (dots)) 2))
                (me/spec-cockpit-refresh)
                (should (= (length (dots)) 2))
                (should (equal me/spec-cockpit--marked '("linked" "shipped")))
                (call-interactively (key-binding "U"))
                (should-not (dots))
                (should-not me/panel--marks)
                (should-not me/spec-cockpit--marked)
                (should-not (string-search "marcada" header-line-format)))))
        (with-current-buffer org (set-buffer-modified-p nil))
        (kill-buffer org)))))

;;; Writes to the store

(defun me-spec-cockpit-tests--read (file)
  "Return the text of FILE as it is on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun me-spec-cockpit-tests--item (file owner id &optional tasks)
  "Return the item ID of OWNER in FILE, of tasks.md when TASKS is non-nil."
  (seq-find (lambda (item) (equal (plist-get item :id) id))
            (funcall (if tasks #'me/spec--parse-tasks #'me/spec--parse-decisions) file owner)))

(defmacro me-spec-cockpit-tests--writing (&rest body)
  "Run BODY with a `store' that holds decisions.md and tasks.md of its own.
`decisions' and `tasks' are the two files, `today' the date written."
  `(me-spec-cockpit-tests--with-store store
     (let ((decisions (me-spec-cockpit-tests--write
                       store "features/fw/decisions.md"
                       (concat "# Decisions\n\n"
                               "## Q1. Open?\n\n- Answer: pending\n\n"
                               "## Q2. Decided?\n\n"
                               "- Answer: decided by the supervisor, pending the user's review\n"
                               "- Decision: D2 (2026-12-11, supervisor): keep it\n\n"
                               "## Q3. Closed?\n\n- Answer: the user, 2026-12-09.\n")))
           (tasks (me-spec-cockpit-tests--write
                   store "changes/cw/tasks.md"
                   (concat "## 1. T\n\n- [ ] 1.1 (user) Look at it\n  - Verify: the eye\n\n"
                           "- [ ] 1.2 (user) Look again\n\n## 2. U\n\n- [ ] 2.1 Build it\n")))
           (today (format-time-string "%F"))
           (me/panel-task--last nil)
           (inhibit-message t))
       (ignore decisions tasks today)
       (unwind-protect (progn ,@body)
         (dolist (buffer (buffer-list))
           (when (and (buffer-file-name buffer) (file-in-directory-p (buffer-file-name buffer) store))
             (with-current-buffer buffer (set-buffer-modified-p nil))
             (kill-buffer buffer)))))))

(ert-deftest me-spec-cockpit-answer-writes-one-line-and-u-takes-it-back ()
  "An answer replaces the review line, else the pending one, with date and text."
  (me-spec-cockpit-tests--writing
   (let ((before (me-spec-cockpit-tests--read decisions)))
     (pcase-dolist (`(,id . ,old) '(("Q1" . "- Answer: pending\n")
                                    ("Q2" . "- Answer: decided by the supervisor, pending the user's review\n")))
       (should (equal (me/spec-cockpit--answer-item
                       (me-spec-cockpit-tests--item decisions "fw" id) "  go on \n")
                      "rode /opsx-supervisor fw para seguir a resposta"))
       (should (equal (me-spec-cockpit-tests--read decisions)
                      (string-replace old (format "- Answer: the user, %s: \"go on\"\n" today) before)))
       (me/panel-undo)
       (should (equal (me-spec-cockpit-tests--read decisions) before)))
     (should-not (me/spec-cockpit--answer-item
                  (me-spec-cockpit-tests--item decisions "fw" "Q1") "  "))
     (should-error (me/spec-cockpit--answer-item
                    (me-spec-cockpit-tests--item decisions "fw" "Q3") "x")
                   :type 'user-error)
     (should (equal (me-spec-cockpit-tests--read decisions) before)))))

(ert-deftest me-spec-cockpit-accept-is-undone-and-writes-nothing-when-gone ()
  "Y of the cockpit is undone by u; a decided or removed item writes nothing."
  (me-spec-cockpit-tests--writing
   (let ((before (me-spec-cockpit-tests--read decisions))
         (item (me-spec-cockpit-tests--item decisions "fw" "Q2")))
     (should (equal (me/spec-cockpit--accept-item item) "D2 aceita (Q2)"))
     (should (string-search (format "- Answer: accepted by the user (%s)\n" today)
                            (me-spec-cockpit-tests--read decisions)))
     (should-error (me/spec-cockpit--accept-item item) :type 'user-error)
     (me/panel-undo)
     (should (equal (me-spec-cockpit-tests--read decisions) before))
     (me-spec-cockpit-tests--write store "features/fw/decisions.md" "# Decisions\n")
     (should-error (me/spec-cockpit--accept-item item) :type 'user-error)
     (should (equal (me-spec-cockpit-tests--read decisions) "# Decisions\n")))))

(ert-deftest me-spec-cockpit-accept-keeps-unsaved-edits ()
  "With unsaved edits the line is changed in the buffer and nothing is saved."
  (me-spec-cockpit-tests--writing
   (let ((before (me-spec-cockpit-tests--read decisions))
         (item (me-spec-cockpit-tests--item decisions "fw" "Q2")))
     (with-current-buffer (find-file-noselect decisions)
       (goto-char (point-min))
       (forward-line 1)
       (insert "A note of mine.\n\n"))
     (should (string-search "não salvo" (me/spec-cockpit--accept-item item)))
     (should (equal (me-spec-cockpit-tests--read decisions) before))
     (with-current-buffer (find-file-noselect decisions)
       (should (string-search "A note of mine." (buffer-string)))
       (should (string-search "- Answer: accepted by the user" (buffer-string)))
       (should (string-search "- Answer: pending\n" (buffer-string)))))))

(ert-deftest me-spec-cockpit-confirm-checks-only-a-task-of-the-user ()
  "The task is checked with its evidence before the next one; u takes it back."
  (me-spec-cockpit-tests--writing
   (let ((before (me-spec-cockpit-tests--read tasks))
         (evidence (format "  - Evidence: confirmed by the user (%s)\n" today))
         (first (me-spec-cockpit-tests--item tasks "cw" "1.1" t))
         (second (me-spec-cockpit-tests--item tasks "cw" "1.2" t)))
     (me/spec-cockpit--confirm-task first)
     (should (equal (me-spec-cockpit-tests--read tasks)
                    (string-replace "- [ ] 1.1 (user) Look at it\n  - Verify: the eye\n"
                                    (concat "- [x] 1.1 (user) Look at it\n  - Verify: the eye\n" evidence)
                                    before)))
     (should-error (me/spec-cockpit--confirm-task first) :type 'user-error)
     (me/panel-undo)
     (should (equal (me-spec-cockpit-tests--read tasks) before))
     (me/spec-cockpit--confirm-task second) ;. the last one of its section
     (should (string-search (concat "- [x] 1.2 (user) Look again\n" evidence "\n## 2. U")
                            (me-spec-cockpit-tests--read tasks)))
     (let ((written (me-spec-cockpit-tests--read tasks)))
       (should-error (me/spec-cockpit--confirm-task (me-spec-cockpit-tests--item tasks "cw" "2.1" t))
                     :type 'user-error)
       (should (equal (me-spec-cockpit-tests--read tasks) written))))))

;;; What waits for the user

(ert-deftest me-spec-cockpit-waiting-is-what-the-header-says ()
  "The function and the header give one number, a current change included."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (dolist (change '("payments-check" "dotfiles-check"))
      (me-spec-cockpit-tests--write store (format "changes/%s/tasks.md" change)
                                    "## 1. T\n\n- [x] 1.1 Done\n- [ ] 1.2 (user) Look at it\n"))
    (let ((me/panel-scope-change-patterns '(("\\`payments-" . "acme"))))
      (cl-letf (((symbol-function 'me/spec-agents) #'ignore)
                ((symbol-function 'me/spec-runs) #'ignore)
                ((symbol-function 'me/spec-org-deliveries) #'ignore)
                ((symbol-function 'me/spec-org-linked) #'ignore)
                ((symbol-function 'me/spec-cockpit--worktree-dir) #'ignore))
        (cl-flet ((counts ()
                    (let ((waiting (me/spec-cockpit-waiting)))
                      (list :questions (length (plist-get waiting :questions))
                            :changes (length (plist-get waiting :changes)))))
                  (header (&optional hot)
                    (with-temp-buffer
                      (me/spec-cockpit-mode)
                      (setq me/spec-cockpit--scope (and hot (list :matched t :changes hot)))
                      (me/spec-cockpit-refresh)
                      (should (string-match "perguntas \\([0-9]+\\) .* suas \\([0-9]+\\) " header-line-format))
                      (list :questions (string-to-number (match-string 1 header-line-format))
                            :changes (string-to-number (match-string 2 header-line-format))))))
          (should (equal (counts) '(:questions 1 :changes 2)))
          (should (equal (plist-get (car (plist-get (me/spec-cockpit-waiting) :questions)) :id)
                         "Q1"))
          (should (equal (mapcar (lambda (c) (plist-get c :change))
                                 (plist-get (me/spec-cockpit-waiting) :changes))
                         '("dotfiles-check" "payments-check")))
          (should (equal (header) '(:questions 1 :changes 2)))
          (should (equal (header '("payments-check")) '(:questions 1 :changes 2)))
          (let ((me/panel-scope "acme"))
            (should (equal (counts) '(:questions 0 :changes 1)))
            (should (equal (header) '(:questions 0 :changes 1)))))))))

;;; Layout

(defun me-spec-cockpit-tests--column (name)
  "Return where the counts of the feature NAME start: the column it aligns to."
  (goto-char (point-min))
  (re-search-forward (concat "^  " name " "))
  (let ((end (line-end-position)))
    (re-search-forward "perguntas?\\b" end)
    (goto-char (match-beginning 0))
    (skip-chars-backward "0-9 ")
    (plist-get (cdr (get-text-property (point) 'display)) :align-to)))

(ert-deftest me-spec-cockpit-order-and-feature-lines ()
  "What waits comes before the features; each feature is one aligned line."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (me-spec-cockpit-tests--write store "changes/cy/tasks.md" "## 1. T\n\n- [ ] 1.1 (user) Look\n")
    (me-spec-cockpit-tests--write store "features/fc/state" "phase=stop\nround=06\nreason=needs-user-and-more\n")
    (me-spec-cockpit-tests--write store "features/fz/state" "phase=run\n")
    (me-spec-cockpit-tests--write store "features/idle/goal.md" "# Goal\n") ;. no state: idle
    (me-spec-cockpit-tests--write store "features/over/state" "phase=stop\nreason=goal-met\n")
    (dolist (name '("fb" "fc"))
      (me-spec-cockpit-tests--write
       store (format "features/%s/decisions.md" name)
       "# D\n\n## Q1. A?\n\n- Answer: pending\n\n## Q2. B?\n\n- Answer: pending\n"))
    (cl-letf (((symbol-function 'me/spec-agents) (lambda () (list (list :name "s" :buffer "b" :state 'idle :dir "/tmp"))))
              ((symbol-function 'me/spec-runs) #'ignore)
              ((symbol-function 'me/spec-org-deliveries) (lambda () (list (list :change "ca" :progress '(0 . 1)))))
              ((symbol-function 'me/spec-org-linked) #'ignore))
      (with-temp-buffer
        (me-spec-cockpit-tests--insert store)
        (let* ((text (buffer-string))
               (at (mapcar (lambda (title) (string-match (concat "^" title) text))
                           '("Agentes" "Entregas" "Esperam você" "Features" "Changes" "Paradas" "Concluídas"))))
          (should (cl-every #'integerp at))
          (should (apply #'< at))
          (should (string-match-p "^  fz  *fase run$" text))
          (should-not (string-match-p "\\_<0 \\(pergunta\\|objetivo\\)\\|rodada 0" text))
          (should (string-match-p "2 perguntas · rodada 6$" text)))
        (should (equal (me-spec-cockpit-tests--column "fa")
                         (me-spec-cockpit-tests--column "fb")))
          (should (equal (me-spec-cockpit-tests--column "fb")
                         (me-spec-cockpit-tests--column "fc")))
        (goto-char (point-min))
        (re-search-forward "^Features")
        (should (memq 'me/panel-section (ensure-list (get-text-property (match-beginning 0) 'face))))))))

;;; Icons

(ert-deftest me-spec-cockpit-icons-of-the-types ()
  "Each row has the icon of its type; without icons the rows have none."
  (me-spec-cockpit-tests--with-store store
    (me-spec-cockpit-tests--populate store)
    (cl-letf (((symbol-function 'me/spec-agents)
               (lambda () (list (list :name "sessao" :buffer "b" :state 'idle :dir "/tmp"))))
              ((symbol-function 'me/spec-runs)
               (lambda () (list (list :kind 'apply :change "ca" :start (current-time)))))
              ((symbol-function 'me/spec-org-deliveries) #'ignore)
              ((symbol-function 'me/spec-org-linked) #'ignore))
      (dolist (drawable '(t nil))
        (with-temp-buffer
          (cl-letf (((symbol-function 'me/panel-icon)
                     (lambda (char &optional _face) (if (and drawable char) (concat (string char) " ") ""))))
            (me-spec-cockpit-tests--insert store))
          (pcase-dolist (`(,type . ,row) '((agent . "ocupado\\|livre") (run . "◐ codando")
                                           (question . "Q1 ") (change . "ca ")))
            (goto-char (point-min))
            (re-search-forward (if (eq type (quote change)) "^  .*\\_<ca .*0/1" row))
            (should (eq (and (string-search (string (alist-get type me/panel-type-icons))
                                            (buffer-substring (line-beginning-position) (line-end-position)))
                             t)
                        drawable))))))
    (cl-letf (((symbol-function 'me/panel-icon)
               (lambda (char &optional _face) (if char (concat (string char) " ") ""))))
      (with-temp-buffer
        (magit-section-mode)
        (let ((inhibit-read-only t)
              (me/spec-cockpit--draw-width 120))
          (cl-letf (((symbol-function 'me/spec-cockpit--mr) (lambda (_) '(:unpushed 1 :mr nil))))
            (me/spec-cockpit--insert-mr '("/tmp" . "b"))))
        (should (string-search (string (alist-get 'merge-request me/panel-type-icons)) (buffer-string)))))))

(provide 'me-spec-cockpit-tests)
;;; me-spec-cockpit-tests.el ends here
