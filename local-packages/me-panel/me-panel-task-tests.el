;;; me-panel-task-tests.el --- Tests for me-panel-task -*- lexical-binding: t -*-

;;; Commentary:

;; Run with `make test' in this directory.  Every test writes invented Org
;; files in a temporary directory, with the log settings of init.el.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-panel)
(require 'me-panel-task)

(defconst me-panel-task-tests--work
  "* Inbox\n** TODO [#B] Revisar contrato :a:\n** TODO Outra coisa\n"
  "A file with two tasks.")

(defmacro me-panel-task-tests--with (files &rest body)
  "Run BODY with a temporary root holding FILES, an alist (NAME . TEXT).
Bind `root'.  The log settings are those of init.el."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "me-panel-task" t))))
          (org-todo-keywords
           '((sequence "INBOX(i)" "TODO(t)" "NEXT(n)" "WAIT(w@/!)" "|" "DONE(d!)" "CANCELED(c@)")))
          (org-log-done 'time)
          (org-log-into-drawer t)
          (org-log-redeadline 'note)
          (org-log-reschedule 'note)
          (org-priority-highest ?A)
          (org-priority-default ?C)
          (org-priority-lowest ?C)
          (org-inhibit-startup t)
          (org-id-locations-file (expand-file-name "ids" root))
          (org-bookmark-names-plist nil)
          (org-clock-persist nil)
          (org-clock-auto-clock-resolution nil)
          (org-refile-targets `((,(expand-file-name "other.org" root) :maxlevel . 2)))
          (org-refile-use-outline-path 'file)
          (org-refile-allow-creating-parent-nodes 'confirm)
          (org-outline-path-complete-in-steps nil)
          (org-agenda-files (list root))
          (me/panel-list nil)
          (me/panel-task--last nil))
     (unwind-protect
         (progn
           (pcase-dolist (`(,name . ,text) ,files)
             (write-region text nil (expand-file-name name root) nil 'silent))
           ,@body)
       (when (org-clock-is-active)
         (let ((inhibit-message t)) (org-clock-cancel)))
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer) (string-prefix-p root (buffer-file-name buffer)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory root t))))

(defun me-panel-task-tests--disk (file)
  "Return the text of FILE on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun me-panel-task-tests--place (file heading)
  "Return the (FILE . POS) of the line of FILE that matches HEADING."
  (with-temp-buffer
    (insert-file-contents file)
    (re-search-forward heading)
    (cons file (line-beginning-position))))

(defun me-panel-task-tests--rewrite (file text)
  "Write TEXT to FILE as another program would: with a later time."
  (write-region text nil file nil 'silent)
  (set-file-times file (time-add nil 5)))

;;; The heading at point

(ert-deftest me-panel-task-marker-and-position-reach-the-heading ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work))
    (let* ((file (concat root "work.org"))
           (place (me-panel-task-tests--place file "Revisar"))
           (from-position (me/panel-task--resolve "Revisar contrato" place)))
      (should (equal (marker-position from-position) (cdr place)))
      (should (equal (marker-position (me/panel-task--resolve "TODO Revisar contrato" from-position))
                     (cdr place))))))

(ert-deftest me-panel-task-title-forms ()
  "Keyword aside, what a panel draws names the same heading."
  (me-panel-task-tests--with
      '(("work.org" . "* TODO ID-7 - Ver [[https://example.org][o link]] [1/2]\n:PROPERTIES:\n:TASK_REF: ID-7\n:END:\n"))
    (let ((place (cons (concat root "work.org") 1)))
      (dolist (title '("Ver o link" "ID-7 Ver o link [1/2]" "ID-7 ID-7 - Ver o link"))
        (should (me/panel-task--resolve title place))))))

(ert-deftest me-panel-task-one-does-not-ask-two-ask ()
  (let (asked)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_ choices &rest _) (setq asked (mapcar #'car choices)) (cadr asked))))
      (with-temp-buffer
        (setq me/panel-task-function (lambda () '(("Um" . 1))))
        (should (equal (me/panel-task--choose) '("Um" . 1)))
        (should-not asked)
        (setq me/panel-task-function (lambda () '(("Um" . 1) ("Um" . 2))))
        (should (equal (me/panel-task--choose) '("Um" . 2)))
        (should (equal asked '("Um" "Um <2>")))))))

(ert-deftest me-panel-task-refusals-write-nothing ()
  (let ((archived "* TODO Guardada\n")
        (tagged "* TODO Marcada :ARCHIVE:\n* Pai :ARCHIVE:\n** TODO Filha\n")
        (event "* Reunião\n:PROPERTIES:\n:entry-id: e1\n:END:\n"))
    (me-panel-task-tests--with `(("work.org_archive" . ,archived) ("tag.org" . ,tagged)
                                 ("gcal.org" . ,event) ("work.org" . ,me-panel-task-tests--work))
      (pcase-dolist (`(,title ,name ,pos ,text)
                     `(("Guardada" "work.org_archive" 1 "arquivad")
                       ("Marcada" "tag.org" 1 "arquivad")
                       ("Filha" "tag.org" ,(1+ (string-search "** TODO" tagged)) "arquivad")
                       ("Reunião" "gcal.org" 1 "calendário")
                       ("Outro nome" "work.org" 1 "mudou de lugar")
                       ("Inbox" "work.org" 3 "mudou de lugar")
                       ("Inbox" "work.org" 9999 "mudou de lugar")))
        (let* ((file (concat root name))
               (before (me-panel-task-tests--disk file))
               (error (should-error (me/panel-task--resolve title (cons file pos))
                                    :type 'user-error)))
          (should (string-search text (cadr error)))
          (should (equal (me-panel-task-tests--disk file) before)))))))

(ert-deftest me-panel-task-changed-file-is-read-again ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work))
    (let* ((file (concat root "work.org"))
           (buffer (find-file-noselect file))
           (place (me-panel-task-tests--place file "Revisar")))
      (me-panel-task-tests--rewrite file (concat me-panel-task-tests--work "** TODO Nova\n"))
      (should (me/panel-task--resolve "Revisar contrato" place))
      (should (string-search "Nova" (with-current-buffer buffer (buffer-string))))
      ;; unsaved edits and a change on disk: nothing is read nor written
      (with-current-buffer buffer (goto-char (point-max)) (insert "minha linha\n"))
      (me-panel-task-tests--rewrite file me-panel-task-tests--work)
      (should-error (me/panel-task--resolve "Revisar contrato" place) :type 'user-error)
      (should (string-search "minha linha" (with-current-buffer buffer (buffer-string))))
      (should (equal (me-panel-task-tests--disk file) me-panel-task-tests--work)))))

(ert-deftest me-panel-task-redraw-goes-on-after-a-failure ()
  (let ((me/panel-list '(("One" ignore "*mpt-one*") ("Two" ignore "*mpt-two*")))
        drawn)
    (unwind-protect
        (progn
          (with-current-buffer (get-buffer-create "*mpt-one*")
            (setq me/panel-redraw-function (lambda () (error "broken"))))
          (with-current-buffer (get-buffer-create "*mpt-two*")
            (setq me/panel-redraw-function (lambda () (setq drawn t))))
          (me/panel-redraw-all)
          (should drawn))
      (mapc (lambda (name) (when (get-buffer name) (kill-buffer name)))
            '("*mpt-one*" "*mpt-two*")))))

;;; The actions

(defmacro me-panel-task-tests--at (file heading title &rest body)
  "Run BODY in a panel whose item is the task TITLE on HEADING of FILE."
  (declare (indent 3))
  `(let ((task (cons ,title (me-panel-task-tests--place ,file ,heading))))
     (with-temp-buffer
       (setq me/panel-task-function (lambda () (list task)))
       ,@body)))

(defmacro me-panel-task-tests--answering (answers &rest body)
  "Run BODY with the questions of Org answered by ANSWERS, a plist.
:keys are the characters typed in the state and priority menus, :date the
date of the calendar, :note the line of a note or `quit' for \\`C-g', and
:refile what the refile target matches."
  (declare (indent 1))
  `(let ((answers ,answers))
     (cl-letf (((symbol-function 'org-read-date)
                (lambda (&optional _ to-time &rest _)
                  (if to-time (org-time-string-to-time (plist-get answers :date))
                    (plist-get answers :date))))
               ((symbol-function 'read-string)
                (lambda (&rest _)
                  (when (eq (plist-get answers :note) 'quit) (signal 'quit nil))
                  (or (plist-get answers :note) (error "No note expected"))))
               ((symbol-function 'completing-read)
                (lambda (_prompt choices &rest _)
                  (let ((match (plist-get answers :refile)))
                    (or (car (seq-find (lambda (c) (string-search match (car c))) choices))
                        match)))))
       (setq unread-command-events (listify-key-sequence (or (plist-get answers :keys) "")))
       (unwind-protect (let ((inhibit-message t)) ,@body)
         (setq unread-command-events nil)))))

(defconst me-panel-task-tests--planned
  "* TODO Tarefa\nDEADLINE: <2026-12-20 Sun> SCHEDULED: <2026-12-20 Sun>\n"
  "A task with both dates.")

(defun me-panel-task-tests--no-note-pending ()
  "Check that Org has no note to ask and no window of one."
  (should-not (memq 'org-add-log-note (default-value 'post-command-hook)))
  (should-not (memq 'org-add-log-note post-command-hook))
  (should-not org-log-setup)
  (should-not (get-buffer "*Org Note*")))

(ert-deftest me-panel-task-each-command-writes-the-file ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work)
                               ("other.org" . "* Dest\n"))
    (let ((file (concat root "work.org"))
          (windows (count-windows)))
      (me-panel-task-tests--at file "Revisar" "Revisar contrato"
        (me-panel-task-tests--answering '(:keys "d")
          (me/panel-task-state))
        (should (string-match-p "^\\*\\* DONE \\[#B\\] Revisar contrato.*\nCLOSED: \\["
                                (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:keys "a")
          (me/panel-task-priority))
        (should (string-search "** DONE [#A] Revisar" (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:date "2026-12-30")
          (me/panel-task-schedule))
        (should (string-search "SCHEDULED: <2026-12-30" (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:date "2026-12-31")
          (me/panel-task-deadline))
        (should (string-search "DEADLINE: <2026-12-31" (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:note "olhar isso")
          (me/panel-task-note))
        (should (string-match-p "- Note taken on .*\\\\\\\\\n +olhar isso"
                                (me-panel-task-tests--disk file))))
      (should (= (count-windows) windows))
      (me-panel-task-tests--no-note-pending))))

(ert-deftest me-panel-task-notes-of-the-four-reasons ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--planned))
    (let ((file (concat root "work.org")))
      (me-panel-task-tests--at file "Tarefa" "Tarefa"
        (me-panel-task-tests--answering '(:keys "w" :note "falta o acesso")
          (me/panel-task-state))
        (should (string-match-p "State \"WAIT\" +from \"TODO\" .*\\\\\\\\\n +falta o acesso"
                                (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:date "2026-12-29" :note "adiado")
          (me/panel-task-deadline))
        (should (string-match-p "New deadline from .*2026-12-20.*\\\\\\\\\n +adiado"
                                (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:date "2026-12-28" :note "")
          (me/panel-task-schedule))
        (should (string-match-p "Rescheduled from .*2026-12-20[^\\]*\n"
                                (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:note "sem prazo agora")
          (let ((current-prefix-arg '(4))) (me/panel-task-deadline)))
        (should (string-match-p "Removed deadline, was .*\\\\\\\\\n +sem prazo agora"
                                (me-panel-task-tests--disk file)))
        (should-not (string-search "DEADLINE:" (me-panel-task-tests--disk file)))
        (me-panel-task-tests--answering '(:note "")
          (let ((current-prefix-arg '(4))) (me/panel-task-schedule)))
        (should (string-search "Not scheduled, was" (me-panel-task-tests--disk file)))
        (should-not (string-search "SCHEDULED:" (me-panel-task-tests--disk file))))
      (me-panel-task-tests--no-note-pending))))

(ert-deftest me-panel-task-giving-up-changes-nothing ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--planned))
    (let ((file (concat root "work.org")))
      (me-panel-task-tests--at file "Tarefa" "Tarefa"
        (dolist (answers '((:keys "w" :note quit) (:keys "c" :note quit)))
          (should (eq 'quit (condition-case nil
                                (me-panel-task-tests--answering answers
                                  (me/panel-task-state))
                              (quit 'quit)))))
        (cl-letf (((symbol-function 'org-store-log-note) (lambda () (error "Broken"))))
          (should-error (me-panel-task-tests--answering '(:note "x")
                          (me/panel-task-note)))))
      (with-current-buffer (find-buffer-visiting file)
        (should (equal (buffer-string) me-panel-task-tests--planned))
        (should-not (buffer-modified-p)))
      (should (equal (me-panel-task-tests--disk file) me-panel-task-tests--planned))
      (me-panel-task-tests--no-note-pending))))

(ert-deftest me-panel-task-repeating-task-moves-on ()
  (me-panel-task-tests--with
      '(("work.org" . "* TODO Semanal\nSCHEDULED: <2026-12-21 Mon +1w>\n"))
    (let ((file (concat root "work.org")))
      (me-panel-task-tests--at file "Semanal" "Semanal"
        (me-panel-task-tests--answering '(:keys "d")
          (me/panel-task-state)))
      ;; the keyword is the one Org puts back: the first of the sequence
      (should (string-match-p "\\`\\* INBOX Semanal\nSCHEDULED: <2026-12-28 Mon \\+1w>"
                              (me-panel-task-tests--disk file))))))

(ert-deftest me-panel-task-unsaved-buffer-is-not-saved ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work))
    (let* ((file (concat root "work.org"))
           (buffer (find-file-noselect file))
           said)
      (with-current-buffer buffer (goto-char (point-max)) (insert "minha linha\n"))
      (me-panel-task-tests--at file "Revisar" "Revisar contrato"
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest args)
                     (when format (push (apply #'format-message format args) said)))))
          (me-panel-task-tests--answering '(:keys "a")
            (me/panel-task-priority))))
      (should (string-match-p "Revisar contrato.*não salvo" (car said)))
      (should (equal (me-panel-task-tests--disk file) me-panel-task-tests--work))
      (with-current-buffer buffer
        (should (buffer-modified-p))
        (should (string-search "[#A] Revisar" (buffer-string)))
        (should (string-search "minha linha" (buffer-string)))))))

(ert-deftest me-panel-task-refile-moves-between-files ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work)
                               ("other.org" . "* Dest\n"))
    (let ((file (concat root "work.org"))
          (other (concat root "other.org")))
      (me-panel-task-tests--at file "Revisar" "Revisar contrato"
        (should-error (me-panel-task-tests--answering '(:refile "other.org/Nova")
                        (me/panel-task-refile))
                      :type 'user-error)
        (should (equal (me-panel-task-tests--disk file) me-panel-task-tests--work))
        (should (equal (me-panel-task-tests--disk other) "* Dest\n"))
        (me-panel-task-tests--answering '(:refile "Dest")
          (me/panel-task-refile)))
      (should-not (string-search "Revisar" (me-panel-task-tests--disk file)))
      (should (string-search "** TODO [#B] Revisar contrato" (me-panel-task-tests--disk other))))))

;;; Undo

(defun me-panel-task-tests--texts (&rest files)
  "Return what each of FILES holds on disk."
  (mapcar #'me-panel-task-tests--disk files))

(ert-deftest me-panel-task-undo-every-command-byte-for-byte ()
  (pcase-dolist (`(,command ,answers ,prefix)
                 '((me/panel-task-state (:keys "d") nil)
                   (me/panel-task-state (:keys "w" :note "espera") nil)
                   (me/panel-task-schedule (:date "2026-12-30" :note "x") nil)
                   (me/panel-task-deadline (:date "2026-12-30" :note "x") nil)
                   (me/panel-task-schedule (:note "x") (4))
                   (me/panel-task-deadline (:note "x") (4))
                   (me/panel-task-priority (:keys "a") nil)
                   (me/panel-task-note (:note "uma nota") nil)
                   (me/panel-task-refile (:refile "Dest") nil)))
    (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--planned)
                                 ("other.org" . "* Dest\n"))
      (let* ((file (concat root "work.org"))
             (other (concat root "other.org"))
             (before (me-panel-task-tests--texts file other)))
        (me-panel-task-tests--at file "Tarefa" "Tarefa"
          (me-panel-task-tests--answering answers
            (let ((current-prefix-arg prefix)) (funcall command))))
        (should-not (equal (list command (me-panel-task-tests--texts file other))
                           (list command before)))
        (garbage-collect)
        (let ((inhibit-message t)) (me/panel-undo))
        (should (equal (list command (me-panel-task-tests--texts file other))
                       (list command before)))
        (dolist (name (list file other))
          (when-let* ((buffer (find-buffer-visiting name)))
            (should-not (buffer-modified-p buffer))))
        (should-error (me/panel-undo) :type 'user-error)))))

(ert-deftest me-panel-task-undo-refused-after-a-change ()
  (dolist (change '(edit kill disk))
    (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work))
      (let ((file (concat root "work.org"))
            after)
        (me-panel-task-tests--at file "Revisar" "Revisar contrato"
          (me-panel-task-tests--answering '(:keys "d")
            (me/panel-task-state)))
        (let ((buffer (find-buffer-visiting file)))
          (pcase change
            ('edit (with-current-buffer buffer
                     (goto-char (point-max)) (insert "mais\n")
                     (let ((inhibit-message t)) (save-buffer))))
            ('kill (kill-buffer buffer))
            ('disk (me-panel-task-tests--rewrite file "* outro\n"))))
        (setq after (me-panel-task-tests--disk file))
        (should (string-search "mudou depois da ação"
                               (cadr (should-error (me/panel-undo) :type 'user-error))))
        (should (equal (me-panel-task-tests--disk file) after))))))

(ert-deftest me-panel-task-undo-keeps-the-unsaved-edits ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work))
    (let* ((file (concat root "work.org"))
           (buffer (find-file-noselect file)))
      (with-current-buffer buffer (goto-char (point-max)) (insert "minha linha\n"))
      (me-panel-task-tests--at file "Revisar" "Revisar contrato"
        (me-panel-task-tests--answering '(:keys "a")
          (me/panel-task-priority)))
      (let ((inhibit-message t)) (me/panel-undo))
      (with-current-buffer buffer
        (should (equal (buffer-string) (concat me-panel-task-tests--work "minha linha\n")))
        (should (buffer-modified-p)))
      (should (equal (me-panel-task-tests--disk file) me-panel-task-tests--work)))))

(ert-deftest me-panel-task-undo-runs-the-clock-again ()
  "After DONE or CANCELED, and after giving up, the clock runs from its start."
  (dolist (case '((:keys "d") (:keys "c" :note "desisti") (:keys "c" :note quit)))
    (me-panel-task-tests--with
        `(("work.org" . "* TODO Tarefa\n:LOGBOOK:\nCLOCK: [2026-12-20 Sun 09:00]\n:END:\n"))
      (let* ((file (concat root "work.org"))
             (before (me-panel-task-tests--disk file))
             (buffer (find-file-noselect file))
             (start (org-time-string-to-time "[2026-12-20 Sun 09:00]")))
        (with-current-buffer buffer
          (goto-char (point-min))
          (let ((org-clock-in-resume t) (inhibit-message t)) (org-clock-in)))
        (should (equal (me-panel-task-tests--disk file) before))
        (me-panel-task-tests--at file "Tarefa" "Tarefa"
          (condition-case nil
              (progn
                (me-panel-task-tests--answering case (me/panel-task-state))
                (should-not (org-clock-is-active))
                (let ((inhibit-message t)) (me/panel-undo)))
            (quit nil)))
        (should (equal (me-panel-task-tests--disk file) before))
        (should (org-clock-is-active))
        (should (= (marker-position org-clock-hd-marker) 1))
        (should (equal (format-time-string "%F %R" org-clock-start-time)
                       (format-time-string "%F %R" start)))))))

(ert-deftest me-panel-task-undo-keeps-the-clock-on-a-refiled-task ()
  (me-panel-task-tests--with
      `(("work.org" . "* TODO Tarefa\n:LOGBOOK:\nCLOCK: [2026-12-20 Sun 09:00]\n:END:\n")
        ("other.org" . "* Dest\n"))
    (let* ((file (concat root "work.org"))
           (before (me-panel-task-tests--disk file))
           (buffer (find-file-noselect file)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (let ((org-clock-in-resume t) (inhibit-message t)) (org-clock-in)))
      (me-panel-task-tests--at file "Tarefa" "Tarefa"
        (me-panel-task-tests--answering '(:refile "Dest")
          (me/panel-task-refile)))
      (let ((inhibit-message t)) (me/panel-undo))
      (should (equal (me-panel-task-tests--disk file) before))
      (should (org-clock-is-active))
      (should (eq (marker-buffer org-clock-hd-marker) buffer))
      (should (= (marker-position org-clock-hd-marker) 1))
      (let ((inhibit-message t)) (org-clock-out))
      (should (string-match-p "CLOCK: \\[2026-12-20 Sun 09:00\\]--"
                              (with-current-buffer buffer (buffer-string)))))))

;;; The clock and capture

(ert-deftest me-panel-task-clock-starts-stops-and-changes ()
  (me-panel-task-tests--with `(("work.org" . "* TODO Uma\n")
                               ("other.org" . "* TODO Outra\n"))
    (let ((file (concat root "work.org"))
          (other (concat root "other.org")))
      (me-panel-task-tests--at file "Uma" "Uma"
        (let ((inhibit-message t)) (me/panel-task-clock)))
      (should (org-clock-is-active))
      (should (string-match-p "CLOCK: \\[[^]]+\\]\n" (me-panel-task-tests--disk file)))
      (me-panel-task-tests--at other "Outra" "Outra"
        (let ((inhibit-message t)) (me/panel-task-clock)))
      (should (string-match-p "CLOCK: \\[[^]]+\\]--\\[" (me-panel-task-tests--disk file)))
      (should (string-match-p "CLOCK: \\[[^]]+\\]\n" (me-panel-task-tests--disk other)))
      (should (eq (marker-buffer org-clock-hd-marker) (find-buffer-visiting other)))
      (me-panel-task-tests--at other "Outra" "Outra"
        (let ((inhibit-message t)) (me/panel-task-clock)))
      (should-not (org-clock-is-active))
      (should (string-match-p "CLOCK: \\[[^]]+\\]--\\[" (me-panel-task-tests--disk other)))
      (should-error (me/panel-undo) :type 'user-error))))

(ert-deftest me-panel-task-clock-after-an-action-blocks-undo ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work))
    (let ((file (concat root "work.org")))
      (me-panel-task-tests--at file "Revisar" "Revisar contrato"
        (me-panel-task-tests--answering '(:keys "a") (me/panel-task-priority))
        (let ((inhibit-message t)) (me/panel-task-clock)))
      (let ((before (me-panel-task-tests--disk file)))
        (should-error (me/panel-undo) :type 'user-error)
        (should (equal (me-panel-task-tests--disk file) before))))))

(ert-deftest me-panel-task-capture-redraws-the-panels ()
  (me-panel-task-tests--with `(("work.org" . ,me-panel-task-tests--work))
    (let ((org-capture-templates
           `(("t" "Task" entry (file ,(concat root "work.org")) "* TODO Capturada"
              :immediate-finish t)))
          (me/panel-list '(("One" ignore "*mpt-one*")))
          (drawn 0))
      (unwind-protect
          (progn
            (with-current-buffer (get-buffer-create "*mpt-one*")
              (setq me/panel-redraw-function (lambda () (cl-incf drawn))))
            (cl-letf (((symbol-function 'org-capture)
                       (let ((capture (symbol-function 'org-capture)))
                         (lambda (&rest _) (interactive) (funcall capture nil "t")))))
              (let ((inhibit-message t)) (me/panel-capture)))
            (should (= drawn 1))
            (should (string-search "Capturada"
                                   (me-panel-task-tests--disk (concat root "work.org")))))
        (kill-buffer "*mpt-one*")))))

(provide 'me-panel-task-tests)
;;; me-panel-task-tests.el ends here
