;;; me-meeting-tests.el --- Tests for me-meeting -*- lexical-binding: t -*-

;; Run:  make test

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-meeting)
(require 'me-panel)

(defconst me-meeting-tests--template
  ":PROPERTIES:\n:ID:       {{ID}}\n:MEETING_EVENT: {{EVENT_ID}}\n:MEETING_PROFILE: {{PROFILE}}\n:END:\n#+title: {{TITLE}}\n#+filetags: :meeting:{{PROFILE}}:\n#+date: {{DATE}}\n\nQuando: {{WHEN}}\n\n* Pauta\n\n* Notas\n\n* Decisões\n\n* Ações\n"
  "A meeting template with every placeholder.")

(defconst me-meeting-tests--calendar
  "#+PROPERTY: TASK_PROFILE acme\n\n* Revisão de Sprint\n:PROPERTIES:\n:entry-id: ev1/cal\n:END:\n:org-gcal:\n<2026-11-05 Thu 10:00-11:00>\n:END:\n"
  "A calendar file with one event.")

(defmacro me-meeting-tests--with-root (files &rest body)
  "Run BODY in a temp org root holding FILES, an alist of (NAME . TEXT).
Each NAME is a file of the agenda directory.  `me/org-file' resolves under
the root, the template is in place and the TODO keywords are the real ones."
  (declare (indent 1))
  `(let* ((root (make-temp-file "me-meeting" t))
          (me/org-directory root)
          (org-id-locations-file (expand-file-name "ids" root))
          (org-id-locations nil)
          (org-inhibit-startup t)
          (org-todo-keywords '((sequence "TODO" "NEXT" "WAIT" "|" "DONE" "CANCELED")))
          (org-agenda-files nil))
     (unwind-protect
         (cl-letf (((symbol-function 'me/org-file)
                    (lambda (rel) (expand-file-name rel root))))
           (make-directory (expand-file-name "agenda" root) t)
           (make-directory (file-name-directory (expand-file-name me/meeting-template-file root)) t)
           (with-temp-file (expand-file-name me/meeting-template-file root)
             (insert me-meeting-tests--template))
           (dolist (pair ,files)
             (let ((file (expand-file-name (concat "agenda/" (car pair)) root)))
               (with-temp-file file (insert (cdr pair)))
               (unless (string-suffix-p "_archive" file)
                 (setq org-agenda-files (append org-agenda-files (list file))))))
           ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b) (string-prefix-p root (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory root t))))

(defun me-meeting-tests--visit-first-heading (root name)
  "Visit the agenda file NAME under ROOT with point on its first heading."
  (find-file (expand-file-name (concat "agenda/" name) root))
  (goto-char (point-min))
  (re-search-forward "^\\*+ ")
  (beginning-of-line))

(ert-deftest me-meeting-open-creates-note-from-template ()
  (me-meeting-tests--with-root `(("gcal.org" . ,me-meeting-tests--calendar))
    (me-meeting-tests--visit-first-heading root "gcal.org")
    (me/meeting-open)
    (should (equal (file-relative-name buffer-file-name root)
                   "roam/work/acme/meetings/2026/11/2026-11-05_revisao_de_sprint.org"))
    (let ((text (buffer-string)))
      (should (string-match-p "^:MEETING_EVENT: ev1/cal$" text))
      (should (string-match-p "^:MEETING_PROFILE: acme$" text))
      (should (string-match-p "^#\\+title: Revisão de Sprint$" text))
      (should (string-match-p "^Quando: \\[2026-11-05 Thu 10:00-11:00\\]$" text))
      (should-not (string-match-p "{{" text)))
    (with-current-buffer (find-buffer-visiting (expand-file-name "agenda/gcal.org" root))
      (should-not (buffer-modified-p))
      (should-not (string-match-p "MEETING" (buffer-string))))))

(ert-deftest me-meeting-open-finds-the-note-after-a-rename ()
  (me-meeting-tests--with-root `(("gcal.org" . ,me-meeting-tests--calendar))
    (me-meeting-tests--visit-first-heading root "gcal.org")
    (me/meeting-open)
    (let ((note buffer-file-name))
      (me-meeting-tests--visit-first-heading root "gcal.org")
      (org-edit-headline "Outro título")
      (me/meeting-open)
      (should (equal buffer-file-name note))
      (should (= 1 (length (directory-files (file-name-directory note) nil "\\.org\\'")))))))

(ert-deftest me-meeting-open-finds-the-note-after-the-event-moves-to-another-month ()
  (me-meeting-tests--with-root `(("gcal.org" . ,me-meeting-tests--calendar))
    (me-meeting-tests--visit-first-heading root "gcal.org")
    (me/meeting-open)
    (let ((note buffer-file-name))
      (me-meeting-tests--visit-first-heading root "gcal.org")
      (re-search-forward "2026-11-05 Thu")
      (replace-match "2026-12-03 Thu")
      (me-meeting-tests--visit-first-heading root "gcal.org")
      (me/meeting-open)
      (should (equal buffer-file-name note)))))

(ert-deftest me-meeting-open-uses-task-dir ()
  (me-meeting-tests--with-root
      `(("gcal.org" . ,(concat "#+PROPERTY: TASK_DIR carreira/x\n" me-meeting-tests--calendar)))
    (me-meeting-tests--visit-first-heading root "gcal.org")
    (me/meeting-open)
    (should (equal (file-relative-name buffer-file-name root)
                   "roam/carreira/x/meetings/2026/11/2026-11-05_revisao_de_sprint.org"))
    (should (string-match-p "^:MEETING_PROFILE: acme$" (buffer-string)))))

(ert-deftest me-meeting-open-needs-an-event-and-a-profile ()
  (me-meeting-tests--with-root '(("a.org" . "#+PROPERTY: TASK_PROFILE acme\n\n* Sem evento\n")
                                 ("b.org" . "* Evento\n:PROPERTIES:\n:entry-id: ev2\n:END:\n"))
    (me-meeting-tests--visit-first-heading root "a.org")
    (should-error (me/meeting-open) :type 'user-error)
    (me-meeting-tests--visit-first-heading root "b.org")
    (should-error (me/meeting-open) :type 'user-error)))

(ert-deftest me-meeting-open-on-a-line-without-an-event-says-so ()
  (with-temp-buffer
    (org-agenda-mode)
    (should (equal (cadr (should-error (me/meeting-open) :type 'user-error))
                   "Não há evento nesta linha"))))

(ert-deftest me-meeting-actions-become-inbox-todos-once ()
  (me-meeting-tests--with-root
      `(("gcal.org" . ,me-meeting-tests--calendar)
        ("work.org" . "#+PROPERTY: TASK_PROFILE acme\n\n* Inbox\n\n** TODO antiga\n\n* General\n\n** TODO outra\n"))
    (me-meeting-tests--visit-first-heading root "gcal.org")
    (me/meeting-open)
    (goto-char (point-max))
    (insert "- [ ] Falar com a Ana\n- [X] Já feito\n- [ ] Abrir task do relatório\n")
    (me/meeting-actions-to-inbox)
    (me/meeting-actions-to-inbox)
    (let ((note (buffer-string))
          (work (with-current-buffer (find-buffer-visiting (expand-file-name "agenda/work.org" root))
                  (should-not (buffer-modified-p))
                  (buffer-string))))
      (should (string-match-p "^- \\[ \\] \\[\\[id:[^]]+\\]\\[Falar com a Ana\\]\\]$" note))
      (should (string-match-p "^- \\[X\\] Já feito$" note))
      (should (= 3 (cl-count-if (lambda (line) (string-prefix-p "** TODO " line))
                                (split-string (substring work (string-match "^\\* Inbox" work)
                                                         (string-match "^\\* General" work))
                                              "\n"))))
      (should (string-match-p "^\\*\\* TODO Falar com a Ana\n:PROPERTIES:\n:CREATED: \\[[^]]+\\]\n:ID: +[^\n]+\n:END:\nReunião: \\[\\[id:[^]]+\\]\\[Revisão de Sprint\\]\\]$" work))
      (should (string-match-p "^\\*\\* TODO Abrir task do relatório$" work))
      (should-not (string-match-p "Já feito" work)))))

(ert-deftest me-daily-default-start-is-the-previous-workday ()
  (cl-flet ((start-on (day) ;; November 2026: the 30th is a Monday, the 29th a Sunday
              (cl-letf (((symbol-function 'decode-time)
                         (lambda (&rest _) (list 0 30 9 day 11 2026 (mod (1+ (- day 30)) 7) nil 0))))
                (format-time-string "%Y-%m-%d" (me/daily--default-start)))))
    (should (equal (start-on 30) "2026-11-27"))
    (should (equal (start-on 29) "2026-11-27"))
    (should (equal (start-on 26) "2026-11-25"))))

(ert-deftest me-daily-text-groups-done-log-next-events-and-waiting ()
  (let* ((today (format-time-string "%Y-%m-%d"))
         (stamp (let ((system-time-locale "C")) (format-time-string "%Y-%m-%d %a")))
         (old "2020-01-01 Wed"))
    (me-meeting-tests--with-root
        `(("work.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n* Inbox\n"
                                 "** DONE Fechada hoje\nCLOSED: [" stamp " 09:00]\n"
                                 "** DONE Fechada antiga\nCLOSED: [" old " 09:00]\n"
                                 "** NEXT Em andamento\n:PROPERTIES:\n:TASK_REF: ID-7\n:TASK_FILE: roam/t.org\n:END:\n"
                                 "** TODO Agendada\nSCHEDULED: <" stamp ">\n"
                                 "** TODO Sem data\n"
                                 "** WAIT Bloqueada\n"))
          ("work.org_archive" . ,(concat "* DONE Arquivada hoje\nCLOSED: [" stamp " 08:00]\n"))
          ("home.org" . ,(concat "* DONE Pessoal\nCLOSED: [" stamp " 09:00]\n"))
          ("gcal.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n"
                                 "* Planning\n:PROPERTIES:\n:entry-id: e1\n:END:\n:org-gcal:\n<" stamp " 14:00-15:00>\n:END:\n"
                                 "* Daily\n:PROPERTIES:\n:entry-id: e2\n:END:\n:org-gcal:\n<" stamp " 09:30-09:45>\n:END:\n"
                                 "* Antiga\n:PROPERTIES:\n:entry-id: e3\n:END:\n:org-gcal:\n<" old " 10:00-11:00>\n:END:\n")))
      (with-temp-file (expand-file-name "roam/t.org" root)
        (insert "* Task\n- [" stamp "] não conta\n* Log\n- [" old "] velho\n- [" stamp "] Task criada.\n- [" stamp "] Abri o MR.\n- [" stamp "] Testei.\n"))
      (let ((text (me/daily--text (org-time-string-to-time (concat today " 00:00")))))
        (should (equal text
                       (concat "#+title: Daily " today "\n\n"
                               "* Desde " today "\n"
                               "- DONE Fechada hoje\n- DONE Arquivada hoje\n- ID-7 Em andamento\n  - Abri o MR.\n  - Testei.\n"
                               "\n* Hoje\n- ID-7 Em andamento\n- Agendada\n"
                               "\n** Reuniões\n- 09:30-09:45 Daily\n- 14:00-15:00 Planning\n"
                               "\n* Impedimentos\n- Bloqueada\n")))))))

(ert-deftest me-daily-text-says-nothing-when-empty ()
  (me-meeting-tests--with-root '(("work.org" . "#+PROPERTY: TASK_PROFILE acme\n\n* Inbox\n"))
    (should (= 4 (with-temp-buffer
                   (insert (me/daily--text (current-time)))
                   (count-matches "^- nada$" (point-min) (point-max)))))))

(ert-deftest me-daily-scope-lists-only-its-headings ()
  "Under a scope the daily lists the headings of that scope, and S redraws it."
  (let ((stamp (let ((system-time-locale "C")) (format-time-string "%Y-%m-%d %a")))
        (mine ":PROPERTIES:\n:TASK_PROFILE: pessoal\n:END:\n")
        (me/panel-scope nil))
    (me-meeting-tests--with-root
        `(("work.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n* Inbox\n"
                                 "** NEXT Da empresa\n"
                                 "** NEXT Minha\n" mine
                                 "** WAIT Bloqueada\n"))
          ("work.org_archive" . ,(concat "* DONE Arquivada\nCLOSED: [" stamp " 08:00]\n"
                                         "* DONE Minha arquivada\nCLOSED: [" stamp " 08:00]\n" mine))
          ("gcal.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n"
                                 "* Planning\n:PROPERTIES:\n:entry-id: e1\n:END:\n:org-gcal:\n<" stamp " 14:00-15:00>\n:END:\n"
                                 "* Médico\n:PROPERTIES:\n:entry-id: e2\n:TASK_PROFILE: pessoal\n:END:\n:org-gcal:\n<" stamp " 09:00-10:00>\n:END:\n")))
      (let ((start (org-time-string-to-time (format-time-string "%Y-%m-%d 00:00"))))
        (setq me/panel-scope "acme")
        (should (equal (me/daily--collect start)
                       '(:done ("DONE Arquivada") :log nil :next ("Da empresa")
                         :waiting ("Bloqueada") :events ("14:00-15:00 Planning"))))
        (setq me/panel-scope nil)
        (should (equal (plist-get (me/daily--collect start) :next) '("Da empresa" "Minha"))))
      (unwind-protect
          (save-window-excursion
            (me/daily)
            (with-current-buffer "*Daily*"
              (should (eq (key-binding "S") 'me/panel-scope-set))
              (should (string-search "Daily" header-line-format))
              (should (string-search "? teclas" header-line-format))
              (should (equal (buffer-substring-no-properties (point-min) (point-max))
                             (substring-no-properties (me/daily--text me/daily--start))))
              (should (string-search "Minha" (buffer-string)))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "acme")))
                (me/panel-scope-set))
              (should (string-search "escopo: acme" header-line-format))
              (should (string-search "Da empresa" (buffer-string)))
              (should-not (string-search "Minha" (buffer-string)))
              (should buffer-read-only)))
        (when (get-buffer "*Daily*") (kill-buffer "*Daily*"))))))

;;; The daily of another day

(defun me-meeting-tests--day (date)
  "Return the noon of DATE, as YYYY-MM-DD, as a time."
  (org-time-string-to-time (concat date " 12:00")))

(ert-deftest me-daily-of-another-day-has-what-is-of-that-day ()
  (let ((me/panel-scope nil))
    (me-meeting-tests--with-root
        `(("work.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n* Inbox\n"
                                 "** DONE Fechada na quinta\nCLOSED: [2026-12-24 Thu 09:00]\n"
                                 "** DONE Fechada na quarta\nCLOSED: [2026-12-23 Wed 09:00]\n"
                                 "** TODO De amanhã\nSCHEDULED: <2026-12-25 Fri>\n"
                                 "** TODO De depois\nSCHEDULED: <2026-12-26 Sat>\n"))
          ("gcal.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n"
                                 "* Hoje\n:PROPERTIES:\n:entry-id: e1\n:END:\n:org-gcal:\n<2026-12-24 Thu 14:00-15:00>\n:END:\n"
                                 "* Amanhã\n:PROPERTIES:\n:entry-id: e2\n:END:\n:org-gcal:\n<2026-12-25 Fri 10:00-11:00>\n:END:\n")))
      (let* ((day (me-meeting-tests--day "2026-12-25"))
             (start (me/daily--default-start day)))
        (should (equal (format-time-string "%F %R" start) "2026-12-24 00:00"))
        (should (equal (me/daily--text start day)
                       (concat "#+title: Daily 2026-12-25\n\n"
                               "* Desde 2026-12-24\n- DONE Fechada na quinta\n"
                               "\n* Hoje\n- De amanhã\n"
                               "\n** Reuniões\n- 10:00-11:00 Amanhã\n"
                               "\n* Impedimentos\n- nada\n")))
        (should (equal (format-time-string "%F" (me/daily--default-start (me-meeting-tests--day "2026-12-28")))
                       "2026-12-25"))))))

(ert-deftest me-daily-of-another-day-keeps-it-until-me-daily ()
  (me-meeting-tests--with-daily
    (let* ((day (time-add (current-time) (days-to-time 3)))
           (title (format-time-string "#+title: Daily %F" day))
           (mark (format-time-string "para %d/%m" day)))
      (should (equal (me/daily--text (me/daily--default-start)) ;. today reads as before
                     (me/daily--text (me/daily--default-start) (current-time))))
      (me/daily-of day)
      (with-current-buffer "*Daily*"
        (cl-flet ((shows-the-day ()
                    (should (string-prefix-p title (buffer-string)))
                    (should (string-search mark header-line-format))))
          (shows-the-day)
          (me/daily--redraw)
          (shows-the-day)
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "acme")))
            (me/panel-scope-set))
          (shows-the-day)
          (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) (current-time))))
            (me/daily-choose-start))
          (shows-the-day))
        (me/daily)
        (should (string-prefix-p (format-time-string "#+title: Daily %F") (buffer-string)))
        (should-not (string-search "para " header-line-format))))))

;;; The daily buffer

(defmacro me-meeting-tests--with-daily (&rest body)
  "Run BODY with the buffer of a daily that has one row of each kind."
  (declare (indent 0))
  `(let* ((stamp (let ((system-time-locale "C")) (format-time-string "%Y-%m-%d %a")))
          (me/panel-scope nil))
     (me-meeting-tests--with-root
         `(("work.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n* Inbox\n"
                                  "** DONE Fechada hoje\nCLOSED: [" stamp " 09:00]\n"
                                  "** NEXT Em andamento\n:PROPERTIES:\n:TASK_FILE: roam/t.org\n:END:\n"
                                  "** WAIT Bloqueada\n"))
           ("work.org_archive" . ,(concat "* DONE Arquivada hoje\nCLOSED: [" stamp " 08:00]\n"))
           ("gcal.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n\n"
                                  "* Planning\n:PROPERTIES:\n:entry-id: e1\n:END:\n:org-gcal:\n<" stamp " 14:00-15:00>\n:END:\n")))
       (with-temp-file (expand-file-name "roam/t.org" root)
         (insert "* Log\n- [" stamp "] Abri o MR.\n"))
       (unwind-protect
           (save-window-excursion ,@body)
         (when (get-buffer "*Daily*") (kill-buffer "*Daily*"))))))

(defun me-meeting-tests--line ()
  "Return the line at point, without properties."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest me-daily-marks-schedule-two-rows-and-refuse-an-event ()
  (me-meeting-tests--with-daily
    (me/daily)
    (switch-to-buffer "*Daily*")
    (goto-char (point-min))
    (search-forward "- 14:00-15:00 Planning")
    (should (string-search "calendário"
                           (cadr (should-error (me/panel-mark) :type 'user-error))))
    (should-not me/panel--marks)
    (goto-char (point-min))
    (search-forward "- Em andamento")
    (me/panel-mark)
    (goto-char (point-min))
    (search-forward "- Bloqueada")
    (me/panel-mark)
    (me/daily) ;. opening the daily again is a redraw: the marks stay
    (switch-to-buffer "*Daily*")
    (should (= (length me/panel--marks) 2))
    (should (= 3 (seq-count (lambda (overlay) (overlay-get overlay 'me/panel-mark))
                            (overlays-in (point-min) (point-max))))) ;. one dot a row: two of them are of one task
    (should (string-search "2 marcadas" header-line-format))
    (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) "2026-12-30"))
              ((symbol-function 'read-string) (lambda (&rest _) "")))
      (let ((inhibit-message t)) (me/panel-task-schedule)))
    (should-not me/panel--marks)
    (should (= 2 (let ((text (with-temp-buffer
                               (insert-file-contents (expand-file-name "agenda/work.org" root))
                               (buffer-string)))
                       (start 0) (n 0))
                   (while (string-match "SCHEDULED: <2026-12-30" text start)
                     (setq start (match-end 0) n (1+ n)))
                   n)))))

(ert-deftest me-daily-moves-across-the-rows-of-every-section ()
  (me-meeting-tests--with-daily
    (me/daily)
    (switch-to-buffer "*Daily*")
    (should (derived-mode-p 'me/daily-mode))
    (should buffer-read-only)
    (let (rows)
      (while (let ((from (point)))
               (me/panel-next-item)
               (/= from (point))) ;. the last row stays
        (push (me-meeting-tests--line) rows))
      (should (equal (nreverse rows)
                     '("- DONE Fechada hoje" "- DONE Arquivada hoje" "- Em andamento"
                       "- Em andamento" "- 14:00-15:00 Planning" "- Bloqueada"))))
    (me/panel-previous-item)
    (should (equal (me-meeting-tests--line) "- 14:00-15:00 Planning"))))

(ert-deftest me-daily-rows-open-their-source ()
  "A closed task, an archived one, a row of the log, an event and a waiting task."
  (me-meeting-tests--with-daily
    (pcase-dolist (`(,row . ,heading) '(("- DONE Fechada hoje" . "** DONE Fechada hoje")
                                        ("- DONE Arquivada hoje" . "* DONE Arquivada hoje")
                                        ("  - Abri o MR." . "** NEXT Em andamento")
                                        ("- 14:00-15:00 Planning" . "* Planning")
                                        ("- Bloqueada" . "** WAIT Bloqueada")))
      (me/daily)
      (switch-to-buffer "*Daily*")
      (goto-char (point-min))
      (search-forward row)
      (me/panel-visit)
      (should (equal (me-meeting-tests--line) heading)))
    (switch-to-buffer "*Daily*")
    (goto-char (point-min))
    (should-error (me/panel-visit) :type 'user-error)))

(ert-deftest me-daily-refresh-keeps-the-first-day ()
  (me-meeting-tests--with-daily
    (cl-letf (((symbol-function 'org-read-date)
               (lambda (&rest _) (org-time-string-to-time "2020-01-01"))))
      (me/daily)
      (switch-to-buffer "*Daily*")
      (should (eq me/panel-verb-menu 'me/daily-verbs))
      (should (transient-get-suffix 'me/daily-verbs "d"))
      (me/daily-choose-start))
    (switch-to-buffer "*Daily*")
    (me/panel-refresh)
    (should (string-search "Desde 2020-01-01" (buffer-string)))))

(ert-deftest me-daily-shows-without-me-panel ()
  "In an Emacs that cannot find me-panel the package loads and shows the daily."
  (me-meeting-tests--with-daily
    (let* ((program `(progn
                       (setq org-agenda-files ',org-agenda-files
                             org-todo-keywords ',org-todo-keywords)
                       (defun me/org-file (name)
                         (expand-file-name name ,root))
                       (me/daily)
                       (with-current-buffer "*Daily*"
                         (princ (list (derived-mode-p 'org-mode)
                                      buffer-read-only
                                      (featurep 'me-panel)
                                      (and (string-search "Bloqueada" (buffer-string)) t))))))
           (args (list "-Q" "--batch"
                       "-L" (file-name-directory (locate-library "me-meeting"))
                       "-L" (file-name-directory (locate-library "me-task"))
                       "-l" "me-meeting"
                       "--eval" (prin1-to-string program))))
      (with-temp-buffer
        (should (equal 0 (apply #'call-process
                                (expand-file-name invocation-name invocation-directory)
                                nil t nil args)))
        (should (string-suffix-p "(org-mode t nil t)" (string-trim (buffer-string))))))))

;;; Inbox count

(ert-deftest me-meeting-inbox-count-is-of-the-open-tasks-of-the-scope ()
  "Captures still to be processed count; done states and plain headings do not."
  (me-meeting-tests--with-root
      '(("inbox.org" . "#+PROPERTY: TASK_PROFILE acme\n#+TODO: INBOX TODO | DONE\n\n* INBOX Um\n* TODO Dois\n:PROPERTIES:\n:TASK_PROFILE: globex\n:END:\n* DONE Três\n* Sem estado\n"))
    (should (= 2 (me/daily-inbox-count nil)))
    (should (= 1 (me/daily-inbox-count "acme")))
    (setq org-agenda-files nil)
    (should (= 0 (me/daily-inbox-count nil)))))

;;; Inbox tasks

(ert-deftest me-meeting-inbox-tasks-put-the-late-ones-first ()
  "Each open task comes with its place, state and dates; the late ones lead."
  (me-meeting-tests--with-root
      '(("inbox.org" . "#+TODO: INBOX TODO | DONE\n\n* INBOX Sem data\n* TODO Futura\nSCHEDULED: <2999-01-01 Tue>\n* TODO Atrasada\nDEADLINE: <2000-01-02 Sun>\n* TODO Mais atrasada\nSCHEDULED: <2000-01-01 Sat>\n* DONE Feita\n"))
    (let ((tasks (me/daily-inbox-tasks nil)))
      (should (equal (mapcar (lambda (task) (plist-get task :title)) tasks)
                     '("Mais atrasada" "Atrasada" "Sem data" "Futura")))
      (should (equal (plist-get (nth 2 tasks) :state) "INBOX"))
      (should (string-prefix-p "<2000-01-02" (plist-get (nth 1 tasks) :deadline)))
      (pcase-let ((`(,file . ,pos) (plist-get (car tasks) :place)))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char pos)
          (should (looking-at-p "\\* TODO Mais atrasada")))))))

;;; The task keys

(defmacro me-meeting-tests--scheduling (&rest body)
  "Run BODY with `org-schedule' answering its own date."
  (declare (indent 0))
  `(let ((schedule (symbol-function 'org-schedule)))
     (cl-letf (((symbol-function 'org-schedule)
                (lambda (&rest _) (interactive) (funcall schedule nil "2026-12-30"))))
       (let ((inhibit-message t))
         ,@body))))

(defun me-meeting-tests--on (text)
  "Put point on the row of the daily that has TEXT."
  (goto-char (point-min))
  (search-forward text)
  (beginning-of-line))

(defun me-meeting-tests--disk (name)
  "Return the text of the agenda file NAME."
  (with-temp-buffer
    (insert-file-contents (me/org-file (concat "agenda/" name)))
    (buffer-string)))

(ert-deftest me-daily-task-keys-act-on-the-heading-of-the-row ()
  (me-meeting-tests--with-daily
    (me/daily)
    (with-current-buffer "*Daily*"
      (let ((archive (me-meeting-tests--disk "work.org_archive"))
            (calendar (me-meeting-tests--disk "gcal.org")))
        (me-meeting-tests--scheduling
          (me-meeting-tests--on "Arquivada hoje")
          (should (string-search "arquivada"
                                 (cadr (should-error (me/panel-task-schedule) :type 'user-error))))
          (me-meeting-tests--on "Planning")
          (should (string-search "calendário"
                                 (cadr (should-error (me/panel-task-schedule) :type 'user-error))))
          (me-meeting-tests--on "Bloqueada")
          (me/panel-task-schedule))
        (should (string-match-p "\\*\\* WAIT Bloqueada\nSCHEDULED: <2026-12-30"
                                (me-meeting-tests--disk "work.org")))
        (should (equal (me-meeting-tests--disk "work.org_archive") archive))
        (should (equal (me-meeting-tests--disk "gcal.org") calendar))))))

(ert-deftest me-daily-row-with-the-team-id-finds-its-heading ()
  (let ((me/panel-scope nil))
    (me-meeting-tests--with-root
        '(("work.org" . "#+PROPERTY: TASK_PROFILE acme\n\n* NEXT Com ID\n:PROPERTIES:\n:TASK_REF: ID-7\n:END:\n"))
      (unwind-protect
          (save-window-excursion
            (me/daily)
            (with-current-buffer "*Daily*"
              (me-meeting-tests--on "ID-7 Com ID")
              (me-meeting-tests--scheduling (me/panel-task-schedule))
              (should (string-search "SCHEDULED: <2026-12-30"
                                     (me-meeting-tests--disk "work.org")))))
        (when (get-buffer "*Daily*") (kill-buffer "*Daily*"))))))

(provide 'me-meeting-tests)
;;; me-meeting-tests.el ends here
