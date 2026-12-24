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
              (should-not header-line-format)
              (should (string-search "Minha" (buffer-string)))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "acme")))
                (me/panel-scope-set))
              (should (string-search "scope: acme" header-line-format))
              (should (string-search "Da empresa" (buffer-string)))
              (should-not (string-search "Minha" (buffer-string)))
              (should view-mode)))
        (when (get-buffer "*Daily*") (kill-buffer "*Daily*"))))))

;;; Inbox count

(ert-deftest me-meeting-inbox-count-is-of-the-open-tasks-of-the-scope ()
  "Captures still to be processed count; done states and plain headings do not."
  (me-meeting-tests--with-root
      '(("inbox.org" . "#+PROPERTY: TASK_PROFILE acme\n#+TODO: INBOX TODO | DONE\n\n* INBOX Um\n* TODO Dois\n:PROPERTIES:\n:TASK_PROFILE: globex\n:END:\n* DONE Três\n* Sem estado\n"))
    (should (= 2 (me/daily-inbox-count nil)))
    (should (= 1 (me/daily-inbox-count "acme")))
    (setq org-agenda-files nil)
    (should (= 0 (me/daily-inbox-count nil)))))

(provide 'me-meeting-tests)
;;; me-meeting-tests.el ends here
