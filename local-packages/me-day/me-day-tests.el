;;; me-day-tests.el --- Tests for me-day -*- lexical-binding: t -*-

;;; Commentary:

;; The data and the panel of me-day.  Every test runs on a temporary Org
;; root with invented names; `me/org-file' and the category functions of
;; custom.el are stubbed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-day)
(require 'me-spec-agents) ;. loaded before it is stubbed, else the require of me-day would undo the stub

(require 'me-spec-cockpit) ;. loaded before it is stubbed

(defmacro me-day-tests--with (files &rest body)
  "Run BODY with a temporary Org root holding FILES, an alist (NAME . TEXT).
Every file whose name does not end in _archive is an agenda file.  Today
is 2026-12-24 and it is 10:42.  The variable `root' is the directory."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (make-temp-file "me-day" t)))
          (files ,files))
     (unwind-protect
         (progn
           (dolist (file files)
             (with-temp-file (expand-file-name (car file) root) (insert (cdr file))))
           (let ((org-agenda-files (cl-loop for (name . _) in files
                                            unless (string-suffix-p "_archive" name)
                                            collect (expand-file-name name root)))
                 (org-todo-keywords '((sequence "TODO" "NEXT" "WAIT" "|" "DONE" "CANCELED")))
                 (org-inhibit-startup t)
                 (me/dashboard-today "2026-12-24")
                 (me/org-sprint-start nil)
                 (me/dashboard-history-file nil)
                 (me/day-hidden-file (expand-file-name "hidden.eld" root))
                 (me/day-now "10:42")
                 (me/day--model nil)
                 (me/panel-scope nil)
                 (me/panel-scope-paths nil))
             ;; one area, Work, with a project for each file but inbox.org;
             ;; no agent session or run of the machine counts
             (cl-letf (((symbol-function 'me/spec-agents) #'ignore)
                       ((symbol-function 'me/spec-runs) #'ignore)
                       ((symbol-function 'me/spec-cockpit-waiting) #'ignore)
                       ((symbol-function 'me/org-file)
                        (lambda (rel) (expand-file-name rel root)))
                       ((symbol-function 'me/org-agenda--categories)
                        (lambda () '(("work" "Work" "work.org" nil nil nil))))
                       ((symbol-function 'me/org-agenda-category-children)
                        (lambda (_)
                          (cl-loop for (name . _) in files
                                   unless (or (member name '("inbox.org" "work.org"))
                                              (string-suffix-p "_archive" name))
                                   collect (list name (file-name-base name) name))))
                       ((symbol-function 'me/org-agenda-category-for-file)
                        (lambda (_) nil)))
               ,@body)))
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer)
                    (string-prefix-p root (buffer-file-name buffer)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory root t))))

(defun me-day-tests--event (title stamp &optional state)
  "Return the text of a calendar heading TITLE at STAMP, in STATE."
  (format "* %s%s\n:PROPERTIES:\n:entry-id: %s@cal\n:END:\n:org-gcal:\n%s\n:END:\n"
          (if state (concat state " ") "") title (md5 title) stamp))

(ert-deftest me-day-minute-follows-day-now ()
  (let ((me/day-now "10:42"))
    (should (= 642 (me/day--minute)))))

(ert-deftest me-day-parse-stamp-forms ()
  (let ((date "2026-12-24"))
    (should (equal '(540 . 570) (me/day--parse-stamp "<2026-12-24 Thu 09:00-09:30>" date)))
    (should (equal '(540 . 570) (me/day--parse-stamp "<2026-12-24 qui 09:00>" date)))
    (should (equal '(all-day) (me/day--parse-stamp "<2026-12-24 Thu>" date)))
    (should (equal '(all-day) (me/day--parse-stamp "<2026-12-22 Tue>--<2026-12-24 Thu>" date)))
    (should (equal '(all-day)
                   (me/day--parse-stamp "<2026-12-24 Thu 00:00>--<2026-12-25 Fri 00:00>" date)))
    (should-not (me/day--parse-stamp "<2026-12-23 Wed 00:00>--<2026-12-24 Thu 00:00>" date))
    (should (equal '(0 . 60)
                   (me/day--parse-stamp "<2026-12-23 Wed 23:00>--<2026-12-24 Thu 01:00>" date)))
    (should (equal '(1380 . 1440)
                   (me/day--parse-stamp "<2026-12-24 Thu 23:00>--<2026-12-25 Fri 01:00>" date)))
    (should-not (me/day--parse-stamp "<2026-12-25 Fri 09:00-09:30>" date))
    (should-not (me/day--parse-stamp "<2026-12-25 Fri>" date))
    (should (equal '(1380 . 1440) (me/day--parse-stamp "<2026-12-24 Thu 23:00-00:30>" date)))
    (should (equal '(1425 . 1440) (me/day--parse-stamp "<2026-12-24 Thu 23:45>" date)))
    (should-not (me/day--parse-stamp "no date here" date))))

(ert-deftest me-day-events-of-today ()
  (me-day-tests--with
      `(("calendar.org" . ,(concat (me-day-tests--event "Entrevista" "<2026-12-24 Thu 14:30-15:30>")
                                   (me-day-tests--event "Daily do time" "<2026-12-24 Thu 09:00-09:30>")
                                   (me-day-tests--event "Feriado" "<2026-12-24 Thu>")
                                   (me-day-tests--event "Amanhã" "<2026-12-25 Fri 09:00-09:30>")
                                   (me-day-tests--event "Desmarcada" "<2026-12-24 Thu 11:00-11:30>"
                                                        "CANCELED")
                                   "* Sem agenda\n<2026-12-24 Thu 12:00-13:00>\n")))
    (pcase-let ((`(,all-day . ,events) (me/day--events nil)))
      (should (equal '("Feriado") all-day))
      (should (equal '("Daily do time" "Entrevista")
                     (mapcar (lambda (e) (plist-get e :title)) events)))
      (should (= 540 (plist-get (car events) :start)))
      (should (= 570 (plist-get (car events) :end)))
      (let ((target (plist-get (car events) :target)))
        (should (markerp target))
        (with-current-buffer (marker-buffer target)
          (goto-char target)
          (should (looking-at-p "\\* Daily do time")))))))

(ert-deftest me-day-events-take-the-hours-from-the-calendar ()
  (cl-flet ((heading (title planning body)
              (format "* %s\n%s:PROPERTIES:\n:entry-id: %s@cal\n:END:\n%s"
                      title planning (md5 title) body)))
    (me-day-tests--with
        `(("calendar.org"
           . ,(concat
               (heading "Com prazo" "DEADLINE: <2026-12-28 Mon>\n"
                        ":org-gcal:\n<2026-12-24 Thu 14:00-15:00>\n:END:\n")
               (heading "Prazo hoje" "DEADLINE: <2026-12-24 Thu>\n"
                        ":org-gcal:\n<2026-12-28 Mon 09:00-10:00>\n:END:\n")
               (heading "Marcada" "DEADLINE: <2026-12-28 Mon> SCHEDULED: <2026-12-24 Thu 14:00-15:00>\n"
                        ":org-gcal:\n:END:\n")
               (heading "Sem gaveta" "" "<2026-12-24 Thu 16:00-17:00>\n"))))
      (pcase-let ((`(,all-day . ,events) (me/day--events nil)))
        (should-not all-day)
        (should (equal '(("Com prazo" 840 900) ("Marcada" 840 900) ("Sem gaveta" 960 1020))
                       (mapcar (lambda (e) (list (plist-get e :title) (plist-get e :start)
                                                 (plist-get e :end)))
                               events)))))))

(ert-deftest me-day-events-and-closed-follow-the-scope ()
  (me-day-tests--with
      `(("acme.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n"
                               (me-day-tests--event "Revisão acme" "<2026-12-24 Thu 09:00-09:30>")
                               "* DONE Entrega acme\nCLOSED: [2026-12-24 Thu 08:50]\n"))
        ("globex.org" . ,(concat "#+PROPERTY: TASK_PROFILE globex\n"
                                 (me-day-tests--event "Revisão globex" "<2026-12-24 Thu 10:00-10:30>")
                                 "* DONE Entrega globex\nCLOSED: [2026-12-24 Thu 09:35]\n")))
    (should (equal '("Revisão acme")
                   (mapcar (lambda (e) (plist-get e :title)) (cdr (me/day--events "acme")))))
    (should (equal '("Entrega acme")
                   (mapcar (lambda (c) (plist-get c :title)) (me/day--closed "acme"))))
    (should (equal '("Entrega acme" "Entrega globex")
                   (mapcar (lambda (c) (plist-get c :title)) (me/day--closed nil))))))

(ert-deftest me-day-closed-in-the-archive ()
  (me-day-tests--with
      '(("acme.org" . "#+PROPERTY: TASK_PROFILE acme\n* DONE Ontem\nCLOSED: [2026-12-23 Wed 18:00]\n")
        ("acme.org_archive" . "* DONE Arquivada\nCLOSED: [2026-12-24 Thu 10:05]\n"))
    (let ((closed (me/day--closed "acme")))
      (should (equal '(("Arquivada" 605 nil))
                     (mapcar (lambda (c) (list (plist-get c :title) (plist-get c :minute)
                                               (plist-get c :target)))
                             closed))))
    (should-not (me/day--closed "globex"))))

(ert-deftest me-day-closed-leaves-out-cancelled ()
  (me-day-tests--with
      '(("loja.org" . "* DONE Feita\nCLOSED: [2026-12-24 Thu 09:00]\n* CANCELED Desistida\nCLOSED: [2026-12-24 Thu 09:30]\n")
        ("loja.org_archive" . "* DONE Arquivada\nCLOSED: [2026-12-24 Thu 10:00]\n* CANCELED Descartada\nCLOSED: [2026-12-24 Thu 10:10]\n"))
    (should (equal '("Feita" "Arquivada")
                   (mapcar (lambda (c) (plist-get c :title)) (me/day--closed nil))))))

(ert-deftest me-day-closed-titles-are-clean ()
  (me-day-tests--with
      '(("loja.org" . "* DONE Revisar [[https://example.com/1][MR do checkout]] [3/3]\nCLOSED: [2026-12-24 Thu 09:00]\n"))
    (should (equal '("Revisar MR do checkout")
                   (mapcar (lambda (c) (plist-get c :title)) (me/day--closed nil))))))

;;; Clocked time

(defun me-day-tests--clock (from &optional to)
  "Return a clock line from FROM to TO, stamps as \"2026-12-24 09:00\"."
  (concat "CLOCK: [" from "]" (if to (concat "--[" to "] =>  0:00") "") "\n"))

(defun me-day-tests--stretches (clocks)
  "Return (TITLE START END) for each of CLOCKS."
  (mapcar (lambda (c) (list (plist-get c :title) (plist-get c :start) (plist-get c :end)))
          clocks))

(ert-deftest me-day-clocks-of-today ()
  "By start, cut at midnight, each on the heading that holds the line."
  (me-day-tests--with
      `(("loja.org" . ,(concat "* TODO Segunda\n"
                               (me-day-tests--clock "2026-12-24 11:00" "2026-12-24 11:40")
                               "** TODO Filha\n"
                               (me-day-tests--clock "2026-12-24 09:00" "2026-12-24 10:30")
                               "* TODO Virada\n"
                               (me-day-tests--clock "2026-12-23 23:30" "2026-12-24 00:20")
                               (me-day-tests--clock "2026-12-23 09:00" "2026-12-23 10:00")
                               "* TODO Caiu\n"
                               (me-day-tests--clock "2026-12-24 08:00")))
        ("loja.org_archive" . ,(concat "* DONE Arquivada\n"
                                       (me-day-tests--clock "2026-12-24 07:00" "2026-12-24 07:15"))))
    (let ((org-clock-marker (make-marker)))
      (should (equal '(("Virada" 0 20) ("Arquivada" 420 435) ("Filha" 540 630) ("Segunda" 660 700))
                     (me-day-tests--stretches (me/day--clocks nil)))))))

(ert-deftest me-day-clocks-the-running-one ()
  "The open line of the running clock counts, without an end."
  (me-day-tests--with
      `(("loja.org" . ,(concat "* TODO Rodando\n" (me-day-tests--clock "2026-12-24 10:17"))))
    (let ((org-clock-marker (make-marker))
          (calls 0)
          (original (symbol-function 'me/dashboard-data)))
      (with-current-buffer (find-file-noselect (expand-file-name "loja.org" root))
        (goto-char (point-min))
        (search-forward "10:17]")
        (set-marker org-clock-marker (point)))
      (cl-letf (((symbol-function 'me/dashboard-data)
                 (lambda (&rest args) (cl-incf calls) (apply original args))))
        (let ((data (me/day-data)))
          (should (equal '(("Rodando" 617 nil)) (me-day-tests--stretches (plist-get data :focus))))
          (should (equal "loja" (plist-get (car (plist-get data :focus)) :project)))
          (should (equal "Rodando" (plist-get (plist-get data :clock) :title)))
          (should (= 617 (plist-get (plist-get data :clock) :start)))
          (should (markerp (plist-get (plist-get data :clock) :target))))
        (let* ((me/day-now "11:00")
               (data (me/day-data)))
          (should (= 660 (plist-get data :minute)))
          (should-not (plist-get (car (plist-get data :focus)) :end))
          (should (= 1 calls)))))))

(ert-deftest me-day-text-lists-the-focus ()
  (me-day-tests--with
      `(("loja.org" . ,(concat "* TODO Feito um pouco\n"
                               (me-day-tests--clock "2026-12-24 09:00" "2026-12-24 10:30"))))
    (let ((org-clock-marker (make-marker))
          (data nil))
      (setq data (me/day-data))
      (should (string-search "\nFoco: 1 h 30\n  09:00-10:30  Feito um pouco  loja\n"
                             (me/day--text data))))))

(ert-deftest me-day-clocks-follow-the-scope-and-skip-other-files ()
  (me-day-tests--with
      `(("acme.org" . ,(concat "#+PROPERTY: TASK_PROFILE acme\n* TODO A\n"
                               (me-day-tests--clock "2026-12-24 09:00" "2026-12-24 09:30")))
        ("globex.org" . ,(concat "#+PROPERTY: TASK_PROFILE globex\n* TODO G\n"
                                 (me-day-tests--clock "2026-12-24 10:00" "2026-12-24 10:30")))
        ("velho.org" . ,(concat "* TODO V\n"
                                (me-day-tests--clock "2026-12-01 09:00" "2026-12-01 10:00")))
        ("nada.org" . "* TODO N\n"))
    (let ((org-clock-marker (make-marker))
          (parsed nil)
          (original (symbol-function 'me/daily--map-file)))
      (should (equal '(("A" 540 570)) (me-day-tests--stretches (me/day--clocks "acme"))))
      (cl-letf (((symbol-function 'me/daily--map-file)
                 (lambda (file function)
                   (push (file-name-nondirectory file) parsed)
                   (funcall original file function))))
        (should (= 2 (length (me/day--clocks nil))))
        (should (equal '("acme.org" "globex.org")
                       (sort (seq-uniq parsed) #'string<)))))))

;;; Queue

(defun me-day-tests--queue ()
  "Return (QUEUE . MORE-TODAY) for the files of the test."
  (me/day--queue (me/dashboard-data) nil (me/day--hidden)))

(defun me-day-tests--rows (queue)
  "Return (TITLE REASON) for each task of QUEUE, a (QUEUE . MORE-TODAY)."
  (mapcar (lambda (task) (list (plist-get task :title) (plist-get task :reason))) (car queue)))

(defun me-day-tests--task (title &rest lines)
  "Return the text of a TODO heading TITLE with the planning LINES."
  (concat "* TODO " title "\n" (mapconcat (lambda (line) (concat line "\n")) lines)))

(defconst me-day-tests--closed "* DONE Fechada\nCLOSED: [2026-12-20 Sun 10:00]\n"
  "A task closed within the last 14 days.")

(ert-deftest me-day-reason-texts ()
  (should (equal "agendada para hoje" (me/day--reason 'scheduled 0)))
  (should (equal "agendada para ontem" (me/day--reason 'scheduled 1)))
  (should (equal "agendada há 3 dias" (me/day--reason 'scheduled 3)))
  (should (equal "vence hoje" (me/day--reason 'deadline 0)))
  (should (equal "venceu ontem" (me/day--reason 'deadline 1)))
  (should (equal "venceu há 2 dias" (me/day--reason 'deadline 2)))
  (should (equal "marco vence em 6 dias" (me/day--reason 'milestone 6)))
  (should (equal "marco vence em 1 dia" (me/day--reason 'milestone 1)))
  (should (equal "marco vence hoje" (me/day--reason 'milestone 0)))
  (should (equal "marco venceu há 1 dia" (me/day--reason 'milestone -1)))
  (should (equal "marco venceu há 4 dias" (me/day--reason 'milestone -4)))
  (should (equal "prioridade A" (me/day--reason 'priority nil)))
  (should (equal "próxima de loja" (me/day--reason 'next "loja"))))

(ert-deftest me-day-queue-orders-the-rules ()
  (me-day-tests--with
      `(("agenda.org" . ,(me-day-tests--task "Ontem" "SCHEDULED: <2026-12-23 Wed>"))
        ("prazo.org" . ,(me-day-tests--task "Vencida" "DEADLINE: <2026-12-21 Mon>"))
        ("marco.org" . "* TODO Entrega :milestone:\nDEADLINE: <2026-12-30 Wed>\n** TODO Do marco\n")
        ("letra.org" . "* TODO [#A] Urgente\n")
        ("ritmo.org" . ,(concat "* TODO Depois\n" me-day-tests--closed)))
    (should (equal '(("Vencida" "venceu há 3 dias")
                     ("Ontem" "agendada para ontem")
                     ("Do marco" "marco vence em 6 dias")
                     ("Urgente" "prioridade A")
                     ("Depois" "próxima de ritmo"))
                   (me-day-tests--rows (me-day-tests--queue))))
    (let ((first (car (car (me-day-tests--queue)))))
      (should (equal "prazo" (plist-get first :project)))
      (should (equal (concat root "prazo.org::Vencida") (plist-get first :key)))
      (should (markerp (plist-get first :target))))))

(ert-deftest me-day-queue-names-a-deadline-that-has-come ()
  "A deadline of today or earlier gives the reason, also with an older schedule."
  (me-day-tests--with
      `(("a.org" . ,(me-day-tests--task "Hoje" "SCHEDULED: <2026-12-17 Thu> DEADLINE: <2026-12-24 Thu>"))
        ("b.org" . ,(me-day-tests--task "Passada" "SCHEDULED: <2026-12-18 Fri> DEADLINE: <2026-12-22 Tue>"))
        ("c.org" . ,(me-day-tests--task "Adiante" "SCHEDULED: <2026-12-19 Sat> DEADLINE: <2026-12-30 Wed>")))
    (should (equal '(("Hoje" "vence hoje") ;. the order is still by the earliest date
                     ("Passada" "venceu há 2 dias")
                     ("Adiante" "agendada há 5 dias"))
                   (me-day-tests--rows (me-day-tests--queue))))))

(ert-deftest me-day-queue-leaves-out-what-cannot-be-done-today ()
  (me-day-tests--with
      `(("loja.org" . ,(concat "* WAIT [#A] Esperando\n"
                               (me-day-tests--task "[#A] Futura" "SCHEDULED: <2026-12-30 Wed>")
                               (me-day-tests--task
                                "Futura vencida"
                                "SCHEDULED: <2026-12-30 Wed> DEADLINE: <2026-12-22 Tue>")))
        ("marco.org" . "* TODO [#A] Entrega :milestone:\nDEADLINE: <2026-12-20 Sun>\n** DONE Feita\n** WAIT Parada\n")
        ("parado.org" . "* TODO Sem data\n"))
    (should (equal '(("Futura vencida" "venceu há 2 dias"))
                   (me-day-tests--rows (me-day-tests--queue))))))

(ert-deftest me-day-queue-tells-two-milestones-of-one-name-apart ()
  (me-day-tests--with
      `(("loja.org" . ,(concat "* Frente atrasada\n** TODO MVP :milestone:\n"
                               "DEADLINE: <2026-12-20 Sun>\n*** TODO Da atrasada\n"
                               "* Frente em dia\n** TODO MVP :milestone:\n"
                               "DEADLINE: <2027-06-30 Wed>\n*** TODO Da outra\n"
                               (mapconcat #'identity (make-list 10 me-day-tests--closed)))))
    (let ((rows (me-day-tests--rows (me-day-tests--queue))))
      (should (equal "marco venceu há 4 dias" (cadr (assoc "Da atrasada" rows))))
      (should-not (equal "marco venceu há 4 dias" (cadr (assoc "Da outra" rows)))))))

(ert-deftest me-day-queue-takes-a-next-before-a-todo ()
  (me-day-tests--with
      `(("loja.org" . ,(concat "* TODO Primeira\n* NEXT Escolhida\n" me-day-tests--closed)))
    (should (equal '(("Escolhida" "próxima de loja"))
                   (me-day-tests--rows (me-day-tests--queue))))))

(ert-deftest me-day-queue-shares-its-five-places ()
  (me-day-tests--with
      `(("loja.org" . ,(mapconcat (lambda (day)
                                    (me-day-tests--task (format "Loja %d" day)
                                                        (format "SCHEDULED: <2026-12-%d>" day)))
                                  '(20 21 22 23) ""))
        ("site.org" . "* TODO [#A] Site 1\n* TODO [#A] Site 2\n* TODO [#A] Site 3\n")
        ("blog.org" . "* TODO [#A] Blog 1\n* TODO [#A] Blog 2\n"))
    (let ((queue (me-day-tests--queue)))
      (should (equal '("Loja 20" "Loja 21" "Site 1" "Site 2" "Blog 1")
                     (mapcar #'car (me-day-tests--rows queue))))
      (should (= 2 (cdr queue))))))

(ert-deftest me-day-queue-hides-until-tomorrow ()
  (me-day-tests--with
      `(("loja.org" . ,(concat "* NEXT Primeira\n* TODO Segunda\n" me-day-tests--closed)))
    (let ((key (plist-get (car (car (me-day-tests--queue))) :key))
          (before (with-temp-buffer
                    (insert-file-contents (expand-file-name "loja.org" root))
                    (buffer-string))))
      (me/day--hide key)
      (should (equal '("Segunda") (mapcar #'car (me-day-tests--rows (me-day-tests--queue)))))
      (should (equal before (with-temp-buffer
                              (insert-file-contents (expand-file-name "loja.org" root))
                              (buffer-string))))
      (let ((me/dashboard-today "2026-12-25"))
        (should (equal '("Primeira")
                       (mapcar #'car (me-day-tests--rows (me-day-tests--queue)))))))))

(ert-deftest me-day-queue-hides-one-of-two-tasks-of-a-title ()
  (me-day-tests--with
      '(("loja.org" . "* Vitrine\n** TODO [#A] Revisar PR\n* Estoque\n** TODO [#A] Revisar PR\n"))
    (let ((queue (car (me-day-tests--queue))))
      (should (= 2 (length queue)))
      (me/day--hide (plist-get (car queue) :key))
      (should (equal (list (plist-get (cadr queue) :key))
                     (mapcar (lambda (task) (plist-get task :key))
                             (car (me-day-tests--queue))))))))

(ert-deftest me-day-key-tells-folders-apart ()
  (let ((task (list :file "/tmp/loja/notas.org" :path '("Vitrine") :title "Revisar PR")))
    (should-not (equal (me/day--key task)
                       (me/day--key (plist-put (copy-sequence task)
                                               :file "/tmp/acervo/notas.org"))))))

(ert-deftest me-day-hidden-file-that-cannot-be-used ()
  (me-day-tests--with '(("loja.org" . "* TODO [#A] Tarefa\n"))
    (should-not (me/day--hidden))
    (dolist (text (list (format "(\"2026-12-23\" %S)" (concat root "loja.org::Tarefa"))
                        "(\"2026" "nil" "42" ""))
      (with-temp-file me/day-hidden-file (insert text))
      (should-not (me/day--hidden))
      (should (= 1 (length (car (me-day-tests--queue))))))))

;;; The whole day

(defmacro me-day-tests--with-agents (agents runs &rest body)
  "Run BODY with AGENTS as `me/spec-agents' and RUNS as `me/spec-runs'."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'me/spec-agents) (lambda () ,agents))
             ((symbol-function 'me/spec-runs) (lambda () ,runs)))
     ,@body))

(defun me-day-tests--time (date hour)
  "Return the time value of DATE at HOUR, both strings."
  (date-to-time (concat date " " hour ":00")))

(defun me-day-tests--titles (items)
  "Return the titles of ITEMS."
  (mapcar (lambda (item) (plist-get item :title)) items))

(ert-deftest me-day-needs-agents-first-then-waiting-tasks ()
  (me-day-tests--with '(("loja.org" . "* WAIT Resposta do fornecedor\n"))
    (let ((buffer (current-buffer)))
      (me-day-tests--with-agents
          (list (list :buffer buffer :dir "/tmp/checkout-v2/" :state 'waiting)
                (list :buffer buffer :dir "/tmp/relatorios" :state 'finished)
                (list :buffer buffer :dir "/tmp/outro" :state 'busy))
          nil
        (should (equal '(("checkout-v2" "agente espera você" alert)
                         ("relatorios" "agente terminou" notice)
                         ("Resposta do fornecedor" "WAIT · loja" quiet))
                       (mapcar (lambda (need)
                                 (list (plist-get need :title) (plist-get need :detail)
                                       (plist-get need :level)))
                               (plist-get (me/day-data) :needs))))
        (should (eq buffer (plist-get (car (plist-get (me/day-data) :needs)) :target)))))))

(ert-deftest me-day-runs-one-entry-per-title ()
  (me-day-tests--with '(("loja.org" . "* TODO Tarefa\n"))
    (me-day-tests--with-agents
        nil
        (list (list :kind 'apply :change "checkout-v2"
                    :start (me-day-tests--time "2026-12-24" "09:30"))
              (list :kind 'review :change "checkout-v2"
                    :start (me-day-tests--time "2026-12-24" "08:30"))
              (list :kind 'plan :feature "relatorios"
                    :start (me-day-tests--time "2026-12-23" "22:00"))
              (list :kind 'apply :cwd nil :start (me-day-tests--time "2026-12-24" "10:00")))
      (setq me/panel-scope-paths '(("/tmp/acme" . "acme"))) ;. a run without a directory is of the default scope
      (should (equal '((:title "relatorios" :start 0)
                       (:title "checkout-v2" :start 510)
                       (:title "codando" :start 600))
                     (plist-get (me/day-data) :runs))))))

(defconst me-day-tests--runs (and (require 'me-spec-agents nil t) (symbol-function 'me/spec-runs))
  "The real function: the macro of the Org root stubs it.")

(ert-deftest me-day-runs-has-the-change-a-subagent-applies ()
  (me-day-tests--with '(("loja.org" . "* TODO Tarefa\n"))
    (let ((me/spec-runs--cache (cons (current-time) nil)))
      (cl-letf (((symbol-function 'me/spec-runs) me-day-tests--runs)
                ((symbol-function 'me/spec-agents)
                 (lambda ()
                   (list (list :subagents
                               (list (list :id "1" :cwd "/tmp/w"
                                           :start (me-day-tests--time "2026-12-24" "14:00")
                                           :prompt "/openspec-apply-change checkout-v2")))))))
        (setq me/day-now "14:20")
        (should (equal '((:title "checkout-v2" :start 840)) (plist-get (me/day-data) :runs)))))))

(ert-deftest me-day-milestones-order-and-details ()
  (cl-flet ((milestone (title deadline done todo)
              (concat "* " title " :milestone:\n"
                      (if deadline (format "DEADLINE: <%s>\n" deadline) "")
                      (mapconcat (lambda (n) (format "** DONE Feita %d\n" n))
                                 (number-sequence 1 done) "")
                      (mapconcat (lambda (n) (format "** TODO Falta %d\n" n))
                                 (number-sequence 1 todo) ""))))
    (me-day-tests--with
        `(("loja.org" . ,(concat (milestone "Sem prazo" nil 1 1)
                                 (milestone "Vazio" nil 0 1)
                                 (milestone "Pronto" "2026-12-30" 2 0)
                                 (milestone "Em risco" "2026-12-30" 0 3)
                                 (milestone "Atrasado" "2026-12-23" 1 1)
                                 (milestone "Hoje" "2026-12-24" 1 1)))
          ("site.org" . ,(concat (milestone "No ritmo" "2027-01-05" 1 1)
                                 (mapconcat (lambda (n)
                                              (format "* DONE Recente %d\nCLOSED: [2026-12-20 Sun 10:00]\n" n))
                                            (number-sequence 1 14) ""))))
      (let ((milestones (plist-get (me/day-data) :milestones)))
        (should (equal '(("Atrasado" "atrasado há 1 dia · não termina" late)
                         ("Hoje" "vence hoje · não termina" risk)
                         ("Em risco" "6 dias · em risco · não termina" risk)
                         ("No ritmo" "12 dias · no ritmo" nil)
                         ("Sem prazo" "sem prazo · não termina" nil))
                       (mapcar (lambda (m)
                                 (list (plist-get m :title) (plist-get m :detail)
                                       (plist-get m :level)))
                               milestones)))
        (should (= 1 (plist-get (car milestones) :done)))
        (should (= 2 (plist-get (car milestones) :total)))
        (should (markerp (plist-get (car milestones) :target)))))))

(defun me-day-tests--inbox-row (data)
  "Return the title of the inbox row of DATA, or nil."
  (seq-some (lambda (need)
              (and (equal (plist-get need :target) '(decide . inbox)) (plist-get need :title)))
            (plist-get data :needs)))

(ert-deftest me-day-sprint-heat-and-inbox ()
  (me-day-tests--with
      '(("loja.org" . "* DONE Hoje\nCLOSED: [2026-12-24 Thu 09:00]\n* DONE Antes\nCLOSED: [2026-12-01 Tue 09:00]\n")
        ("inbox.org" . "* INBOX Captura um\n* INBOX Captura dois\n* TODO Um\n* NEXT Dois\n* DONE Três\n"))
    (make-directory (expand-file-name "agenda" root))
    (rename-file (expand-file-name "inbox.org" root) (expand-file-name "agenda/inbox.org" root))
    (setq org-agenda-files (list (expand-file-name "loja.org" root)
                                 (expand-file-name "agenda/inbox.org" root))
          org-todo-keywords '((sequence "INBOX" "TODO" "NEXT" "WAIT" "|" "DONE" "CANCELED")))
    (let ((data (me/day-data)))
      (should-not (plist-get data :sprint))
      (should (equal "4 no Inbox" (me-day-tests--inbox-row data)))
      (let ((heat (plist-get data :heat)))
        (should (= 84 (length heat)))
        ;; today is a Thursday, the fourth day of the last week
        (should (= 1 (nth 80 heat)))
        (should (equal '(nil nil nil) (nthcdr 81 heat)))
        (should (= 2 (apply #'+ (delq nil (copy-sequence heat)))))))
    (let* ((me/org-sprint-start "2026-12-21")
           (me/day--model nil))
      (should (equal '(:day 4 :closed 1) (plist-get (me/day-data) :sprint))))))

(ert-deftest me-day-sprint-not-started ()
  (me-day-tests--with '(("loja.org" . "* TODO Um\n"))
    (let ((me/org-sprint-start "2026-12-28"))
      (should-not (plist-get (me/day-data) :sprint)))
    (let ((me/org-sprint-start "2026-12-24")
          (me/day--model nil))
      (should (= 1 (plist-get (plist-get (me/day-data) :sprint) :day))))))

(ert-deftest me-day-balance-and-forecast ()
  "The balance of the history and the forecast of a milestone, drawn or as text."
  (me-day-tests--with
      '(("loja.org" . "* Marco :milestone:\n:PROPERTIES:\n:END:\nDEADLINE: <2027-01-30 Sat>\n** DONE a\nCLOSED: [2026-12-20 Sun 09:00]\n** TODO b\n"))
    (let ((data (me/day-data)))
      (should-not (plist-get data :balance))
      (should-not (string-search "saldo" (me/day--text data))))
    (let ((me/dashboard-history-file "history.csv")
          (me/dashboard--rows-cache nil)
          (me/day--model nil))
      (with-temp-file (expand-file-name "history.csv" root)
        (insert "date,project,done,total,closed14\n2026-12-07,loja,0,5,0\n"))
      (let ((data (me/day-data)))
        (should (equal "saldo -4 desde 07/12" (me/day--balance-text (plist-get data :balance))))
        (should (string-search "\nsaldo -4 desde 07/12\n" (me/day--text data)))
        (should (string-match-p " · fim em [0-9/]+\\'"
                                (plist-get (car (plist-get data :milestones)) :detail)))))))

(ert-deftest me-day-inbox-counts-unprocessed-captures ()
  (me-day-tests--with '(("inbox.org" . ""))
    (make-directory (expand-file-name "agenda" root))
    (let ((inbox (expand-file-name "agenda/inbox.org" root))
          (org-todo-keywords '((sequence "INBOX" "TODO" "NEXT" "WAIT" "|" "DONE" "CANCELED"))))
      (setq org-agenda-files (list inbox))
      (cl-flet ((count-of (scope text)
                  (when-let* ((buffer (find-buffer-visiting inbox))) ;. else Emacs asks to reread the rewritten file
                    (kill-buffer buffer))
                  (with-temp-file inbox (insert text))
                  (setq me/day--model nil)
                  (me-day-tests--inbox-row (me/day-data scope))))
        (should (equal "2 no Inbox" (count-of nil "* INBOX Um\n* INBOX Dois\n* Sem estado\n")))
        (should (equal "1 no Inbox" (count-of "acme" (concat "#+PROPERTY: TASK_PROFILE acme\n* INBOX Um\n* INBOX Dois\n"
                                              ":PROPERTIES:\n:TASK_PROFILE: globex\n:END:\n"))))
        (setq org-agenda-files nil)
        (should-not (count-of nil "* INBOX Um\n"))))))

(ert-deftest me-day-data-reads-again-only-after-a-change ()
  (me-day-tests--with `(("loja.org" . "* TODO [#A] Primeira\n"))
    (let ((calls 0)
          (original (symbol-function 'me/dashboard-data)))
      (cl-letf (((symbol-function 'me/dashboard-data)
                 (lambda (&rest args)
                   (cl-incf calls)
                   (apply original args))))
        (me/day-data)
        (me/day-data)
        (should (= 1 calls))
        (with-current-buffer (find-file-noselect (expand-file-name "loja.org" root))
          (goto-char (point-max))
          (insert "* TODO [#A] Segunda\n"))
        (should (equal '("Primeira" "Segunda")
                       (me-day-tests--titles (plist-get (me/day-data) :queue))))
        (should (= 2 calls))
        (me/day-data "pessoal")
        (should (= 3 calls))))))

(ert-deftest me-day-data-reads-again-after-a-buffer-was-replaced ()
  (me-day-tests--with `(("loja.org" . "* TODO [#A] Primeira\n"))
    (let ((file (expand-file-name "loja.org" root)))
      (cl-letf (((symbol-function 'buffer-chars-modified-tick) (lambda (&rest _) 1)))
        (me/day-data)
        (kill-buffer (find-buffer-visiting file))
        (find-file-noselect file)
        (should (marker-buffer (plist-get (car (plist-get (me/day-data) :queue)) :target)))))))

(ert-deftest me-day-data-closed-target-lives-on-the-first-read ()
  (me-day-tests--with
      '(("loja.org" . "* DONE Feita\nCLOSED: [2026-12-24 Thu 09:00]\n")
        ("loja.org_archive" . "* DONE Arquivada\nCLOSED: [2026-12-24 Thu 10:00]\n"))
    (should-not (find-buffer-visiting (expand-file-name "loja.org" root)))
    (pcase-let ((`(,done ,archived) (plist-get (me/day-data) :closed)))
      (should (markerp (plist-get done :target)))
      (should (marker-buffer (plist-get done :target)))
      (should-not (plist-get archived :target)))))

(ert-deftest me-day-data-asks-nothing-about-a-file-changed-on-disk ()
  (me-day-tests--with '(("loja.org" . "* TODO [#A] Primeira\n"))
    (let ((file (expand-file-name "loja.org" root)))
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (insert "* TODO [#A] Não salva\n"))
      (with-temp-file file (insert "* TODO [#A] Do disco\n"))
      (set-file-times file (time-add nil 60))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "Asked")))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) (error "Asked"))))
        (setq me/day--model nil)
        (should (member "Não salva"
                        (me-day-tests--titles (plist-get (me/day-data) :queue)))))
      (with-current-buffer (find-buffer-visiting file)
        (should (buffer-modified-p))
        (should (equal "* TODO [#A] Primeira\n* TODO [#A] Não salva\n" (buffer-string)))))))

(ert-deftest me-day-data-of-a-scope-holds-nothing-else ()
  (cl-flet ((company (name)
              (concat "#+PROPERTY: TASK_PROFILE " name "\n"
                      (me-day-tests--event (concat "Reunião " name) "<2026-12-24 Thu 11:00-11:30>")
                      "* TODO [#A] Tarefa " name "\n* WAIT Espera " name "\n"
                      "* DONE Fechada " name "\nCLOSED: [2026-12-24 Thu 09:00]\n"
                      "* Marco " name " :milestone:\nDEADLINE: <2026-12-30 Wed>\n** TODO Parte " name "\n")))
    (me-day-tests--with `(("acme.org" . ,(company "acme"))
                          ("globex.org" . ,(company "globex")))
      (setq me/panel-scope-paths '(("/tmp/acme" . "acme") ("/tmp/globex" . "globex")))
      (me-day-tests--with-agents
          (list (list :dir "/tmp/acme/agente-acme" :state 'waiting)
                (list :dir "/tmp/globex/agente-globex" :state 'waiting))
          (list (list :kind 'apply :change "change-acme" :cwd "/tmp/acme"
                      :start (me-day-tests--time "2026-12-24" "09:00"))
                (list :kind 'apply :change "change-globex" :cwd "/tmp/globex"
                      :start (me-day-tests--time "2026-12-24" "09:00")))
        (let ((printed (prin1-to-string (me/day-data "acme"))))
          (dolist (title '("Reunião acme" "Tarefa acme" "Espera acme" "Fechada acme"
                           "Marco acme" "agente-acme" "change-acme"))
            (should (string-search title printed)))
          (should-not (string-match-p "globex" printed)))))))

(ert-deftest me-day-data-leaves-org-buffers-as-they-were ()
  (me-day-tests--with
      `(("loja.org" . ,(concat (me-day-tests--event "Reunião" "<2026-12-24 Thu 11:00-11:30>")
                               "* TODO [#A] Tarefa\n")))
    (with-current-buffer (find-file-noselect (expand-file-name "loja.org" root))
      (goto-char (point-max))
      (insert "* TODO Não salva\n"))
    (let ((state (lambda ()
                   (mapcar (lambda (buffer)
                             (with-current-buffer buffer
                               (list (buffer-name) (buffer-modified-p) (buffer-string))))
                           (seq-filter (lambda (buffer)
                                         (when-let* ((file (buffer-file-name buffer)))
                                           (string-prefix-p root file)))
                                       (buffer-list)))))
          (files (lambda ()
                   (with-temp-buffer
                     (insert-file-contents (expand-file-name "loja.org" root))
                     (buffer-string)))))
      (let ((buffers (funcall state))
            (text (funcall files)))
        (me/day-data)
        (me/day--hide (concat root "loja.org::Tarefa"))
        (me/day-data)
        (should (equal buffers (funcall state)))
        (should (equal text (funcall files)))))))

;;; The panel

(defmacro me-day-tests--with-panel (files &rest body)
  "Like `me-day-tests--with' on FILES, killing the panel after BODY."
  (declare (indent 1))
  `(me-day-tests--with ,files
     (unwind-protect
         (save-window-excursion ,@body)
       (when (get-buffer "*Day*") (kill-buffer "*Day*"))
       (when (timerp me/day--timer) (cancel-timer me/day--timer))
       (setq me/day--timer nil))))

(defun me-day-tests--company (name)
  "Return a file of the company NAME with one item of each kind."
  (concat "#+PROPERTY: TASK_PROFILE " name "\n"
          (me-day-tests--event (concat "Daily " name) "<2026-12-24 Thu 10:30-11:00>")
          (me-day-tests--event (concat "Revisão " name) "<2026-12-24 Thu 15:00-16:00>")
          (me-day-tests--event (concat "Feriado " name) "<2026-12-24 Thu>")
          "* TODO [#A] Urgente " name "\n* WAIT Espera " name "\n"
          "* DONE Fechada " name "\nCLOSED: [2026-12-24 Thu 09:00]\n"
          "* Marco " name " :milestone:\nDEADLINE: <2026-12-30 Wed>\n** TODO Parte " name "\n"))

(ert-deftest me-day-opens-its-buffer-with-every-item ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme")))
    (me/day)
    (with-current-buffer "*Day*"
      (should (derived-mode-p 'me/day-mode))
      (should me/panel-mode)
      (should (eq me/panel-redraw-function #'me/day-refresh))
      (should-not mode-line-format)
      (should-not cursor-type)
      (should (eq (window-buffer) (current-buffer)))
      (should (string-search "Dia" header-line-format))
      (let ((text (buffer-string)))
        (dolist (part '("Agora: Daily acme" "Próximo: Revisão acme às 15:00"
                        "10:30-11:00  Daily acme" "15:00-16:00  Revisão acme"
                        "Feriado acme" "Urgente acme" "prioridade A"
                        "Espera acme" "WAIT · acme" "Marco acme" "6 dias"
                        "09:00  Fechada acme"))
          (should (string-search part text)))))))

(ert-deftest me-day-panel-has-no-line-numbers ()
  (me-day-tests--with-panel '(("loja.org" . "* TODO [#A] Tarefa\n"))
    (unwind-protect
        (progn
          (global-display-line-numbers-mode 1)
          (me/day)
          (with-current-buffer "*Day*"
            (should-not display-line-numbers)))
      (global-display-line-numbers-mode -1))))

(ert-deftest me-day-without-svg-shows-the-text ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme")))
    (cl-letf (((symbol-function 'image-type-available-p) #'ignore))
      (me/day))
    (with-current-buffer "*Day*"
      (should (string-search "Urgente acme" (buffer-string)))
      (should-not (text-property-not-all (point-min) (point-max) 'display nil)))))

(ert-deftest me-day-refresh-flushes-the-previous-image ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme")))
    (let ((image '(image :type svg :data "x"))
          flushed)
      (cl-letf (((symbol-function 'me/panel-image)
                 (lambda (&rest _) (propertize " " 'display image)))
                ((symbol-function 'image-flush)
                 (lambda (spec &rest _) (push spec flushed))))
        (me/day)
        (with-current-buffer "*Day*"
          (should-not flushed)
          (should (eq image (get-text-property (point-min) 'display)))
          (should (eq image (get-text-property (1- (point-max)) 'display)))
          (me/day-refresh)
          (should (equal (list image) flushed)))))))

(ert-deftest me-day-buffer-of-a-scope-holds-nothing-else ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme"))
                              ("globex.org" . ,(me-day-tests--company "globex")))
    (setq me/panel-scope "acme")
    (me/day)
    (with-current-buffer "*Day*"
      (should (string-search "Urgente acme" (buffer-string)))
      (should-not (string-search "globex" (buffer-string)))
      (should me/day--areas)
      (should (= (length me/day--areas) (length me/day--targets)))
      (dolist (area me/day--areas)
        (should-not (string-search "globex" (nth 5 area)))))))

;;; Keys and clicks

(defconst me-day-tests--three ;> a queue of three, in this order
  '(("loja.org" . "* TODO [#A] Primeira\n* TODO [#A] Segunda\nDEADLINE: <2026-12-24 Thu>\n")
    ("site.org" . "* TODO [#A] Terceira\n"))
  "Files whose queue has three tasks.")

(defun me-day-tests--here ()
  "Return the line at point of the selected window."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest me-day-keys-follow-the-grammar ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (with-current-buffer "*Day*"
      (should me/panel-mode)
      (dolist (key '(("RET" . me/panel-visit) ("o" . me/panel-visit-other)
                     ("SPC" . me/panel-preview) ("n" . me/panel-next-item)
                     ("p" . me/panel-previous-item) ("j" . me/panel-jump)
                     ("1" . me/day-open-queue) ("5" . me/day-open-queue)
                     ("x" . me/panel-verbs) ("g" . me/panel-refresh)
                     ("S" . me/panel-scope-set) ("q" . quit-window)
                     ("?" . me/panel-menu) ("d" . me/panel-task-deadline)))
        (should (equal (list (car key) (cdr key))
                       (list (car key) (key-binding (kbd (car key)))))))
      (should (eq 'me/day-open-mouse (key-binding [me-day-39 mouse-1])))
      (should (eq 'ignore (key-binding [me-day-39 down-mouse-1])))
      (should (eq me/panel-verb-menu 'me/day-verbs))
      (should (transient-get-suffix 'me/day-verbs "x"))
      (let ((last-command-event ?a)) ;. a key of no panel command here
        (should-error (me/panel-free-key) :type 'user-error)))))

(ert-deftest me-day-return-opens-the-first-of-the-queue ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (me/panel-visit)
    (should (string-suffix-p "Segunda" (me-day-tests--here)))))

(ert-deftest me-day-return-opens-the-event-in-progress ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme")))
    (me/day)
    (me/panel-visit)
    (should (string-suffix-p "Daily acme" (me-day-tests--here)))))

(ert-deftest me-day-number-opens-that-task ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((last-command-event ?5))
      (should-error (me/day-open-queue) :type 'user-error))
    (let ((last-command-event ?3))
      (me/day-open-queue))
    (should (string-suffix-p "Terceira" (me-day-tests--here)))))

(ert-deftest me-day-click-opens-the-target-of-its-area ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((target (get-buffer-create "*me-day-target*")))
      (unwind-protect
          (progn
            (setq me/day--targets (vector nil target))
            (me/day-open-mouse (list 'mouse-1 (list (selected-window) 'me-day-1 '(0 . 0) 0)))
            (should (eq target (current-buffer))))
        (kill-buffer target)))))

(ert-deftest me-day-hide-takes-the-task-out-of-the-panel ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((file (expand-file-name "loja.org" root)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _) (nth 1 choices))))
        (me/day-hide))
      (with-current-buffer "*Day*"
        (should-not (string-search "Primeira" (buffer-string)))
        (should (string-search "Segunda" (buffer-string))))
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal (cdr (assoc "loja.org" me-day-tests--three)) (buffer-string)))))))

;;; Selected item

(defconst me-day-tests--delivery ;> two tasks in the queue, one delivery, nothing that needs the user
  '(("loja.org" . "* Marco :milestone:\nDEADLINE: <2026-12-30 Wed>\n** TODO Primeira\n** TODO Segunda\n"))
  "Files of a queue of two and one delivery.")

(defun me-day-tests--selected ()
  "Return the title of the selected item of the panel, or nil."
  (cdr (buffer-local-value 'me/day--selected (get-buffer "*Day*"))))

(defun me-day-tests--marked ()
  "Return the rows of the text of the panel marked with `>'."
  (with-current-buffer "*Day*"
    (seq-filter (lambda (line) (string-prefix-p "> " line))
                (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n"))))

(ert-deftest me-day-n-goes-from-the-queue-to-the-deliveries ()
  (me-day-tests--with-panel me-day-tests--delivery
    (me/day)
    (cl-letf (((symbol-function 'me/day-data)
               (lambda (&rest _) (error "Moving must not read the files"))))
      (dotimes (_ 3) (me/panel-next-item)))
    (should (equal "Marco" (me-day-tests--selected)))
    (should (string-prefix-p "> Marco" (car (me-day-tests--marked))))
    (should (= 1 (length (me-day-tests--marked))))
    (me/panel-visit)
    (should (string-search "Marco" (me-day-tests--here)))))

(ert-deftest me-day-selection-goes-round ()
  (me-day-tests--with-panel me-day-tests--delivery
    (me/day)
    (me/panel-previous-item)
    (should (equal "Marco" (me-day-tests--selected)))
    (me/panel-next-item)
    (should (equal "Primeira" (me-day-tests--selected)))
    (me/panel-previous-item)
    (should (equal "Marco" (me-day-tests--selected)))))

(ert-deftest me-day-jumps-to-an-item-by-its-title ()
  (me-day-tests--with-panel me-day-tests--delivery
    (me/day)
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Segunda")))
      (me/panel-jump))
    (should (equal "Segunda" (me-day-tests--selected)))))

(ert-deftest me-day-opens-the-selected-item-else-the-current-one ()
  (me-day-tests--with-panel me-day-tests--delivery
    (me/day)
    (let ((panel (selected-window)))
      (me/panel-preview)
      (should (eq (selected-window) panel))
      (should (= 2 (length (window-list))))
      (me/panel-next-item)
      (me/panel-next-item)
      (me/panel-visit-other)
      (should-not (eq (selected-window) panel))
      (should (string-suffix-p "Segunda" (me-day-tests--here))))))

(ert-deftest me-day-selection-stays-when-the-minute-turns ()
  (me-day-tests--with-panel me-day-tests--delivery
    (me/day)
    (me/panel-next-item)
    (me/panel-next-item)
    (let ((me/day-now "10:43"))
      (me/day-refresh)
      (should (equal "Segunda" (me-day-tests--selected)))
      (me/day-refresh t)
      (should (equal "Segunda" (me-day-tests--selected))))))

(ert-deftest me-day-selection-drops-with-its-item ()
  (me-day-tests--with-panel me-day-tests--delivery
    (me/day)
    (me/panel-next-item)
    (with-current-buffer (find-file-noselect (expand-file-name "loja.org" root))
      (goto-char (point-min))
      (search-forward "TODO Primeira")
      (replace-match "DONE Primeira\nCLOSED: [2026-12-24 Thu 10:00]")
      (let ((inhibit-message t)) (save-buffer)))
    (me/panel-refresh)
    (should-not (me-day-tests--selected))
    (should-not (me-day-tests--marked))
    (me/panel-visit)
    (should (string-suffix-p "Segunda" (me-day-tests--here)))))

(ert-deftest me-day-hide-offers-the-selected-task ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (dotimes (_ 3) (me/panel-next-item))
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt _choices &rest rest) (setq offered (nth 4 rest)))))
        (me/day-hide))
      (should (equal "3. Terceira" offered)))))

;;; Timer

(defmacro me-day-tests--ticking (window minibuffer &rest body)
  "Run BODY counting redraws in `redraws'.
`get-buffer-window' answers WINDOW and `active-minibuffer-window'
MINIBUFFER."
  (declare (indent 2))
  `(let ((redraws 0))
     (cl-letf (((symbol-function 'me/panel--redraw) (lambda (&rest _) (cl-incf redraws)))
               ((symbol-function 'get-buffer-window) (lambda (&rest _) ,window))
               ((symbol-function 'active-minibuffer-window) (lambda () ,minibuffer))
               ((symbol-function 'input-pending-p) #'ignore))
       ,@body)))

(ert-deftest me-day-tick-redraws-only-a-shown-panel ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((window (selected-window)))
      (me-day-tests--ticking window nil
        (me/day--tick)
        (should (= 1 redraws)))
      (me-day-tests--ticking nil nil
        (me/day--tick)
        (should (= 0 redraws)))
      (me-day-tests--ticking window window
        (me/day--tick)
        (should (= 0 redraws))))))

(ert-deftest me-day-tick-stops-without-the-panel ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((timer me/day--timer))
      (should (memq timer timer-list))
      (kill-buffer "*Day*")
      (me/day--tick)
      (should-not me/day--timer)
      (should-not (memq timer timer-list)))))

(ert-deftest me-day-tick-keeps-an-error-to-itself ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (cl-letf (((symbol-function 'me/panel--redraw) (lambda (&rest _) (error "Broken"))))
      (let ((inhibit-message t)
            (debug-on-error nil)) ;. ERT sets it before Emacs 31, and `with-demoted-errors' then lets the error through
        (me/day--tick)))
    (should me/day--timer)))

(ert-deftest me-day-has-one-timer ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((timer me/day--timer))
      (me/day)
      (should (eq timer me/day--timer))
      (should (= 1 (cl-count 'me/day--tick timer-list :key #'timer--function))))))

;;; Scenarios of the specs

(ert-deftest me-day-first-drawing-fits-under-the-header ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (with-current-buffer "*Day*"
      (should (= me/day--height (window-body-height (get-buffer-window) t))))))

(ert-deftest me-day-refresh-touches-no-other-buffer ()
  (with-temp-buffer
    (insert "* TODO Não apagar\n")
    (should-error (me/day-refresh t) :type 'user-error)
    (should (equal "* TODO Não apagar\n" (buffer-string)))))

(ert-deftest me-day-without-anything-still-opens ()
  (me-day-tests--with-panel '(("loja.org" . "#+TITLE: loja\n"))
    (me/day)
    (with-current-buffer "*Day*"
      (should (string-search "10:42" (buffer-string)))
      (should (string-search "Sem mais eventos hoje" (buffer-string))))))

(ert-deftest me-day-clock-moves-with-the-minute ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (with-current-buffer "*Day*"
      (should (string-search "10:42" (buffer-string)))
      (setq me/day-now "10:43")
      (me/day-refresh)
      (should (string-search "10:43" (buffer-string)))
      (should-not (string-search "10:42" (buffer-string))))))

(ert-deftest me-day-redraws-when-the-scope-changes ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme"))
                              ("globex.org" . ,(me-day-tests--company "globex")))
    (me/day)
    (switch-to-buffer "*scratch*")
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "globex")))
      (me/panel-scope-set))
    (with-current-buffer "*Day*"
      (should (string-search "Urgente globex" (buffer-string)))
      (should-not (string-search "acme" (buffer-string))))))

(ert-deftest me-day-redraws-after-a-change-of-height ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((asked 0))
      (cl-letf (((symbol-function 'me/panel--redraw-soon) (lambda (&rest _) (cl-incf asked))))
        (me/day--refit (selected-window))
        (should (= 0 asked))
        (setq me/day--height (1+ me/day--height))
        (me/day--refit (selected-window))
        (should (= 1 asked))))))

(ert-deftest me-day-redraws-a-stale-panel-shown-again ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (let ((asked 0))
      (cl-letf (((symbol-function 'me/panel--redraw-soon) (lambda (&rest _) (cl-incf asked))))
        (me/day--refit (selected-window))
        (should (= 0 asked))
        (let ((me/day-now "11:30"))
          (me/day--refit (selected-window)))
        (should (= 1 asked))
        (let ((me/dashboard-today "2026-12-25"))
          (me/day--refit (selected-window)))
        (should (= 2 asked))))))

(ert-deftest me-day-follows-the-theme ()
  (me-day-tests--with-panel me-day-tests--three
    (me/day)
    (should (memq 'me/panel--theme-changed enable-theme-functions))
    (cl-letf (((symbol-function 'face-background) (lambda (&rest _) "#ffffff"))
              ((symbol-function 'face-foreground) (lambda (&rest _) "#000000")))
      (should (equal "#ffffff" (plist-get (me/day-colors) :bg)))
      (should (equal "#000000" (plist-get (me/day-colors) :fg))))))

(ert-deftest me-day-areas-carry-the-whole-title ()
  (should (equal '(((rect . ((1 . 2) . (4 . 6))) me-day-0 (help-echo "Título inteiro" pointer hand)))
                 (me/day--map '((1 2 3 4 nil "Título inteiro"))))))

;;; OpenSpec rows and the next action

(defun me-day-tests--waiting-store (questions changes)
  "Return what the cockpit holds with QUESTIONS questions and CHANGES changes."
  (list :questions (cl-loop for i from 1 to questions
                            collect (list :id (format "Q%d" i) :owner "fa"
                                          :title (format "Pergunta %d" i)))
        :changes (cl-loop for i from 1 to changes
                          collect (list :change (format "c%d" i) :open (list (list :id "1.1"))))))

(ert-deftest me-day-needs-openspec-between-waiting-and-finished ()
  (me-day-tests--with '(("loja.org" . "* WAIT Resposta do fornecedor\n"))
    (let ((buffer (current-buffer))
          (me/spec-store root))
      (me-day-tests--with-agents
          (list (list :buffer buffer :dir "/tmp/checkout-v2/" :state 'waiting)
                (list :buffer (get-buffer-create "*Messages*") :dir "/tmp/relatorios" :state 'finished))
          nil
        (cl-flet ((rows (questions changes)
                    (cl-letf (((symbol-function 'me/spec-cockpit-waiting)
                               (lambda () (me-day-tests--waiting-store questions changes))))
                      (mapcar (lambda (need)
                                (list (plist-get need :title) (plist-get need :count)
                                      (plist-get need :target)))
                              (plist-get (me/day-data) :needs)))))
          (should (equal `(("checkout-v2" nil ,buffer)
                           ("36 perguntas" 36 (decide . question))
                           ("40 changes" 40 (decide . change))
                           ("relatorios" nil ,(get-buffer "*Messages*")))
                         (seq-take (rows 36 40) 4)))
          (should (equal "Resposta do fornecedor" (car (nth 4 (rows 36 40)))))
          (should (equal '("checkout-v2" "1 pergunta" "1 change" "relatorios" "Resposta do fornecedor")
                         (mapcar #'car (rows 1 1))))
          (should (equal '("checkout-v2" "relatorios" "Resposta do fornecedor")
                         (mapcar #'car (rows 0 0)))))))))

(defmacro me-day-tests--with-queue (questions changes late inbox &rest body)
  "Run BODY with QUESTIONS, CHANGES, LATE tasks and INBOX captures waiting."
  (declare (indent 4))
  `(me-day-tests--with
       (list (cons "loja.org" (mapconcat (lambda (i) (format "* TODO Atrasada %d\nSCHEDULED: <2026-12-01 Tue>\n" i))
                                         (number-sequence 1 ,late) ""))
             (cons "inbox.org" (mapconcat (lambda (i) (format "* INBOX Captura %d\n" i))
                                          (number-sequence 1 ,inbox) "")))
     (make-directory (expand-file-name "agenda" root))
     (rename-file (expand-file-name "inbox.org" root) (expand-file-name "agenda/inbox.org" root))
     (setq org-agenda-files (list (expand-file-name "loja.org" root)
                                  (expand-file-name "agenda/inbox.org" root))
           org-todo-keywords '((sequence "INBOX" "TODO" "NEXT" "WAIT" "|" "DONE" "CANCELED")))
     (let ((me/spec-store root))
       (cl-letf (((symbol-function 'me/spec-cockpit-waiting)
                  (lambda () (me-day-tests--waiting-store ,questions ,changes))))
         ,@body))))

(ert-deftest me-day-needs-counts-what-the-decision-panel-shows ()
  (me-day-tests--with-queue 36 40 4 64
    (let* ((data (me/day-data))
           (needs (plist-get data :needs)))
      (should (equal '("36 perguntas" "40 changes" "4 atrasados" "64 no Inbox")
                     (mapcar (lambda (n) (plist-get n :title)) needs)))
      (should (= 144 (apply #'+ (mapcar (lambda (n) (plist-get n :count)) needs))))
      (should (= 144 (length (me/day-decisions))))
      (should-not (plist-member data :inbox))
      (should-not (string-match-p "Inbox: " (me/day--text data))))
    (me/day--hide (plist-get (car (me/day-decisions)) :key))
    (setq me/day--model nil)
    (should (= 144 (apply #'+ (mapcar (lambda (n) (plist-get n :count))
                                      (plist-get (me/day-data) :needs)))))))

(ert-deftest me-day-inbox-row-and-no-next ()
  (me-day-tests--with-queue 0 0 1 20
    (let ((data (me/day-data)))
      (should (member "20 no Inbox" (mapcar (lambda (n) (plist-get n :title)) (plist-get data :needs))))
      (should (= 1 (length (plist-get data :queue))))
      (should (plist-get data :no-next)))))

(ert-deftest me-day-click-and-ret-on-a-count-open-that-kind ()
  (me-day-tests--with-queue 2 0 1 3
    (let ((inhibit-message t))
      (require 'me-day-decide)
      (unwind-protect
          (cl-letf (((symbol-function 'me/spec--item-markdown) (lambda (_) "Bloco")))
           (save-window-excursion
            (dolist (open (list (lambda () (execute-kbd-macro (kbd "RET")))
                                (lambda ()
                                  (let ((number (seq-position me/day--targets '(decide . question))))
                                    (me/day-open-mouse
                                     (list 'mouse-1 (list (selected-window)
                                                          (intern (format "me-day-%d" number))
                                                          '(0 . 0) 0)))))))
              (me/day)
              (me/day--select (cons '(decide . question) "2 perguntas"))
              (funcall open)
              (should (equal (buffer-name) "*Zerar*"))
              (should (equal (plist-get me/decide--item :title) "Pergunta 1"))
              (should (seq-every-p (lambda (item) (eq (plist-get item :kind) 'question))
                                   me/decide--queue))
              (kill-buffer "*Zerar*"))))
        (dolist (name '("*Zerar*" "*Day*"))
          (when (get-buffer name) (kill-buffer name)))))))

(ert-deftest me-day-needs-without-openspec-has-no-row-and-no-error ()
  (me-day-tests--with '(("loja.org" . "* TODO Um\n"))
    (cl-letf (((symbol-function 'me/spec-cockpit-waiting)
               (lambda () (error "The store is broken"))))
      (dolist (store (list nil (expand-file-name "none" root) root))
        (let ((me/spec-store store)
              (debug-on-error nil) ;. ERT before 31 binds it, and `with-demoted-errors' would let the error through
              (inhibit-message t)
              (me/day--model nil))
          (should-not (plist-get (me/day-data) :needs)))))))

(ert-deftest me-day-says-when-no-project-has-a-next ()
  (me-day-tests--with '(("loja.org" . "* TODO Um\n") ("site.org" . "* TODO Dois\n"))
    (let ((data (me/day-data)))
      (should (plist-get data :no-next))
      (should (string-search "sem NEXT" (me/day--text data)))))
  (me-day-tests--with '(("loja.org" . "* NEXT Um\n") ("site.org" . "* TODO Dois\n"))
    (let ((data (me/day-data)))
      (should-not (plist-get data :no-next))
      (should-not (string-search "sem NEXT" (me/day--text data)))))
  (me-day-tests--with '()
    (should-not (plist-get (me/day-data) :no-next))))

;;; The task keys

(defmacro me-day-tests--acting (&rest body)
  "Run BODY with the priority and state menus answered: A and DONE."
  (declare (indent 0))
  `(let ((priority (symbol-function 'org-priority))
         (todo (symbol-function 'org-todo)))
     (cl-letf (((symbol-function 'org-priority)
                (lambda (&rest _) (interactive) (funcall priority ?A)))
               ((symbol-function 'org-todo)
                (lambda (&rest _) (interactive) (funcall todo "DONE"))))
       (let ((inhibit-message t))
         ,@body))))

(defun me-day-tests--select (title)
  "Select the item TITLE of the panel."
  (me/day--select (or (seq-find (lambda (item) (equal (cdr item) title))
                                (me/day--items me/day--data))
                      (error "No item %s in %S" title (me/day--items me/day--data)))))

(defun me-day-tests--contents (file)
  "Return the text of FILE on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest me-day-task-keys-need-a-selected-task ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme")))
    (me/day)
    (with-current-buffer "*Day*"
      (let ((file (expand-file-name "acme.org" root)))
        (me-day-tests--acting
          (should (string-search "Selecione"
                                 (cadr (should-error (me/panel-task-priority) :type 'user-error))))
          (me-day-tests--select "Revisão acme")
          (should (string-search "calendário"
                                 (cadr (should-error (me/panel-task-priority) :type 'user-error)))))
        (setq me/day--selected (cons (current-buffer) "agente"))
        (should (string-search "Não há task"
                               (cadr (should-error (me/panel-task-priority) :type 'user-error))))
        (should (equal (me-day-tests--contents file) (me-day-tests--company "acme")))))))

(ert-deftest me-day-task-keys-act-on-queue-milestone-and-needs ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme")))
    (me/day)
    (with-current-buffer "*Day*"
      (let ((file (expand-file-name "acme.org" root)))
        (me-day-tests--acting
          (dolist (title '("Marco acme" "Espera acme" "Urgente acme"))
            (me-day-tests--select title)
            (me/panel-task-priority)))
        (dolist (line '("* TODO [#A] Urgente acme" "* WAIT [#A] Espera acme" "* [#A] Marco acme"))
          (should (string-search line (me-day-tests--contents file))))))))

(ert-deftest me-day-closed-task-leaves-the-queue ()
  (me-day-tests--with-panel `(("acme.org" . ,(me-day-tests--company "acme")))
    (me/day)
    (with-current-buffer "*Day*"
      (me-day-tests--select "Urgente acme")
      (me-day-tests--acting (me/panel-task-state))
      (should (string-search "* DONE [#A] Urgente acme"
                             (me-day-tests--contents (expand-file-name "acme.org" root))))
      (should-not (seq-find (lambda (task) (equal (plist-get task :title) "Urgente acme"))
                            (plist-get me/day--data :queue)))
      (should-not me/day--selected))))

(provide 'me-day-tests)
;;; me-day-tests.el ends here
