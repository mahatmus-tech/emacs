;;; me-board-tests.el --- Tests for me-board -*- lexical-binding: t -*-

;; Run:  make test

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-board)

(defvar me-board-tests--opened nil
  "The URLs passed to `browse-url' during a test.")

(defmacro me-board-tests--with-root (&rest body)
  "Run BODY in a temp org root with a work file, its archive and a home file.
Bind `root'.  The second sprint starts today, so yesterday is the previous one.
`me/org-file' resolves under the root and `browse-url' only records."
  (declare (indent 0))
  `(let* ((root (make-temp-file "me-board" t))
          (stamp (lambda (days)
                   (let ((system-time-locale "C"))
                     (format-time-string "%Y-%m-%d %a" (time-add nil (days-to-time days))))))
          (me/org-sprint-start (substring (funcall stamp -14) 0 10))
          (me/board-directory (expand-file-name "out/" root))
          (me/board-task-html-themes '(("acme" . "acme-theme")))
          (org-id-locations-file (expand-file-name "ids" root))
          (org-id-locations nil)
          (org-inhibit-startup t)
          (org-export-use-babel nil)
          (org-todo-keywords '((sequence "TODO" "NEXT" "WAIT" "|" "DONE" "CANCELED")))
          (org-agenda-files nil)
          (me-board-tests--opened nil))
     (unwind-protect
         (cl-letf (((symbol-function 'me/org-file)
                    (lambda (rel) (expand-file-name rel root)))
                   ((symbol-function 'browse-url)
                    (lambda (url &rest _) (push url me-board-tests--opened))))
           (make-directory (expand-file-name "agenda" root) t)
           (make-directory (expand-file-name "roam" root) t)
           (with-temp-file (expand-file-name "agenda/work.org" root)
             (insert "#+PROPERTY: TASK_PROFILE acme\n#+FILETAGS: :agenda:pay:\n#+TODO: TODO NEXT WAIT | DONE CANCELED\n\n* Inbox\n"
                     "** NEXT Em andamento :renovacao:\nDEADLINE: <" (funcall stamp 3) ">\n"
                     ":PROPERTIES:\n:ID:       head-1\n:TASK_REF: ID-7\n:TASK_URL: https://example.org/7\n"
                     ":TASK_MR: https://example.org/mr/1\n:TASK_FILE: roam/t-um.org\n:END:\n"
                     "** TODO Sem data\n"
                     "** DONE Fechada hoje\nCLOSED: [" (funcall stamp 0) " 09:00]\n"
                     "** Sem estado\n"))
           (with-temp-file (expand-file-name "agenda/work.org_archive" root)
             (insert "#+TODO: TODO NEXT WAIT | DONE CANCELED\n\n* DONE Arquivada ontem\nCLOSED: [" (funcall stamp -1) " 08:00]\n"
                     ":PROPERTIES:\n:ARCHIVE_ITAGS: agenda pay\n:END:\n"))
           (with-temp-file (expand-file-name "agenda/home.org" root)
             (insert "* TODO Pessoal\n"))
           (with-temp-file (expand-file-name "roam/t-um.org" root)
             (insert ":PROPERTIES:\n:ID:       file-1\n:TASK_SOURCE: head-1\n:END:\n#+title: Em andamento\n\n"
                     "* Task\nTexto da task.\n\n* Log\n- [2026-11-24 Tue] Task criada.\n"))
           (setq org-agenda-files (mapcar (lambda (name) (expand-file-name (concat "agenda/" name) root))
                                          '("work.org" "home.org")))
           ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b) (string-prefix-p root (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (when (get-buffer "*Board*") (kill-buffer "*Board*"))
       (delete-directory root t))))

(defun me-board-tests--titles (cards)
  "Return the titles of CARDS."
  (mapcar (lambda (card) (plist-get card :title)) cards))

(ert-deftest me-board-cards-come-from-work-files-and-archives ()
  (me-board-tests--with-root
    (let* ((cards (me/board-cards))
           (first (car cards)))
      (should (equal (me-board-tests--titles cards)
                     '("Em andamento" "Sem data" "Fechada hoje" "Arquivada ontem")))
      (should (equal (plist-get first :state) "NEXT"))
      (should (equal (plist-get first :ref) "ID-7"))
      (should (equal (plist-get first :profile) "acme"))
      (should (equal (plist-get first :task-file) "roam/t-um.org"))
      (should (equal (plist-get first :tags) '("pay" "renovacao")))
      (should (equal (plist-get first :date) (plist-get first :deadline)))
      (should (equal (plist-get (nth 3 cards) :tags) '("pay")))
      (should (plist-get (nth 3 cards) :done)))))

(ert-deftest me-board-filters-select-cards ()
  (me-board-tests--with-root
    (let* ((cards (me/board-cards))
           (today (format-time-string "%Y-%m-%d"))
           (pass (lambda (&rest filters)
                   (me-board-tests--titles
                    (seq-filter (lambda (card) (me/board--match-p card filters)) cards)))))
      (should (equal (funcall pass) (me-board-tests--titles cards)))
      (should (equal (funcall pass :sprint 0) '("Em andamento" "Sem data" "Fechada hoje")))
      (should (equal (funcall pass :sprint -1) '("Arquivada ontem")))
      (should (equal (funcall pass :state "DONE") '("Fechada hoje" "Arquivada ontem")))
      (should (equal (funcall pass :tag "renovacao") '("Em andamento")))
      (should (equal (funcall pass :from today) '("Em andamento" "Fechada hoje")))
      (should (equal (funcall pass :to today) '("Fechada hoje" "Arquivada ontem")))
      (should (equal (funcall pass :from today :to today) '("Fechada hoje")))
      (should (equal (funcall pass :text "id-7") '("Em andamento")))
      (should (equal (funcall pass :text "FECHADA") '("Fechada hoje")))
      (should (equal (funcall pass :sprint 0 :state "DONE") '("Fechada hoje"))))))

(ert-deftest me-board-sprint-range-rolls-from-the-start ()
  (let ((me/org-sprint-start "2020-01-06")
        (me/dashboard-today "2020-01-21"))
    (should (equal (me/board--sprint-range 0) '("2020-01-20" . "2020-02-02")))
    (should (equal (me/board--sprint-range -1) '("2020-01-06" . "2020-01-19")))
    (should (equal (me/board--sprint-range -2) '("2019-12-23" . "2020-01-05")))
    (should (equal (me/board--sprint-of '(:done t :date "2019-12-24")) -2))
    (should (equal (me/board--sprint-of '(:done t :date "2020-01-20")) 0))
    (should (equal (me/board--sprint-of '(:done nil :date "2019-12-24")) 0))
    (should-not (me/board--sprint-of '(:done t)))
    (should (equal (me/board--sprints '((:done t :date "2019-12-24") (:done t :date "2019-11-01")))
                   '(0 -2 -6))))
  (let ((me/org-sprint-start nil))
    (should-not (me/board--sprint-range 0))))

(ert-deftest me-board-buffer-shows-lanes-and-filters ()
  (me-board-tests--with-root
    (me/board)
    (set-buffer "*Board*")
    (should (derived-mode-p 'me/board-mode))
    (should buffer-read-only)
    (let ((text (buffer-string)))
      (should (string-match-p ;. the totals and the filters are in the header line
               "\\` Board   \\? teclas   [0-9-]+   sprint [0-9-]+ → [0-9-]+   3 tasks · abertas 2 · fechadas 1   Filtros: sprint=atual\\'"
               header-line-format))
      (should (string-prefix-p "TODO  1\n" text)) ;. the first keyword, with no blank line above it
      (should (string-match-p "^NEXT  1\n  work  1\n    ID-7     Em andamento [0-9][0-9]-[0-9][0-9] · em 3d renovacao$" text))
      (should (string-match-p "^TODO  1\n  work  1\n    ·        Sem data *$" text))
      (should (string-suffix-p "\n\nvazios: WAIT · CANCELED\n" text)) ;. the empty states are one line at the end
      (should-not (string-match-p "^WAIT " text))
      (should-not (string-match-p "Arquivada ontem" text)))
    (me/board-sprint-previous)
    (should (string-match-p "   Filtros: sprint=anterior\\'" header-line-format))
    (should (string-match-p "^DONE  1\n  work  1\n    ·        Arquivada ontem" (buffer-string)))
    (should-error (me/board-sprint-previous) :type 'user-error)
    (me/board-sprint-next)
    (should (string-match-p "   Filtros: sprint=atual\\'" header-line-format))
    (should-error (me/board-sprint-next) :type 'user-error)
    (let ((labels (mapcar #'car (me/board--sprint-choices (me/board-cards)))))
      (should (equal (length labels) 3))
      (should (string-match-p "^atual · [0-9-]+ → [0-9-]+ · 3 tasks$" (nth 0 labels)))
      (should (string-match-p "^[0-9-]+ → [0-9-]+ · 1 tasks$" (nth 1 labels)))
      (should (equal (nth 2 labels) "todas"))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (nth 1 labels))))
        (me/board-filter-sprint))
      (should (string-match-p "   Filtros: sprint=anterior\\'" header-line-format))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
        (me/board-filter-sprint))
      (should (string-match-p "   Filtros: nenhum\\'" header-line-format)))
    (me/board-filter-clear)
    (should (string-match-p "   Filtros: nenhum\\'" header-line-format))
    (should (string-match-p "^DONE  2$" (buffer-string)))
    (goto-char (point-min))
    (search-forward "Em andamento")
    (me/board-visit)
    (should (equal (file-name-nondirectory buffer-file-name) "t-um.org"))))

(ert-deftest me-board-export-writes-the-board-and-the-task-pages ()
  (me-board-tests--with-root
    (let* ((page (me/board-export))
           (html (with-temp-buffer (insert-file-contents page) (buffer-string)))
           (task (expand-file-name "tasks/roam/t-um.html" me/board-directory)))
      (should (equal page (expand-file-name "board.html" me/board-directory)))
      (should (equal me-board-tests--opened (list (concat "file://" page))))
      (should (string-match-p "class=\"mb-lane\" data-state=\"NEXT\" style=\"--c:#3f8fe0\"><h3>NEXT <span class=\"mb-count\">1</span>" html))
      (should (string-match-p "data-sprint=\"0\" data-tags=\"pay renovacao\" data-date=\"[0-9-]+\"" html))
      (should (string-match-p "<a href=\"https://example.org/7\">ID-7</a>" html))
      (should (string-match-p "<a href=\"tasks/roam/t-um.html\">Em andamento</a>" html))
      (should (string-match-p "<a class=\"mb-mr\" href=\"https://example.org/mr/1\">MR</a>" html))
      (should (string-match-p "<span class=\"mb-project\">work</span>" html))
      (should (string-match-p "<span class=\"mb-tag\">renovacao</span>" html))
      (should-not (string-match-p "<span class=\"mb-tag\">pay</span>" html))
      (should (string-match-p "data-sprint=\"-1\" data-tags=\"pay\"" html))
      (should (string-match-p "<option value=\"0\" selected>atual: [0-9-]+ a [0-9-]+</option><option value=\"-1\">[0-9-]+ a [0-9-]+</option><option value=\"\">todas</option>" html))
      (should (string-match-p "class=\"mb-prev\"" html))
      (should (string-match-p "<option>renovacao</option>" html))
      (should-not (string-match-p "Pessoal\\|Sem estado" html))
      (should (file-exists-p task))
      (should (string-match-p "Texto da task" (with-temp-buffer (insert-file-contents task) (buffer-string)))))))

(ert-deftest me-board-same-file-name-in-two-subjects-gives-two-pages ()
  (me-board-tests--with-root
    (dolist (subject '("work/acme" "carreira/x"))
      (let ((file (format "roam/%s/tasks/2026/11/2026-11-24_x.org" subject)))
        (make-directory (file-name-directory (expand-file-name file root)) t)
        (write-region (format "Texto de %s.\n" subject) nil (expand-file-name file root) nil 'silent)
        (write-region (format "** TODO Task de %s\n:PROPERTIES:\n:TASK_FILE: %s\n:END:\n" subject file) nil
                      (expand-file-name "agenda/work.org" root) t 'silent)))
    (let ((html (with-temp-buffer (insert-file-contents (me/board-export)) (buffer-string))))
      (dolist (subject '("work/acme" "carreira/x"))
        (let ((page (format "tasks/roam/%s/tasks/2026/11/2026-11-24_x.html" subject)))
          (should (string-search (format "<a href=\"%s\">Task de %s</a>" page subject) html))
          (should (string-search (format "Texto de %s" subject)
                                 (with-temp-buffer
                                   (insert-file-contents (expand-file-name page me/board-directory))
                                   (buffer-string)))))))))

(ert-deftest me-task-html-works-on-the-heading-and-in-the-task-file ()
  (me-board-tests--with-root
    (let ((task (expand-file-name "tasks/roam/t-um.html" me/board-directory))
          (source (expand-file-name "roam/t-um.org" root)))
      (find-file (expand-file-name "agenda/work.org" root))
      (org-id-update-id-locations (list buffer-file-name) t)
      (goto-char (point-min))
      (search-forward "Em andamento")
      (should (equal (me/task-html) task))
      (should (file-exists-p task))
      (delete-file task)
      (find-file source)
      (should (equal (me/task-html) task))
      (should (file-exists-p task))
      (should-not (buffer-modified-p))
      (should (= 2 (length me-board-tests--opened)))
      (find-file (expand-file-name "agenda/work.org" root))
      (goto-char (point-min))
      (search-forward "Sem data")
      (should-error (me/task-html) :type 'user-error))))

(ert-deftest me-board-keys-follow-the-grammar ()
  "The board takes no shared key and its own are behind x and /."
  (map-keymap-internal ;. the mode's own keys, not those of its parent
   (lambda (event _command)
     (should-not (keymap-lookup me/panel-mode-map (key-description (vector event)))))
   me/board-mode-map)
  (dolist (key '("/" "k" "t" "s" "d" "[" "]")) ;. the filters, under the letter they had
    (should (transient-get-suffix 'me/board-filters key)))
  (dolist (key '("h" "e"))
    (should (transient-get-suffix 'me/board-verbs key)))
  (with-temp-buffer
    (me/board-mode)
    (pcase-dolist (`(,key . ,command)
                   '(("RET" . me/panel-visit) ("g" . me/panel-refresh) ("q" . quit-window)
                     ("?" . me/panel-menu) ("/" . me/panel-filter) ("x" . me/panel-verbs)
                     ("c" . me/panel-clear) ("[" . me/board-sprint-previous)
                     ("]" . me/board-sprint-next) ("h" . me/panel-free-key)
                     ("e" . me/panel-answer) ("k" . me/panel-free-key)
                     ("t" . me/panel-task-state) ("s" . me/panel-task-schedule)
                     ("d" . me/panel-task-deadline) ("D" . me/panel-free-key))) ;. D is now v d
      (should (equal (list key (key-binding (kbd key))) (list key command))))
    (should (eq me/panel-filter-menu 'me/board-filters))
    (should (eq me/panel-verb-menu 'me/board-verbs))
    (should (eq me/panel-clear-function 'me/board-filter-clear))
    (let ((last-command-event ?k))
      (should (equal (cadr (should-error (me/panel-free-key) :type 'user-error))
                     "k: agora é / k, estado")))))

(ert-deftest me-board-opens-here-or-beside ()
  "A card without a task file opens its heading with RET and with o."
  (me-board-tests--with-root
    (save-window-excursion
      (delete-other-windows)
      (me/board)
      (switch-to-buffer "*Board*")
      (goto-char (point-min))
      (search-forward "Sem data")
      (me/panel-visit)
      (should (= (length (window-list)) 1))
      (should (equal (file-name-nondirectory buffer-file-name) "work.org"))
      (should (looking-at-p "\\*\\* TODO Sem data"))
      (switch-to-buffer "*Board*")
      (me/panel-visit-other)
      (should (= (length (window-list)) 2))
      (should (get-buffer-window "*Board*"))
      (should (equal (file-name-nondirectory buffer-file-name) "work.org"))
      (should (looking-at-p "\\*\\* TODO Sem data")))))

(ert-deftest me-board-filter-keeps-point-on-its-task ()
  "A filter that removes lines above point keeps point on its task."
  (me-board-tests--with-root
    (me/board)
    (set-buffer "*Board*")
    (goto-char (point-min))
    (search-forward "Em andamento")
    (beginning-of-line)
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "NEXT")))
      (me/board-filter-state)) ;. the TODO lane above it goes away
    (should (looking-at-p "    ID-7     Em andamento"))))

(ert-deftest me-board-period-reads-org-dates ()
  "A side of the period is a date as Org reads one; empty leaves it open."
  (should (equal (me/board--read-day "") ""))
  (should (equal (me/board--read-day "  ") ""))
  (should (equal (me/board--read-day "2026-12-01") "2026-12-01"))
  (should (equal (me/board--read-day "+0d") (format-time-string "%Y-%m-%d")))
  (should (equal (me/board--read-day "01-01") (format-time-string "%Y-01-01")))) ;. this year, also when the day is past

(ert-deftest me-board-scope-keeps-only-its-cards ()
  "Under a scope the board and its page hold the cards of that scope only."
  (me-board-tests--with-root
    (write-region "** TODO Do desafio\n:PROPERTIES:\n:TASK_PROFILE: globex\n:END:\n" nil
                  (expand-file-name "agenda/work.org" root) t 'silent)
    (let ((me/panel-scope nil))
      (should (equal (mapcar (lambda (card) (plist-get card :scope)) (me/board-cards))
                     '("acme" "acme" "acme" "globex" "acme"))) ;. the archived one falls back to the profile of work.org
      (should (equal (me/board--sprints (me/board-cards)) '(0 -1)))
      (setq me/panel-scope "globex")
      (should (equal (me-board-tests--titles (me/board-cards)) '("Do desafio")))
      (should (equal (me/board--sprints (me/board-cards)) '(0)))
      (let ((html (with-temp-buffer (insert-file-contents (me/board-export)) (buffer-string))))
        (should (string-match-p "escopo: globex" html))
        (should (string-match-p "Do desafio" html))
        (should-not (string-match-p "Em andamento\\|Sem data\\|Fechada hoje\\|Arquivada ontem" html)))
      (me/board)
      (set-buffer "*Board*")
      (me/board-filter-clear)
      (should (equal me/panel-scope "globex"))
      (should (string-match-p "escopo: globex" header-line-format))
      (should (string-match-p "Do desafio" (buffer-string)))
      (should-not (string-match-p "Sem data" (buffer-string))))))

;;; Header counts

(ert-deftest me-board-header-counts-inbox-and-cancelled-apart ()
  "The inbox has no cards, so the header says it; a cancelled card is not closed."
  (me-board-tests--with-root
    (let ((inbox (expand-file-name "agenda/inbox.org" root))
          (header (lambda ()
                    (me/board)
                    (with-current-buffer "*Board*" header-line-format))))
      (let ((text (funcall header)))
        (should (string-search "abertas 2 · fechadas 1   Filtros" text))
        (should-not (string-search "Inbox" text))
        (should-not (string-search "canceladas" text)))
      (with-temp-file inbox
        (insert "#+TODO: INBOX TODO | DONE\n\n* INBOX Um\n* TODO Dois\n* DONE Três\n"))
      (with-current-buffer (find-file-noselect (expand-file-name "agenda/work.org" root))
        (goto-char (point-max))
        (insert "** CANCELED Largada\nCLOSED: " (format-time-string "[%Y-%m-%d 09:00]") "\n")
        (let ((inhibit-message t)) (save-buffer)))
      (setq org-agenda-files (append org-agenda-files (list inbox)))
      (let ((text (funcall header)))
        (should (string-search "4 tasks · abertas 2 · fechadas 1 · canceladas 1 · 2 no Inbox   " text))))))

;;; The task keys

(defmacro me-board-tests--with-board (&rest body)
  "Run BODY in the `*Board*' buffer of `me-board-tests--with-root'."
  (declare (indent 0))
  `(me-board-tests--with-root
     (let ((me/panel-scope nil))
       (unwind-protect
           (with-current-buffer (get-buffer-create "*Board*")
             (me/board-mode)
             (me/board-refresh)
             (let ((priority (symbol-function 'org-priority))
                   (todo (symbol-function 'org-todo)))
               (cl-letf (((symbol-function 'org-priority) ;. the answer of the menu
                          (lambda (&rest _) (interactive) (funcall priority ?A)))
                         ((symbol-function 'org-todo)
                          (lambda (&rest _) (interactive) (funcall todo "DONE"))))
                 (let ((inhibit-message t))
                   ,@body))))
         (kill-buffer "*Board*")))))

(defun me-board-tests--goto (title)
  "Put point on the card of TITLE."
  (goto-char (point-min))
  (search-forward title)
  (beginning-of-line))

(defun me-board-tests--disk (name)
  "Return the text of the file NAME under `me/org-file'."
  (with-temp-buffer (insert-file-contents (me/org-file name)) (buffer-string)))

(ert-deftest me-board-task-key-writes-the-heading-not-the-task-file ()
  (me-board-tests--with-board
    (let ((task-file (me-board-tests--disk "roam/t-um.org")))
      (me-board-tests--goto "Em andamento")
      (should (equal (mapcar #'car (funcall me/panel-task-function)) '("Em andamento")))
      (me/panel-task-priority)
      (should (string-search "** NEXT [#A] Em andamento" (me-board-tests--disk "agenda/work.org")))
      (should (equal (me-board-tests--disk "roam/t-um.org") task-file)))))

(ert-deftest me-board-task-that-moved-takes-a-second-press ()
  (me-board-tests--with-board
    (let ((file (me/org-file "agenda/work.org")))
      (me-board-tests--goto "Sem data")
      (write-region (string-replace "* Inbox\n" "* Inbox\n** TODO Chegou antes\n"
                                    (me-board-tests--disk "agenda/work.org"))
                    nil file nil 'silent)
      (set-file-times file (time-add nil 5))
      (let ((error (should-error (me/panel-task-priority) :type 'user-error)))
        (should (string-search "mudou de lugar" (cadr error))))
      (should-not (string-search "[#A]" (me-board-tests--disk "agenda/work.org")))
      (me-board-tests--goto "Sem data")
      (me/panel-task-priority)
      (should (string-search "** TODO [#A] Sem data" (me-board-tests--disk "agenda/work.org"))))))

(ert-deftest me-board-point-stays-when-the-card-leaves-its-lane ()
  (me-board-tests--with-board
    (me-board-tests--goto "Sem data")
    (let ((line (line-number-at-pos)))
      (me/panel-task-state)
      (should (= (line-number-at-pos) line))
      (should (string-search "** DONE Sem data" (me-board-tests--disk "agenda/work.org"))))))

;;; Marks

(defun me-board-tests--marked-lines ()
  "Return the lines of the board that have the dot of a mark."
  (mapcar (lambda (overlay)
            (save-excursion
              (goto-char (overlay-start overlay))
              (string-trim (buffer-substring-no-properties (point) (line-end-position)))))
          (seq-sort-by #'overlay-start #'< ;. `sort' takes :key only from Emacs 30 on
                       (seq-filter (lambda (overlay) (overlay-get overlay 'me/panel-mark))
                                   (overlays-in (point-min) (point-max))))))

(ert-deftest me-board-marks-survive-a-refresh-and-leave-with-the-card ()
  (me-board-tests--with-root
    (me/board)
    (set-buffer "*Board*")
    (dolist (title '("Em andamento" "Sem data"))
      (goto-char (point-min))
      (search-forward title)
      (me/panel-mark))
    (me/panel-refresh)
    (should (= (length (me-board-tests--marked-lines)) 2))
    (should (string-search "2 marcadas" header-line-format))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "NEXT")))
      (me/board-filter-state))
    (should (equal (mapcar #'car me/panel--marks) '("Em andamento")))
    (should (string-search "1 marcada " header-line-format))
    ;; the card that left is not touched by an action
    (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) "2026-12-30"))
              ((symbol-function 'read-string) (lambda (&rest _) "")))
      (let ((inhibit-message t)) (me/panel-task-schedule)))
    (let ((text (with-temp-buffer
                  (insert-file-contents (expand-file-name "agenda/work.org" root))
                  (buffer-string))))
      (should (string-match-p "Em andamento.*\n.*SCHEDULED: <2026-12-30" text))
      (should-not (string-match-p "Sem data\nSCHEDULED" text)))
    (should-not (me-board-tests--marked-lines))))

;;; Empty states and the title column

(defun me-board-tests--board (&rest filters)
  "Draw the board with FILTERS in `*Board*' and return its text."
  (setq me/board--filters filters)
  (me/board-refresh)
  (buffer-string))

(ert-deftest me-board-headings-and-names-have-the-panel-faces ()
  "A state has the face of every section heading, a project that of a name."
  (me-board-tests--with-board
    (me-board-tests--board)
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'me/panel-section))
    (forward-line 1)
    (should (eq (get-text-property (+ (point) 2) 'face) 'me/panel-name))))

(ert-deftest me-board-empty-states-are-one-line ()
  "Under a filter on one state only it is named; with none empty there is no line."
  (me-board-tests--with-board
    (should (string-search "vazios: WAIT · CANCELED" (me-board-tests--board :sprint 0)))
    (let ((text (me-board-tests--board :state "WAIT")))
      (should (equal text "vazios: WAIT\n")))
    (let ((text (me-board-tests--board :state "NEXT")))
      (should-not (string-search "vazios" text))
      (should (string-prefix-p "NEXT  1\n" text)))
    (with-current-buffer (find-file-noselect (expand-file-name "agenda/work.org" root))
      (goto-char (point-max))
      (insert "** WAIT Espera\n** CANCELED Largada\nCLOSED: " (format-time-string "[%Y-%m-%d 09:00]") "\n")
      (let ((inhibit-message t)) (save-buffer)))
    (should-not (string-search "vazios" (me-board-tests--board)))))

(ert-deftest me-board-moves-skip-the-empty-states ()
  "`n' and `p' stop at sections, never at the line of empty states."
  (me-board-tests--with-board
    (me-board-tests--board :sprint 0)
    (goto-char (point-min))
    (dotimes (_ 20)
      (ignore-errors (me/panel--move 1))
      (should-not (looking-at-p "vazios")))
    (dotimes (_ 3)
      (ignore-errors (me/panel--move -1))
      (should-not (looking-at-p "vazios")))))

(ert-deftest me-board-title-uses-the-width ()
  "A long title is whole in a wide window and cut in a narrow one."
  (me-board-tests--with-board
    (let ((title (make-string 90 ?t)))
      (with-current-buffer (find-file-noselect (expand-file-name "agenda/work.org" root))
        (goto-char (point-max))
        (insert "** TODO " title " :renovacao:\nDEADLINE: <2020-01-01 Wed>\n")
        (let ((inhibit-message t)) (save-buffer)))
      (cl-letf (((symbol-function 'me/panel-columns) (lambda () 200)))
        (should (string-search title (me-board-tests--board))))
      (cl-letf (((symbol-function 'me/panel-columns) (lambda () 80)))
        (let ((text (me-board-tests--board)))
          (should-not (string-search title text))
          (should (string-match "ttt… +\\(01-01\\)" text))))
      ;; the day starts before the window ends
      (cl-letf (((symbol-function 'me/panel-columns) (lambda () 80)))
        (me-board-tests--board)
        (goto-char (point-min))
        (search-forward "ttt…")
        (pcase (get-text-property (point) 'display)
          (`(space :align-to (,column . width)) (should (< (+ column 20) 80)))
          (other (ert-fail (list 'no-align other))))))))

(ert-deftest me-board-page-colours ()
  "NEXT is blue, WAIT amber, DONE green, TODO neutral and no lane is red."
  (should (equal (mapcar #'me/board--color '("TODO" "NEXT" "WAIT" "DONE"))
                 (list "#8b93a7" (alist-get 'plan me/panel-colors)
                       (alist-get 'wait me/panel-colors) (alist-get 'done me/panel-colors))))
  (should-not (member (alist-get 'late me/panel-colors)
                      (mapcar #'me/board--color '("INBOX" "TODO" "NEXT" "WAIT" "DONE" "CANCELED"))))
  (should (string-search (format "--late:%s" (alist-get 'late me/panel-colors)) me/board-html-style)))

(provide 'me-board-tests)
;;; me-board-tests.el ends here
