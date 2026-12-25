;;; me-day-decide-tests.el --- Tests for me-day-decide -*- lexical-binding: t -*-

;;; Commentary:

;; The queue of decisions.  It runs on the temporary Org root of
;; me-day-tests.el, with an OpenSpec store of its own in that root.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-day-tests)
(require 'me-day-decide)

(defconst me-day-decide-tests--files
  '(("inbox.org" . "#+TODO: INBOX TODO | DONE\n\n* TODO Sem data\n* TODO Ligar ao banco\nSCHEDULED: <2026-12-23 Wed>\n* INBOX Captura\n")
    ("loja.org" . "* TODO Lançar loja :milestone:\nDEADLINE: <2026-12-22 Tue>\n** TODO Cadastrar produto\n* TODO Pagar boleto\nSCHEDULED: <2026-12-21 Mon>\n* TODO Para depois\nSCHEDULED: <2999-01-01 Tue>\n* WAIT Resposta do fornecedor\n"))
  "An inbox and a project with a late milestone, a late task and a waiting one.")

(defmacro me-day-decide-tests--with (files &rest body)
  "Run BODY as `me-day-tests--with' FILES, inbox.org moved to the inbox."
  (declare (indent 1))
  `(me-day-tests--with ,files
     (let ((inbox (expand-file-name "agenda/inbox.org" root))
           (flat (expand-file-name "inbox.org" root)))
       (make-directory (file-name-directory inbox))
       (rename-file flat inbox)
       (setq org-agenda-files (cons inbox (remove flat org-agenda-files)))
       ,@body)))

(defun me-day-decide-tests--queue (&optional scope)
  "Return (KIND . TITLE) of each item of the queue of SCOPE."
  (mapcar (lambda (item) (cons (plist-get item :kind) (plist-get item :title)))
          (me/day-decisions scope)))

(defmacro me-day-decide-tests--with-store (&rest body)
  "Run BODY with one question and one change in a store under `root'."
  (declare (indent 0))
  `(let ((me/spec-store (expand-file-name "store" root)))
     (make-directory (expand-file-name "features/fa" me/spec-store) t)
     (make-directory (expand-file-name "changes/ca" me/spec-store) t)
     (with-temp-file (expand-file-name "features/fa/decisions.md" me/spec-store)
       (insert "# Decisions\n\n## Q1. Which colour?\n\n- Answer: pending\n"))
     (with-temp-file (expand-file-name "changes/ca/tasks.md" me/spec-store)
       (insert "## 1. T\n\n- [ ] 1.1 (user) Look at it\n"))
     (cl-letf (((symbol-function 'me/spec-cockpit-waiting) me-day-decide-tests--waiting)
               ((symbol-function 'me/spec-cockpit--worktree-dir) #'ignore))
       ,@body)))

(require 'me-spec-agents nil t)
(defvar me/claude-attention-buffers)
(defvar me/spec-agents-interval)

(defconst me-day-decide-tests--agents (and (fboundp 'me/spec-agents) (symbol-function 'me/spec-agents))
  "The real function: the macro of the Org root stubs it.")

(defconst me-day-decide-tests--waiting (symbol-function 'me/spec-cockpit-waiting)
  "The real function: the macro of the Org root stubs it.")

(ert-deftest me-day-decide-queue-has-the-kinds-in-order-and-each-item-once ()
  (me-day-decide-tests--with me-day-decide-tests--files
    (me-day-decide-tests--with-store
      (let ((buffer (current-buffer)))
        (me-day-tests--with-agents
            (list (list :buffer (get-buffer-create " *pronto*") :dir "/tmp/pronto" :state 'finished)
                  (list :buffer buffer :dir "/tmp/espera" :state 'waiting))
            nil
          (should (equal (me-day-decide-tests--queue)
                         '((agent . "espera")
                           (question . "Which colour?")
                           (change . "ca")
                           (finished . "pronto")
                           (late . "Pagar boleto")
                           (late . "Lançar loja")
                           (inbox . "Ligar ao banco") ;. late, so before the undated ones
                           (inbox . "Sem data")
                           (inbox . "Captura")
                           (wait . "Resposta do fornecedor"))))
          (should (= (length (delete-dups (mapcar (lambda (item) (plist-get item :key))
                                                  (me/day-decisions))))
                     10)))))))

(ert-deftest me-day-decide-queue-leaves-out-a-session-with-a-subagent ()
  "A session that ended its turn is in the queue only once its subagent is done."
  (me-day-decide-tests--with me-day-decide-tests--files
    (let ((buffer (get-buffer-create " *sub*"))
          (subs (list (list :id "1")))
          (me/claude-attention-buffers nil)
          (me/spec-agents-interval 0))
      (with-current-buffer buffer (setq default-directory "/tmp/sub/"))
      (push (cons buffer 'finished) me/claude-attention-buffers)
      (cl-letf (((symbol-function 'me/spec-agents) me-day-decide-tests--agents)
                ((symbol-function 'me/spec-agents--claude-buffers) (lambda () (list buffer)))
                ((symbol-function 'me/spec-agents--session) (lambda (_buffer) '("s")))
                ((symbol-function 'me/spec-agents--last) #'ignore)
                ((symbol-function 'me/spec-agents--subagents) (lambda (_file _since) subs)))
        (should-not (assq 'finished (me-day-decide-tests--queue)))
        (setq subs nil)
        (should (equal (assq 'finished (me-day-decide-tests--queue)) '(finished . "sub"))))
      (kill-buffer buffer))))

(ert-deftest me-day-decide-queue-follows-the-scope ()
  (me-day-decide-tests--with
      '(("inbox.org" . "* TODO Casa\n* TODO Firma\n:PROPERTIES:\n:TASK_PROFILE: acme\n:END:\n")
        ("loja.org" . "* WAIT Da casa\n* WAIT Da firma\n:PROPERTIES:\n:TASK_PROFILE: acme\n:END:\n"))
    (should (equal (me-day-decide-tests--queue "acme")
                   '((inbox . "Firma") (wait . "Da firma"))))))

(ert-deftest me-day-decide-queue-without-a-store-has-the-other-kinds ()
  (me-day-decide-tests--with '(("inbox.org" . "* TODO Um\n"))
    (cl-letf (((symbol-function 'me/spec-cockpit-waiting)
               (lambda () (error "The store is broken"))))
      (dolist (store (list nil (expand-file-name "none" root) root))
        (let ((me/spec-store store)
              (debug-on-error nil)
              (inhibit-message t))
          (should (equal (me-day-decide-tests--queue) '((inbox . "Um")))))))))

;;; The panel

(defconst me-day-decide-tests--question
  (concat "# Decisions\n\n## Q1. Which colour?\n\n- Options: red or blue\n- Recommendation: blue\n"
          "- Answer: decided by the supervisor, pending the user's review\n"
          "- Decision: D1 (2026-12-20, supervisor): blue\n\n"
          "## Q2. Which size?\n\n- Answer: pending\n")
  "A question to review and a pending one.")

(defmacro me-day-decide-tests--panel (files &rest body)
  "Run BODY in *Zerar* over FILES and a store, empty until the test writes it.
`root' is the Org root, `inbox' its inbox file."
  (declare (indent 1))
  `(me-day-decide-tests--with ,files
     (let ((me/spec-store (expand-file-name "store" root))
           (me/panel-task--last nil)
           (org-log-done nil)
           (inhibit-message t))
       (make-directory me/spec-store t)
       (cl-letf (((symbol-function 'me/spec-cockpit-waiting) me-day-decide-tests--waiting)
                 ((symbol-function 'me/spec-cockpit--worktree-dir) #'ignore))
         (unwind-protect
             (save-window-excursion ,@body)
           (when (get-buffer "*Zerar*") (kill-buffer "*Zerar*")))))))

(defun me-day-decide-tests--write (rel text)
  "Write TEXT to the file REL of the store."
  (let ((file (expand-file-name rel me/spec-store)))
    (make-directory (file-name-directory file) t)
    (write-region text nil file nil 'silent)
    file))

(defun me-day-decide-tests--read (file)
  "Return the text of FILE as it is on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun me-day-decide-tests--edit (file text)
  "Make TEXT the content of FILE through its buffer, as the user would."
  (with-current-buffer (find-file-noselect file)
    (erase-buffer)
    (insert text)
    (save-buffer)))

(defun me-day-decide-tests--keys (keys)
  "Type KEYS in the *Zerar* panel."
  (switch-to-buffer "*Zerar*")
  (execute-kbd-macro (kbd keys)))

(defun me-day-decide-tests--shown ()
  "Return the title of the item *Zerar* shows, or nil."
  (with-current-buffer "*Zerar*"
    (plist-get me/decide--item :title)))

(defun me-day-decide-tests--text ()
  "Return the header line and the text of *Zerar*."
  (with-current-buffer "*Zerar*"
    (concat header-line-format "\n" (buffer-substring-no-properties (point-min) (point-max)))))

(defun me-day-decide-tests--has (&rest strings)
  "Check that *Zerar* shows each of STRINGS."
  (let ((text (me-day-decide-tests--text)))
    (dolist (string strings)
      (should (equal (list string (and (string-search string text) t)) (list string t))))))

(defun me-day-decide-tests--files-text (root)
  "Return (FILE . TEXT) of every file under ROOT."
  (mapcar (lambda (file) (cons file (me-day-decide-tests--read file)))
          (directory-files-recursively root "\\.\\(?:org\\|md\\)\\'")))

(defconst me-day-decide-tests--inbox
  '(("inbox.org" . "* TODO Um\nlinha um\nlinha dois\nlinha tres\n* TODO Dois\n* TODO Tres\n* TODO Quatro\n* TODO Cinco\n")
    ("loja.org" . "* NEXT Projeto\n"))
  "Five inbox tasks, the first with three lines, and a project to refile to.")

(ert-deftest me-day-decide-panel-shows-a-task-and-says-when-nothing-waits ()
  (me-day-decide-tests--panel '(("inbox.org" . "* TODO Um\nlinha um\nlinha dois\nlinha tres\n"))
    (me/decide)
    (me-day-decide-tests--has "1 esperam" "0 decididos" "0 adiados" "Inbox" "Um" "TODO"
                              "linha um" "linha dois" "linha tres" "t estado" "w mover")
    (should (string-prefix-p "Inbox · " (nth 1 (split-string (me-day-decide-tests--text) "\n"))))))

(ert-deftest me-day-decide-panel-next-comes-after-a-decision-and-u-brings-it-back ()
  "A state, a date and a refile move on; a note does not; u shows the item again."
  (me-day-decide-tests--panel me-day-decide-tests--inbox
    (let ((org-refile-targets `((,(list (expand-file-name "loja.org" root)) :level . 1)))
          (org-refile-use-outline-path nil))
      (me/decide)
      (should (equal (me-day-decide-tests--shown) "Um"))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "DONE"))
                ((symbol-function 'org-todo)
                 (let ((todo (symbol-function 'org-todo)))
                   (lambda (&optional arg) (interactive) (funcall todo (or arg "DONE"))))))
        (me-day-decide-tests--keys "t"))
      (should (equal (me-day-decide-tests--shown) "Dois"))
      (me-day-decide-tests--has "4 esperam" "1 decididos")
      (me-day-decide-tests--keys "u")
      (should (equal (me-day-decide-tests--shown) "Um"))
      (me-day-decide-tests--has "5 esperam" "0 decididos")
      (me-day-decide-tests--keys "n") ;. Dois
      (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) (org-time-string-to-time "2999-01-01"))))
        (me-day-decide-tests--keys "s"))
      (should (equal (me-day-decide-tests--shown) "Tres")) ;. still in the inbox, not shown again
      (me-day-decide-tests--has "5 esperam" "1 decididos")
      (me-day-decide-tests--keys "n n n")
      (should-not (equal (me-day-decide-tests--shown) "Dois"))
      (me-day-decide-tests--keys "p p p")
      (should (equal (me-day-decide-tests--shown) "Tres"))
      (cl-letf (((symbol-function 'read-char-exclusive) (lambda (&rest _) ?A)))
        (me-day-decide-tests--keys ","))
      (should (equal (me-day-decide-tests--shown) "Tres"))
      (cl-letf (((symbol-function 'org-refile-get-location)
                 (lambda (&rest _)
                   (list "Projeto" (expand-file-name "loja.org" root) nil 1))))
        (me-day-decide-tests--keys "w"))
      (should (equal (me-day-decide-tests--shown) "Quatro"))
      (should (string-search "Tres" (me-day-decide-tests--read (expand-file-name "loja.org" root)))))))

(ert-deftest me-day-decide-panel-marks-three-and-refiles-them ()
  "M marks the item and goes on; one w refiles the three."
  (me-day-decide-tests--panel me-day-decide-tests--inbox
    (me/decide)
    (me-day-decide-tests--keys "m m m")
    (should (equal (me-day-decide-tests--shown) "Quatro"))
    (me-day-decide-tests--has "● 3 marcadas")
    (me-day-decide-tests--keys "p")
    (me-day-decide-tests--has "● Tres")
    (cl-letf (((symbol-function 'org-refile-get-location)
               (lambda (&rest _) (list "Projeto" (expand-file-name "loja.org" root) nil 1))))
      (me-day-decide-tests--keys "w"))
    (let ((project (me-day-decide-tests--read (expand-file-name "loja.org" root))))
      (dolist (title '("Um" "Dois" "Tres"))
        (should (string-search title project))))
    (should (equal (me-day-decide-tests--shown) "Quatro"))
    (me-day-decide-tests--has "2 esperam" "3 decididos")
    (should-not (string-search "marcada" (me-day-decide-tests--text)))
    (me-day-decide-tests--keys "m U")
    (should-not (string-search "marcada" (me-day-decide-tests--text)))))

(ert-deftest me-day-decide-panel-refiles-the-whole-inbox-and-undoes-it ()
  "The places read before the batch are gone after it; u still works."
  (me-day-decide-tests--panel me-day-decide-tests--inbox
    (let ((org-refile-targets `((,(list (expand-file-name "loja.org" root)) :level . 1)))
          (org-refile-use-outline-path nil)
          (before (me-day-decide-tests--files-text root)))
      (me/decide-kind 'inbox)
      (me-day-decide-tests--keys "m m m m m")
      (me-day-decide-tests--has "5 marcadas")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ collection &rest _) (caar collection))))
        (me-day-decide-tests--keys "w"))
      (should (equal (me-day-decide-tests--read inbox) ""))
      (me-day-decide-tests--has "0 esperam" "5 decididos")
      (me-day-decide-tests--keys "u")
      (should (equal (me-day-decide-tests--files-text root) before))
      (me-day-decide-tests--has "5 esperam" "0 decididos"))))

(ert-deftest me-day-decide-panel-never-acts-on-the-task-that-took-the-place ()
  "The file changed in another window: a key does not hit the next heading."
  (me-day-decide-tests--panel me-day-decide-tests--inbox
    (me/decide)
    (should (equal (me-day-decide-tests--shown) "Um"))
    (me-day-decide-tests--edit inbox "* TODO Dois\n* TODO Tres\n")
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "nota")))
      (should-error (me-day-decide-tests--keys "z") :type 'user-error))
    (should (equal (me-day-decide-tests--read inbox) "* TODO Dois\n* TODO Tres\n"))
    (me-day-decide-tests--edit inbox "* TODO Zero\n* TODO Dois\n* TODO Tres\n")
    (me-day-decide-tests--keys "n") ;. from Dois, read again before it moves
    (should (equal (me-day-decide-tests--shown) "Tres"))))

(ert-deftest me-day-decide-panel-key-without-a-task-says-so ()
  "The filter of Zerar is a command, not a menu to look for the key in."
  (me-day-decide-tests--panel '(("loja.org" . "* NEXT Projeto\n") ("inbox.org" . ""))
    (let (said)
      (me/decide)
      (cl-letf (((symbol-function 'transient-get-suffix)
                 (lambda (menu _) (push menu said) nil)))
        (should-error (me-day-decide-tests--keys "z") :type 'user-error))
      (should (equal (delete-dups said) '(me/decide-verbs))))))

(ert-deftest me-day-decide-panel-skips-puts-off-and-opens-without-writing ()
  (me-day-decide-tests--panel me-day-decide-tests--inbox
    (me-day-decide-tests--write "features/fa/decisions.md" me-day-decide-tests--question)
    (let ((before (me-day-decide-tests--files-text root)))
      (me/decide)
      (should (equal (me-day-decide-tests--shown) "Which colour?"))
      (me-day-decide-tests--has "Options: red or blue" "Recommendation: blue" "D1" "y aceitar" "e responder")
      (me-day-decide-tests--keys "p")
      (should (equal (me-day-decide-tests--shown) "Cinco"))
      (me-day-decide-tests--keys "n")
      (should (equal (me-day-decide-tests--shown) "Which colour?"))
      (me-day-decide-tests--keys "o")
      (should (string-search "- Answer: decided" (buffer-substring (point) (line-end-position))))
      (delete-other-windows)
      (me-day-decide-tests--keys "x x")
      (should (equal (me-day-decide-tests--shown) "Which size?"))
      (me-day-decide-tests--has "7 esperam" "0 decididos" "1 adiados")
      (kill-buffer "*Zerar*") ;. as after a restart
      (setq me/day--model nil)
      (me/decide)
      (should (equal (me-day-decide-tests--shown) "Which size?"))
      (me-day-decide-tests--has "1 adiados")
      (should (equal (me-day-decide-tests--files-text root) before)))))

(ert-deftest me-day-decide-panel-filters-jumps-and-goes-on-with-the-round ()
  (me-day-decide-tests--panel me-day-decide-tests--inbox
    (me-day-decide-tests--write "features/fa/decisions.md" me-day-decide-tests--question)
    (me/decide)
    (me-day-decide-tests--keys "/ Inbox SPC (5) RET")
    (should (equal (me-day-decide-tests--shown) "Um"))
    (me-day-decide-tests--keys "p")
    (should (equal (me-day-decide-tests--shown) "Cinco"))
    (me-day-decide-tests--keys "c p")
    (should (equal (me-day-decide-tests--shown) "Quatro"))
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (setq offered (mapcar #'car choices))
                   "Which size?")))
        (me-day-decide-tests--keys "j"))
      (should (member "Um" offered)))
    (should (equal (me-day-decide-tests--shown) "Which size?"))
    (switch-to-buffer (get-buffer-create "*me-day-decide-other*"))
    (kill-buffer)
    (me/decide)
    (should (equal (me-day-decide-tests--shown) "Which size?"))
    (me/decide-kind 'inbox)
    (should (equal (me-day-decide-tests--shown) "Um"))
    (me-day-decide-tests--has "7 esperam" "0 decididos" "só Inbox")))

(ert-deftest me-day-decide-panel-decides-questions-and-tasks-of-the-store ()
  (me-day-decide-tests--panel '(("inbox.org" . "* TODO Um\n"))
    (let ((decisions (me-day-decide-tests--write
                      "features/fa/decisions.md"
                      (concat me-day-decide-tests--question
                              "\n## Q3. Three?\n\n"
                              "- D8: a\n- Answer: decided by the supervisor, pending the user's review.\n\n"
                              "- D9: b\n- Answer: decided by the supervisor, pending the user's review.\n\n"
                              "- D10: c\n- Answer: decided by the supervisor, pending the user's review.\n")))
          (tasks (me-day-decide-tests--write
                  "changes/ca/tasks.md"
                  "## 6. T\n\n- [ ] 6.1 (user) Look\n\n- [ ] 6.2 (user) Again\n"))
          (today (format-time-string "%F")))
      (me/decide)
      (me-day-decide-tests--keys "y")
      (should (string-search (format "accepted by the user (%s)" today)
                             (me-day-decide-tests--read decisions)))
      (should (equal (me-day-decide-tests--shown) "Which size?"))
      (should-error (me-day-decide-tests--keys "y") :type 'user-error)
      (should (string-search "- Answer: pending\n" (me-day-decide-tests--read decisions)))
      (me-day-decide-tests--keys "e usa SPC a SPC segunda SPC opção RET")
      (should (string-search (format "- Answer: the user, %s: \"usa a segunda opção\"" today)
                             (me-day-decide-tests--read decisions)))
      (should (equal (me-day-decide-tests--shown) "Three?"))
      (me-day-decide-tests--keys "y")
      (should (equal (me-day-decide-tests--shown) "Three?"))
      (me-day-decide-tests--has "D9")
      (should (= 2 (me/spec-cockpit--count-reviews (me-day-decide-tests--read decisions))))
      (me-day-decide-tests--keys "n")
      (should (equal (me-day-decide-tests--shown) "ca"))
      (me-day-decide-tests--has "6.1" "6.2" "y confirmar")
      (me-day-decide-tests--keys "y")
      (should (equal (me-day-decide-tests--shown) "ca"))
      (should (string-search "- [x] 6.1" (me-day-decide-tests--read tasks)))
      (should (string-search "- [ ] 6.2" (me-day-decide-tests--read tasks)))
      (me-day-decide-tests--keys "y")
      (should (equal (me-day-decide-tests--shown) "Um"))
      (me-day-decide-tests--keys "u")
      (should (equal (me-day-decide-tests--shown) "ca"))
      (should (string-search "- [ ] 6.2" (me-day-decide-tests--read tasks))))))

(ert-deftest me-day-decide-panel-writes-nothing-when-decided-meanwhile ()
  (me-day-decide-tests--panel '(("inbox.org" . "* TODO Um\n"))
    (me-day-decide-tests--write "features/fa/decisions.md" me-day-decide-tests--question)
    (me/decide)
    (let* ((text "# Decisions\n\n## Q1. Which colour?\n\n- Answer: the user, today.\n")
           (decisions (me-day-decide-tests--write "features/fa/decisions.md" text)))
      (should-error (me-day-decide-tests--keys "y") :type 'user-error)
      (should (equal (me-day-decide-tests--read decisions) text))
      (should (equal (me-day-decide-tests--shown) "Um")))))

(ert-deftest me-day-decide-panel-opens-a-session-and-says-nothing-waits ()
  (me-day-decide-tests--panel '(("inbox.org" . ""))
    (let ((session (get-buffer-create "*me-day-decide-session*"))
          (agents nil))
      (unwind-protect
          (me-day-tests--with-agents agents nil
            (me/decide)
            (me-day-decide-tests--has "Nada espera decisão" "0 decididos")
            (setq agents (list (list :buffer session :dir "/tmp/espera" :state 'waiting)))
            (me-day-decide-tests--keys "g")
            (should (equal (me-day-decide-tests--shown) "espera"))
            (should-error (me-day-decide-tests--keys "x x") :type 'user-error)
            (me-day-decide-tests--keys "RET")
            (should (eq (current-buffer) session))
            (setq agents nil)
            (me-day-decide-tests--keys "g")
            (me-day-decide-tests--has "Nada espera decisão" "1 decididos"))
        (kill-buffer session)))))

;;; Icons

(ert-deftest me-day-decide-panel-shows-the-icon-of-the-type ()
  "With icons, the line of the kind starts with the icon of the type."
  (me-day-decide-tests--panel '(("inbox.org" . "* TODO Um\n"))
    (me-day-decide-tests--write "features/fa/decisions.md" "# D\n\n## Q1. Which?\n\n- Answer: pending\n")
    (cl-letf (((symbol-function 'me/panel-icon)
               (lambda (char &optional _face) (if char (concat (string char) " ") ""))))
      (me/decide)
      (me-day-decide-tests--has (concat (string (alist-get 'question me/panel-type-icons)) " Pergunta · ")))
    (with-current-buffer "*Zerar*" (me/decide--draw))
    (should (string-prefix-p "Pergunta · " (nth 1 (split-string (me-day-decide-tests--text) "\n"))))))

;;; Closing the day

(defconst me-day-decide-tests--closing
  `(("inbox.org" . "* TODO Sem data\n* TODO Hoje no inbox\nSCHEDULED: <2026-12-24 Thu>\n")
    ("loja.org" . ,(concat "* TODO Ontem\nSCHEDULED: <2026-12-23 Wed>\n"
                           "* TODO Primeira de hoje\nSCHEDULED: <2026-12-24 Thu>\n"
                           "* TODO As duas datas\nSCHEDULED: <2026-12-24 Thu> DEADLINE: <2026-12-23 Wed>\n"
                           "* TODO Vence hoje\nDEADLINE: <2026-12-24 Thu>\n"
                           "* WAIT Esperando\nSCHEDULED: <2026-12-24 Thu>\n"
                           "* TODO Amanhã\nSCHEDULED: <2026-12-25 Fri>\n")))
  "Two tasks and an inbox task for today, two late ones and some left out.")

(defun me-day-decide-tests--closing-round (&optional scope)
  "Return (KIND . TITLE) of each item of the closing round of SCOPE."
  (mapcar (lambda (item) (cons (plist-get item :kind) (plist-get item :title)))
          (me/day-closing-items scope)))

(ert-deftest me-day-decide-closing-order ()
  "Today before late; an item once; WAIT, undated and later ones out."
  (me-day-decide-tests--with me-day-decide-tests--closing
    (let ((org-clock-marker (make-marker))
          (count (length (me/day-decisions))))
      (should (equal (me-day-decide-tests--closing-round)
                     '((today . "Primeira de hoje")
                       (today . "Vence hoje")
                       (today . "Hoje no inbox")
                       (late . "Ontem")
                       (late . "As duas datas"))))
      (should (= count (length (me/day-decisions)))))))

(ert-deftest me-day-decide-closing-has-the-running-clock-first ()
  "Once, as a clock; after it stops the task is among those of today."
  (me-day-decide-tests--panel
      `(("inbox.org" . "")
        ("loja.org" . ,(concat "* TODO Outra\nSCHEDULED: <2026-12-24 Thu>\n"
                               "* TODO Rodando\nSCHEDULED: <2026-12-24 Thu>\n"
                               (me-day-tests--clock "2026-12-24 10:00"))))
    (let ((org-clock-marker (make-marker))
          (file (expand-file-name "loja.org" root)))
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (search-forward "10:00]")
        (set-marker org-clock-marker (point)))
      (should (equal (me-day-decide-tests--closing-round)
                     '((clock . "Rodando") (today . "Outra"))))
      (me/day-close)
      (should (equal (me-day-decide-tests--shown) "Rodando"))
      (me-day-decide-tests--has "fechando o dia" "Relógio rodando" "desde 10:00" "i relógio")
      (should-error (me/decide-put-off) :type 'user-error)
      (set-marker org-clock-marker nil)
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (delete-char -1)
        (insert "--[2026-12-24 Thu 10:42] =>  0:42\n")
        (save-buffer))
      (should (equal (me-day-decide-tests--closing-round)
                     '((today . "Outra") (today . "Rodando")))))))

(ert-deftest me-day-decide-closing-round-moves-undoes-and-ends ()
  "A date of tomorrow moves on and u brings it back; c ends the closing."
  (me-day-decide-tests--panel me-day-decide-tests--closing
    (let* ((org-clock-marker (make-marker))
           (count (length (me/day-decisions)))
           (needs (plist-get (me/day-data) :needs)))
      (me/day-close)
      (should (equal (me-day-decide-tests--shown) "Primeira de hoje"))
      (me-day-decide-tests--has "fechando o dia" "5 esperam")
      (should (= count (length (me/day-decisions))))
      (should (equal needs (plist-get (me/day-data) :needs)))
      (cl-letf (((symbol-function 'org-read-date)
                 (lambda (&rest _) (org-time-string-to-time "2026-12-25"))))
        (me-day-decide-tests--keys "s"))
      (should (equal (me-day-decide-tests--shown) "Vence hoje"))
      (me-day-decide-tests--keys "u")
      (should (equal (me-day-decide-tests--shown) "Primeira de hoje"))
      (me/decide) ;. v z goes on with the round
      (should (equal (me-day-decide-tests--shown) "Primeira de hoje"))
      (me-day-decide-tests--has "fechando o dia")
      (me-day-decide-tests--keys "c")
      (should-not (string-search "fechando o dia" (me-day-decide-tests--text)))
      (me-day-decide-tests--has (format "%d esperam" count) "0 decididos"))))

(ert-deftest me-day-decide-closing-follows-the-scope ()
  (me-day-decide-tests--with
      '(("inbox.org" . "")
        ("acme.org" . "#+PROPERTY: TASK_PROFILE acme\n* TODO A\nSCHEDULED: <2026-12-24 Thu>\n")
        ("globex.org" . "#+PROPERTY: TASK_PROFILE globex\n* TODO G\nSCHEDULED: <2026-12-24 Thu>\n"))
    (let ((org-clock-marker (make-marker)))
      (should (equal (me-day-decide-tests--closing-round "acme") '((today . "A")))))))

;;; The page of tomorrow

(defconst me-day-decide-tests--tomorrow
  '(("inbox.org" . "* TODO Sem data\n")
    ("loja.org" . "* NEXT N1\n* NEXT N2\n* NEXT N3\n* TODO A1\n:PROPERTIES:\n:END:\n* TODO A2\n* TODO A3\n* WAIT Espera\n")
    ("casa.org" . "* NEXT N4\n* NEXT N5\n* TODO B1\n* TODO B2\n* TODO B3\n")
    ("obra.org" . "* TODO C1\n* TODO C2\n"))
  "No task of today or before: NEXT ones and open ones of three projects.")

(defun me-day-decide-tests--prioritize (root)
  "Give every heading of the projects under ROOT priority A, so all are suggested."
  (dolist (name '("loja" "casa" "obra"))
    (let ((file (expand-file-name (concat name ".org") root)))
      (when (file-exists-p file)
        (me-day-decide-tests--edit
         file (replace-regexp-in-string "^\\* \\(TODO\\|NEXT\\|WAIT\\) " "* \\1 [#A] "
                                        (me-day-decide-tests--read file)))))))

(defun me-day-decide-tests--next (root)
  "Return the titles of the tasks in NEXT on disk under ROOT, sorted."
  (sort (cl-loop for file in (directory-files-recursively root "\\.org\\'")
                 nconc (with-temp-buffer
                         (insert-file-contents file)
                         (cl-loop while (re-search-forward "^\\*+ NEXT \\(?:\\[#A\\] \\)?\\(.*\\)$" nil t)
                                  collect (match-string 1))))
        #'string<))

(defmacro me-day-decide-tests--picking (names &rest body)
  "Run BODY, `e' answered with the choices that start with each of NAMES.
`offered' is every name that was offered, in order."
  (declare (indent 1))
  `(let (offered)
     (cl-letf (((symbol-function 'completing-read-multiple)
                (lambda (_prompt table &rest _)
                  (setq offered (all-completions "" table))
                  (mapcar (lambda (name)
                            (or (seq-find (lambda (each) (string-prefix-p name each)) offered) name))
                          ,names))))
       ,@body)))

(defmacro me-day-decide-tests--tomorrow-page (files &rest body)
  "Run BODY on the page of tomorrow of FILES, every task of priority A."
  (declare (indent 1))
  `(me-day-decide-tests--panel ,files
     (me-day-decide-tests--prioritize root)
     (me/day-close)
     ,@body))

(ert-deftest me-day-decide-page-opens-at-once-and-suggests-past-the-next-ones ()
  (me-day-decide-tests--tomorrow-page me-day-decide-tests--tomorrow
    (me-day-decide-tests--has "fechando o dia" "Amanhã" "Foco hoje: 0 min" "Fechadas hoje (0)"
                              "Adiadas (0)" "Em NEXT (5)" "N1 · " "Sugestões (5)" "y primeira")
    (let ((suggested (mapcar (lambda (task) (plist-get task :title))
                             (with-current-buffer "*Zerar*"
                               (plist-get (me/decide--tomorrow) :suggested)))))
      (should (= 5 (length suggested)))
      (should-not (seq-some (lambda (title) (string-prefix-p "N" title)) suggested)))))

(ert-deftest me-day-decide-page-y-takes-the-first-suggestion-and-u-takes-it-back ()
  (me-day-decide-tests--tomorrow-page '(("inbox.org" . "") ("loja.org" . "* TODO A1\n* TODO A2\n")
                                        ("casa.org" . "* TODO A3\n"))
    (me-day-decide-tests--has "Sugestões (3)" "Em NEXT (0)")
    (me-day-decide-tests--keys "y")
    (me-day-decide-tests--has "Sugestões (2)" "Em NEXT (1)")
    (should (= 1 (length (me-day-decide-tests--next root))))
    (me-day-decide-tests--keys "u")
    (should-not (me-day-decide-tests--next root))
    (me-day-decide-tests--has "Sugestões (3)")))

(ert-deftest me-day-decide-page-y-without-a-suggestion-writes-nothing ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* NEXT A1\n* TODO Sem regra\n"))
    (me/day-close)
    (let ((before (me-day-decide-tests--files-text root)))
      (should (string-search "Sem sugestão"
                             (cadr (should-error (me/decide-accept) :type 'user-error))))
      (should (equal before (me-day-decide-tests--files-text root))))))

(ert-deftest me-day-decide-page-e-takes-two-of-two-files-with-one-undo ()
  (me-day-decide-tests--tomorrow-page me-day-decide-tests--tomorrow
    (me-day-decide-tests--picking '("A2 " "B2 ")
      (me-day-decide-tests--keys "e")
      (should-not (seq-some (lambda (name) (string-match-p "\\`\\(N[0-9]\\|Espera\\) " name)) offered))
      (should (string-prefix-p (plist-get (car (with-current-buffer "*Zerar*"
                                                 (plist-get (me/decide--tomorrow) :suggested)))
                                          :title)
                               (car offered))))
    (should (equal (me-day-decide-tests--next root) '("A2" "B2" "N1" "N2" "N3" "N4" "N5")))
    (me-day-decide-tests--keys "u")
    (should (equal (me-day-decide-tests--next root) '("N1" "N2" "N3" "N4" "N5")))))

(ert-deftest me-day-decide-page-e-with-a-failure-leaves-every-file ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO A1\n")
                                ("casa.org" . "#+TODO: TODO | DONE\n\n* TODO B1\n"))
    (me/day-close)
    (let ((before (me-day-decide-tests--files-text root)))
      (me-day-decide-tests--picking '("A1 " "B1 ")
        (should-error (me/decide-answer) :type 'user-error))
      (should (equal before (me-day-decide-tests--files-text root)))
      (should-not (with-current-buffer (find-file-noselect (expand-file-name "loja.org" root))
                    (string-search "NEXT" (buffer-string)))))))

(ert-deftest me-day-decide-page-e-does-not-save-a-file-with-edits ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO A1\n"))
    (me/day-close)
    (let ((file (expand-file-name "loja.org" root)))
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (insert "minha\n"))
      (me-day-decide-tests--picking '("A1 ")
        (me-day-decide-tests--keys "e"))
      (should (equal (me-day-decide-tests--read file) "* TODO A1\n"))
      (should (string-search "NEXT A1" (with-current-buffer (find-file-noselect file)
                                         (buffer-string)))))))

(ert-deftest me-day-decide-page-names-tell-tasks-apart ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO Ligar\n* TODO Um; dois, tres\n")
                                ("casa.org" . "* TODO Ligar\n"))
    (me/day-close)
    (me-day-decide-tests--picking '("Um, dois, tres ")
      (me-day-decide-tests--keys "e")
      (should (= 2 (seq-count (lambda (name) (string-prefix-p "Ligar · " name)) offered)))
      (should (= 3 (length (delete-dups (copy-sequence offered)))))
      (should-not (seq-some (lambda (name) (string-search ";" name)) offered)))
    (should (equal (me-day-decide-tests--next root) '("Um; dois, tres")))))

(ert-deftest me-day-decide-picking-asks-without-the-regexp ()
  "Emacs 31 puts the separator, a regexp, before the prompt by default."
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO A1\n"))
    (me/day-close)
    (let (format)
      (cl-letf (((symbol-function 'completing-read-multiple)
                 (lambda (&rest _) (setq format (symbol-value 'crm-prompt)) nil)))
        (me-day-decide-tests--keys "e"))
      (should (equal "%p" format)))))

(ert-deftest me-day-decide-page-empty-answer-writes-nothing ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO A1\n"))
    (me/day-close)
    (let ((before (me-day-decide-tests--files-text root)))
      (me-day-decide-tests--picking '("")
        (cl-letf (((symbol-function 'completing-read-multiple) (lambda (&rest _) nil)))
          (me-day-decide-tests--keys "e")))
      (should (equal before (me-day-decide-tests--files-text root))))))

(ert-deftest me-day-decide-page-comes-when-a-shown-kind-runs-out-and-u-leaves-it ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO Hoje\nSCHEDULED: <2026-12-24 Thu>\n"))
    (me/day-close)
    (with-current-buffer "*Zerar*"
      (setq me/decide--kind 'today)
      (org-with-point-at (plist-get me/decide--item :target)
        (let ((org-log-done 'time))
          (cl-letf (((symbol-function 'org-current-effective-time) ;. the day of the tests, not the day they run
                     (lambda () (encode-time 0 42 10 24 12 2026))))
            (org-todo "DONE"))))
      (me/decide-refresh))
    (me-day-decide-tests--has "Amanhã" "Fechadas hoje (1)" "Hoje")))

(ert-deftest me-day-decide-workday-after-skips-the-weekend ()
  (dolist (case '(("2026-12-24" . "2026-12-25") ("2026-12-25" . "2026-12-28")
                  ("2026-12-26" . "2026-12-28") ("2026-12-27" . "2026-12-28")))
    (should (equal (format-time-string "%F" (me/decide--workday-after (car case))) (cdr case)))))

(ert-deftest me-day-decide-page-ret-opens-the-daily-of-the-next-workday ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO A1\n"))
    (me/day-close)
    (me-day-decide-tests--has "RET daily")
    (unwind-protect
        (progn
          (me-day-decide-tests--keys "RET")
          (with-current-buffer "*Daily*"
            (should (string-prefix-p "#+title: Daily 2026-12-25" (buffer-string)))))
      (when (get-buffer "*Daily*") (kill-buffer "*Daily*")))))

;;; Reviewing the week

(defconst me-day-decide-tests--closed "* DONE Feita\nCLOSED: [2026-12-23 Wed 10:00]\n"
  "A task closed yesterday.")

(defconst me-day-decide-tests--week
  `(("inbox.org" . "* TODO Sem data\n")
    ("loja.org" . ,(concat "* TODO A1\n* TODO A2\n" me-day-decide-tests--closed))
    ("casa.org" . "* TODO B1\n")
    ("obra.org" . ,(concat "* NEXT C1\n" me-day-decide-tests--closed))
    ("rio.org" . ,me-day-decide-tests--closed)
    ("mar.org" . ,(concat "* WAIT D1\n" me-day-decide-tests--closed)))
  "Two projects to review, one in order, one done and one that only waits.")

(defun me-day-decide-tests--week-items (&optional scope)
  "Return (TITLE . DETAIL) of each item of the round of the week of SCOPE."
  (mapcar (lambda (item) (cons (plist-get item :title) (plist-get item :detail)))
          (me/day-week-items scope)))

(ert-deftest me-day-decide-week-reasons-in-words ()
  (let ((next '(:title "n"))
        (todo '((:state "TODO")))
        (late '(:risk late))
        (risk '(:risk risk)))
    (should-not (me/day--project-reasons (list :closed14 1 :next next :tasks todo
                                               :milestones '((:risk ok) (:risk done) (:risk nil)))))
    (should (equal (me/day--project-reasons (list :closed14 1 :next next :milestones (list late)))
                   '("1 marco atrasado")))
    (should (equal (me/day--project-reasons (list :closed14 1 :next next :milestones (list risk late late risk)))
                   '("2 marcos atrasados" "2 marcos em risco")))
    (should (equal (me/day--project-reasons (list :closed14 1 :next next :milestones (list risk)))
                   '("1 marco em risco")))
    (should (equal (me/day--project-reasons (list :closed14 0 :next next :tasks todo))
                   '("nada fechado em 14 dias")))
    (should (equal (me/day--project-reasons (list :closed14 1 :tasks todo)) '("sem NEXT")))
    (should-not (me/day--project-reasons (list :closed14 1 :tasks '((:state "WAIT")))))
    (should (equal (me/day--project-reasons (list :closed14 0 :tasks todo :milestones (list late)))
                   '("1 marco atrasado" "nada fechado em 14 dias" "sem NEXT")))))

(ert-deftest me-day-decide-week-round-has-the-projects-with-a-reason-in-order ()
  "The project in order, the finished one, the waiting one, the inbox and a loose file are out."
  (me-day-decide-tests--with me-day-decide-tests--week
    (let ((loose (expand-file-name "solto.org" root)))
      (write-region "* TODO Solta\n" nil loose nil 'silent)
      (setq org-agenda-files (append org-agenda-files (list loose)))
      (should (equal (me-day-decide-tests--week-items)
                     '(("loja" . "sem NEXT") ("casa" . "nada fechado em 14 dias · sem NEXT"))))
      (let ((item (car (me/day-week-items))))
        (should (eq (plist-get item :kind) 'project))
        (should (equal (plist-get item :key) (concat "project::" (expand-file-name "loja.org" root))))
        (should (eq (plist-get item :sig) t))
        (should (equal (plist-get item :target) (expand-file-name "loja.org" root)))
        (should (equal (plist-get (plist-get item :item) :label) "loja"))))))

(ert-deftest me-day-decide-week-round-follows-the-scope ()
  "A file of two companies: only the tasks of the scope give its reasons."
  (me-day-decide-tests--with
      `(("inbox.org" . "")
        ("mista.org" . ,(concat "* NEXT Da casa\n* TODO Da firma\n:PROPERTIES:\n:TASK_PROFILE: acme\n:END:\n"
                                me-day-decide-tests--closed))
        ("casa.org" . "* TODO B1\n"))
    (should (equal (me-day-decide-tests--week-items "acme")
                   '(("mista" . "nada fechado em 14 dias · sem NEXT"))))
    (should (equal (mapcar (lambda (task) (plist-get task :title))
                           (plist-get (plist-get (car (me/day-week-items "acme")) :item) :tasks))
                   '("Da firma")))))

(ert-deftest me-day-decide-week-round-starts-goes-on-and-ends-with-c ()
  (me-day-decide-tests--panel me-day-decide-tests--week
    (let* ((org-clock-marker (make-marker))
           (count (length (me/day-decisions)))
           (needs (plist-get (me/day-data) :needs)))
      (me/week-review)
      (should (equal (me-day-decide-tests--shown) "loja"))
      (me-day-decide-tests--has "revisando a semana" "2 esperam" "Projeto · sem NEXT · 1 de 2")
      (should (= count (length (me/day-decisions))))
      (should (equal needs (plist-get (me/day-data) :needs)))
      (me-day-decide-tests--keys "p")
      (should (equal (me-day-decide-tests--shown) "casa"))
      (me/decide) ;. v z goes on with the round
      (should (equal (me-day-decide-tests--shown) "casa"))
      (me-day-decide-tests--keys "c")
      (should-not (string-search "revisando a semana" (me-day-decide-tests--text)))
      (me-day-decide-tests--has (format "%d esperam" count) "0 decididos"))))

(ert-deftest me-day-decide-week-x-x-leaves-a-project-as-it-is ()
  (me-day-decide-tests--panel me-day-decide-tests--week
    (let ((before (me-day-decide-tests--files-text root))
          (queue (lambda () (mapcar (lambda (task) (plist-get task :title))
                                    (plist-get (me/day-data) :queue)))))
      (let ((queued (funcall queue)))
        (me/week-review)
        (me-day-decide-tests--keys "x x")
        (should (equal (me-day-decide-tests--shown) "casa"))
        (me-day-decide-tests--has "1 adiados" "0 decididos")
        (should (equal before (me-day-decide-tests--files-text root)))
        (should (member "A1" queued))
        (should (equal queued (funcall queue)))))))

(ert-deftest me-day-decide-week-is-r-in-the-verbs-of-the-day ()
  (should (string-search "revisar a semana"
                         (format "%S" (transient-get-suffix 'me/day-verbs "r")))))

;;; What a project shows

(defconst me-day-decide-tests--project
  `(("inbox.org" . "")
    ("loja.org" . ,(concat "* TODO Entrega :milestone:\nDEADLINE: <2026-12-10 Thu>\n** TODO [#A] Roteiro\n"
                           "* TODO Medir\nSCHEDULED: <2026-12-28 Mon>\n"
                           "* WAIT Resposta\nDEADLINE: <2026-12-30 Wed>\n"
                           "* NEXT Ligar\n")))
  "A project with a late milestone that is a task too, and every kind of line.")

(defun me-day-decide-tests--history (root &rest rows)
  "Write the history file under ROOT with ROWS, each \"date,project,done,total\"."
  (with-temp-file (expand-file-name "agenda/history.csv" root)
    (insert "date,project,done,total,closed14\n")
    (dolist (row rows) (insert row ",0\n")))
  (setq me/dashboard--rows-cache nil))

(defun me-day-decide-tests--body ()
  "Return the parts of the project *Zerar* shows: between its title and its keys."
  (with-current-buffer "*Zerar*"
    (let ((parts (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n\n" t)))
      (butlast (nthcdr 2 parts)))))

(ert-deftest me-day-decide-week-project-shows-every-part-in-order ()
  (me-day-decide-tests--panel me-day-decide-tests--project
    (let ((me/dashboard-history-file "agenda/history.csv"))
      (me-day-decide-tests--history root "2026-12-17,loja,0,8")
      (me/week-review)
      (should (equal (me-day-decide-tests--body)
                     '("desde 17/12: 0 fechadas · abertas 8 → 5"
                       "⚑ Entrega  prazo 2026-12-10 · não termina"
                       "NEXT  Ligar\nTODO  [#A] Roteiro\nTODO  Medir  agendada 2026-12-28\nWAIT  Resposta  prazo 2026-12-30")))
      (me-day-decide-tests--has "Projeto · 1 marco atrasado · nada fechado em 14 dias" "e escolher"
                                "x x deixar como está")
      (with-current-buffer "*Zerar*"
        (goto-char (point-min))
        (dolist (title '("Entrega" "Ligar" "Roteiro" "Medir" "Resposta"))
          (search-forward title)
          (let ((task (get-text-property (line-beginning-position) 'me/decide-task)))
            (should (equal (car task) title))
            (should (equal (org-with-point-at (cdr task) (org-get-heading t t t t)) title))))))))

(ert-deftest me-day-decide-week-project-suggests-only-without-a-next ()
  "With a task in NEXT there is no suggestion, and no key for one."
  (me-day-decide-tests--week-round '(("inbox.org" . "") ("loja.org" . "* NEXT A1\n* TODO A2\n"))
    (let ((text (me-day-decide-tests--text)))
      (should-not (string-search "Sugestão" text))
      (should-not (string-search "y sugestão" text))
      (should (string-search "e escolher" text))))
  (me-day-decide-tests--week-round '(("inbox.org" . "") ("loja.org" . "* TODO A1\n* TODO A2\n"))
    (me-day-decide-tests--has "Sugestão: A1" "y sugestão para NEXT · e escolher")
    (with-current-buffer "*Zerar*"
      (goto-char (point-min))
      (search-forward "Sugestão:")
      (should (eq (get-text-property (1- (point)) 'face) 'success)))))

(ert-deftest me-day-decide-week-project-without-a-balance-says-the-closed ()
  "A short history and a file of two companies give only the closed count."
  (me-day-decide-tests--panel
      `(("inbox.org" . "")
        ("loja.org" . ,(concat "* TODO A1\n* DONE Feita\nCLOSED: [2026-12-18 Fri 10:00]\n"
                               "* DONE Antiga\nCLOSED: [2026-12-16 Wed 10:00]\n")))
    (let ((me/dashboard-history-file "agenda/history.csv"))
      (me-day-decide-tests--history root "2026-12-21,loja,0,8")
      (me/week-review)
      (should (equal (car (me-day-decide-tests--body)) "desde 17/12: 1 fechada"))))
  (me-day-decide-tests--panel
      `(("inbox.org" . "")
        ("mista.org" . ,(concat "* TODO Da casa\n* TODO Da firma\n:PROPERTIES:\n:TASK_PROFILE: acme\n:END:\n"
                                "* DONE Feita\n:PROPERTIES:\n:TASK_PROFILE: acme\n:END:\n")))
    (let ((me/dashboard-history-file "agenda/history.csv")
          (me/panel-scope "acme"))
      (me-day-decide-tests--history root "2026-12-17,mista,0,8")
      (me/week-review)
      (should (equal (car (me-day-decide-tests--body)) "desde 17/12: 0 fechadas")))))

(ert-deftest me-day-decide-week-project-suggestion-goes-by-the-rules ()
  "Due, under a late milestone, priority A, then the file; none put off or in NEXT."
  (me-day-decide-tests--with
      `(("inbox.org" . "")
        ("loja.org" . ,(concat "* NEXT N :milestone:\n* NEXT Agora\nSCHEDULED: <2026-12-20 Sun>\n"
                               "* TODO Primeira\n* TODO [#A] Importante\n"
                               "* TODO Marco :milestone:\nDEADLINE: <2026-12-10 Thu>\n** TODO Do marco\n"
                               "* TODO Vencida\nDEADLINE: <2026-12-23 Wed>\n* TODO Antes\nSCHEDULED: <2026-12-22 Tue>\n")))
    (let ((suggestion (lambda ()
                        (let* ((project (plist-get (car (me/day-week-items)) :item))
                               (next (me/decide--project-next project)))
                          (and next (cons (plist-get (car next) :title) (cdr next))))))
          (off (lambda (title)
                 (me/day--hide (concat (expand-file-name "loja.org" root) "::"
                                       (if (equal title "Do marco") "Marco::" "") title)))))
      (should (equal (funcall suggestion) '("Antes" . "agendada há 2 dias")))
      (funcall off "Antes")
      (should (equal (funcall suggestion) '("Vencida" . "venceu ontem")))
      (funcall off "Vencida")
      (should (equal (funcall suggestion) '("Do marco" . "marco venceu há 14 dias")))
      (funcall off "Do marco")
      (should (equal (funcall suggestion) '("Importante" . "prioridade A")))
      (funcall off "Importante")
      (should (equal (funcall suggestion) '("Primeira" . "próxima de loja")))
      (funcall off "Primeira")
      (should-not (funcall suggestion)))))

(ert-deftest me-day-decide-week-project-with-only-future-tasks-suggests-none ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO Depois\nSCHEDULED: <2999-01-01 Tue>\n"))
    (me/week-review)
    (should-not (string-search "Sugestão" (me-day-decide-tests--text)))
    (me-day-decide-tests--has "TODO  Depois  agendada 2999-01-01")))

(ert-deftest me-day-decide-week-project-shows-all-its-tasks ()
  (me-day-decide-tests--panel
      `(("inbox.org" . "")
        ("loja.org" . ,(mapconcat (lambda (i) (format "* TODO T%02d\n" i)) (number-sequence 1 25) "")))
    (me/week-review)
    (dotimes (i 25)
      (me-day-decide-tests--has (format "TODO  T%02d" (1+ i))))))

;;; The keys on a project

(defconst me-day-decide-tests--two
  `(("inbox.org" . "")
    ("loja.org" . ,(concat "* TODO A1\n* TODO A2\n* TODO A3\n* TODO A4\n* WAIT Espera\n"
                           me-day-decide-tests--closed))
    ("casa.org" . ,(concat "* TODO B1\n* TODO B2\n" me-day-decide-tests--closed))
    ("destino.org" . "* Estacionadas\n"))
  "Two projects that only miss a NEXT, and a place to refile to.")

(defun me-day-decide-tests--on-line (string)
  "Put point on the first line of *Zerar* below the title that has STRING."
  (switch-to-buffer "*Zerar*")
  (goto-char (point-min))
  (forward-line 3)
  (search-forward string)
  (forward-line 0))

(defun me-day-decide-tests--line ()
  "Return the text of the line of point in *Zerar*."
  (with-current-buffer "*Zerar*"
    (buffer-substring-no-properties (line-beginning-position) (line-end-position))))

(defun me-day-decide-tests--date (date)
  "Return a stand-in for `org-read-date' that answers DATE."
  (lambda (&rest _) (org-time-string-to-time date)))

(defmacro me-day-decide-tests--week-round (files &rest body)
  "Run BODY in the round of the week of FILES."
  (declare (indent 1))
  `(me-day-decide-tests--panel ,files
     (me/week-review)
     ,@body))

(ert-deftest me-day-decide-week-y-sets-the-suggestion-and-u-takes-it-back ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (me-day-decide-tests--keys "y")
    (should (equal (me-day-decide-tests--next root) '("A1")))
    (should (equal (me-day-decide-tests--shown) "casa"))
    (me-day-decide-tests--has "1 decididos")
    (me-day-decide-tests--keys "u")
    (should-not (me-day-decide-tests--next root))
    (should (equal (me-day-decide-tests--shown) "loja"))))

(ert-deftest me-day-decide-week-y-writes-nothing-with-a-next-or-without-a-suggestion ()
  (me-day-decide-tests--week-round
      `(("inbox.org" . "") ("loja.org" . "* NEXT A1\n* TODO A2\n"))
    (let ((before (me-day-decide-tests--files-text root)))
      (should (string-search "Já tem NEXT; e escolhe mais"
                             (cadr (should-error (me-day-decide-tests--keys "y") :type 'user-error))))
      (should (equal before (me-day-decide-tests--files-text root)))))
  (me-day-decide-tests--week-round
      '(("inbox.org" . "") ("loja.org" . "* TODO Depois\nSCHEDULED: <2999-01-01 Tue>\n"))
    (let ((before (me-day-decide-tests--files-text root)))
      (should (string-search "Sem sugestão"
                             (cadr (should-error (me-day-decide-tests--keys "y") :type 'user-error))))
      (should (equal before (me-day-decide-tests--files-text root)))
      (me-day-decide-tests--picking '("Depois ")
        (me-day-decide-tests--keys "e"))
      (should (equal (me-day-decide-tests--next root) '("Depois"))))))

(ert-deftest me-day-decide-week-e-takes-two-tasks-of-the-project-with-one-undo ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (me-day-decide-tests--picking '("A3 " "A2 ")
      (me-day-decide-tests--keys "e")
      (should (equal offered '("A1 · loja" "A2 · loja" "A3 · loja" "A4 · loja"))))
    (should (equal (me-day-decide-tests--next root) '("A2" "A3")))
    (me-day-decide-tests--keys "u")
    (should-not (me-day-decide-tests--next root))))

(ert-deftest me-day-decide-week-a-project-stays-while-a-reason-is-left ()
  "A late milestone and no NEXT: y leaves the milestone, a deadline solves it."
  (me-day-decide-tests--week-round
      `(("inbox.org" . "")
        ("loja.org" . ,(concat "* Entrega :milestone:\nDEADLINE: <2026-12-10 Thu>\n** TODO A1\n"
                               me-day-decide-tests--closed))
        ("casa.org" . ,(concat "* TODO B1\n" me-day-decide-tests--closed)))
    (me-day-decide-tests--has "Projeto · 1 marco atrasado · sem NEXT")
    (me-day-decide-tests--keys "y")
    (should (equal (me-day-decide-tests--shown) "loja"))
    (me-day-decide-tests--has "Projeto · 1 marco atrasado · 1 de 2")
    (me-day-decide-tests--on-line "⚑ Entrega")
    (cl-letf (((symbol-function 'org-read-date) (me-day-decide-tests--date "2027-06-01"))
              ((symbol-function 'completing-read) (lambda (&rest _) (error "Asked"))))
      (me-day-decide-tests--keys "d"))
    (should (string-search "DEADLINE: <2027-06-01" (me-day-decide-tests--read (expand-file-name "loja.org" root))))
    (should (equal (me-day-decide-tests--shown) "casa"))
    (me-day-decide-tests--keys "u")
    (should (equal (me-day-decide-tests--shown) "loja"))))

(ert-deftest me-day-decide-week-a-task-key-on-the-title-asks-which ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (setq offered (mapcar #'car choices))
                   "A2"))
                ((symbol-function 'org-read-date) (me-day-decide-tests--date "2027-01-05")))
        (me-day-decide-tests--keys "s"))
      (should (equal offered '("A1" "A2" "A3" "A4" "Espera")))
      (me-day-decide-tests--has "A2  agendada 2027-01-05"))))

(ert-deftest me-day-decide-week-m-marks-lines-and-w-moves-them-together ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (should (string-search "Nada para marcar"
                           (cadr (should-error (me-day-decide-tests--keys "m") :type 'user-error))))
    (me-day-decide-tests--keys "n m m m")
    (me-day-decide-tests--has "● 3 marcadas" "● TODO  A1" "● TODO  A2" "● TODO  A3")
    (should (equal (me-day-decide-tests--line) "TODO  A4"))
    (let ((asked 0))
      (cl-letf (((symbol-function 'org-refile-get-location)
                 (lambda (&rest _)
                   (cl-incf asked)
                   (list "Estacionadas" (expand-file-name "destino.org" root) nil 1))))
        (me-day-decide-tests--keys "w"))
      (should (= asked 1)))
    (let ((target (me-day-decide-tests--read (expand-file-name "destino.org" root))))
      (dolist (title '("A1" "A2" "A3"))
        (should (string-search title target))))
    (should (equal (me-day-decide-tests--shown) "loja"))
    (should (equal (me-day-decide-tests--line) "TODO  A4"))
    (should-not (string-search "marcada" (me-day-decide-tests--text)))))

(ert-deftest me-day-decide-week-marks-of-two-projects-are-kept ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (me-day-decide-tests--keys "n m")
    (me-day-decide-tests--keys "x x")
    (should (equal (me-day-decide-tests--shown) "casa"))
    (me-day-decide-tests--keys "n m")
    (me-day-decide-tests--has "● 2 marcadas" "● TODO  B1")))

(ert-deftest me-day-decide-week-n-and-p-go-through-the-lines ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (should (equal (me-day-decide-tests--line) "loja"))
    (me-day-decide-tests--keys "n")
    (should (equal (me-day-decide-tests--line) "TODO  A1"))
    (me-day-decide-tests--keys "p")
    (should (equal (me-day-decide-tests--line) "loja"))
    (me-day-decide-tests--keys "p")
    (should (equal (me-day-decide-tests--shown) "casa"))
    (should (equal (me-day-decide-tests--line) "casa"))
    (me-day-decide-tests--keys "n n n")
    (should (equal (me-day-decide-tests--shown) "loja"))
    (should (equal (me-day-decide-tests--line) "loja")))
  (me-day-decide-tests--week-round '(("inbox.org" . "") ("loja.org" . "* TODO A1\n"))
    (me-day-decide-tests--keys "n n")
    (should (equal (me-day-decide-tests--line) "loja"))))

(ert-deftest me-day-decide-week-point-stays-on-the-task-or-on-its-line ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (me-day-decide-tests--on-line "TODO  A3")
    (cl-letf (((symbol-function 'read-char-exclusive) (lambda (&rest _) ?A)))
      (me-day-decide-tests--keys ","))
    (should (equal (me-day-decide-tests--line) "TODO  [#A] A3"))
    (let ((at (with-current-buffer "*Zerar*" (line-number-at-pos))))
      (cl-letf (((symbol-function 'org-refile-get-location)
                 (lambda (&rest _)
                   (list "Estacionadas" (expand-file-name "destino.org" root) nil 1))))
        (me-day-decide-tests--keys "w"))
      (should (equal (me-day-decide-tests--shown) "loja"))
      (should (= at (with-current-buffer "*Zerar*" (line-number-at-pos)))))))

(ert-deftest me-day-decide-week-ret-opens-the-task-or-the-file ()
  (me-day-decide-tests--week-round me-day-decide-tests--two
    (me-day-decide-tests--on-line "TODO  A2")
    (me-day-decide-tests--keys "RET")
    (should (equal (buffer-file-name) (expand-file-name "loja.org" root)))
    (should (looking-at-p "\\* TODO A2"))
    (delete-other-windows)
    (switch-to-buffer "*Zerar*")
    (goto-char (point-min))
    (with-current-buffer (find-file-noselect (expand-file-name "loja.org" root))
      (goto-char (point-min)))
    (me-day-decide-tests--keys "RET")
    (should (equal (buffer-file-name) (expand-file-name "loja.org" root)))
    (should (= (point) 1))))

;;; The page of the week

(defconst me-day-decide-tests--page
  `(("inbox.org" . "* TODO Sem data\n* TODO Outra sem data\n")
    ("loja.org" . ,(concat "* TODO A1\n" me-day-decide-tests--closed me-day-decide-tests--closed))
    ("casa.org" . ,(concat "* TODO B1\n" me-day-decide-tests--closed))
    ("obra.org" . ,(concat "* NEXT C1\n" me-day-decide-tests--closed))
    ("mar.org" . "* WAIT Espera\n* DONE Velha\nCLOSED: [2026-12-15 Tue 10:00]\n"))
  "Two projects to review, one in order and one that only waits.")

(defun me-day-decide-tests--page-text ()
  "Return what *Zerar* shows below its header."
  (with-current-buffer "*Zerar*"
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest me-day-decide-week-page-opens-at-once-with-nothing-to-review ()
  (me-day-decide-tests--week-round
      `(("inbox.org" . "") ("obra.org" . ,(concat "* NEXT C1\n" me-day-decide-tests--closed)))
    (should (string-prefix-p "Semana\n" (me-day-decide-tests--page-text)))
    (me-day-decide-tests--has "Fechadas desde 17/12 (1)\n  obra  1\n" "Em NEXT (1)\n  C1 · obra\n"
                              "Deixados como estão (0)\n  nada\n"
                              "Ainda esperam\n  inbox 0 · atrasadas 0 · WAIT 0\n"
                              "c fila inteira · v d dashboard · u desfazer")))

(ert-deftest me-day-decide-week-page-ends-the-round-with-every-part ()
  "Two solved and one left: the closed by project add up to those of the balance."
  (me-day-decide-tests--panel
      (append me-day-decide-tests--page
              `(("sul.org" . ,(concat "* TODO S1\n" me-day-decide-tests--closed))))
    (let ((me/dashboard-history-file "agenda/history.csv"))
      (apply #'me-day-decide-tests--history root
             (mapcar (lambda (name) (format "2026-12-17,%s,0,1" name))
                     '("loja" "casa" "obra" "mar" "sul")))
      (me/week-review)
      (me-day-decide-tests--keys "y y x x")
      (me-day-decide-tests--has
       "saldo desde 17/12  " "fechadas 5"
       "Fechadas desde 17/12 (5)\n  loja  2\n  casa  1\n  obra  1\n  sul  1\n"
       "Em NEXT (3)\n" "  A1 · loja\n" "  B1 · casa\n"
       "Deixados como estão (1)\n  sul · sem NEXT\n"
       "Ainda esperam\n  inbox 2 · atrasadas 0 · WAIT 1\n")
      (should-not (string-search "previsão" (me-day-decide-tests--page-text))))))

(ert-deftest me-day-decide-week-page-counts-from-the-first-day-there-is ()
  (me-day-decide-tests--panel me-day-decide-tests--page
    (let ((me/dashboard-history-file "agenda/history.csv"))
      (me-day-decide-tests--history root "2026-12-22,loja,0,1")
      (me/week-review)
      (me-day-decide-tests--keys "x x x x")
      (me-day-decide-tests--has "saldo desde 22/12  " "Fechadas desde 22/12 (4)"))))

(ert-deftest me-day-decide-week-page-shows-no-balance-without-a-history ()
  (dolist (file (list "agenda/history.csv" nil))
    (me-day-decide-tests--panel me-day-decide-tests--page
      (let ((me/dashboard-history-file file))
        (setq me/dashboard--rows-cache nil)
        (me/week-review)
        (me-day-decide-tests--keys "x x x x")
        (should-not (string-search "saldo" (me-day-decide-tests--page-text)))
        (me-day-decide-tests--has "Fechadas desde 17/12 (4)" "Deixados como estão (2)")))))

(ert-deftest me-day-decide-week-page-keys-write-nothing-and-u-brings-a-project-back ()
  (me-day-decide-tests--week-round me-day-decide-tests--page
    (me-day-decide-tests--keys "x x y")
    (should (equal (car (split-string (me-day-decide-tests--page-text) "\n")) "Semana"))
    (let ((before (me-day-decide-tests--files-text root)))
      (dolist (key '("y" "e" "RET"))
        (should (string-search "Nada para fazer nesta página"
                               (cadr (should-error (me-day-decide-tests--keys key) :type 'user-error)))))
      (should (equal before (me-day-decide-tests--files-text root))))
    (me-day-decide-tests--keys "u")
    (should (equal (me-day-decide-tests--shown) "casa"))))

;;; The colours of the states

(defun me-day-decide-tests--face (string)
  "Return the foremost face of the first STRING in *Zerar*."
  (with-current-buffer "*Zerar*"
    (save-excursion
      (goto-char (point-min))
      (search-forward string)
      (car (ensure-list (get-text-property (match-beginning 0) 'face))))))

(defun me-day-decide-tests--faces (&rest pairs)
  "Check the face of each STRING of PAIRS, (STRING FACE), in *Zerar*."
  (dolist (pair pairs)
    (should (equal (list (car pair) (me-day-decide-tests--face (car pair))) pair))))

(defconst me-day-decide-tests--risky
  '(("inbox.org" . "")
    ("loja.org" . "* TODO Entrega :milestone:\nDEADLINE: <2026-12-10 Thu>\n** TODO A1\n* TODO Feira :milestone:\nDEADLINE: <2026-12-30 Wed>\n** TODO A2\n"))
  "A project with a late milestone, one at risk, nothing closed and no NEXT.")

(ert-deftest me-day-decide-colours-say-the-kind-of-a-late-task-and-of-a-question ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO Pagar\nSCHEDULED: <2026-12-21 Mon>\n"))
    (me/decide)
    (me-day-decide-tests--faces '("Atrasado" error) '("1 de 1" shadow) '("Pagar" me/decide-title)))
  (me-day-decide-tests--panel '(("inbox.org" . ""))
    (me-day-decide-tests--write "features/fa/decisions.md" me-day-decide-tests--question)
    (me/decide)
    (me-day-decide-tests--faces '("Pergunta" warning) '("1 de 2" shadow))))

(ert-deftest me-day-decide-colours-say-the-reasons-of-a-project ()
  (me-day-decide-tests--week-round me-day-decide-tests--risky
    (me-day-decide-tests--faces '("Projeto" shadow)
                                '("1 marco atrasado" error)
                                '("1 marco em risco" warning)
                                '("nada fechado" shadow)
                                '("sem NEXT" warning)
                                '("1 de 1" shadow)
                                '("loja" me/decide-title))
    (should (string-search "Projeto · 1 marco atrasado · 1 marco em risco · nada fechado em 14 dias · sem NEXT · 1 de 1\n\nloja\n\n"
                           (me-day-decide-tests--text)))))

;;;; The body

(defconst me-day-decide-tests--states
  `(("inbox.org" . "")
    ("loja.org" . ,(concat "* TODO Entrega :milestone:\nDEADLINE: <2026-12-10 Thu>\n** TODO Roteiro\n"
                           "* NEXT Ligar\nSCHEDULED: <2026-12-20 Sun> DEADLINE: <2026-12-30 Wed>\n"
                           "* TODO Hoje\nSCHEDULED: <2026-12-24 Thu>\n"
                           "* WAIT Resposta\nDEADLINE: <2026-12-18 Fri>\n"
                           me-day-decide-tests--closed)))
  "A project with a late milestone and every state and kind of date.")

(ert-deftest me-day-decide-colours-say-the-states-of-a-project ()
  (me-day-decide-tests--week-round me-day-decide-tests--states
    (me-day-decide-tests--faces '("1 marco atrasado" error)
                                '("1 fechada" org-done)
                                '("desde " nil)
                                '("⚑" error)
                                '("prazo 2026-12-10" error)
                                '("Entrega" nil)
                                '(" · fim em" shadow)
                                '("NEXT" success)
                                '("Ligar" nil)
                                '("agendada 2026-12-20" error)
                                '("prazo 2026-12-30" shadow)
                                '("TODO" nil)
                                '("Roteiro" nil)
                                '("agendada 2026-12-24" shadow) ;. today is not late
                                '("WAIT" warning)
                                '("prazo 2026-12-18" shadow)))) ;. the queue does not count it late

(ert-deftest me-day-decide-colours-say-a-milestone-at-risk-and-a-closed-count-of-0 ()
  (me-day-decide-tests--week-round
      '(("inbox.org" . "")
        ("loja.org" . "* TODO Feira :milestone:\nDEADLINE: <2026-12-30 Wed>\n** TODO A2\n"))
    (me-day-decide-tests--faces '("1 marco em risco" warning)
                                '("⚑" warning)
                                '("prazo 2026-12-30" warning)
                                '("Feira" nil)
                                '("0 fechadas" nil))))

(ert-deftest me-day-decide-colours-say-the-states-of-the-other-kinds ()
  (me-day-decide-tests--panel
      '(("inbox.org" . "")
        ("loja.org" . "* NEXT Pagar\nSCHEDULED: <2026-12-21 Mon> DEADLINE: <2026-12-30 Wed>\nnota\n"))
    (me/decide)
    (me-day-decide-tests--faces '("NEXT" success) '("agendada <2026-12-21" error)
                                '("prazo <2026-12-30" shadow) '("nota" nil))
    (should (string-search "NEXT  agendada <2026-12-21 Mon>  prazo <2026-12-30 Wed>\nnota"
                           (me-day-decide-tests--text))))
  (me-day-decide-tests--panel
      '(("inbox.org" . "") ("loja.org" . "* WAIT Espera\nSCHEDULED: <2026-12-21 Mon>\n"))
    (me/decide)
    (me-day-decide-tests--faces '("Em WAIT" warning) '("WAIT · loja" shadow)
                                '("WAIT  agendada" warning) '("agendada" shadow))))

(ert-deftest me-day-decide-colours-keep-the-keys-on-their-task ()
  (me-day-decide-tests--week-round me-day-decide-tests--states
    (me-day-decide-tests--on-line "NEXT  Ligar")
    (me-day-decide-tests--keys "m")
    (me-day-decide-tests--has "● NEXT  Ligar")
    (me-day-decide-tests--on-line "NEXT  Ligar")
    (me-day-decide-tests--keys "m") ;. unmarks it
    (should-not (string-search "marcada" (me-day-decide-tests--text)))
    (me-day-decide-tests--keys "n")
    (me-day-decide-tests--on-line "WAIT  Resposta")
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "DONE"))
              ((symbol-function 'org-todo)
               (let ((todo (symbol-function 'org-todo)))
                 (lambda (&optional arg) (interactive) (funcall todo (or arg "DONE"))))))
      (me-day-decide-tests--keys "t"))
    (should (string-search "DONE Resposta" (me-day-decide-tests--read (expand-file-name "loja.org" root))))))

;;;; The pages

(ert-deftest me-day-decide-colours-head-the-page-of-tomorrow ()
  (me-day-decide-tests--panel '(("inbox.org" . "") ("loja.org" . "* TODO A1\n"))
    (me/day-close)
    (me-day-decide-tests--faces '("Amanhã" me/panel-section)
                                '(". Foco hoje" nil)
                                '("Fechadas hoje (0)" me/panel-section)
                                '("Adiadas (0)" me/panel-section)
                                '("Em NEXT (0)" me/panel-section)
                                '("Sugestões (" me/panel-section)
                                '("nada" nil))))

(ert-deftest me-day-decide-colours-head-the-page-of-the-week-and-count-what-waits ()
  (me-day-decide-tests--week-round me-day-decide-tests--page
    (me-day-decide-tests--keys "x x x x")
    (me-day-decide-tests--faces '("Semana" me/panel-section)
                                '("Fechadas desde" me/panel-section)
                                '("loja  2" nil)
                                '("Em NEXT (1)" me/panel-section)
                                '("Deixados como estão (2)" me/panel-section)
                                '("sem NEXT" warning)
                                '("Ainda esperam" me/panel-section)
                                '("inbox 2" warning)
                                '("atrasadas 0" shadow)
                                '("WAIT 1" warning)))
  (me-day-decide-tests--week-round
      '(("inbox.org" . "")
        ("loja.org" . "* NEXT A\nSCHEDULED: <2026-12-21 Mon>\n* TODO B\nSCHEDULED: <2026-12-21 Mon>\n* TODO C\nSCHEDULED: <2026-12-21 Mon>\n"))
    (me-day-decide-tests--keys "x x")
    (me-day-decide-tests--faces '("inbox 0" shadow) '("atrasadas 3" error) '("WAIT 0" shadow))))

(ert-deftest me-day-decide-colours-leave-the-day-panel-text ()
  (should-not (next-property-change 0 (me/day--section "Ainda esperam" '("nada")))))

(provide 'me-day-decide-tests)
;;; me-day-decide-tests.el ends here
