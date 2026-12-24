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
        (let ((org-log-done 'time)) (org-todo "DONE")))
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

(provide 'me-day-decide-tests)
;;; me-day-decide-tests.el ends here
