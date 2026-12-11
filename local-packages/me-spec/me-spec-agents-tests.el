;;; me-spec-agents-tests.el --- Tests for me-spec-agents -*- lexical-binding: t -*-

;; Run:  make check-packages (from the repository root)

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-spec-agents)
(require 'me-spec-org)
(require 'me-spec-cockpit)

(defvar me/claude-attention-buffers)

(defmacro me-spec-agents-tests--with-agents (spec &rest body)
  "Run BODY with fake agent buffers.
SPEC is a list of (NAME KIND DIR STATE): KIND is `claude' or `shell'; for
a Claude buffer STATE goes to `me/claude-attention-buffers', for a shell
it is what `agent-shell-status' returns there."
  (declare (indent 1))
  `(let* ((made (mapcar (lambda (entry)
                          (let ((buffer (get-buffer-create (nth 0 entry))))
                            (with-current-buffer buffer
                              (setq default-directory (nth 2 entry)))
                            (cons buffer entry)))
                        ,spec))
          (me/claude-attention-buffers
           (delq nil (mapcar (lambda (m) (and (eq (nth 2 m) 'claude) (nth 4 m)
                                              (cons (car m) (nth 4 m))))
                             made))))
     (unwind-protect
         (cl-letf (((symbol-function 'me/spec-agents--claude-buffers)
                    (lambda () (mapcar #'car (seq-filter (lambda (m) (eq (nth 2 m) 'claude)) made))))
                   ((symbol-function 'me/spec-agents--shell-buffers)
                    (lambda () (mapcar #'car (seq-filter (lambda (m) (eq (nth 2 m) 'shell)) made))))
                   ((symbol-function 'agent-shell-status)
                    (lambda () (nth 3 (cdr (assq (current-buffer) made))))))
           ,@body)
       (mapc (lambda (m) (kill-buffer (car m))) made))))

(ert-deftest me-spec-agents-list ()
  "Agents come from both front ends, those that need the user first."
  (me-spec-agents-tests--with-agents
      '(("claude: a" claude "/tmp/a/" nil)
        ("claude: b" claude "/tmp/b/" finished)
        ("Claude @ c" shell "/tmp/c/" busy)
        ("claude: d" claude "/tmp/d/" waiting)
        ("Claude @ e" shell "/tmp/e/" blocked))
    (let ((agents (me/spec-agents)))
      (should (equal (mapcar (lambda (a) (plist-get a :name)) agents)
                     '("claude: d" "Claude @ e" "claude: b" "Claude @ c" "claude: a")))
      (should (equal (mapcar (lambda (a) (plist-get a :state)) agents)
                     '(waiting waiting finished busy idle)))
      (should (equal (plist-get (car agents) :dir) "/tmp/d/"))
      (should (equal (plist-get (nth 1 agents) :kind) 'shell)))))

(ert-deftest me-spec-agents-send ()
  "Text goes to the agent's input without a submit."
  (let ((buffer (get-buffer-create "claude: send")) sent inserted)
    (unwind-protect
        (cl-letf (((symbol-function 'claude-code-ide--terminal-send-string)
                   (lambda (text) (setq sent (cons (current-buffer) text))))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args) (setq inserted args)))
                  ((symbol-function 'pop-to-buffer) #'ignore))
          (me/spec-agents-send (list :buffer buffer :kind 'claude) "/x one")
          (should (equal sent (cons buffer "/x one")))
          (me/spec-agents-send (list :buffer buffer :kind 'shell) "/x two")
          (should (equal (plist-get inserted :text) "/x two"))
          (should-not (plist-get inserted :submit))
          (should (eq (plist-get inserted :shell-buffer) buffer)))
      (kill-buffer buffer))))

(ert-deftest me-spec-agents-propose-from-task ()
  "The task heading becomes a one-line /openspec-propose for the chosen agent."
  (let ((file (make-temp-file "me-spec-agents" nil ".org"))
        sent)
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (insert "* TODO Painel: tirar a nota das linhas sem cobrança\nCorpo.\n")
          (goto-char (point-max))
          (cl-letf (((symbol-function 'me/spec-agents--choose)
                     (lambda (_prompt) (list :buffer (current-buffer) :kind 'claude)))
                    ((symbol-function 'me/spec-agents-send)
                     (lambda (agent text) (setq sent (cons agent text)))))
            (me/spec-org-propose))
          (should (string-prefix-p
                   "/openspec-propose Painel: tirar a nota das linhas sem cobrança (task Org: "
                   (cdr sent)))
          (should (string-match-p (concat (regexp-quote (abbreviate-file-name file)) ":1;")
                                  (cdr sent)))
          (should-not (string-match-p "\n" (cdr sent)))
          (set-buffer-modified-p nil)
          (kill-buffer))
      (delete-file file))))

(ert-deftest me-spec-agents-cockpit-section ()
  "The cockpit opens with the agents; RET switches to one."
  (let ((me/spec-store (make-temp-file "me-spec-agents" t)))
    (unwind-protect
        (me-spec-agents-tests--with-agents
            '(("claude: d" claude "/tmp/d/" waiting)
              ("Claude @ c" shell "/tmp/c/" busy))
          (with-temp-buffer
            (me/spec-cockpit-mode)
            (let ((inhibit-read-only t)
                  (org-agenda-files nil))
              (me/spec-cockpit--insert me/spec-store (list :matched nil) nil))
            (let ((text (buffer-string)))
              (should (string-match "^Agents" text))
              (should (string-match-p "^  ● waiting   claude: d +/tmp/d/$" text))
              (should (string-match-p "^  ◐ busy      Claude @ c +/tmp/c/$" text)))
            (goto-char (point-min))
            (re-search-forward "claude: d")
            (let (shown)
              (cl-letf (((symbol-function 'pop-to-buffer)
                         (lambda (buffer &rest _) (setq shown buffer))))
                (me/spec-cockpit-visit))
              (should (equal (buffer-name shown) "claude: d")))))
      (delete-directory me/spec-store t))))

;;; Comment to an agent

(ert-deftest me-spec-agents-choose-prefers-project ()
  "A session whose directory holds the file comes first."
  (me-spec-agents-tests--with-agents
      '(("claude: x" claude "/tmp/x/" waiting)
        ("claude: y" claude "/tmp/y/" nil))
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (setq offered (all-completions "" table))
                   (car offered))))
        (should (equal (plist-get (me/spec-agents--choose "P: " "/tmp/y/src/a.el") :name)
                       "claude: y"))
        (should (string-prefix-p "claude: y" (car offered)))))))

(ert-deftest me-spec-agents-comment-file ()
  "In a file buffer the comment carries the file and line, or the region's lines."
  (let ((file (make-temp-file "me-spec-agents" nil ".el")) sent)
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (insert "one\ntwo\nthree\n")
          (cl-letf (((symbol-function 'me/spec-agents--choose)
                     (lambda (_prompt &optional hint) (list :hint hint)))
                    ((symbol-function 'me/spec-agents-send)
                     (lambda (agent text) (setq sent (cons agent text)))))
            (goto-char (point-min)) (forward-line 1)
            (me/spec-agents-comment "rename this")
            (should (equal (cdr sent) (format "Em %s:2: rename this" file)))
            (should (equal (plist-get (car sent) :hint) file))
            (transient-mark-mode 1)
            (set-mark (point-min)) (goto-char (point-max)) (forward-line -1)
            (activate-mark)
            (me/spec-agents-comment "all of it")
            (should (equal (cdr sent) (format "Em %s:1-3: all of it" file))))
          (set-buffer-modified-p nil)
          (kill-buffer))
      (delete-file file))))

(ert-deftest me-spec-agents-comment-no-place ()
  "Without a file or a diff hunk at point the command refuses."
  (with-temp-buffer
    (should-error (me/spec-agents-comment "x") :type 'user-error)))

;;; Apply from the cockpit

(ert-deftest me-spec-agents-cockpit-apply ()
  "a on a change or one of its tasks types /openspec-apply-change."
  (let ((me/spec-store (make-temp-file "me-spec-agents" t)) sent)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "changes/ca" me/spec-store) t)
          (with-temp-file (expand-file-name "changes/ca/tasks.md" me/spec-store)
            (insert "## 1. Todo\n\n- [ ] 1.1 Do it\n- [ ] 1.2 Then that\n"))
          (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                    ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                    ((symbol-function 'me/spec-org-linked) (lambda () nil))
                    ((symbol-function 'me/spec-agents--choose)
                     (lambda (&rest _) (list :name "s")))
                    ((symbol-function 'me/spec-agents-send)
                     (lambda (_agent text) (setq sent text))))
            (with-temp-buffer
              (me/spec-cockpit-mode)
              (let ((inhibit-read-only t))
                (me/spec-cockpit--insert me/spec-store (list :matched nil) nil))
              (goto-char (point-min))
              (re-search-forward "^  ca ")
              (me/spec-cockpit-apply)
              (should (equal sent "/openspec-apply-change ca"))
              (re-search-forward "^      1.2")
              (me/spec-cockpit-apply)
              (should (equal sent "/openspec-apply-change ca (só a task 1.2: Then that)"))
              (goto-char (point-min))
              (should-error (me/spec-cockpit-apply) :type 'user-error))))
      (delete-directory me/spec-store t))))

;;; Archive from the cockpit

(ert-deftest me-spec-agents-cockpit-archive ()
  "A on a change or one of its tasks types /openspec-archive-change."
  (let ((me/spec-store (make-temp-file "me-spec-agents" t)) sent)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "changes/ca" me/spec-store) t)
          (with-temp-file (expand-file-name "changes/ca/tasks.md" me/spec-store)
            (insert "## 1. Todo\n\n- [ ] 1.1 Do it\n"))
          (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                    ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                    ((symbol-function 'me/spec-org-linked) (lambda () nil))
                    ((symbol-function 'me/spec-agents--choose)
                     (lambda (&rest _) (list :name "s")))
                    ((symbol-function 'me/spec-agents-send)
                     (lambda (_agent text) (setq sent text))))
            (with-temp-buffer
              (me/spec-cockpit-mode)
              (let ((inhibit-read-only t))
                (me/spec-cockpit--insert me/spec-store (list :matched nil) nil))
              (goto-char (point-min))
              (re-search-forward "^      1.1")
              (me/spec-cockpit-archive)
              (should (equal sent "/openspec-archive-change ca"))
              (goto-char (point-min))
              (should-error (me/spec-cockpit-archive) :type 'user-error))))
      (delete-directory me/spec-store t))))

;;; Worktree per change

(ert-deftest me-spec-agents-worktree ()
  "w makes a sibling worktree on a branch named after the change, then opens it."
  (let* ((root (make-temp-file "me-spec-wt" t))
         (repo (expand-file-name "app" root))
         opened)
    (unwind-protect
        (progn
          (make-directory repo)
          (let ((default-directory (file-name-as-directory repo)))
            (dolist (args '(("init" "-q" "-b" "master")
                            ("-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q"
                             "--allow-empty" "-m" "init")))
              (should (zerop (apply #'call-process "git" nil nil nil args)))))
          (cl-letf (((symbol-function 'me/spec-cockpit--open-worktree)
                     (lambda (dir) (push dir opened))))
            (me/spec-cockpit-worktree "ca" repo)
            (let ((wt (expand-file-name "ca" root)))
              (should (file-directory-p wt))
              (should (equal (string-trim
                              (shell-command-to-string
                               (format "git -C %s branch --show-current" (shell-quote-argument wt))))
                             "ca"))
              (should (equal (car opened) (file-name-as-directory wt)))
              ;; A second w reuses the worktree.
              (me/spec-cockpit-worktree "ca" repo)
              (should (= (length opened) 2))
              (should (equal (car opened) (file-name-as-directory wt))))))
      (delete-directory root t))))

;;; Diff of a change's worktree

(ert-deftest me-spec-agents-diff ()
  "d diffs the change's worktree against where it branched."
  (let* ((root (make-temp-file "me-spec-wt" t))
         (repo (expand-file-name "app" root))
         (git (lambda (dir &rest args)
                (let ((default-directory (file-name-as-directory dir)))
                  (with-temp-buffer
                    (should (zerop (apply #'call-process "git" nil t nil
                                          "-c" "user.name=t" "-c" "user.email=t@t" args)))
                    (string-trim (buffer-string))))))
         diffed)
    (unwind-protect
        (progn
          (make-directory repo)
          (funcall git repo "init" "-q" "-b" "master")
          (funcall git repo "commit" "-q" "--allow-empty" "-m" "init")
          (let ((base (funcall git repo "rev-parse" "HEAD"))
                (wt (file-name-as-directory (expand-file-name "ca" root))))
            (cl-letf (((symbol-function 'me/spec-cockpit--open-worktree) #'ignore)
                      ((symbol-function 'project-known-project-roots)
                       (lambda () (list "~/other/" wt)))
                      ((symbol-function 'magit-diff-range)
                       (lambda (rev &rest _) (setq diffed (cons default-directory rev)))))
              (me/spec-cockpit-worktree "ca" repo)
              (funcall git wt "commit" "-q" "--allow-empty" "-m" "work")
              (funcall git repo "commit" "-q" "--allow-empty" "-m" "main moves on")
              (me/spec-cockpit-diff "ca")
              (should (equal diffed (cons wt base)))
              (should-error (me/spec-cockpit-diff "cz") :type 'user-error))))
      (delete-directory root t))))

;;; Past sessions

(ert-deftest me-spec-agents-sessions ()
  "Past sessions come newest first, titled by their newest AI title or first prompt."
  (let* ((home (make-temp-file "me-spec-home" t))
         (process-environment (cons (concat "HOME=" home) process-environment))
         (default-directory (file-name-as-directory home))
         (dir (me/spec-agents--sessions-dir "/tmp/wt.a/")))
    (unwind-protect
        (progn
          (should (equal (file-name-nondirectory dir) "-tmp-wt-a"))
          (make-directory dir t)
          (with-temp-file (expand-file-name "old.jsonl" dir)
            (insert "{\"type\":\"user\",\"message\":{\"content\":\"<command>x</command>\"}}\n"
                    "{\"type\":\"user\",\"message\":{\"content\":\"Faz o\\nteste\"}}\n"))
          (set-file-times (expand-file-name "old.jsonl" dir) (time-subtract nil 3600))
          (with-temp-file (expand-file-name "new.jsonl" dir)
            (insert "{\"type\":\"ai-title\",\"aiTitle\":\"Primeiro\"}\n"
                    "{\"type\":\"user\",\"message\":{\"content\":\"oi\"}}\n"
                    "{\"type\":\"ai-title\",\"aiTitle\":\"Título \\\"novo\\\"\"}\n"))
          (should (equal (mapcar (lambda (s) (list (nth 0 s) (nth 1 s)))
                                 (me/spec-agents--sessions "/tmp/wt.a/"))
                         '(("new" "Título \"novo\"") ("old" "Faz o teste")))))
      (delete-directory home t))))

(ert-deftest me-spec-agents-embark-target ()
  "An ID at point is an Embark target; in code only Qn and Dn are."
  (with-temp-buffer
    (insert "veja a D27 e a 2.1")
    (goto-char 9)
    (should (equal (me/spec-embark-target) '(openspec-id . "D27")))
    (goto-char (point-max))
    (should (equal (me/spec-embark-target) '(openspec-id . "2.1")))
    (emacs-lisp-mode)
    (should-not (me/spec-embark-target))))

(ert-deftest me-spec-agents-cockpit-archive-marked ()
  "m marks changes; A then types one request for all of them and clears the marks."
  (let ((me/spec-store (make-temp-file "me-spec-agents" t)) sent)
    (unwind-protect
        (progn
          (dolist (change '("ca" "cb" "cc"))
            (make-directory (expand-file-name (concat "changes/" change) me/spec-store) t)
            (with-temp-file (expand-file-name (format "changes/%s/tasks.md" change) me/spec-store)
              (insert "## 1. Todo\n\n- [ ] 1.1 Do it\n")))
          (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                    ((symbol-function 'me/spec-org-deliveries) (lambda () nil))
                    ((symbol-function 'me/spec-org-linked) (lambda () nil))
                    ((symbol-function 'me/spec-cockpit--running) (lambda () nil))
                    ((symbol-function 'me/spec-agents--choose)
                     (lambda (&rest _) (list :name "s")))
                    ((symbol-function 'me/spec-agents-send)
                     (lambda (_agent text) (setq sent text))))
            (with-temp-buffer
              (me/spec-cockpit-mode)
              (setq me/spec-cockpit--scope (list :matched nil))
              (me/spec-cockpit-refresh)
              (goto-char (point-min))
              (re-search-forward "^  ca ")
              (me/spec-cockpit-mark)
              (goto-char (point-min))
              (re-search-forward "^  cc ")
              (me/spec-cockpit-mark)
              (should (string-match-p "^\\* ca " (buffer-string)))
              (should (string-match-p "^\\* cc " (buffer-string)))
              (me/spec-cockpit-archive)
              (should (equal sent "/openspec-archive-change ca (depois, um de cada vez, também: cc)"))
              (should-not me/spec-cockpit--marked)
              (should-not (string-match-p "^\\* " (buffer-string))))))
      (delete-directory me/spec-store t))))

(provide 'me-spec-agents-tests)
;;; me-spec-agents-tests.el ends here
