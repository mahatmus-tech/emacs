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
SPEC is a list of (NAME DIR STATE BUSY): STATE goes to
`me/claude-attention-buffers'; BUSY is what the session file shows."
  (declare (indent 1))
  `(let* ((made (mapcar (lambda (entry)
                          (let ((buffer (get-buffer-create (nth 0 entry))))
                            (with-current-buffer buffer
                              (setq default-directory (nth 1 entry)))
                            (cons buffer entry)))
                        ,spec))
          (me/claude-attention-buffers
           (delq nil (mapcar (lambda (m) (and (nth 3 m) (cons (car m) (nth 3 m))))
                             made))))
     (unwind-protect
         (cl-letf (((symbol-function 'me/spec-agents--claude-buffers)
                    (lambda () (mapcar #'car made)))
                   ((symbol-function 'me/spec-agents--last)
                    (lambda (buffer &rest _) (list :busy (nth 4 (assq buffer made))))))
           ,@body)
       (mapc (lambda (m) (kill-buffer (car m))) made))))

(ert-deftest me-spec-agents-list ()
  "Agents need the user first; a mark wins over a running turn."
  (me-spec-agents-tests--with-agents
      '(("claude: a" "/tmp/a/" nil nil)
        ("claude: b" "/tmp/b/" finished nil)
        ("claude: c" "/tmp/c/" nil t)
        ("claude: d" "/tmp/d/" waiting t))
    (let ((agents (me/spec-agents)))
      (should (equal (mapcar (lambda (a) (plist-get a :name)) agents)
                     '("claude: d" "claude: b" "claude: c" "claude: a")))
      (should (equal (mapcar (lambda (a) (plist-get a :state)) agents)
                     '(waiting finished busy idle)))
      (should (equal (plist-get (car agents) :dir) "/tmp/d/")))))

(ert-deftest me-spec-agents-send ()
  "Text goes to the agent's input without a submit."
  (let ((buffer (get-buffer-create "claude: send")) sent)
    (unwind-protect
        (cl-letf (((symbol-function 'claude-code-ide--terminal-send-string)
                   (lambda (text) (setq sent (cons (current-buffer) text))))
                  ((symbol-function 'pop-to-buffer) #'ignore))
          (me/spec-agents-send (list :buffer buffer :kind 'claude) "/x one")
          (should (equal sent (cons buffer "/x one"))))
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
            '(("claude: d" "/tmp/d/" waiting nil)
              ("claude: c" "/tmp/c/" nil t))
          (with-temp-buffer
            (me/spec-cockpit-mode)
            (let ((inhibit-read-only t)
                  (org-agenda-files nil))
              (me/spec-cockpit--insert me/spec-store (list :matched nil) nil))
            (let ((text (buffer-string)))
              (should (string-match "^Agentes" text))
              (should (string-match-p "^  ● espera    claude: d +/tmp/d/$" text))
              (should (string-match-p "^  ◐ ocupado   claude: c +/tmp/c/$" text)))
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
      '(("claude: x" "/tmp/x/" waiting nil)
        ("claude: y" "/tmp/y/" nil nil))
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

;;; Subagents

(defun me-spec-agents-tests--json (object)
  "Return OBJECT, an alist, as one line of JSON."
  (json-serialize object))

(defun me-spec-agents-tests--prompt (text &optional time)
  "Return the line of a subagent's first prompt TEXT, sent at TIME."
  (me-spec-agents-tests--json
   `((type . "user") (cwd . "/tmp/w")
     (timestamp . ,(or time "2026-12-24T10:00:00.000Z"))
     (message . ((content . ,text))))))

(defun me-spec-agents-tests--answer (stop &optional time)
  "Return the line of an answer with stop reason STOP and a tool call at TIME."
  (me-spec-agents-tests--json
   `((type . "assistant")
     (timestamp . ,(or time "2026-12-24T10:01:00.000Z"))
     (message . ((model . "claude-sonnet-5-5") (stop_reason . ,stop)
                 (content . ,(if (equal stop "tool_use")
                                 (vector '((type . "tool_use") (name . "Bash")
                                           (input . ((command . "make check")))))
                               (vector '((type . "text") (text . "done"))))))))))

(defun me-spec-agents-tests--result (text)
  "Return the line of a user entry whose content is the part TEXT."
  (me-spec-agents-tests--json
   `((type . "user") (message . ((content . ,(vector `((type . "text") (text . ,text)))))))))

(defun me-spec-agents-tests--subagent (session id meta &rest lines)
  "Write subagent ID of the SESSION file with META and LINES.
META is the text of its meta.json, nil for none."
  (let ((base (expand-file-name (concat "subagents/agent-" id) (file-name-sans-extension session))))
    (make-directory (file-name-directory base) t)
    (when meta (with-temp-file (concat base ".meta.json") (insert meta)))
    (with-temp-file (concat base ".jsonl")
      (dolist (line lines) (insert line "\n")))
    (concat base ".jsonl")))

(defmacro me-spec-agents-tests--with-session (var &rest body)
  "Run BODY with VAR bound to a session file in a temporary directory."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "me-spec-sub" t))
          (,var (expand-file-name "s1.jsonl" dir)))
     (unwind-protect (progn ,@body)
       (delete-directory dir t))))

(defconst me-spec-agents-tests--meta "{\"description\":\"Apply c1\",\"agentType\":\"general-purpose\"}")

(defun me-spec-agents-tests--ids (session &optional since)
  "Return the ids of the running subagents of SESSION since SINCE."
  (mapcar (lambda (sub) (plist-get sub :id)) (me/spec-agents--subagents session since)))

(ert-deftest me-spec-agents-subagent-running ()
  "A tool call or a tool result last, and no finished: the subagent runs."
  (me-spec-agents-tests--with-session session
    (me-spec-agents-tests--subagent session "call" me-spec-agents-tests--meta
                                    (me-spec-agents-tests--prompt "go")
                                    (me-spec-agents-tests--answer "tool_use"))
    (me-spec-agents-tests--subagent session "result" me-spec-agents-tests--meta
                                    (me-spec-agents-tests--prompt "go" "2026-12-24T10:00:01.000Z")
                                    (me-spec-agents-tests--answer "tool_use")
                                    (me-spec-agents-tests--result "ok"))
    (me-spec-agents-tests--subagent session "new" me-spec-agents-tests--meta ;. no answer yet
                                    (me-spec-agents-tests--prompt "go" "2026-12-24T10:00:02.000Z"))
    (let ((subs (me/spec-agents--subagents session nil)))
      (should (equal (mapcar (lambda (sub) (plist-get sub :id)) subs) '("call" "result" "new")))
      (let ((sub (car subs)))
        (should (equal (plist-get sub :name) "Apply c1"))
        (should (equal (plist-get sub :model) "sonnet 5.5"))
        (should (equal (plist-get sub :tool) "Bash make check"))
        (should (equal (format-time-string "%T" (plist-get sub :time) t) "10:01:00"))
        (should (equal (format-time-string "%T" (plist-get sub :start) t) "10:00:00"))
        (should (equal (plist-get sub :prompt) "go"))
        (should (equal (plist-get sub :cwd) "/tmp/w"))))))

(ert-deftest me-spec-agents-subagent-ended ()
  "Finished, interrupted, or answered with end_turn: it does not run."
  (me-spec-agents-tests--with-session session
    (me-spec-agents-tests--subagent session "finished" "{\"agentType\":\"x\",\"finished\":true}"
                                    (me-spec-agents-tests--prompt "go")
                                    (me-spec-agents-tests--result "ok"))
    (me-spec-agents-tests--subagent session "interrupted" me-spec-agents-tests--meta
                                    (me-spec-agents-tests--prompt "go")
                                    (me-spec-agents-tests--answer "tool_use")
                                    (me-spec-agents-tests--result "[Request interrupted by user]"))
    (me-spec-agents-tests--subagent session "old" me-spec-agents-tests--meta
                                    (me-spec-agents-tests--prompt "go")
                                    (me-spec-agents-tests--answer "end_turn"))
    (should-not (me/spec-agents--subagents session nil))))

(ert-deftest me-spec-agents-subagent-before-the-session ()
  "A file left by an earlier process of the session does not run."
  (me-spec-agents-tests--with-session session
    (let ((file (me-spec-agents-tests--subagent session "a" me-spec-agents-tests--meta
                                                (me-spec-agents-tests--prompt "go")
                                                (me-spec-agents-tests--answer "tool_use"))))
      (set-file-times file (time-subtract nil 3600))
      (should-not (me-spec-agents-tests--ids session (time-subtract nil 60)))
      (should (equal (me-spec-agents-tests--ids session (time-subtract nil 7200)) '("a"))))))

(ert-deftest me-spec-agents-subagent-broken-files ()
  "A cut or missing meta.json leaves out only that subagent."
  (me-spec-agents-tests--with-session session
    (dolist (case `(("cut" . "{\"descr") ("none" . nil) ("good" . ,me-spec-agents-tests--meta)))
      (me-spec-agents-tests--subagent session (car case) (cdr case)
                                      (me-spec-agents-tests--prompt "go")
                                      (me-spec-agents-tests--answer "tool_use")))
    (should (equal (me-spec-agents-tests--ids session) '("good"))))
  (should-not (me/spec-agents--subagents "/tmp/me-spec-no-such/s.jsonl" nil)))

(ert-deftest me-spec-agents-subagent-name-order-and-prompt ()
  "The type names one without description; oldest first; the prompt after attachments."
  (me-spec-agents-tests--with-session session
    (let ((attachment (me-spec-agents-tests--json '((type . "attachment")))))
      (me-spec-agents-tests--subagent session "a" me-spec-agents-tests--meta
                                      (me-spec-agents-tests--prompt "late" "2026-12-24T11:00:00.000Z")
                                      (me-spec-agents-tests--answer "tool_use"))
      (me-spec-agents-tests--subagent session "b" "{\"agentType\":\"Explore\"}"
                                      attachment attachment attachment
                                      (me-spec-agents-tests--prompt "early" "2026-12-24T09:00:00.000Z")
                                      (me-spec-agents-tests--answer "tool_use"))
      (let ((subs (me/spec-agents--subagents session nil)))
        (should (equal (mapcar (lambda (sub) (list (plist-get sub :name) (plist-get sub :prompt))) subs)
                       '(("Explore" "early") ("Apply c1" "late"))))))))

(ert-deftest me-spec-agents-subagent-long-call ()
  "A tool call 15 minutes old still runs."
  (me-spec-agents-tests--with-session session
    (let ((file (me-spec-agents-tests--subagent
                 session "a" me-spec-agents-tests--meta
                 (me-spec-agents-tests--prompt "go")
                 (me-spec-agents-tests--answer
                  "tool_use" (format-time-string "%FT%T.000Z" (time-subtract nil 900) t)))))
      (set-file-times file (time-subtract nil 900))
      (should (equal (me-spec-agents-tests--ids session (time-subtract nil 3600)) '("a"))))))

(ert-deftest me-spec-agents-session-since ()
  "The session file comes with the start of its process."
  (let* ((home (make-temp-file "me-spec-home" t))
         (process-environment (cons (concat "HOME=" home) process-environment))
         (me/spec-agents-config-dirs (list (expand-file-name "config" home)))
         (buffer (generate-new-buffer "claude: s")))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "config/sessions" home) t)
          (with-temp-file (expand-file-name "config/sessions/7.json" home)
            (insert "{\"sessionId\":\"main\",\"cwd\":\"/w\",\"startedAt\":1798000000000}"))
          (cl-letf (((symbol-function 'me/spec-agents--ide-port) (lambda (_buffer) 1))
                    ((symbol-function 'me/spec-agents--port-p) (lambda (_pid _port) t)))
            (let ((session (me/spec-agents--session buffer)))
              (should (string-suffix-p "/main.jsonl" (car session)))
              (should (= (float-time (cdr session)) 1798000000.0))
              (should (equal (me/spec-agents--session-file buffer) (car session))))))
      (kill-buffer buffer)
      (delete-directory home t))))

;;; State of a session with subagents

(defmacro me-spec-agents-tests--with-subagents (subs &rest body)
  "Run BODY with SUBS, an alist of (BUFFER-NAME . SUBAGENTS), as what each session runs."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'me/spec-agents--session)
              (lambda (buffer) (cons (buffer-name buffer) nil)))
             ((symbol-function 'me/spec-agents--subagents)
              (lambda (file _since) (cdr (assoc file ,subs)))))
     ,@body))

(ert-deftest me-spec-agents-state-with-subagents ()
  "A running subagent makes its session busy; a question to the user wins."
  (me-spec-agents-tests--with-agents
      '(("claude: done" "/tmp/a/" finished nil)
        ("claude: asks" "/tmp/b/" waiting t)
        ("claude: free" "/tmp/c/" nil nil)
        ("claude: alone" "/tmp/d/" finished nil))
    (me-spec-agents-tests--with-subagents
        '(("claude: done" (:id "1")) ("claude: asks" (:id "2")) ("claude: free" (:id "3")))
      (let ((agents (me/spec-agents)))
        (should (equal (mapcar (lambda (a) (list (plist-get a :name) (plist-get a :state)
                                                 (length (plist-get a :subagents))))
                               agents)
                       '(("claude: asks" waiting 1) ("claude: alone" finished 0)
                         ("claude: done" busy 1) ("claude: free" busy 1))))))))

(ert-deftest me-spec-agents-reading-kept-a-second ()
  "A second call within the interval reads no session again; the marks still count."
  (me-spec-agents-tests--with-agents '(("claude: a" "/tmp/a/" nil nil))
    (let ((reads 0))
      (cl-letf (((symbol-function 'me/spec-agents--session)
                 (lambda (_buffer) (setq reads (1+ reads)) nil)))
        (me/spec-agents)
        (push (cons (get-buffer "claude: a") 'waiting) me/claude-attention-buffers)
        (should (eq (plist-get (car (me/spec-agents)) :state) 'waiting))
        (should (= reads 1))
        (let ((me/spec-agents-interval 0))
          (me/spec-agents))
        (should (= reads 2))))))

(ert-deftest me-spec-agents-prompts-forgotten ()
  "The table of prompts keeps only the subagents that run."
  (me-spec-agents-tests--with-agents '(("claude: a" "/tmp/a/" nil nil))
    (me-spec-agents-tests--with-subagents '(("claude: a" (:id "1" :file "/tmp/live")))
      (puthash "/tmp/live" t me/spec-agents--prompts)
      (puthash "/tmp/gone" t me/spec-agents--prompts)
      (me/spec-agents)
      (should (gethash "/tmp/live" me/spec-agents--prompts))
      (should-not (gethash "/tmp/gone" me/spec-agents--prompts))
      (clrhash me/spec-agents--prompts))))

;;; Runs of subagents

(ert-deftest me-spec-runs-of-subagents ()
  "A subagent that applies a change is a run; another one is not; it leaves at once."
  (let* ((start (current-time))
         (subs (list (list :id "1" :cwd "/tmp/w" :start start :model "sonnet 5.5" :tool "Edit a.el"
                           :time start :prompt "/openspec-apply-change c1\n\nLoad the skills")
                     (list :id "2" :start start :prompt "Search for /openspec-apply-change c2")
                     (list :id "3" :start start :prompt "/code-review high a.el")))
         (me/spec-runs--cache (cons (current-time) nil))) ;. a fresh scan with no headless step
    (cl-letf (((symbol-function 'me/spec-agents) (lambda () (list (list :subagents subs)))))
      (should (equal (me/spec-runs)
                     (list (list :kind 'apply :change "c1" :subagent "1" :start start :cwd "/tmp/w"
                                 :model "sonnet 5.5" :tool "Edit a.el" :time start))))
      (setq subs nil)
      (should-not (me/spec-runs)))))

;;; Subagents in the cockpit

(defun me-spec-agents-tests--columns (line)
  "Return the columns LINE takes, its aligning spaces included."
  (let ((column 0))
    (dotimes (at (length line))
      (let ((display (get-text-property at 'display line)))
        (setq column (if (eq (car-safe display) 'space)
                         (max column (car (plist-get (cdr display) :align-to)))
                       (+ column (char-width (aref line at)))))))
    column))

(defmacro me-spec-agents-tests--with-cockpit (subs &rest body)
  "Run BODY in a cockpit whose session \"claude: main\" runs the SUBS.
The store has the change c1 with 7 of 12 tasks done, and no headless run."
  (declare (indent 1))
  `(let ((me/spec-store (make-temp-file "me-spec-agents" t))
         (session (get-buffer-create "claude: main")))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "changes/c1" me/spec-store) t)
           (with-temp-file (expand-file-name "changes/c1/tasks.md" me/spec-store)
             (insert "## 1. T\n\n")
             (dotimes (n 12)
               (insert (format "- [%s] 1.%d Do it\n" (if (< n 7) "x" " ") (1+ n)))))
           (cl-letf (((symbol-function 'me/spec-agents)
                      (lambda ()
                        (list (list :buffer session :name "claude: main" :dir "/tmp/main/"
                                    :state (if ,subs 'busy 'idle) :subagents ,subs))))
                     ((symbol-function 'me/spec-runs--processes) #'ignore)
                     ((symbol-function 'me/spec-org-deliveries) #'ignore)
                     ((symbol-function 'me/spec-org-linked) #'ignore)
                     ((symbol-function 'me/spec-cockpit--running) #'ignore))
             (with-temp-buffer
               (me/spec-cockpit-mode)
               (setq me/spec-cockpit--scope (list :matched nil))
               (let ((me/spec-runs--cache nil))
                 ,@body))))
       (kill-buffer session)
       (delete-directory me/spec-store t))))

(defun me-spec-agents-tests--subs ()
  "Return two running subagents: one applies c1, one searches."
  (list (list :id "1" :name "Apply c1" :model "sonnet 5.5" :tool "Bash make check"
              :time (current-time) :start (time-subtract nil 720)
              :prompt "/openspec-apply-change c1")
        (list :id "2" :name (make-string 90 ?n) :model "haiku 5.5"
              :tool (concat "Grep " (make-string 90 ?x)) :time (time-subtract nil 900)
              :start (time-subtract nil 60) :prompt "Search")))

(ert-deftest me-spec-agents-cockpit-subagent-rows ()
  "Each running subagent has a row under its session, and RET shows the session."
  (let ((subs (me-spec-agents-tests--subs)))
    (me-spec-agents-tests--with-cockpit subs
      (me/spec-cockpit-refresh)
      (should (string-match-p " agentes 1 · " header-line-format))
      (should (string-match-p "^Agentes  1  2 subagentes$" (buffer-string)))
      (should (string-match-p
               "claude: main.*\n +Apply c1 +sonnet 5\\.5 · Bash make check +12m\n +nnn.*…"
               (buffer-string)))
      (goto-char (point-min))
      (re-search-forward "^ +Apply c1")
      (should (eq (oref (magit-current-section) type) 'subagent))
      (should (equal (oref (magit-current-section) value) (cons session "1")))
      (should-not (me/spec-cockpit--on-p 'agent))
      (let (shown)
        (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq shown buffer))))
          (me/spec-cockpit-visit))
        (should (eq shown session)))
      (setq me/spec-cockpit--focus t)
      (me/spec-cockpit-refresh)
      (should-not (string-match-p "^ +Apply c1 " (buffer-string))))))

(ert-deftest me-spec-agents-cockpit-subagent-narrow ()
  "No row is wider than an 80-column window, and an old call stands out."
  (let ((subs (me-spec-agents-tests--subs)))
    (me-spec-agents-tests--with-cockpit subs
      (cl-letf (((symbol-function 'me/panel-columns) (lambda () 80)))
        (me/spec-cockpit-refresh))
      (goto-char (point-min))
      (re-search-forward "^Execuções")
      (let ((end (save-excursion (re-search-forward "^Features") (line-beginning-position))))
        (dolist (line (seq-remove (lambda (line) (string-match-p "claude: main" line)) ;. the agent row has fixed columns after the bar, as before
                                  (split-string (buffer-substring (point) end) "\n")))
          (should (equal (cons line (<= (me-spec-agents-tests--columns line) 80)) (cons line t)))))
      (goto-char (point-min))
      (re-search-forward "^ +nnn")
      (end-of-line)
      (re-search-backward "Grep")
      (should (eq (get-text-property (point) 'face) 'warning)))))

(ert-deftest me-spec-agents-cockpit-subagent-run ()
  "A subagent that applies a change gives its tasks, no next step and no pipeline."
  (let ((subs (me-spec-agents-tests--subs)))
    (me-spec-agents-tests--with-cockpit subs
      (me/spec-cockpit-refresh)
      (should (string-match-p "^Execuções  1" (buffer-string)))
      (should (string-match-p "^  ◐ codando +c1 +sonnet 5\\.5  12m\n      7/12 tasks · último Bash make check há <1m\n\n"
                              (buffer-string)))
      (should-not (string-match-p "depois:\\|○ evidência" (buffer-string)))
      (goto-char (point-min))
      (re-search-forward "◐ codando")
      (should (eq (oref (magit-current-section) type) 'change))
      (should (equal (oref (magit-current-section) value) "c1")))))

(ert-deftest me-spec-agents-cockpit-subagent-local-change ()
  "A change that is not in the store is counted in the subagent's directory."
  (let* ((dir (make-temp-file "me-spec-local" t))
         (subs (list (list :id "1" :name "a" :start (current-time) :cwd dir
                           :prompt "/openspec-apply-change here"))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "openspec/changes/here" dir) t)
          (with-temp-file (expand-file-name "openspec/changes/here/tasks.md" dir)
            (insert "## 1. T\n\n- [x] 1.1 A\n- [ ] 1.2 B\n"))
          (me-spec-agents-tests--with-cockpit subs
            (me/spec-cockpit-refresh)
            (should (string-match-p "^      1/2 tasks · iniciando$" (buffer-string)))))
      (delete-directory dir t))))

(ert-deftest me-spec-agents-cockpit-subagent-signature ()
  "The cockpit redraws when a subagent starts, calls a tool and ends; g reads again."
  (let ((subs nil))
    (me-spec-agents-tests--with-cockpit subs
      (let* ((idle (me/spec-cockpit--signature))
             (started (progn (setq subs (list (list :id "1" :start (current-time) :prompt "Search")))
                             (me/spec-cockpit--signature)))
             (called (progn (setq subs (list (plist-put (car subs) :tool "Read a.el")))
                            (me/spec-cockpit--signature))))
        (should-not (equal idle started))
        (should-not (equal started called))
        (setq subs nil)
        (should (equal (me/spec-cockpit--signature) idle)))
      (puthash session t me/spec-agents--reads)
      (let ((noninteractive nil)) ;. batch makes no call interactive
        (call-interactively #'me/spec-cockpit-refresh))
      (should (zerop (hash-table-count me/spec-agents--reads))))))

(ert-deftest me-spec-agents-cockpit-visit-run-tasks ()
  "RET on a run opens the tasks.md of the store, else of the directory of the run."
  (let* ((dir (make-temp-file "me-spec-local" t))
         (subs (mapcar (lambda (name)
                         (list :id name :name name :start (current-time) :cwd dir
                               :prompt (concat "/openspec-apply-change " name)))
                       '("c1" "here" "nowhere")))
         shown)
    (unwind-protect
        (progn
          (dolist (name '("c1" "here"))
            (make-directory (expand-file-name (concat "openspec/changes/" name) dir) t)
            (with-temp-file (expand-file-name (format "openspec/changes/%s/tasks.md" name) dir)
              (insert "## 1. T\n\n- [ ] 1.1 A\n")))
          (me-spec-agents-tests--with-cockpit subs
            (me/spec-cockpit-refresh)
            (cl-letf (((symbol-function 'me/spec--show-file)
                       (lambda (_title file) (setq shown file))))
              (let ((visit (lambda (name)
                             (goto-char (point-min))
                             (re-search-forward (concat "◐ codando +" name " "))
                             (setq shown nil)
                             (me/spec-cockpit-visit)
                             shown)))
                (should (equal (funcall visit "c1")
                               (expand-file-name "changes/c1/tasks.md" me/spec-store)))
                (should (equal (funcall visit "here")
                               (expand-file-name "openspec/changes/here/tasks.md" dir)))
                (should (equal (cadr (should-error (funcall visit "nowhere") :type 'user-error))
                               "nowhere não tem tasks.md"))))))
      (delete-directory dir t))))

;;; Headless runs

(defun me-spec-agents-tests--claude (prompt &rest flags)
  "Return the argument list of a claude -p session with PROMPT and FLAGS."
  (append (list "/usr/lib/claude-code/claude" "-p" prompt) flags))

(ert-deftest me-spec-runs-classify ()
  "Scripts and claude -p sessions are told apart by their arguments."
  (should (equal (me/spec-runs--classify '("bash" "/h/.claude/skills/opsx-supervisor/supervise.sh" "f1" "main"))
                 '(supervise . "f1")))
  (should (equal (me/spec-runs--classify '("bash" "/h/.claude/skills/opsx-autopilot/autopilot.sh" "c1" "/w" "main"))
                 '(autopilot . "c1")))
  (should (equal (me/spec-runs--classify '("bash" "/h/.claude/skills/opsx-autopilot/verify.sh" "c1" "/w"))
                 '(evidence . "c1")))
  (should (equal (me/spec-runs--classify '("bash" "/h/.claude/skills/opsx-autopilot/apply.sh" "c1"))
                 '(link)))
  (should (equal (me/spec-runs--classify
                  (me-spec-agents-tests--claude "/openspec-apply-change c1 --store main" "--model" "sonnet"))
                 '(apply . "c1")))
  (should (equal (me/spec-runs--classify
                  (me-spec-agents-tests--claude "/opsx-autopilot c1 --phase triage --store main --input x"))
                 '(triage . "c1")))
  (should (equal (me/spec-runs--classify
                  (me-spec-agents-tests--claude "/opsx-supervisor f1 --phase verify --store main"))
                 '(verify . "f1")))
  (should (equal (me/spec-runs--classify (me-spec-agents-tests--claude "/code-review high a.el b.el"))
                 '(review)))
  (should-not (me/spec-runs--classify (me-spec-agents-tests--claude "/review-team-mrs 12")))
  (should-not (me/spec-runs--classify (me-spec-agents-tests--claude "/opsx-supervisor f1 --phase weird"))))

(ert-deftest me-spec-runs-build ()
  "A step takes its change and feature from the scripts above it; nested steps drop out."
  (let* ((start (current-time))
         (proc (lambda (pid ppid args)
                 (list :pid pid :ppid ppid :start (time-add start pid) :args args :cwd "/w")))
         (steps (me/spec-runs--build
                 (list (funcall proc 10 1 '("bash" "/s/opsx-supervisor/supervise.sh" "f1" "main"))
                       (funcall proc 11 10 '("bash" "/s/opsx-autopilot/autopilot.sh" "c1" "/w" "main"))
                       (funcall proc 12 11 '("bash" "/s/opsx-autopilot/apply.sh" "c1" "/w"))
                       (funcall proc 13 12 (me-spec-agents-tests--claude
                                            "/openspec-apply-change c1 --store main" "--model" "sonnet"))
                       (funcall proc 20 1 '("bash" "/s/opsx-autopilot/autopilot.sh" "c2" "/w" "main"))
                       (funcall proc 21 20 '("bash" "/s/opsx-autopilot/review.sh" "/w" "a.el"))
                       (funcall proc 22 21 (me-spec-agents-tests--claude "/code-review high a.el"))
                       (funcall proc 30 5 '("bash" "/s/opsx-supervisor/supervise.sh" "f3" "main"))
                       (funcall proc 31 30 (me-spec-agents-tests--claude
                                            "/opsx-supervisor f3 --phase verify --store main"))
                       (funcall proc 32 31 '("bash" "/s/opsx-autopilot/verify.sh" "c3" "/w"))))))
    (should (equal (mapcar (lambda (step) (list (plist-get step :pid) (plist-get step :kind)
                                                (plist-get step :change) (plist-get step :feature)))
                           steps)
                   '((13 apply "c1" "f1") (22 review "c2" nil) (31 verify nil "f3"))))))

(ert-deftest me-spec-runs-last ()
  "The last answer gives model, effort and advisor; the last tool call gives the activity."
  (let ((file (make-temp-file "me-spec-run" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "{\"type\":\"user\",\"message\":{\"content\":\"<command-args>c1 --store main</command-args>\"}}\n"
                    "{\"type\":\"assistant\",\"timestamp\":\"2026-12-12T11:27:17.216Z\",\"effort\":\"xhigh\","
                    "\"advisorModel\":\"claude-opus-5-5\",\"message\":{\"model\":\"claude-sonnet-5-5\","
                    "\"content\":[{\"type\":\"text\",\"text\":\"ok\"},"
                    "{\"type\":\"tool_use\",\"name\":\"Edit\",\"input\":{\"file_path\":\"/w/src/a.cljs\"}}]}}\n"
                    "{\"type\":\"user\",\"message\":{\"content\":[{\"type\":\"tool_result\",\"content\":\"done\"}]}}\n"
                    "{\"type\":\"assistant\",\"timestamp\":\"2026-12-12T11:28:00.000Z\",\"effort\":\"xhigh\","
                    "\"message\":{\"model\":\"claude-sonnet-5-5\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"x\"}]}}\n"))
          (let ((last (me/spec-runs--last file)))
            (should (equal (plist-get last :model) "claude-sonnet-5-5"))
            (should (equal (plist-get last :effort) "xhigh"))
            (should-not (plist-get last :advisor)) ;. the newest answer names none
            (should (equal (plist-get last :tool) "Edit a.cljs"))
            (should (equal (format-time-string "%FT%T" (plist-get last :time) t) "2026-12-12T11:27:17")))
          (let ((sub (expand-file-name "subagents/agent-1.jsonl" (file-name-sans-extension file))))
            (make-directory (file-name-directory sub) t)
            (with-temp-file sub ;. a /code-review session answers in its subagent
              (insert "{\"type\":\"assistant\",\"timestamp\":\"2026-12-12T11:30:00.000Z\",\"effort\":\"high\","
                      "\"message\":{\"model\":\"claude-sonnet-5-5\","
                      "\"content\":[{\"type\":\"tool_use\",\"name\":\"Grep\",\"input\":{\"pattern\":\"defn\"}}]}}\n"))
            (set-file-times sub (time-add nil 10))
            (let ((last (me/spec-runs--last file)))
              (should (equal (plist-get last :effort) "high"))
              (should (equal (plist-get last :tool) "Grep defn")))))
      (delete-directory (file-name-sans-extension file) t)
      (delete-file file))
    (should (equal (me/spec-runs--model "claude-opus-5-5") "opus 5.5"))
    (should (equal (me/spec-runs--model "sonnet") "sonnet"))
    (should (equal (me/spec-runs--tool-text "Bash" '((command . "make\n  check"))) "Bash make check"))))

(ert-deftest me-spec-runs-last-past-images ()
  "An answer before 256 KB of tool results, such as screenshots, still gives the model."
  (let ((file (make-temp-file "me-spec-run" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "{\"type\":\"assistant\",\"effort\":\"xhigh\",\"message\":{\"model\":\"claude-opus-5-5\","
                    "\"content\":[{\"type\":\"tool_use\",\"name\":\"Read\",\"input\":{\"file_path\":\"/t/a.png\"}}]}}\n"
                    "{\"type\":\"user\",\"message\":{\"content\":\"" (make-string 300000 ?A) "\"}}\n"))
          (let ((last (me/spec-runs--last-1 file)))
            (should (equal (plist-get last :model) "claude-opus-5-5"))
            (should (equal (plist-get last :tool) "Read a.png"))))
      (delete-file file))))

(ert-deftest me-spec-runs-transcript ()
  "A step finds its session file by its slash command's arguments, written since it started."
  (let* ((home (make-temp-file "me-spec-home" t))
         (process-environment (cons (concat "HOME=" home) process-environment))
         (dir (me/spec-agents--sessions-dir "/w/"))
         (step (list :pid 1 :start (time-subtract nil 60) :cwd "/w"
                     :args (me-spec-agents-tests--claude "/openspec-apply-change c1 --store main"))))
    (unwind-protect
        (progn
          (make-directory dir t)
          (with-temp-file (expand-file-name "other.jsonl" dir)
            (insert "{\"message\":{\"content\":\"<command-args>c2 --store main</command-args>\"}}\n"))
          (with-temp-file (expand-file-name "old.jsonl" dir)
            (insert "{\"message\":{\"content\":\"<command-args>c1 --store main</command-args>\"}}\n"))
          (set-file-times (expand-file-name "old.jsonl" dir) (time-subtract nil 3600))
          (should-not (me/spec-runs--transcript step))
          (with-temp-file (expand-file-name "mine.jsonl" dir)
            (insert "{\"message\":{\"content\":\"<command-args>c1 --store main</command-args>\"}}\n"))
          (should (equal (file-name-nondirectory (me/spec-runs--transcript step)) "mine.jsonl"))
          (with-temp-file (expand-file-name "review.jsonl" dir) ;. a built-in command keeps the whole prompt
            (insert "{\"message\":{\"role\":\"user\",\"content\":\"/code-review high a.el\"}}\n"))
          (should (equal (file-name-nondirectory
                          (me/spec-runs--transcript
                           (plist-put (copy-sequence step) :args
                                      (me-spec-agents-tests--claude "/code-review high a.el"))))
                         "review.jsonl")))
      (delete-directory home t))))

(ert-deftest me-spec-runs-cockpit-section ()
  "The cockpit shows each run's step, model, effort, time, last call and next step."
  (let ((me/spec-store (make-temp-file "me-spec-agents" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "features/f1" me/spec-store) t)
          (with-temp-file (expand-file-name "features/f1/state" me/spec-store)
            (insert "phase=run\nround=03\nchanges=c1,c2\n"))
          (cl-letf (((symbol-function 'me/spec-agents) (lambda () nil))
                    ((symbol-function 'me/spec-runs)
                     (lambda ()
                       (list (list :kind 'apply :change "c1" :feature "f1" :pid 13
                                   :start (time-subtract nil 720)
                                   :model "sonnet 5.5" :effort "xhigh" :advisor "opus 5.5"
                                   :tool "Edit a.cljs" :time (time-subtract nil 30))
                             (list :kind 'plan :feature "f2" :pid 31 :start (time-subtract nil 5)
                                   :model "opus" :effort nil)))))
            (with-temp-buffer
              (me/spec-cockpit-mode)
              (let ((inhibit-read-only t)
                    (org-agenda-files nil))
                (me/spec-cockpit--insert me/spec-store (list :matched nil) '("f1")))
              (let ((text (buffer-string)))
                (should (string-match-p " execuções 2 · agentes 0 · " header-line-format))
                (should (string-match-p "^Execuções  2" text))
                (should (string-match-p "^  ◐ codando +c1 +sonnet 5\\.5 · xhigh · advisor opus 5\\.5  12m$" text))
                (should (string-match-p "^      depois: checar a evidência · último Edit a\\.cljs há <1m · f1 rodada 03 1/2$" text))
                (should (string-match-p "^  ◐ planejando +f2 +opus  <1m$" text))
                (should (string-match-p "^      depois: rodar a rodada · iniciando$" text))
                (should (string-match-p "^      ◐ codando ─ ○ evidência ─ ○ revisão ─ ○ triagem$" text))
                (should (string-match-p "^      ◐ planejando ─ ○ rodada ─ ○ verificando$" text))
                (should (equal (substring-no-properties (me/spec-cockpit--trail 'review))
                               "✓ codando ─ ✓ evidência ─ ◐ revisão ─ ○ triagem"))
                (should (equal (substring-no-properties (me/spec-cockpit--trail 'fold))
                               "↺ fold ─ ○ codando ─ ○ evidência ─ ○ revisão ─ ○ triagem"))
                (should-not (me/spec-cockpit--trail 'supervise)))
              (goto-char (point-min))
              (re-search-forward "◐ codando")
              (should (equal (oref (magit-current-section) type) 'change))
              (should (equal (oref (magit-current-section) value) "c1"))
              (re-search-forward "◐ planejando")
              (should (equal (oref (magit-current-section) value) "f2")))))
      (delete-directory me/spec-store t))))

(ert-deftest me-spec-agents-model ()
  "Model, effort, context and turn state come from the session file."
  (let* ((file (make-temp-file "me-spec-session" nil ".jsonl"))
         (buffer (generate-new-buffer "agent"))
         (me/spec-agents-context-size 200000)
         (write (lambda (&rest lines)
                  (with-temp-file file
                    (dolist (line lines) (insert line "\n"))))))
    (unwind-protect
        (cl-letf (((symbol-function 'me/spec-agents--session-file) (lambda (_buffer) file)))
          (funcall write
                   "{\"type\":\"user\",\"message\":{\"content\":\"go\"}}"
                   "{\"type\":\"assistant\",\"effort\":\"high\",\"message\":{\"model\":\"claude-opus-5-5\",\"stop_reason\":\"tool_use\",\"usage\":{\"input_tokens\":2,\"cache_creation_input_tokens\":1000,\"cache_read_input_tokens\":49000},\"content\":[{\"type\":\"tool_use\",\"name\":\"Bash\",\"input\":{\"command\":\"ls\"}}]}}")
          (let ((last (me/spec-agents--last buffer)))
            (should (equal (plist-get last :model) "opus 5.5 · high"))
            (should (equal (plist-get last :context) '(50002 . 200000)))
            (should (plist-get last :busy)))
          (should (equal (me/spec-agents-model buffer) "opus 5.5 · high"))
          (funcall write ;. the answer ended the turn, then the duration line
                   "{\"type\":\"assistant\",\"message\":{\"model\":\"claude-opus-5-5\",\"stop_reason\":\"end_turn\",\"content\":[{\"type\":\"text\",\"text\":\"done\"}]}}"
                   "{\"type\":\"system\",\"subtype\":\"turn_duration\"}")
          (should-not (plist-get (me/spec-agents--last buffer) :busy))
          (funcall write ;. a /model after the turn: its output tells nothing
                   "{\"type\":\"assistant\",\"message\":{\"model\":\"claude-opus-5-5\",\"stop_reason\":\"end_turn\",\"content\":[]}}"
                   "{\"type\":\"user\",\"message\":{\"content\":\"<local-command-stdout>ok</local-command-stdout>\"}}")
          (should-not (plist-get (me/spec-agents--last buffer) :busy))
          (funcall write ;. Esc during a tool call
                   "{\"type\":\"assistant\",\"message\":{\"model\":\"claude-opus-5-5\",\"stop_reason\":\"tool_use\",\"content\":[]}}"
                   "{\"type\":\"user\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"[Request interrupted by user for tool use]\"}]}}")
          (should-not (plist-get (me/spec-agents--last buffer) :busy))
          (should (me/spec-agents--descends-p (emacs-pid) (emacs-pid)))
          (should (me/spec-agents--descends-p (emacs-pid) (alist-get 'ppid (process-attributes (emacs-pid))))))
      (kill-buffer buffer)
      (delete-file file))))

(ert-deftest me-spec-agents-reply ()
  "The last answer joins the text parts after the last typed prompt."
  (let ((file (make-temp-file "me-spec-session" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "{\"type\":\"user\",\"message\":{\"content\":\"one\"}}\n"
                    "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"old\"}]}}\n"
                    "{\"type\":\"user\",\"message\":{\"content\":\"two\"}}\n"
                    "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"# A\"},{\"type\":\"tool_use\",\"name\":\"Bash\"}]}}\n"
                    "{\"type\":\"user\",\"message\":{\"content\":[{\"type\":\"tool_result\",\"content\":\"x\"}]}}\n"
                    "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"B\"}]}}\n"))
          (should (equal (me/spec-agents--reply file) "# A\n\nB")))
      (delete-file file))))

(ert-deftest me-spec-agents-model-terminal-port ()
  "A terminal without a process id finds its session by its MCP port, not a headless child's."
  (let* ((home (make-temp-file "me-spec-home" t))
         ;. no "=": unset for the children, so an unattended caller does not make the "interactive" one headless
         (process-environment (append (list (concat "HOME=" home) "CLAUDE_UNATTENDED") process-environment))
         (config (expand-file-name "config" home))
         (me/spec-agents-config-dirs (list config))
         (dir (me/spec-agents--sessions-dir "/w/"))
         (buffer (generate-new-buffer "claude: w"))
         (start (lambda (&rest env)
                  (let ((process-environment (append env process-environment))
                        (default-directory "/")) ;. HOME is the temporary one: ~ no longer resolves
                    (let ((process (make-process :name "me-spec-sleep" :command '("sleep" "30") :noquery t))
                          (tries 0))
                      (while (and (< tries 200) ;. until the child has exec'd: before that it shows Emacs's own environment
                                  (not (string-match-p "sleep" (with-temp-buffer
                                                                  (ignore-errors
                                                                    (insert-file-contents-literally
                                                                     (format "/proc/%d/cmdline" (process-id process))))
                                                                  (buffer-string)))))
                        (setq tries (1+ tries))
                        (sleep-for 0.01))
                      process))))
         (interactive (funcall start "CLAUDE_CODE_SSE_PORT=43474"))
         (headless (funcall start "CLAUDE_CODE_SSE_PORT=43474" "CLAUDE_UNATTENDED=1")))
    (unwind-protect
        (progn
          (should (me/spec-agents--port-p (process-id interactive) 43474))
          (should-not (me/spec-agents--port-p (process-id interactive) 43475))
          (should-not (me/spec-agents--port-p (process-id headless) 43474))
          (make-directory (expand-file-name "sessions" config) t)
          (make-directory dir t)
          (with-temp-file (expand-file-name (format "sessions/%d.json" (process-id headless)) config)
            (insert "{\"sessionId\":\"child\",\"cwd\":\"/w\"}"))
          (with-temp-file (expand-file-name (format "sessions/%d.json" (process-id interactive)) config)
            (insert "{\"sessionId\":\"main\",\"cwd\":\"/w\"}"))
          (with-temp-file (expand-file-name "main.jsonl" dir)
            (insert "{\"type\":\"assistant\",\"effort\":\"medium\",\"message\":{\"model\":\"claude-opus-5-5\",\"content\":[]}}\n"))
          (cl-letf (((symbol-function 'me/spec-agents--ide-port) (lambda (_buffer) 43474)))
            (should (equal (me/spec-agents-model buffer) "opus 5.5 · medium"))))
      (delete-process interactive)
      (delete-process headless)
      (kill-buffer buffer)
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
