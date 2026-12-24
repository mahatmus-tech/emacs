;;; me-spec-agents.el --- The Claude sessions open in this Emacs -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; One list of the claude-code-ide sessions open in this Emacs.  Each has
;; a state: `waiting' (asks for input or permission) and `finished' (ended
;; its turn while not looked at) come from the claude-attention marks of
;; the host configuration; `busy' (a turn runs) and `idle' from the end of
;; its Claude session file, which also gives the model, the effort and the
;; context used.  The list puts the sessions that need the user first.
;;
;; `me/spec-agents-send' types a text into a session's input without
;; submitting it, so the user reads it and presses RET.  The cockpit shows
;; the list; `me/spec-org-propose' uses it to start a change from a task.
;; `me/spec-agents-comment' sends a comment on the line or region at point,
;; in a file or in a Magit diff hunk, the way a review comment goes back to
;; the agent that wrote the code.
;; `me/spec-agents-resume' reopens a past session of a directory in a new
;; claude-code-ide terminal, read from Claude Code's session store.
;; `me/spec-agents-last-reply' shows the last answer of a session rendered
;; as Org, to read and copy it outside the terminal.  On an OpenSpec ID in
;; any buffer, Embark offers to show, visit or send it to a session
;; (`me/spec-embark-target', `me/spec-embark-id-map').
;;
;; `me/spec-runs' lists the headless sessions of the supervisor and the
;; autopilot that run now, read from the process list: the step (planning,
;; coding, evidence check, code review, triage, fold, verifying), its
;; change and feature, when it started, and from its Claude session file
;; the model, the effort, the advisor and the last tool call.

;;; Code:

(require 'seq)
(require 'iso8601)
(require 'me-spec)

(defvar me/claude-attention-buffers)
(defvar claude-code-ide-mcp--sessions)
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp" (session))
(declare-function claude-code-ide--terminal-send-string "claude-code-ide" (string))
(defvar claude-code-ide-cli-extra-flags)
(declare-function claude-code-ide "claude-code-ide" ())

(defun me/spec-agents--claude-buffers ()
  "Return the live terminal buffers of the claude-code-ide sessions."
  (when (boundp 'claude-code-ide-mcp--sessions)
    (let (buffers)
      (maphash (lambda (_id session)
                 (let ((buffer (claude-code-ide-mcp-session-buffer session)))
                   (when (buffer-live-p buffer)
                     (push buffer buffers))))
               claude-code-ide-mcp--sessions)
      (nreverse buffers))))

(defun me/spec-agents--rank (state)
  "Return the sort rank of STATE: the sessions that need the user first."
  (pcase state ('waiting 0) ('finished 1) ('busy 2) (_ 3)))

(defvar me/spec-agents--prompts)

(defvar me/spec-agents-interval 1 ;> seconds the reading of a session is reused; one check reads it more than once
  "Seconds `me/spec-agents' reuses what it read of a session.")

(defvar me/spec-agents--reads (make-hash-table :test #'eq :weakness 'key)
  "(TIME LAST . SUBAGENTS) read of the session in each agent buffer.")

(defun me/spec-agents--read (buffer)
  "Return (LAST . SUBAGENTS) of the session in agent BUFFER.
LAST is from `me/spec-agents--last' and SUBAGENTS from
`me/spec-agents--subagents'.  A reading younger than
`me/spec-agents-interval' seconds is reused."
  (let ((kept (gethash buffer me/spec-agents--reads)))
    (if (and kept (< (float-time (time-since (car kept))) me/spec-agents-interval))
        (cdr kept)
      (let* ((session (me/spec-agents--session buffer))
             (read (cons (me/spec-agents--last buffer (car session))
                         (and session (me/spec-agents--subagents (car session) (cdr session))))))
        (puthash buffer (cons (current-time) read) me/spec-agents--reads)
        read))))

(defun me/spec-agents ()
  "Return the claude-code-ide sessions of this Emacs, most urgent first.
Each is a plist (:buffer BUFFER :name NAME :kind claude :dir DIR :state
STATE :model MODEL :context CONTEXT :subagents SUBAGENTS).  DIR is the
buffer's `default-directory' and SUBAGENTS what runs under the session,
from `me/spec-agents--subagents'.  STATE is `waiting' from
`me/claude-attention-buffers', else `busy' while a subagent runs, else
`finished' from that list, else `busy' while the session file shows a
turn running, else `idle'.  MODEL is \"MODEL · EFFORT\" and CONTEXT
\(USED . SIZE) context tokens, from the session's last answer (see
`me/spec-agents--last'); each is nil before the first answer."
  (let* ((agents
          (seq-sort-by
           (lambda (agent) (me/spec-agents--rank (plist-get agent :state)))
           #'<
           (mapcar (lambda (buffer)
                     (pcase-let ((`(,last . ,subagents) (me/spec-agents--read buffer))
                                 (mark (alist-get buffer (bound-and-true-p me/claude-attention-buffers)
                                                  nil nil #'eq)))
                       (list :buffer buffer :name (buffer-name buffer) :kind 'claude
                             :dir (buffer-local-value 'default-directory buffer)
                             :state (cond ((eq mark 'waiting) 'waiting)
                                          (subagents 'busy)
                                          (mark)
                                          ((plist-get last :busy) 'busy)
                                          (t 'idle))
                             :model (plist-get last :model)
                             :context (plist-get last :context)
                             :subagents subagents)))
                   (me/spec-agents--claude-buffers))))
         (running (mapcan (lambda (agent)
                            (mapcar (lambda (sub) (plist-get sub :file)) (plist-get agent :subagents)))
                          agents)))
    (maphash (lambda (file _) ;. forget the prompts of those that no longer run
               (unless (member file running) (remhash file me/spec-agents--prompts)))
             me/spec-agents--prompts)
    agents))

(defconst me/spec-agents--state-words
  '((waiting . "espera") (finished . "terminou") (busy . "ocupado") (idle . "livre"))
  "The word the panels show for each state of a session.")

(defun me/spec-agents--choose (prompt &optional file)
  "Read an agent session with PROMPT and return its plist.
When FILE is given, the sessions whose directory holds it come first.
Signal a `user-error' when no session is open."
  (let* ((agents (or (me/spec-agents)
                     (user-error "Nenhuma sessão do Claude aberta (C-c k)")))
         (agents (if file
                     (seq-sort-by (lambda (agent)
                                    (if (string-prefix-p (file-name-as-directory
                                                        (expand-file-name (plist-get agent :dir)))
                                                       (expand-file-name file))
                                        0 1))
                                  #'< agents)
                   agents))
         (alist (mapcar (lambda (agent)
                          (cons (format "%s  %s  %s" (plist-get agent :name)
                                        (alist-get (plist-get agent :state) me/spec-agents--state-words "livre")
                                        (abbreviate-file-name (plist-get agent :dir)))
                                agent))
                        agents))
         (choice (completing-read
                  prompt
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity))
                      (complete-with-action action alist string predicate)))
                  nil t)))
    (or (cdr (assoc choice alist)) (user-error "Nenhuma sessão escolhida"))))

(defun me/spec-agents-send (agent text)
  "Type TEXT into the input of AGENT, a plist from `me/spec-agents', and show it.
TEXT is not submitted: the user reads it and presses RET."
  (let ((buffer (plist-get agent :buffer)))
    (with-current-buffer buffer
      (claude-code-ide--terminal-send-string text))
    (pop-to-buffer buffer)))

(declare-function magit-current-section "magit-section" ())
(declare-function magit-section-match "magit-section" (condition &optional section))
(declare-function magit-file-at-point "magit-git" (&optional expand assert))
(declare-function magit-diff-hunk-line "magit-diff" (section goto-from))

(defun me/spec-agents--place ()
  "Return (FILE . LINES) for point, or nil when point is in no file.
LINES is \"N\" or, for an active region in a file buffer, \"A-B\".  In a
Magit diff hunk, FILE is the worktree file and N the line on its new
side."
  (cond
   ((and (derived-mode-p 'magit-diff-mode 'magit-status-mode 'magit-revision-mode)
         (magit-section-match 'hunk))
    (cons (magit-file-at-point t)
          (number-to-string (magit-diff-hunk-line (magit-current-section) nil))))
   (buffer-file-name
    (cons buffer-file-name
          (if (use-region-p)
              (let ((from (line-number-at-pos (region-beginning)))
                    (to (line-number-at-pos (region-end))))
                (if (= from to) (number-to-string from) (format "%d-%d" from to)))
            (number-to-string (line-number-at-pos)))))))

;;;###autoload
(defun me/spec-agents-comment (comment)
  "Send COMMENT on the line or region at point to a Claude session.
Works in a file buffer and on a Magit diff hunk.  Type \"Em FILE:LINES:
COMMENT\" into the session the user picks, those working in the file's
directory first, and show it; nothing is submitted."
  (interactive
   (progn (unless (me/spec-agents--place)
            (user-error "Fora de um arquivo ou de um hunk de diff"))
          (list (read-string "Comentário para o agente: "))))
  (let ((place (or (me/spec-agents--place)
                   (user-error "Fora de um arquivo ou de um hunk de diff"))))
    (me/spec-agents-send
     (me/spec-agents--choose "Comentar na sessão: " (car place))
     (format "Em %s:%s: %s" (car place) (cdr place)
             (replace-regexp-in-string "\n" " " comment)))))

;;; Subagents

;; Claude Code keeps SESSION/subagents/agent-ID.jsonl and agent-ID.meta.json
;; beside a session file.  The format is its own: whatever cannot be read
;; leaves that subagent out.

(defvar me/spec-agents--prompts (make-hash-table :test #'equal)
  "(:start :prompt :cwd) of each running subagent, by its file: they never change.")

(defun me/spec-agents--prompt (file)
  "Return (:start TIME :prompt TEXT :cwd DIR) of the subagent FILE, or nil.
They come from its first user entry, after the attachments, and are read
once."
  (or (gethash file me/spec-agents--prompts)
      (with-temp-buffer
        (insert-file-contents file nil 0 65536) ;. ponytail: a longer first prompt hides the subagent; read more if one ever does
        (let (found)
          (while (and (not found) (not (eobp)))
            (when-let* ((entry (ignore-errors
                                 (json-parse-string (buffer-substring (point) (line-end-position))
                                                    :object-type 'alist :array-type 'list)))
                        ((equal (alist-get 'type entry) "user"))
                        (content (alist-get 'content (alist-get 'message entry))))
              (setq found (list :start (encode-time (iso8601-parse (alist-get 'timestamp entry)))
                                :prompt (if (stringp content)
                                            content
                                          (mapconcat (lambda (part) (or (alist-get 'text part) "")) content "\n"))
                                :cwd (alist-get 'cwd entry))))
            (forward-line 1))
          (and found (puthash file found me/spec-agents--prompts))))))

(defun me/spec-agents--subagent (file since)
  "Return the plist of the subagent whose conversation is FILE, if it runs.
It runs when FILE was written after SINCE (when non-nil), its meta.json
does not say finished and the end of FILE shows a turn running."
  (when-let* (((or (not since) (time-less-p since (me/spec-runs--mtime file))))
              (meta (with-temp-buffer
                      (insert-file-contents (concat (file-name-sans-extension file) ".meta.json"))
                      (json-parse-buffer :object-type 'alist :false-object nil)))
              ((not (eq (alist-get 'finished meta) t)))
              (last (or (me/spec-runs--last-1 file) ;. nil before the first answer: read the prompt's turn
                        (me/spec-runs--last-window file (file-attribute-size (file-attributes file)) 262144)))
              ((plist-get last :busy))
              (prompt (me/spec-agents--prompt file)))
    (append (list :id (string-remove-prefix "agent-" (file-name-base file))
                  :file file
                  :name (or (alist-get 'description meta) (alist-get 'agentType meta) "subagente")
                  :model (me/spec-runs--model (plist-get last :model))
                  :tool (plist-get last :tool)
                  :time (plist-get last :time))
            prompt)))

(defun me/spec-agents--subagents (file since)
  "Return the running subagents of the session FILE, oldest first.
SINCE is when the session's process started, or nil.  Each is a plist
\(:id :file :name :model :tool :time :start :prompt :cwd); see
`me/spec-agents--subagent'.  One that cannot be read is left out."
  (seq-sort-by
   (lambda (sub) (float-time (plist-get sub :start)))
   #'<
   (delq nil (mapcar (lambda (one) (ignore-errors (me/spec-agents--subagent one since)))
                     (ignore-errors
                       (directory-files (expand-file-name "subagents" (file-name-sans-extension file))
                                        t "\\`agent-.*\\.jsonl\\'"))))))

;;; Past sessions

(defun me/spec-agents--sessions-dir (dir)
  "Return the directory where Claude Code keeps the sessions of DIR.
Claude Code names it after DIR with every character that is not a letter
or a digit turned into a hyphen."
  (expand-file-name
   (replace-regexp-in-string "[^[:alnum:]]" "-" (directory-file-name (expand-file-name dir)))
   "~/.claude/projects/"))

(defvar me/spec-agents-config-dirs '("~/.claude" "~/.claude-work") ;> the Claude config directories whose sessions/ list the running sessions
  "Claude config directories whose sessions/ hold one PID.json per running session.")

(defun me/spec-agents--descends-p (pid root)
  "Return non-nil when process PID is ROOT or runs under it, at most 6 levels down."
  (let ((depth 0))
    (while (and pid (/= pid root) (< depth 6))
      (setq pid (alist-get 'ppid (process-attributes pid))
            depth (1+ depth)))
    (eql pid root)))

(defvar claude-code-ide-mcp--sessions)
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp-server" (session))
(declare-function claude-code-ide-mcp-session-port "claude-code-ide-mcp-server" (session))

(defun me/spec-agents--ide-port (buffer)
  "Return the MCP port of the claude-code-ide session in BUFFER, or nil."
  (when (boundp 'claude-code-ide-mcp--sessions)
    (catch 'found
      (maphash (lambda (_id session)
                 (when (eq (claude-code-ide-mcp-session-buffer session) buffer)
                   (throw 'found (claude-code-ide-mcp-session-port session))))
               claude-code-ide-mcp--sessions)
      nil)))

(defun me/spec-agents--port-p (pid port)
  "Non-nil when process PID is an interactive Claude on MCP PORT.
claude-code-ide exports CLAUDE_CODE_SSE_PORT to the CLI it starts; the
headless sessions started from it inherit the variable but also set
CLAUDE_UNATTENDED, so they do not count."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "\0")
    (and (ignore-errors
           (insert-file-contents-literally (format "/proc/%d/environ" pid))
           t)
         (progn (goto-char (point-min)) t) ;. the variable may be the first one, right after the added NUL
         (search-forward (format "\0CLAUDE_CODE_SSE_PORT=%d\0" port) nil t)
         (progn (goto-char (point-min))
                (not (search-forward "\0CLAUDE_UNATTENDED=" nil t))))))

(defun me/spec-agents--session (buffer)
  "Return (FILE . SINCE) of the Claude session in agent BUFFER, or nil.
FILE is its session file and SINCE the time its process started, nil
when unknown.  Claude Code writes sessions/PID.json under its config
directory while a session runs, with the session id and directory.  The
session of a claude-code-ide terminal is the one whose process runs
under the buffer's process or, when the terminal has no process id
\(ghostel), the one on its MCP port."
  (let* (id since
         (root (and (get-buffer-process buffer)
                    (process-id (get-buffer-process buffer))))
         (port (and (not root) (me/spec-agents--ide-port buffer)))
         (cwd (seq-some
               (lambda (file)
                 (let-alist (ignore-errors (with-temp-buffer
                                             (insert-file-contents file)
                                             (json-parse-buffer :object-type 'alist)))
                   (when (and .sessionId .cwd
                              (let ((pid (string-to-number (file-name-base file))))
                                (cond (root (me/spec-agents--descends-p pid root))
                                      (t (me/spec-agents--port-p pid port)))))
                     (setq id .sessionId
                           since (and (numberp .startedAt) (seconds-to-time (/ .startedAt 1000.0))))
                     .cwd)))
               (and (or root port)
                    (mapcan (lambda (dir)
                              (let ((sessions (expand-file-name "sessions" dir)))
                                (and (file-directory-p sessions)
                                     (directory-files sessions t "\\`[0-9]+\\.json\\'"))))
                            me/spec-agents-config-dirs)))))
    (when id
      (cons (expand-file-name (concat id ".jsonl")
                              (me/spec-agents--sessions-dir
                               (or cwd (buffer-local-value 'default-directory buffer))))
            since))))

(defun me/spec-agents--session-file (buffer)
  "Return the session file of the Claude session in agent BUFFER, or nil.
See `me/spec-agents--session'."
  (car (me/spec-agents--session buffer)))

(defvar me/spec-agents-context-size nil ;> the tokens a session may use before it compacts; nil reads autoCompactWindow
  "Context tokens a Claude session may use, the SIZE of its context gauge.
nil means the autoCompactWindow of the Claude settings, else 1000000.")

(defun me/spec-agents--context-size ()
  "Return `me/spec-agents-context-size', or autoCompactWindow, or 1000000."
  (or me/spec-agents-context-size
      (let ((window (alist-get 'autoCompactWindow
                               (ignore-errors
                                 (with-temp-buffer
                                   (insert-file-contents
                                    (expand-file-name "settings.json"
                                                      (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude")))
                                   (json-parse-buffer :object-type 'alist))))))
        (and (natnump window) (> window 0) window))
      1000000))

(defun me/spec-agents--last (buffer &optional file)
  "Return what the session file of agent BUFFER shows last, as a plist.
:model is \"MODEL · EFFORT\" of the last answer, :context (USED . SIZE)
its context tokens and :busy non-nil while a turn runs (see
`me/spec-runs--last-1').  nil without a session file.  The subagents'
files are left out: see `me/spec-agents--subagents'.  FILE is the
session file, when the caller already found it."
  (when-let* ((file (or file (me/spec-agents--session-file buffer)))
              ((file-readable-p file))
              (last (me/spec-runs--last-1 file)))
    (list :model (when-let* ((model (plist-get last :model)))
                   (string-join (delq nil (list (me/spec-runs--model model) (plist-get last :effort)))
                                " · "))
          :context (when-let* ((tokens (plist-get last :tokens)))
                     (cons tokens (me/spec-agents--context-size)))
          :busy (plist-get last :busy))))

(defun me/spec-agents-model (buffer)
  "Return \"MODEL · EFFORT\" of the last answer of the session in BUFFER, or nil."
  (plist-get (me/spec-agents--last buffer) :model))

(defun me/spec-agents--session-title (file)
  "Return the title of the session FILE: its AI title, else its first prompt.
The AI title is the last one in the file; the first prompt is read from
its first 256 KB."
  (let ((title (with-temp-buffer
                 (call-process "sh" nil t nil "-c" ;. grep reads a session of many MB fast; only the newest title counts
                               "grep -h '^{\"type\":\"ai-title\"' \"$1\" | tail -n 1" "sh" file)
                 (alist-get 'aiTitle (ignore-errors (json-parse-string (string-trim (buffer-string))
                                                                       :object-type 'alist)))))
        prompt)
    (unless title
      (with-temp-buffer
        (insert-file-contents file nil 0 262144)
        (goto-char (point-min))
        (while (and (not prompt) (not (eobp)))
          (let ((entry (ignore-errors
                         (json-parse-string (buffer-substring (point) (line-end-position))
                                            :object-type 'alist))))
            (when (equal (alist-get 'type entry) "user")
              (let ((content (alist-get 'content (alist-get 'message entry))))
                (when (and (stringp content) (not (string-prefix-p "<" content))) ;. command and caveat blocks, not a prompt
                  (setq prompt content)))))
          (forward-line 1))))
    (string-trim (replace-regexp-in-string "[\n\t ]+" " " (or title prompt "(no prompt)")))))

(defun me/spec-agents--sessions (dir &optional limit)
  "Return the past Claude sessions of DIR, newest first, at most LIMIT (30).
Each is (ID TITLE TIME)."
  (let* ((files (ignore-errors
                  (directory-files (me/spec-agents--sessions-dir dir) t "\\.jsonl\\'")))
         (files (seq-take (seq-sort-by (lambda (f) (file-attribute-modification-time
                                                    (file-attributes f)))
                                       (lambda (a b) (time-less-p b a))
                                       files)
                          (or limit 30))))
    (mapcar (lambda (file)
              (list (file-name-base file) (me/spec-agents--session-title file)
                    (file-attribute-modification-time (file-attributes file))))
            files)))

(declare-function project-prompt-project-dir "project" (&optional prompt))

;;;###autoload
(defun me/spec-agents-resume (dir)
  "Resume a past Claude session of DIR in a new claude-code-ide terminal.
The sessions are read from Claude Code's own store, newest first, shown
with their date and title or first prompt."
  (interactive (list (project-prompt-project-dir)))
  (let* ((sessions (or (me/spec-agents--sessions dir)
                       (user-error "Nenhuma sessão antiga do Claude em %s" (abbreviate-file-name dir))))
         (alist (mapcar (lambda (session)
                          (cons (format "%s  %s" (format-time-string "%m-%d %H:%M" (nth 2 session))
                                        (truncate-string-to-width (nth 1 session) 100 nil nil "…"))
                                (car session)))
                        sessions))
         (choice (completing-read
                  "Retomar sessão: "
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity))
                      (complete-with-action action alist string predicate)))
                  nil t)))
    (require 'claude-code-ide)
    (let ((default-directory (file-name-as-directory (expand-file-name dir)))
          ;; `claude-code-ide-resume' only opens the CLI's own picker; the
          ;; extra flags reach the command line of the instance it starts.
          (claude-code-ide-cli-extra-flags
           (string-trim (concat claude-code-ide-cli-extra-flags " --resume "
                                (shell-quote-argument (cdr (assoc choice alist)))))))
      (claude-code-ide))))

(defun me/spec-agents--reply (file)
  "Return the text of the last answer in session FILE, or nil.
The answer is every text part of the assistant entries after the last
prompt the user typed, in order.  Only the last 4 MB of FILE are read."
  (with-temp-buffer
    (let ((size (file-attribute-size (file-attributes file)))
          parts done)
      (insert-file-contents file nil (max 0 (- size 4194304)) size)
      (goto-char (point-max))
      (while (and (not done) (zerop (forward-line -1)))
        (when (re-search-forward "\"type\":\"\\(assistant\\|user\\)\"" (line-end-position) t)
          (when-let* ((entry (ignore-errors
                               (json-parse-string (buffer-substring (line-beginning-position)
                                                                    (line-end-position))
                                                  :object-type 'alist :array-type 'list
                                                  :null-object nil :false-object nil))))
            (let ((content (alist-get 'content (alist-get 'message entry))))
              (pcase (alist-get 'type entry)
                ("assistant"
                 (dolist (part (reverse (and (listp content) content)))
                   (when (equal (alist-get 'type part) "text")
                     (push (alist-get 'text part) parts))))
                ("user"
                 (when (and parts (not (alist-get 'isMeta entry)) ;. a tool result or a caveat is no prompt
                            (or (stringp content)
                                (seq-some (lambda (part) (equal (alist-get 'type part) "text")) content)))
                   (setq done t))))))
          (beginning-of-line)))
      (and parts (string-join parts "\n\n")))))

;;;###autoload
(defun me/spec-agents-last-reply (agent)
  "Show the last answer of AGENT's session rendered as Org, to read or copy.
Interactively, the session of the current buffer, else one you pick."
  (interactive
   (list (or (seq-find (lambda (agent) (eq (plist-get agent :buffer) (current-buffer)))
                       (me/spec-agents))
             (me/spec-agents--choose "Última resposta da sessão: "))))
  (let* ((file (or (me/spec-agents--session-file (plist-get agent :buffer))
                   (user-error "%s não tem arquivo de sessão" (plist-get agent :name))))
         (text (or (and (file-readable-p file) (me/spec-agents--reply file))
                   (user-error "%s ainda não respondeu" (plist-get agent :name)))))
    (me/spec--show (me/spec--render (format "Última resposta: %s" (plist-get agent :name)) text file 1))))

;;; Headless runs

(defconst me/spec-runs--steps
  '((plan "planejando" "rodar a rodada")
    (verify "verificando" "planejar a próxima rodada, ou parar")
    (apply "codando" "checar a evidência")
    (evidence "evidência" "revisão de código, ou fold se falhar")
    (review "revisão" "triagem")
    (triage "triagem" "commit, ou codar as correções")
    (fold "fold" "codar de novo"))
  "The steps of a headless run: (KIND LABEL NEXT).
LABEL says what the step does, NEXT what the supervisor or the autopilot
runs after it.  `plan' and `verify' are supervisor sessions; the others
belong to the autopilot loop of one change.")

(defconst me/spec-runs--cmdline-re
  (concat "/opsx-\\(?:autopilot\\|supervisor\\)/[a-z]+\\.sh\0" ;. the scripts, apply.sh and review.sh too: they link a step to its autopilot
          "\\|\0-p\0/")                                       ;. a claude -p session started with a slash command
  "Match the raw command line of a process that may belong to a run.")

(defvar me/spec-runs-interval 10 ;> seconds a scan of the processes is reused; one scan reads every /proc/PID/cmdline (about 25 ms)
  "Seconds `me/spec-runs' reuses its last scan.")

(defvar me/spec-runs--cache nil
  "(TIME . STEPS) of the last scan of `me/spec-runs'.")

(defvar me/spec-runs--files (make-hash-table)
  "Session file of each claude step, by process id.")

(defun me/spec-runs--classify (args)
  "Return (KIND . NAME) for the process whose argument list is ARGS, or nil.
KIND is a step of `me/spec-runs--steps', or `supervise', `autopilot' or
`link' for the scripts around the steps.  NAME is the feature or the
change the process works on, nil when its arguments do not say (a code
review names only paths)."
  (if-let* ((script (seq-find (lambda (arg)
                                (string-match-p "/opsx-[a-z]+/[a-z]+\\.sh\\'" arg))
                              args)))
      (let ((name (cadr (member script args))))
        (pcase (file-name-base script)
          ("supervise" (cons 'supervise name))
          ("autopilot" (cons 'autopilot name))
          ("verify" (cons 'evidence name))
          (_ (cons 'link nil))))
    (let ((prompt (or (cadr (member "-p" args)) "")))
      (cond ((string-match "\\`/openspec-apply-change \\(\\S-+\\)" prompt)
             (cons 'apply (match-string 1 prompt)))
            ((string-match "\\`/opsx-\\(?:autopilot\\|supervisor\\) \\(\\S-+\\) --phase \\([a-z]+\\)"
                           prompt)
             (let ((kind (intern (match-string 2 prompt))))
               (and (assq kind me/spec-runs--steps) (cons kind (match-string 1 prompt)))))
            ((string-prefix-p "/code-review " prompt)
             (cons 'review nil))))))

(defun me/spec-runs--processes ()
  "Return the processes that may belong to a headless OpenSpec run.
Each is a plist (:pid :ppid :start :args :cwd).  Every command line is
read from /proc and matched with `me/spec-runs--cmdline-re'; only the
matches pay for `process-attributes'.  Without /proc, return nil."
  (let (found)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dolist (pid (list-system-processes))
        (erase-buffer)
        (when (and (ignore-errors
                     (insert-file-contents-literally (format "/proc/%d/cmdline" pid))
                     t)
                   (progn (goto-char (point-min))
                          (re-search-forward me/spec-runs--cmdline-re nil t)))
          (let ((attributes (process-attributes pid)))
            (push (list :pid pid
                        :ppid (alist-get 'ppid attributes)
                        :start (alist-get 'start attributes)
                        :args (split-string (decode-coding-string (buffer-string) 'utf-8) "\0" t)
                        :cwd (file-symlink-p (format "/proc/%d/cwd" pid)))
                  found)))))
    found))

(defun me/spec-runs--build (processes)
  "Return the steps that run now among PROCESSES, from `me/spec-runs--processes'.
Each step is the process plist with :kind, :change and :feature added:
the change and the feature come from its own arguments or from the
autopilot and supervisor scripts above it.  A step started by another
step (verify.sh run by a verifying session) belongs to that step and is
left out."
  (let ((by-pid (make-hash-table)))
    (dolist (process processes)
      (when-let* ((kind (me/spec-runs--classify (plist-get process :args))))
        (puthash (plist-get process :pid) (cons kind process) by-pid)))
    (let (steps)
      (maphash
       (lambda (_pid entry)
         (pcase-let ((`((,kind . ,name) . ,process) entry))
           (when (assq kind me/spec-runs--steps)
             (let ((parent (gethash (plist-get process :ppid) by-pid))
                   autopilot supervise nested)
               (while parent ;. the scripts above it, up to the first process that is not part of a run
                 (pcase (car (car parent))
                   ('autopilot (setq autopilot (or autopilot (cdr (car parent)))))
                   ('supervise (setq supervise (or supervise (cdr (car parent)))))
                   ('link nil)
                   (_ (setq nested t)))
                 (setq parent (gethash (plist-get (cdr parent) :ppid) by-pid)))
               (unless nested
                 (let ((own (memq kind '(plan verify))))
                   (push (append (list :kind kind
                                       :change (if own nil (or name autopilot))
                                       :feature (if own name supervise))
                                 process)
                         steps)))))))
       by-pid)
      (seq-sort-by (lambda (step) (float-time (plist-get step :start))) #'< steps))))

(defun me/spec-runs--mtime (file)
  "Return the modification time of FILE."
  (file-attribute-modification-time (file-attributes file)))

(defun me/spec-runs--transcript (step)
  "Return the session file of the claude STEP, or nil before it exists.
It is the newest file of the session directory of the step's working
directory, written since the step started, whose first 64 KB hold its
prompt: a skill's arguments as <command-args>, or a built-in command
such as /code-review as the whole prompt."
  (when-let* ((cwd (plist-get step :cwd))
              (prompt (cadr (member "-p" (plist-get step :args))))
              (space (string-search " " prompt))
              (needles (list (concat "<command-args>" (substring prompt (1+ space)) "</command-args>")
                             (concat "\"content\":\"" prompt "\"")))
              (files (ignore-errors
                       (directory-files (me/spec-agents--sessions-dir cwd) t "\\.jsonl\\'"))))
    (seq-find (lambda (file)
                (with-temp-buffer
                  (insert-file-contents file nil 0 65536)
                  (seq-some (lambda (needle)
                              (goto-char (point-min))
                              (search-forward needle nil t))
                            needles)))
              (seq-sort-by #'me/spec-runs--mtime
                           (lambda (a b) (time-less-p b a))
                           (seq-remove (lambda (file)
                                         (time-less-p (me/spec-runs--mtime file)
                                                      (plist-get step :start)))
                                       files)))))

(defun me/spec-runs--tool-text (name input)
  "Return the tool call NAME with INPUT as one short line.
The argument shown is the file name of a path, else the command, the
pattern, the skill, the description or the URL."
  (let* ((text (lambda (key) (let ((value (alist-get key input))) (and (stringp value) value))))
         (arg (or (when-let* ((file (funcall text 'file_path))) (file-name-nondirectory file))
                  (funcall text 'command) (funcall text 'pattern) (funcall text 'skill)
                  (funcall text 'description) (funcall text 'url))))
    (string-trim (replace-regexp-in-string "[\n\t ]+" " " (concat name " " (or arg ""))))))

(defun me/spec-runs--last-1 (file)
  "Return what the session FILE did last, as a plist.
:model and :effort are those of its last answer, :tokens the context
tokens that answer read and :advisor the model it consults; :tool is its
last tool call, from `me/spec-runs--tool-text', and :time when that call
was made.  :busy is non-nil while a turn runs (see
`me/spec-runs--turn').  Only the last 256 KB of FILE are read, or the
last 4 MB when those hold no answer: screenshots a turn read can fill
256 KB."
  (let ((size (file-attribute-size (file-attributes file))))
    (seq-some (lambda (window)
                (let ((result (me/spec-runs--last-window file size window)))
                  (and (plist-member result :model) result)))
              (if (> size 262144) '(262144 4194304) '(262144)))))

(defun me/spec-runs--turn (entry)
  "Return `busy' or `idle' for session ENTRY, or nil when it tells neither.
An answer that calls a tool, a tool result and a prompt mean a turn
runs; an answer that ends the turn, the turn's duration line and an
interrupt mean none does.  Caveats and local command output tell
neither."
  (let ((content (alist-get 'content (alist-get 'message entry))))
    (pcase (alist-get 'type entry)
      ("assistant" (if (equal (alist-get 'stop_reason (alist-get 'message entry)) "tool_use")
                       'busy
                     'idle))
      ("system" (and (equal (alist-get 'subtype entry) "turn_duration") 'idle))
      ("user"
       (let ((text (if (stringp content)
                       content
                     (alist-get 'text (seq-find (lambda (part) (equal (alist-get 'type part) "text"))
                                                content)))))
         (cond ((alist-get 'isMeta entry) nil)
               ((and text (string-prefix-p "[Request interrupted" text)) 'idle)
               ((and (stringp content) (string-prefix-p "<" content)) nil) ;. a slash command's echo or output
               (t 'busy)))))))

(defun me/spec-runs--last-window (file size window)
  "Return what the last WINDOW bytes of FILE, SIZE bytes long, show.
A plist as from `me/spec-runs--last-1'."
  (with-temp-buffer
    (insert-file-contents file nil (max 0 (- size window)) size)
    (goto-char (point-max))
    (let (result turn)
      (while (and (not (plist-get result :tool)) (zerop (forward-line -1)))
        (when (re-search-forward "\"type\":\"\\(assistant\\|user\\)\"\\|\"subtype\":\"turn_duration\""
                                 (line-end-position) t)
          (when-let* ((entry (ignore-errors
                               (json-parse-string (buffer-substring (line-beginning-position)
                                                                    (line-end-position))
                                                  :object-type 'alist :array-type 'list
                                                  :null-object nil :false-object nil))))
            (unless turn ;. the newest entry that tells it
              (when (setq turn (me/spec-runs--turn entry))
                (setq result (plist-put result :busy (eq turn 'busy)))))
            (when (equal (alist-get 'type entry) "assistant")
              (let ((message (alist-get 'message entry)))
                (unless (plist-get result :model)
                  (let ((usage (alist-get 'usage message)))
                    (setq result (append (list :model (alist-get 'model message)
                                               :effort (alist-get 'effort entry)
                                               :advisor (alist-get 'advisorModel entry)
                                               :tokens (and usage
                                                            (+ (or (alist-get 'input_tokens usage) 0)
                                                               (or (alist-get 'cache_creation_input_tokens usage) 0)
                                                               (or (alist-get 'cache_read_input_tokens usage) 0))))
                                         result))))
                (when-let* ((call (car (last (seq-filter (lambda (part)
                                                           (equal (alist-get 'type part) "tool_use"))
                                                         (and (listp (alist-get 'content message))
                                                              (alist-get 'content message)))))))
                  (setq result (append (list :tool (me/spec-runs--tool-text
                                                    (alist-get 'name call) (alist-get 'input call))
                                             :time (ignore-errors
                                                     (encode-time (iso8601-parse
                                                                   (alist-get 'timestamp entry)))))
                                       result))))))
          (beginning-of-line)))
      result)))

(defun me/spec-runs--last (file)
  "Return what the session FILE or one of its subagents did last.
A plist as from `me/spec-runs--last-1'.  The subagent files sit in
FILE's subagents directory; a /code-review session answers only there.
Each key comes from the newest file that has it."
  (let ((files (cons file (ignore-errors
                            (directory-files (expand-file-name "subagents" (file-name-sans-extension file))
                                             t "\\.jsonl\\'"))))
        result)
    (dolist (one (seq-sort-by #'me/spec-runs--mtime (lambda (a b) (time-less-p b a)) files))
      (let ((last (me/spec-runs--last-1 one)))
        (dolist (key '(:model :effort :advisor :tool :time))
          (unless (plist-get result key)
            (setq result (plist-put result key (plist-get last key)))))))
    result))

(defun me/spec-runs--model (id)
  "Return the model ID claude-sonnet-5-5 as \"sonnet 5.5\"; other ids as they are."
  (if (and id (string-match "\\`claude-\\([a-z]+\\)-\\([0-9]+\\)-\\([0-9]+\\)" id))
      (format "%s %s.%s" (match-string 1 id) (match-string 2 id) (match-string 3 id))
    id))

(defun me/spec-runs--enrich (step)
  "Return STEP with :model, :effort, :advisor, :tool and :time added.
They come from its session file (see `me/spec-runs--last'); until the
session answers, the model, effort and advisor are those of its command
line.  An evidence check runs no session and gets none of them."
  (let* ((args (plist-get step :args))
         (pid (plist-get step :pid))
         (file (and (not (eq (plist-get step :kind) 'evidence))
                    (or (gethash pid me/spec-runs--files)
                        (puthash pid (me/spec-runs--transcript step) me/spec-runs--files))))
         (last (and file (me/spec-runs--last file)))
         (flag (lambda (name) (and (not (eq (plist-get step :kind) 'evidence))
                                   (cadr (member name args))))))
    (append (list :model (me/spec-runs--model (or (plist-get last :model) (funcall flag "--model")))
                  :effort (or (plist-get last :effort) (funcall flag "--effort"))
                  :advisor (me/spec-runs--model (or (plist-get last :advisor) (funcall flag "--advisor")))
                  :tool (plist-get last :tool)
                  :time (plist-get last :time))
            step)))

(defun me/spec-runs--of-subagents ()
  "Return a step for each running subagent that applies an OpenSpec change.
Only the first line of its prompt is read, as `me/spec-runs--classify'
reads the prompt of a headless apply.  Each is a plist (:kind apply
:change NAME :subagent ID :start :cwd :model :tool :time), with no :pid."
  (mapcan (lambda (agent)
            (seq-keep (lambda (sub)
                        (let ((step (me/spec-runs--classify
                                     (list "-p" (car (split-string (or (plist-get sub :prompt) "") "\n"))))))
                          (when (eq (car step) 'apply)
                            (list :kind 'apply :change (cdr step) :subagent (plist-get sub :id)
                                  :start (plist-get sub :start) :cwd (plist-get sub :cwd)
                                  :model (plist-get sub :model) :tool (plist-get sub :tool)
                                  :time (plist-get sub :time)))))
                      (plist-get agent :subagents)))
          (me/spec-agents)))

(defun me/spec-runs ()
  "Return the steps of the OpenSpec runs active now.
First the headless ones, oldest first.  A run is a supervisor
\(supervise.sh) or an autopilot loop (autopilot.sh) started by hand; a
step is the session or script it runs now.  Each is a plist with :kind
\(see `me/spec-runs--steps'), :change, :feature, :pid, :start, and what
`me/spec-runs--enrich' adds.  A scan younger than
`me/spec-runs-interval' seconds is reused.  Then the subagents that apply
a change, from `me/spec-runs--of-subagents', read on each call."
  (append
   (if (and me/spec-runs--cache
            (< (float-time (time-since (car me/spec-runs--cache))) me/spec-runs-interval))
       (cdr me/spec-runs--cache)
     (let* ((steps (me/spec-runs--build (me/spec-runs--processes)))
            (live (mapcar (lambda (step) (plist-get step :pid)) steps)))
       (maphash (lambda (pid _) ;. a pid may come back as another process
                  (unless (memq pid live) (remhash pid me/spec-runs--files)))
                me/spec-runs--files)
       (cdr (setq me/spec-runs--cache
                  (cons (current-time) (mapcar #'me/spec-runs--enrich steps))))))
   (me/spec-runs--of-subagents)))

;;; Embark: actions on an ID in any buffer

;;;###autoload
(defun me/spec-send-id (id)
  "Type a reference to the OpenSpec item with ID into a session you pick.
The text names the item, its owner and its source line, ready for your
question; nothing is submitted."
  (interactive (list (or (me/spec--id-at-point) (read-string "OpenSpec ID: "))))
  (let ((item (me/spec--read-item id)))
    (me/spec-agents-send
     (me/spec-agents--choose "Enviar para a sessão: " (plist-get item :source))
     (format "Sobre a %s de %s (%s:%d): " (plist-get item :id) (plist-get item :owner)
             (abbreviate-file-name (plist-get item :source)) (plist-get item :line)))))

(defvar-keymap me/spec-embark-id-map
  :doc "Embark actions on an OpenSpec ID such as D27, Q3 or 2.1."
  "RET" #'me/spec-show-id
  "s" #'me/spec-show-id
  "e" #'me/spec-visit-id
  "m" #'me/spec-send-id)

;;;###autoload
(defun me/spec-embark-target ()
  "Return (openspec-id . ID) for the OpenSpec ID at point, for Embark.
In a programming mode only a Qn or Dn ID counts: N.M there is more often
a number than a task."
  (when-let* ((id (me/spec--id-at-point)))
    (unless (and (derived-mode-p 'prog-mode) (not (string-match-p "\\`[QD]" id)))
      (cons 'openspec-id id))))

(provide 'me-spec-agents)
;;; me-spec-agents.el ends here
