;;; me-spec-agents.el --- The Claude sessions open in this Emacs -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; One list of the agent sessions open in this Emacs, whatever their front
;; end: claude-code-ide terminals and agent-shell buffers.  Each has a
;; state: `waiting' (asks for input or permission) and `finished' (ended
;; its turn while not looked at) come from the claude-attention marks of
;; the host configuration; `busy' and `idle' from agent-shell.  The list
;; puts the sessions that need the user first.
;;
;; `me/spec-agents-send' types a text into a session's input without
;; submitting it, so the user reads it and presses RET.  The cockpit shows
;; the list; `me/spec-org-propose' uses it to start a change from a task.
;; `me/spec-agents-comment' sends a comment on the line or region at point,
;; in a file or in a Magit diff hunk, the way a review comment goes back to
;; the agent that wrote the code.
;; `me/spec-agents-resume' reopens a past session of a directory in
;; agent-shell, read from Claude Code's session store.  On an OpenSpec ID
;; in any buffer, Embark offers to show, visit or send it to a session
;; (`me/spec-embark-target', `me/spec-embark-id-map').
;; Both front ends are optional: without one, its sessions are not listed.

;;; Code:

(require 'seq)
(require 'map)
(require 'me-spec)

(defvar me/claude-attention-buffers)
(defvar claude-code-ide-mcp--sessions)
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp" (session))
(declare-function claude-code-ide--terminal-send-string "claude-code-ide" (string))
(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-status "agent-shell" ())
(declare-function agent-shell-insert "agent-shell" (&rest args)) ;. keyword arguments
(declare-function agent-shell--state "agent-shell" ())
(declare-function agent-shell--start "agent-shell" (&rest args)) ;. keyword arguments
(declare-function agent-shell-anthropic-make-claude-code-config "agent-shell-anthropic" ())

(defun me/spec-agents--context ()
  "Return (USED . SIZE) context tokens of the agent-shell buffer at hand, or nil.
agent-shell keeps them in the :usage of its state after each turn; that
state has no public reader, so a change there yields nil, not an error."
  (ignore-errors
    (let* ((usage (map-elt (agent-shell--state) :usage))
           (used (map-elt usage :context-used))
           (size (map-elt usage :context-size)))
      (and (natnump used) (natnump size) (> size 0) (cons used size)))))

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

(defun me/spec-agents--shell-buffers ()
  "Return the agent-shell buffers, most recently used first."
  (when (fboundp 'agent-shell-buffers)
    (seq-filter #'buffer-live-p (agent-shell-buffers))))

(defun me/spec-agents--rank (state)
  "Return the sort rank of STATE: the sessions that need the user first."
  (pcase state ('waiting 0) ('finished 1) ('busy 2) (_ 3)))

(defun me/spec-agents ()
  "Return the agent sessions of this Emacs, those that need the user first.
Each is a plist (:buffer BUFFER :name NAME :kind KIND :dir DIR :state
STATE).  KIND is `claude' (a claude-code-ide terminal) or `shell' (an
agent-shell buffer); DIR is the buffer's `default-directory'.  STATE is
`waiting' or `finished' from `me/claude-attention-buffers' (`waiting' too
when an agent-shell turn waits for a permission), `busy' while
an agent-shell turn runs, else `idle'.  An agent-shell session also has
:context (USED . SIZE), its context tokens, once a turn reported them."
  (let ((agents
         (append
          (mapcar (lambda (buffer)
                    (list :buffer buffer :name (buffer-name buffer) :kind 'claude
                          :dir (buffer-local-value 'default-directory buffer)
                          :state (or (alist-get buffer
                                                (bound-and-true-p
                                                 me/claude-attention-buffers)
                                                nil nil #'eq)
                                     'idle)))
                  (me/spec-agents--claude-buffers))
          (mapcar (lambda (buffer)
                    (list :buffer buffer :name (buffer-name buffer) :kind 'shell
                          :dir (buffer-local-value 'default-directory buffer)
                          :context (with-current-buffer buffer (me/spec-agents--context))
                          :state (pcase (with-current-buffer buffer
                                          (ignore-errors (agent-shell-status)))
                                   ('busy 'busy)
                                   ('blocked 'waiting) ;. a permission or a question waits for the user
                                   (_ 'idle))))
                  (me/spec-agents--shell-buffers)))))
    (seq-sort-by (lambda (agent) (me/spec-agents--rank (plist-get agent :state)))
                 #'< agents)))

(defun me/spec-agents--choose (prompt &optional file)
  "Read an agent session with PROMPT and return its plist.
When FILE is given, the sessions whose directory holds it come first.
Signal a `user-error' when no session is open."
  (let* ((agents (or (me/spec-agents)
                     (user-error "No Claude session is open (C-c k or C-c K)")))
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
                                        (plist-get agent :state)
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
    (or (cdr (assoc choice alist)) (user-error "No session chosen"))))

(defun me/spec-agents-send (agent text)
  "Type TEXT into the input of AGENT, a plist from `me/spec-agents', and show it.
TEXT is not submitted: the user reads it and presses RET."
  (let ((buffer (plist-get agent :buffer)))
    (pcase (plist-get agent :kind)
      ('claude (with-current-buffer buffer
                 (claude-code-ide--terminal-send-string text)))
      ('shell (agent-shell-insert :text text :shell-buffer buffer :no-focus t)))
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
            (user-error "Not in a file or a diff hunk"))
          (list (read-string "Comment for the agent: "))))
  (let ((place (or (me/spec-agents--place)
                   (user-error "Not in a file or a diff hunk"))))
    (me/spec-agents-send
     (me/spec-agents--choose "Comment to session: " (car place))
     (format "Em %s:%s: %s" (car place) (cdr place)
             (replace-regexp-in-string "\n" " " comment)))))

;;; Past sessions

(defun me/spec-agents--sessions-dir (dir)
  "Return the directory where Claude Code keeps the sessions of DIR.
Claude Code names it after DIR with every character that is not a letter
or a digit turned into a hyphen."
  (expand-file-name
   (replace-regexp-in-string "[^[:alnum:]]" "-" (directory-file-name (expand-file-name dir)))
   "~/.claude/projects/"))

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
  "Resume a past Claude session of DIR in a new agent-shell buffer.
The sessions are read from Claude Code's own store, newest first, shown
with their date and title or first prompt."
  (interactive (list (project-prompt-project-dir)))
  (let* ((sessions (or (me/spec-agents--sessions dir)
                       (user-error "No past Claude session in %s" (abbreviate-file-name dir))))
         (alist (mapcar (lambda (session)
                          (cons (format "%s  %s" (format-time-string "%m-%d %H:%M" (nth 2 session))
                                        (truncate-string-to-width (nth 1 session) 100 nil nil "…"))
                                (car session)))
                        sessions))
         (choice (completing-read
                  "Resume session: "
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity))
                      (complete-with-action action alist string predicate)))
                  nil t)))
    (require 'agent-shell-anthropic)
    (let ((default-directory (file-name-as-directory (expand-file-name dir))))
      ;; What `agent-shell-resume-session' does, with the Claude config of
      ;; C-c K: that command asks which agent when none is preferred.
      (agent-shell--start :config (agent-shell-anthropic-make-claude-code-config)
                          :session-id (cdr (assoc choice alist))
                          :new-session t
                          :cwd default-directory))))

;;; Embark: actions on an ID in any buffer

;;;###autoload
(defun me/spec-send-id (id)
  "Type a reference to the OpenSpec item with ID into a session you pick.
The text names the item, its owner and its source line, ready for your
question; nothing is submitted."
  (interactive (list (or (me/spec--id-at-point) (read-string "OpenSpec ID: "))))
  (let ((item (me/spec--read-item id)))
    (me/spec-agents-send
     (me/spec-agents--choose "Send to session: " (plist-get item :source))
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
