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
;; Both front ends are optional: without one, its sessions are not listed.

;;; Code:

(require 'seq)

(defvar me/claude-attention-buffers)
(defvar claude-code-ide-mcp--sessions)
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp" (session))
(declare-function claude-code-ide--terminal-send-string "claude-code-ide" (string))
(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-status "agent-shell" ())
(declare-function agent-shell-insert "agent-shell" (&rest args)) ;. keyword arguments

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
an agent-shell turn runs, else `idle'."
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

(provide 'me-spec-agents)
;;; me-spec-agents.el ends here
