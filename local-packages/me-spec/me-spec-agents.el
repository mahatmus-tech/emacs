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
`waiting' or `finished' from `me/claude-attention-buffers', `busy' while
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
                          :state (if (eq (with-current-buffer buffer
                                           (ignore-errors (agent-shell-status)))
                                         'busy)
                                     'busy
                                   'idle)))
                  (me/spec-agents--shell-buffers)))))
    (seq-sort-by (lambda (agent) (me/spec-agents--rank (plist-get agent :state)))
                 #'< agents)))

(defun me/spec-agents--choose (prompt)
  "Read an agent session with PROMPT and return its plist.
Signal a `user-error' when no session is open."
  (let* ((agents (or (me/spec-agents)
                     (user-error "No Claude session is open (C-c k or C-c K)")))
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

(provide 'me-spec-agents)
;;; me-spec-agents.el ends here
