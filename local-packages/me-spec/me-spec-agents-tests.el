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
        ("claude: d" claude "/tmp/d/" waiting))
    (let ((agents (me/spec-agents)))
      (should (equal (mapcar (lambda (a) (plist-get a :name)) agents)
                     '("claude: d" "claude: b" "Claude @ c" "claude: a")))
      (should (equal (mapcar (lambda (a) (plist-get a :state)) agents)
                     '(waiting finished busy idle)))
      (should (equal (plist-get (car agents) :dir) "/tmp/d/"))
      (should (equal (plist-get (nth 2 agents) :kind) 'shell)))))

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
              (should (string-match-p "^  claude: d  waiting  /tmp/d/$" text))
              (should (string-match-p "^  Claude @ c  busy  /tmp/c/$" text)))
            (goto-char (point-min))
            (re-search-forward "^  claude: d")
            (let (shown)
              (cl-letf (((symbol-function 'pop-to-buffer)
                         (lambda (buffer &rest _) (setq shown buffer))))
                (me/spec-cockpit-visit))
              (should (equal (buffer-name shown) "claude: d")))))
      (delete-directory me/spec-store t))))

(provide 'me-spec-agents-tests)
;;; me-spec-agents-tests.el ends here
