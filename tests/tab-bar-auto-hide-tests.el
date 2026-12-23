;;; tab-bar-auto-hide-tests.el --- ERT for the tab bar auto-hide -*- lexical-binding: t -*-

;; Run with `make check-custom': custom.el alone, under emacs -Q --batch.

(require 'ert)
(require 'cl-lib)

(defvar tabs-tests-now)
(defvar tabs-tests-pointer)

(defmacro tabs-tests-with (&rest body)
  "Run BODY with a hidden bar and a fake pointer, focus, bar height and clock."
  (declare (indent 0) (debug t))
  `(let ((tabs-tests-now 100.0)
         (tabs-tests-pointer '(50 . 300))
         (tab-bar-tab-post-select-functions (list #'me/tab-bar-reveal-on-switch))
         (tab-bar-tab-post-open-functions (list #'me/tab-bar-reveal-on-switch))
         (post-command-hook nil)
         (this-command 'tab-next)
         (last-command-event ?a))
     (cl-letf (((symbol-function 'me/tab-bar--pointer) (lambda () tabs-tests-pointer))
               ((symbol-function 'me/tab-bar--now) (lambda () tabs-tests-now))
               ((symbol-function 'frame-focus-state) (lambda (&optional _) t))
               ((symbol-function 'tab-bar-height) (lambda (&rest _) 28)))
       (me/tab-bar-conceal)
       (unwind-protect (progn ,@body)
         (me/tab-bar-conceal)
         (setq me/tab-bar--last-pointer nil)))))

(defun tabs-tests-command (&optional event)
  "End a command started by EVENT, a key by default."
  (let ((last-command-event (or event ?a)))
    (run-hooks 'post-command-hook)))

(defun tabs-tests-tick (seconds &optional pointer)
  "Advance the clock by SECONDS, move to POINTER if given, and tick."
  (setq tabs-tests-now (+ tabs-tests-now seconds))
  (when pointer (setq tabs-tests-pointer pointer))
  (let ((this-command nil))
    (me/tab-bar-tick)))

(ert-deftest tab-bar-switch-reveals-and-next-command-conceals ()
  (tabs-tests-with
    (me/tab-bar-reveal-on-switch)
    (should me/tab-bar--hide-at)
    (should (eq tab-bar-show t))
    (tabs-tests-command)
    (should me/tab-bar--hide-at)
    (tabs-tests-command)
    (should-not me/tab-bar--hide-at)
    (should-not tab-bar-show)
    (should-not (memq #'me/tab-bar--post-command post-command-hook))))

(ert-deftest tab-bar-switches-in-a-row-stay-visible ()
  (tabs-tests-with
    (dotimes (_ 3)
      (me/tab-bar-reveal-on-switch)
      (tabs-tests-command)
      (tabs-tests-tick 1.0)
      (should me/tab-bar--hide-at))))

(ert-deftest tab-bar-timeout-conceals ()
  (tabs-tests-with
    (me/tab-bar-reveal-on-switch)
    (tabs-tests-command)
    (tabs-tests-tick 1.4)
    (should me/tab-bar--hide-at)
    (tabs-tests-tick 0.2)
    (should-not me/tab-bar--hide-at)))

(ert-deftest tab-bar-quiet-and-timer-do-not-reveal ()
  (tabs-tests-with
    (let ((me/tab-bar-quiet t))
      (me/tab-bar-reveal-on-switch))
    (me/tab-bar-call-quietly #'me/tab-bar-reveal-on-switch)
    (let ((this-command nil))
      (me/tab-bar-reveal-on-switch))
    (should-not me/tab-bar--hide-at)))

(ert-deftest tab-bar-two-ticks-at-the-top-reveal ()
  (tabs-tests-with
    (tabs-tests-tick 0.2 '(50 . 2))
    (should-not me/tab-bar--hide-at)
    (tabs-tests-tick 0.2)
    (should me/tab-bar--hide-at)
    (should-not me/tab-bar--fresh)))

(ert-deftest tab-bar-one-tick-at-the-top-does-not-reveal ()
  (tabs-tests-with
    (tabs-tests-tick 0.2 '(50 . 2))
    (tabs-tests-tick 0.2 '(50 . 300))
    (tabs-tests-tick 0.2 '(50 . 2))
    (should-not me/tab-bar--hide-at)))

(ert-deftest tab-bar-still-pointer-does-not-reveal-after-conceal ()
  (tabs-tests-with
    (setq tabs-tests-pointer '(50 . 2))
    (me/tab-bar-reveal-on-switch)
    (me/tab-bar-conceal)
    (dotimes (_ 3) (tabs-tests-tick 0.2))
    (should-not me/tab-bar--hide-at)))

(ert-deftest tab-bar-pointer-on-the-bar-holds-then-leaves ()
  (tabs-tests-with
    (me/tab-bar-reveal-on-switch)
    (tabs-tests-command)
    (tabs-tests-tick 1.4 '(50 . 10))
    (tabs-tests-tick 0.3)
    (should me/tab-bar--hide-at)
    (tabs-tests-tick 0.2 '(50 . 300))
    (should me/tab-bar--hide-at)
    (tabs-tests-tick 0.4)
    (should-not me/tab-bar--hide-at)))

(ert-deftest tab-bar-mouse-command-on-the-bar-does-not-conceal ()
  (tabs-tests-with
    (me/tab-bar-reveal-on-switch)
    (tabs-tests-command)
    (setq tabs-tests-pointer '(50 . 10))
    (tabs-tests-command '(down-mouse-1))
    (should me/tab-bar--hide-at)
    (setq tabs-tests-pointer '(50 . 300))
    (tabs-tests-command '(mouse-1))
    (should-not me/tab-bar--hide-at)))

(ert-deftest tab-bar-still-pointer-stops-holding ()
  (tabs-tests-with
    (me/tab-bar-reveal-on-switch)
    (tabs-tests-command)
    (tabs-tests-tick 0.2 '(50 . 10))
    (tabs-tests-tick 2.9)
    (should me/tab-bar--hide-at)
    (tabs-tests-tick 0.6)
    (should-not me/tab-bar--hide-at)))

(ert-deftest tab-bar-conceal-keeps-the-mode-and-takes-no-line ()
  (tabs-tests-with
    (unwind-protect
        (progn
          (tab-bar-mode 1)
          (me/tab-bar-reveal-on-switch)
          (me/tab-bar-conceal)
          (should tab-bar-mode)
          (should (eq 0 (frame-parameter nil 'tab-bar-lines)))
          (let ((me/tab-bar-quiet t))
            (tab-bar-new-tab))
          (should (eq 0 (frame-parameter nil 'tab-bar-lines)))
          (tab-bar-close-tab))
      (tab-bar-mode -1))))

(ert-deftest tab-bar-claude-count-goes-to-the-mode-line ()
  (let ((me/claude-attention-buffers '((a . waiting) (b . waiting) (c . finished))))
    (let ((text (me/claude-attention-mode-line)))
      (should (string-search "● 2" text))
      (should (string-search "✓ 1" text))
      (should (eq (lookup-key (get-text-property 0 'local-map text) [mode-line mouse-1])
                  'me/spec-cockpit))))
  (let ((me/claude-attention-buffers nil))
    (should-not (me/claude-attention-mode-line)))
  (should (equal (car global-mode-string) ""))
  (should (member '(:eval (me/claude-attention-mode-line)) global-mode-string)))

;;; tab-bar-auto-hide-tests.el ends here
