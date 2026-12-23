;;; me-panel-tests.el --- Tests for me-panel -*- lexical-binding: t -*-

;;; Commentary:

;; Run with `make test' in this directory.

;;; Code:

(require 'ert)
(require 'me-panel)
(require 'org)
(require 'svg)

(defmacro me-panel-tests--with-panel (&rest body)
  "Run BODY in a section buffer: A (a1, a2 cut with a bar) and B (b1), folded."
  (declare (indent 0))
  `(with-temp-buffer
     (magit-section-mode)
     (let ((inhibit-read-only t))
       (magit-insert-section (root)
         (magit-insert-section (group "a")
           (magit-insert-heading "Alpha  2")
           (magit-insert-section (row "a1") (insert "  a1   first\n"))
           (magit-insert-section (row "a2")
             (insert "  " (me/panel-fit "a2 a long title" 6)
                     (propertize " " 'display '(space :align-to 20)) "3/4\n")))
         (magit-insert-section (group "b" t)
           (magit-insert-heading "Beta")
           (magit-insert-section (row "b1") (insert "  b1\n")))))
     (goto-char (point-min))
     ,@body))

(ert-deftest me-panel-fit-keeps-the-whole-text ()
  "A cut text carries the whole of it; a text that fits is left alone."
  (should (equal (me/panel-fit "short" 10) "short"))
  (should-not (get-text-property 0 'help-echo (me/panel-fit "short" 10)))
  (let ((cut (me/panel-fit (propertize "a long title" 'face 'bold) 6)))
    (should (equal (substring-no-properties cut) "a lon…"))
    (should (equal (get-text-property 0 'help-echo cut) "a long title"))
    (should (eq (get-text-property 0 'face cut) 'bold))))

(ert-deftest me-panel-eldoc-and-index ()
  "The echo text is the cut row's whole text; the index has every section."
  (me-panel-tests--with-panel
    (should-not (me/panel-eldoc))
    (search-forward "a2")
    (beginning-of-line)
    (should (equal (me/panel-eldoc) "a2 a long title"))
    (should (equal (mapcar #'car (me/panel-imenu-index))
                   '("Alpha" "Alpha › a1 first" "Alpha › a2 a …" "Beta" "Beta › b1")))))

(ert-deftest me-panel-jump-unfolds ()
  "Jumping to a folded top-level section goes there and shows it."
  (me-panel-tests--with-panel
    (let ((beta (magit-get-section '((group . "b") (root)))))
      (magit-section-hide beta)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Beta")))
        (me/panel-jump))
      (should (looking-at-p "Beta"))
      (should-not (oref beta hidden)))))

(ert-deftest me-panel-keeping-point-follows-the-row ()
  "After a redraw point is on the same entry, or on its line when it is gone."
  (me-panel-tests--with-panel
    (search-forward "b1")
    (beginning-of-line)
    (let ((inhibit-read-only t))
      (me/panel-keeping-point ;. the entry moves two lines down
        (erase-buffer)
        (magit-insert-section (root)
          (insert "new\nnew\n")
          (magit-insert-section (group "b")
            (magit-insert-heading "Beta")
            (magit-insert-section (row "b1") (insert "  b1\n")))))
      (should (looking-at-p "  b1"))
      (me/panel-keeping-point ;. the entry is gone: the line number is kept
        (erase-buffer)
        (magit-insert-section (root) (insert "one\ntwo\nthree\nfour\n")))
      (should (looking-at-p "four")))))

(ert-deftest me-panel-header-and-tabs ()
  "The header shows a percent sign as itself; the tabs name the defined panels."
  (with-temp-buffer
    (me/panel-header (propertize "Panel" 'face 'bold) nil "  50% done")
    (should (equal (substring-no-properties header-line-format) " Panel  50%% done")) ;. `format-mode-line' is empty in batch
    (should (eq (get-text-property 1 'face header-line-format) 'bold)))
  (let ((me/panel-list '(("One" ignore "*one*") ("Gone" me-panel-tests-no-such-command "*gone*")
                         ("Two" always "*two*"))))
    (with-current-buffer (get-buffer-create "*two*")
      (unwind-protect
          (should (equal (mapcar (lambda (tab) (cons (alist-get 'name tab) (alist-get 'selected tab)))
                                 (me/panel--tabs))
                         '(("One" . nil) ("Two" . t))))
        (kill-buffer)))))

(ert-deftest me-panel-icon-and-badge ()
  "No icon without a graphic display; a badge keeps its text and is not a column."
  (should (equal (me/panel-icon ?\U000f06a9) "")) ;. batch: no font to draw it
  (let ((badge (me/panel-badge "you" 'warning)))
    (should (equal (substring-no-properties badge) "you"))
    (should (equal (substring-no-properties (get-text-property 0 'display badge)) " you ")))
  (with-temp-buffer
    (magit-section-mode)
    (let ((inhibit-read-only t))
      (magit-insert-section (root)
        (magit-insert-section (row "r")
          (insert "  1.2   " (me/panel-badge "you" 'warning) " Check"
                  (propertize " " 'display '(space :align-to 30)) "tail\n"))))
    (should (equal (me/panel--label (car (oref magit-root-section children))) "1.2 you Check"))))

(ert-deftest me-panel-next-goes-round ()
  "The next panel follows the current buffer's and wraps; the prefix goes back."
  (let (opened)
    (cl-letf (((symbol-function 'me-panel-tests-one) (lambda () (push 'one opened)))
              ((symbol-function 'me-panel-tests-two) (lambda () (push 'two opened))))
      (let ((me/panel-list '(("One" me-panel-tests-one "*one*") ("Two" me-panel-tests-two "*two*"))))
        (with-temp-buffer ;. not a panel: the first one
          (me/panel-next))
        (with-current-buffer (get-buffer-create "*one*")
          (unwind-protect
              (progn (me/panel-next) (me/panel-next t))
            (kill-buffer)))
        (with-current-buffer (get-buffer-create "*two*")
          (unwind-protect
              (me/panel-next)
            (kill-buffer)))
        (should (equal (reverse opened) '(one two two one)))))))

(ert-deftest me-panel-follows-the-font ()
  "Columns count the buffer's font, a map is scaled, a new scale redraws."
  (should (equal (get-text-property 0 'display (me/panel-align 48))
                 '(space :align-to (48 . width))))
  (with-temp-buffer
    (should (= (me/panel-columns) 120)) ;. no window
    (cl-letf (((symbol-function 'image-type-available-p) #'ignore))
      (should (equal (me/panel-image (svg-create 20 10)) ""))) ;. an Emacs without SVG support, as the one of the CI
    (cl-letf (((symbol-function 'me/panel-scale) (lambda () 2.0))
              ((symbol-function 'image-type-available-p) #'always)
              ((symbol-function 'svg-image) (lambda (_svg &rest props) (cons 'image props))))
      (let ((image (get-text-property
                    0 'display
                    (me/panel-image (svg-create 20 10)
                                    '(((rect . ((1 . 2) . (3 . 4))) "a" (help-echo "a")))))))
        (should (equal (plist-get (cdr image) :scale) 2.0))
        (should-not (plist-get (cdr image) :map)))) ;. batch: no window system, no map
    (should (equal (me/panel--scale-map '(((rect . ((1 . 2) . (3 . 4))) "a" (help-echo "a"))) 2.0)
                   '(((rect . ((2 . 4) . (6 . 8))) "a" (help-echo "a")))))
    (let ((drawn 0))
      (setq me/panel-redraw-function (lambda () (setq drawn (1+ drawn))))
      (me/panel-mode 1)
      (run-hooks 'text-scale-mode-hook)
      (run-hooks 'text-scale-mode-hook) ;. two steps of the wheel, one redraw
      (should (timerp me/panel--redraw-timer))
      (should (= (length (seq-filter (lambda (timer)
                                       (eq (timer--function timer) #'me/panel--redraw))
                                     timer-idle-list))
                 1))
      (timer-event-handler me/panel--redraw-timer)
      (should (= drawn 1)))))

(ert-deftest me-panel-redraws-when-it-no-longer-fits ()
  "A panel is drawn again for another width or theme, not for the same width."
  (with-temp-buffer
    (setq me/panel-redraw-function #'ignore)
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (me/panel-header "x") ;. a drawing notes the width and the scale it was made for
      (me/panel--refit (selected-window))
      (should-not me/panel--redraw-timer)
      (setq me/panel--drawn '(10 . 1.0)) ;. as if the window had been narrower
      (me/panel--refit (selected-window))
      (should (timerp me/panel--redraw-timer))
      (cancel-timer me/panel--redraw-timer)
      (setq me/panel--redraw-timer nil)
      (me/panel--theme-changed)
      (should (timerp me/panel--redraw-timer))
      (cancel-timer me/panel--redraw-timer))
    (let ((me/panel-redraw-function nil)
          (me/panel--redraw-timer nil))
      (me/panel--theme-changed) ;. a buffer without a redraw function is left alone
      (should-not me/panel--redraw-timer))))

(defun me-panel-tests--scopes (text &optional fallback)
  "Return (TITLE . SCOPE) of each heading of the Org TEXT, with FALLBACK."
  (with-temp-buffer
    (insert text)
    (let ((org-inhibit-startup t))
      (delay-mode-hooks (org-mode)))
    (org-map-entries (lambda () (cons (org-get-heading t t t t)
                                      (me/panel-scope-of-heading fallback))))))

(ert-deftest me-panel-scope-of-heading ()
  "The scope is the inherited TASK_PROFILE, else the fallback, else the default."
  (let ((file (concat "#+PROPERTY: TASK_PROFILE acme\n* A\n"
                      "* B\n:PROPERTIES:\n:TASK_PROFILE: globex\n:END:\n** C\n* D\n")))
    (should (equal (me-panel-tests--scopes file)
                   '(("A" . "acme") ("B" . "globex")
                     ("C" . "globex") ("D" . "acme"))))
    (should (equal (me-panel-tests--scopes file "other") (me-panel-tests--scopes file))))
  (should (equal (me-panel-tests--scopes "* E\n") '(("E" . "pessoal"))))
  (should (equal (me-panel-tests--scopes "* E\n" "acme")
                 '(("E" . "acme")))))

(ert-deftest me-panel-scope-of-path-and-active ()
  "The longest path prefix wins; only the active scope is shown."
  (let ((me/panel-scope-paths '(("~/repos/" . "outer") ("~/repos/acme" . "acme"))))
    (should (equal (me/panel-scope-of-path "~/repos/acme/web-app") "acme"))
    (should (equal (me/panel-scope-of-path (expand-file-name "~/repos/acme")) "acme"))
    (should (equal (me/panel-scope-of-path "~/repos/acmex") "outer"))
    (should-not (me/panel-scope-of-path "~/.emacs.d"))
    (should-not (me/panel-scope-of-path nil)))
  (let ((me/panel-scope nil))
    (should (me/panel-scope-p "pessoal")))
  (let ((me/panel-scope "globex"))
    (should (me/panel-scope-p "globex"))
    (should-not (me/panel-scope-p "pessoal"))))

(ert-deftest me-panel-scope-candidates ()
  "The picker offers the file and heading profiles, the rules and the default."
  (let* ((directory (make-temp-file "me-panel" t))
         (work (expand-file-name "work.org" directory))
         (inbox (expand-file-name "inbox.org" directory)))
    (unwind-protect
        (progn
          (with-temp-file work
            (insert "#+PROPERTY: TASK_PROFILE acme\n* TODO One\n"))
          (with-temp-file inbox
            (insert "* TODO Two\n:PROPERTIES:\n:TASK_PROFILE: globex\n:END:\n"))
          (let ((org-agenda-files (list work inbox))
                (me/panel-scope-paths '(("~/repos/initech/" . "initech")))
                (me/panel-scope-change-patterns nil))
            (should (equal (me/panel-scopes)
                           '("acme" "globex" "initech" "pessoal")))))
      (delete-directory directory t))))

(ert-deftest me-panel-scope-set-redraws-and-names-it ()
  "S sets the scope, draws the open panel again and the header names it."
  (let ((me/panel-list '(("One" ignore "*me-panel-scope*")))
        (me/panel-scope nil)
        (answer "globex")
        (drawn 0))
    (should (eq (keymap-lookup me/panel-mode-map "S") 'me/panel-scope-set))
    (with-current-buffer (get-buffer-create "*me-panel-scope*")
      (unwind-protect
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) answer))
                    ((symbol-function 'me/panel-scopes) #'ignore))
            (setq me/panel-redraw-function (lambda () (setq drawn (1+ drawn))))
            (me/panel-scope-set)
            (should (equal me/panel-scope "globex"))
            (should (= drawn 1))
            (me/panel-header "Panel")
            (should (string-search "scope: globex" header-line-format))
            (setq answer "")
            (me/panel-scope-set)
            (should-not me/panel-scope)
            (me/panel-header "Panel")
            (should-not (string-search "scope:" header-line-format)))
        (kill-buffer)))))

(provide 'me-panel-tests)
;;; me-panel-tests.el ends here
