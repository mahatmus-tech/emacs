;;; me-panel-tests.el --- Tests for me-panel -*- lexical-binding: t -*-

;;; Commentary:

;; Run with `make test' in this directory.

;;; Code:

(require 'ert)
(require 'me-panel)
(require 'transient)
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
    (should (equal (substring-no-properties header-line-format) " Panel   ? teclas  50%% done")) ;. `format-mode-line' is empty in batch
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

(ert-deftest me-panel-next-goes-round-the-six-panels ()
  "V v from each panel opens the next one, the last one the first."
  (let (opened)
    (cl-letf* ((commands (mapcar (lambda (panel) (nth 1 panel)) me/panel-list))
               ((symbol-function 'me/day) (lambda () (push "Day" opened)))
               ((symbol-function 'me/decide) (lambda () (push "Zerar" opened)))
               ((symbol-function 'me/dashboard) (lambda () (push "Dashboard" opened)))
               ((symbol-function 'me/board) (lambda () (push "Board" opened)))
               ((symbol-function 'me/spec-cockpit) (lambda () (push "Cockpit" opened)))
               ((symbol-function 'me/daily) (lambda () (push "Daily" opened))))
      (should (= (length commands) 6))
      (dolist (panel me/panel-list)
        (let ((made (not (get-buffer (nth 2 panel)))))
          (with-current-buffer (get-buffer-create (nth 2 panel))
            (unwind-protect (me/panel-next)
              (when made (kill-buffer)))))))
    (should (equal (reverse opened) '("Zerar" "Dashboard" "Board" "Cockpit" "Daily" "Day")))))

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
            (should (string-search "Panel   escopo: globex   ? teclas" header-line-format))
            (setq answer "")
            (me/panel-scope-set)
            (should-not me/panel-scope)
            (me/panel-header "Panel")
            (should-not (string-search "escopo:" header-line-format)))
        (kill-buffer)))))

;;; Open

(defmacro me-panel-tests--with-views (&rest body)
  "Run BODY with one window showing the panel buffer and an item to open.
The visit function of the panel shows the buffer `item' with
`pop-to-buffer', as the panels do."
  (declare (indent 0))
  `(let ((panel (generate-new-buffer "*me-panel-views*"))
         (item (generate-new-buffer "*me-panel-item*")))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (switch-to-buffer panel)
           (setq me/panel-visit-function (lambda () (pop-to-buffer item)))
           ,@body)
       (kill-buffer panel)
       (kill-buffer item))))

(defun me-panel-tests--shown ()
  "Return the buffers of the windows, the selected one first."
  (mapcar #'window-buffer (window-list nil 'no-minibuffer)))

(ert-deftest me-panel-visit-opens-in-this-window ()
  "RET shows the item in the panel's window: one window stays one."
  (me-panel-tests--with-views
    (me/panel-visit)
    (should (equal (me-panel-tests--shown) (list item)))
    (should (eq (current-buffer) item))))

(ert-deftest me-panel-visit-other-selects-another-window ()
  "O shows the item beside the panel and selects it."
  (me-panel-tests--with-views
    (me/panel-visit-other)
    (should (equal (me-panel-tests--shown) (list item panel)))
    (should (eq (window-buffer (selected-window)) item))))

(ert-deftest me-panel-preview-stays-in-the-panel ()
  "SPC shows the item and keeps the panel selected; the window is reused."
  (me-panel-tests--with-views
    (let ((window (selected-window)))
      (me/panel-preview)
      (should (eq (selected-window) window))
      (should (equal (me-panel-tests--shown) (list panel item)))
      (me/panel-preview)
      (should (eq (selected-window) window))
      (should (equal (me-panel-tests--shown) (list panel item))))))

(ert-deftest me-panel-visit-shows-a-shown-buffer-there ()
  "An item already in a window is shown in that window."
  (me-panel-tests--with-views
    (let ((other (split-window)))
      (set-window-buffer other item)
      (me/panel-visit)
      (should (eq (selected-window) other))
      (should (= (length (window-list)) 2)))))

(ert-deftest me-panel-visit-without-a-function-says-so ()
  "A panel with nothing to open says so and changes no window."
  (me-panel-tests--with-views
    (setq me/panel-visit-function nil)
    (dolist (command '(me/panel-visit me/panel-visit-other me/panel-preview))
      (should (equal (should-error (funcall command) :type 'user-error)
                     '(user-error "Nada para abrir aqui"))))
    (should (equal (me-panel-tests--shown) (list panel)))))

(ert-deftest me-panel-the-key-chooses-the-window ()
  "A display call that forbids the same window still obeys RET."
  (me-panel-tests--with-views
    (setq me/panel-visit-function ;. what `me/spec--show' does: it returns the window and selects nothing
          (lambda () (display-buffer item '(nil (inhibit-same-window . t)))))
    (me/panel-visit)
    (should (equal (me-panel-tests--shown) (list item)))
    (switch-to-buffer panel)
    (me/panel-visit-other)
    (should (eq (window-buffer (selected-window)) item))
    (should (equal (me-panel-tests--shown) (list item panel)))))

(ert-deftest me-panel-visit-never-opens-a-frame ()
  "With only dedicated side windows beside it, `o' takes the panel's window."
  (me-panel-tests--with-views
    (let ((chat (generate-new-buffer "*me-panel-chat*")))
      (unwind-protect
          (let ((side (display-buffer-in-side-window chat '((side . right))))
                (split-height-threshold nil)
                (split-width-threshold nil))
            (set-window-dedicated-p side t)
            (cl-letf (((symbol-function 'display-buffer-pop-up-window) #'ignore) ;. a frame too small to split
                      ((symbol-function 'make-frame) (lambda (&rest _) (error "A new frame"))))
              (let ((pop-up-frames t))
                (me/panel-visit-other))
              (should (equal (me-panel-tests--shown) (list item chat)))))
        (let ((window (get-buffer-window chat)))
          (when window (delete-window window)))
        (kill-buffer chat)))))

;;; The grammar

(defconst me-panel-tests--keys
  '(("n" . me/panel-next-item) ("p" . me/panel-previous-item) ("j" . me/panel-jump)
    ("RET" . me/panel-visit) ("o" . me/panel-visit-other) ("SPC" . me/panel-preview)
    ("v v" . me/panel-next) ("/" . me/panel-filter) ("c" . me/panel-clear)
    ("S" . me/panel-scope-set) ("y" . me/panel-accept) ("e" . me/panel-answer)
    ("m" . me/panel-mark) ("U" . me/panel-unmark-all) ("x" . me/panel-verbs)
    ("g" . me/panel-refresh) ("q" . quit-window)
    ("t" . me/panel-task-state) ("s" . me/panel-task-schedule) ("d" . me/panel-task-deadline)
    ("," . me/panel-task-priority) ("z" . me/panel-task-note) ("w" . me/panel-task-refile)
    ("i" . me/panel-task-clock) ("+" . me/panel-capture) ("u" . me/panel-undo))
  "The shared keys and their commands.")

(defconst me-panel-tests--free '("h" "a" "D")
  "Keys with no function.")

(ert-deftest me-panel-keys-in-every-kind-of-buffer ()
  "The shared keys and the free ones win over the maps a panel inherits."
  (dolist (mode '(magit-section-mode org-mode special-mode))
    (with-temp-buffer
      (let ((org-inhibit-startup t))
        (funcall mode))
      (setq buffer-read-only t)
      (me/panel-mode 1)
      (pcase-dolist (`(,key . ,command) me-panel-tests--keys)
        (should (equal (list mode key (key-binding (kbd key))) (list mode key command))))
      (dolist (key me-panel-tests--free)
        (should (equal (list mode key (key-binding (kbd key)))
                       (list mode key 'me/panel-free-key)))))))

(defun me-panel-tests--says (command)
  "Return the message of the `user-error' that COMMAND signals."
  (cadr (should-error (funcall command) :type 'user-error)))

(ert-deftest me-panel-without-a-function-each-key-says-why ()
  "A panel that declares nothing answers every shared key."
  (with-temp-buffer
    (pcase-dolist (`(,command . ,text)
                   '((me/panel-visit . "Nada para abrir aqui")
                     (me/panel-filter . "Este painel não tem filtros próprios; S muda o escopo")
                     (me/panel-clear . "Este painel não tem filtros próprios; S muda o escopo")
                     (me/panel-verbs . "Este painel não tem comandos próprios")
                     (me/panel-accept . "Nada para decidir neste painel")
                     (me/panel-answer . "Nada para decidir neste painel")
                     (me/panel-mark . "Este painel não tem marcas")
                     (me/panel-unmark-all . "Este painel não tem marcas")
                     (me/panel-refresh . "Nada para reler aqui")))
      (should (equal (me-panel-tests--says command) text)))))

(ert-deftest me-panel-commands-call-what-the-panel-declares ()
  "Each generic command calls the function of the panel."
  (with-temp-buffer
    (let (called)
      (cl-flet ((note (name) (lambda () (interactive) (push name called))))
        (setq me/panel-move-function (lambda (step) (push step called))
              me/panel-jump-function (note 'jump)
              me/panel-redraw-function (note 'redraw)
              me/panel-filter-menu (note 'filter)
              me/panel-clear-function (note 'clear)
              me/panel-verb-menu (note 'verbs)
              me/panel-decide-functions (list :accept (note 'accept) :answer (note 'answer)
                                              :mark (note 'mark) :unmark (note 'unmark)))
        (mapc #'funcall '(me/panel-next-item me/panel-previous-item me/panel-jump
                          me/panel-refresh me/panel-filter me/panel-clear me/panel-verbs
                          me/panel-accept me/panel-answer me/panel-mark me/panel-unmark-all))
        (setq me/panel-refresh-function (note 'refresh))
        (me/panel-refresh)
        (should (equal (reverse called)
                       '(1 -1 jump redraw filter clear verbs accept answer mark unmark
                           refresh)))))))

(ert-deftest me-panel-items-are-sections-by-default ()
  "Without a move function, n and p go from section to section."
  (me-panel-tests--with-panel
    (me/panel-next-item)
    (should (looking-at-p "  a1"))
    (me/panel-previous-item)
    (should (looking-at-p "Alpha"))))

(ert-deftest me-panel-go-map-comes-from-the-list ()
  "V and a letter opens that panel; a panel without a command has no key."
  (let (opened)
    (cl-letf (((symbol-function 'me-panel-tests-one) (lambda () (push 'one opened))))
      (let* ((me/panel-list '(("Uno" me-panel-tests-one "*one*" nil "1")
                              ("Gone" me-panel-tests-no-such-command "*gone*" nil "2")))
             (map (me/panel--make-go-map)))
        (should (eq (keymap-lookup map "v") 'me/panel-next))
        (should-not (keymap-lookup map "2"))
        (should (eq (keymap-lookup map "1") 'me/panel-go-uno))
        (funcall (keymap-lookup map "1"))
        (should (equal opened '(one))))))
  (should (equal (mapcar (lambda (panel) (cons (car panel) (nth 4 panel))) me/panel-list)
                 '(("Day" . "h") ("Zerar" . "z") ("Dashboard" . "d") ("Board" . "b")
                   ("Cockpit" . "o") ("Daily" . "y"))))
  (should (eq (keymap-lookup me/panel-mode-map "v") me/panel-go-map)))

(transient-define-prefix me-panel-tests-verbs () "Verbs." [["A" ("d" "diff" ignore)]])
(transient-define-prefix me-panel-tests-filters () "Filters." [["F" ("k" "estado" ignore)]])

(ert-deftest me-panel-free-key-says-where-it-went ()
  "A free key names its place in the x or / menu of the panel, else `?'."
  (with-temp-buffer
    (setq me/panel-verb-menu 'me-panel-tests-verbs
          me/panel-filter-menu 'me-panel-tests-filters)
    (pcase-dolist (`(,key . ,text)
                   '((?d . "d: agora é x d, diff")
                     (?k . "k: agora é / k, estado")
                     (?z . "z não tem função aqui; ? mostra as teclas")))
      (let ((last-command-event key))
        (should (equal (me-panel-tests--says #'me/panel-free-key) text))))))

(ert-deftest me-panel-menu-has-every-shared-key ()
  "Every key of `me/panel-mode-map' is in the menu ? opens."
  (should (eq (keymap-lookup me/panel-mode-map "?") 'me/panel-menu))
  (let ((keys (list "v v")))
    (map-keymap
     (lambda (event binding)
       (unless (or (eq event 'remap) (keymapp binding)
                   (memq binding '(me/panel-menu quit-window me/panel-free-key))) ;. q closes the menu itself
         (push (key-description (vector event)) keys)))
     me/panel-mode-map)
    (dolist (panel me/panel-list)
      (push (concat "v " (nth 4 panel)) keys))
    (should (member "RET" keys))
    (dolist (key keys)
      (should (equal (list key (and (transient-get-suffix 'me/panel-menu key) t))
                     (list key t))))))

;;; Number typed before a menu

(defvar me-panel-tests--number nil "The number the row of the invented menu got.")

(defun me-panel-tests--take-number (number)
  "Keep NUMBER, the raw prefix argument."
  (interactive "P")
  (setq me-panel-tests--number number))

(transient-define-prefix me-panel-tests--number-menu ()
  "An invented menu."
  [["Menu" ("s" "número" me-panel-tests--take-number)]])

(ert-deftest me-panel-number-reaches-the-row-of-a-menu ()
  "A number typed before / or x is for the command picked in the menu."
  (dolist (key '("/" "x"))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (me/panel-mode 1)
        (setq me/panel-filter-menu 'me-panel-tests--number-menu
              me/panel-verb-menu 'me-panel-tests--number-menu
              me-panel-tests--number nil)
        (execute-kbd-macro (kbd (concat "C-u 7 " key " s")))
        (should (equal me-panel-tests--number 7))
        (execute-kbd-macro (kbd (concat key " s")))
        (should-not me-panel-tests--number)))))

;;; The task keys

(ert-deftest me-panel-without-a-task-names-the-row-of-the-menu ()
  (require 'me-panel-task)
  (with-temp-buffer
    (setq me/panel-verb-menu 'me-panel-tests-verbs)
    (pcase-dolist (`(,key ,command ,text)
                   '((?d me/panel-task-deadline "Não há task do Org aqui; d: agora é x d, diff")
                     (?t me/panel-task-state "Não há task do Org aqui")))
      (let ((last-command-event key))
        (should (equal (me-panel-tests--says command) text))))))

(ert-deftest me-panel-loads-without-org ()
  "A panel opens without paying for Org."
  (with-temp-buffer
    (should (zerop (apply #'call-process (expand-file-name invocation-name invocation-directory)
                          nil t nil
                          (append '("-Q" "--batch")
                                  (mapcan (lambda (dir) (list "-L" dir)) (copy-sequence load-path))
                                  '("-l" "me-panel" "--eval" "(princ (featurep 'org))")))))
    (should (string-suffix-p "nil" (buffer-string)))))

(ert-deftest me-panel-universal-argument-reaches-a-task-key-through-the-menu ()
  (require 'me-panel-task)
  (dolist (keys '("C-u s" "C-u ? s" "? C-u s"))
    (let (got)
      (cl-letf (((symbol-function 'me/panel-task-schedule)
                 (lambda (arg) (interactive "P") (setq got arg))))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (me/panel-mode 1)
            (execute-kbd-macro (kbd keys))
            (should (equal (list keys got) (list keys '(4))))))))))

(provide 'me-panel-tests)
;;; me-panel-tests.el ends here
