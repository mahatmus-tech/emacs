;;; custom.el --- Mahatmus Emacs Configuration -*- lexical-binding: t; init-panel: t -*-
;;; Declarations
;; This file loads before straight bootstraps, so none of these packages
;; exist yet; the declarations only tell the byte-compiler they will.
(eval-when-compile (require 'cl-lib)) ;. cl-loop below must expand at compile time
(defvar appt-timer)
(defvar auth-sources)
(defvar dirvish-side-auto-expand)
(defvar font-lock-beg)
(defvar org-agenda-window-setup) ;. let-bound in me/open-agenda-workspace: undeclared, lexical-binding would make it a local
(defvar org-ellipsis)
(defvar org-fold-core-style)
(defvar org-gcal-client-id)
(defvar org-gcal-client-secret)
(defvar org-indent--heading-line-prefixes)
(defvar org-indent--text-line-prefixes)
(defvar org-link-bracket-re)
(defvar org-map-continue-from)
(defvar org-modern-list)
(defvar org-property-drawer-re)
(defvar org-table-wrap--overlays)
(defvar org-table-wrap-min-column-width)
(defvar org-table-wrap-padding)
(declare-function auth-info-password "auth-source")
(declare-function auth-source-search "auth-source")
(declare-function calfw-org--schedule-period-to-calendar "calfw-org")
(declare-function calfw-org--tp "calfw-org")
(declare-function calfw-org-onclick "calfw-org")
(declare-function calfw-org-open-agenda-day "calfw-org")
(declare-function claude-code-ide--get-buffer-name "claude-code-ide")
(declare-function claude-code-ide--get-working-directory "claude-code-ide")
(declare-function claude-code-ide-mcp-server-ensure-server "claude-code-ide-mcp-server")
(declare-function claude-code-ide-mcp-server-register-session "claude-code-ide-mcp-server")
(declare-function claude-code-ide-mcp-server-unregister-session "claude-code-ide-mcp-server")
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp")
(declare-function claude-code-ide-mcp-session-port "claude-code-ide-mcp")
(declare-function color-name-to-rgb "color")
(declare-function color-rgb-to-hex "color")
(declare-function dired-find-file "dired")
(declare-function dired-get-filename "dired")
(declare-function dired-goto-file "dired")
(declare-function dired-mouse-find-file-other-window "dired")
(declare-function dirvish--redisplay "dirvish")
(declare-function dirvish-curr "dirvish")
(declare-function dirvish-prop "dirvish")
(declare-function dirvish-side "dirvish-side")
(declare-function dirvish-side--session-visible-p "dirvish-side")
(declare-function dirvish-subtree-expand-to "dirvish-subtree")
(declare-function dirvish-subtree-toggle "dirvish-subtree")
(declare-function forge-current-topic "forge")
(declare-function forge-get-repository "forge")
(declare-function forge-pullreq-p "forge")
(declare-function json-encode "json")
(declare-function magit-status-setup-buffer "magit-status")
(declare-function make-calfw-event "calfw")
(declare-function make-calfw-source "calfw")
(declare-function appt-activate "appt")
(declare-function notifications-notify "notifications")
(declare-function omarchy--lookup-theme "omarchy")
(declare-function org-add-props "org-macs")
(declare-function org-agenda-files "org")
(declare-function org-agenda-to-appt "org-agenda")
(declare-function org-archive-subtree "org-archive")
(declare-function org-at-item-p "org-list")
(declare-function org-capture-get "org-capture")
(declare-function org-collect-keywords "org")
(declare-function org-current-level "org")
(declare-function org-export-derived-backend-p "ox")
(declare-function org-fold-core-folding-spec-p "org-fold-core")
(declare-function org-fold-core-set-folding-spec-property "org-fold-core")
(declare-function org-in-item-p "org-list")
(declare-function org-indent-indent-buffer "org-indent")
(declare-function org-link-open-from-string "ol")
(declare-function org-link-preview-refresh "ol")
(declare-function org-map-entries "org")
(declare-function org-table-wrap--window-size-changed "org-table-wrap")
(declare-function server-running-p "server")
(declare-function tabspaces--buffer-list "tabspaces")
(declare-function tabspaces--list-tabspaces "tabspaces")
(declare-function tabspaces--local-buffer-p "tabspaces")
(declare-function tabspaces-reset-buffer-list "tabspaces")
(declare-function tabspaces-switch-or-create-workspace "tabspaces")
(declare-function xml-escape-string "xml")

;;; Outline
(defun me/outline-copy-visible (beg end) ;> copy helper — folding, faces and notes come from init-panel (init.el)
  "Copy only visible text in region, skipping folded outline sections."
  (interactive "r")
  (let ((result ""))
    (while (< beg end)
      (when (get-char-property beg 'invisible)
        (setq beg (next-single-char-property-change beg 'invisible nil end)))
      (let ((next (next-single-char-property-change beg 'invisible nil end)))
        (setq result (concat result (buffer-substring beg next)))
        (setq beg next)))
    (kill-new result)
    (message "Visible region copied (%d chars)" (length result))))
;;; Utils
(defun me/keyboard-quit-dwim () ;> smart C-g: closes minibuffer even when unfocused
  "Quit like `keyboard-quit', but also abort an unfocused minibuffer.
With an active region or no minibuffer, behave exactly like C-g; in a
*Completions* window close it; otherwise abort the pending minibuffer."
  (interactive)
  (cond
   ((region-active-p)                      (keyboard-quit))
   ((derived-mode-p 'completion-list-mode) (delete-completion-window))
   ((> (minibuffer-depth) 0)               (abort-recursive-edit))
   (t                                      (keyboard-quit))))

(defun me/flymake-elisp-setup () ;> flymake for elisp: no checkdoc, full load-path
  "Tune Flymake's Emacs Lisp backends: drop checkdoc, inherit `load-path'."
  (remove-hook 'flymake-diagnostic-functions #'elisp-flymake-checkdoc t)
  (setq-local elisp-flymake-byte-compile-load-path (cons "./" load-path)))

(defun me/open-config () ;> shortcut to init.el
  "Open init.el in the current window."
  (interactive)
  (find-file (expand-file-name "init.el" user-emacs-directory)))

(defun me/copy-file-path () ;> full path of the file (or Dired entry) at point onto the kill ring and clipboard
  "Copy the absolute path of the current file to the kill ring.
In a Dired or Dirvish buffer copy the entry at point, or the directory when
point is not on an entry.  Signal a `user-error' in a buffer with no file."
  (interactive)
  (let ((path (or buffer-file-name
                  (and (derived-mode-p 'dired-mode)
                       (or (dired-get-filename nil t) default-directory)))))
    (unless path (user-error "Buffer has no file"))
    (kill-new path)
    (message "Copied: %s" path)))

(defun me/save-frame-colors (&rest _) ;> persist theme colors for next startup
  "Write current theme's frame params to frame-colors.el."
  (when (display-graphic-p) ;> skip in batch/TTY — font param would be "tty"
    (let ((bg     (face-background 'default    nil t))
          (fg     (face-foreground 'default    nil t))
          (cursor (face-background 'cursor     nil t))
          (border (face-background 'border     nil t))
          (mouse  (frame-parameter nil 'mouse-color))
          (font   (frame-parameter nil 'font))
          (alpha  (frame-parameter nil 'alpha-background))
          (file   (expand-file-name "frame-colors.el" user-emacs-directory)))
      (when (and bg fg
                 (not (string-prefix-p "unspecified" bg)) ;> skip terminal pseudo-colors
                 (not (string-prefix-p "unspecified" fg)))
        (with-temp-file file
          (insert ";; -*- lexical-binding: t; -*-\n") ;. [fix]: Emacs 31 warns on `load' without this cookie
          (insert (format "(add-to-list 'default-frame-alist '(background-color . %S))\n" bg))
          (insert (format "(add-to-list 'default-frame-alist '(foreground-color . %S))\n" fg))
          (when cursor (insert (format "(add-to-list 'default-frame-alist '(cursor-color     . %S))\n" cursor)))
          (when border (insert (format "(add-to-list 'default-frame-alist '(border-color     . %S))\n" border)))
          (when mouse  (insert (format "(add-to-list 'default-frame-alist '(mouse-color      . %S))\n" mouse)))
          (when font   (insert (format "(add-to-list 'default-frame-alist '(font             . %S))\n" font)))
          (when alpha  (insert (format "(add-to-list 'default-frame-alist '(alpha-background . %S))\n" alpha))))))))

(advice-add 'load-theme :after #'me/save-frame-colors) ;> pre render last theme to avoid flash

(defun me/omarchy-read-colors (file) ;> flat `key = "#hex"` lines of an Omarchy colors.toml -> alist of strings
  "Return an alist of (KEY . VALUE) strings read from the palette FILE.
`colors.toml' is flat and string-only, so a line scan is enough."
  (with-temp-buffer
    (insert-file-contents file)
    (let (alist)
      (while (re-search-forward "^[ \t]*\\([a-z_]+\\)[ \t]*=[ \t]*\"\\([^\"]*\\)\"" nil t)
        (push (cons (match-string 1) (match-string 2)) alist))
      (nreverse alist))))

(defun me/omarchy--luminance (color) ;. cheap perceived brightness, 0..1; nil when COLOR is not parseable
  (when-let* ((rgb (color-name-to-rgb color)))
    (+ (* 0.299 (nth 0 rgb)) (* 0.587 (nth 1 rgb)) (* 0.114 (nth 2 rgb)))))

(defun me/omarchy-palette-overrides (colors) ;> colors.toml alist -> Modus palette overrides, same slot mapping Omarchy renders in Neovim
  "Return a Modus palette-overrides list built from COLORS.
COLORS is the alist from `me/omarchy-read-colors'.
Mapping mirrors the bundled omarchy.el Omarchy-4 themes (aether slots).  A
key missing from COLORS falls back along its chain; a slot with no value
at all is left to the Modus base."
  (let* ((light (equal (cdr (assoc "mode" colors)) "light"))
         (get (lambda (&rest keys) (seq-some (lambda (k) (cdr (assoc k colors))) keys)))
         (bg    (funcall get "background"))
         (fg    (funcall get "foreground"))
         (dbg   (funcall get "dark_background" "background"))
         (ddbg  (funcall get "darker_background" "dark_background" "background"))
         (lbg   (funcall get "lighter_background" "background"))
         (sel   (funcall get "selection"))
         (muted (funcall get "muted" "dark_foreground"))
         (accent (funcall get "accent" "blue"))
         ;; [fix]: some palettes (aether) use a foreground-like `selection'; as a region
         ;; background it makes text unreadable, so only trust it when it is nearer bg than fg
         (region (let ((ls (and sel (me/omarchy--luminance sel)))
                       (lb (and bg (me/omarchy--luminance bg)))
                       (lf (and fg (me/omarchy--luminance fg))))
                   (if (and ls lb lf (< (abs (- ls lb)) (abs (- ls lf)))) sel lbg)))
         (heading (list accent
                        (funcall get "red") (funcall get "yellow") (funcall get "yellow")
                        (funcall get "green") (funcall get "blue") (funcall get "magenta")
                        (funcall get "red") (funcall get "yellow")))
         (table
          `((,bg bg-main)
            (,dbg bg-dim bg-mode-line-inactive bg-line-number-inactive)
            (,ddbg bg-inactive)
            (,lbg bg-active border bg-hl-line bg-paren-match bg-search-lazy bg-hover
                  bg-completion bg-mode-line-active border-mode-line-active)
            (,region bg-region)
            (,fg fg-main fg-region fg-mode-line-active variable variable-use identifier
                 operator fg-line-number-active)
            (,muted fg-dim comment fg-mode-line-inactive punctuation fg-line-number-inactive)
            (,(if light (funcall get "dark_foreground") (funcall get "light_foreground")) fg-alt)
            (,(funcall get "bright_foreground" "foreground") cursor)
            (,(funcall get "bright_magenta" "magenta") keyword)
            (,(funcall get "blue") fnname fnname-call name fg-link info modeline-info)
            (,(funcall get "yellow") type warning modeline-warning bg-search-current)
            (,(funcall get "bright_yellow" "yellow") constant)
            (,(funcall get "orange" "yellow") number)
            (,(funcall get "green") string docstring)
            (,(funcall get "bright_cyan" "cyan") property)
            (,(funcall get "cyan") builtin preprocessor)
            (,(funcall get "bright_red" "red") err modeline-err)
            (,(funcall get "magenta") fg-prompt)))
         result)
    (dolist (row table)
      (when (car row)
        (dolist (slot (cdr row)) (push (list slot (car row)) result))))
    (let ((i 0))
      (dolist (h heading)
        (when h (push (list (intern (format "fg-heading-%d" i)) h) result))
        (setq i (1+ i))))
    (nreverse result)))

(defun me/omarchy-derive-theme (file) ;> load the stock Modus theme (by `mode') recolored from the Omarchy palette FILE
  "Derive and enable a theme from the Omarchy `colors.toml' FILE.
Uses the per-theme Modus overrides, never the common ones: those leak
into every bundled omarchy.el theme.  Any failure messages the reason and
enables `omarchy-default-theme' instead, after clearing the Modus palette
overrides an earlier derive left behind."
  (condition-case err
      (let ((colors (me/omarchy-read-colors file)))
        (unless (and (assoc "background" colors) (assoc "foreground" colors))
          (error "no background/foreground in palette"))
        (let* ((light (equal (cdr (assoc "mode" colors)) "light"))
               (base (if light 'modus-operandi 'modus-vivendi)))
          (set (intern (format "%s-palette-overrides" base))
               (me/omarchy-palette-overrides colors))
          (mapc #'disable-theme custom-enabled-themes)
          (load-theme base :no-confirm)
          (message "Theme set to %s derived from %s" base file)))
    (error
     (message "omarchy: cannot derive theme from %s: %s" file (error-message-string err))
     (dolist (base '(modus-operandi modus-vivendi)) ;. a stale derive must not tint the stock fallback
       (set (intern (format "%s-palette-overrides" base)) nil))
     (when (bound-and-true-p omarchy-default-theme)
       (mapc #'disable-theme custom-enabled-themes)
       (load-theme omarchy-default-theme :no-confirm)))))

(defun me/omarchy-user-theme-entries (&optional dir) ;> (slug . thunk) for each theme in DIR with a colors.toml, ready for `omarchy-theme-map'
  "Return `omarchy-theme-map' entries for themes in DIR.
DIR defaults to ~/.config/omarchy/themes/.  Only directories (or symlinks
to them) holding a readable `colors.toml'."
  (let ((dir (expand-file-name (or dir "~/.config/omarchy/themes/"))))
    (when (file-directory-p dir)
      (delq nil
            (mapcar (lambda (d)
                      (let ((f (expand-file-name "colors.toml" d)))
                        (when (file-readable-p f)
                          (cons (file-name-nondirectory d)
                                (lambda () (me/omarchy-derive-theme f))))))
                    (directory-files dir t "\\`[^.]"))))))

(defun me/omarchy-system-theme-entries () ;> same as the user entries, for shipped Omarchy themes omarchy.el has no Emacs theme for (Starship, Jade Horse…)
  "Return `omarchy-theme-map' entries for system themes missing from the map.
Scans $OMARCHY_PATH/themes/; a theme `omarchy-theme-map' already knows
keeps its hand-tuned omarchy.el version."
  (seq-remove (lambda (entry) (omarchy--lookup-theme (car entry)))
              (me/omarchy-user-theme-entries
               (expand-file-name "themes/" (or (getenv "OMARCHY_PATH") "/usr/share/omarchy")))))

(defvar me/omarchy-terminal-palette-file ;> the foot.ini Omarchy renders for the active theme; its regular0-7/bright0-7 are the terminal colors
  "~/.local/state/omarchy/current/theme/foot.ini"
  "Terminal config of the active Omarchy theme, read for its ANSI palette.")

(defun me/omarchy-terminal-palette () ;> the 16 ANSI colors foot draws for the active Omarchy theme; nil if any is missing
  "Return the active Omarchy theme's 16 terminal colors as \"#RRGGBB\".
The order is foot's regular0-7 then bright0-7, the order of the
`ansi-color-*' faces.  Return nil when the file is unreadable or a color
is missing."
  (let ((file (expand-file-name me/omarchy-terminal-palette-file)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((colors
               (mapcar (lambda (key)
                         (goto-char (point-min))
                         (and (re-search-forward
                               (format "^%s[ \t]*=[ \t]*#?\\([[:xdigit:]]\\{6\\}\\)" key) nil t)
                              (concat "#" (match-string 1))))
                       (mapcan (lambda (kind)
                                 (mapcar (lambda (i) (format "%s%d" kind i)) (number-sequence 0 7)))
                               '("regular" "bright")))))
          (unless (memq nil colors) colors))))))

(defun me/omarchy-apply-ansi-palette (&rest _) ;> ANSI colors everywhere (ghostel, compilation, eshell, shell) are the Omarchy terminal's
  "Set the 16 `ansi-color-*' faces to `me/omarchy-terminal-palette'.
Every ANSI consumer inherits them, ghostel's palette faces included.
Do nothing until `ansi-color' is loaded, or when the palette cannot be
read, which leaves the theme's colors.  On `enable-theme-functions' it
runs after the theme set these faces and before ghostel's own sync
pushes them into live terminals."
  (when-let* (((featurep 'ansi-color))
              (colors (me/omarchy-terminal-palette)))
    (let ((i 0))
      (dolist (bright '("" "bright-"))
        (dolist (name '("black" "red" "green" "yellow" "blue" "magenta" "cyan" "white"))
          (let ((color (nth i colors)))
            (set-face-attribute (intern (format "ansi-color-%s%s" bright name)) nil
                                :foreground color :background color)) ;. both, as the themes set them: an ANSI background code reads the face's :background
          (setq i (1+ i)))))))

(with-eval-after-load 'ansi-color (me/omarchy-apply-ansi-palette)) ;> ansi-color loads on demand (ghostel, compile); a theme switch before that finds no faces to set

(defvar me/editor-font-families ;> preference order; the first one the display has wins
  '("GeistMono Nerd Font Mono" "GeistMono Nerd Font" "JetBrainsMono Nerd Font")
  "Editor font families, best first.
The last is what Omarchy's base font package installs.")

(defvar me/editor-font-height 130 ;> fixed size, 1/10 pt (13pt)
  "Height of the `default' face; never taken from the Omarchy desktop.")

(defvar me/editor-font-weight 'regular ;> as the terminal (foot) draws it: Light looked washed out next to foot (2026-12-04); a family without it gets its closest style
  "Weight of the `default' face; never taken from the Omarchy desktop.")

(defvar me/editor-bold-weight 'bold ;> as the terminal (foot) draws it; a theme may reset `bold', so it is re-applied on every theme load
  "Weight of the `bold' face.")

(defvar me/editor-symbol-font "CommitMono Nerd Font Mono" ;> draws the characters Geist Mono lacks, with the same 600/1000 advance, so columns stay aligned
  "Family for the characters in `me/set-editor-font' that the editor family lacks.
Optional: when it is not installed the display picks the family.")

(defun me/set-editor-font (&rest _) ;> pin the default face to the configured family/height/weight, plus bold weight, symbols and the icon check; no-op without a graphic display
  "Apply `me/editor-font-families', height, weight and bold weight.
Set them on the `default' and `bold' faces and return the family
applied, or nil.  Message when the preferred family is missing, so a
fallback is never silent.  Draw U+2713, U+21D2 and U+2261, which Geist
Mono lacks, from `me/editor-symbol-font' when it is installed.  Draw the
private-use icon glyphs (U+E000..U+F8FF and plane 15) from the editor
family, one cell wide, instead of from the `nerd-icons' family, so every
icon has the same size.  Message when that family is missing.
Ignore its arguments so it can sit on `enable-theme-functions'."
  (when (display-graphic-p)
    (let* ((available (font-family-list))
           (family (seq-find (lambda (f) (member f available)) me/editor-font-families))
           (icons (or (bound-and-true-p nerd-icons-font-family) "Symbols Nerd Font Mono"))) ;. custom.el loads before the package, so the literal is the default it ships
      (when (member me/editor-symbol-font available) ;. first: a fontset change makes Emacs re-derive the default height from the pixel size (130 reads 128), so the face set below must come after it
        (dolist (char '(?\u2713 ?\u21D2 ?\u2261)) ;. check mark, rightwards double arrow, identical to; escapes, not glyphs, so the source stays plain ASCII
          (set-fontset-font t char (font-spec :family me/editor-symbol-font)))) ;. fontset entries apply only where the face font has no glyph, so Geist keeps its own characters
      (when family
        (dolist (range '((#xe000 . #xf8ff) (#xf0000 . #xffffd))) ;. BMP private use plus plane 15, where the Material Design (nf-md-*) icons live: with only the first range they drew in Symbols at 21 px, the rest in Geist at 13 px
          (set-fontset-font t range (font-spec :family family)))) ;. icons: nerd-icons asks for Symbols Nerd Font Mono, whose icons advance 17 px against the 10 px cell (1.7 cells); this entry makes the editor family, a Nerd Font, draw them in one cell, and a family without the glyph falls through to Symbols
      (cond
       ((null family)
        (message "Editor font: none of %S installed, keeping the display default" me/editor-font-families))
       (t
        (unless (equal family (car me/editor-font-families))
          (message "Editor font: %s not installed, using %s" (car me/editor-font-families) family))
        (set-face-attribute 'default nil :family family :height me/editor-font-height :weight me/editor-font-weight)
        (set-face-attribute 'bold nil :weight me/editor-bold-weight)))
      (unless (member icons available)
        (message "Icon font: %s not installed (ttf-nerd-fonts-symbols-mono)" icons))
      family)))

(defvar me/prose-font-families ;> preference order for Org prose; the first one the display has wins
  '("GeistMono Nerd Font")
  "Font families for Org prose, best first.
Override in `local.el'; see local.el.example.")

(defvar me/prose-font-scale 1.05 ;> Org prose size relative to the editor font; code and tables in Org cancel it (`me/org-reading-setup')
  "Height of the `variable-pitch' face, relative to the editor font.")

(defvar me/prose-font-applied nil ;> family `me/set-prose-font' last applied; nil keeps Org buffers monospace
  "Proportional family in use, or nil when none was installed.
`me/org-reading-setup' turns on `variable-pitch-mode' only when non-nil.")

(defun me/set-prose-font (&rest _) ;> pin variable-pitch to the prose family and fixed-pitch to the editor family; no-op without a graphic display
  "Apply `me/prose-font-families' to the `variable-pitch' face.
Draw it in Regular weight at `me/prose-font-scale'.  Set `fixed-pitch'
to the family of the `default' face, in `me/editor-font-weight' at the
buffer's own height, so the Modus themes draw tables and code in the
editor font, not in the system \"Monospace\".  Return the prose family
applied, or nil.  Message when none is installed, so the monospace
fallback is never silent.
Ignore its arguments so it can sit on `enable-theme-functions'."
  (when (display-graphic-p)
    (let* ((available (font-family-list))
           (family (seq-find (lambda (f) (member f available)) me/prose-font-families)))
      (cond
       ((null family)
        (message "Prose font: none of %S installed, Org buffers stay monospace" me/prose-font-families)
        nil)
       (t
        (set-face-attribute 'variable-pitch nil :family family :weight 'regular :height me/prose-font-scale) ;. Regular: under variable-pitch-mode `default' is remapped here, so it would inherit Light; relative height, so the scale follows the editor size
        (set-face-attribute 'fixed-pitch nil :family (face-attribute 'default :family) :weight me/editor-font-weight :height 1.0) ;. copied from default, so call it after me/set-editor-font; explicit weight, else tables and code in Org inherit Regular from the remapped default
        family)))))

(defun me/new-scratch-tab () ;> new tab with scratch buffer
  "Open a new tab showing the *scratch* buffer (bound to C-x t 2)."
  (interactive)
  (tab-bar-new-tab)
  (scratch-buffer))

(defun me/savehist-strip-kill-ring () ;> [fix]: kill-ring text props (syntax-table char-tables) print as unreadable #N# and break savehist-mode (init.el, savehist)
  "Drop text properties from `kill-ring' before savehist writes it.
Entries copied out of org src blocks carry circular `syntax-table'
char-tables; the saved file then fails to read back, which aborts
`after-init-hook' and with it vertico, corfu, doom-modeline...
Hooked on `savehist-save-hook'.

Trade-off: the stripped kill-ring loses its faces, so yanked entries
come back plain after a restart; that is the price of a history file
that reads back."
  (setq kill-ring (mapcar #'substring-no-properties kill-ring)))
;;; Workspace
(defun me/tab-bar-refresh-focus-highlight (&rest _) ;> border on the focused tab tracks the active theme
  "Set `tab-bar-tab's box border color from the active `mode-line' face.
Wired in init.el to run once at startup and again on every theme change,
so the border always matches whichever theme is active — regardless of
which theme package (or none) applied it.

[fix]: a daemon has no frame at `after-init', so the mode-line background
is `unspecified'; setting that as the box color signals \"Invalid face
box\" and the init error kills `emacs --daemon' (2026-12-16)."
  (let ((color (face-attribute 'mode-line :background nil t)))
    (when (stringp color) ;. skip until a frame gives the face a real color
      (set-face-attribute 'tab-bar-tab nil
                          :box (list :line-width 2 :color color)))))

(defvar me/tab-bar--hide-at nil ;> time when the tab bar must hide; nil while it is hidden, so also the "is shown" flag
  "Time, as `me/tab-bar--now' counts it, at which the tab bar hides.
Nil while the bar is hidden.")

(defvar me/tab-bar--fresh nil ;> non-nil from a reveal made inside a command until that command ends
  "Non-nil while the command that showed the tab bar is still running.")

(defvar me/tab-bar-quiet nil ;> non-nil while a bulk workspace operation runs
  "Non-nil when tab switches must not show the tab bar.")

(defvar me/tab-bar--last-pointer nil ;> last (X . Y) read from the mouse
  "Last pointer position, as `me/tab-bar--pointer' returned it.")

(defvar me/tab-bar--moved-at nil ;> time of the last mouse move; nil when it has not moved since the last conceal
  "Time of the last pointer move since the bar was last hidden, or nil.")

(defvar me/tab-bar--top-ticks 0 ;> ticks in a row with the pointer at the top edge
  "Consecutive ticks with the pointer resting at the top of the frame.")

(defun me/tab-bar--now () ;> the clock of the auto-hide, a seam for the tests
  "Return the current time as a float."
  (float-time))

(defun me/tab-bar--pointer () ;> (X . Y) of the mouse in the selected graphical frame, else nil
  "Return the pointer position in the selected frame as (X . Y), in pixels.
Return nil on a terminal, or when the pointer is reported on another frame,
a child frame included."
  (when (display-graphic-p)
    (pcase (mouse-pixel-position)
      (`(,frame ,x . ,y)
       (when (and (eq frame (selected-frame)) (numberp x) (numberp y))
         (cons x y))))))

(defun me/tab-bar--on-bar-p (pointer) ;> POINTER is within the height of the visible bar
  "Return non-nil when POINTER, an (X . Y) or nil, is on the tab bar."
  (and pointer (< (cdr pointer) (tab-bar-height nil t))))

(defun me/tab-bar-reveal (seconds) ;> show the bar and keep it at least SECONDS from now
  "Show the tab bar, hidden or not, for at least SECONDS more."
  (unless me/tab-bar--hide-at
    (setopt tab-bar-show t))
  (setq me/tab-bar--hide-at (max (or me/tab-bar--hide-at 0)
                                 (+ (me/tab-bar--now) seconds)))
  (when this-command ;. nil in a timer: a mouse reveal has no command to outlive
    (setq me/tab-bar--fresh t))
  (add-hook 'post-command-hook #'me/tab-bar--post-command))

(defun me/tab-bar-conceal () ;> hide the bar and forget the reveal
  "Hide the tab bar."
  (setopt tab-bar-show nil) ;. the setter resizes every frame; `tab-bar-mode' stays on, so C-<tab> keeps working
  (setq me/tab-bar--hide-at nil
        me/tab-bar--fresh nil
        me/tab-bar--moved-at nil ;. a mouse left at the top must move again to bring the bar back
        me/tab-bar--top-ticks 0
        me/tab-bar--last-pointer (or (me/tab-bar--pointer) me/tab-bar--last-pointer))
  (remove-hook 'post-command-hook #'me/tab-bar--post-command))

(defun me/tab-bar-reveal-on-switch (&rest _) ;> on both tab hooks (init.el, tab-bar): a switch by the user shows the bar
  "Show the tab bar for 1.5 s after a command selects or opens a tab.
Do nothing under `me/tab-bar-quiet', or outside a command, as in a timer."
  (unless (or me/tab-bar-quiet (null this-command))
    (me/tab-bar-reveal 1.5)))

(defun me/tab-bar--post-command () ;> the command after a switch hides the bar
  "Hide the tab bar once a command other than the one that showed it ends.
A mouse command with the pointer on the bar leaves it open.  Run from
`post-command-hook', and not before the command: hiding between the press
and the release would break a click on a tab."
  (cond (me/tab-bar--fresh (setq me/tab-bar--fresh nil))
        ((not (and (mouse-event-p last-command-event)
                   (me/tab-bar--on-bar-p (me/tab-bar--pointer))))
         (me/tab-bar-conceal))))

(defun me/tab-bar-tick () ;> 0.2 s timer (init.el, tab-bar): the mouse and the timeout
  "Show or hide the tab bar from the pointer position and the elapsed time.
Visible: a pointer on the bar that moved in the last 3 s holds it, and it
hides once its time is over.  Hidden: a pointer that moved since the last
hide and rests in the top 4 px for two ticks shows it.  The 3 s limit is
there because Wayland may keep reporting the last position after the
pointer has left the frame."
  (let ((pointer (me/tab-bar--pointer))
        (now (me/tab-bar--now)))
    (when pointer
      (when (and me/tab-bar--last-pointer
                 (not (equal pointer me/tab-bar--last-pointer)))
        (setq me/tab-bar--moved-at now))
      (setq me/tab-bar--last-pointer pointer))
    (if me/tab-bar--hide-at
        (progn
          (when (and me/tab-bar--moved-at
                     (<= (- now me/tab-bar--moved-at) 3)
                     (me/tab-bar--on-bar-p pointer))
            (setq me/tab-bar--hide-at (max me/tab-bar--hide-at (+ now 0.5))))
          (when (>= now me/tab-bar--hide-at)
            (me/tab-bar-conceal)))
      (setq me/tab-bar--top-ticks
            (if (and pointer me/tab-bar--moved-at (< (cdr pointer) 4) (frame-focus-state))
                (1+ me/tab-bar--top-ticks)
              0))
      (when (>= me/tab-bar--top-ticks 2)
        (setq me/tab-bar--top-ticks 0)
        (me/tab-bar-reveal 0.5)))))

(defun me/tab-bar-call-quietly (function &rest args) ;> `:around' advice for bulk tab operations (init.el, tabspaces)
  "Call FUNCTION with ARGS without showing the tab bar."
  (let ((me/tab-bar-quiet t))
    (apply function args)))

(defvar me/workspace-default-repos ;> repos auto-opened by me/setup-workspaces
  (list user-emacs-directory)) ;. this config itself; add your own repos in local.el (gitignored, see local.el.example)

(defvar me/forge-owned-accounts nil ;> feeds forge-owned-accounts (Version Control section, init.el)
  "Empty by default — set in `local.el' (gitignored, see local.el.example).")

(defun me/open-repo-workspace (repo-dir) ;> shared logic: tabspace + magit + dirvish side panel for one repo
  "Open REPO-DIR in its own tabspace, named after the repo directory.
Shows a Magit status buffer with a Dirvish side panel rooted at the repo.
Return the tabspace name, or nil when REPO-DIR is not a directory."
  (let* ((root (file-name-as-directory (expand-file-name repo-dir)))
         (name (file-name-nondirectory (directory-file-name root)))
         (new? (not (member name (tabspaces--list-tabspaces))))) ;. a fresh tab still carries the buffer inherited from tab-new below
    (when (file-directory-p root)
      (tabspaces-switch-or-create-workspace name)
      (delete-other-windows) ;> the side window survives: no-delete-other-windows
      (let ((default-directory root))
        (magit-status-setup-buffer root) ;> main window
        (save-selected-window ;> dirvish-side selects its window; keep focus on magit
          (dirvish-side root))) ;. sessions are per tab (dirvish--scopes), so each workspace keeps its own panel
      (when new? ;. [fix]: tabspaces--tab-post-open-function resets the buffer-list right after
        (tabspaces-reset-buffer-list)) ;. tab-new, before magit/dirvish-side replace the inherited buffer — that
                                       ;. buffer stays "local" forever unless the reset runs again once we're done
      name)))

(defun me/open-agenda-workspace () ;> "agenda" tab: today's agenda view ("d") alone in the window
  "Open the agenda tabspace showing the \"d\" agenda view.
Reuse the tab when it exists and rebuild the view there."
  (let ((new? (not (member "agenda" (tabspaces--list-tabspaces)))))
    (tabspaces-switch-or-create-workspace "agenda")
    (delete-other-windows)
    (let ((org-agenda-window-setup 'current-window)) ;. default reorganize-frame would split the tab
      (org-agenda nil "d"))
    (when new? ;. same [fix] as me/open-repo-workspace: drop the buffer tab-new inherited
      (tabspaces-reset-buffer-list))))

(defun me/setup-workspaces () ;> one tab per repo in me/workspace-default-repos, then the agenda tab
  "Open a tabspace for each repo in `me/workspace-default-repos'.
Then open the agenda tab, see `me/open-agenda-workspace', and select it."
  (interactive)
  (require 'dirvish-side)
  (require 'forge)
  (require 'magit)
  (let ((me/tab-bar-quiet t) ;. building the tabs is not a switch of the user
        skipped)
    (dolist (repo me/workspace-default-repos)
      (unless (me/open-repo-workspace repo)
        (push repo skipped)))
    (when skipped
      (message "Workspaces: skipped missing %s" (string-join (nreverse skipped) ", ")))
    (me/open-agenda-workspace))) ;. last, so the day starts on the agenda; the repo tabs sit to its left

(defun me/open-project-workspace (project-dir) ;> open a new repo in an isolated tab (Magit + Dirvish side panel)
  "Open PROJECT-DIR in a new tabspace with magit and a dirvish side panel."
  (interactive (list (read-directory-name "Repo: " "~/repos/")))
  (require 'dirvish-side)
  (require 'magit)
  (if-let* ((name (me/open-repo-workspace project-dir)))
      (message "Workspace: %s" name)
    (user-error "Not a directory: %s" project-dir)))

(defvar tabspaces--session-list) ;> declared only — defined by tabspaces, used inside the functions below
(with-eval-after-load 'consult ;> only evaluates when consult loads, so the byte-compiler never needs its macros here
  (declare-function consult--buffer-query "consult")
  (declare-function consult--buffer-state "consult")
  (defvar me/consult-source-tabspaces-buffer ;> consult source: only the buffers of the current tabspace; init.el adds it to consult-buffer-sources
    `(:name "Tab buffers"
      :narrow   ?b
      :history  buffer-name-history
      :category buffer
      :state    ,#'consult--buffer-state
      :default  t
      :items    ,(lambda () (consult--buffer-query
                             :predicate #'tabspaces--local-buffer-p
                             :sort 'visibility
                             :as #'buffer-name)))
    "Consult source for buffers local to the current tabspace."))

(defvar me/tabspaces--restored-side-panels nil ;> (tab-name . dir) pairs queued while a tabspaces session restores
  "Dirvish side panels to rebuild after `tabspaces-restore-session'.
They wait here until the restore has recreated the tabs.")

(defun me/tabspaces-side-panel-record (buffer) ;> session save: a dirvish side panel is stored as its directory only
  "Return a tabspaces session record for BUFFER if it is a dirvish side panel.
Return nil for any other buffer."
  (with-current-buffer buffer
    (when (and (derived-mode-p 'dired-mode)
               (string-prefix-p " *SIDE :: " (buffer-name))) ;. dirvish-side names its buffers like this (dirvish-side-root-conf)
      (list :kind 'dirvish-side :dir default-directory))))

(defun me/tabspaces-side-panel-defer (record) ;> session restore: queue the panel — the tab's windows aren't final yet
  "Queue RECORD's side panel for `me/tabspaces-restore-side-panels'.
Return nil: no buffer is restored now."
  (push (cons (alist-get 'name (tab-bar--current-tab)) (plist-get record :dir))
        me/tabspaces--restored-side-panels)
  nil)

(defun me/tabspaces-restore-side-panels (&rest _) ;> after restore: rebuild the queued panels once the command loop is back
  "Schedule `me/tabspaces--rebuild-side-panels' for the queued side panels.
A timer rather than a direct call: at startup the restore runs inside
`after-init-hook', where `dirvish-side' only yields a plain dired buffer
(no session, no data, sentinel errors)."
  (when me/tabspaces--restored-side-panels
    (run-at-time 0 nil #'me/tabspaces--rebuild-side-panels)))

(defun me/tabspaces--rebuild-side-panels () ;> one fresh dirvish-side per tab that had one, then land on the first tab
  "Recreate the dirvish side panels queued during `tabspaces-restore-session'."
  (require 'dirvish-side)
  (let ((tabs (mapcar (lambda (tab) (alist-get 'name tab)) (tab-bar-tabs))))
    (pcase-dolist (`(,tab . ,dir) (nreverse me/tabspaces--restored-side-panels))
      (when (and (member tab tabs) (file-directory-p dir)) ;. switching to an unknown tab name would create it
        (tab-bar-switch-to-tab tab)
        (save-selected-window (dirvish-side dir)))) ;. same call me/open-repo-workspace makes; keeps focus on the main window
    (setq me/tabspaces--restored-side-panels nil)
    (let ((first (cadr (car tabspaces--session-list)))) ;. restore ends on the last saved tab; C-c w lands on the first repo
      (when (member first tabs) (tab-bar-switch-to-tab first)))))

(defun me/dirvish-side-resync (win file) ;> deferred half of me/dirvish-side-auto-jump-defer — see there
  "Reposition WIN on FILE and refresh the panel, called from the command loop."
  (when (window-live-p win)
    (with-selected-window win
      (if dirvish-side-auto-expand
          (dirvish-subtree-expand-to file)
        (dired-goto-file file))
      (dirvish--redisplay))))

(defun me/dirvish-side-auto-jump-defer (&rest _) ;> [fix]: dirvish-side--auto-jump moves point before the command loop resumes
  "Schedule `me/dirvish-side-resync' for the file just opened.
`:after' advice on `dirvish-side--auto-jump' (init.el, dirvish :config).
That function runs from `buffer-list-update-hook' and its goto/expand
leaves point on the right file while the displayed index and highlight go
stale.  Dirvish-side operations run outside the command loop do not take
full effect, the same cause as the `after-init-hook' case in
`me/tabspaces-restore-side-panels'; the fix is the same: defer."
  (when-let* ((win (dirvish-side--session-visible-p))
              (file buffer-file-name))
    (run-at-time 0 nil #'me/dirvish-side-resync win file)))

(defun me/dirvish-side-restamp-tab (window) ;> [fix]: closing an earlier tab shifts every later tab's index, stranding the panel
  "Before `dirvish-winbuf-change-h' runs on WINDOW, refresh a dirvish-side
buffer's stamped `:tab' to the current `tab-bar--current-tab-index'.
Each tabspace owns one exclusive dirvish-side session that never migrates
between tabs, so the stale-tab branch `dirvish-winbuf-change-h' takes
is always a false positive here: it kills the panel buffer and rebuilds a
plain (non-side) dirvish session in its window, clobbering whatever else
was in that tab's layout (claude's ghostel buffer, say). `:before' advice
on `dirvish-winbuf-change-h' (init.el, dirvish :config)."
  (when-let* ((buf (window-buffer window))
              ((string-prefix-p " *SIDE :: " (buffer-name buf))))
    (with-current-buffer buf
      (dirvish-prop :tab (tab-bar--current-tab-index)))))

(defun me/dirvish-side-unfix-width (orig &rest args) ;> [fix]: dirvish pins the panel width, so dragging its border does nothing
  "Call ORIG (`dirvish--new') with ARGS, minus `:size-fixed' for side sessions.
Dirvish copies `:size-fixed' into the panel buffer's `window-size-fixed',
which makes `window-resize' refuse width changes. Dropping it leaves the
panel at `dirvish-side-width' initially but draggable afterwards. `:around'
advice on `dirvish--new' (init.el, dirvish :config)."
  (apply orig (if (eq (plist-get args :type) 'side)
                  (cl-loop for (k v) on args by #'cddr
                           unless (eq k :size-fixed) append (list k v))
                args)))

;; dirvish-define-attribute is a package macro, so it can only expand once dirvish is loaded
(eval-when-compile (require 'dirvish nil t)) ;. byte-compiling needs the macro to bind f-beg, f-end, l-beg, f-str, w-width
(with-eval-after-load 'dirvish ;> side panel: hover a truncated name to read it whole (init.el, dirvish-side-attributes)
  (dirvish-define-attribute full-name-tip
    "Put the full name in `help-echo' of a filename that does not fit the window."
    (when (and f-beg f-end)
      (if (<= (+ (or (get-text-property l-beg 'line-prefix) 0) ;. subtree indent, in columns
                 4 ;. room taken by the vc-state, icon and collapse columns (estimate)
                 (string-width f-str))
              w-width)
          (when (equal (get-text-property f-beg 'help-echo) f-str) ;. widened again: give dired's own hint back
            (put-text-property f-beg f-end 'help-echo "mouse-2: visit this file in other window"))
        (put-text-property f-beg f-end 'help-echo f-str)))
    nil))

(defun me/dirvish-side-open-or-expand () ;> RET in the side panel expands directories in place, like TAB (dirvish-mode-map, init.el)
  "In a dirvish-side session, toggle the subtree at point if it is a
directory; visit the file otherwise. Leaves fullscreen dirvish untouched."
  (interactive)
  (if-let* ((dv (dirvish-curr))
            ((eq (dv-type dv) 'side))
            (file (dired-get-filename nil t))
            ((file-directory-p file)))
      (dirvish-subtree-toggle)
    (dired-find-file)))

(defun me/dirvish-mouse-open-or-expand (event) ;> mouse version of `me/dirvish-side-open-or-expand'
  "Move point to EVENT's position, then run `me/dirvish-side-open-or-expand'.
Outside a side session, fall back to `dired-mouse-find-file-other-window'
instead: dired's `mouse-face' + `[follow-link]' convention silently turns
a real mouse-1 click on a filename into a mouse-2 event, so this is the
handler that actually runs for a click there, and fullscreen dirvish's
click-opens-in-other-window behavior must stay unaffected."
  (interactive "e")
  (mouse-set-point event)
  (if-let* ((dv (dirvish-curr))
            ((eq (dv-type dv) 'side)))
      (me/dirvish-side-open-or-expand)
    (dired-mouse-find-file-other-window event)))

(defun me/tabspaces-skip-terminal-record (buffer) ;> session save: terminals (ghostel, claude) would only come back as empty shells
  "Return a no-op session record for BUFFER when it is a terminal, else nil."
  (with-current-buffer buffer
    (when (derived-mode-p 'ghostel-mode)
      (list :kind 'skip :name (buffer-name)))))

(defun me/tabspaces-strip-window-states (&rest _) ;> session restore: buffers only — saved layouts fight dirvish's side windows
  "Drop the window-state of every tab in `tabspaces--session-list'.
Only buffers are restored.  Then make the first saved tab the current
one, so the restore loop starts there: reuse it if it exists, rename a
pristine startup tab, or open a fresh tab next to whatever is being
edited."
  (dolist (tab tabspaces--session-list)
    (when (cddr tab) (setcar (cddr tab) nil)))
  (when-let* ((first (cadr (car tabspaces--session-list)))
              (names (mapcar (lambda (tab) (alist-get 'name tab)) (tab-bar-tabs))))
    (cond ((member first names) (tab-bar-switch-to-tab first)) ;. the loop parks a placeholder buffer in the current tab first — keep it out of the user's tab
          ((and (= 1 (length names)) ;. fresh Emacs still on *scratch*: otherwise the initial tab is left behind with the placeholder
                (equal (buffer-name (window-buffer)) "*scratch*")) ;. window-buffer, not current-buffer — a server/minibuffer call must still see the real tab
           (tab-bar-rename-tab first))
          (t (let ((tab-bar-new-tab-choice "*scratch*")) (tab-bar-new-tab)) ;. Emacs opened on a file: leave that tab alone
             (tab-bar-rename-tab first)))))

(defun me/open-terminal (&optional arg) ;> ghostel terminal at the project root, one per project
  "Open (or reuse) a ghostel terminal at the current project's root.
The buffer is renamed \"term: <project>\" so several projects can each keep one.
With prefix ARG (\\[universal-argument]) always start a new instance."
  (interactive "P")
  (let ((buf (ghostel-project arg)))
    (with-current-buffer buf
      (rename-buffer (format "term: %s"
                             (file-name-nondirectory
                              (directory-file-name default-directory)))
                     t))))

(defun me/claude-review-branch () ;> code review of the current branch via claude
  "Open Claude Code and send /code-review for the current branch."
  (interactive)
  (claude-code-ide)
  ;; ponytail: fixed 2 s delay, a race if the session starts slower than
  ;; that.  Upgrade to a hook on the session's ready state if it ever bites.
  (run-at-time 2 nil
               (lambda ()
                 (claude-code-ide-send-prompt "/code-review"))))

;; [fix]: an Emacs started while another still holds the socket (a hung
;; one being killed, say) skipped `server-start' for good, and when the old
;; one died the socket went with it: emacsclient, and so the claude-attention
;; hook, reached nothing until a manual server-start (2026-12-11).
(defun me/server-start-when-free () ;> start the emacsclient server now, or once the Emacs that holds it exits
  "Start the server, or check again in a minute while another Emacs holds it."
  (require 'server)
  (unless (process-live-p (bound-and-true-p server-process))
    (if (server-running-p)
        (run-with-timer 60 nil #'me/server-start-when-free)
      (server-start))))

(defvar me/claude-attention-buffers nil ;> (BUFFER . KIND) per Claude session that waits for the user or finished; KIND is `waiting' or `finished'
  "Claude Code buffers that need the user, set by `me/claude-attention'.
Each entry is (BUFFER . KIND), KIND being `waiting' (the session asks for
input or permission) or `finished' (it ended its turn).  The tab that holds
BUFFER shows the mark, see `me/claude-attention-tab-name'.")

(defun me/claude-attention--notify (project kind message) ;> desktop notification for a session that needs the user while Emacs has no focus
  "Send a desktop notification for the Claude session of PROJECT.
KIND is `waiting' or `finished'; MESSAGE is the session's own text or nil.
Errors, such as no D-Bus session, are ignored."
  (ignore-errors
    (require 'notifications)
    (require 'xml) ;. xml-escape-string below; not preloaded, and a missing function would be swallowed here
    (notifications-notify
     :title (format "Claude: %s" project)
     :body (concat (if (eq kind 'waiting) "waiting for you" "finished")
                   (when (and message (not (string-empty-p message)))
                     (concat "\n" (xml-escape-string message))))))) ;. markup servers read the body as markup, so & < > are escaped

(defun me/claude-attention--port-buffer (port) ;> the terminal buffer of the claude-code-ide instance whose MCP server listens on PORT
  "Return the live buffer of the claude-code-ide session on PORT, or nil.
Each instance exports its own CLAUDE_CODE_SSE_PORT to the CLI, so the port
tells two instances of one project apart where the buffer name cannot."
  (when (and (integerp port) (boundp 'claude-code-ide-mcp--sessions))
    (catch 'found
      (maphash (lambda (_id session)
                 (when (eql (claude-code-ide-mcp-session-port session) port)
                   (let ((buffer (claude-code-ide-mcp-session-buffer session)))
                     (when (buffer-live-p buffer) (throw 'found buffer)))))
               claude-code-ide-mcp--sessions)
      nil)))

(defun me/claude-attention (dir kind &optional message port) ;> called by the claude-attention hook through emacsclient: mark the tab of DIR's Claude session
  "Flag the Claude Code session of the project holding DIR as needing the user.
KIND is `waiting' or `finished'; MESSAGE is the session's own text, if any.
PORT is the instance's CLAUDE_CODE_SSE_PORT: when it names a live session,
that session's buffer is the one marked, else the project's first instance.
Do nothing when the session has no buffer here, or when its buffer is shown
in the selected window of a focused frame.  Otherwise record the session in
`me/claude-attention-buffers', so its tab gets a mark, and, when no frame has
focus, send a desktop notification.  Return nil, and never signal an error:
the caller is a hook that must not disturb the Claude session."
  (condition-case err
      (when (fboundp 'claude-code-ide--get-buffer-name)
        (let* ((root (let ((default-directory (file-name-as-directory
                                               (expand-file-name dir))))
                       (claude-code-ide--get-working-directory))) ;. the project root, as claude-code-ide names its buffers
               (buffer (or (me/claude-attention--port-buffer port) ;. the exact instance when two share the project
                           (get-buffer (claude-code-ide--get-buffer-name root)))))
          (when (and buffer
                     (not (and (eq buffer (window-buffer (selected-window)))
                               (frame-focus-state)))) ;. already looking at it
            (setf (alist-get buffer me/claude-attention-buffers nil nil #'eq) kind) ;. a newer event replaces the older mark
            (force-mode-line-update t) ;. the tab bar is redrawn with the mode lines
            (unless (seq-some #'frame-focus-state (frame-list)) ;. no frame has focus: the user is in another program
              (me/claude-attention--notify
               (file-name-nondirectory (directory-file-name root)) kind message)))))
    (error (message "me/claude-attention: %S" err)))
  nil)

(defun me/claude-attention-tab-name (name _tab i) ;> `tab-bar-tab-name-format-functions' entry: a mark before the name of a tab that holds a waiting or finished Claude session
  "Return NAME of tab number I with the mark of a Claude session that needs you.
The mark is a dot for a waiting session and a check for a finished one;
waiting wins when a tab holds both.  The tab's buffers come from
`tabspaces--buffer-list' (tab index I-1): tabspaces keeps each tab's buffers in
that internal list and has no public accessor for a tab other than the
current one.  With no marked session the NAME is returned as it is."
  (let* ((buffers (and me/claude-attention-buffers
                       (fboundp 'tabspaces--buffer-list)
                       (tabspaces--buffer-list nil (1- i))))
         (kinds (delq nil (mapcar (lambda (buffer)
                                    (alist-get buffer me/claude-attention-buffers
                                               nil nil #'eq))
                                  buffers)))
         (kind (cond ((memq 'waiting kinds) 'waiting)
                     (kinds 'finished))))
    (if kind
        (concat (if (eq kind 'waiting)
                    (propertize "● " 'face 'warning)
                  (propertize "✓ " 'face 'success))
                name)
      name)))

(defun me/claude-attention-clear (&rest _) ;> drop the mark of the session now shown in the selected window, and of killed ones
  "Remove the seen and the dead entries of `me/claude-attention-buffers'.
A session is seen when its buffer is shown in the selected window of a
focused frame.  Run from the window and focus change hooks, which pass
arguments that are not needed."
  (when me/claude-attention-buffers
    (let* ((shown (and (frame-focus-state) (window-buffer (selected-window))))
           (kept (seq-filter (lambda (entry)
                               (and (buffer-live-p (car entry))
                                    (not (eq (car entry) shown))))
                             me/claude-attention-buffers)))
      (unless (= (length kept) (length me/claude-attention-buffers))
        (setq me/claude-attention-buffers kept)
        (force-mode-line-update t)))))

(add-hook 'window-selection-change-functions #'me/claude-attention-clear) ;> the mark goes when the user selects the Claude window
(add-hook 'window-buffer-change-functions #'me/claude-attention-clear) ;. or when that window gets the Claude buffer, and a killed buffer's entry goes with the next change
(add-function :after after-focus-change-function #'me/claude-attention-clear) ;. back to Emacs with the Claude window already selected: no window change happens, only the focus changes
(defvar me/claude-attention-mode-line-map ;> click on the count in the mode line
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'me/spec-cockpit)
    map)
  "Keymap of the Claude count in the mode line.")

(defun me/claude-attention-mode-line () ;> `global-mode-string' entry: how many Claude sessions wait for you or finished, any tab; a click opens the cockpit
  "Return the mode line text that counts the Claude sessions needing the user.
Waiting sessions are those marked `waiting' in `me/claude-attention-buffers';
finished ones are those marked `finished'.  With none, return nil and draw nothing.
Clicking the text opens the OpenSpec cockpit, which lists them first."
  (let ((waiting (seq-count (lambda (entry) (eq (cdr entry) 'waiting))
                            me/claude-attention-buffers))
        (finished (seq-count (lambda (entry) (eq (cdr entry) 'finished))
                             me/claude-attention-buffers)))
    (when (> (+ waiting finished) 0)
      (let ((text (concat (if (> waiting 0) (propertize (format " ● %d" waiting) 'face 'warning) "")
                          (if (> finished 0) (propertize (format " ✓ %d" finished) 'face 'success) "")
                          " ")))
        (add-text-properties 0 (length text)
                             (list 'local-map me/claude-attention-mode-line-map
                                   'mouse-face 'mode-line-highlight
                                   'help-echo "Claude sessions that need you: open the cockpit")
                             text)
        text))))

(unless global-mode-string (setq global-mode-string '(""))) ;> the empty first element keeps the list a plain mode line construct
(add-to-list 'global-mode-string '(:eval (me/claude-attention-mode-line)) t) ;. doom-modeline draws it in `misc-info', beside the `appt' countdown

(with-eval-after-load 'tab-bar ;. tab-bar.el defines the defaults of the list below; an add-hook before it loads would replace them
  (add-hook 'tab-bar-tab-name-format-functions #'me/claude-attention-tab-name -50)) ;. depth -50: before the face function, so the mark is drawn in the tab's face

(defun me/org-roam-capture-finalize () ;> :finalize for org-roam-capture-templates, see init.el
  "Switch to the captured note and refresh `dirvish-side' to track it.
`:jump-to-captured' alone jumps too late: `org-capture-after-finalize-hook'
has already run with the pre-capture buffer restored, so
`dirvish-side-follow-mode' never sees the new file.  Switch here instead.
`dired-auto-revert-buffer' is nil, so even a correct jump would reuse a
stale cached listing of the target directory, missing the new file, unless
it is reverted by hand."
  (let ((target (org-capture-get :buffer)))
    (switch-to-buffer target)
    (when (fboundp 'dirvish-side--auto-jump)
      (dirvish-side--auto-jump)
      (when-let* ((win (dirvish-side--session-visible-p))
                  (file (buffer-file-name target)))
        (with-selected-window win
          (revert-buffer nil t)
          (dired-goto-file file))))))

;;; Version Control
(defun me/pr-review-forge-at-point () ;> C-c C-r in a forge topic: open that MR in pr-review, else prompt for one
  "Open the current forge pull request in pr-review.
Uses the `forge-pullreq-p' predicate and `slot-value' rather than
`cl-typep'/`oref': neither cl-lib nor eieio is loaded when this file is."
  (interactive)
  (let ((topic (forge-current-topic)))
    (if (forge-pullreq-p topic)
        (let* ((repo   (forge-get-repository topic))
               (host   (slot-value repo 'githost))
               (owner  (slot-value repo 'owner))
               (name   (slot-value repo 'name))
               (number (slot-value topic 'number)))
          (pr-review-open host owner name number))
      (call-interactively #'pr-review))))
;;; Org
(defvar me/org-directory "~/org" ;> root of every org path below (agenda/, roam/) — the real one is set in local.el
  "Org root directory.  Generic default; set yours in `local.el'.
That file is gitignored; see local.el.example.")

(defvar me/org-babel-trusted-directories nil ;> extra directories whose Org files may run source blocks without a prompt
  "Directories, besides `me/org-directory' and `user-emacs-directory'.
Source blocks in Org files below any of them run without confirmation.
Set in `local.el'; see local.el.example.")

(defun me/org-babel-confirm-p (_lang _body) ;> org-confirm-babel-evaluate: ask unless the buffer's file lives somewhere the owner controls
  "Return non-nil when evaluating a source block needs confirmation.
Files below `me/org-directory', `user-emacs-directory' or
`me/org-babel-trusted-directories' run unprompted; any other file, and
any buffer without a file, asks first.  Export evaluates blocks too, so a
foreign Org file would otherwise run shell code on export."
  (let ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer)))))
    (not (and file
              (seq-some (lambda (dir)
                          (file-in-directory-p (file-truename file) (file-truename dir)))
                        (append (list me/org-directory user-emacs-directory)
                                me/org-babel-trusted-directories))))))

(defun me/org-file (relative) ;> RELATIVE under me/org-directory, expanded at call time — i.e. after local.el loaded
  "Return RELATIVE expanded under `me/org-directory'."
  (expand-file-name relative me/org-directory))

(defvar me/org-line-spacing 0.35 ;> `line-spacing' of every Org buffer, as a fraction of the line height
  "Extra space between the visual lines of an Org buffer.
Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defvar me/org-heading-gap-above '((1 . 1.6) (2 . 1.2) (t . 0.9)) ;> (level . height) of the room before a heading, as a fraction of the frame line height, like a `line-spacing' float; `t' is every deeper level
  "Extra room above an Org heading, by heading level.
Each entry is (LEVEL . HEIGHT) with HEIGHT a fraction of the frame line
height, the unit of a `line-spacing' float; the entry keyed `t' is the
fallback.  The room is a spacer row of its own (`me/org-gap-string'), so a
label with a background on the heading row keeps its height.
Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defvar me/org-heading-gap-below '((1 . 0.8) (2 . 0.75) (t . 0.7)) ;> (level . height) of the room under a heading, as a fraction of the frame line height, like a `line-spacing' float; `t' is every deeper level
  "Extra room under an Org heading, by heading level.
Same unit and same spacer row as `me/org-heading-gap-above'.  The row is
drawn only while the newline of the heading is visible, so a folded heading
keeps one row.  Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defvar me/org-list-item-gap 0.2 ;> `line-spacing' of the newline that ends a list item line and of the one above the first item; at or below `me/org-line-spacing' it adds no room (items sit as close as wrapped lines)
  "Extra room below a line of an Org list item, as a `line-spacing' value.
A value at or below `me/org-line-spacing' gives no extra space, because a
`line-spacing' text property cannot tighten the buffer value; a larger
value spaces the items further apart.
Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defvar me/org-list-indent 2 ;> columns of the default font that every line of a list item is moved to the right, so a list stands under its paragraph and not flush with it
  "Left indent of Org list lines, in columns of the default font.
Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defvar me/org-reading-margin 2 ;> columns of the default font left empty on each side of a window that shows an Org buffer, so text, cards and tables do not touch the window edges; 0 turns it off
  "Width of the left and right display margin of an Org window, in columns.
Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defun me/org-heading-gap-at (alist level) ;> the gap of heading LEVEL in ALIST, or its `t' entry
  "Return the value for LEVEL in ALIST, or the value of its `t' entry."
  (alist-get level alist (alist-get t alist)))

(defun me/org-gap-hidden-p (pos) ;> [fix]: a gap on the newline that ends a folded heading's row makes Emacs's backward line search skip that row, so <up> from the next heading signals beginning-of-buffer
  "Return non-nil when the gap on the newline at POS must not be drawn.
That is when the newline is invisible, or when the text before it is
folded and invisible: the newline then ends the row of a folded heading,
and a display string on it stops `vertical-motion' from moving above the
next row.  Invisible text that is not folded, as hidden emphasis markers,
keeps the gap."
  (or (invisible-p pos)
      (and (> pos (point-min))
           (invisible-p (1- pos))
           (org-fold-folded-p (1- pos)))))

(defun me/org-gap-string (height pos) ;> the `display' value of the newline at POS that carries a heading gap: the newline, then an empty row that makes the total HEIGHT lines, drawn only while POS is visible
  "Return a display value for the newline at POS: the newline, then an empty row.
HEIGHT is a fraction of the frame line height, like a `line-spacing' float.
The row is HEIGHT minus `line-spacing' high, because the row of the newline
keeps the buffer `line-spacing' and the total must be HEIGHT.  Return nil
when nothing is left, so the newline is drawn as it is.  The row has no
`line-spacing' and no `line-prefix' of its own (`org-indent' puts a prefix
on the newline, and a prefix makes the row at least a body line high), and
the cursor stays on the text row.  A `line-spacing' property on the text row
makes it taller and every glyph background fills it, which deforms the labels
of `org-modern'; a row of its own does not.
Org hides the newline of a folded heading, and Emacs draws the display
string of a hidden newline all the same, so the value is `(when FORM . STRING)'
with a FORM that tests a marker at POS with `me/org-gap-hidden-p': the row is
there while the heading is open and gone while it is folded, with no hook on
folding."
  (let ((rest (and (numberp height) (- height (if (numberp line-spacing) line-spacing 0)))))
    (when (and rest (> rest 0))
      (cons 'when
            (cons (list 'not (list 'me/org-gap-hidden-p (copy-marker pos))) ;. a marker follows the newline through edits; the form runs at each redisplay, with `point' not at POS
                  (concat (propertize "\n" 'cursor t)
                          (propertize "\n" 'face (list :height rest) 'line-spacing 0 'line-prefix "" 'wrap-prefix "")))))))

(defun me/org-match-newline-before-item (limit) ;> font-lock matcher for the newline that ends the line above a list item
  "Find the next newline before LIMIT that is followed by an Org list item.
Set the match data to that newline and return t, or return nil.  It gives
the first item of a list the same room above as the items have between them."
  (let ((found nil))
    (while (and (not found) (search-forward "\n" limit t))
      (when (looking-at-p "[ \t]*\\(?:[-+]\\|[0-9]+[.)]\\) \\|[ \t]+\\* ")
        (set-match-data (list (1- (point)) (point)))
        (setq found t)))
    found))

(defun me/org-drawers-hidden-p () ;> t while the heading property drawers of this buffer are hidden by `me/org-drawer'
  "Return non-nil when `me/org-drawer' is in the invisibility spec of the buffer."
  (and (listp buffer-invisibility-spec) (memq 'me/org-drawer buffer-invisibility-spec)))

(defun me/org-heading-drawer-end () ;> position after the newline of `:END:' when the line at point opens a property drawer that belongs to a heading, else nil
  "Return where the heading property drawer that starts on the line at point ends.
The drawer must start on the line after a heading, or after the planning line
under it, so the drawer at the top of the file is not one.  The end is the
start of the line after `:END:'."
  (save-excursion
    (save-match-data
      (beginning-of-line)
      (when (and (looking-at org-property-drawer-re)
                 (save-excursion
                   (forward-line -1)
                   (or (looking-at-p "\\*+ ")
                       (and (looking-at-p "[ \t]*\\(?:SCHEDULED\\|DEADLINE\\|CLOSED\\):")
                            (progn (forward-line -1) (looking-at-p "\\*+ "))))))
        (min (1+ (match-end 0)) (point-max))))))

(defun me/org-match-heading-drawer (limit) ;> font-lock matcher for the property drawer of a heading: the whole lines from `:PROPERTIES:' to the newline of `:END:'
  "Find the next heading property drawer before LIMIT.
Set the match data to its whole lines, up to the start of the line after
`:END:', and return t, or return nil."
  (let ((found nil))
    (while (and (not found) (re-search-forward "^[ \t]*:PROPERTIES:[ \t]*$" limit t))
      (let ((beg (match-beginning 0)))
        (when-let* ((end (save-excursion (goto-char beg) (me/org-heading-drawer-end))))
          (set-match-data (list beg end))
          (goto-char end)
          (setq found t))))
    found))

(defun me/org-heading-after (pos) ;> position of the heading that starts at POS, or that follows the hidden heading drawer which starts at POS; nil when none
  "Return the heading that comes next at POS, the start of a line.
Look over a heading property drawer that is hidden: its lines take no row, so
the heading behind it is the next thing on screen."
  (save-excursion
    (goto-char pos)
    (when-let* (((me/org-drawers-hidden-p))
                (end (me/org-heading-drawer-end)))
      (goto-char end))
    (and (looking-at-p "\\*+ ") (point))))

(defun me/org-match-newline-before-heading (limit) ;> font-lock matcher for the newline that ends the line above a heading
  "Find the next newline before LIMIT that is followed by an Org heading.
Set the match data to that newline and return t, or return nil.  The spacer
row of the gap above goes on the newline above the heading, so it is drawn
between the two lines.  A hidden heading property drawer in between does not
count: the newline before the drawer is the one that matches."
  (let ((found nil))
    (while (and (not found) (search-forward "\n" limit t))
      (when (me/org-heading-after (point))
        (set-match-data (list (1- (point)) (point)))
        (setq found t)))
    found))

(defun me/org-font-lock-extend-to-previous-line () ;> font-lock region extension: a heading, or a line that stops being one, refontifies the line above it, which holds its gap
  "Move `font-lock-beg' to the previous line when that line holds a heading gap.
Return non-nil when it moved.  For `font-lock-extend-region-functions'.
Without it a new heading gets its gap only when the line above is
fontified again, and a line that stops being a heading leaves its gap behind."
  (when (and (> font-lock-beg (point-min))
             (save-excursion
               (goto-char font-lock-beg)
               (and (bolp)
                    (or (looking-at-p "\\*+ ")
                        (get-text-property (1- font-lock-beg) 'me/org-gap)))))
    (setq font-lock-beg (save-excursion
                          (goto-char font-lock-beg)
                          (forward-line -1)
                          (when (and (me/org-drawers-hidden-p) (looking-at-p "[ \t]*:END:[ \t]*$")
                                     (re-search-backward "^[ \t]*:PROPERTIES:[ \t]*$" nil t))
                            (forward-line -1)) ;. the gap above a heading that follows a hidden drawer is on the newline before the drawer
                          (point)))
    t))

(defvar me/org-callout-types ;> callout blocks as (name icon title color-face); a new type is one more entry here
  '(("resumo" "\uf022" "Resumo" ansi-color-cyan) ;. icons are private-use glyphs the editor font's icon fontset draws, written as escapes so the file stays plain text
    ("atencao" "\uf071" "Atenção" ansi-color-yellow)) ;. the color face is a theme color: its foreground gives the title color and the tint of the card
  "Special blocks drawn as callout cards, each (NAME ICON TITLE COLOR-FACE).
NAME is the block name in `#+begin_NAME', ICON and TITLE make the title
line, and the foreground of COLOR-FACE colors the card.")

(defvar me/org-special-block-skip '("src" "example" "export" "quote" "verse" "center" "comment") ;> block names that already have their own look, so `me/org-special-block-fontify' leaves them alone
  "Names of blocks (lower case) that do not get the `me/org-special-block' face.
Callout types are skipped too.")

(defvar me/org-callout-tint 0.12 ;> share of the type color in the card background; higher is stronger, 0.12 keeps the body text contrast
  "Share of the callout color mixed into the theme background, 0.0 to 1.0.
Run `me/org-callout-refresh-faces' after changing it.")

(defvar me/org-callout-padding 2 ;> columns of the default font between the left edge of a callout card and its text; the right fringe of an Org window is as wide, so the right padding of a card is the same
  "Left padding inside a callout card, in columns of the default font.
With `me/org-callout-right-padding' the right fringe of the window is as
wide, so the text of a card has the same room on both sides.
Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defvar me/org-callout-right-padding t ;> non-nil: the right fringe is the right padding of a callout card, so the dark fringe strips leave the window edges; nil keeps the strips and the card text runs to the right edge of the tint
  "Whether a callout card has a right padding.
Non-nil: the right fringe of an Org window is `me/org-callout-padding'
columns wide and takes the card's background on every row of a card, so the
card text is never at the edge of the tint; the fringes then sit next to the
text, between it and the margins, with the background of the text.  A fringe
is in one place only, so the dark strips at the window edges, which the
margins of `me/org-reading-margin' otherwise leave there, are gone.  Nil
brings the strips back and gives the card no right padding.
Set it with \\[eval-expression] and run `me/org-reading-retune'.")

(defvar me/org-callout-title-height 1.45 ;> height of the callout title relative to the body; org-modern also shrinks the block name by 0.8, so 1.45 (1.15 / 0.8) draws it larger than the body
  "Height of a callout title, relative to the block body.
Run `me/org-callout-refresh-faces' after changing it.")

(defun me/org-callout-face (name &optional title) ;> the face symbol of callout NAME: the body face, or the title face when TITLE is non-nil
  "Return the face symbol `me/org-callout-NAME', or `me/org-callout-NAME-title'."
  (intern (format "me/org-callout-%s%s" name (if title "-title" ""))))

(defun me/org-callout-refresh-faces (&rest _) ;> (re)define both faces of every callout type from the active theme; on `enable-theme-functions' and once when org loads
  "Define the body and title faces of every type in `me/org-callout-types'.
Do nothing until Org is loaded and a graphic display is in use.  The color
is the foreground of the type's color face, or the default foreground when
that is not a color; the background is `me/org-callout-tint' of it over the
default background.  Ignore its arguments so it can sit on
`enable-theme-functions'."
  (when (and (featurep 'org) (display-graphic-p))
    (require 'ansi-color) ;. defines the ansi-color-* faces the types name
    (require 'color)
    (let ((bg (face-attribute 'default :background))
          (fg (face-attribute 'default :foreground))
          (block-bg (face-background 'org-block nil t)))
      (make-face 'me/org-special-block)
      (set-face-attribute 'me/org-special-block nil :background (if (stringp block-bg) block-bg bg) :extend t) ;. only the background of `org-block': inheriting it would bring its fixed-pitch family into the prose
      (dolist (type me/org-callout-types)
        (let* ((name (car type))
               (c (face-attribute (nth 3 type) :foreground nil t))
               (color (if (stringp c) c fg))
               (tint (me/color-blend bg color me/org-callout-tint))
               (body (me/org-callout-face name))
               (head (me/org-callout-face name t)))
          (make-face body)
          (make-face head)
          (set-face-attribute body nil :background tint :extend t) ;. extend: the tint reaches the window edge, not only the end of the text
          (set-face-attribute head nil :inherit 'variable-pitch :foreground color :background tint
                              :weight 'bold :height me/org-callout-title-height :extend t))))
    (me/org-reading-refresh-fringes))) ;. the fringe remap holds the default background, which a theme switch changes

(defun me/org-callout-block-names () ;> the value for `org-modern-block-name': each callout begin line becomes its title, each end line becomes empty, other blocks stay as before
  "Return the `org-modern-block-name' alist for `me/org-callout-types'.
Each entry is (NAME BEGIN \"\"): BEGIN is the icon and title in the title
face, and the empty string replaces the whole `#+end_NAME'.  The final
`(t . t)' keeps every other block as `org-modern' draws it by default."
  (append (mapcar (lambda (type)
                    (list (nth 0 type)
                          (propertize (concat (nth 1 type) "  " (nth 2 type))
                                      'face (me/org-callout-face (nth 0 type) t))
                          ""))
                  me/org-callout-types)
          '((t . t))))

(defun me/org-block-fringe-width () ;> pixel width of the right fringe that pads a callout card and ends every block with a background at one edge, or nil when there is none (option off, terminal)
  "Return the width in pixels of the right fringe, or nil.
It is as wide as the left pad of a card, `me/org-callout-padding' columns of
the frame's default font.  Nil when `me/org-callout-right-padding' is nil and
on a terminal.  Defines the fringe bitmap `me/org-empty-fringe' the first time."
  (when (and me/org-callout-right-padding (display-graphic-p) (fboundp 'define-fringe-bitmap))
    (unless (fringe-bitmap-p 'me/org-empty-fringe)
      (define-fringe-bitmap 'me/org-empty-fringe [0] 1 8 '(top t))) ;. one empty row, as tall as the fringe cell: the fringe takes the background of the FACE of the display spec and nothing is drawn on it
    (round (* me/org-callout-padding (frame-char-width)))))

(defvar-local me/org-fringe-remap nil ;> cookie of the `fringe' face remap of this buffer, so `me/org-reading-setup' running again does not stack a second one
  "Cookie of `face-remap-add-relative' for the `fringe' face, or nil.")

(defun me/org-reading-remap-fringe (on) ;> give the fringes of the current buffer the background of the text when ON, so they are no visible band next to it; remove the remap when nil
  "Make the `fringe' face of the current buffer the `default' background when ON.
The remap is buffer-local and kept once, in `me/org-fringe-remap'; calling
this again replaces it, which is how a theme switch gives it the new color."
  (when me/org-fringe-remap
    (face-remap-remove-relative me/org-fringe-remap)
    (setq me/org-fringe-remap nil))
  (when on
    (setq me/org-fringe-remap
          (face-remap-add-relative 'fringe :background (face-background 'default nil t)))))

(defun me/org-reading-refresh-fringes (&rest _) ;> the fringe remap holds a color, so every Org buffer takes the new one after a theme switch
  "Redo the `fringe' remap of every Org buffer.  Ignore its arguments."
  (when (display-graphic-p)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (derived-mode-p 'org-mode)
          (me/org-reading-remap-fringe (and (me/org-block-fringe-width) t)))))))

(defun me/org-callout-strip-prefix (prefix) ;> PREFIX without the characters a card put in it (right fringe marker, left pad), so a second pass starts from what `org-indent' made
  "Return the string PREFIX without the characters that `me/org-callout-tint-prefixes' added.
Those carry the properties `me/org-block-fringe' and `me/org-callout-pad'."
  (apply #'concat
         (cl-loop for i below (length prefix)
                  unless (or (get-text-property i 'me/org-block-fringe prefix)
                             (get-text-property i 'me/org-callout-pad prefix))
                  collect (substring prefix i (1+ i)))))

(defun me/org-callout-tint-prefixes (beg end face) ;> [fix]: `org-indent' draws the prefix of every visual line in a face with no background, which left an untinted notch at the left of each wrapped line of a card; also pads every line of the card on both sides, so every card has the same inner inset
  "Pad and tint the line and wrap prefixes of the lines from BEG to before END.
Each prefix is a string that `org-indent' put on the line as a text
property, or the empty string when there is none.  It is copied, since
`org-indent' shares some of them, and put back on the whole line in this
order: the right fringe marker (when `me/org-block-fringe-width' is
non-nil), the indentation of the heading level as `org-indent' made it, with
no background so the card starts under its heading, then `me/org-callout-padding'
columns of space and whatever follows (a list indent), all with the
background of FACE.  The marker is a character whose `display' puts an empty
bitmap in the right fringe in the face FACE, so the fringe is the right
padding of the card; it takes no width in the text.  The marker and the pad
carry the properties `me/org-block-fringe' and `me/org-callout-pad': a
second pass removes them first, so neither is ever doubled, and an older tint
on the copy is replaced, so a theme switch shows the new one.  The
indentation of the level is the length of the prefix `org-indent' gives plain
text of the level, or nothing when `org-indent-mode' is off."
  (let ((bg (face-background face nil t))
        (fringe (me/org-block-fringe-width)))
    (when (stringp bg)
      (save-excursion
        (goto-char beg)
        (forward-line 0)
        (with-silent-modifications
          (while (< (point) end)
            (let* ((lb (point)) (le (min (1+ (line-end-position)) (point-max)))
                   (n (if (bound-and-true-p org-indent-mode) ;. what `org-indent' put in front of plain text of this level
                          (length (aref org-indent--text-line-prefixes (or (org-current-level) 0)))
                        0)))
              (dolist (prop '(line-prefix wrap-prefix))
                (let* ((old (get-text-property lb prop))
                       (base (me/org-callout-strip-prefix (if (stringp old) old "")))
                       (n (min n (length base)))
                       (head (substring base 0 n))
                       (face0 (and (> (length base) 0) (get-text-property 0 'face base)))
                       (tail (concat (propertize " " 'display (list 'space :width me/org-callout-padding)
                                                 'me/org-callout-pad t)
                                     (substring base n))))
                  (put-text-property
                   0 (length tail) 'face
                   (append (seq-remove (lambda (f) (eq (car-safe f) :background)) ;. drop the tint of an earlier pass
                                       (ensure-list face0))
                           (list (list :background bg)))
                   tail)
                  (put-text-property
                   lb le prop
                   (concat (and fringe (me/org-block-fringe-marker face)) head tail)))))
            (forward-line 1)))))))

(defun me/org-callout-indent-tint (&rest _) ;> [fix]: after `org-indent' sets the prefixes of a line it must tint them when the line is inside a callout card; font-lock may have run before it
  "Tint the prefixes `org-indent-set-line-properties' just set, inside a card.
After advice: that function moves point to the next line, so look at the
previous one.  Only the `face' text property is read, which costs nothing on
a line outside a card."
  (save-excursion
    (forward-line -1)
    (when-let* ((face (me/org-block-fringe-face (point)))
                ((string-prefix-p "me/org-callout-" (symbol-name face))))
      (me/org-callout-tint-prefixes (point) (line-beginning-position 2) face))))

(defconst me/org-block-fringe-faces '(org-block org-block-begin-line org-block-end-line me/org-special-block) ;> the faces of a block whose background reaches the window edge, outside a card: source, example and other special blocks and their begin and end lines
  "Faces that make `me/org-block-fringe-face' return them, on a line outside a card.")

(defun me/org-block-fringe-face (pos) ;> the one answer to "which background does the right fringe of this line take": the card face, a block face, or nil for every other line
  "Return the face whose background the right fringe of the line at POS takes, or nil.
POS is the start of the line (its newline, on an empty line).  Inside a
callout card that is the body face of the card.  Elsewhere it is the first face
of the `face' property that is in `me/org-block-fringe-faces' and has a
background and `:extend', so ordinary text, headings and tables get none."
  (let ((faces (flatten-tree (get-text-property pos 'face))))
    (if-let* ((c (seq-find (lambda (f) (and (symbolp f) (string-prefix-p "me/org-callout-" (symbol-name f)))) faces)))
        (intern (string-remove-suffix "-title" (symbol-name c)))
      (seq-find (lambda (f) (and (memq f me/org-block-fringe-faces) (facep f)
                                 (stringp (face-background f nil t))
                                 (eq (face-attribute f :extend nil t) t)))
                faces))))

(defun me/org-block-fringe-marker (face) ;> the character that puts an empty bitmap with the background of FACE in the right fringe; it takes no width in the text
  "Return a one-character string that fills the right fringe with the background of FACE.
Its `display' is a `right-fringe' spec with the empty bitmap, which Emacs draws
on every visual row of a line whose prefixes hold it.  It carries
`me/org-block-fringe', so a later pass finds it and never adds a second one."
  (propertize " " 'display (list 'right-fringe 'me/org-empty-fringe face) 'me/org-block-fringe t))

(defun me/org-block-fringe-mark-line () ;> set, replace or remove the right fringe marker of the line at point from the faces on it; both callers (indent advice and font-lock rule) end here, because either may run last
  "Give the line at point the right fringe marker its faces ask for.
In both prefixes, `line-prefix' and `wrap-prefix', the marker is the first
character.  The line gets one when `me/org-block-fringe-face' names a face (and
`me/org-block-fringe-width' is non-nil), a marker of another face is replaced
and one on a line that is no longer a block line is removed.  A line that
already has the right marker is not touched, which is what cards have from
`me/org-callout-tint-prefixes'."
  (let* ((lb (line-beginning-position)) (le (min (1+ (line-end-position)) (point-max)))
         (face (and (get-text-property lb 'face) (me/org-block-fringe-width) (me/org-block-fringe-face lb))))
    (dolist (prop '(line-prefix wrap-prefix))
      (let* ((old (get-text-property lb prop))
             (marked (and (stringp old) (> (length old) 0) (get-text-property 0 'me/org-block-fringe old))))
        (unless (or (not (or marked face))
                    (and marked (eq (nth 2 (get-text-property 0 'display old)) face)))
          (let ((new (concat (and face (me/org-block-fringe-marker face)) (if marked (substring old 1) old))))
            (with-silent-modifications
              (if (string-empty-p new)
                  (remove-text-properties lb le (list prop nil))
                (put-text-property lb le prop new)))))))))

(defun me/org-block-fringe-indent () ;> last step of the indent advice: the faces of the line may be known already, and then the prefixes `org-indent' just made need the marker back
  "Mark the line that `org-indent-set-line-properties' just set the prefixes of.
After advice step: that function moves point to the next line, so look at the
previous one."
  (save-excursion
    (forward-line -1)
    (me/org-block-fringe-mark-line)))

(defvar-local me/org-list-width-cache nil ;> measured pixel widths for `me/org-list-lead-width', per text scale and prose font; the same few strings repeat on every list line
  "Hash table of strings and their pixel width in this buffer, or nil.")

(defun me/org-list-lead-width (lb indentation) ;> pixel width of the text from the line start LB to the column INDENTATION, as it is drawn
  "Return the pixel width of the text of the line at LB up to column INDENTATION.
A list bullet that `org-modern' draws as another string is measured as that
string, so the result is the same whether font-lock has run or not.  The
width is cached for the text scale and prose font in use."
  (let* ((text (buffer-substring-no-properties
                lb (save-excursion (goto-char lb) (move-to-column indentation) (point))))
         (bullet (and (bound-and-true-p org-modern-mode)
                      (string-match "\\`[ \t]*\\([-+*]\\)[ \t]" text)
                      (alist-get (aref text (match-beginning 1)) org-modern-list)))
         (key (list text-scale-mode-amount me/prose-font-applied text)))
    (when bullet
      (setq text (replace-match bullet t t text 1)))
    (unless me/org-list-width-cache
      (setq me/org-list-width-cache (make-hash-table :test #'equal)))
    (or (gethash key me/org-list-width-cache)
        (puthash key (string-pixel-width text (current-buffer)) me/org-list-width-cache))))

(defvar-local me/org-heading-x-cache nil ;> pixel x of the text of a heading and the aligned indent prefixes, per level, text scale and prose font; `me/org-reading-retune' and `me/org-reading-refit' empty it
  "Hash table for `me/org-heading-text-x' and `me/org-indent-aligned-prefix', or nil.")

(defun me/org-heading-text-x (level) ;> pixel x where the text of a heading of LEVEL starts, from the left edge of the text area, as the heading is drawn; nil when it cannot be measured
  "Return the pixel x of the text of a heading of LEVEL, or nil.
Measure the nearest heading of that level on the line of point or before it,
fontified, so the hidden stars and the folding mark of `org-modern' count as
they look: the width of the `org-indent' prefix of a heading of that level,
plus the width of the line from its start to the first character after the
stars and the space.  Cached for the text scale and prose font in use.
Return nil with no graphic display, for level 0, and when no heading of that
level is found; the caller then leaves the prefixes of `org-indent' alone."
  (when (and (display-graphic-p) (integerp level) (> level 0)
             (vectorp org-indent--heading-line-prefixes))
    (unless me/org-heading-x-cache
      (setq me/org-heading-x-cache (make-hash-table :test #'equal)))
    (let ((key (list 'x level text-scale-mode-amount me/prose-font-applied)))
      (or (gethash key me/org-heading-x-cache)
          (save-excursion
            (save-restriction
              (widen)
              (end-of-line) ;. a backward search finds only a match that ends before its start, so from the start of a heading line that line itself is missed: the first heading of a level, with a cold cache, would stay unaligned
              (when (re-search-backward (format "^\\*\\{%d\\} " level) nil t)
                (let ((beg (point)) (end (match-end 0)))
                  (font-lock-ensure beg (line-end-position)) ;. org-modern puts the star and the heading face on at fontification
                  (let ((text (buffer-substring beg end)))
                    (remove-text-properties 0 (length text) '(line-prefix nil wrap-prefix nil) text) ;. the prefix is counted once, from the vector below, not from the buffer
                    (puthash key (+ (string-pixel-width (or (aref org-indent--heading-line-prefixes level) "") (current-buffer))
                                    (string-pixel-width text (current-buffer)))
                             me/org-heading-x-cache))))))))))

(defun me/org-indent-fit-prefix (prefix pixels) ;> copy of PREFIX with the same characters whose last one is stretched or shrunk so the whole prefix is PIXELS wide
  "Return a copy of PREFIX that is PIXELS wide as drawn, with the same number of characters.
The correction is a `(space :width N)' display property on the last
character, so `org-table-wrap' and `me/org-callout-tint-prefixes', which read
the prefix as characters, see what `org-indent' made.  N is never negative."
  (if (zerop (length prefix))
      prefix
    (let* ((head (substring prefix 0 -1))
           (tail (substring prefix -1))
           (n (max 0 (- pixels (if (zerop (length head)) 0 (string-pixel-width head (current-buffer)))))))
      (put-text-property 0 1 'display (list 'space :width (list n)) tail)
      (concat head tail))))

(defun me/org-indent-aligned-prefix (kind level x) ;> the prefix `org-indent' gives KIND (`body' or `wrap') at LEVEL, made X pixels wide; built once per level, text scale and prose font
  "Return the prefix of KIND at heading LEVEL made X pixels wide, cached.
KIND `body' is the `line-prefix' of a text line; KIND `wrap' is the
`wrap-prefix' of a heading line (its prefix, the stars, one space).  The
string is shared by every line, so callers `concat' it and never change it."
  (let ((key (list kind level text-scale-mode-amount me/prose-font-applied)))
    (or (gethash key me/org-heading-x-cache)
        (puthash key
                 (me/org-indent-fit-prefix
                  (if (eq kind 'body)
                      (aref org-indent--text-line-prefixes level)
                    (org-add-props (concat (aref org-indent--heading-line-prefixes level)
                                           (make-string level ?*) " ")
                        nil 'face 'org-indent))
                  x)
                 me/org-heading-x-cache))))

(defun me/org-indent-align-line (level heading) ;> body text starts at the x of its heading's text, and a wrapped heading under its title, by correcting the `org-indent' prefixes of the previous line
  "Align the prefixes `org-indent-set-line-properties' just set on the line at point.
Body line of LEVEL 1 or more: both prefixes start with the prefix of that
level made as wide as the text of its heading (`me/org-heading-text-x').
Heading line: only the `wrap-prefix' is made that wide, so the later visual
lines of a long title start under the title.  HEADING is non-nil for a
heading line.  Do nothing for level 0, an inline task, with no graphic
display or when the heading width cannot be measured."
  (when-let* (((and (integerp level) (> level 0) (not (eq heading 'inlinetask))))
              (x (me/org-heading-text-x level))
              (lb (line-beginning-position))
              (le (line-beginning-position 2))
              (wrap (get-text-property lb 'wrap-prefix)))
    (with-silent-modifications
      (if heading
          (put-text-property lb le 'wrap-prefix (me/org-indent-aligned-prefix 'wrap level x))
        (let* ((line (get-text-property lb 'line-prefix))
               (fixed (me/org-indent-aligned-prefix 'body level x))
               (n (length line)))
          (put-text-property lb le 'line-prefix fixed)
          (when (and (stringp wrap) (>= (length wrap) n))
            (put-text-property lb le 'wrap-prefix (concat fixed (substring wrap n)))))))))

(defun me/org-indent-decorate-line (level indentation &optional heading) ;> the one advice on `org-indent-set-line-properties': align the indent with the heading text, indent list lines, then pad and tint card lines, in that order
  "Decorate the line `org-indent-set-line-properties' just set the prefixes of.
After advice: that function moves point to the next line, so look at the
previous one.  Step zero: `me/org-indent-align-line' lines the body text up
with the text of its heading.  First step: when the line is a list line, add
`me/org-list-indent' columns of space to its line prefix, and give its wrap
prefix the same space plus the measured pixel width of the text before the
item body (`me/org-list-lead-width'), so a wrapped line starts under the
text above it and not under the fixed-pitch columns `org-indent' counts.
Second step: `me/org-callout-indent-tint' pads and tints the line when it is
inside a callout card, so the list indent is tinted too.  A list line is an
item line, or an indented line inside an item: a plain \"indentation > 0\"
test would also shift the code lines of a source block that sit next to
unindented ones.  HEADING is non-nil for a heading line, which is never a
list line."
  (save-excursion
    (forward-line -1)
    (me/org-indent-align-line level heading) ;. before the list step, which builds on the prefix as aligned
    (when (and (null heading)
               (or (org-at-item-p) (and (> indentation 0) (org-in-item-p))))
      (let* ((lb (point)) (le (line-beginning-position 2))
             (pad (propertize " " 'display (list 'space :width me/org-list-indent)))
             (line (let ((l (get-text-property lb 'line-prefix))) (if (stringp l) l "")))
             (wrap (get-text-property lb 'wrap-prefix)))
        (with-silent-modifications
          (put-text-property lb le 'line-prefix (concat line pad)) ;. `concat' makes a new string, so the vector `org-indent' shares is never changed
          (put-text-property
           lb le 'wrap-prefix
           (if (display-graphic-p)
               (concat line pad (propertize " " 'display (list 'space :width (list (me/org-list-lead-width lb indentation)))))
             (concat (if (stringp wrap) wrap "") pad)))))))
  (me/org-callout-indent-tint) ;. second, so the list indent inside a card is tinted
  (me/org-block-fringe-indent)) ;. last: the right fringe marker of the other blocks goes in front of the prefix as every earlier step left it

(defun me/org-callout-fontify (limit) ;> font-lock matcher: put the card face on a whole callout block, begin line to end line
  "Face the next callout block that begins before LIMIT; return t when one began.
Search for `#+begin_NAME' of a type in `me/org-callout-types', find its
`#+end_NAME' (past LIMIT if need be), and prepend the type's body face to
the text between, so its background wins over the one Org puts on blocks.
Mark the text `font-lock-multiline' so a partial refontification covers the
whole block.  Do nothing for a type whose face is not defined, which is the
case off a graphic display."
  (let ((case-fold-search t))
    (when (re-search-forward
           (format "^[ \t]*#\\+begin_\\(%s\\)[ \t]*$"
                   (regexp-opt (mapcar #'car me/org-callout-types)))
           limit t)
      (let* ((name (downcase (match-string-no-properties 1)))
             (beg (match-beginning 0))
             (face (me/org-callout-face name))
             (end (save-excursion
                    (when (re-search-forward
                           (format "^[ \t]*#\\+end_%s[ \t]*$" (regexp-quote name)) nil t)
                      (min (1+ (match-end 0)) (point-max))))))
        (when (and end (facep face))
          (add-face-text-property beg end face)
          (put-text-property beg end 'font-lock-multiline t)
          (me/org-callout-tint-prefixes beg end face))) ;. the other half of the tint: `org-indent' may already have set the prefixes
      t)))

(defun me/org-special-block-fontify (limit) ;> font-lock matcher: the body of a special block that is not a callout and not a block Org already draws gets the block background
  "Face the next special block that begins before LIMIT; return t when one began.
Search for `#+begin_NAME' whose NAME is neither a callout type nor in
`me/org-special-block-skip', find its `#+end_NAME', and append the face
`me/org-special-block' to the lines between them, so the body reads as part of
the block like source code does and keeps the prose font.  The begin and end
lines are not touched.  Mark the text `font-lock-multiline'.  Do nothing for a
block whose end is missing, or while the face is not defined (no graphic
display)."
  (let ((case-fold-search t) done)
    (while (and (not done)
                (re-search-forward "^[ \t]*#\\+begin_\\([^ \t\n]+\\).*$" limit t))
      (let ((name (downcase (match-string-no-properties 1))) (bstart (match-beginning 0)) (body (min (1+ (match-end 0)) (point-max))))
        (unless (or (member name me/org-special-block-skip)
                    (assoc name me/org-callout-types))
          (when-let* (((facep 'me/org-special-block))
                      (end (save-excursion
                             (when (re-search-forward (format "^[ \t]*#\\+end_%s[ \t]*$" (regexp-quote name)) nil t)
                               (match-beginning 0)))))
            (when (< body end)
              (add-face-text-property body end 'me/org-special-block 'append)
              (put-text-property bstart end 'font-lock-multiline t))
            (setq done t)))))
    done))

(defun me/org-block-fringe-fontify (limit) ;> font-lock matcher, last of the list: the faces of a block line are known only after the rules above, so the right fringe marker of every line up to LIMIT is set or removed here
  "Mark the lines from point to LIMIT with `me/org-block-fringe-mark-line'; return nil.
Visit every line that starts before LIMIT, with the faces of the rules before
this one on it.  Point ends at LIMIT and the value is nil, so font-lock does
not call it again for the same region."
  (forward-line 0)
  (while (< (point) limit)
    (me/org-block-fringe-mark-line)
    (forward-line 1))
  (goto-char limit)
  nil)

(defvar me/org-heading-label-scale 0.75 ;> size of the labels on a heading (todo keyword, priority, cookie, tag) as a fraction of the heading size; 1.0 draws them as large as the title; run `me/org-reading-retune' after a change
  "Fraction of the heading height at which `org-modern' draws its labels on a heading line.
`org-modern' sizes a label at 0.8 of the body text on every heading, while its
background fills the heading row, so a label on a level 1 heading is a tall box
around small text.  The rule `me/org-heading-label-fontify' makes it
the heading height times this value, and never less than the body size.")

(defun me/org-label-face-p (face) ;> non-nil when FACE, a value of the `face' property, is or inherits `org-modern-label'
  "Return non-nil when FACE is, or inherits from, the face `org-modern-label'.
FACE is a face name, a list of faces or a property list that has `:inherit',
as in the `face' text property.  The todo, done, priority and tag faces of
`org-modern' inherit it, and so does the list `(FACE org-modern-label)' that
it puts on a label with a user face."
  (cond ((eq face 'org-modern-label) t)
        ((and face (symbolp face) (facep face)) (me/org-label-face-p (face-attribute face :inherit nil)))
        ((keywordp (car-safe face)) (me/org-label-face-p (plist-get face :inherit)))
        ((consp face) (seq-some #'me/org-label-face-p face))))

(defun me/org-heading-label-height (level) ;> the `:height' of a label on a heading of LEVEL, or nil when the label keeps the size of `org-modern'
  "Return the height that a label on a heading of LEVEL gets, or nil for none.
It is the float `:height' of the face `org-level-N' of that level (1.0 when it
is not a float) times `me/org-heading-label-scale'.  The label face keeps its
own 0.8, so the text is that fraction of this value above the body size.  A
value of 1.0 or less changes nothing, so it returns nil."
  (let* ((h (face-attribute (intern (format "org-level-%d" (1+ (mod (1- level) 8)))) :height nil t)) ;. Org cycles its eight level faces
         (scaled (* (if (floatp h) h 1.0) me/org-heading-label-scale)))
    (and (> scaled 1.0) scaled)))

(defun me/org-heading-label-fontify (limit) ;> font-lock matcher: the labels of the next heading line scale with the heading
  "Scale the labels of the next heading line that begins before LIMIT; return t when one was visited.
On every stretch of the line whose `face' is or inherits `org-modern-label',
prepend the face `(:height H)', H being `me/org-heading-label-height' of the
heading level.  Labels outside heading lines are not touched.  The rule has
to run after the keywords of `org-modern', which set those faces.  It does:
`org-modern-mode' adds its keywords at the front of `font-lock-keywords' and
`me/org-reading-setup' adds this list at the end."
  (when (re-search-forward "^\\(\\*+\\) .*$" limit t)
    (when-let* ((h (me/org-heading-label-height (- (match-end 1) (match-beginning 1)))))
      (let ((pos (match-beginning 0)) (end (match-end 0)))
        (while (< pos end)
          (let ((next (next-single-property-change pos 'face nil end)))
            (when (me/org-label-face-p (get-text-property pos 'face))
              (add-face-text-property pos next (list :height h)))
            (setq pos next)))))
    t))

(defvar me/org-reading-font-lock-keywords ;> font-lock rules of the reading view: gaps around list items and headings, and the callout cards
  '(("^\\(?:[ \t]*\\(?:[-+]\\|[0-9]+[.)]\\)\\|[ \t]+\\*\\) .*\\(\n\\)" ;. a list item line, `*' bullets only when indented; match 1 is its newline
     (1 (list 'face nil 'line-spacing me/org-list-item-gap))) ;. evaluated at fontification time, so a changed variable applies after `font-lock-flush'
    (me/org-match-newline-before-item
     (0 (list 'face nil 'line-spacing me/org-list-item-gap))) ;. the room above the first item of a list, as large as between items
    ("^\\(\\*+\\) .*\\(\n\\)" ;. a heading line; match 1 is its stars, match 2 its newline
     (2 (list 'face nil 'me/org-gap (me/org-gap-string (me/org-heading-gap-at me/org-heading-gap-below (- (match-end 1) (match-beginning 1))) (match-beginning 2))))) ;. the spacer row under the heading, by level; `me/org-gap' acts as `display' (see `me/org-reading-setup')
    (me/org-match-newline-before-heading
     (0 (list 'face nil 'me/org-gap (me/org-gap-string (me/org-heading-gap-at me/org-heading-gap-above (save-excursion (goto-char (me/org-heading-after (match-end 0))) (skip-chars-forward "*"))) (match-beginning 0))))) ;. the spacer row above the heading, by level; after the rule above, so it wins on a newline that two rules match
    (me/org-match-heading-drawer
     (0 (list 'face nil 'invisible 'me/org-drawer 'font-lock-multiline t))) ;. the heading property drawers take no row; `font-lock-multiline' refontifies the whole drawer after an edit inside it
    (me/org-heading-label-fontify) ;. after the keywords of org-modern, which set the label faces: `font-lock-add-keywords' puts them at the front and this list goes to the end
    (me/org-callout-fontify) ;. the callout card face, added after Org's own block faces so its background wins
    (me/org-special-block-fontify) ;. the block background of the other special blocks, which Org leaves bare
    (me/org-block-fringe-fontify)) ;. last: the right fringe of every block with a background, from the faces the rules above left
  "Font-lock rules of the Org reading view.
They give list items and headings their gaps, callout blocks their card
and other special blocks their background.  List items get a
`line-spacing' value; headings get a spacer row above and under them, the
property `me/org-gap', and the labels on them the size of the heading.
A later rule wins on a newline that two rules match.")

(defun me/org-reading-apply-margins () ;> side margins for the current Org buffer and for every window that shows it; the fringes sit next to the text and the right one pads the callout cards, or stay at the window edge when `me/org-callout-right-padding' is nil
  "Give the current buffer and its windows the margins of `me/org-reading-margin'.
With `me/org-callout-right-padding' the layout is margin, fringe, text,
fringe, margin: the right fringe is `me/org-block-fringe-width' pixels wide
and holds the right padding of the callout cards, and the `fringe' face is
the background of the text, so the fringes show no band.  Without it the
fringe is put at the window edge, outside the margins, so the dark fringe
strip stays at the border and the empty margin sits between it and the text.
The buffer-local variables cover every later display of the buffer
and a split of its window; the loop covers the windows that show it now."
  (let ((fringe (me/org-block-fringe-width)))
    (setq-local left-margin-width me/org-reading-margin ;. display margins, not the fringe (kept for indicators) and not a `line-prefix' (which would clash with the indent prefixes)
                right-margin-width me/org-reading-margin
                left-fringe-width nil ;. the frame's width
                right-fringe-width fringe ;. nil: the frame's width, with the strip layout
                fringes-outside-margins (null fringe)) ;. margin, fringe, text with the card padding; fringe, margin, text otherwise, which puts the dark strip at the window edge
    (me/org-reading-remap-fringe (and fringe t))
    (dolist (win (get-buffer-window-list nil nil t))
      (set-window-margins win me/org-reading-margin me/org-reading-margin)
      (set-window-fringes win nil fringe (null fringe))))) ;. nil widths keep the frame's fringe width; the last argument is OUTSIDE-MARGINS, for a window that shows the buffer already

(defun me/org-reading-retune () ;> tune live: apply the spacing variables to every Org buffer without reloading
  "Apply `me/org-line-spacing' and the gap variables to all Org buffers.
The gap variables are `me/org-heading-gap-above' and `me/org-heading-gap-below'
(spacer rows) and `me/org-list-item-gap' (a `line-spacing' value); `me/org-list-indent', `me/org-callout-padding'
and `me/org-reading-margin' are applied too.
Set a variable with \\[eval-expression], then run this command.  Each Org
buffer gets its `line-spacing' and its side margins back, is refontified so
the gaps and the card padding are computed again, has its indent redone when
`org-indent-mode' is on (the list indent is set there), and has its header
grid redrawn unless the raw header is shown."
  (interactive)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'org-mode)
        (setq-local line-spacing me/org-line-spacing)
        (setq me/org-heading-x-cache nil) ;. the heading text x and the aligned prefixes are measured again
        (me/org-reading-apply-margins) ;. before the refontify and the redraws: they measure the narrower text area
        (when (bound-and-true-p org-indent-mode)
          (org-indent-indent-buffer)) ;. the list indent has no marker to find again, so the prefixes are set from scratch
        (font-lock-flush)
        (unless me/org-header--raw
          (me/org-header-draw))))))

(defvar me/org-compact-heading-heights '((0 . 1.3) (1 . 1.15) (t . 1.0)) ;> (level . height) of the headings in task lists, relative to the body; 0 is the #+TITLE; replaces the reading scale of `modus-themes-headings'
  "Heading sizes in the Org files under the agenda directory.
Each entry is (LEVEL . HEIGHT), HEIGHT a factor of the body size; key 0 is
the document title and `t' every level without an entry.  Applied by
`me/org-compact-setup' when the buffer is opened.")

(defvar me/org-compact-line-spacing 0.15 ;> `line-spacing' of task lists; the reading view's 0.35 spreads a list of one-line items over twice the rows
  "`line-spacing' of the Org files under the agenda directory.")

(defvar me/org-compact-gap-above '((1 . 0.9) (t . 0.15)) ;> room above a heading in task lists: a break between top-level groups, none between tasks
  "`me/org-heading-gap-above' in the Org files under the agenda directory.")

(defvar me/org-compact-gap-below '((t . 0)) ;> no room under a heading in task lists: a task is a heading, not a section title
  "`me/org-heading-gap-below' in the Org files under the agenda directory.")

(defvar-local me/org-hide-drawers t ;> nil keeps the heading property drawers of this buffer visible from the start; task lists set it, their properties are data to read
  "Non-nil when `me/org-reading-setup' hides the property drawers under headings.
`me/org-reading-toggle-drawers' still shows or hides them afterwards.")

(defun me/org-compact-file-p () ;> non-nil in an Org file under agenda/: inbox, home, work and the other task lists
  "Return non-nil when the current buffer visits a file under the agenda directory.
Those files are lists of tasks, one heading each, and not documents to
read, so `me/org-reading-setup' gives them the compact profile."
  (and buffer-file-name
       (file-in-directory-p buffer-file-name (me/org-file "agenda"))))

(defun me/org-compact-setup () ;> buffer-local compact profile of the reading view for task lists: small headings, tight lines
  "Set the heading sizes and spacing of the current buffer for a task list.
Make the spacing variables of the reading view buffer-local with the
`me/org-compact-' values, so `me/org-reading-retune' keeps them, keep the
property drawers visible (`me/org-hide-drawers'), and remap
each `org-level-N' face and `org-document-title' to the height in
`me/org-compact-heading-heights'.  Labels on heading lines keep the size of
`org-modern'."
  (setq-local me/org-line-spacing me/org-compact-line-spacing
              me/org-heading-gap-above me/org-compact-gap-above
              me/org-heading-gap-below me/org-compact-gap-below
              me/org-heading-label-scale 0 ;. `me/org-heading-label-height' reads the global face height, which the remap below does not change; 0 leaves the labels at the size of org-modern
              me/org-hide-drawers nil) ;. the properties of a task (links, ids, dates) are what the list is read for
  (let ((spec (if (eq org-fold-core-style 'text-properties) 'org-fold-drawer 'org-hide-drawer))) ;. the spec Org folds drawers with, as in `me/org-reading-drawer-ellipsis'
    (when (org-fold-core-folding-spec-p spec)
      (org-fold-core-set-folding-spec-property spec :visible t))) ;. Org folds drawers at startup, on TAB and on many other commands; a visible spec keeps the folds but draws their text, buffer-local
  (dolist (level '(0 1 2 3 4 5 6 7 8))
    (let* ((face (if (= level 0) 'org-document-title (intern (format "org-level-%d" level))))
           (h (face-attribute face :height nil t))
           (target (me/org-heading-gap-at me/org-compact-heading-heights level)))
      (face-remap-add-relative face :height (/ target (if (floatp h) h 1.0)))))) ;. a relative float height multiplies the face's own, so divide by it; the theme's heights are the same in every theme (`modus-themes-headings')

(defun me/org-reading-setup () ;> buffer-local reading view for every Org buffer: soft wrap, no line numbers, airy lines
  "Set up the current Org buffer for reading.
Turn on `visual-line-mode', turn off `display-line-numbers-mode', add
extra space between lines and, when `me/prose-font-applied' is set, turn
on `variable-pitch-mode' and cancel the prose scale on `fixed-pitch', so
tables and code keep the editor size.  Run from `org-mode-hook'."
  (when (me/org-compact-file-p)
    (me/org-compact-setup)) ;. first: the spacing below reads the buffer-local values it sets
  (visual-line-mode 1) ;. wraps at word boundaries; also sets truncate-lines to nil, which beats the global t
  (display-line-numbers-mode -1) ;. the gutter sits next to prose; global-display-line-numbers-mode stays on elsewhere
  (setq-local line-spacing me/org-line-spacing) ;. fraction of the line height, so it follows the font size
  (when me/prose-font-applied
    (variable-pitch-mode 1) ;. buffer-local remap of default to variable-pitch; Modus keeps tables and code on fixed-pitch
    (face-remap-add-relative 'fixed-pitch :height (/ 1.0 me/prose-font-scale))) ;. a relative height multiplies the remapped default (130 x 1.05), so divide it back; buffer-local, other buffers keep fixed-pitch at 1.0
  (add-hook 'text-scale-mode-hook #'me/org-reading-refit nil t) ;. `text-scale-adjust' changes glyph widths without resizing any window, so nothing else would refit the tables
  (add-to-list (make-local-variable 'font-lock-extra-managed-props) 'line-spacing) ;. font-lock then removes the property when it refontifies, so text that stops being a heading or list item loses its gap
  (add-to-list 'font-lock-extra-managed-props 'me/org-gap) ;. the same for the heading spacer rows; the list is buffer-local since the line above
  (setq-local char-property-alias-alist ;. `me/org-gap' acts as `display' in this buffer, so font-lock can own the spacer rows without touching the `display' property that Org and other packages set
              (cons (cons 'display (append (cdr (assq 'display char-property-alias-alist)) '(me/org-gap)))
                    (assq-delete-all 'display (copy-alist char-property-alias-alist)))) ;. a real `display' property on the same newline wins over the alias; other aliases and an existing `display' entry are kept
  (when me/org-hide-drawers
    (add-to-invisibility-spec 'me/org-drawer) ;. the heading property drawers (`me/org-match-heading-drawer') are invisible, with no ellipsis
    (me/org-reading-drawer-ellipsis t)) ;. and Org's own fold of the same drawers draws none either
  (add-hook 'post-command-hook #'me/org-drawer-post-command nil t) ;. point never rests in a hidden drawer
  (add-hook 'font-lock-extend-region-functions #'me/org-font-lock-extend-to-previous-line nil t) ;. a new heading refontifies the line above it, which holds its gap
  (font-lock-add-keywords nil me/org-reading-font-lock-keywords 'append) ;. the list item and heading gaps; appended, so Org's own rules run first
  (add-hook 'window-size-change-functions #'me/org-image-refit nil t) ;. a resized window changes the width and height limit of its inline images
  (add-hook 'post-command-hook #'me/org-header-post-command nil t) ;. shows the raw header while point is in it and brings the grid back after
  (add-hook 'after-revert-hook #'me/org-header-draw nil t) ;. revert-buffer replaces the text, which drops the overlays
  (me/org-reading-apply-margins) ;. before the header grid, whose value column is measured in the window
  (me/org-header-draw)) ;. the grid is there from the first display

(defun me/org-reading-refit () ;> [fix]: after a text scale change the table wrap is still the one computed for the old glyph width, so tables overflow and wrap again
  "Redo the wrapped tables of the current Org buffer after a short idle time.
Run from the buffer-local `text-scale-mode-hook', as the package does for a
window resize.  Redraw the header grid too, unless its raw text is shown, and
redo the indent so the wrap prefix of list lines is measured again."
  (unless me/org-header--raw
    (me/org-header-draw)) ;. the value column is measured in pixels, so a new glyph width moves it
  (setq me/org-heading-x-cache nil) ;. a new glyph width moves the heading text x too
  (me/org-reading-apply-margins) ;. the right fringe is as wide as the left pad of a card, which is measured again
  (when (and (derived-mode-p 'org-mode) (bound-and-true-p org-indent-mode))
    (org-indent-indent-buffer)) ;. the wrap prefix of a list line is a measured pixel width (`me/org-indent-decorate-line')
  (when (and (derived-mode-p 'org-mode) (bound-and-true-p org-table-wrap-mode))
    (setq me/org-table-wrap--layout nil) ;. a refit is asked for on purpose (text scale, retune), so the next pass must run
    (org-table-wrap--window-size-changed nil)))

(defvar-local me/org-drawer--last-point nil ;> point after the previous command, to tell which way point moved into a hidden drawer
  "Point after the last command in this buffer, or nil before the first one.")

(defun me/org-drawer-post-command () ;> [fix]: a row that begins with hidden text starts at that text, so C-n or C-a on the line under a heading puts point at the start of its hidden drawer, and typing there breaks the drawer
  "Move point out of a hidden heading property drawer, after each command.
Go to the end of the drawer when point is at its start or moved forward, and
to the end of the heading line when it moved backward from the line under
it.  Run from `post-command-hook', where the buffer-local hook is added by
`me/org-reading-setup'."
  (when (and (me/org-drawers-hidden-p) (eq (get-text-property (point) 'invisible) 'me/org-drawer))
    (let ((beg (previous-single-property-change (1+ (point)) 'invisible nil (point-min)))
          (end (next-single-property-change (point) 'invisible nil (point-max))))
      (goto-char (if (and (> (point) beg) me/org-drawer--last-point (< (point) me/org-drawer--last-point)) (1- beg) end)))) ;. the start of the drawer is where a row under it starts, so it always means the line after the drawer
  (setq me/org-drawer--last-point (point)))

(defun me/org-reading-drawer-ellipsis (hide) ;> [fix]: Org's own fold of a drawer draws its ellipsis even where the text is also hidden by `me/org-drawer', so a hidden drawer would still leave a mark
  "Turn the ellipsis of Org's fold of drawers off when HIDE is non-nil, back on otherwise.
Do it for this buffer only: the folding specs are buffer-local.  The spec is
the one Org picks for drawers, which depends on `org-fold-core-style'."
  (let ((spec (if (eq org-fold-core-style 'text-properties) 'org-fold-drawer 'org-hide-drawer)))
    (when (org-fold-core-folding-spec-p spec)
      (org-fold-core-set-folding-spec-property
       spec :ellipsis (unless hide (if (and (stringp org-ellipsis) (not (equal "" org-ellipsis))) org-ellipsis "..."))))))

(defun me/org-reading-toggle-drawers () ;> show or hide the heading property drawers of this buffer, for the moments when a property has to be read
  "Toggle the display of the property drawers under headings in this buffer.
Hidden, they take no row.  Shown, Org draws and folds them as it always
does.  The gaps around the headings are computed again, because they depend
on it.  The drawer at the top of the file is the header grid's and is not
affected."
  (interactive)
  (if (me/org-drawers-hidden-p)
      (remove-from-invisibility-spec 'me/org-drawer)
    (add-to-invisibility-spec 'me/org-drawer))
  (me/org-reading-drawer-ellipsis (me/org-drawers-hidden-p))
  (font-lock-flush) ;. the gap above a heading is put on another newline when the drawer is hidden
  (message "Heading drawers %s" (if (me/org-drawers-hidden-p) "hidden" "shown")))

(defvar me/org-header-hidden-keys '("startup") ;> lower-case keyword names whose line takes no space in the header grid
  "Keywords at the top of an Org file that the header grid hides.")

(defvar me/org-header-labels '(("filetags" . "tags")) ;> (keyword . label), keyword in lower case; a keyword not listed is its own label
  "Labels the header grid shows in place of a keyword name.")

(defvar me/org-header-date-format "%d %b %Y" ;> `format-time-string' format for a header value that is exactly YYYY-MM-DD
  "Format of a header date value; the month name follows the locale.")

(defvar me/org-header-gap 2 ;> space between the widest label and the value column, in default character widths
  "Width of the gap between the label column and the value column.")

(defface me/org-header-label '((t :inherit (shadow fixed-pitch))) ;> dim label of the header grid, in the editor font so it lines up with the chips
  "Face of the labels in the Org document header grid."
  :group 'org-faces)

(defface me/org-header-value '((t :inherit (variable-pitch default))) ;> one look for every header value; Org gives `#+date:' a bright proportional face and an unknown key a dim fixed one
  "Face of the values in the Org document header grid."
  :group 'org-faces)

(defvar-local me/org-header--raw nil ;> non-nil while the raw header text is shown for editing
  "Non-nil when the header of this buffer is drawn as raw Org text.")

(defvar-local me/org-header--last-point nil ;> point after the previous command, so only a real move reveals the raw header
  "Point after the last command, or nil before the first one.")

(defvar-local me/org-header--timer nil ;> idle timer that brings the grid back after point left the header
  "Pending timer that redraws the header grid, or nil.")

(defvar me/org-header-link-map ;> clicking a drawn header link opens it, as the same link opens in the body
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'me/org-header-open-link)
    (define-key map [mouse-2] #'me/org-header-open-link)
    map)
  "Keymap of a link drawn in the Org document header.")

(defun me/org-header--drawer-end () ;> position after the property drawer that opens the buffer, nil when there is none
  "Return the position after the top property drawer, or nil.
Look from the start of the widened buffer."
  (save-excursion
    (goto-char (point-min))
    (when (looking-at-p "[ \t]*:PROPERTIES:[ \t]*$")
      (when (re-search-forward "^[ \t]*:END:[ \t]*$" nil t)
        (forward-line 1)
        (point)))))

(defun me/org-header-bounds () ;> (BEG . END) of the drawer and keyword lines that open the buffer, nil when no keyword line is there
  "Return the header region of the current buffer as (BEG . END), or nil.
The header is an optional property drawer followed by consecutive
`#+key:' lines.  A drawer alone is not a header."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (or (me/org-header--drawer-end) (point-min)))
      (let ((seen nil))
        (while (looking-at-p "#\\+[A-Za-z_]+:")
          (setq seen t)
          (forward-line 1))
        (and seen (cons (point-min) (point)))))))

(defun me/org-header-clear () ;> drop every overlay of the header grid, which shows the raw text again
  "Delete the header grid overlays of the current buffer."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'me/org-header t)))

(defun me/org-header--ov (beg end &rest props) ;> one grid overlay: tagged for `me/org-header-clear' and gone when its text is
  "Return an overlay over BEG..END holding the property list PROPS."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'me/org-header t)
    (overlay-put ov 'evaporate t)
    (while props
      (overlay-put ov (pop props) (pop props)))
    ov))

(defun me/org-header--link-string (text target raw) ;> the drawn form of a header link: description only, in the link face, clickable
  "Return TEXT as a clickable link display string for TARGET.
RAW is the link as written; the click handler reads it back."
  (propertize text 'face '(org-link me/org-header-value) 'mouse-face 'highlight 'help-echo target
              'me/org-header-link raw 'keymap me/org-header-link-map))

(defun me/org-header--draw-line (entry px) ;> the overlays of one `#+key: value' line; PX is the pixel x of the value column
  "Draw the header line described by ENTRY with its value at pixel PX.
ENTRY is (NAME LINE-BEG COLON-END WS-END VAL-BEG VAL-END LINE-END)."
  (pcase-let ((`(,name ,lb ,colon-end ,ws-end ,vb ,ve ,le) entry))
    (cond
     ((member name me/org-header-hidden-keys)
      (me/org-header--ov lb (min (1+ le) (point-max)) 'invisible t))
     ((equal name "title")
      (me/org-header--ov lb ws-end 'invisible t))
     (t
      (me/org-header--ov lb (+ lb 2) 'invisible t) ;. org-modern hides the `#+' with a text property; this keeps it hidden when that is off
      (me/org-header--ov (+ lb 2) colon-end
                         'display (propertize (or (cdr (assoc name me/org-header-labels)) name)
                                              'face 'me/org-header-label))
      (when (> ws-end colon-end)
        (me/org-header--ov colon-end ws-end 'display `(space :align-to (,px)))) ;. a separate overlay over one whitespace run: `:align-to' inside a display string is ignored
      (me/org-header--ov lb le 'wrap-prefix (propertize " " 'display `(space :width (,px)))) ;. a long value continues under the value column
      (save-excursion
        (goto-char vb)
        (while (re-search-forward org-link-bracket-re ve t)
          (let* ((raw (match-string-no-properties 0))
                 (target (match-string-no-properties 1))
                 (desc (match-string-no-properties 2))
                 (text (or desc target)))
            (me/org-header--ov (match-beginning 0) (match-end 0)
                               'display (me/org-header--link-string text target raw)
                               'mouse-face 'highlight 'help-echo target
                               'me/org-header-link raw 'keymap me/org-header-link-map))))
      (let ((value (buffer-substring-no-properties vb ve)))
        (when (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)\\'" value)
          (let ((day (string-to-number (match-string 3 value)))
                (month (string-to-number (match-string 2 value)))
                (year (string-to-number (match-string 1 value))))
            (when-let* ((text (ignore-errors
                                (format-time-string me/org-header-date-format
                                                    (encode-time (list 0 0 0 day month year))))))
              (me/org-header--ov vb ve 'display (propertize text 'face 'me/org-header-value))))))
      (unless (equal name "filetags") ;. the tag chips keep the faces of `org-modern'
        (me/org-header--ov vb le 'face 'me/org-header-value 'priority 10)))))) ;. over the faces Org puts on the value

(defun me/org-header-draw () ;> draw the keyword lines at the top of an Org buffer as a label and value grid; the text never changes
  "Draw the document header of the current buffer as a two column grid.
Do nothing off a graphic display or outside Org mode.  Hide the top
property drawer and the keywords in `me/org-header-hidden-keys', show the
title bare, and align every other value at one pixel column.  Only
overlays are used: the buffer text and its modified flag stay as they are."
  (when (and (display-graphic-p) (derived-mode-p 'org-mode))
    (save-excursion
      (save-restriction
        (widen)
        (me/org-header-clear)
        (setq me/org-header--raw nil)
        (when-let* ((bounds (me/org-header-bounds)))
          (let ((end (cdr bounds))
                (drawer-end (me/org-header--drawer-end))
                entries)
            (when drawer-end
              (me/org-header--ov (point-min) drawer-end 'invisible t))
            (goto-char (or drawer-end (point-min)))
            (while (< (point) end)
              (when (looking-at "#\\+\\([A-Za-z_]+\\):\\([ \t]*\\)\\(.*?\\)[ \t]*$")
                (push (list (downcase (match-string-no-properties 1))
                            (point) (1+ (match-end 1)) (match-end 2)
                            (match-beginning 3) (match-end 3) (line-end-position))
                      entries))
              (forward-line 1))
            (setq entries (nreverse entries))
            (let* ((labels (delq nil
                                 (mapcar (lambda (e)
                                           (let ((name (car e)))
                                             (unless (or (equal name "title")
                                                         (member name me/org-header-hidden-keys))
                                               (or (cdr (assoc name me/org-header-labels)) name))))
                                         entries)))
                   (px (+ (apply #'max 0
                                 (mapcar (lambda (label)
                                           (string-pixel-width
                                            (propertize label 'face 'me/org-header-label)
                                            (current-buffer)))
                                         labels))
                          (* me/org-header-gap (default-font-width)))))
              (dolist (entry entries)
                (me/org-header--draw-line entry px)))))))))

(defun me/org-header-open-link (event) ;> open the header link under a mouse click
  "Open the link drawn at the mouse click EVENT, as it would open in the body."
  (interactive "e")
  (let* ((start (event-start event))
         (pos (posn-point start))
         (raw (with-current-buffer (window-buffer (posn-window start))
                (get-char-property pos 'me/org-header-link))))
    (when raw
      (org-link-open-from-string raw))))

(defun me/org-header-post-command () ;> shows the raw header while point is in it and brings the grid back once point leaves
  "Show the raw header when a command moves point into it, the grid when out.
Buffer-local on `post-command-hook'.  Scrolling and a point that has not
moved leave the header as it is, so opening a file or switching to its
buffer, both with point at the start, keep the grid."
  (let ((moved (and me/org-header--last-point
                    (/= me/org-header--last-point (point)))))
    (setq me/org-header--last-point (point))
    (unless (me/scroll-only-command-p this-command)
      (let* ((bounds (me/org-header-bounds))
             (in (and bounds (< (point) (cdr bounds)))))
        (cond
         ((and in moved (not me/org-header--raw))
          (me/org-header-clear)
          (setq me/org-header--raw t))
         ((and (not in) me/org-header--raw)
          (setq me/org-header--raw nil)
          (when (timerp me/org-header--timer)
            (cancel-timer me/org-header--timer))
          (setq me/org-header--timer
                (run-with-idle-timer
                 0.2 nil
                 (let ((buf (current-buffer)))
                   (lambda ()
                     (when (buffer-live-p buf)
                       (with-current-buffer buf
                         (unless me/org-header--raw
                           (me/org-header-draw))))))))))))))

(defvar me/scroll-commands ;> scroll commands without the standard `scroll-command' property; they drag point like the others, which must not unwrap a table (see `me/org-table-wrap-skip-while-scrolling')
  '(pixel-scroll-start-momentum pixel-scroll-interpolate-down pixel-scroll-interpolate-up
    scroll-bar-toolkit-scroll)
  "Commands whose only job is to scroll and that lack the `scroll-command' property.")

(defun me/scroll-only-command-p (command) ;> the single test for "this command only scrolls", used by the table wrap and the header grid
  "Return non-nil when COMMAND only scrolls.
True for a command with the standard `scroll-command' property and for
those listed in `me/scroll-commands'."
  (and (symbolp command) ;; a lambda binding would make `get' signal and drop the hook
       (or (get command 'scroll-command)
           (memq command me/scroll-commands))))

(defun me/org-table-wrap-skip-while-scrolling (fn &rest args) ;> [fix]: org-table-wrap (a13daf6) unwraps the table point enters and wraps it again 0.2 s after point leaves; scrolling drags point through a table, so the page jumped
  "Call FN with ARGS unless the current command only scrolls.
Advice for `org-table-wrap--post-command'.  Point that moved by scrolling
leaves the table wrapped; the next ordinary command with point in the
table unwraps it, so editing still shows plain Org text.  The standard
scroll commands (wheel, `scroll-up-command', ...) carry the
`scroll-command' property; `me/scroll-commands' lists the rest."
  (unless (me/scroll-only-command-p this-command)
    (apply fn args)))

(defun me/org-table-wrap-draw-by-display (&rest _) ;> [fix]: org-table-wrap (a13daf6) draws with `invisible' + `before-string', after which redisplay cannot scroll back up over the table under word-wrap and a window margin
  "Draw the newest org-table-wrap overlay with `display' instead.
Advice for `org-table-wrap--apply-overlay' (:after).  The overlay keeps
its text and range; only the way the wrapped table is drawn changes."
  (let ((ov (nth 2 (car org-table-wrap--overlays))))
    (when (and (overlayp ov) (overlay-get ov 'before-string))
      (overlay-put ov 'display (overlay-get ov 'before-string))
      (overlay-put ov 'before-string nil)
      (overlay-put ov 'invisible nil))))

(defun me/org-table-wrap-measure-bare (fn &rest args) ;> [fix]: org-table-wrap (a13daf6) measures a table that already has its overlay by the drawing, so a widened window dropped the wrap
  "Call FN with every org-table-wrap overlay's `display' switched off.
Advice for `org-table-wrap--table-width' (:around), so the width is that of
the table text and not of its wrapped drawing."
  (let ((saved (mapcar (lambda (o) (cons o (overlay-get o 'display)))
                       (seq-filter (lambda (o) (overlay-get o 'org-table-wrap))
                                   (overlays-in (point-min) (point-max))))))
    (dolist (s saved) (overlay-put (car s) 'display nil))
    (unwind-protect (apply fn args)
      (dolist (s saved) (overlay-put (car s) 'display (cdr s))))))

(defun me/org-table-wrap-add-face (str face) ;> [fix]: the wrapped table is drawn over text that already has `org-table', and each further face inheriting `fixed-pitch' cancels the prose scale (`me/org-reading-setup') once more; `=code=' cells carried `org-table' and `org-formula' too, so their glyphs drew 1 to 2 px narrower and the right border of those rows drifted
  "Add FACE to STR, keeping `org-verbatim' and `org-code' text on its own face.
Override for `org-table-wrap--add-face'.  Drop `org-table' and
`org-formula' from text that has `org-verbatim' or `org-code' and add
nothing there; everything else gets FACE merged in, as the package does."
  (let ((pos 0) (len (length str)))
    (while (< pos len)
      (let* ((existing (ensure-list (get-text-property pos 'face str)))
             (next (or (next-single-property-change pos 'face str) len))
             (kept (seq-remove (lambda (f) (memq f '(org-table org-formula))) existing)))
        (put-text-property pos next 'face
                           (if (seq-intersection kept '(org-verbatim org-code))
                               kept
                             (append kept (list face)))
                           str)
        (setq pos next)))))

(defun me/org-table-wrap-rendered-width (win pos) ;> [fix]: org-table-wrap (a13daf6) measures the drawn table within the window width, so a table that overflowed and soft-wrapped measured as exactly the window and was never shrunk
  "Return the pixel width of the table row drawn at POS in WIN, wrapping off.
Override for `org-table-wrap--rendered-line-pixel-width'.  The x limit
is far beyond the window, so an overflow shows as a width over the window."
  (with-selected-window win
    (save-excursion
      (goto-char pos)
      (car (window-text-pixel-size win (line-beginning-position) (line-end-position) 100000)))))

(defun me/org-table-glyph-ratio () ;> the package counts columns in frame columns, but a table glyph is as wide as the default face only at text scale 0 (11 px at scale +1, 8 px at -1, where the 1/1.05 cancel rounds twice)
  "Return the frame column width over the pixel width of one drawn table glyph.
Measured on a string with `org-table' twice: the display string carries
the face and the text it covers carries it again."
  (/ (float (frame-char-width))
     (/ (string-pixel-width (propertize (make-string 40 ?x) 'face '(org-table org-table))
                            (current-buffer))
        40.0)))

(defun me/org-table-wrap-scale-allocation (args) ;> [fix]: the column budget is in 10 px frame columns while the drawn glyphs are not, so zoomed tables overflowed and small ones left the window half empty
  "Convert the width budget in ARGS to table glyphs.
Filter for the arguments of `org-table-wrap--allocate-widths': the budget
is the window width in frame columns less the borders and padding; scale
the window part by `me/org-table-glyph-ratio' and keep the borders as they
are, since each border is one glyph."
  (if noninteractive
      args
    (let* ((ncols (length (car args)))
           (overhead (+ ncols 1 (* 2 org-table-wrap-padding ncols))))
      (list (car args)
            (- (floor (* (+ (cadr args) overhead) (me/org-table-glyph-ratio))) overhead)))))

(defvar-local me/org-table-wrap--layout nil ;> what the drawn tables of this buffer were computed for; see `me/org-table-wrap-skip-same-layout'
  "Layout key of the last full pass of `org-table-wrap' over this buffer, or nil.")

(defun me/org-table-wrap-skip-same-layout (fn &rest args) ;> [fix]: org-table-wrap redraws every table of every Org buffer after any window size event, and a tab switch is one (twice per switch: once when the buffer gets its window back, once 0.2 s later); 0.4 s per switch on a 1500-line file, with nothing to change
  "Call FN, the full pass of `org-table-wrap', only when its result can differ.
Around advice for `org-table-wrap--process-buffer'.  The drawing of a table
depends on the pixel width of the window body, the glyph width (text scale and
frame font) and the buffer text.  When none of them changed since the last
pass and the buffer still has its table overlays, the pass is skipped.
`me/org-reading-refit' clears the key to force a pass."
  (let* ((win (get-buffer-window (current-buffer)))
         (key (and win (list (window-body-width win t)
                             (bound-and-true-p text-scale-mode-amount)
                             (frame-char-width (window-frame win))
                             (buffer-chars-modified-tick)))))
    (unless (and key org-table-wrap--overlays (equal key me/org-table-wrap--layout)) ;. no overlays: nothing drawn yet (mode just turned on) or no tables, and then the pass is cheap
      (apply fn args)
      (when key (setq me/org-table-wrap--layout key))))) ;. without a window the package only defers the pass, so there is nothing to remember

(defun me/org-table-wrap-always (_width) ;> org-table-wrap (a13daf6) only draws a table wider than the window; a table width of "infinite" makes it draw every table as a box
  "Return a table width that never fits the window.
Filter-return advice for `org-table-wrap--table-width', which is only used to
compare the table with the window width in `org-table-wrap--process-table'.
Together with `me/org-table-wrap-natural-when-fits' a table that fits keeps
its natural width."
  most-positive-fixnum)

(defvar me/org-table-narrow-column-floor 12 ;> a column with text at most this wide keeps its text whole when its table must shrink; 12 holds the header `Igualado?' (9) without a split
  "Width in table glyphs that a narrow column is not shrunk below.
A column whose natural width is smaller keeps that width instead.  The
columns are taken from the widest column, which never drops below this value.")

(defun me/org-table-wrap-natural-when-fits (fn natural available) ;> a table that fits keeps its natural column widths, so a boxed small table is as wide as its text and not stretched to the window; one that does not fit keeps its narrow columns whole
  "Return NATURAL column widths when they fit in AVAILABLE, else call FN.
Around advice for `org-table-wrap--allocate-widths', added with depth 100 so
it is the innermost one and AVAILABLE is already converted by
`me/org-table-wrap-scale-allocation'.  Every width is at least
`org-table-wrap-min-column-width'.  When FN shrinks a narrow column below
`me/org-table-narrow-column-floor', the missing width moves from the widest
column, so the sum stays the same and the table still fits."
  (if (<= (apply #'+ (append natural nil)) available)
      (vconcat (mapcar (lambda (w) (max w org-table-wrap-min-column-width)) natural))
    (let ((allocated (funcall fn natural available)))
      (dotimes (i (length allocated))
        (let* ((need (- (min (aref natural i) me/org-table-narrow-column-floor) (aref allocated i)))
               (j (seq-position allocated (seq-max allocated)))) ;. the widest column, looked up again as it changes
          (when (and (> need 0) (/= j i)
                     (>= (- (aref allocated j) need) me/org-table-narrow-column-floor))
            (aset allocated i (+ (aref allocated i) need))
            (aset allocated j (- (aref allocated j) need)))))
      allocated)))

(defun me/org-table-wrap-bold-header (rows) ;> the rows above the first rule are the header, drawn bold; Org tables have no other header marker
  "Add the `bold' face to the header cells in ROWS and return ROWS.
Filter-return advice for `org-table-wrap--parse-table'.  ROWS holds the symbol
`hline' or a list of cell strings.  The header is every data row before the
first `hline' that follows a data row; a table without one has no header."
  (let ((rest rows) header)
    (while (and rest (not (and header (eq (car rest) 'hline))))
      (when (consp (car rest)) (push (car rest) header)) ;. a rule above the first data row is skipped
      (setq rest (cdr rest)))
    (when rest ;. the loop stopped at a rule below the header
      (dolist (row header)
        (dolist (cell row)
          (add-face-text-property 0 (length cell) 'bold nil cell)))))
  rows)

(defun me/org-table-wrap-plain-cells (rows) ;> [fix]: a cell with a `display' property (a footnote reference drawn as a small superscript) is narrower than its characters, and the box, which counts characters, drifts left on that row
  "Remove the `display' property from every cell of ROWS and return ROWS.
Filter-return advice for `org-table-wrap--parse-table'.  The box puts one
character in one table glyph, so text that draws narrower breaks the
right border; the cell strings are copies, the buffer text is not touched."
  (dolist (row rows)
    (when (consp row)
      (dolist (cell row)
        (remove-text-properties 0 (length cell) '(display nil) cell))))
  rows)

(defun me/org-table-wrap-dim-borders (string) ;> the vertical borders show gaps from `line-spacing' that nothing inside a table can remove; drawn dim, the gaps stop drawing the eye and the table reads as rows of text
  "Draw every box character in STRING with the face `shadow' and return STRING.
Filter-return advice for `org-table-wrap--build-display-string'.  The face
changes only the color, so the glyph widths stay as they were."
  (let ((pos 0))
    (while (string-match "[│─┌┐└┘├┤┬┴┼]+" string pos)
      (add-face-text-property (match-beginning 0) (match-end 0) 'shadow nil string)
      (setq pos (match-end 0))))
  string)

(defun me/org-archive-done-in-file ();> archive every DONE and CANCELED entry of the buffer at once; Org only offers per-subtree (C-u C-c C-x C-s)
  "Move every DONE and CANCELED entry of the current Org buffer to its archive location.
Ask for confirmation first, showing how many entries will move."
  (interactive)
  (let ((n (length (org-map-entries #'ignore "/DONE|CANCELED" 'file))))
    (if (zerop n)
        (message "No DONE or CANCELED entries")
      (when (y-or-n-p (format "Archive %d DONE/CANCELED entries? " n))
        (org-map-entries (lambda ()
                           (org-archive-subtree)
                           (setq org-map-continue-from (point))) ;. the subtree is gone; resume the scan where it was
                         "/DONE|CANCELED" 'file)
        (message "Archived %d DONE/CANCELED entries" n)))))

(defvar me/mermaid-cli-path (executable-find "mmdc") ;> mmdc for ob-mermaid; nil falls back to ob-mermaid's own PATH lookup; pin one in local.el
  "Path to the mermaid CLI.
Override in `local.el' to pin a specific version; see local.el.example.")

(defun me/color-hex (color) ;> COLOR as #rrggbb, the only form Mermaid's themeVariables take; nil when COLOR is not a known color
  "Return COLOR, a color name or hex string, as a #rrggbb string, or nil."
  (require 'color)
  (when-let* ((rgb (color-name-to-rgb color)))
    (apply #'color-rgb-to-hex (append rgb '(2)))))

(defun me/color-blend (base color alpha) ;> #rrggbb of BASE mixed with COLOR, ALPHA being the share of COLOR from 0.0 to 1.0
  "Return BASE mixed with COLOR as a #rrggbb string.
ALPHA is the share of COLOR, 0.0 to 1.0, applied to each channel."
  (require 'color)
  (apply #'color-rgb-to-hex
         (append (seq-mapn (lambda (b c) (+ (* (- 1.0 alpha) b) (* alpha c)))
                           (color-name-to-rgb base)
                           (color-name-to-rgb color))
                 '(2))))

(defvar me/mermaid-config-file (expand-file-name "var/mermaid-config.json" user-emacs-directory) ;> mmdc configuration generated from the active theme by `me/mermaid-write-config'; never edit it by hand
  "File that `ob-mermaid-default-config-file' points at.")

(defun me/mermaid-write-config (&rest _) ;> write the mmdc configuration for the active theme; on `enable-theme-functions' and once when ob-mermaid loads
  "Write `me/mermaid-config-file' from the faces of the active theme.
Do nothing until `ob-mermaid' is loaded, so the theme hook costs nothing
at startup.  On a graphic display the file selects Mermaid's `base' theme
with colors from the default, `link' and `shadow' faces and the prose
font; elsewhere it only turns `htmlLabels' off, so labels are plain SVG
text without `foreignObject'.  A diagram already rendered keeps the colors
of the theme that was active when it was rendered."
  (when (featurep 'ob-mermaid)
    (require 'json)
    (make-directory (file-name-directory me/mermaid-config-file) t)
    (let* ((plain '(("htmlLabels" . :json-false)
                    ("flowchart" . (("htmlLabels" . :json-false)))))
           (hex (lambda (face attr)
                  (let ((c (face-attribute face attr nil t)))
                    (and (stringp c) (me/color-hex c)))))
           (bg (and (display-graphic-p) (funcall hex 'default :background)))
           (fg (and (display-graphic-p) (funcall hex 'default :foreground))))
      (with-temp-file me/mermaid-config-file
        (insert
         (json-encode
          (if (not (and bg fg))
              plain
            (let* ((accent (or (funcall hex 'link :foreground) fg))
                   (dim (or (funcall hex 'shadow :foreground) fg))
                   (surface (me/color-blend bg fg 0.10))
                   (surface2 (me/color-blend bg fg 0.05))
                   (font (if me/prose-font-applied
                             (format "\"%s\", sans-serif" me/prose-font-applied)
                           "sans-serif")))
              `(("theme" . "base")
                ("htmlLabels" . :json-false)
                ("fontFamily" . ,font)
                ("flowchart" . (("htmlLabels" . :json-false)))
                ("themeVariables"
                 . (("darkMode" . ,(if (eq (frame-parameter nil 'background-mode) 'dark) t :json-false))
                    ("background" . ,bg) ("fontFamily" . ,font)
                    ("primaryColor" . ,surface) ("primaryTextColor" . ,fg)
                    ("primaryBorderColor" . ,accent)
                    ("secondaryColor" . ,surface2) ("tertiaryColor" . ,surface2)
                    ("lineColor" . ,dim) ("textColor" . ,fg) ("titleColor" . ,fg)
                    ("mainBkg" . ,surface) ("nodeBorder" . ,accent)
                    ("clusterBkg" . ,surface2) ("clusterBorder" . ,dim)
                    ("edgeLabelBackground" . ,bg))))))))))))

(defvar me/org-image-max-height-fraction 0.9 ;> share of the window body height an inline Org image may take; 1.0 would let it fill the window and hide the text around it
  "Largest height of an inline Org image, as a fraction of the window body.")

(defun me/org-image-fit-height (image) ;> [fix]: `org-image-max-width' limits the width only, so a tall diagram scaled to the window width ran past the bottom of the window
  "Limit IMAGE to `me/org-image-max-height-fraction' of the window height.
`:filter-return' advice for `org--create-inline-image'.  Return IMAGE.  The
image keeps its aspect ratio, so it also gets narrower."
  (when (and image (display-graphic-p))
    (setf (image-property image :max-height)
          (floor (* me/org-image-max-height-fraction (window-body-height nil t)))))
  image)

(defvar-local me/org-image--timer nil ;> idle timer that refreshes the inline images after a window resize
  "Pending timer that refreshes the inline images of this buffer, or nil.")

(defun me/org-image-refit (window) ;> redo the inline images after the window changed size, so they follow the new width and height
  "Refresh the inline images of the buffer shown in WINDOW after a short idle time.
Buffer-local on `window-size-change-functions', which Emacs calls for each
window showing the buffer that was added or resized."
  (when (seq-some (lambda (ov) (overlay-get ov 'org-image-overlay))
                  (overlays-in (point-min) (point-max)))
    (when (timerp me/org-image--timer)
      (cancel-timer me/org-image--timer))
    (let ((buf (current-buffer)))
      (setq me/org-image--timer
            (run-with-idle-timer
             0.3 nil
             (lambda ()
               (when (and (window-live-p window) (eq (window-buffer window) buf))
                 (with-selected-window window
                   (org-link-preview-refresh)))))))))

(defvar me/org-agenda-categories ;> (key label file has-agenda-view face [parent]) — file is relative to me/org-directory; drives capture
  '(("w" "Work"  "agenda/work.org"  t   font-lock-function-name-face) ;. templates, refile targets, per-category agenda views, and the calendar source color
    ("h" "Home"  "agenda/home.org"  t   font-lock-string-face) ;. (a face, so it follows the theme)
    ("l" "Learn" "agenda/learn.org" nil font-lock-type-face))) ;. parent = key of another entry: a project under an area (the area's view then spans its children)

(defun me/org-agenda--categories () ;> the category list, validated: every parent key must name an entry
  "Return `me/org-agenda-categories'.
Signal a `user-error' when a parent key names no entry."
  (dolist (cat me/org-agenda-categories me/org-agenda-categories)
    (let ((parent (nth 5 cat)))
      (when (and parent (not (assoc parent me/org-agenda-categories)))
        (user-error "Agenda category \"%s\": parent key \"%s\" matches no entry" (nth 1 cat) parent)))))

(defun me/org-agenda-category-children (key) ;> entries whose parent is KEY
  "Return the category entries whose parent is KEY."
  (seq-filter (lambda (cat) (equal (nth 5 cat) key)) (me/org-agenda--categories)))

(defun me/org-agenda-category-files (key) ;> absolute files of category KEY plus its children — what an area's view covers
  "Return the files of the category with KEY followed by those of its children."
  (let ((cat (assoc key (me/org-agenda--categories))))
    (mapcar (lambda (c) (me/org-file (nth 2 c)))
            (cons cat (me/org-agenda-category-children key)))))

(defun me/org-agenda-category-for-file (file) ;> the category entry owning FILE, nil for inbox.org, someday.org, gcal-*.org…
  "Return the category entry whose file is FILE, or nil."
  (let ((file (expand-file-name file)))
    (seq-find (lambda (cat) (file-equal-p file (me/org-file (nth 2 cat))))
              (me/org-agenda--categories))))

(defun me/org-agenda-capture-entries () ;> one "<Label> task" capture template per category
  "Build an `org-capture-templates' entry for each `me/org-agenda-categories' item."
  (let (result)
    (dolist (cat (me/org-agenda--categories) (nreverse result))
      (let ((key (nth 0 cat))
            (label (nth 1 cat))
            (file (me/org-file (nth 2 cat))))
        (push
         (list key (format "%s task" label) 'entry
               (list 'file+headline file "Inbox")
               "* INBOX %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n"
               :empty-lines 1)
         result)))))

(defun me/org-agenda-refile-entries () ;> refile target per category, plus the someday.org catch-all
  "Build `org-refile-targets' entries for each `me/org-agenda-categories' item."
  (let (result)
    (dolist (cat (me/org-agenda--categories))
      (push (cons (me/org-file (nth 2 cat)) '(:maxlevel . 2)) result))
    (append (nreverse result)
            (list (cons (me/org-file "agenda/someday.org") '(:maxlevel . 1))))))

(defvar calendar-day-name-array) ;. let-bound in me/org-agenda-format-date: undeclared, the let would be lexical
(defvar calendar-month-name-array)
(declare-function org-agenda-format-date-aligned "org-agenda")

(defun me/org-agenda-format-date (date) ;> the date lines of the agenda in Portuguese, whatever the locale; the calendar itself stays as it is
  "Format DATE, a list (MONTH DAY YEAR), as Org does, with Portuguese names."
  (let ((calendar-day-name-array
         ["Domingo" "Segunda" "Terça" "Quarta" "Quinta" "Sexta" "Sábado"])
        (calendar-month-name-array
         ["janeiro" "fevereiro" "março" "abril" "maio" "junho" "julho"
          "agosto" "setembro" "outubro" "novembro" "dezembro"]))
    (org-agenda-format-date-aligned date)))

(defun me/org-agenda-view-entries () ;> one "Tasks de <Label>" agenda view per category flagged with has-agenda-view
  "Build `org-agenda-custom-commands' entries for dedicated category views.
An area's view spans its own file and its children's files."
  (let (result)
    (dolist (cat (me/org-agenda--categories) (nreverse result))
      (when (nth 3 cat)
        (let ((key (upcase (nth 0 cat)))
              (label (nth 1 cat))
              (files (me/org-agenda-category-files (nth 0 cat))))
          (push
           (list key label
                 (list
                  (list 'todo "TODO|NEXT|WAIT"
                        (list
                         (list 'org-agenda-files (list 'quote files))
                         (list 'org-agenda-overriding-header (format "Tasks de %s" label))
                         '(org-agenda-sorting-strategy '(priority-down todo-state-up))))))
           result))))))

(defvar me/gcal-calendars nil ;> (calendar-id file label face) — one Google calendar ↔ one org file; drives org-gcal-fetch-file-alist
  "Empty by default — set in `local.el' (gitignored, see local.el.example).") ;. and its calfw source color, and the generated gcal capture templates (me/gcal-capture-entries)

(defvar me/roam-work-templates nil ;> spliced into org-roam-capture-templates (Org → Packages, init.el)
  "Empty by default — set in `local.el' (gitignored, see local.el.example).")

(defun me/gcal-load-credentials () ;> org-gcal's OAuth client id/secret come from ~/.authinfo (machine org-gcal login ID password SECRET)
  "Set `org-gcal-client-id' and `org-gcal-client-secret' from `auth-sources'.
Message and leave both unset when there is no matching entry."
  (let ((entry (car (auth-source-search :host "org-gcal" :max 1 :require '(:user :secret)))))
    (if (not entry)
        (message "org-gcal: no \"machine org-gcal login <client-id> password <secret>\" line in %s" auth-sources)
      (setq org-gcal-client-id (plist-get entry :user) ;. set before org-gcal.el loads: its last form registers the oauth2-auto provider from these
            org-gcal-client-secret (auth-info-password entry)))))

(defun me/gcal-capture-entries () ;> one "Event — Google Calendar (<label>)" capture template per me/gcal-calendars entry
  "Build an `org-capture-templates' entry for each `me/gcal-calendars' item.
First entry is bound to \"e\", second to \"E\" — matches the two-account
\(personal/work) case this was written for; a third entry errors rather
than picking an arbitrary key."
  (let ((keys '("e" "E")) result)
    (dolist (cal me/gcal-calendars (nreverse result))
      (unless keys
        (user-error "me/gcal-capture-entries: add a capture key for a 3rd+ me/gcal-calendars entry"))
      (let ((calendar-id (nth 0 cal))
            (file (nth 1 cal))
            (label (nth 2 cal))
            (key (pop keys)))
        (push
         (list key
               (format "Event — Google Calendar (%s)" label) 'entry
               (list 'file file)
               (format "* %%^{Event}\n:PROPERTIES:\n:calendar-id: %s\n:END:\n:org-gcal:\n%%^T\n%%?\n:END:\n" calendar-id)
               :empty-lines 1 :jump-to-captured t)
         result)))))

(defun me/calendar-sources () ;> one calfw source per category and per Google calendar (its face color) + a grey one for the rest
  "Build the `calfw-source' list for `me/calendar'.
It comes from `me/org-agenda-categories' and `me/gcal-calendars'."
  (let ((rest (mapcar #'expand-file-name (org-agenda-files)))
        sources)
    (pcase-dolist (`(,label ,file ,face)
                   (append (mapcar (lambda (c) (list (nth 1 c) (me/org-file (nth 2 c)) (nth 4 c))) (me/org-agenda--categories))
                           (mapcar (lambda (c) (list (nth 2 c) (nth 1 c) (nth 3 c))) me/gcal-calendars)))
      (setq file (expand-file-name file))
      (setq rest (delete file rest))
      (push (me/calendar--org-source (list file) label (me/calendar--color face))
            sources))
    (when rest ;. inbox.org, someday.org… — anything dated there still shows up
      (push (me/calendar--org-source rest "Other"
                                     (me/calendar--color 'font-lock-comment-face))
            sources))
    (nreverse sources)))

(defun me/calendar--color (face) ;> FACE's foreground as a color string; calfw needs a real color, not nil/unspecified
  "Return the foreground color of FACE, falling back to gray in -nw/batch."
  (let ((color (face-foreground face nil t)))
    (if (and (stringp color) (color-defined-p color)) color "gray50")))

(defun me/calendar--org-source (files name color) ;> [fix]: calfw-org-create-source, but items are calfw-event structs — calfw-blocks
  "Return a calfw source over org FILES whose items are `calfw-event's." ;. (built against maccalfw) calls calfw-event-start-date on every item and dies on
  (make-calfw-source ;. the plain strings calfw-org yields ("wrong-type-argument calfw-event")
   :name name :color color
   :data (lambda (begin end)
           (me/calendar--org-events
            (calfw-org--schedule-period-to-calendar files begin end)))))

(defun me/calendar--org-events (contents) ;> ((date item…)… (periods (begin end item)…)) → (event… (periods event…))
  "Convert calfw-org CONTENTS into a flat list of `calfw-event's."
  (let (events periods)
    (dolist (entry contents)
      (if (eq (car entry) 'periods)
          (dolist (period (cdr entry))
            (push (me/calendar--org-event (nth 2 period) (nth 0 period) (nth 1 period)) periods))
        (dolist (item (cdr entry))
          (if (calfw-org--tp item 'time-of-day)
              (push (me/calendar--org-event item (car entry)) events)
            (push (me/calendar--org-event item (car entry)) periods))))) ;. untimed = all-day: blocks only draws those as (one-day) periods —
                                                                         ;. the timed path divides by a nil start time
    (nconc (nreverse events) (list (cons 'periods (nreverse periods))))))

(defun me/calendar--org-event (item date &optional end-date) ;> one agenda ITEM (propertized string) as a calfw-event on DATE
  "Build a `calfw-event' from agenda ITEM; times come from its text properties."
  (let* ((tod (calfw-org--tp item 'time-of-day)) ;. hhmm integer when the timestamp has a time, else nil (all-day)
         (minutes (calfw-org--tp item 'duration)) ;. set for <… 10:00-11:30> ranges
         (start (and tod (list (/ tod 100) (% tod 100))))
         (end (and start
                   (if minutes
                       (let ((m (+ (* 60 (car start)) (cadr start) (round minutes))))
                         (list (/ m 60) (% m 60)))
                     start)))) ;. end = start is blocks' "no end": it then draws calfw-blocks-default-event-length (1 h)
    (make-calfw-event :title item :start-date date :start-time start ;. title keeps the string's props (org-marker…), so RET can still jump to the entry
                      :end-date (or end-date date) :end-time end))) ;. never nil: blocks' all-day deduction does date arithmetic on it

(defun me/calendar () ;> weekly time-block calendar of every agenda file, color per category
  "Open the calfw calendar on the block-week view."
  (interactive)
  (require 'calfw-org) ;. the agenda collector; calfw-blocks requires calfw only
  (require 'calfw-blocks) ;. block views register on load
  (calfw-open-calendar-buffer
   :contents-sources (me/calendar-sources)
   :view 'block-week ;. default sorter (calfw-sorter-start-time) already orders events by start time
   :custom-map (let ((map (make-sparse-keymap))) ;. calfw reparents this map onto calfw-calendar-mode-map, so no keymap-parent tricks here
                 (define-key map (kbd "RET") #'calfw-org-onclick) ;. jump to the org entry — blocks drop the per-item text keymap that used to do it
                 (define-key map [mouse-1] #'calfw-org-onclick)
                 (define-key map (kbd "q") #'bury-buffer)
                 (define-key map (kbd "SPC") #'calfw-org-open-agenda-day) ;. that day's org-agenda
                 map)))

(defun me/appt-refresh () ;> load today's timed agenda entries into appt; turns appt on the first time
  "Rebuild the appointment list from today's timed agenda entries.
Turn `appt' checking on when it is off.  The list is replaced, not
added to, so an edited or deleted entry drops its old reminder."
  (require 'appt)
  (unless appt-timer
    (let ((inhibit-message t)) (appt-activate 1))) ;. silences its "Appointment reminders enabled (no diary file found)"
  (let ((inhibit-message t)) ;. "No event to add" on an empty day
    (org-agenda-to-appt t)))

(defun me/appt-notify (minutes _now text) ;> appt reminder as a desktop notification, not a split window
  "Send a desktop notification for appointments due in MINUTES.
MINUTES and TEXT are strings, or lists of strings when several
appointments are due at once; this is `appt-disp-window-function'."
  (ignore-errors ;. no D-Bus session: the mode line still shows the countdown
    (require 'notifications)
    (require 'xml) ;. xml-escape-string below; not preloaded
    (cl-loop for min in (ensure-list minutes)
             for msg in (ensure-list text)
             do (notifications-notify
                 :title (if (equal min "0") "Now" (format "In %s min" min))
                 :body (xml-escape-string ;. markup servers read the body as markup
                        (replace-regexp-in-string "[ \t]+:[[:alnum:]_@#%:]+:[ \t]*\\'" "" msg)) ;. org-agenda-to-appt keeps the padded tags ("…   :gcal::")
                 :urgency (if (equal min "0") 'critical 'normal)))))

;;; Org HTML Export
(defvar me/ox-html-themes-dir ;> where per-theme CSS/asset folders live
  (expand-file-name "ox-html-themes/" user-emacs-directory))

(defvar me/ox-html-theme-alist ;> registry: theme name -> (css-file . postamble-logo-file-or-nil)
  `(("default" . (,(expand-file-name "default/style.css" me/ox-html-themes-dir) . nil))) ;. add your own themes in local.el (gitignored, see local.el.example)
  "Selectable HTML export themes. Pick one per file with `#+HTML_THEME: NAME'.")

(defun me/org-html--file-to-data-uri (file) ;> image file → data: URI; mime from the extension, nil for anything else
  "Return FILE's contents as a base64 data: URI, or nil if unreadable."
  (when (file-readable-p file)
    (let* ((ext (downcase (or (file-name-extension file) "")))
           (mime (pcase ext
                   ("png"  "image/png")
                   ("jpg"  "image/jpeg")
                   ("jpeg" "image/jpeg")
                   ("gif"  "image/gif")
                   ("svg"  "image/svg+xml")
                   ("webp" "image/webp"))))
      (when mime
        (with-temp-buffer
          (insert-file-contents-literally file)
          (format "data:%s;base64,%s" mime (base64-encode-string (buffer-string) t)))))))

(defun me/org-html--css-block (file) ;> reads FILE and wraps its contents in a <style> tag
  "Return FILE's contents wrapped in an HTML <style> block, or nil if unreadable."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (format "<style>\n%s\n</style>" (buffer-string)))))

(defun me/org-html-inline-images (text backend _info) ;> inlines local images (e.g. ob-mermaid output) as base64 — keeps the exported HTML a single self-contained file
  "Replace <img src=\"local-file\"> with a base64 data URI when exporting to HTML."
  (when (org-export-derived-backend-p backend 'html)
    (replace-regexp-in-string
     "<img src=\"\\([^\"]+\\)\""
     (lambda (whole)
       (string-match "<img src=\"\\([^\"]+\\)\"" whole)
       (let* ((src (match-string 1 whole))
              (file (and (not (string-match-p "\\`\\(https?:\\|data:\\)" src))
                         (expand-file-name src))))
         (if-let* ((data-uri (and file (me/org-html--file-to-data-uri file))))
             (format "<img src=\"%s\"" data-uri)
           whole)))
     text)))

(defun me/org-html-apply-theme (backend) ;> reads #+HTML_THEME (defaults to "default") and sets org-html-head/org-html-postamble from the registry
  "Set `org-html-head' and `org-html-postamble' from `#+HTML_THEME'.
Both are set buffer-locally, so the global values stay untouched.  An
unknown theme name messages and exports without a theme."
  (when (and (org-export-derived-backend-p backend 'html)
             (not (org-export-derived-backend-p backend 're-reveal)))
    (let* ((name  (or (cadr (assoc "HTML_THEME" (org-collect-keywords '("HTML_THEME")))) "default"))
           (theme (cdr (assoc name me/ox-html-theme-alist)))
           (css   (car theme))
           (logo  (cdr theme)))
      (unless theme (message "HTML theme %S unknown, exporting without one" name))
      (setq-local org-html-head (or (me/org-html--css-block css) ""))
      (setq-local org-html-postamble
            (if-let* ((data-uri (and logo (me/org-html--file-to-data-uri logo))))
                (format "<img src=\"%s\" alt=\"%s\">" data-uri name)
              nil)))))
