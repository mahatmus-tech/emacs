;;; me-panel.el --- What the panel buffers share -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "3.3"))
;; Keywords: tools, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The dashboard and the board (me-dashboard), the OpenSpec cockpit
;; (me-spec) and the daily (me-meeting) are read-only panels.  This
;; package holds what they share, so a panel only draws its own rows:
;;
;; - `me/panel-mode', a minor mode every panel turns on: a tab line with
;;   one tab per panel (`me/panel-list'), v to go to the next panel, j to
;;   jump to a top-level section, an imenu index of every section, and the
;;   whole text of a cut row in the echo area and in a tooltip;
;; - `me/panel-header', the totals of a panel in its header line, which
;;   stays in place while the buffer scrolls;
;; - the scope, the company or context of an item: `me/panel-scope', the
;;   one active for every panel (S picks it), and what tells the scope of
;;   an Org heading or of a directory;
;; - `me/panel-fit', which cuts a text and remembers the whole of it;
;; - `me/panel-icon' and `me/panel-badge', a Nerd Font icon where the
;;   display can draw one and a label in inverse video;
;; - `me/panel-keeping-point', which redraws a panel and puts point back
;;   on the row it was on;
;; - `me/panel-align', `me/panel-image' and `me/panel-columns', a column,
;;   an image and a line width that follow the buffer's font, and the
;;   redraw of a panel when that font, the width of its window or the
;;   theme changes (`me/panel-redraw-function').

;;; Code:

(require 'magit-section)
(require 'image) ;. [fix]: not loaded in an Emacs without a window system, where `image-compute-scaling-factor' was void
(require 'imenu)
(require 'eldoc)
(require 'seq)
(require 'subr-x)

(defvar me/panel-list ;> (NAME COMMAND BUFFER-NAME ICON) of each panel, in tab order; a panel whose command is not defined is left out
  '(("Day" me/day "*Day*" ?\U000f00f0) ;. nf-md-calendar_clock
    ("Dashboard" me/dashboard "*Dashboard*" ?\U000f056e) ;. nf-md-view_dashboard
    ("Board" me/board "*Board*" ?\U000f056d) ;. nf-md-view_column
    ("Cockpit" me/spec-cockpit "*OpenSpec Cockpit*" ?\U000f029a) ;. nf-md-gauge
    ("Daily" me/daily "*Daily*" ?\U000f00f6)) ;. nf-md-calendar_today
  "The panels: a list of (NAME COMMAND BUFFER-NAME ICON), in tab order.
COMMAND opens the panel, BUFFER-NAME is the buffer it shows and ICON,
optional, the Nerd Font character of its tab.")

;;; Scope

;; The company or context an item belongs to.  It comes from the
;; TASK_PROFILE property of Org, and one active scope is shared by every
;; panel.

(declare-function org-entry-get "org" (epom property &optional inherit literal-nil))
(declare-function org-agenda-files "org" (&optional unrestricted archives))

(defvar me/panel-scope-default "pessoal" ;> the scope of whatever names no company
  "Scope of a heading or an OpenSpec item that nothing assigns to another.")

(defvar me/panel-scope nil ;> the active scope, one for every panel; nil shows all
  "Scope every panel shows, a string, or nil to show every scope.
Set it in local.el for a start value.")

(defvar me/panel-scope-paths nil ;> (PREFIX . SCOPE): the directories of each company; values in local.el
  "Alist of (PREFIX . SCOPE): what is under the directory PREFIX is of SCOPE.
The longest matching prefix wins.  Set the values in local.el.")

(defvar me/panel-scope-change-patterns nil ;> (REGEXP . SCOPE) over the names of OpenSpec changes; values in local.el
  "Alist of (REGEXP . SCOPE) matched against the name of an OpenSpec change.
The first matching entry wins.  Set the values in local.el.")

(defun me/panel-scope-p (scope)
  "Return non-nil when an item of SCOPE is shown.
That is when no scope is active or SCOPE is the active one."
  (or (null me/panel-scope) (equal me/panel-scope scope)))

(defun me/panel-scope-of-heading (&optional fallback)
  "Return the scope of the Org heading at point.
It is the TASK_PROFILE property of the heading, inherited from its
ancestors and from the file.  Without one it is FALLBACK, the profile
of the file an archived heading came from, else
`me/panel-scope-default'."
  (or (org-entry-get nil "TASK_PROFILE" t) fallback me/panel-scope-default))

(defun me/panel-scope-of-path (dir)
  "Return the scope `me/panel-scope-paths' gives the directory DIR, or nil."
  (when dir
    (let ((dir (file-name-as-directory (expand-file-name dir)))
          (best 0)
          scope)
      (dolist (entry me/panel-scope-paths scope)
        (let ((prefix (file-name-as-directory (expand-file-name (car entry)))))
          (when (and (> (length prefix) best) (string-prefix-p prefix dir))
            (setq best (length prefix)
                  scope (cdr entry))))))))

(defun me/panel-scopes ()
  "Return the known scopes, sorted: the candidates of the scope picker.
They are the TASK_PROFILE values of the agenda files, of a file or of a
heading, `me/panel-scope-default' and the scopes named in
`me/panel-scope-paths' and `me/panel-scope-change-patterns'.  The files
are searched as text, so none is visited in Org mode."
  (require 'org)
  (let ((scopes (cons me/panel-scope-default
                      (mapcar #'cdr (append me/panel-scope-paths
                                            me/panel-scope-change-patterns)))))
    (dolist (file (seq-filter #'file-readable-p (org-agenda-files)))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((case-fold-search t))
          (while (re-search-forward
                  "^\\(?:#\\+PROPERTY:[ \t]+TASK_PROFILE\\|[ \t]*:TASK_PROFILE:\\)[ \t]+\\([^ \t\n].*?\\)[ \t]*$"
                  nil t)
            (push (match-string-no-properties 1) scopes)))))
    (sort (delete-dups scopes) #'string<)))

;;; Icons and badges

(defvar me/panel-icons t ;> nil draws no icon at all; t draws them on a graphic display that has a font for them
  "Non-nil draws Nerd Font icons where the display has a font for them.")

(defvar me/panel--icon-cache (make-hash-table) ;> the font lookup of a character is slow enough to matter on a board of many rows
  "Whether each icon character can be drawn: char to `yes' or `no'.")

(defun me/panel-icon (char &optional face)
  "Return the icon CHAR in FACE and a space, or \"\" when it cannot be drawn.
An icon is drawn on a graphic display with a font for CHAR, a private
use character of a Nerd Font, unless `me/panel-icons' is nil.  So a
terminal, a batch run and a machine without the font keep the plain
text."
  (if (and me/panel-icons char (display-graphic-p)
           (eq 'yes (or (gethash char me/panel--icon-cache)
                        (puthash char (if (char-displayable-p char) 'yes 'no)
                                 me/panel--icon-cache))))
      (concat (if face (propertize (string char) 'face face 'font-lock-face face) (string char)) " ")
    ""))

(defun me/panel-badge (text face)
  "Return TEXT as a badge: FACE in inverse video, a space on each side.
The spaces are only drawn, so the buffer text stays TEXT.  A badge
is text, so it grows with the font."
  (let ((face `(:inherit ,face :inverse-video t)))
    (propertize text 'face face 'font-lock-face face
                'display (propertize (concat " " text " ") 'face face))))

;;; Tabs

(defun me/panel--panels ()
  "Return the entries of `me/panel-list' whose command is defined."
  (seq-filter (lambda (panel) (fboundp (nth 1 panel))) me/panel-list))

(defun me/panel--open (command)
  "Call COMMAND, which opens a panel, in the selected window."
  (let ((display-buffer-overriding-action '(display-buffer-same-window)))
    (funcall command)))

(defun me/panel--tabs ()
  "Return the tabs of the tab line: one per panel, the current one selected."
  (mapcar (lambda (panel)
            `((name . ,(concat (me/panel-icon (nth 3 panel)) (nth 0 panel)))
              (selected . ,(equal (nth 2 panel) (buffer-name)))
              (select . ,(apply-partially #'me/panel--open (nth 1 panel)))))
          (me/panel--panels)))

(defun me/panel-next (&optional back)
  "Go to the next panel of `me/panel-list'; the previous one with BACK.
BACK is the prefix argument."
  (interactive "P")
  (let* ((panels (me/panel--panels))
         (index (or (seq-position panels (buffer-name)
                                  (lambda (panel name) (equal (nth 2 panel) name)))
                    (if back 0 -1))))
    (unless panels
      (user-error "No panel command is defined"))
    (me/panel--open (nth 1 (nth (mod (+ index (if back -1 1)) (length panels)) panels)))))

;;; Sections

(defun me/panel--label (section)
  "Return the name SECTION shows on its first line.
That is the text before its progress bar or aligned column, if any, and
before the count of a heading (\"Agents  4\"), with every run of spaces
as one space."
  (save-excursion
    (goto-char (oref section start))
    (let* ((end (line-end-position))
           (stop (point)))
      (while (and (< stop end) ;. a bar or an aligned column ends the name; a badge, drawn from a string, does not
                  (let ((display (get-text-property stop 'display)))
                    (or (null display) (stringp display))))
        (setq stop (next-single-property-change stop 'display nil end)))
      (me/panel--clean-label (buffer-substring-no-properties (point) stop)))))

(defun me/panel--clean-label (text)
  "Return TEXT, the start of a row, as a name: trimmed, without its count."
  (let ((text (string-trim text)))
    (when (string-match " \\{2,\\}[0-9]" text) ;. ponytail: a count is two spaces then a digit; a row whose title starts with a digit is named by its ID alone. Mark the name with a text property if that hurts
      (setq text (substring text 0 (match-beginning 0))))
    (string-join (split-string text) " ")))

(defun me/panel-imenu-index ()
  "Return the imenu index of a panel: every section under its path.
An entry reads \"Features › name › Q3 title\"."
  (let (index)
    (named-let walk ((section magit-root-section) (path nil))
      (dolist (child (and section (oref section children)))
        (let ((label (me/panel--label child)))
          (if (string-empty-p label)
              (walk child path)
            (push (cons (string-join (append path (list label)) " › ") (oref child start)) index)
            (walk child (append path (list label)))))))
    (nreverse index)))

(defun me/panel--reveal ()
  "Unfold the sections that hide point, after a jump."
  (let ((section (magit-current-section)))
    (while section
      (when (oref section hidden)
        (magit-section-show section))
      (setq section (oref section parent)))))

(defun me/panel-jump ()
  "Go to a top-level section of the panel, chosen by name, and unfold it.
In a panel without sections, such as the daily, ask `imenu' instead."
  (interactive)
  (if (not (and (derived-mode-p 'magit-section-mode) magit-root-section))
      (call-interactively #'imenu)
    (let* ((sections (mapcar (lambda (section) (cons (me/panel--label section) section))
                             (oref magit-root-section children)))
           (name (completing-read
                  "Section: "
                  (lambda (string predicate action) ;. keep the order of the buffer
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action sections string predicate)))
                  nil t))
           (section (cdr (assoc name sections))))
      (push-mark)
      (goto-char (oref section start))
      (magit-section-show section)
      (when (eq (window-buffer) (current-buffer)) ;. the heading at the top, its rows below
        (recenter 0)))))

(defmacro me/panel-keeping-point (&rest body)
  "Run BODY, which draws the panel again, and put point back on its row.
The row is found by its section, so point follows an entry that moved;
when the entry is gone, point stays on its line number."
  (declare (indent 0) (debug t))
  (let ((ident (make-symbol "ident")) (offset (make-symbol "offset"))
        (line (make-symbol "line")) (found (make-symbol "found")))
    `(let* ((,line (line-number-at-pos))
            (,found (magit-current-section))
            (,ident (and ,found (magit-section-ident ,found)))
            (,offset (and ,found (- ,line (line-number-at-pos (oref ,found start))))))
       ,@body
       (goto-char (point-min))
       (setq ,found (and ,ident (magit-get-section ,ident)))
       (if (not ,found)
           (forward-line (1- ,line))
         (goto-char (oref ,found start))
         (forward-line ,offset)))))

;;; Text

(defun me/panel-fit (text width)
  "Return TEXT cut to WIDTH columns, ending in an ellipsis when cut.
A cut text has the whole TEXT in its `help-echo' property: the tooltip
of the mouse, and what `me/panel-eldoc' shows in the echo area."
  (let ((cut (truncate-string-to-width text width nil nil "…")))
    (if (string= cut text)
        text
      (propertize cut 'help-echo (substring-no-properties text)))))

(defun me/panel-eldoc (&rest _)
  "Return the whole text of what the row at point shows cut, or nil.
An `eldoc-documentation-functions' member."
  (let ((pos (line-beginning-position))
        (end (line-end-position))
        texts)
    (while (< pos end)
      (let ((text (get-text-property pos 'help-echo)))
        (when (and (stringp text) (not (member text texts)))
          (push text texts)))
      (setq pos (next-single-property-change pos 'help-echo nil end)))
    (and texts (string-join (nreverse texts) "  ·  "))))

;;; Font size

;; `text-scale-adjust' remaps the default face of one buffer.  A plain
;; column number in a display space and the pixels of an image follow the
;; frame's font, not the buffer's, so a panel drawn with them comes apart
;; when its text grows.  The functions below follow the buffer's font, and
;; `me/panel-mode' draws the panel again when the scale changes, as it
;; does when the window gets another width or the theme other colours.

(defun me/panel-align (column)
  "Return a space displayed up to COLUMN of the text area.
COLUMN counts characters of the font the buffer is drawn with, so it
holds under `text-scale-adjust'; a plain number in the display property
would count characters of the frame's font."
  (propertize " " 'display `(space :align-to (,column . width))))

(defun me/panel-columns ()
  "Return how many characters fit a line of the current buffer's window.
They are characters of the buffer's font, so fewer fit when the text is
scaled up.  Without a window, return 120."
  (let ((window (get-buffer-window)))
    (if window
        (save-excursion (window-max-chars-per-line window)) ;. it selects the window, which moves point to the window's point: a redraw in a window that is not selected would insert at the top
      120)))

(defvar image-scaling-factor) ;. void in an Emacs without a window system, see `me/panel-scale'

(defun me/panel-scale ()
  "Return the scale an image of the current buffer is drawn with.
It is the scale Emacs gives images on this display, times how much
`text-scale-adjust' grew the buffer's font."
  (* (image-compute-scaling-factor
      (if (boundp 'image-scaling-factor) image-scaling-factor 1)) ;. [fix]: from Emacs 30 on the variable belongs to the image code, which an Emacs without a window system does not have
     (/ (float (default-font-width)) (max 1 (frame-char-width)))))

(declare-function svg-image "svg" (svg &rest props))

(defun me/panel--scale-map (map scale)
  "Return the image MAP, a list of rect areas, with its pixels times SCALE."
  (mapcar (pcase-lambda (`((rect . ((,x0 . ,y0) . (,x1 . ,y1))) . ,rest))
            `((rect . ((,(round (* scale x0)) . ,(round (* scale y0)))
                       . (,(round (* scale x1)) . ,(round (* scale y1)))))
              ,@rest))
          map))

(defun me/panel-image (svg &optional map)
  "Return a space that displays the svg object SVG, centred on its line.
The image grows with the buffer's font (`me/panel-scale').  MAP is an
image map of rect areas, in pixels of SVG; it is left out without a
graphic display.  In an Emacs built without SVG support return \"\":
the panel then has its text and numbers, not its drawings."
  (if (not (image-type-available-p 'svg)) ;. [fix]: `svg-image' signals there, and the whole panel failed to draw
      ""
    (require 'svg)
    (let ((scale (me/panel-scale)))
      (propertize
       " " 'display
       (apply #'svg-image svg :ascent 'center :scale scale
              (and map (display-graphic-p) ;. [fix]: `create-image' measures an image that has a map, and signals without a window system
                   (list :map (me/panel--scale-map map scale)))))))) ;. [fix]: Emacs reads an image map in the pixels of the image as drawn, scale included

(defvar-local me/panel-redraw-function nil
  "Function that draws the panel of the current buffer again, or nil.
`me/panel-mode' calls it, in the panel's window, when what the drawing
was made for changed: the text scale of the buffer, the width of its
window, the font of the frame or the theme.")

(defvar-local me/panel--drawn nil
  "The (COLUMNS . SCALE) the panel of the current buffer was drawn for.")

(defvar-local me/panel--redraw-timer nil
  "Timer of the redraw that `me/panel--redraw-soon' asked for.")

(defun me/panel--redraw (buffer)
  "Draw the panel of BUFFER again with its `me/panel-redraw-function'."
  (when (buffer-live-p buffer)
    (if-let* ((window (get-buffer-window buffer t)))
        (with-selected-window window (funcall me/panel-redraw-function)) ;. so point, and the row kept, is the window's
      (with-current-buffer buffer (funcall me/panel-redraw-function)))))

(defun me/panel--redraw-soon (&rest _)
  "Draw the panel of the current buffer again after 0.2 s without input.
A turn of the wheel changes the text scale several times, a drag changes
the width of a window many times, and a redraw reads the panel's files."
  (when me/panel-redraw-function
    (when (timerp me/panel--redraw-timer)
      (cancel-timer me/panel--redraw-timer))
    (setq me/panel--redraw-timer
          (run-with-idle-timer 0.2 nil #'me/panel--redraw (current-buffer)))))

(defun me/panel--refit (window)
  "Draw the panel in WINDOW again when it no longer fits the window.
That is when the characters that fit a line or the scale of the images
changed since the last drawing: the window got wider or narrower, or
the frame got another font.  For `window-size-change-functions'."
  (with-current-buffer (window-buffer window)
    (unless (equal me/panel--drawn (cons (me/panel-columns) (me/panel-scale)))
      (me/panel--redraw-soon))))

(defun me/panel--theme-changed (&rest _)
  "Draw every panel again: the colours of its images come from the theme.
For `enable-theme-functions'."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (me/panel--redraw-soon))))

(defun me/panel-header (&rest parts)
  "Show the strings PARTS, joined, in the header line of the current buffer.
A nil part is left out and a percent sign shows as itself."
  (setq me/panel--drawn (cons (me/panel-columns) (me/panel-scale))) ;. every panel sets its header while it draws: the moment to note what the drawing was made for
  (when me/panel-scope
    (setq parts (append parts (list "   " (propertize (concat "scope: " me/panel-scope)
                                                      'face 'warning)))))
  (setq header-line-format
        (replace-regexp-in-string "%" "%%" (apply #'concat " " (delq nil parts)) t t)))

(defun me/panel-scope-set ()
  "Pick the scope every panel shows and draw the open panels again.
An empty answer shows every scope."
  (interactive)
  (let ((scope (completing-read "Scope (empty = all): " (me/panel-scopes)
                                nil t nil nil ""))) ;. [fix]: without the "" default Vertico preselects the first scope, and RET on nothing picks it
    (setq me/panel-scope (if (equal scope "") nil scope))
    (dolist (panel me/panel-list)
      (when-let* ((buffer (get-buffer (nth 2 panel)))
                  ((buffer-local-value 'me/panel-redraw-function buffer)))
        (me/panel--redraw buffer)))))

;;; Mode

(defvar-keymap me/panel-mode-map
  :doc "Keymap of `me/panel-mode'."
  "j" #'me/panel-jump
  "v" #'me/panel-next
  "S" #'me/panel-scope-set)

(define-minor-mode me/panel-mode
  "Tabs, keys, index and echo text shared by the panel buffers.
The tab line has one tab per panel of `me/panel-list'; \\`v' goes to the
next panel, \\`j' to a top-level section and \\`S' picks the scope all
panels show.  In a panel made of
sections, imenu lists every section and the echo area shows the whole
text of a row that is cut.  A panel that sets `me/panel-redraw-function'
is drawn again when the size of its font, the width of its window or
the theme changes."
  :lighter nil
  (if (not me/panel-mode)
      (progn (tab-line-mode -1)
             (remove-hook 'text-scale-mode-hook #'me/panel--redraw-soon t)
             (remove-hook 'window-size-change-functions #'me/panel--refit t))
    (add-hook 'text-scale-mode-hook #'me/panel--redraw-soon nil t)
    (add-hook 'window-size-change-functions #'me/panel--refit nil t)
    (add-hook 'enable-theme-functions #'me/panel--theme-changed) ;. global, and added once: it only reaches the buffers that have a redraw function
    (setq-local tab-line-tabs-function #'me/panel--tabs
                tab-line-close-button-show nil
                tab-line-new-button-show nil)
    (tab-line-mode 1)
    (when (derived-mode-p 'magit-section-mode)
      (setq-local imenu-create-index-function #'me/panel-imenu-index)
      (add-hook 'imenu-after-jump-hook #'me/panel--reveal nil t)
      (when (boundp 'consult-after-jump-hook) ;. ponytail: consult loaded after the panel was opened leaves a jump into a fold hidden; reopen the panel
        (add-hook 'consult-after-jump-hook #'me/panel--reveal nil t))
      (add-hook 'eldoc-documentation-functions #'me/panel-eldoc nil t)
      (eldoc-mode 1))))

(eldoc-add-command 'magit-section-forward 'magit-section-backward ;. eldoc only speaks after a command it knows
                   'magit-section-forward-sibling 'magit-section-backward-sibling
                   'magit-section-up 'me/panel-jump)

(provide 'me-panel)
;;; me-panel.el ends here
