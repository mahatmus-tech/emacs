;;; me-panel.el --- What the panel buffers share -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "3.3") (transient "0.3.7"))
;; Keywords: tools, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The dashboard and the board (me-dashboard), the OpenSpec cockpit
;; (me-spec) and the daily (me-meeting) are read-only panels.  This
;; package holds what they share, so a panel only draws its own rows:
;;
;; - `me/panel-mode', a minor mode every panel turns on: the keys every
;;   panel shares (`me/panel-mode-map'), with their menu on ?
;;   (`me/panel-menu'), a tab line with one tab per panel
;;   (`me/panel-list'), an imenu index of every section, and the whole text
;;   of a cut row in the echo area and in a tooltip;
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
(require 'me-panel-look) ;. the palette, the icons and the faces, which load alone for the day drawing
(require 'image) ;. [fix]: not loaded in an Emacs without a window system, where `image-compute-scaling-factor' was void
(require 'imenu)
(require 'eldoc)
(require 'seq)
(require 'subr-x)
(require 'transient)

;; (NAME COMMAND BUFFER-NAME ICON LETTER) of each panel.  The letters follow
;; the global keys where they can: h as C-c h, b as C-c n b, o as C-c O.
(defvar me/panel-list ;> the panels, in tab order; one whose command is not defined is left out
  '(("Day" me/day "*Day*" ?\U000f00f0 "h") ;. nf-md-calendar_clock
    ("Zerar" me/decide "*Zerar*" ?\U000f00e2 "z") ;. nf-md-broom
    ("Dashboard" me/dashboard "*Dashboard*" ?\U000f056e "d") ;. nf-md-view_dashboard
    ("Board" me/board "*Board*" ?\U000f056d "b") ;. nf-md-view_column
    ("Cockpit" me/spec-cockpit "*OpenSpec Cockpit*" ?\U000f029a "o") ;. nf-md-gauge
    ("Daily" me/daily "*Daily*" ?\U000f00f6 "y")) ;. nf-md-calendar_today; d is the dashboard
  "The panels: a list of (NAME COMMAND BUFFER-NAME ICON LETTER), in tab order.
COMMAND opens the panel, BUFFER-NAME is the buffer it shows, ICON,
optional, the Nerd Font character of its tab and LETTER, optional,
the key that opens the panel after \\`v' (`me/panel-go-map').")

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
      (user-error "Nenhum comando de painel definido"))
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

(defvar-local me/panel-jump-function nil
  "Command of \\`j' in the panel of the current buffer, or nil.
Without one, `me/panel-jump' picks a section.")

(defun me/panel-jump ()
  "Go to a top-level section of the panel, chosen by name, and unfold it.
In a panel without sections ask `imenu' instead, and in one that sets
`me/panel-jump-function' run that."
  (interactive)
  (cond
   (me/panel-jump-function (call-interactively me/panel-jump-function))
   ((not (and (derived-mode-p 'magit-section-mode) magit-root-section))
    (call-interactively #'imenu))
   (t
    (let* ((sections (mapcar (lambda (section) (cons (me/panel--label section) section))
                             (oref magit-root-section children)))
           (name (completing-read
                  "Seção: "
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
        (recenter 0))))))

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

(defun me/panel-redraw-all ()
  "Draw every open panel of `me/panel-list' again.
A panel that fails to draw says so and does not stop the next one."
  (dolist (panel me/panel-list)
    (when-let* ((buffer (get-buffer (nth 2 panel)))
                ((buffer-local-value 'me/panel-redraw-function buffer)))
      (condition-case error
          (me/panel--redraw buffer)
        (error (message "%s: %s" (car panel) (error-message-string error)))))))

(defun me/panel-header (name &rest parts)
  "Show NAME and the strings PARTS, joined, in the header line of the buffer.
The active scope and the key of the menu follow NAME, so a narrow window
does not cut them.  A nil part is left out and a percent sign shows as
itself."
  (setq me/panel--drawn (cons (me/panel-columns) (me/panel-scale))) ;. every panel sets its header while it draws: the moment to note what the drawing was made for
  (setq header-line-format
        (replace-regexp-in-string
         "%" "%%"
         (apply #'concat " " name
                (and me/panel-scope
                     (concat "   " (propertize (concat "escopo: " me/panel-scope) 'face 'warning)))
                "   " (propertize "? teclas" 'face 'bold)
                (delq nil parts))
         t t)))

(defun me/panel-scope-set ()
  "Pick the scope every panel shows and draw the open panels again.
An empty answer shows every scope."
  (interactive)
  (let ((scope (completing-read "Escopo (vazio = todos): " (me/panel-scopes)
                                nil t nil nil ""))) ;. [fix]: without the "" default Vertico preselects the first scope, and RET on nothing picks it
    (setq me/panel-scope (if (equal scope "") nil scope))
    (me/panel-redraw-all)))

;;; Open

;; The key chooses the window, not the panel: RET opens here, `o' beside
;; and SPC beside without leaving.  So a panel only shows its item, with
;; a call that goes through `display-buffer', and the commands below
;; override what that call asks for.

(defvar-local me/panel-visit-function nil
  "Function that shows the item at point of the panel, or nil.
It shows the item with a call that goes through `display-buffer', such
as `pop-to-buffer', and either returns the window of the item or leaves
it selected.  It signals a `user-error' when there is nothing to open.")

(defconst me/panel--display-here
  '((display-buffer-reuse-window display-buffer-same-window)
    (inhibit-same-window . nil))
  "Display action of RET: a window that shows the buffer, else this one.")

(defconst me/panel--display-other
  '((display-buffer-reuse-window display-buffer-use-some-window
                                 display-buffer-pop-up-window me/panel--display-in-selected)
    (inhibit-same-window . t))
  "Display action of `o' and SPC: another window, never a new frame.")

(defun me/panel--display-in-selected (buffer alist)
  "Display BUFFER in the selected window, the last resort of `o' and SPC.
That is when every other window is a dedicated side window and this one
is too small to split.  ALIST is the action alist."
  (window--display-buffer buffer (selected-window) 'reuse alist)) ;. `display-buffer-same-window' obeys `inhibit-same-window', and a new frame would be next

(defun me/panel--visit (action)
  "Show the item at point with the display ACTION and select its window."
  (unless me/panel-visit-function
    (user-error "Nada para abrir aqui"))
  (let* ((display-buffer-overriding-action action)
         (window (funcall me/panel-visit-function)))
    (when (window-live-p window)
      (select-window window))))

(defun me/panel-visit ()
  "Open the item at point in the window of the panel."
  (interactive)
  (me/panel--visit me/panel--display-here))

(defun me/panel-visit-other ()
  "Open the item at point in another window and select it."
  (interactive)
  (me/panel--visit me/panel--display-other))

(defun me/panel-preview ()
  "Show the item at point in another window and stay in the panel."
  (interactive)
  (save-selected-window
    (me/panel--visit me/panel--display-other)))

;;; Keys

;; One meaning per key in every panel.  The commands are generic: a panel
;; only declares, in the variables below, what its items are and what it
;; alone can do.

(defvar-local me/panel-move-function nil
  "Function of \\`n' and \\`p', called with 1 or -1, or nil.
Without one, they go to the next and the previous section.")

(defvar-local me/panel-refresh-function nil
  "Command of \\`g' in the panel of the current buffer, or nil.
Without one, `me/panel-redraw-function' draws the panel again.")

(defvar-local me/panel-filter-menu nil
  "Transient of the filters of the panel, opened by \\`/', or nil.")

(defvar-local me/panel-clear-function nil
  "Function of \\`c', which removes every filter of the panel, or nil.")

(defvar-local me/panel-verb-menu nil
  "Transient of what only this panel does, opened by \\`x', or nil.")

(defvar-local me/panel-task-function nil
  "Function that returns the Org tasks of the item at point, or nil.
It returns a list of (TITLE . PLACE), where TITLE is the heading as the
panel drew it and PLACE a marker or a (FILE . POS) of that heading.  The
keys that change a task act on one of them (`me-panel-task').")

(defvar-local me/panel-decide-functions nil
  "Plist of the commands that decide on an item of the panel, or nil.
Its keys are :accept, :answer, :mark and :unmark, for \\`y', \\`e',
\\`m' and \\`U'.")

(defconst me/panel--no-marks "Este painel não tem marcas"
  "What \\`m' and \\`U' say in a panel that cannot show marks.")

(defvar-local me/panel--marks nil
  "The marked tasks of the panel, a list of (TITLE . PLACE) as its rows give.")
(put 'me/panel--marks 'permanent-local t) ;. the daily sets its mode again at each opening

(defvar-local me/panel-marks-function nil
  "Function that shows the marks of the panel, or nil: it has none.
`me/panel-show-marks' is the one of a panel of one task a row.")

(defvar-local me/panel-mark-rows-function nil
  "Function that returns the tasks a mark of the row at point stands for.
Nil means `me/panel-task-function', for a panel where every row that offers
a task to the keys is the row of that task.")

(defconst me/panel--no-filters "Este painel não tem filtros próprios; S muda o escopo"
  "What \\`/' and \\`c' say in a panel without filters of its own.")

(defun me/panel--move (step)
  "Go to the next item of the panel when STEP is 1, to the previous when -1."
  (cond (me/panel-move-function (funcall me/panel-move-function step))
        ((> step 0) (magit-section-forward))
        (t (magit-section-backward))))

(defun me/panel-next-item ()
  "Go to the next item of the panel."
  (interactive)
  (me/panel--move 1))

(defun me/panel-previous-item ()
  "Go to the previous item of the panel."
  (interactive)
  (me/panel--move -1))

(defun me/panel--run (command otherwise)
  "Call COMMAND as a key would, or signal the `user-error' OTHERWISE."
  (unless command
    (user-error "%s" otherwise))
  (call-interactively command)) ;. a refresh asks whether it was called for a key

(defun me/panel--open-menu (menu otherwise)
  "Open the transient MENU, or signal the `user-error' OTHERWISE."
  (me/panel--run menu otherwise)
  (setq prefix-arg current-prefix-arg)) ;. a number typed before the menu is for the command picked in it

(defun me/panel-refresh ()
  "Read and draw the panel again."
  (interactive)
  (me/panel--run (or me/panel-refresh-function me/panel-redraw-function)
                 "Nada para reler aqui"))

(defun me/panel-filter ()
  "Open the menu of the filters of this panel."
  (interactive)
  (me/panel--open-menu me/panel-filter-menu me/panel--no-filters))

(defun me/panel-clear ()
  "Remove every filter of this panel; the scope stays."
  (interactive)
  (me/panel--run me/panel-clear-function me/panel--no-filters))

(defun me/panel-verbs ()
  "Open the menu of the commands that only this panel has."
  (interactive)
  (me/panel--open-menu me/panel-verb-menu "Este painel não tem comandos próprios"))

(defun me/panel--decide (action)
  "Run the command this panel gives ACTION in `me/panel-decide-functions'."
  (me/panel--run (plist-get me/panel-decide-functions action)
                 "Nada para decidir neste painel"))

(defun me/panel-accept ()
  "Accept the decision on the item at point."
  (interactive)
  (me/panel--decide :accept))

(defun me/panel-answer ()
  "Answer the item at point."
  (interactive)
  (me/panel--decide :answer))

(defun me/panel-mark ()
  "Mark or unmark the Org task at point and go to the next item.
Without a task at point, run the :mark of `me/panel-decide-functions'."
  (interactive)
  (cond ((and me/panel-marks-function (me/panel--row-tasks))
         (me/panel-task-toggle-mark)
         (funcall me/panel-marks-function)
         (ignore-errors (me/panel--move 1))) ;. magit signals on the last section
        ((plist-get me/panel-decide-functions :mark) (me/panel--decide :mark))
        (me/panel-marks-function (user-error "Nada para marcar aqui"))
        (t (user-error "%s" me/panel--no-marks))))

(defun me/panel-unmark-all ()
  "Remove every mark of the panel."
  (interactive)
  (unless (or me/panel-marks-function (plist-get me/panel-decide-functions :unmark))
    (user-error "%s" me/panel--no-marks))
  (when me/panel-marks-function
    (setq me/panel--marks nil)
    (funcall me/panel-marks-function))
  (when (plist-get me/panel-decide-functions :unmark)
    (me/panel--decide :unmark)))

;;; Marks

;; A mark is the task a row offers, kept as the panel gave it, so what a
;; command does with it is checked like the task at point.

(defun me/panel--place (place)
  "Return the (FILE . POS) of PLACE, a marker or already one."
  (if (markerp place)
      (cons (and (marker-buffer place)
                 (buffer-file-name (or (buffer-base-buffer (marker-buffer place))
                                       (marker-buffer place))))
            (marker-position place))
    place))

(defun me/panel--same-task-p (a b)
  "Non-nil when A and B, two (TITLE . PLACE), are one task."
  (and (equal (car a) (car b))
       (equal (me/panel--place (cdr a)) (me/panel--place (cdr b)))))

(defun me/panel--row-tasks ()
  "Return the tasks a mark of the row at point stands for, or nil."
  (when-let* ((function (or me/panel-mark-rows-function me/panel-task-function)))
    (funcall function)))

(defun me/panel--rows ()
  "Return (BOL . TASKS) of each line that offers tasks, in buffer order.
The lines that go on with the task of the line above are one row."
  (let (rows above)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((tasks (me/panel--row-tasks)))
          (when (and tasks (not (equal tasks above))) ;. the log of a task in the daily takes several lines
            (push (cons (point) tasks) rows))
          (setq above tasks))
        (forward-line 1)))
    (nreverse rows)))

(defun me/panel--key (task)
  "Return TASK, a (TITLE . PLACE), with its place as (FILE . POS).
Two tasks are one when this is `equal' for both."
  (cons (car task) (me/panel--place (cdr task))))

(defun me/panel--find-mark (mark tasks places)
  "Return which of TASKS is MARK now, or nil.
That is the one at the same place, found in PLACES, a table of TASKS by
`me/panel--key', else the only one of the same title in the same file,
whose heading moved."
  (or (gethash (me/panel--key mark) places)
      (let ((named (seq-uniq
                    (seq-filter (lambda (task)
                                  (and (equal (car mark) (car task))
                                       (equal (car (me/panel--place (cdr mark)))
                                              (car (me/panel--place (cdr task))))))
                                tasks)
                    #'me/panel--same-task-p)))
        (and (not (cdr named)) (car named)))))

(defun me/panel--count-marks ()
  "Say in the header line how many tasks are marked."
  (let* ((header (and (stringp header-line-format) header-line-format))
         (old (and header (> (length header) 0)
                   (get-text-property 0 'me/panel-marks header)
                   (next-single-property-change 0 'me/panel-marks header (length header))))
         (rest (if old (substring header old) header))
         (n (length me/panel--marks))
         (count (and (> n 0)
                     (propertize (format " ● %d marcada%s " n (if (= n 1) "" "s"))
                                 'me/panel-marks t 'face 'warning))))
    (setq header-line-format
          (cond (count (concat count rest)) ;. first, so a narrow window does not cut it off
                ((equal rest "") nil)
                (t rest)))))

(defun me/panel-show-marks ()
  "Put a dot on the row of each marked task and count them in the header.
For the end of the drawing of a panel: a mark whose row is not there any
more is dropped."
  (remove-overlays (point-min) (point-max) 'me/panel-mark t)
  (when me/panel--marks
    (let* ((rows (me/panel--rows))
           (tasks (mapcan (lambda (row) (copy-sequence (cdr row))) rows))
           (places (make-hash-table :test 'equal))
           (marked (make-hash-table :test 'equal)))
      (dolist (task tasks)
        (puthash (me/panel--key task) task places))
      (setq me/panel--marks
            (delq nil (mapcar (lambda (mark) (me/panel--find-mark mark tasks places))
                              me/panel--marks)))
      (dolist (mark me/panel--marks)
        (puthash (me/panel--key mark) t marked))
      (pcase-dolist (`(,bol . ,offered) rows)
        (when (seq-some (lambda (task) (gethash (me/panel--key task) marked)) offered)
          (let* ((space (memq (char-after bol) '(?\s ?-)))
                 (overlay (make-overlay bol (if space (1+ bol) bol))))
            (overlay-put overlay 'me/panel-mark t)
            (overlay-put overlay 'evaporate space)
            (if space
                (overlay-put overlay 'display "●") ;. takes the place of an indent, so no column moves
              (overlay-put overlay 'before-string "● ")))))))
  (me/panel--count-marks))

(declare-function transient-get-suffix "transient" (prefix loc))

(defun me/panel--menu-row (menu key)
  "Return the description of the row of KEY in the transient MENU, or nil."
  (when-let* (((and menu (get menu 'transient--prefix))) ;. Zerar filters with a plain command
              (row (ignore-errors (transient-get-suffix menu key)))) ;. it signals on a key the menu has not
    (plist-get (if (numberp (car row)) (nth 2 row) (cdr row)) ;. [fix]: the transient of Emacs 29 puts a level before the class
               :description)))

(defun me/panel--key-hint (key)
  "Return where the command of KEY is in the menus of this panel, or nil."
  (seq-some (pcase-lambda (`(,prefix . ,menu))
              (when-let* ((row (me/panel--menu-row menu key)))
                (format "%s: agora é %s %s, %s" key prefix key row)))
            `(("x" . ,me/panel-verb-menu) ("/" . ,me/panel-filter-menu))))

(defun me/panel-free-key ()
  "Say where the command of the key typed is now, or that `?' lists the keys.
The menus of the panel are asked, so no list of moved keys can grow old."
  (interactive)
  (let ((key (key-description (vector last-command-event))))
    (user-error "%s" (or (me/panel--key-hint key)
                         (format "%s não tem função aqui; ? mostra as teclas" key)))))

(defun me/panel--go-command (name)
  "Return the command that shows the panel NAME."
  (intern (concat "me/panel-go-" (downcase name))))

(defun me/panel--make-go-map ()
  "Return the map of the keys after \\`v': one letter per panel of `me/panel-list'.
\\`v' itself goes to the next panel.  The key of a panel whose command is
not defined does nothing."
  (let ((map (make-sparse-keymap)))
    (keymap-set map "v" #'me/panel-next)
    (dolist (panel me/panel-list map)
      (pcase-let ((`(,name ,command ,_ ,_ ,letter) panel))
        (when letter
          (let ((go (me/panel--go-command name))) ;. a named command, for which-key and `describe-key'
            (defalias go (lambda () (interactive) (me/panel--open command)))
            (put go 'function-documentation (format "Show the %s panel." name))
            (keymap-set map letter
                        `(menu-item ,name ,go
                                    :filter ,(lambda (binding) (and (fboundp command) binding))))))))))

(defvar me/panel-go-map (me/panel--make-go-map) ;> the keys after v
  "Keymap of the keys after \\`v', made from `me/panel-list'.")

;;; The task keys

;; `me-panel-task' loads Org, so the panels only know where its commands are.
(autoload 'me/panel-task-state "me-panel-task" nil t)
(autoload 'me/panel-task-schedule "me-panel-task" nil t)
(autoload 'me/panel-task-deadline "me-panel-task" nil t)
(autoload 'me/panel-task-priority "me-panel-task" nil t)
(autoload 'me/panel-task-note "me-panel-task" nil t)
(autoload 'me/panel-task-refile "me-panel-task" nil t)
(autoload 'me/panel-task-clock "me-panel-task" nil t)
(autoload 'me/panel-capture "me-panel-task" nil t)
(autoload 'me/panel-undo "me-panel-task" nil t)
(autoload 'me/panel-task-toggle-mark "me-panel-task")

;;; Menu

(transient-define-prefix me/panel-menu ()
  "Mostra as teclas que valem em todos os painéis."
  [["Mover"
    ("n" "próximo item" me/panel-next-item)
    ("p" "item anterior" me/panel-previous-item)
    ("j" "ir para" me/panel-jump)]
   ["Abrir"
    ("RET" "aqui" me/panel-visit)
    ("o" "em outra janela" me/panel-visit-other)
    ("SPC" "ver sem sair do painel" me/panel-preview)]
   ["Ir"
    ("v v" "próximo painel" me/panel-next)]
   ["Filtrar"
    ("/" "filtros deste painel" me/panel-filter)
    ("c" "limpar os filtros" me/panel-clear)
    ("S" "escopo (todos os painéis)" me/panel-scope-set)]
   ["Decidir"
    ("y" "aceitar" me/panel-accept)
    ("e" "responder" me/panel-answer)
    ("m" "marcar" me/panel-mark)
    ("U" "desmarcar tudo" me/panel-unmark-all)]
   ["Painel"
    ("x" "comandos deste painel" me/panel-verbs)
    ("g" "reler" me/panel-refresh)]
   ["Task"
    ("t" "estado" me/panel-task-state)
    ("s" "agendar" me/panel-task-schedule)
    ("d" "prazo" me/panel-task-deadline)
    ("," "prioridade" me/panel-task-priority)
    ("z" "nota" me/panel-task-note)
    ("w" "mover (refile)" me/panel-task-refile)
    ("i" "relógio: iniciar ou parar" me/panel-task-clock)
    ("+" "capturar" me/panel-capture)
    ("u" "desfazer" me/panel-undo)]] ;. no q row: in a menu q closes the menu, as in Magit
  (interactive)
  (transient-setup 'me/panel-menu)
  (setq prefix-arg current-prefix-arg)) ;. `C-u' typed before ? is for the command picked in it

(let ((after "v v")) ;> one row per panel of `me/panel-list', in its order
  (dolist (panel me/panel-list)
    (pcase-let ((`(,name ,command ,_ ,_ ,letter) panel))
      (when letter
        (let ((key (concat "v " letter)))
          (transient-append-suffix 'me/panel-menu after
            (list key name (me/panel--go-command name)
                  :if (lambda () (fboundp command))))
          (setq after key))))))

;;; Mode

(defvar-keymap me/panel-mode-map
  :doc "Keymap of `me/panel-mode': the keys every panel shares."
  "n" #'me/panel-next-item
  "p" #'me/panel-previous-item
  "j" #'me/panel-jump
  "RET" #'me/panel-visit
  "o" #'me/panel-visit-other
  "SPC" #'me/panel-preview
  "v" me/panel-go-map
  "/" #'me/panel-filter
  "c" #'me/panel-clear
  "S" #'me/panel-scope-set
  "y" #'me/panel-accept
  "e" #'me/panel-answer
  "m" #'me/panel-mark
  "U" #'me/panel-unmark-all
  "t" #'me/panel-task-state
  "s" #'me/panel-task-schedule
  "d" #'me/panel-task-deadline
  "," #'me/panel-task-priority
  "z" #'me/panel-task-note
  "w" #'me/panel-task-refile
  "i" #'me/panel-task-clock
  "+" #'me/panel-capture
  "u" #'me/panel-undo
  "x" #'me/panel-verbs
  "g" #'me/panel-refresh
  "q" #'quit-window
  "?" #'me/panel-menu
  "h" #'me/panel-free-key ;. `special-mode' gives it `describe-mode', which the remaps miss
  "<remap> <self-insert-command>" #'me/panel-free-key
  "<remap> <undefined>" #'me/panel-free-key)

(define-minor-mode me/panel-mode
  "Keys, tabs, index and echo text shared by the panel buffers.
The keys in `me/panel-mode-map' mean the same in every panel, and the
tab line has one tab per panel of `me/panel-list'.  In a panel made of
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
                   'magit-section-up 'me/panel-jump
                   'me/panel-next-item 'me/panel-previous-item)

(provide 'me-panel)
;;; me-panel.el ends here
