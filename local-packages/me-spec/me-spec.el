;;; me-spec.el --- Look up OpenSpec items from any buffer -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, convenience
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; Finds an OpenSpec decision (Dn), question (Qn) or task (N.M) by its ID
;; and shows it rendered as Org, beside the Claude chat.  The store is the
;; `openspec' directory named by `me/spec-store'; the package only reads it.
;;
;; `me/spec-lookup' completes over the items of the feature and changes the
;; current buffer's worktree and branch belong to, with a live preview.
;; `me/spec-open-artifact' shows a whole proposal, design, spec or tasks file.
;; Markdown becomes Org through pandoc, so the text looks like every other
;; Org document in the reading view.

;;; Code:

(defgroup me-spec nil
  "Look up OpenSpec items from any buffer."
  :group 'tools
  :prefix "me/spec-")

(defcustom me/spec-store nil
  "Absolute path of the OpenSpec store's openspec directory.
It holds the features/ and changes/ directories.  Nil means not
configured: the commands stop with a message instead of searching."
  :type '(choice (const :tag "Not configured" nil) directory)
  :group 'me-spec)

(defun me/spec--store ()
  "Return the expanded `me/spec-store', or signal a `user-error' when unset."
  (unless me/spec-store
    (user-error "Set me/spec-store (local.el) to the store's openspec directory"))
  (expand-file-name me/spec-store))

;;; Parsing

;; An item is a plist (:id ID :kind KIND :source FILE :owner NAME :title TEXT
;; :start POS :end POS :line N :parser FN).  KIND is `question', `decision'
;; or `task'; OWNER is the feature or change the file belongs to; :start and
;; :end are positions in the file's text and :line is the 1-based line of
;; :start; :parser is the function that parses :source again.

(defvar me/spec--cache (make-hash-table :test 'equal)
  "Parsed items per parser and file, dropped when the file changes.
Keys are (PARSER . FILE); values are (STAMP OWNER . ITEMS).")

(defun me/spec--cached (parser file owner fn)
  "Return the items FN parses from FILE, cached under PARSER and OWNER.
PARSER is the function symbol that calls this one, FILE and OWNER its
arguments; each item gets it as its :parser.  FN runs in a temp buffer
holding FILE's text and receives FILE and OWNER.  The cache entry is
dropped when FILE's modification time or size changes.  A missing FILE
has no items."
  (let* ((attrs (file-attributes file))
         (stamp (and attrs (list (file-attribute-modification-time attrs)
                                 (file-attribute-size attrs))))
         (key (cons parser file))
         (hit (gethash key me/spec--cache)))
    (if (and hit (equal (car hit) stamp) (equal (cadr hit) owner))
        (cddr hit)
      (let ((items (when stamp
                     (with-temp-buffer
                       (let ((coding-system-for-read 'utf-8))
                         (insert-file-contents file))
                       (mapcar (lambda (item) (append item (list :parser parser)))
                               (funcall fn file owner))))))
        (puthash key (cons stamp (cons owner items)) me/spec--cache)
        items))))

(defun me/spec--item (id kind file owner title start end)
  "Return an item plist for ID of KIND found in FILE of OWNER.
TITLE is its title; START and END delimit its block in the buffer
being parsed, which holds FILE's text."
  (list :id id :kind kind :source file :owner owner :title title
        :start start :end end :line (line-number-at-pos start)))

(defun me/spec--in-fence-p (&optional pos)
  "Return non-nil when POS, default point, is inside a fenced code block.
The fence lines before POS's line are counted from the start of the
buffer: an odd count means a fence is open.  Match data is kept."
  (save-match-data
    (save-excursion
      (goto-char (or pos (point)))
      (forward-line 0)
      (let ((limit (point))
            (count 0))
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*```" limit t)
          (setq count (1+ count)))
        (= (% count 2) 1)))))

(defun me/spec--search-outside-fence (regexp &optional bound)
  "Search forward for REGEXP, skipping matches inside a fenced code block.
Like `re-search-forward' with BOUND and no error: return non-nil and
leave the match data on the first match outside a fence, else nil."
  (let (found)
    (while (and (not found) (re-search-forward regexp bound t))
      (unless (me/spec--in-fence-p (match-beginning 0))
        (setq found t)))
    found))

(defun me/spec--decisions-in-buffer (file owner)
  "Return the question and decision items of the buffer holding FILE.
OWNER is the feature the file belongs to.  A \"## Qn.\" block yields
the question Qn, and also the decision Dn when it has a
\"- Decision: Dn\" line."
  (let (items)
    (goto-char (point-min))
    (while (me/spec--search-outside-fence "^## Q\\([0-9]+\\)\\. \\(.*\\)$")
      (let* ((start (match-beginning 0))
             (qid (concat "Q" (match-string-no-properties 1)))
             (qtitle (string-trim (match-string-no-properties 2)))
             (end (save-excursion
                    (if (me/spec--search-outside-fence "^## ")
                        (match-beginning 0)
                      (point-max)))))
        (push (me/spec--item qid 'question file owner qtitle start end) items)
        (save-excursion
          (goto-char start)
          (when (me/spec--search-outside-fence
                 "^- Decision: \\(D[0-9]+\\) ([^)]*): \\(.*\\)$" end)
            (push (me/spec--item (match-string-no-properties 1) 'decision
                                 file owner
                                 (string-trim (match-string-no-properties 2))
                                 start end)
                  items)))))
    (nreverse items)))

(defun me/spec--parse-decisions (file owner)
  "Return the question and decision items of the decisions.md FILE.
OWNER is the feature name.  Each item is a plist, see \"Parsing\"."
  (me/spec--cached 'me/spec--parse-decisions file owner
                   #'me/spec--decisions-in-buffer))

(defun me/spec--design-in-buffer (file owner)
  "Return the decision items of the buffer holding the design.md FILE.
OWNER is the change name.  A heading \"Decision N\", \"DN:\" or \"DN.\"
at any level yields the item DN; its block runs to the next heading
of the same or a higher level."
  (let (items)
    (goto-char (point-min))
    (while (me/spec--search-outside-fence
            "^\\(#+\\) \\(?:Decision \\([0-9]+\\)\\|D\\([0-9]+\\)[:.]\\)[: ]*\\(.*\\)$")
      (let* ((start (match-beginning 0))
             (level (length (match-string 1)))
             (id (concat "D" (or (match-string-no-properties 2)
                                 (match-string-no-properties 3))))
             (title (string-trim (match-string-no-properties 4)))
             (end (save-excursion
                    (let (found)
                      (while (and (not found)
                                  (me/spec--search-outside-fence "^\\(#+\\) "))
                        (when (<= (length (match-string 1)) level)
                          (setq found (match-beginning 0))))
                      (or found (point-max))))))
        (push (me/spec--item id 'decision file owner title start end) items)))
    (nreverse items)))

(defun me/spec--parse-design (file owner)
  "Return the decision items of the design.md FILE.
OWNER is the change name.  Each item is a plist, see \"Parsing\"."
  (me/spec--cached 'me/spec--parse-design file owner
                   #'me/spec--design-in-buffer))

(defun me/spec--tasks-in-buffer (file owner)
  "Return the task items of the buffer holding the tasks.md FILE.
OWNER is the change name.  A checkbox line numbered N.M yields the
item N.M, titled with its checkbox state; its block runs to the next
checkbox line or \"## \" heading."
  (let (items)
    (goto-char (point-min))
    (while (me/spec--search-outside-fence
            "^- \\[\\([ xX]\\)\\] \\([0-9]+\\.[0-9]+\\) \\(.*\\)$")
      (let* ((start (match-beginning 0))
             (state (if (equal (match-string 1) " ") "[ ]" "[x]"))
             (id (match-string-no-properties 2))
             (title (concat state " " (string-trim (match-string-no-properties 3))))
             (end (save-excursion
                    (if (me/spec--search-outside-fence "^\\(?:- \\[\\|## \\)")
                        (match-beginning 0)
                      (point-max)))))
        (push (me/spec--item id 'task file owner title start end) items)))
    (nreverse items)))

(defun me/spec--parse-tasks (file owner)
  "Return the task items of the tasks.md FILE.
OWNER is the change name.  Each item is a plist, see \"Parsing\"."
  (me/spec--cached 'me/spec--parse-tasks file owner
                   #'me/spec--tasks-in-buffer))

;;; Scope

(declare-function project-root "project" (project))

(defun me/spec--subdirs (dir)
  "Return the sorted names of the directories directly under DIR.
Names starting with a dot are left out."
  (when (file-directory-p dir)
    (seq-filter (lambda (name) (file-directory-p (expand-file-name name dir)))
                (directory-files dir nil "\\`[^.]"))))

(defun me/spec--goal (file)
  "Return (:worktree DIR :branch NAME :changes LIST) read from goal.md FILE.
The values come from the lines \"- Worktree:\", \"- Branch:\" and
\"- Changes:\"; the changes are the backticked names on their line, and
the branch is the first word after its label.  Missing fields are nil."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((strip (lambda (s) (string-trim s "[ \t`]+" "[ \t`]+")))
            worktree branch changes)
        (goto-char (point-min))
        (when (re-search-forward "^- Worktree: *\\(.*\\)$" nil t)
          (setq worktree (funcall strip (match-string-no-properties 1))))
        (goto-char (point-min))
        (when (re-search-forward "^- Branch: *`?\\([^ `\n]+\\)" nil t)
          (setq branch (match-string-no-properties 1)))
        (goto-char (point-min))
        (when (re-search-forward "^- Changes:" nil t)
          (let ((eol (line-end-position)))
            (while (re-search-forward "`\\([^`\n]+\\)`" eol t)
              (push (match-string-no-properties 1) changes))))
        (list :worktree worktree :branch branch :changes (nreverse changes))))))

(defun me/spec--same-dir-p (a b)
  "Return non-nil when the directories A and B are the same place."
  (and a b
       (equal (directory-file-name (file-truename a))
              (directory-file-name (file-truename b)))))

(defun me/spec--scope (dir branch)
  "Return the features and changes in scope for DIR on BRANCH.
The result is (:features NAMES :changes NAMES :matched BOOL).  The
features are those whose goal.md names DIR as worktree and BRANCH as
branch, the changes are the ones they list, plus an active change
named BRANCH.  With no match, every feature and every active change
is in scope and :matched is nil."
  (let* ((store (me/spec--store))
         (features-dir (expand-file-name "features" store))
         (active (seq-remove (lambda (name) (equal name "archive"))
                             (me/spec--subdirs (expand-file-name "changes" store))))
         (all-features (seq-remove (lambda (name) (string-prefix-p "_" name))
                                   (me/spec--subdirs features-dir)))
         features changes)
    (dolist (name all-features)
      (let ((goal (me/spec--goal (expand-file-name (concat name "/goal.md")
                                                   features-dir))))
        (when (and goal branch
                   (me/spec--same-dir-p dir (plist-get goal :worktree))
                   (equal branch (plist-get goal :branch)))
          (push name features)
          (setq changes (append changes (plist-get goal :changes))))))
    (when (and branch (member branch active))
      (setq changes (append changes (list branch))))
    (setq features (nreverse features)
          changes (delete-dups changes))
    (if (or features changes)
        (list :features features :changes changes :matched t)
      (list :features all-features :changes active :matched nil))))

(defun me/spec--context ()
  "Return (DIR . BRANCH) for the current buffer.
DIR is the project root of `default-directory', or `default-directory'
itself outside a project.  BRANCH is the Git branch checked out in DIR,
nil when Git fails."
  (let* ((project (project-current))
         (dir (if project (project-root project) default-directory))
         (branch (let ((default-directory dir))
                   (condition-case nil
                       (car (process-lines "git" "rev-parse" "--abbrev-ref" "HEAD"))
                     (error nil)))))
    (cons dir branch)))

(defun me/spec--items (scope)
  "Return a fresh list of the items of SCOPE, the feature items first.
SCOPE is a plist as returned by `me/spec--scope'.  Missing files are
skipped.  The per-file lists are cached, so they are copied, never
modified."
  (let ((store (me/spec--store)))
    (copy-sequence
     (apply #'append
            (append
             (mapcar (lambda (name)
                       (me/spec--parse-decisions
                        (expand-file-name
                         (format "features/%s/decisions.md" name) store)
                        name))
                     (plist-get scope :features))
             (mapcar (lambda (name)
                       (append
                        (me/spec--parse-design
                         (expand-file-name
                          (format "changes/%s/design.md" name) store)
                         name)
                        (me/spec--parse-tasks
                         (expand-file-name
                          (format "changes/%s/tasks.md" name) store)
                         name)))
                     (plist-get scope :changes)))))))

(defun me/spec--id-at-point ()
  "Return the OpenSpec ID (Qn, Dn or N.M) at point, or nil.
Only the text of the current line is read, so it works in a terminal
buffer.  An ID that ends at point counts as at point.  The match is
case-sensitive and bounded by explicit character classes, not by
symbol boundaries, so Markdown and prose punctuation around the ID
\(`**D27**', `D27-D30', `Q3/D4') does not hide it and the result does
not depend on the buffer's major mode."
  (save-excursion
    (let ((pos (point))
          (eol (line-end-position))
          (case-fold-search nil)
          found)
      (goto-char (line-beginning-position))
      (while (and (not found)
                  (re-search-forward
                   (concat "\\(?:^\\|[^[:alnum:]_.]\\)"
                           "\\([QD][0-9]+\\|[0-9]+\\.[0-9]+\\)"
                           "\\(?:$\\|[^[:alnum:]]\\)")
                   eol t))
        (let ((id (match-string-no-properties 1))
              (beg (match-beginning 1))
              (end (match-end 1)))
          ;; A dotted number with more parts (1.2.3) is not a task ID; a
          ;; sentence-final "1.2." is.  The "." before a part is already
          ;; excluded by the leading delimiter, so 2.3 of 1.2.3 never matches.
          (when (and (<= beg pos end)
                     (not (and (string-match-p "\\." id)
                               (save-excursion
                                 (goto-char end)
                                 (looking-at-p "\\.[0-9]")))))
            (setq found id))
          ;; The trailing delimiter may be the leading one of the next ID.
          (goto-char end)))
      found)))

;;; Rendering

(declare-function org-link-make-string "ol" (link &optional description))

(defconst me/spec-buffer-name "*OpenSpec*"
  "Name of the one buffer that shows rendered OpenSpec text.")

(defun me/spec--current-item (item)
  "Return ITEM as its source file reads now, or nil when it is gone.
The file is parsed again with ITEM's :parser, which the cache makes
free while the file is unchanged, and the item with the same :id,
:kind and :owner is returned, so its :start, :end and :line follow the
file's current text."
  (let ((parser (plist-get item :parser)))
    (when parser
      (seq-find (lambda (new)
                  (and (equal (plist-get new :id) (plist-get item :id))
                       (eq (plist-get new :kind) (plist-get item :kind))
                       (equal (plist-get new :owner) (plist-get item :owner))))
                (funcall parser (plist-get item :source)
                         (plist-get item :owner))))))

(defun me/spec--item-markdown (item)
  "Return the Markdown block of ITEM, read from its source file."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents (plist-get item :source)))
    (buffer-substring-no-properties
     (min (plist-get item :start) (point-max))
     (min (plist-get item :end) (point-max)))))

(defun me/spec--pandoc (markdown)
  "Return MARKDOWN converted to Org by pandoc, or nil when it fails."
  (condition-case nil
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8)
              (coding-system-for-write 'utf-8))
          (insert markdown)
          (when (zerop (call-process-region
                        (point-min) (point-max) "pandoc" t '(t nil) nil
                        "-f" "gfm" "-t" "org" "--wrap=none"))
            (buffer-substring-no-properties (point-min) (point-max)))))
    (error nil)))

(defun me/spec--render (title markdown source line)
  "Fill the OpenSpec buffer with MARKDOWN as read-only Org and return it.
The buffer starts with a TITLE line and a link to SOURCE at LINE.  The
Markdown goes through pandoc; when that fails the raw Markdown is
shown instead and a message says so.  Org mode runs after the text is
in place, so the reading view (`org-mode-hook') applies."
  (require 'ol)
  (let ((buffer (get-buffer-create me/spec-buffer-name))
        (org (me/spec--pandoc markdown)))
    (unless org
      (message "pandoc failed; showing Markdown"))
    (with-current-buffer buffer
      (when (bound-and-true-p view-mode)
        (view-mode -1))
      (setq buffer-read-only nil)
      (erase-buffer)
      ;; `org-link-make-string' escapes brackets, so a path with spaces or
      ;; brackets still opens.
      (insert (format "#+TITLE: %s\n%s\n\n" title
                      (org-link-make-string
                       (format "file:%s::%d" source line)
                       (format "%s:%d" source line)))
              (or org markdown))
      (org-mode)
      (goto-char (point-min))
      (view-mode 1))
    buffer))

(defun me/spec--display-in-main (buffer alist)
  "Display BUFFER in the frame's main window, the last resort of `me/spec--show'.
Used when every other window is a dedicated side window and the main
window is too small to split, so `display-buffer' would otherwise fall
back to a new frame.  ALIST is the action alist."
  (let ((window (window-main-window)))
    (unless (window-live-p window)      ; several normal windows: take one of them
      (setq window (get-largest-window nil t)))
    (when (window-live-p window)
      (window--display-buffer buffer window 'reuse alist))))

(defun me/spec--show (buffer)
  "Display BUFFER beside the current window and return that window.
The buffer reuses the window that already shows it, else goes to
another window or a split of one, so side windows such as the Claude
chat stay.  When none of those works it replaces the main window: it
never opens a new frame."
  (display-buffer buffer
                  '((display-buffer-reuse-window display-buffer-use-some-window
                     display-buffer-pop-up-window me/spec--display-in-main)
                    (inhibit-same-window . t))))

(defun me/spec--show-item (item)
  "Render ITEM, a plist as described in \"Parsing\", and show it.
The text and the link line come from the file as it reads now, not
from ITEM's offsets, which a rewrite of the file may have moved.
Return the window that shows it, or nil, after a message, when ITEM is
gone from its file."
  (let ((fresh (me/spec--current-item item)))
    (if fresh
        (me/spec--show
         (me/spec--render (format "%s %s" (plist-get fresh :id)
                                  (plist-get fresh :owner))
                          (me/spec--item-markdown fresh)
                          (plist-get fresh :source)
                          (plist-get fresh :line)))
      (message "OpenSpec item %s is gone from %s"
               (plist-get item :id) (plist-get item :source))
      nil)))

;;; Lookup

(declare-function consult--read "consult" (table &rest options))
(declare-function consult--lookup-member "consult" (selected candidates &rest _))

(defun me/spec--owner-at-point (names)
  "Return the one of NAMES written on the current line, or nil.
A name counts only as a whole word: the characters around it are not
letters, digits or hyphens.  The longest name wins, so a change named
after its feature plus a suffix is not taken for the feature."
  (let ((line (buffer-substring-no-properties (line-beginning-position)
                                              (line-end-position))))
    (car (sort (seq-filter
                (lambda (name)
                  (string-match-p (concat "\\(?:^\\|[^[:alnum:]-]\\)"
                                          (regexp-quote name)
                                          "\\(?:$\\|[^[:alnum:]-]\\)")
                                  line))
                names)
               (lambda (a b) (> (length a) (length b)))))))

(defun me/spec--candidates (items id &optional owner)
  "Return completion candidates for ITEMS, those with ID first.
Each candidate is \"ID  owner  title\" carrying its item as the text
property `me-spec-item'.  Items keep their order within the groups, so
when ITEMS lists features before changes, a feature's item comes before
a change's one with the same ID.  The item with ID whose owner is OWNER
comes before all.  ID and OWNER may be nil."
  (let* ((candidates
          (mapcar (lambda (item)
                    (propertize (format "%s  %s  %s"
                                        (plist-get item :id)
                                        (plist-get item :owner)
                                        (plist-get item :title))
                                'me-spec-item item))
                  items))
         (match (lambda (candidate)
                  (equal (plist-get (get-text-property 0 'me-spec-item candidate)
                                    :id)
                         id))))
    (let* ((owned (lambda (candidate)
                    (and (funcall match candidate)
                         (equal (plist-get (get-text-property 0 'me-spec-item candidate)
                                           :owner)
                                owner))))
           (first (and owner (seq-filter owned candidates)))
           (rest (seq-remove owned candidates)))
      (append first
              (if id
                  (append (seq-filter match rest) (seq-remove match rest))
                rest)))))

(defun me/spec--group (candidate transform)
  "Group function for the lookup: the owner of CANDIDATE's item.
When TRANSFORM is non-nil return CANDIDATE unchanged."
  (if transform
      candidate
    (plist-get (get-text-property 0 'me-spec-item candidate) :owner)))

(defun me/spec--lookup-state ()
  "Return a fresh consult state function for one lookup.
The function takes ACTION and CANDIDATE.  ACTION `preview' with a
candidate shows that item; the first time it does, the function
remembers the window the view took and the buffer that window showed
before (unless it was already the view); an item gone from its file
shows no window and records nothing.  A window the view had to create
is remembered too.  ACTION `preview' with a nil candidate is consult's
reset, sent before exit and on abort: it puts the remembered buffer
back, deletes the window the preview created and forgets the record.
ACTION `return' with a candidate shows the chosen item, after the
reset.  The record lives in the closure, so it never leaks into
another lookup."
  (let (window buffer created)
    (lambda (action candidate)
      (cond
       ((and (eq action 'preview) candidate)
        (let* ((before (mapcar (lambda (w) (cons w (window-buffer w)))
                               (window-list)))
               (shown (me/spec--show-item
                       (get-text-property 0 'me-spec-item candidate)))
               (old (cdr (assq shown before))))
          (when (and (window-live-p shown) (null created)
                     (null (assq shown before)))
            (setq created shown))
          (unless (or window (null old)
                      (equal (buffer-name old) me/spec-buffer-name))
            (setq window shown
                  buffer old))))
       ((eq action 'preview)
        (when (and (window-live-p window) (buffer-live-p buffer))
          (set-window-buffer window buffer))
        (when (and (window-live-p created) (window-deletable-p created))
          (delete-window created))
        (setq window nil
              buffer nil
              created nil))
       ((and (eq action 'return) candidate)
        (me/spec--show-item (get-text-property 0 'me-spec-item candidate)))))))

;;;###autoload
(defun me/spec-lookup ()
  "Show an OpenSpec decision, question or task chosen with a live preview.
The candidates are the items of the feature and changes the current
worktree and branch belong to, or of every change and feature when none
matches.  The ID under point, such as D27, is the initial input.  When
the line also names a feature or change of the store (\"D9 of
emacs-openspec-deliveries\"), that one's items join the candidates and
its item with the ID comes first.  The preview appears once the
selection rests for 0.25 seconds."
  (interactive)
  (let* ((found (me/spec--lookup-candidates))
         (id (car found))
         (candidates (cdr found)))
    (require 'consult)
    (unless candidates
      (user-error "No OpenSpec items found for this context"))
    (consult--read candidates
                   :prompt "OpenSpec item: "
                   :initial id
                   :group #'me/spec--group
                   :state (me/spec--lookup-state)
                   :preview-key '(:debounce 0.25 any)
                   :lookup #'consult--lookup-member
                   :require-match t
                   :sort nil)
    nil))

(defun me/spec--lookup-candidates (&optional id)
  "Return (ID . CANDIDATES) for a lookup from the current line.
ID defaults to the one under point.  The candidates come from the scope
of the current worktree and branch, plus the feature or change named on
the line; see `me/spec-lookup'."
  (let* ((store (me/spec--store))
         (context (me/spec--context))
         (scope (me/spec--scope (car context) (cdr context)))
         (features (seq-remove (lambda (name) (string-prefix-p "_" name))
                               (me/spec--subdirs (expand-file-name "features" store))))
         (changes (seq-remove (lambda (name) (equal name "archive"))
                              (me/spec--subdirs (expand-file-name "changes" store))))
         (owner (me/spec--owner-at-point (append features changes)))
         (key (if (member owner features) :features :changes))
         (scope (if (or (null owner) (member owner (plist-get scope key)))
                    scope
                  (plist-put (copy-sequence scope) key
                             (cons owner (plist-get scope key)))))
         (id (or id (me/spec--id-at-point))))
    (cons id (me/spec--candidates (me/spec--items scope) id owner))))

(defun me/spec--read-item (id)
  "Return the item with ID for the current line, asking only when needed.
The first candidate is taken without a question when it is the only one
with ID, or when its owner is named on the line; otherwise the
candidates are offered with ID as the initial input."
  (let* ((candidates (cdr (me/spec--lookup-candidates id)))
         (item-of (lambda (c) (get-text-property 0 'me-spec-item c)))
         (exact (seq-filter (lambda (c) (equal (plist-get (funcall item-of c) :id) id))
                            candidates))
         (owner (me/spec--owner-at-point
                 (delete-dups (mapcar (lambda (c) (plist-get (funcall item-of c) :owner))
                                      exact)))))
    (cond ((null candidates) (user-error "No OpenSpec items found for this context"))
          ((or (= (length exact) 1)
               (and owner (equal (plist-get (funcall item-of (car exact)) :owner) owner)))
           (funcall item-of (car exact)))
          (t (require 'consult)
             (funcall item-of
                      (consult--read candidates
                                     :prompt "OpenSpec item: "
                                     :initial id
                                     :group #'me/spec--group
                                     :lookup #'consult--lookup-member
                                     :require-match t
                                     :sort nil))))))

(defun me/spec--visit-item (item)
  "Visit the source file of ITEM in another window, ready to write.
A question lands after the label of its \"- Answer:\" line; any other
item on its first line.  Signal a `user-error' when ITEM is gone."
  (let ((fresh (or (me/spec--current-item item)
                   (user-error "%s is gone from %s" (plist-get item :id)
                               (plist-get item :source)))))
    (find-file-other-window (plist-get fresh :source))
    (widen)
    (goto-char (point-min))
    (forward-line (1- (plist-get fresh :line)))
    (when (eq (plist-get fresh :kind) 'question)
      (let ((end (save-excursion (forward-line 1)
                                 (if (re-search-forward "^## " nil t) (match-beginning 0) (point-max)))))
        (re-search-forward "^- Answer: *" end t)))))

;;;###autoload
(defun me/spec-show-id (id)
  "Show the OpenSpec item with ID, read for the current line."
  (interactive (list (or (me/spec--id-at-point) (read-string "OpenSpec ID: "))))
  (me/spec--show-item (me/spec--read-item id)))

;;;###autoload
(defun me/spec-visit-id (id)
  "Visit the source of the OpenSpec item with ID, ready to write."
  (interactive (list (or (me/spec--id-at-point) (read-string "OpenSpec ID: "))))
  (me/spec--visit-item (me/spec--read-item id)))

;;; Artifacts

(defun me/spec--owner-entry (name kind parent)
  "Return an owner entry (:name NAME :kind KIND :dir DIR) for NAME under PARENT.
KIND is `change', `feature' or `archived'."
  (list :name name :kind kind :dir (expand-file-name name parent)))

(defun me/spec--artifact-owners (scope)
  "Return the owner entries whose files can be opened, in offering order.
SCOPE is a plist as returned by `me/spec--scope'.  The order is the
in-scope changes, the in-scope features, the other active changes and
the archived changes.  An in-scope name with no directory is left out."
  (let* ((store (me/spec--store))
         (changes-dir (expand-file-name "changes" store))
         (features-dir (expand-file-name "features" store))
         (archive-dir (expand-file-name "archive" changes-dir))
         (active (seq-remove (lambda (name) (equal name "archive"))
                             (me/spec--subdirs changes-dir)))
         (in-changes (seq-filter (lambda (name) (member name active))
                                 (plist-get scope :changes)))
         (in-features (seq-filter
                       (lambda (name)
                         (file-directory-p (expand-file-name name features-dir)))
                       (plist-get scope :features))))
    (append
     (mapcar (lambda (name) (me/spec--owner-entry name 'change changes-dir))
             in-changes)
     (mapcar (lambda (name) (me/spec--owner-entry name 'feature features-dir))
             in-features)
     (mapcar (lambda (name) (me/spec--owner-entry name 'change changes-dir))
             (seq-remove (lambda (name) (member name in-changes)) active))
     (mapcar (lambda (name) (me/spec--owner-entry name 'archived archive-dir))
             (me/spec--subdirs archive-dir)))))

(defun me/spec--artifact-files (owner-dir kind)
  "Return the existing artifact files of OWNER-DIR, relative to it.
For KIND `feature' they are goal.md, decisions.md, report.md and the
highest-numbered rounds/NN.md; for any other kind (a change) they are
proposal.md, design.md, every specs/**/spec.md and tasks.md."
  (let ((candidates
         (if (eq kind 'feature)
             (list "goal.md" "decisions.md" "report.md"
                   (let* ((rounds-dir (expand-file-name "rounds" owner-dir))
                          (rounds (when (file-directory-p rounds-dir)
                                    (directory-files rounds-dir nil
                                                     "\\`[0-9]+\\.md\\'"))))
                     (when rounds
                       (concat "rounds/"
                               (car (last (sort rounds
                                                (lambda (a b)
                                                  (< (string-to-number a)
                                                     (string-to-number b))))))))))
           (append (list "proposal.md" "design.md")
                   (mapcar (lambda (file) (file-relative-name file owner-dir))
                           (let ((specs (expand-file-name "specs" owner-dir)))
                             (when (file-directory-p specs)
                               (directory-files-recursively
                                specs "\\`spec\\.md\\'"))))
                   (list "tasks.md")))))
    (seq-filter (lambda (rel)
                  (and rel (file-regular-p (expand-file-name rel owner-dir))))
                candidates)))

(defun me/spec--read-ordered (prompt alist)
  "Read a key of ALIST with PROMPT, keeping its order, and return its value.
Signal a `user-error' when the answer is not a key of ALIST, which
`completing-read' still allows for an empty answer."
  (let* ((choice (completing-read
                  prompt
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action alist string predicate)))
                  nil t))
         (cell (assoc choice alist)))
    (unless cell
      (user-error "No choice made"))
    (cdr cell)))

(defun me/spec--show-file (title file)
  "Render the whole Markdown FILE as Org under TITLE and show it.
FILE is read as UTF-8 and the link line of the view points at its
line 1.  Return the window that shows it."
  (me/spec--show
   (me/spec--render title
                    (with-temp-buffer
                      (let ((coding-system-for-read 'utf-8))
                        (insert-file-contents file))
                      (buffer-string))
                    file 1)))

;;;###autoload
(defun me/spec-open-artifact ()
  "Show a whole OpenSpec file, rendered as Org, chosen by owner then file.
The owner is a change or a feature: those of the current worktree and
branch come first, then the other active changes, then archived ones.
A change offers its proposal, design, specs and tasks; a feature its
goal, decisions, report and latest round."
  (interactive)
  (me/spec--store)
  (let* ((context (me/spec--context))
         (scope (me/spec--scope (car context) (cdr context)))
         (entries (me/spec--artifact-owners scope)))
    (unless entries
      (user-error "No OpenSpec change or feature found"))
    (let* ((owner (me/spec--read-ordered
                   "OpenSpec change or feature: "
                   (mapcar (lambda (entry)
                             (cons (format "%s  (%s)" (plist-get entry :name)
                                           (plist-get entry :kind))
                                   entry))
                           entries)))
           (dir (plist-get owner :dir))
           (files (me/spec--artifact-files dir (plist-get owner :kind))))
      (unless files
        (user-error "No artifacts in %s" (plist-get owner :name)))
      (let* ((rel (me/spec--read-ordered
                   (format "%s file: " (plist-get owner :name))
                   (mapcar (lambda (file) (cons file file)) files)))
             (file (expand-file-name rel dir)))
        (me/spec--show-file (format "%s/%s" (plist-get owner :name) rel) file)
        nil))))

(provide 'me-spec)
;;; me-spec.el ends here
