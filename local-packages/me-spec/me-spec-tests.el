;;; me-spec-tests.el --- Tests for me-spec -*- lexical-binding: t -*-

;; Run:  make test

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-spec)

(defmacro me-spec-tests--with-file (var text &rest body)
  "Run BODY with VAR bound to a temp file that holds TEXT."
  (declare (indent 2))
  `(let ((,var (make-temp-file "me-spec" nil ".md" ,text)))
     (unwind-protect (progn ,@body)
       (delete-file ,var))))

(defun me-spec-tests--ids (items)
  "Return the IDs of ITEMS."
  (mapcar (lambda (i) (plist-get i :id)) items))

(ert-deftest me-spec-store-unset ()
  "An unset store signals a user-error that names the setting."
  (let ((me/spec-store nil))
    (let ((err (should-error (me/spec--store) :type 'user-error)))
      (should (string-match-p "me/spec-store" (cadr err))))))

(ert-deftest me-spec-parse-decisions ()
  "Q blocks yield questions, and decisions when they have a Decision line."
  (me-spec-tests--with-file f
      (concat "# Decisions: f\n\nintro\n\n"
              "## Q1. Which base?\n- Asked: today\n"
              "- Decision: D1 (2026-12-04): Use the official base.\n\n"
              "## Q2. Open one?\n- Asked: today\n- Answer: none yet\n")
    (let* ((items (me/spec--parse-decisions f "feat"))
           (q1 (nth 0 items))
           (d1 (nth 1 items)))
      (should (equal (me-spec-tests--ids items) '("Q1" "D1" "Q2")))
      (should (equal (plist-get q1 :title) "Which base?"))
      (should (equal (plist-get d1 :title) "Use the official base."))
      (should (eq (plist-get q1 :kind) 'question))
      (should (eq (plist-get d1 :kind) 'decision))
      (should (equal (plist-get d1 :owner) "feat"))
      (should (equal (plist-get d1 :source) f))
      (should (= (plist-get q1 :start) (plist-get d1 :start)))
      (should (= (plist-get q1 :end) (plist-get d1 :end)))
      (should (= (plist-get q1 :line) 5))
      (should (= (plist-get (nth 2 items) :start) (plist-get q1 :end))))))

(defun me-spec-tests--block (item)
  "Return the text of ITEM's block, read back from its source file."
  (with-temp-buffer
    (insert-file-contents (plist-get item :source))
    (buffer-substring-no-properties (plist-get item :start)
                                    (plist-get item :end))))

(ert-deftest me-spec-parse-design ()
  "Decision headings in the three formats yield D1 D2 D3."
  (me-spec-tests--with-file f
      (concat "## Decisions\n\n"
              "### Decision 1: A\nbody one\n\n"
              "### D2: B\nbody two\n\n"
              "### D3. C\nbody three\n#### Detail\nmore\n\n"
              "## Risks\nnone\n")
    (let ((items (me/spec--parse-design f "chg")))
      (should (equal (me-spec-tests--ids items) '("D1" "D2" "D3")))
      (should (equal (mapcar (lambda (i) (plist-get i :title)) items)
                     '("A" "B" "C")))
      (should (cl-every (lambda (i) (eq (plist-get i :kind) 'decision)) items))
      (should (equal (plist-get (nth 0 items) :owner) "chg"))
      (should (string-match-p "body one" (me-spec-tests--block (nth 0 items))))
      (should-not (string-match-p "D2" (me-spec-tests--block (nth 0 items))))
      (should (string-match-p "#### Detail" (me-spec-tests--block (nth 2 items))))
      (should (string-match-p "more" (me-spec-tests--block (nth 2 items))))
      (should-not (string-match-p "Risks" (me-spec-tests--block (nth 2 items)))))))

(ert-deftest me-spec-parse-tasks ()
  "Numbered checkbox lines yield tasks with their state and detail lines."
  (me-spec-tests--with-file f
      (concat "## 3. Group\n\n"
              "- [x] 3.2 Add table\n  - Files: a.el\n  - Do: it\n"
              "- [ ] 3.3 Next one\n  - Files: b.el\n"
              "- [ ] loose item without a number\n"
              "## 4. Other\n- [X] 4.1 Done\n")
    (let ((items (me/spec--parse-tasks f "chg")))
      (should (equal (me-spec-tests--ids items) '("3.2" "3.3" "4.1")))
      (should (equal (mapcar (lambda (i) (plist-get i :title)) items)
                     '("[x] Add table" "[ ] Next one" "[x] Done")))
      (should (eq (plist-get (car items) :kind) 'task))
      (should (string-match-p "  - Do: it" (me-spec-tests--block (nth 0 items))))
      (should-not (string-match-p "Next one" (me-spec-tests--block (nth 0 items))))
      (should-not (string-match-p "loose" (me-spec-tests--block (nth 1 items)))))))

(ert-deftest me-spec-parse-fences ()
  "Lines inside fenced code blocks neither start nor end an item's block."
  ;; A "# comment" in a bash fence does not end the decision's block.
  (me-spec-tests--with-file f
      (concat "### Decision 4: X\nIntro.\n```bash\n# install deps\nmake\n```\n"
              "After the fence.\n\n### Decision 5: Y\nbody five\n")
    (let ((items (me/spec--parse-design f "chg")))
      (should (equal (me-spec-tests--ids items) '("D4" "D5")))
      (should (string-match-p "# install deps"
                              (me-spec-tests--block (nth 0 items))))
      (should (string-match-p "After the fence\\."
                              (me-spec-tests--block (nth 0 items))))
      (should-not (string-match-p "Decision 5"
                                  (me-spec-tests--block (nth 0 items))))))
  ;; A checkbox line and a "## " line in a fence are neither tasks nor ends.
  (me-spec-tests--with-file f
      (concat "## 1. Group\n\n- [ ] 1.1 Real task\n  - Do:\n    ```\n"
              "    - [ ] 9.9 fake\n## fake\n    ```\n  - Verify: after fence\n"
              "- [ ] 1.2 Next\n")
    (let ((items (me/spec--parse-tasks f "chg")))
      (should (equal (me-spec-tests--ids items) '("1.1" "1.2")))
      (should (string-match-p "9\\.9 fake" (me-spec-tests--block (nth 0 items))))
      (should (string-match-p "after fence" (me-spec-tests--block (nth 0 items))))
      (should-not (string-match-p "Next" (me-spec-tests--block (nth 0 items))))))
  ;; A "## Q2." heading and a "- Decision:" line in a fence yield no items.
  (me-spec-tests--with-file f
      (concat "## Q1. Real\n- Asked: x\n```\n## Q2. fake\n"
              "- Decision: D9 (2026-12-04): fake\n```\n"
              "- Decision: D1 (2026-12-04): Real answer.\n\n## Q3. Next\n")
    (let ((items (me/spec--parse-decisions f "feat")))
      (should (equal (me-spec-tests--ids items) '("Q1" "D1" "Q3")))
      (should (string-match-p "## Q2\\. fake"
                              (me-spec-tests--block (nth 0 items))))
      (should (equal (plist-get (nth 1 items) :title) "Real answer."))
      (should-not (string-match-p "Q3" (me-spec-tests--block (nth 0 items)))))))

(defun me-spec-tests--write (store rel text)
  "Write TEXT to REL under STORE, creating directories, and return the path."
  (let ((file (expand-file-name rel store)))
    (make-directory (file-name-directory file) t)
    (write-region text nil file nil 'silent)
    file))

(defun me-spec-tests--goal (worktree branch changes)
  "Return goal.md text for WORKTREE, BRANCH and the CHANGES names."
  (format "# Goal\n\n- Worktree: %s\n- Branch: %s\n- Round cap: 3\n- Changes: %s\n"
          worktree branch
          (mapconcat (lambda (c) (format "`%s`" c)) changes ", ")))

(defmacro me-spec-tests--with-store (&rest body)
  "Run BODY with `me/spec-store' on a temp store.
The store has features f1 (worktree /tmp/w, branch b1, change c1),
f2 (another worktree, change c2) and _template, the active changes
b2, c1 and c2, and the archived change 2026-01-01-old."
  (declare (indent 0))
  `(let* ((store (make-temp-file "me-spec-store" t))
          (me/spec-store store))
     (unwind-protect
         (progn
           (me-spec-tests--write store "features/f1/goal.md"
                                 (me-spec-tests--goal "/tmp/w" "b1" '("c1")))
           (me-spec-tests--write store "features/f2/goal.md"
                                 (me-spec-tests--goal "/tmp/other" "b9" '("c2")))
           (me-spec-tests--write store "features/_template/goal.md"
                                 (me-spec-tests--goal "/tmp/w" "b1" '("c1")))
           (dolist (c '("b2" "c1" "c2" "archive/2026-01-01-old"))
             (me-spec-tests--write store (format "changes/%s/proposal.md" c)
                                   "# Proposal\n"))
           ,@body)
       (delete-directory store t))))

(ert-deftest me-spec-scope ()
  "Scope follows the worktree and branch, then the branch name, then all."
  (me-spec-tests--with-store
    (should (equal (me/spec--scope "/tmp/w" "b1")
                   '(:features ("f1") :changes ("c1") :matched t)))
    (should (equal (me/spec--scope "/tmp/w/" "b1")
                   '(:features ("f1") :changes ("c1") :matched t)))
    (should (equal (me/spec--scope "/tmp/unknown" "b2")
                   '(:features nil :changes ("b2") :matched t)))
    (should (equal (me/spec--scope "/tmp/w" "other-branch")
                   '(:features ("f1" "f2") :changes ("b2" "c1" "c2")
                               :matched nil)))
    (should (equal (me/spec--scope "/tmp/unknown" "zz")
                   '(:features ("f1" "f2") :changes ("b2" "c1" "c2")
                               :matched nil)))
    (should (equal (me/spec--scope "/tmp/unknown" nil)
                   '(:features ("f1" "f2") :changes ("b2" "c1" "c2")
                               :matched nil)))))

(ert-deftest me-spec-goal ()
  "A goal.md yields worktree, branch and backticked change names."
  (me-spec-tests--with-file f
      (concat "- Worktree: /tmp/w\n"
              "- Branch: feat/x (was `old`, merged)\n"
              "- Changes: `a` (note), `b-c`\n")
    (should (equal (me/spec--goal f)
                   '(:worktree "/tmp/w" :branch "feat/x" :changes ("a" "b-c"))))))

(ert-deftest me-spec-items ()
  "Items of a scope list the feature's first, then each change's."
  (me-spec-tests--with-store
    (me-spec-tests--write store "features/f1/decisions.md"
                          "## Q1. Why?\n- Decision: D1 (2026-12-04): Because.\n")
    (me-spec-tests--write store "changes/c1/design.md" "### Decision 1: Plan\n")
    (me-spec-tests--write store "changes/c1/tasks.md" "- [ ] 1.1 Do it\n")
    (let ((items (me/spec--items (me/spec--scope "/tmp/w" "b1"))))
      (should (equal (me-spec-tests--ids items) '("Q1" "D1" "D1" "1.1")))
      (should (equal (mapcar (lambda (i) (plist-get i :owner)) items)
                     '("f1" "f1" "c1" "c1"))))))

(ert-deftest me-spec-id-at-point ()
  "The ID whose span holds point is returned; other text gives nil."
  (with-temp-buffer
    (insert "as decided in D27, the panel")
    (goto-char (point-min))
    (search-forward "in D")
    (should (equal (me/spec--id-at-point) "D27"))
    (search-forward "7")
    (should (equal (me/spec--id-at-point) "D27")) ; point right after the ID
    (goto-char (point-min))
    (should-not (me/spec--id-at-point)))
  (with-temp-buffer
    (emacs-lisp-mode)                   ; "." is a symbol constituent here
    (insert "see D27. then q14 and d3")
    (goto-char (point-min))
    (search-forward "D2")
    (should (equal (me/spec--id-at-point) "D27"))
    (goto-char (point-max))
    (search-backward "q1")
    (should-not (me/spec--id-at-point))
    (search-forward "d3")
    (should-not (me/spec--id-at-point)))
  (with-temp-buffer
    (insert "first line\ntask 3.2 done, also Q14")
    (goto-char (point-min))
    (search-forward "3")
    (should (equal (me/spec--id-at-point) "3.2"))
    (goto-char (point-max))
    (should (equal (me/spec--id-at-point) "Q14"))
    (goto-char (point-min))
    (should-not (me/spec--id-at-point)))
  (with-temp-buffer
    (insert "version 30")
    (should-not (me/spec--id-at-point))
    (goto-char (point-min))
    (search-forward "3")
    (should-not (me/spec--id-at-point)))
  ;; Markdown and prose punctuation around the ID do not hide it.
  (let ((cases '(("see **D27** now" "D27" "D27")
                 ("D27-D30" "D27" "D27")
                 ("D27-D30" "D30" "D30")
                 ("Q3/D4" "Q3" "Q3")
                 ("Q3/D4" "D4" "D4")
                 ("(D27)" "D27" "D27")
                 ("`D27`" "D27" "D27"))))
    (dolist (case cases)
      (with-temp-buffer
        (insert (nth 0 case))
        (goto-char (point-min))
        (search-forward (nth 1 case))
        (backward-char 1)               ; point on the last character of the ID
        (should (equal (me/spec--id-at-point) (nth 2 case))))))
  ;; A dotted number with more than two parts is not a task ID.
  (with-temp-buffer
    (insert "version 1.2.3")
    (goto-char (point-min))
    (search-forward "version 1")
    (backward-char 1)                   ; point on the 1
    (should-not (me/spec--id-at-point))
    (goto-char (point-max))
    (backward-char 1)                   ; point on the 3
    (should-not (me/spec--id-at-point)))
  ;; A sentence-final "task 1.2." still yields 1.2.
  (with-temp-buffer
    (insert "task 1.2.")
    (goto-char (point-min))
    (search-forward "task 1")
    (should (equal (me/spec--id-at-point) "1.2"))))

(ert-deftest me-spec-render ()
  "Markdown becomes read-only Org under a title and a source link."
  (skip-unless (executable-find "pandoc"))
  (let ((buf (me/spec--render "D1 feat" "**bold** and Fácil\n" "/tmp/x.md" 7)))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (should (derived-mode-p 'org-mode))
            (should buffer-read-only)
            (should (string-prefix-p "#+TITLE: D1 feat\n" (buffer-string)))
            (should (string-match-p
                     (regexp-quote "[[file:/tmp/x.md::7][/tmp/x.md:7]]")
                     (buffer-string)))
            (should (string-match-p "\\*bold\\* and Fácil" (buffer-string)))
            (should-not (string-match-p "\\*\\*bold" (buffer-string))))
          ;; A second render replaces the text of the read-only buffer.
          (should (eq (me/spec--render "D2 feat" "second\n" "/tmp/y.md" 1) buf))
          (with-current-buffer buf
            (should buffer-read-only)
            (should (string-match-p "#\\+TITLE: D2 feat" (buffer-string)))
            (should-not (string-match-p "bold" (buffer-string)))))
      (kill-buffer buf))))

(ert-deftest me-spec-render-fallback ()
  "Without pandoc the raw Markdown is shown and a message says so."
  (let* ((empty (make-temp-file "me-spec-path" t))
         (exec-path (list empty))
         (messages nil)
         buf)
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) messages))))
          (setq buf (me/spec--render "D1 feat" "**bold** text\n" "/tmp/x.md" 3))
          (with-current-buffer buf
            (should (string-match-p (regexp-quote "**bold** text") (buffer-string)))
            (should (string-prefix-p "#+TITLE: D1 feat\n" (buffer-string)))
            (should buffer-read-only))
          (should (member "o pandoc falhou; mostrando o Markdown" messages)))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory empty t))))

(ert-deftest me-spec-render-link ()
  "The source link parses as a file link even when the path has brackets."
  (let* ((root (make-temp-file "me-spec" t))
         (source (expand-file-name "x.md" (expand-file-name "a b [c]" root)))
         buf)
    (unwind-protect
        (cl-letf (((symbol-function 'me/spec--pandoc) #'identity))
          (setq buf (me/spec--render "D1 feat" "text\n" source 7))
          (with-current-buffer buf
            (goto-char (point-min))
            (forward-line 1)
            (forward-char 2)            ; inside the link on the second line
            (let ((link (org-element-context)))
              (should (eq (org-element-type link) 'link))
              (should (equal (org-element-property :type link) "file"))
              (should (equal (org-element-property :path link) source))
              (should (equal (org-element-property :search-option link) "7")))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory root t))))

(ert-deftest me-spec-show-file ()
  "The whole file is rendered and shown, and the window is returned."
  (me-spec-tests--with-file file "# Hello\n"
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'me/spec--pandoc)
                     (lambda (_markdown) "* Hello\n")))
            (let ((win (me/spec--show-file "t/x.md" file)))
              (should (window-live-p win))
              (should (equal (buffer-name (window-buffer win))
                             me/spec-buffer-name))
              (with-current-buffer me/spec-buffer-name
                (should (string-match-p "^\\* Hello$" (buffer-string)))))))
      (when (get-buffer me/spec-buffer-name)
        (kill-buffer me/spec-buffer-name)))))

(ert-deftest me-spec-show-keeps-side-window ()
  "The view opens in a normal window, never in a side window."
  (let ((frame-buffer (generate-new-buffer " me-spec-main"))
        (side-buffer (generate-new-buffer " me-spec-side"))
        (view (get-buffer-create "*OpenSpec*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer frame-buffer)
          (display-buffer-in-side-window side-buffer '((side . right)))
          (split-window-right)
          (let ((win (me/spec--show view)))
            (should (window-live-p win))
            (should-not (window-parameter win 'window-side))
            (should (get-buffer-window side-buffer))
            (should (eq (window-buffer (get-buffer-window side-buffer))
                        side-buffer))))
      (mapc #'kill-buffer (list frame-buffer side-buffer view)))))

(ert-deftest me-spec-show-no-new-frame ()
  "With one normal window selected beside the side window, no frame is made."
  (let ((frame-buffer (generate-new-buffer " me-spec-main"))
        (side-buffer (generate-new-buffer " me-spec-side"))
        (view (get-buffer-create "*OpenSpec*"))
        (popped nil)
        (pop-up-frame-function (lambda () (setq popped t) nil)) ; batch makes no frame: record the attempt
        (split-width-threshold 10000)   ; a narrow frame: no sensible split
        (split-height-threshold 10000))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer frame-buffer)
          (set-window-dedicated-p
           (display-buffer-in-side-window side-buffer '((side . right))) t)
          (let ((win (let ((window-min-width 1000) ; and no forced split either
                           (window-min-height 1000))
                       (me/spec--show view))))
            (should-not popped)
            (should (window-live-p win))
            (should (eq (window-frame win) (selected-frame)))
            (should-not (window-parameter win 'window-side))
            (should (eq (window-buffer (get-buffer-window side-buffer))
                        side-buffer))))
      (mapc #'kill-buffer (list frame-buffer side-buffer view)))))

(ert-deftest me-spec-lookup-state-reset ()
  "Consult's preview reset puts back the buffer the preview replaced."
  (me-spec-tests--with-file f "## Q1. Why?\n- Decision: D1 (2026-12-04): Because.\n"
    (let* ((cand (car (me/spec--candidates
                       (me/spec--parse-decisions f "feat") nil)))
           (main (generate-new-buffer " me-spec-main"))
           (scratch (generate-new-buffer " me-spec-scratch")))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer main)
            (let ((other (split-window-right))
                  (state (me/spec--lookup-state)))
              (set-window-buffer other scratch)
              (funcall state 'preview cand)
              (should (equal (buffer-name (window-buffer other))
                             me/spec-buffer-name))
              (funcall state 'preview nil)
              (should (eq (window-buffer other) scratch))
              ;; Preview, reset, then return: the chosen item stays shown.
              (funcall state 'preview cand)
              (funcall state 'preview nil)
              (should (eq (window-buffer other) scratch))
              (funcall state 'return cand)
              (should (equal (buffer-name (window-buffer other))
                             me/spec-buffer-name))
              ;; A reset with nothing taken changes nothing.
              (funcall state 'preview nil)
              (should (equal (buffer-name (window-buffer other))
                             me/spec-buffer-name))))
        (when (get-buffer me/spec-buffer-name)
          (kill-buffer me/spec-buffer-name))
        (mapc #'kill-buffer (list main scratch))))))

(ert-deftest me-spec-lookup-state-deletes-created-window ()
  "Consult's reset deletes a window the preview created, and only that."
  (let ((cand (propertize "D1  f  T" 'me-spec-item (list :id "D1")))
        (main (generate-new-buffer " me-spec-main"))
        (scratch (generate-new-buffer " me-spec-scratch"))
        (view (get-buffer-create me/spec-buffer-name)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer main)
          (should (= (length (window-list)) 1))
          ;; The preview splits a window: the reset deletes it.
          (let ((state (me/spec--lookup-state))
                (shown nil))
            (cl-letf (((symbol-function 'me/spec--show-item)
                       (lambda (_item)
                         (or shown
                             (setq shown (let ((w (split-window)))
                                           (set-window-buffer w view)
                                           w))))))
              (funcall state 'preview cand)
              (should (= (length (window-list)) 2))
              (funcall state 'preview cand) ; a later preview reuses it
              (should (= (length (window-list)) 2))
              (funcall state 'preview nil)
              (should-not (window-live-p shown))
              (should (= (length (window-list)) 1))
              (should (eq (window-buffer (selected-window)) main))))
          ;; The preview reuses an existing window: the reset keeps it.
          (let* ((other (split-window))
                 (state (me/spec--lookup-state)))
            (set-window-buffer other scratch)
            (cl-letf (((symbol-function 'me/spec--show-item)
                       (lambda (_item)
                         (set-window-buffer other view)
                         other)))
              (funcall state 'preview cand)
              (should (eq (window-buffer other) view))
              (funcall state 'preview nil)
              (should (window-live-p other))
              (should (= (length (window-list)) 2))
              (should (eq (window-buffer other) scratch)))))
      (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
            (list main scratch view)))))

(ert-deftest me-spec-item-refresh ()
  "The shown text and link line follow the file when it changed after parsing."
  (me-spec-tests--with-file f
      "## 1. G\n- [ ] 1.1 One\n  - a\n- [ ] 1.2 Two\n  - b\n"
    (let* ((item (cadr (me/spec--parse-tasks f "chg")))
           (messages nil)
           (new "## 1. G\n- [ ] 1.0 Zero\n  - x\n  - y\n  - z\n- [ ] 1.1 One\n  - a\n- [ ] 1.2 Two\n  - b\n"))
      (should (equal (plist-get item :id) "1.2"))
      (should (= (plist-get item :line) 4))
      ;; Rewrite with a task inserted above; the size changes, so the cache
      ;; entry is dropped.
      (write-region new nil f nil 'silent)
      (let ((fresh (me/spec--current-item item)))
        (should (string-prefix-p "- [ ] 1.2" (me/spec--item-markdown fresh)))
        (should (= (plist-get fresh :line) 8))
        ;; The stored offsets would now slice the wrong text.
        (should-not (string-prefix-p "- [ ] 1.2" (me/spec--item-markdown item))))
      ;; The view shows the fresh text and the fresh line.
      (cl-letf (((symbol-function 'me/spec--pandoc) #'identity))
        (save-window-excursion
          (delete-other-windows)
          (split-window-right)
          (should (window-live-p (me/spec--show-item item)))
          (with-current-buffer me/spec-buffer-name
            (should (string-match-p "- \\[ \\] 1\\.2 Two" (buffer-string)))
            (should (string-match-p ":8\\]\\]" (buffer-string))))))
      (when (get-buffer me/spec-buffer-name)
        (kill-buffer me/spec-buffer-name))
      ;; The item is gone: nothing is shown and a message names it.
      (write-region "## 1. G\n- [ ] 1.1 One\n" nil f nil 'silent)
      (should-not (me/spec--current-item item))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (should-not (me/spec--show-item item)))
      (should (member (format "O item OpenSpec 1.2 sumiu de %s" f) messages))
      (should-not (get-buffer me/spec-buffer-name)))))

(ert-deftest me-spec-candidates ()
  "Candidates with the given ID come first, the feature's before the change's."
  (let* ((items (list (list :id "D4" :owner "f1" :title "Other")
                      (list :id "D3" :owner "f1" :title "Feature three")
                      (list :id "D3" :owner "c1" :title "Change three")))
         (all (me/spec--candidates items "D3"))
         (items-of (lambda (cands)
                     (mapcar (lambda (c) (get-text-property 0 'me-spec-item c))
                             cands))))
    (should (= (length all) 3))
    (should (equal (mapcar (lambda (i) (list (plist-get i :id) (plist-get i :owner)))
                           (funcall items-of all))
                   '(("D3" "f1") ("D3" "c1") ("D4" "f1"))))
    (should (equal (substring-no-properties (car all)) "D3  f1  Feature three"))
    (should (equal (mapcar #'substring-no-properties
                           (me/spec--candidates items nil))
                   '("D4  f1  Other" "D3  f1  Feature three"
                     "D3  c1  Change three")))
    (should (equal (me/spec--group (car all) nil) "f1"))
    (should (eq (me/spec--group (car all) t) (car all)))))

(ert-deftest me-spec-candidates-owner ()
  "The item with the ID whose owner the line names comes before all."
  (let ((items (list (list :id "D9" :owner "f1" :title "One")
                     (list :id "D9" :owner "f2" :title "Two")
                     (list :id "D1" :owner "f2" :title "Other"))))
    (should (equal (mapcar #'substring-no-properties
                           (me/spec--candidates items "D9" "f2"))
                   '("D9  f2  Two" "D9  f1  One" "D1  f2  Other")))))

(ert-deftest me-spec-owner-at-point ()
  "A feature or change named on the line is found as a whole word."
  (with-temp-buffer
    (insert "A D9 da feature emacs-openspec-deliveries decidiu que")
    (should (equal (me/spec--owner-at-point
                    '("emacs-openspec" "emacs-openspec-deliveries" "other"))
                   "emacs-openspec-deliveries"))
    (should-not (me/spec--owner-at-point '("openspec-deliv" "other")))))

(ert-deftest me-spec-lookup-needs-store ()
  "The lookup stops with the setting's name when the store is unset."
  (let ((me/spec-store nil))
    (should (string-match-p "me/spec-store"
                            (cadr (should-error (me/spec-lookup)
                                                :type 'user-error))))))

(ert-deftest me-spec-lookup-debounce ()
  "The lookup asks consult to wait 0.25 s before it renders a preview."
  (let ((recorded nil)
        (item (with-temp-buffer
                (insert "x\n")
                (me/spec--item "D1" 'decision "/tmp/x.md" "f" "T" 1 1))))
    (cl-letf (((symbol-function 'me/spec--store) (lambda () "/tmp"))
              ((symbol-function 'me/spec--context)
               (lambda () (cons "/tmp/" "b")))
              ((symbol-function 'me/spec--scope)
               (lambda (&rest _) (list :features nil :changes nil :matched nil)))
              ((symbol-function 'me/spec--items) (lambda (_scope) (list item)))
              ((symbol-function 'consult--read)
               (lambda (&rest args) (setq recorded args) nil)))
      ;; `features' is not special in a lexical-binding file, so a plain
      ;; `let' would not reach `require'; bind it dynamically.
      (cl-progv '(features) (list (cons 'consult features))
        (me/spec-lookup)))
    (should recorded)
    (should (equal (plist-get (cdr recorded) :preview-key)
                   '(:debounce 0.25 any)))))

(ert-deftest me-spec-artifact-owners ()
  "Owners come in-scope changes, in-scope features, other active, archived."
  (me-spec-tests--with-store
    (should (equal (mapcar (lambda (e) (plist-get e :name))
                           (me/spec--artifact-owners
                            (me/spec--scope "/tmp/w" "b1")))
                   '("c1" "f1" "b2" "c2" "2026-01-01-old")))
    (let ((entries (me/spec--artifact-owners (me/spec--scope "/tmp/w" "b1"))))
      (should (equal (mapcar (lambda (e) (plist-get e :kind)) entries)
                     '(change feature change change archived)))
      (should (equal (plist-get (car (last entries)) :dir)
                     (expand-file-name "changes/archive/2026-01-01-old" store))))
    ;; No match: every active change, every feature, then the archive.
    (should (equal (mapcar (lambda (e) (plist-get e :name))
                           (me/spec--artifact-owners
                            (me/spec--scope "/tmp/unknown" "zz")))
                   '("b2" "c1" "c2" "f1" "f2" "2026-01-01-old")))))

(ert-deftest me-spec-artifact-files ()
  "A change lists its proposal, design, specs and tasks; a feature its files."
  (me-spec-tests--with-store
    (me-spec-tests--write store "changes/c1/specs/a/spec.md" "# Spec\n")
    (me-spec-tests--write store "changes/c1/specs/b/spec.md" "# Spec\n")
    (me-spec-tests--write store "changes/c1/specs/b/notes.md" "# Notes\n")
    (should (equal (me/spec--artifact-files (expand-file-name "changes/c2" store)
                                            'change)
                   '("proposal.md")))
    (should (equal (me/spec--artifact-files (expand-file-name "changes/c1" store)
                                            'change)
                   '("proposal.md" "specs/a/spec.md" "specs/b/spec.md")))
    (me-spec-tests--write store "changes/c1/tasks.md" "- [ ] 1.1 x\n")
    (me-spec-tests--write store "changes/c1/design.md" "# Design\n")
    (should (equal (me/spec--artifact-files (expand-file-name "changes/c1" store)
                                            'change)
                   '("proposal.md" "design.md" "specs/a/spec.md"
                     "specs/b/spec.md" "tasks.md")))
    (me-spec-tests--write store "features/f1/decisions.md" "## Q1. x\n")
    (me-spec-tests--write store "features/f1/rounds/02.md" "two\n")
    (me-spec-tests--write store "features/f1/rounds/10.md" "ten\n")
    (me-spec-tests--write store "features/f1/rounds/09.md" "nine\n")
    (should (equal (me/spec--artifact-files (expand-file-name "features/f1" store)
                                            'feature)
                   '("goal.md" "decisions.md" "rounds/10.md")))
    (should (equal (me/spec--artifact-files (expand-file-name "features/f2" store)
                                            'feature)
                   '("goal.md")))))

(ert-deftest me-spec-read-ordered-empty ()
  "An empty or unknown answer is a `user-error'; a valid key gives its value."
  (let ((alist '(("one" . 1) ("two" . 2))))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
      (should-error (me/spec--read-ordered "Pick: " alist) :type 'user-error))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "three")))
      (should-error (me/spec--read-ordered "Pick: " alist) :type 'user-error))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "two")))
      (should (equal (me/spec--read-ordered "Pick: " alist) 2)))))

(provide 'me-spec-tests)
;;; me-spec-tests.el ends here
