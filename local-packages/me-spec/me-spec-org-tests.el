;;; me-spec-org-tests.el --- Tests for me-spec-org -*- lexical-binding: t -*-

;; Run:  make check-packages (from the repository root)

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'me-spec-org)
(require 'org-agenda)
(require 'me-spec-cockpit)

(defmacro me-spec-org-tests--with-store (var &rest body)
  "Run BODY with VAR bound to a temp store holding change ca and archived cz.
`me/spec-store' is bound to it too.  The directory is deleted afterwards."
  (declare (indent 1))
  `(let* ((,var (make-temp-file "me-spec-org" t))
          (me/spec-store ,var))
     (unwind-protect
         (progn
           (me-spec-org-tests--write
            ,var "changes/ca/tasks.md" "## 1. Todo\n\n- [ ] 1.1 Do it\n")
           (me-spec-org-tests--write
            ,var "changes/ca/design.md"
            "# Design\n\n## Decisions\n\n### Decision 1: Pick A\n\nBecause.\n")
           (me-spec-org-tests--write
            ,var "changes/archive/2026-12-01-cz/tasks.md"
            "## 1. Done\n\n- [x] 1.1 Old\n")
           ,@body)
       (delete-directory ,var t))))

(defun me-spec-org-tests--write (root rel content)
  "Write CONTENT to REL under ROOT, creating directories, and return the path."
  (let ((file (expand-file-name rel root)))
    (make-directory (file-name-directory file) t)
    (write-region content nil file nil 'silent)
    file))

(ert-deftest me-spec-org-change-dir ()
  "An active change, an archived one by its bare name, or nil."
  (me-spec-org-tests--with-store store
    (should (equal (me/spec-org--change-dir "ca")
                   (expand-file-name "changes/ca" store)))
    (should (equal (me/spec-org--change-dir "cz")
                   (expand-file-name "changes/archive/2026-12-01-cz" store)))
    (should-not (me/spec-org--change-dir "nope"))))

(ert-deftest me-spec-org-follow-item ()
  "openspec:CHANGE#ID shows that item of the change."
  (me-spec-org-tests--with-store _store
    (let (shown)
      (cl-letf (((symbol-function 'me/spec--show-item)
                 (lambda (item) (setq shown item))))
        (me/spec-org--follow "ca#1.1" nil)
        (should (equal (plist-get shown :id) "1.1"))
        (should (equal (plist-get shown :owner) "ca"))
        (me/spec-org--follow "cz#1.1" nil)
        (should (string-match-p "2026-12-01-cz/tasks.md\\'"
                                (plist-get shown :source))))
      (should-error (me/spec-org--follow "ca#Z9" nil) :type 'user-error)
      (should-error (me/spec-org--follow "nope" nil) :type 'user-error))))

(ert-deftest me-spec-org-follow-change ()
  "openspec:CHANGE asks for one of its files and shows it."
  (me-spec-org-tests--with-store store
    (let (offered shown)
      (cl-letf (((symbol-function 'me/spec--read-ordered)
                 (lambda (_prompt alist) (setq offered (mapcar #'car alist))
                   (cdr (assoc "tasks.md" alist))))
                ((symbol-function 'me/spec--show-file)
                 (lambda (title file) (setq shown (cons title file)))))
        (me/spec-org--follow "ca" nil))
      (should (equal offered '("design.md" "tasks.md")))
      (should (equal shown (cons "ca/tasks.md"
                                 (expand-file-name "changes/ca/tasks.md" store)))))))

(ert-deftest me-spec-org-link-change ()
  "The command adds the chosen change to the heading's OPENSPEC property."
  (me-spec-org-tests--with-store _store
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Task\nbody\n")
      (goto-char (point-max))
      (cl-letf (((symbol-function 'me/spec-org--read-change)
                 (lambda (&rest _) "ca")))
        (me/spec-org-link-change)
        (me/spec-org-link-change))
      (should (equal (org-entry-get (point-min) "OPENSPEC") "ca")))))

(ert-deftest me-spec-org-open-change ()
  "On a heading, the command opens the change its property names."
  (me-spec-org-tests--with-store _store
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Task\n:PROPERTIES:\n:OPENSPEC: ca\n:END:\n")
      (let (opened)
        (cl-letf (((symbol-function 'me/spec-org--open)
                   (lambda (change &optional _id) (setq opened change))))
          (me/spec-org-open-change))
        (should (equal opened "ca")))
      (erase-buffer)
      (insert "* TODO Bare\n")
      (should-error (me/spec-org-open-change) :type 'user-error))))

(ert-deftest me-spec-org-linked ()
  "Headings of the agenda files are grouped by the changes they name."
  (me-spec-org-tests--with-store store
    (let* ((file (me-spec-org-tests--write
                  store "agenda/a.org"
                  (concat "* TODO One\n:PROPERTIES:\n:OPENSPEC: ca cb\n:END:\n"
                          "* TODO Two\n* DONE Three\n:PROPERTIES:\n:OPENSPEC: ca\n:END:\n")))
           (org-agenda-files (list file))
           (linked (me/spec-org-linked)))
      (unwind-protect
          (progn
            (should (equal (mapcar #'car (cdr (assoc "ca" linked)))
                           '("TODO One" "DONE Three")))
            (should (equal (mapcar #'car (cdr (assoc "cb" linked)))
                           '("TODO One")))
            (should (markerp (cdr (cadr (assoc "ca" linked))))))
        (kill-buffer (find-buffer-visiting file))))))

(ert-deftest me-spec-org-cockpit-lists-tasks ()
  "The cockpit lists a change's Org tasks, and RET goes to the heading."
  (me-spec-org-tests--with-store store
    (let* ((file (me-spec-org-tests--write
                  store "agenda/a.org"
                  "* TODO One\n:PROPERTIES:\n:OPENSPEC: ca\n:END:\n"))
           (org-agenda-files (list file)))
      (unwind-protect
          (with-temp-buffer
            (me/spec-cockpit-mode)
            (let ((inhibit-read-only t))
              (me/spec-cockpit--insert store (list :matched t :changes '("ca"))
                                       nil))
            (goto-char (point-min))
            (should (re-search-forward "^      org   TODO One$" nil t))
            (let (visited)
              (cl-letf (((symbol-function 'pop-to-buffer)
                         (lambda (buffer &rest _) (setq visited buffer))))
                (me/spec-cockpit-visit))
              (should (eq visited (find-buffer-visiting file)))))
        (kill-buffer (find-buffer-visiting file))))))

(ert-deftest me-spec-org-progress ()
  "Progress counts the checkbox tasks of tasks.md and tasks.done.md."
  (me-spec-org-tests--with-store store
    (me-spec-org-tests--write store "changes/ca/tasks.done.md"
                              "## 0. Old\n\n- [x] 0.1 Done one\n- [x] 0.2 Done two\n")
    (should (equal (me/spec-org--progress "ca") '(2 . 3)))
    (should (equal (me/spec-org--progress "cz") '(1 . 1)))
    (should-not (me/spec-org--progress "nope"))))

(defun me-spec-org-tests--agenda-file (store)
  "Write an agenda file under STORE with tasks linked to ca and cz."
  (me-spec-org-tests--write
   store "agenda/a.org"
   (concat "* TODO Later\nDEADLINE: <2026-12-20 Sun>\n:PROPERTIES:\n:OPENSPEC: cz\n:END:\n"
           "* TODO Sooner\nDEADLINE: <2026-12-14 Mon>\n:PROPERTIES:\n:OPENSPEC: ca\n:END:\n"
           "* DONE Finished\nDEADLINE: <2026-12-01 Tue>\n:PROPERTIES:\n:OPENSPEC: ca\n:END:\n"
           "* TODO Undated\n:PROPERTIES:\n:OPENSPEC: ca\n:END:\n"
           "* DONE Only done\n:PROPERTIES:\n:OPENSPEC: cd\n:END:\n")))

(ert-deftest me-spec-org-deliveries ()
  "Changes with open linked tasks, earliest deadline first; done tasks left out."
  (me-spec-org-tests--with-store store
    (let* ((file (me-spec-org-tests--agenda-file store))
           (org-agenda-files (list file)))
      (unwind-protect
          (let ((deliveries (me/spec-org-deliveries)))
            (should (equal (mapcar (lambda (d) (plist-get d :change)) deliveries)
                           '("ca" "cz")))
            (let ((ca (car deliveries)))
              (should (equal (format-time-string "%F" (plist-get ca :due)) "2026-12-14"))
              (should (equal (plist-get ca :progress) '(0 . 1)))
              (should (equal (mapcar (lambda (task) (plist-get task :title))
                                     (plist-get ca :tasks))
                             '("TODO Sooner" "TODO Undated")))))
        (kill-buffer (find-buffer-visiting file))))))

(ert-deftest me-spec-org-cockpit-deliveries ()
  "The cockpit opens with a Deliveries section in deadline order."
  (me-spec-org-tests--with-store store
    (let* ((file (me-spec-org-tests--agenda-file store))
           (org-agenda-files (list file)))
      (unwind-protect
          (with-temp-buffer
            (me/spec-cockpit-mode)
            (let ((inhibit-read-only t))
              (me/spec-cockpit--insert store (list :matched nil) nil))
            (let ((text (buffer-string)))
              (should (string-match "^Deliveries" text))
              (should (< (string-match "^Deliveries" text) (string-match "^Features" text)))
              (should (< (string-match "^  ca .* 0/1 .*12-14" text)
                         (string-match "^  cz .* 1/1 .*12-20" text)))
              (should (string-match-p "^      TODO Sooner 12-14$" text))
              (should-not (string-match-p "^  cd " text)))
            (goto-char (point-min))
            (re-search-forward "^  ca ")
            (let (shown)
              (cl-letf (((symbol-function 'me/spec--show-file)
                         (lambda (title _file) (setq shown title))))
                (me/spec-cockpit-visit))
              (should (equal shown "ca/tasks.md"))))
        (kill-buffer (find-buffer-visiting file))))))

(ert-deftest me-spec-org-agenda-annotate ()
  "Agenda lines of linked tasks end with the progress of their changes."
  (me-spec-org-tests--with-store store
    (let* ((file (me-spec-org-tests--agenda-file store))
           (org-agenda-files (list file))
           (org-agenda-finalize-hook '(me/spec-org-agenda-annotate)))
      (unwind-protect
          (progn
            (org-todo-list)
            (with-current-buffer org-agenda-buffer-name
              (let ((text (buffer-string)))
                (should (string-match-p "Sooner.*\\[spec 0/1\\]$" text))
                (should (string-match-p "Later.*\\[spec 1/1\\]$" text)))
              (kill-buffer)))
        (kill-buffer (find-buffer-visiting file))))))

(ert-deftest me-spec-org-cockpit-sprint ()
  "With a sprint end, Deliveries keeps only the changes due by then."
  (me-spec-org-tests--with-store store
    (let* ((file (me-spec-org-tests--agenda-file store))
           (org-agenda-files (list file)))
      (unwind-protect
          (with-temp-buffer
            (me/spec-cockpit-mode)
            (setq me/spec-cockpit--sprint-end (date-to-time "2026-12-16 23:59"))
            (let ((inhibit-read-only t))
              (me/spec-cockpit--insert store (list :matched nil) nil))
            (let ((text (buffer-string)))
              (should (string-match-p "^Deliveries until 2026-12-16" text))
              (should (string-match-p "^  ca " text))
              (should-not (string-match-p "^  cz " text))))
        (kill-buffer (find-buffer-visiting file))))))

(ert-deftest me-spec-org-cockpit-sprint-empty ()
  "A sprint window with nothing due keeps its heading, so the filter shows."
  (me-spec-org-tests--with-store store
    (let* ((file (me-spec-org-tests--agenda-file store))
           (org-agenda-files (list file)))
      (unwind-protect
          (with-temp-buffer
            (me/spec-cockpit-mode)
            (setq me/spec-cockpit--sprint-end (date-to-time "2026-12-01 00:00"))
            (let ((inhibit-read-only t))
              (me/spec-cockpit--insert store (list :matched nil) nil))
            (let ((text (buffer-string)))
              (should (string-match-p "^Deliveries until 2026-12-01" text))
              (should (string-match-p "^    nothing due in this window$" text))))
        (kill-buffer (find-buffer-visiting file))))))

(ert-deftest me-spec-org-cockpit-sprint-command ()
  "`s' sets the sprint end N days ahead; `s' again clears it."
  (me-spec-org-tests--with-store store
    (with-temp-buffer
      (me/spec-cockpit-mode)
      (setq me/spec-cockpit--scope (list :matched nil))
      (let ((org-agenda-files nil))
        (me/spec-cockpit-sprint 14)
        (should (equal (format-time-string "%F" me/spec-cockpit--sprint-end)
                       (format-time-string "%F" (time-add nil (days-to-time 14)))))
        (me/spec-cockpit-sprint)
        (should-not me/spec-cockpit--sprint-end)
        (me/spec-cockpit-sprint)
        (should me/spec-cockpit--sprint-end)))))

(ert-deftest me-spec-org-create-task ()
  "A change without a linked task gets an INBOX heading linked to it."
  (me-spec-org-tests--with-store store
    (let* ((inbox (me-spec-org-tests--write store "agenda/inbox.org" "#+TITLE: Inbox\n"))
           (me/spec-org-task-file inbox)
           (org-agenda-files (list inbox)))
      (unwind-protect
          (progn
            (me/spec-org-create-task "ca")
            (with-current-buffer (find-buffer-visiting inbox)
              (should (string-match-p "^\\* INBOX ca$" (buffer-string)))
              (goto-char (point-min))
              (re-search-forward "^\\* INBOX ca$")
              (should (equal (org-entry-get nil "OPENSPEC") "ca"))
              (should (org-entry-get nil "CREATED"))
              (should-not (buffer-modified-p)))
            ;; Asked again, it goes to the existing task instead of adding one.
            (let (visited)
              (cl-letf (((symbol-function 'me/spec-org-goto)
                         (lambda (marker) (setq visited marker))))
                (me/spec-org-create-task "ca"))
              (should (markerp visited)))
            (with-current-buffer (find-buffer-visiting inbox)
              (should (= 1 (how-many "^\\* INBOX ca$" (point-min) (point-max))))))
        (when (find-buffer-visiting inbox)
          (kill-buffer (find-buffer-visiting inbox)))))))

(ert-deftest me-spec-org-cockpit-create-task ()
  "t on a change line creates its task."
  (me-spec-org-tests--with-store store
    (with-temp-buffer
      (me/spec-cockpit-mode)
      (let ((inhibit-read-only t)
            (org-agenda-files nil))
        (me/spec-cockpit--insert store (list :matched t :changes '("ca")) nil))
      (goto-char (point-min))
      (re-search-forward "^  ca ") ;. one space: the bar after it is an image only where Emacs has SVG support
      (let (created)
        (cl-letf (((symbol-function 'me/spec-org-create-task)
                   (lambda (change) (setq created change)))
                  ((symbol-function 'me/spec-cockpit-refresh) #'ignore))
          (me/spec-cockpit-create-task))
        (should (equal created "ca")))
      (goto-char (point-min))
      (should-error (me/spec-cockpit-create-task) :type 'user-error))))

(provide 'me-spec-org-tests)
;;; me-spec-org-tests.el ends here
