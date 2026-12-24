;;; me-task.el --- Task files for Org agenda headings -*- lexical-binding: t -*-

;; Author: Mahatmus
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Keywords: outlines, tools
;; URL: https://github.com/mahatmus-tech/emacs

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; A task is an agenda heading; its state, deadline and TASK_* properties
;; live there.  `me/task-open' gives the heading a task file under
;; roam/<subject>/tasks/YYYY/MM/, built from one shared template, where the
;; task text, the AI context, the MR description and the log are kept.
;; The company comes from the agenda file's "#+PROPERTY: TASK_PROFILE" line.
;; The subject folder is the file's TASK_DIR property or work/<company>.
;;
;; The `org-task' Claude skill writes the same files from the same template,
;; so the layout is defined once, in `me/task-template-file'.
;;
;; The package expects the host configuration to define `me/org-directory'
;; and `me/org-file'; see custom.el in this repository.

;;; Code:

(require 'org)
(require 'org-id)
(require 'ucs-normalize)
(require 'subr-x)

(defvar me/org-directory)
(declare-function me/org-file "custom" (relative))

(defvar me/task-template-file "roam/_templates/task_template.org" ;> the task file skeleton, relative to `me/org-directory'; shared with the org-task skill
  "Template of a task file, relative to `me/org-directory'.
Its placeholders are {{ID}}, {{SOURCE_ID}}, {{TITLE}}, {{PROFILE}} and {{DATE}}.")

(defun me/task-subject-directory (profile) ;> TASK_DIR or work/<company>; me-meeting uses it too
  "Return the subject directory of the heading at point, relative to the org root.
It is roam/ plus the inherited TASK_DIR property, or roam/work/PROFILE."
  (file-name-concat "roam" (or (org-entry-get nil "TASK_DIR" t)
                               (file-name-concat "work" profile))))

(defun me/task-dated-file (profile kind date title) ;> the one place that knows <subject>/<kind>/YYYY/MM/YYYY-MM-DD_slug.org
  "Return the path of a new KIND file of the heading at point.
KIND is \"tasks\" or \"meetings\", PROFILE the company, DATE a YYYY-MM-DD
string and TITLE the text of the slug.  The path is relative to the org root."
  (file-name-concat (me/task-subject-directory profile) kind
                    (substring date 0 4) (substring date 5 7)
                    (concat date "_" (me/task--slug title) ".org")))

(defun me/task--slug (title)
  "Return TITLE as a file name slug.
Lowercase, diacritics removed, every other run of characters as one underscore."
  (let* ((s (ucs-normalize-NFD-string (downcase title)))
         (s (replace-regexp-in-string "[̀-ͯ]" "" s))
         (s (replace-regexp-in-string "[^a-z0-9]+" "_" s)))
    (string-trim s "_+" "_+")))

(defun me/task-file-p (&optional file)
  "Return non-nil when FILE is a task file.
FILE defaults to the file the current buffer visits."
  (let ((file (or file buffer-file-name)))
    (and file
         (string-match-p "/roam/.+/tasks/[0-9]\\{4\\}/[0-9]\\{2\\}/[^/]+\\.org\\'" file)
         t)))

(defun me/task--create ()
  "Create the task file of the heading at point and return its absolute path.
Give the heading an ID and a TASK_FILE property, and save its buffer."
  (let* ((profile (or (org-entry-get nil "TASK_PROFILE" t)
                      (user-error "Sem TASK_PROFILE: adicione \"#+PROPERTY: TASK_PROFILE <empresa>\" a este arquivo")))
         (title (org-get-heading t t t t))
         (rel (me/task-dated-file profile "tasks" (format-time-string "%Y-%m-%d") title))
         (file (me/org-file rel)))
    (when (file-exists-p file)
      (user-error "O arquivo da task já existe: %s" rel))
    (let ((source-id (org-id-get-create)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert-file-contents (me/org-file me/task-template-file))
        (dolist (pair `(("{{ID}}" . ,(org-id-new))
                        ("{{SOURCE_ID}}" . ,source-id)
                        ("{{TITLE}}" . ,title)
                        ("{{PROFILE}}" . ,profile)
                        ("{{DATE}}" . ,(format-time-string "%Y-%m-%d"))))
          (goto-char (point-min))
          (while (search-forward (car pair) nil t)
            (replace-match (cdr pair) t t))))
      (org-entry-put nil "TASK_FILE" rel)
      (save-buffer)
      file)))

;;;###autoload
(defun me/task-open ()
  "Open the task file of the heading at point, creating it when missing.
Work on an Org heading and on the task under point in an agenda buffer.
Refresh the summary table of the task file after opening it."
  (interactive)
  (let* ((marker (cond ((derived-mode-p 'org-agenda-mode)
                        (or (org-get-at-bol 'org-hd-marker)
                            (user-error "Não há task nesta linha")))
                       ((derived-mode-p 'org-mode) (point-marker))
                       (t (user-error "Este buffer não é Org nem agenda"))))
         (file (org-with-point-at marker
                 (org-back-to-heading t)
                 (let ((rel (org-entry-get nil "TASK_FILE")))
                   (if rel (me/org-file rel) (me/task--create))))))
    (unless (file-exists-p file)
      (user-error "TASK_FILE aponta para um arquivo que não existe: %s" file))
    (find-file file)
    (ignore-errors (org-update-all-dblocks))
    (when (buffer-modified-p)
      (save-buffer))))

;;; Sending changes to the team's task system

(defun me/task--export-state (root)
  "Return what the team's system gets from the heading at point, as a list.
The list is (KEYWORD DEADLINE HASH): the first word of the heading when it
is all capitals (the TODO keyword, read without `org-todo-keywords' so it
works in a bare batch Emacs), the deadline as YYYY-MM-DD, and a hash of
the heading line, the deadline, TASK_MR and the Task section of the task
file under the org ROOT.  A missing value is an empty string."
  (let* ((case-fold-search nil)
         (line (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
         (keyword (if (string-match "\\`\\*+ \\([A-Z]+\\) " line) (match-string 1 line) ""))
         (deadline (if-let* ((stamp (org-entry-get nil "DEADLINE"))
                             ((string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" stamp)))
                       (match-string 0 stamp)
                     ""))
         (file (org-entry-get nil "TASK_FILE"))
         (path (and file (expand-file-name file root)))
         (text (if (and path (file-exists-p path))
                   (with-temp-buffer
                     (insert-file-contents path)
                     (goto-char (point-min))
                     (if (re-search-forward "^\\* Task[ \t]*\n" nil t)
                         (buffer-substring (point) (if (re-search-forward "^\\* " nil t)
                                                       (match-beginning 0)
                                                     (point-max)))
                       ""))
                 "")))
    (list keyword deadline
          (secure-hash 'sha1 (string-join (list line deadline (or (org-entry-get nil "TASK_MR") "") text)
                                          "\n")))))

(defun me/task--export-map (root function)
  "Call FUNCTION on each heading with a TASK_URL in the agenda files under ROOT.
FUNCTION runs with point on the heading.  Modified agenda files are saved."
  (let ((org-inhibit-startup t))
    (dolist (agenda (directory-files (expand-file-name "agenda" root) t "\\.org\\'"))
      (with-current-buffer (find-file-noselect agenda)
        (org-with-wide-buffer (org-map-entries function "TASK_URL={.+}"))
        (when (buffer-modified-p) (save-buffer))))))

;;;###autoload
(defun me/task-export-pending (root) ;> batch entry point of the org-task skill: the sent tasks that changed in org since the last send, one per line
  "Print the sent tasks under the org ROOT that changed since their last send.
A task changed when its state from `me/task--export-state' has a hash other
than TASK_EXPORTED_HASH.  One line per task, separated by tabs: TASK_REF,
TASK_URL, TASK_PROFILE, TODO keyword, deadline and TASK_FILE."
  (me/task--export-map
   root
   (lambda ()
     (pcase-let ((`(,keyword ,deadline ,hash) (me/task--export-state root)))
       (unless (equal hash (org-entry-get nil "TASK_EXPORTED_HASH"))
         (princ (format "%s\t%s\t%s\t%s\t%s\t%s\n"
                        (or (org-entry-get nil "TASK_REF") "")
                        (org-entry-get nil "TASK_URL")
                        (or (org-entry-get nil "TASK_PROFILE" t) "")
                        keyword deadline
                        (or (org-entry-get nil "TASK_FILE") ""))))))))

;;;###autoload
(defun me/task-export-mark (root &rest refs) ;> batch entry point of the org-task skill: record that the tasks REFS were just sent
  "Record on the headings whose TASK_REF is in REFS that they were just sent.
Set TASK_EXPORTED to now and TASK_EXPORTED_HASH to the hash of the current
state, in the agenda files under the org ROOT.  Print one line per ref:
\"marked\" or \"NOT FOUND\"."
  (let ((stamp (let ((system-time-locale "C")) (format-time-string "[%Y-%m-%d %a %H:%M]")))
        (pending (copy-sequence refs)))
    (me/task--export-map
     root
     (lambda ()
       (when-let* ((ref (org-entry-get nil "TASK_REF"))
                   ((member ref pending)))
         (setq pending (delete ref pending))
         (org-entry-put nil "TASK_EXPORTED" stamp)
         (org-entry-put nil "TASK_EXPORTED_HASH" (nth 2 (me/task--export-state root)))
         (princ (format "%s marked\n" ref)))))
    (dolist (ref pending) (princ (format "%s NOT FOUND\n" ref)))))

(provide 'me-task)
;;; me-task.el ends here
