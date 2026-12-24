;;; me-panel-scope-smoke.el --- Check the scope across the four panels -*- lexical-binding: t -*-

;;; Commentary:

;; Not part of the package nor of `make check': it reads the live agenda files
;; and OpenSpec store of this machine.  Run from the repository root:
;;
;;   emacs --batch -l early-init.el -l init.el -l local-packages/me-panel/me-panel-scope-smoke.el
;;
;; Under the scope of the first `me/panel-scope-paths' entry of local.el, no
;; panel may show an open heading of another scope, of agenda/home.org or of any
;; other agenda file.  With no scope some panel does show one, which proves the
;; search can find them: no panel lists a heading of home.org alone.

;;; Code:

(require 'me-panel)
(require 'org)

(defvar me/org-directory)

(defun me/panel-scope-smoke--titles (scope)
  "Return the titles of the open agenda headings outside SCOPE.
Each is cut to its first 20 characters, as a panel may cut a long one.
A title found inside one of SCOPE (\"Webhooks\") would prove no leak: left out."
  (let (outside inside)
    (dolist (file (seq-filter #'file-readable-p (org-agenda-files)))
      (with-current-buffer (find-file-noselect file)
        (org-map-entries
         (lambda ()
           (when (org-entry-is-todo-p)
             (let* ((title (org-link-display-format
                            (substring-no-properties (org-get-heading t t t t))))
                    (cut (substring title 0 (min 20 (length title)))))
               (if (equal (me/panel-scope-of-heading) scope)
                   (push title inside)
                 (push cut outside)))))
         nil 'file)))
    (seq-remove (lambda (title) (seq-some (lambda (other) (string-search title other)) inside))
                (delete-dups outside))))

(defun me/panel-scope-smoke--open (panel)
  "Draw PANEL, an entry of `me/panel-list', afresh and return its buffer."
  (when (get-buffer (nth 2 panel))
    (kill-buffer (nth 2 panel)))
  (save-window-excursion (funcall (nth 1 panel)))
  (or (get-buffer (nth 2 panel)) (error "%s: no buffer" (car panel))))

(defun me/panel-scope-smoke--shown (titles)
  "Return the first of TITLES the current buffer holds, or nil."
  (let ((text (buffer-string)))
    (seq-find (lambda (title) (string-search title text)) titles)))

(defun me/panel-scope-smoke--run ()
  "Signal an error naming the first panel that fails the check."
  (let* ((scope (cdar me/panel-scope-paths))
         (titles (and scope (me/panel-scope-smoke--titles scope)))
         (found nil))
    (unless titles
      (error "Setup: no scope in local.el, or no open heading outside it"))
    (setq me/panel-scope scope)
    (dolist (panel me/panel-list)
      (with-current-buffer (me/panel-scope-smoke--open panel)
        (unless (string-search (concat "escopo: " scope) (or header-line-format ""))
          (error "%s: the header names no scope" (car panel)))
        (when-let* ((leak (me/panel-scope-smoke--shown titles)))
          (error "%s: shows %S" (car panel) leak))))
    (setq me/panel-scope nil)
    (dolist (panel me/panel-list)
      (with-current-buffer (me/panel-scope-smoke--open panel)
        (when (string-search "scope:" (or header-line-format ""))
          (error "%s: the header keeps a scope" (car panel)))
        (when (me/panel-scope-smoke--shown titles)
          (push (car panel) found))))
    (unless found
      (error "No panel shows a heading outside the scope with no scope: the check proves nothing"))
    (princ (format "%d headings outside the scope, shown with no scope by: %s\n"
                   (length titles) (string-join (nreverse found) ", ")))))

(condition-case err
    (progn (me/panel-scope-smoke--run)
           (princ "SCOPE SMOKE OK\n"))
  (error (princ (format "SCOPE SMOKE FAIL: %s\n" (error-message-string err)))
         (kill-emacs 1)))

;;; me-panel-scope-smoke.el ends here
