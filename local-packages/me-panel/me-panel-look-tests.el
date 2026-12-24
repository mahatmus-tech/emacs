;;; me-panel-look-tests.el --- Tests for me-panel-look -*- lexical-binding: t -*-

;; Run:  make test

;;; Code:

(require 'ert)
(require 'seq)
(require 'me-panel-look)

(ert-deftest me-panel-look-loads-alone ()
  "The drawing of the day panel needs the palette without Org or a panel."
  (with-temp-buffer
    (let ((status (call-process
                   (expand-file-name invocation-name invocation-directory)
                   nil t nil "-Q" "--batch"
                   "-L" (file-name-directory (locate-library "me-panel-look"))
                   "-l" "me-panel-look"
                   "--eval" "(princ (list (featurep 'org) (featurep 'magit-section)))")))
      (should (equal status 0))
      (should (string-suffix-p "(nil nil)" (buffer-string))))))

(ert-deftest me-panel-look-colors ()
  (should (equal (mapcar #'car me/panel-colors) '(plan wait late done)))
  (dolist (pair me/panel-colors)
    (should (string-match-p "\\`#[[:xdigit:]]\\{6\\}\\'" (cdr pair))))
  (should (= 4 (length (seq-uniq (mapcar #'cdr me/panel-colors))))))

(ert-deftest me-panel-look-type-icons ()
  (should (equal (mapcar #'car me/panel-type-icons)
                 '(task milestone agent run question change merge-request event inbox project)))
  (dolist (pair me/panel-type-icons)
    (should (characterp (cdr pair))))
  (should (= 10 (length (seq-uniq (mapcar #'cdr me/panel-type-icons))))))

(ert-deftest me-panel-look-faces ()
  (should (eq (face-attribute 'me/panel-section :inherit) 'bold))
  (should (equal (face-attribute 'me/panel-section :height) 1.15))
  (should (eq (face-attribute 'me/panel-name :inherit) 'bold)))

(provide 'me-panel-look-tests)
;;; me-panel-look-tests.el ends here
