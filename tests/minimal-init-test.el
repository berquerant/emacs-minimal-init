;;; minimal-init-test.el --- Unittest -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'minimal-init)

(ert-deftest test-minimal-init-setup ()
  "`minimal-init-setup-done' should be non-nil after `minimal-init-setup'."
  (minimal-init-setup)
  (should (eq minimal-init-setup-done t))
  (should (eq isearch-lazy-count t))
  (when (boundp 'electric-pair-mode)
    (should (eq electric-pair-mode t))))

(ert-deftest test-minimal-init-ispell-japanese ()
  "Japanese skip pattern should be added to `ispell-skip-region-alist' after `ispell' loads."
  (minimal-init-setup)
  (require 'ispell)
  (should (member '("[^\000-\377]+") ispell-skip-region-alist)))

(provide 'minimal-init-test)
;;; minimal-init-test.el ends here
