;;; gatsby-text-test.el --- tests for gatsby>text.el  -*- lexical-binding: t; -*-

(require 'ert)
(require 'gatsby-text)

;; Text mode tests would require running Emacs with a display
;; Keeping test file minimal for now

(ert-deftest gatsby>>mermaid-compile--renders-png ()
  (skip-unless (executable-find "mmdr"))
  (require 'markdown-mermaid)
  (let* ((markdown-mermaid-mmdc-path (executable-find "mmdr"))
         (result (gatsby>>mermaid-compile "graph TD\n  A --> B\n"))
         (output (car result)))
    (unwind-protect
        (progn
          (should (file-exists-p output))
          (should (eq (image-type-from-file-header output) 'png)))
      (mapc #'delete-file (cadr result)))))

(ert-deftest gatsby>>mermaid-compile--returns-nil-on-error ()
  (skip-unless (executable-find "mmdr"))
  (require 'markdown-mermaid)
  (let ((markdown-mermaid-mmdc-path (executable-find "mmdr")))
    (should-not (gatsby>>mermaid-compile "not a diagram {{{"))))

(provide 'gatsby-text-test)
;;; gatsby-text-test.el ends here
