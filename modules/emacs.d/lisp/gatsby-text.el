;;; gatsby-text.el --- specific config for editing text files -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:
(require 'gatsby--utility)

(use-package markdown-mode
  :ensure (:host github :repo "jrblevin/markdown-mode")
  :custom (markdown-fontify-code-blocks-natively t)
  :init
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(markdown-mode "harper-ls" "-s")))
  :hook
  (markdown-mode . corfu-mode)
  (markdown-mode . eglot-ensure)
  (markdown-mode . display-line-numbers-mode))

(use-package markdown-mermaid
  :ensure (markdown-mermaid :type git :host github :repo "pasunboneleve/markdown-mermaid")
  :custom (markdown-mermaid-mmdc-path (executable-find "mmdr"))
  :evil-bind ((:maps markdown-mode-map) ("C-c m" . #'markdown-mermaid-preview))
  :config
  ;; mmdr has no `-b', needs `-e png', and stretches the image to `--width'
  (advice-add 'markdown-mermaid--compile :override #'gatsby>>mermaid-compile))

(defun gatsby>>mermaid-compile (mermaid-code)
  "Render MERMAID-CODE to a PNG with mmdr in the current theme colors.
Return (OUTPUT-PATH TEMP-FILES), or nil when mmdr fails."
  (let* ((colors (markdown-mermaid--get-theme-colors))
         (fg (alist-get 'fg colors))
         (bg (alist-get 'bg colors))
         (secondary (alist-get 'secondary colors))
         (input (make-temp-file "mermaid-block-" nil ".mmd" mermaid-code))
         (output (make-temp-file "mermaid-block-" nil ".png"))
         (config
          (make-temp-file "mermaid-config-"
                          nil ".json"
                          (json-encode
                           `((theme . "base")
                             (themeVariables
                              .
                              ((background . ,bg)
                               (primaryColor . ,bg)
                               (primaryTextColor . ,fg)
                               (primaryBorderColor . ,secondary)
                               (lineColor . ,(alist-get 'lines colors))
                               (secondaryColor . ,bg)
                               (tertiaryColor . ,bg)
                               (actorBkg . ,bg)
                               (actorBorder . ,secondary)
                               (actorTextColor . ,fg)))))))
         (files (list input output config)))
    (if (zerop
         (call-process markdown-mermaid-mmdc-path
                       nil
                       "*mermaid-error*"
                       nil
                       "-i"
                       input
                       "-o"
                       output
                       "-e"
                       "png"
                       "-c"
                       config))
        (list output files)
      (mapc #'delete-file files)
      nil)))

(use-package typst-ts-mode
  :ensure (:host sourcehut :repo "meow_king/typst-ts-mode")
  :defer t
  :custom-face
  (typst-ts-markup-raw-blob-face ((t :inherit 'default)))
  (typst-ts-markup-rawspan-lang-face ((t :inherit 'default :weight bold)))
  :hook
  (typst-ts-mode . eglot-ensure)
  (typst-ts-mode . corfu-mode)
  (typst-ts-mode . display-line-numbers-mode)
  (typst-ts-mode . gatsby>>typst-cleanup-watch)
  (typst-ts-mode . gatsby>>typst-stop-watching)
  :init
  ;; tree-sitter
  (gatsby>install-treesitter-grammar 'typst "https://github.com/uben0/tree-sitter-typst"
                                     "v0.11.0")

  ;; lsp
  (with-eval-after-load 'eglot
    (add-to-list
     'eglot-server-programs
     '(typst-ts-mode "rass" "--" "tinymist" "lsp" "--" "typos-lsp")))

  :config
  (defun gatsby>typst-compile-and-watch ()
    "Stop any existing watch and start watching the current file."
    (interactive)
    (when (and (boundp 'typst-ts-watch-mode) typst-ts-watch-mode)
      (typst-ts-watch-stop))
    (typst-ts-watch-mode 1)
    (typst-ts-compile-and-preview))

  (defun gatsby>>typst-cleanup-watch ()
    "Stop the watch process if it is active."
    (when (and (boundp 'typst-ts-watch-mode) typst-ts-watch-mode)
      (typst-ts-watch-stop)))

  (defun gatsby>>typst-stop-watching (&rest _)
    (add-hook 'kill-buffer-hook #'gatsby>>typst-cleanup-watch nil t))

  :evil-bind
  ((:maps typst-ts-mode-map :states normal)
   ("SPC r r" . #'gatsby>typst-compile-and-watch)
   ("SPC r o" . #'typst-ts-preview)))

(gatsby>use-internal-package org
  :defer t
  :hook (org-mode . corfu-mode)
  :config
  (defun gatsby>org-show-block (&optional element)
    "Open folded elements at point."
    (interactive)
    (let* ((element (or element (org-element-at-point)))
           (element-type (org-element-type element)))
      ;; (message (format "current element type is %s" element-type))
      (cond
       ((eq element-type 'org-data)
        (message "No foldable element at point"))
       ((memq
         element-type
         '(src-block special-block example-block export-block dynamic-block))
        (save-excursion
          (goto-char (org-element-begin element))
          (org-fold-hide-block-toggle 'off)))
       ((memq element-type '(drawer property-drawer))
        (save-excursion
          (goto-char (org-element-begin element))
          (org-fold-hide-drawer-toggle 'off)))
       ((memq element-type '(section headline))
        (evil-open-fold))
       (t
        (gatsby>org-show-block (org-element-parent element))))))

  (defun gatsby>org-hide-block (&optional element)
    "Hide/fold elements at point."
    (interactive)
    (let* ((element (or element (org-element-at-point)))
           (element-type (org-element-type element)))
      (message "current element is a %s" element-type)
      (cond
       ((eq element-type 'org-data)
        (message "No foldable element at point"))
       ((memq
         element-type
         '(src-block special-block example-block export-block dynamic-block))
        (save-excursion
          (goto-char (org-element-begin element))
          (org-fold-hide-block-toggle t)))
       ((memq element-type '(drawer property-drawer))
        (save-excursion
          (goto-char (org-element-begin element))
          (org-fold-hide-drawer-toggle t)))
       ((memq element-type '(section headline))
        (evil-close-fold))
       (t
        (gatsby>org-hide-block (org-element-parent element))))))

  :evil-bind
  ((:maps org-mode-map :states (normal visual))
   ("z o" . #'gatsby>org-show-block)
   ("z c" . #'gatsby>org-hide-block)
   ("<" . #'org-previous-visible-heading)
   (">" . #'org-next-visible-heading)))

(use-package csv-mode
  :mode "\\.[tc]sv\\'"
  :ensure (:type git :repo "https://github.com/emacsmirror/csv-mode.git" :branch "master")
  :hook (csv-mode . csv-align-mode))

(provide 'gatsby-text)
;;; gatsby-text.el ends here
