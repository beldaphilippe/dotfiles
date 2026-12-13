;; -*- lexical-binding: t; -*-
(use-package typst-ts-mode
  :ensure t
  :defer t
  :hook ((typst-ts-mode . eglot-ensure)
         (typst-ts-mode . hs-minor-mode)
         (typst-ts-mode . treesit-fold-mode)
         (typst-ts-mode . my/enable-line-numbers)
         )
  :custom (typst-ts-indent-offset 2)
  :config
  (ts-add-lang 'typst "https://github.com/uben0/tree-sitter-typst")
  (add-to-list 'eglot-server-programs '(typst-ts-mode . ("tinymist")))

  (set-keymap-parent typst-ts-mode-map prog-mode-map)
)

(use-package typst-preview
  :ensure t
  :after typst-ts-mode
  :demand t
  :config
  (define-key typst-ts-mode-map (kbd "C-c C-p") #'typst-preview-mode)
  )
