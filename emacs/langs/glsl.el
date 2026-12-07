;; for GLSL, compile and run functions  -*- lexical-binding: t; -*-
(use-package glsl-ts-mode
  :defer t
  :hook (glsl-ts-mode . eglot-ensure)
  :bind (:map glsl-ts-mode-map
              ("<f5>"   . (lambda () (interactive) (my/make-compile nil nil "shaders")))
              ("<S-f5>" . (lambda () (interactive) (my/make-compile nil t   "shaders")))
              ("<f6>"   . (lambda () (interactive) (my/make-run (format "FRAG_SHADER_PATH=%s" buffer-file-name) nil "shaders")))
              ("<S-f6>" . (lambda () (interactive) (my/make-run (format "FRAG_SHADER_PATH=%s" buffer-file-name) t   "shaders"))))
  :mode ("\\.\\(frag\\|vert\\)\\'" . glsl-ts-mode)
  :config
  (add-to-list 'eglot-server-programs '(glsl-ts-mode . ("glsl_analyzer")))
  (ts-add-lang 'glsl "https://github.com/tree-sitter-grammars/tree-sitter-glsl" nil nil nil)
  (setf (alist-get 'glsl-ts-mode treesit-fold-range-alist)
        (alist-get 'glsl-mode treesit-fold-range-alist)))
)
