;; C configuration  -*- lexical-binding: t; -*-
(with-eval-after-load 'cc-mode
  (define-key c-mode-map (kbd "<f5>") #'my/make-compile)
  (define-key c-mode-map (kbd "<f6>") #'my/make-run)
  (define-key c++-mode-map (kbd "<f5>") #'my/make-compile)
  (define-key c++-mode-map (kbd "<f6>") #'my/make-run))

;; company backend for C/C++
;; (use-package company-rtags
;;   :ensure t
;;   :after company
;;   :config (push 'company-rtags company-backends)
;;   )

(setq-default c-basic-offset 2)
(setq-default c-ts-mode-indent-offset 2)

;; (use-package c-ts-mode
;;   :defer t
;;   :hook (c-ts-mode . eglot-ensure)
;;   :config
;;   (ts-add-lang 'c "https://github.com/tree-sitter/tree-sitter-c")
;;   )
