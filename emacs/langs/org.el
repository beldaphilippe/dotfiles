;; -*- lexical-binding: t; -*-

;;; Platform detection
(defconst my/android-app-p (eq system-type 'android)
  "Non-nil in the native Android port of Emacs.")

(defconst my/termux-p
  (and (not my/android-app-p) (getenv "TERMUX_VERSION") t)
  "Non-nil in Emacs running inside Termux.")

(defconst my/android-p (or my/android-app-p my/termux-p))

;; Let the native app find Termux programs (needs the shared-user-ID builds)
(when my/android-app-p
  (let ((bin "/data/data/com.termux/files/usr/bin"))
    (when (file-directory-p bin)
      (add-to-list 'exec-path bin)
      (setenv "PATH" (concat bin path-separator (getenv "PATH")))))

  ;; Touch-friendly UI
  (setq touch-screen-display-keyboard t)
  (setq tool-bar-position 'bottom)
  (tool-bar-mode 1)
  (modifier-bar-mode 1))          ; on-screen Ctrl/Meta buttons

;;; Inline images
(defun my/org-show-images ()
  "Display or refresh inline images, if this frame supports them."
  (when (and (derived-mode-p 'org-mode) (display-images-p))
    (if (fboundp 'org-link-preview-region)      ; Org 9.8+
        (org-link-preview-region nil t)
      (org-display-inline-images nil t))))

(use-package org-modern
  :ensure t
  :hook ((org-mode . org-modern-mode)
         (org-modern-mode . my/org-show-images)
         (org-modern-mode . visual-line-mode)
         ;; update images after code block execution
         (org-babel-after-execute . my/org-show-images))
  :init
  (setq org-pretty-entities t)
  (setq org-hide-emphasis-markers t)
  (setq org-confirm-babel-evaluate nil) ; no confirmation before running code
  (when my/android-p
    (setq org-image-max-width 'window)) ; keep images on screen

  )

(use-package olivetti
  :ensure t
  :hook (org-mode . olivetti-mode))

;;; Mermaid (desktop only)
(use-package ob-mermaid
  :if (not my/android-p)
  :ensure t
  :after org
  :config
  (setq ob-mermaid-cli-path "mmdc"))

(with-eval-after-load 'org
  (org-babel-do-load-languages
   'org-babel-load-languages
   `((emacs-lisp . t)
     ,@(unless my/android-p '((mermaid . t))))))
