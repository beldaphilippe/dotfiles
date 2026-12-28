;; -*- lexical-binding: t; -*-

;; Org mode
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

;;; Touch outline (Android app only)
(when (eq system-type 'android)
  (defvar my/org-double-tap-delay 0.4
    "Maximum seconds between the two taps of a double tap.")

  (defvar my/org-last-tap nil
    "Time, buffer and line position of the last heading tap.")

  (defun my/org-toggle-heading ()
    "Fold or unfold the subtree at point."
    (save-excursion
      (org-back-to-heading t)
      (if (org-fold-folded-p (line-end-position))
          (progn (org-fold-show-entry)
                 (org-fold-show-children))
        (org-fold-hide-subtree))))

  (defun my/org-tap (event)
    "Single tap on a heading toggles folding; double tap edits it."
    (interactive "e")
    (mouse-set-point event)
    (when (org-at-heading-p)
      (let* ((here (list (current-buffer) (line-beginning-position)))
             (double (and my/org-last-tap
                          (equal (cdr my/org-last-tap) here)
                          (< (float-time (time-since (car my/org-last-tap)))
                             my/org-double-tap-delay))))
        (my/org-toggle-heading)   ; a second tap undoes the first toggle
        (setq my/org-last-tap (unless double (cons (current-time) here)))
        ;; keyboard: show on double tap, hide on single tap
        (frame-toggle-on-screen-keyboard (selected-frame) (not double)))))

  (with-eval-after-load 'org
    (setq org-startup-folded 'overview)
    (define-key org-mode-map [mouse-1] #'my/org-tap)))
