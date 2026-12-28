;; -*- lexical-binding: t; -*-

(setq inhibit-startup-message t         ; no splash screen
      maximise-on-startup nil           ; maximise emacs on startup
      )

;; first screen on startup ---
(use-package dashboard
  :ensure t
  :config
  (setq dashboard-banner-logo-title "While any text editor can save your files, only Emacs can save your soul"
        dashboard-startup-banner 3
        dashboard-items '((recents   . 7)
                          (projects  . 5)
                          (agenda    . 5)))
  (dashboard-setup-startup-hook)
  (add-hook 'server-after-make-frame-hook (lambda () (dashboard-refresh-buffer)))
  )

;; scrolling ---
(use-package ultra-scroll
  :ensure t
  :config (ultra-scroll-mode 1))

;; fonts ---

;; for icons
(use-package nerd-icons
  :ensure t
  :config
  )
;; IMPORTANT: Run
;; (nerd-icons-install-fonts 1)
;; on installation, to install icons fonts.

;; Set font
(defvar my/font-height 130)

(when (eq system-type 'darwin)
  (setq my/font-height 140))

(when (eq system-type 'android)
  (setq my/font-height 160))

(defun my/setup-fonts (frame)
  (with-selected-frame frame
    (when (display-graphic-p frame)
      ;; size first, so it applies even if a font is missing
      (set-face-attribute 'default nil :height my/font-height)
      (if (find-font (font-spec :family "DejaVu Sans Code"))
          (progn
            (set-face-attribute 'default nil
                                :family "DejaVu Sans Code" :weight 'normal)
            (set-face-attribute 'fixed-pitch nil
                                :family "DejaVu Sans Code" :height 1.0))
        (message "Font DejaVu Sans Code not found"))
      (when (find-font (font-spec :family "Open Sans"))
        (set-face-attribute 'variable-pitch nil
                            :family "Open Sans" :height 1.05)))))

(if (daemonp)
    (add-hook 'after-make-frame-functions #'my/setup-fonts)
  (my/setup-fonts (selected-frame)))

;; allows you to mix fixed and variable pitched faces in Org and LaTeX mode.
(use-package mixed-pitch
  :ensure t
  :defer t
  :hook ((org-mode      . mixed-pitch-mode)
         (markdown-mode . mixed-pitch-mode)
         (LaTeX-mode    . mixed-pitch-mode))
  :config (setq mixed-pitch-set-height t)
  )

;; line numbers ---
;; display lines numbers (relative for vim bindings and absolute for emacs bindings)
(setq-default display-line-numbers-width 3) ;; default line number width to 3 to avoid jumping

;; add hook to resist theme change
(defun my/enable-line-numbers ()
  (setq-local display-line-numbers-type
              (if (bound-and-true-p evil-mode) 'relative 'absolute))
  (display-line-numbers-mode 1))
(add-hook 'prog-mode-hook #'my/enable-line-numbers)


(defun my/fix-line-number-faces (&optional _frame)
  (set-face-attribute 'line-number nil :inherit 'default)
  (set-face-attribute 'line-number-current-line nil
                      :inherit 'line-number
                      :weight 'bold))
(if (daemonp)
    (add-hook 'server-after-make-frame-hook #'my/fix-line-number-faces)
  (add-hook 'after-init-hook #'my/fix-line-number-faces))

;; themes ---

(use-package gruvbox-theme
  :ensure t)
(use-package catppuccin-theme
  :ensure t
  :config (setq catppuccin-flavor 'macchiato)) ;; from 'latte, 'frappe, 'macchiato, or 'mocha (brighter to darker)

;; (load-theme 'gruvbox :no-confirm)

(use-package doom-themes
  :disabled t
  :ensure t
  :custom
  ;; Global settings (defaults)
  (doom-themes-enable-bold t)   ; if nil, bold is universally disabled
  (doom-themes-enable-italic t) ; if nil, italics is universally disabled
  ;; for treemacs users
  (doom-themes-treemacs-theme "doom-colors") ; use "doom-colors" for less minimal icon theme
  :config
  (setq doom-theme 'doom-one)

  ;; Avoid loading theme in daemon TTY
  (unless (daemonp)
    (load-theme doom-theme t))

  ;; Enable flashing mode-line on errors
  ;; (doom-themes-visual-bell-config)
  ;; Enable custom neotree theme (nerd-icons must be installed!)
  ;; (doom-themes-neotree-config)
  ;; or for treemacs users
  ;; (doom-themes-treemacs-config)
  ;; Corrects (and improves) org-mode's native fontification.
  (doom-themes-org-config)

  ;; Fix "unspecified-bg" error for GUI emacsclient frames
  (defun my/load-theme-for-server-frame ()
    (when (display-graphic-p)
      (mapc #'disable-theme custom-enabled-themes)
      (load-theme doom-theme t)))

  (add-hook 'server-after-make-frame-hook #'my/load-theme-for-server-frame)


  ;; ;; Ensure GUI frames get the correct theme after emacsclient connects
  ;; (defun my/load-theme-for-gui-frame (frame)
  ;;   (with-selected-frame frame
  ;;     (when (display-graphic-p frame)
  ;;       (mapc #'disable-theme custom-enabled-themes)
  ;;       (load-theme doom-theme t))))

  ;; ;; Use server-after-make-frame-hook specifically for emacsclient frames
  ;; (add-hook 'server-after-make-frame-hook #'my/load-theme-for-gui-frame)

  ;; ;; fix theme when frame created by emacsclient
  ;; (defun my/load-theme-on-gui ()
  ;;   (when (display-graphic-p)
  ;;     (mapc #'disable-theme custom-enabled-themes)
  ;;     (load-theme doom-theme t)))

  ;; (add-hook 'server-after-make-frame-hook #'my/load-theme-on-gui)
  )

(use-package base16-theme
  :ensure t
  :config
  ;; (load-theme 'base16-everforest-dark-hard t)
  (load-theme 'base16-precious-light-warm t)
  ;; (load-theme 'base16-papercolor-light t)
  )

;; add a border ---
(use-package spacious-padding
  :ensure t
  :config
  ;; Function to enable padding in a GUI frame
  (defun my/enable-spacious-padding-for-frame ()
    (when (display-graphic-p)
      (spacious-padding-mode 1)))

  ;; Enable for current frame if GUI
  (when (display-graphic-p)
    (spacious-padding-mode 1))

  ;; Also hook emacsclient frames
  (add-hook 'server-after-make-frame-hook #'my/enable-spacious-padding-for-frame)
  )
