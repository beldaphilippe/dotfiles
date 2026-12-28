;; -*- lexical-binding: t; -*-

;; custom file ---
;; for the modifications made with emacs GUI
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(unless (file-exists-p custom-file)
  (write-region "" nil custom-file))
(load custom-file)

;; vertical line on programming buffers ---
(setq-default fill-column 100)
(setq-default display-fill-column-indicator-character ?│) ; use a thin vertical bar
(add-hook 'prog-mode-hook #'display-fill-column-indicator-mode)  ; display a visual line at <fill-column> characters

;; delete selected text ---
(delete-selection-mode 1)

;; git ---
(use-package magit
    :ensure t)

(use-package editorconfig
    :config
  (editorconfig-mode 1))

;; extend pattern on visual line ---
(use-package extend-pattern
    :disabled t
    :ensure nil
    :load-path "../ext"
    :hook (prog-mode . extend-pattern-mode))

;; open URLs in the default web browser (not EWW) using XDG's utilace
(setq-default  browse-url-generic-program "xdg-open")
;; to edit gpg files, password asker
(setq-default epa-pinentry-mode 'loopback)
;; stop me from freezing emacs
(global-unset-key (kbd "C-z"))
;; yank at local cursor pos
(setq mouse-yank-at-point t)
;; top and bot line blink once on error/warning
(setq visible-bell t)

;; parenthesis ---
(show-paren-mode 1)       ;; matching parentheses
(setq-default show-paren-delay 0 ;; no delay
              show-paren-style 'parenthesis
              show-paren-when-point-inside-paren t)
(electric-pair-mode 1);; auto close bracket insertion
(setq electric-pair-pairs
      (append electric-pair-pairs
              '((?\{ . ?\}))))
;; (?' . ?'))))

(defun goto-matching-parenthesis (arg)
  "Go to the matching parenthesis."
  (interactive "p")
  (cond ((looking-at "\\s\(") (forward-list 1) (backward-char 1))
        ((looking-at "\\s\)") (forward-char 1) (backward-list 1))
        (t (self-insert-command (or arg 1)))))

;; backups files ---
;; Define subdirectories inside `user-emacs-directory`
(defvar my-backup-dir (expand-file-name "backups/" user-emacs-directory))
(defvar my-autosave-dir (expand-file-name "autosaves/" user-emacs-directory))
;; Create the directories if they don't exist
(unless (file-exists-p my-backup-dir) (make-directory my-backup-dir t))
(unless (file-exists-p my-autosave-dir) (make-directory my-autosave-dir t))
;; Configure Emacs to use them
(setq backup-directory-alist `((".*" . ,my-backup-dir)))
(setq auto-save-file-name-transforms `((".*" ,my-autosave-dir t)))

;; align regexp ---
(setq-default align-default-spacing 1)

(defun align-regexp-repeat (beg end regexp
                            &optional group spacing)
  "Wrapper for align-regexp with repeat."
  (interactive
   (list (region-beginning)
         (region-end)
         (concat "\\(\\s-*\\)"
                 (read-string "Align regexp: "))
         1
         align-default-spacing))
  (align-regexp beg end regexp group spacing t))

(defun align-table (beg end)
  "Align fields after commas.
Keeps commas attached to the preceding field."
  (interactive "r")
  (align-regexp beg end
                ",\\(\\s-*\\)"
                1 1 t))

(defalias 'ar #'align-regexp-repeat)

;; management of GC ---
(use-package gcmh
    ;; :disabled t
    :ensure t
    :config
    (gcmh-mode 1))

;; indentation guides ---
(use-package highlight-indent-guides
    :ensure t
    :defer t
    ;; :hook
    ;; (prog-mode . (lambda ()
    ;;                ( (derived-mode-p 'emacs-lisp-mode
    ;;                                        'nix-ts-mode)
    ;;                  (highlight-indent-guides-mode 1))))
    :custom
    (highlight-indent-guides-delay 0)     ; time to wait before refreshing
    (highlight-indent-guides-auto-enabled t)
    (highlight-indent-guides-responsive 'top)

    (highlight-indent-guides-method 'character)
    (highlight-indent-guides-auto-character-face-perc 30)
    (highlight-indent-guides-auto-top-character-face-perc 100)
    )

;; nombre de match pour les recherches C-s affiché dans la modeline ---
(use-package anzu
    :ensure t
    :config
    (global-anzu-mode))

(defun isearch-with-region ()
  "Use region as the isearch text."
  (when mark-active
    (let ((region (funcall region-extract-function nil)))
      (deactivate-mark)
      (isearch-push-state)
      (isearch-yank-string region))))

(add-hook 'isearch-mode-hook #'isearch-with-region)




;; (defun rename-current-buffer-file ()
(defun mv ()
  "Renames current buffer and file it is visiting."
  (interactive)
  (let* ((name (buffer-name))
         (filename (buffer-file-name))
         (basename (file-name-nondirectory filename)))
    (if (not (and filename (file-exists-p filename)))
        (error "Buffer '%s' is not visiting a file!" name)
        (let ((new-name (read-file-name "New name: " (file-name-directory filename) basename nil basename)))
          (if (get-buffer new-name)
              (error "A buffer named '%s' already exists!" new-name)
              (rename-file filename new-name 1)
              (rename-buffer new-name)
              (set-visited-file-name new-name)
              (set-buffer-modified-p nil)
              (message "File '%s' successfully renamed to '%s'"
                       name (file-name-nondirectory new-name)))))))

;; trailing whitespaces ---
(use-package ws-butler
    :ensure t
    :hook (prog-mode . ws-butler-mode)
    :custom
    ;; Only trim whitespace outside of string literals
    (ws-butler-trim-predicate
     (lambda (beg end)
       "Trim whitespace only if region is not part of a string."
       (not (eq 'font-lock-string-face
                (get-text-property end 'face)))))

    ;; Optional: preserve whitespace before point
    ;; (ws-butler-keep-whitespace-before-point t)
    )

;; adding new line at the end of file ---
(setq-default require-final-newline t)

;; tabs ---
(setq-default tab-width 4
              indent-tabs-mode nil)

;; folds ---
(require 'cl-lib)
(require 'seq)

(use-package kirigami
  :ensure t
  :defer t
  :init (kirigami-global-mode 1)
  :bind (("C-<tab>" . kirigami-toggle-fold)
         ("C-<iso-lefttab>" . my/toggle-level-at-point))
  )

;; Backend selection: replaces `global-treesit-fold-mode'
(use-package treesit-fold
  :ensure t
  :commands (treesit-fold-mode))

(defun my/setup-folding ()
  "Use `treesit-fold-mode' if it works in this buffer, else `hs-minor-mode'."
  (when (require 'treesit-fold nil t)
    ;; Turns itself back off if there's no parser or no fold rules
    (treesit-fold-mode 1))
  (unless (bound-and-true-p treesit-fold-mode)
    ;; Some modes don't support hideshow
    (ignore-errors (hs-minor-mode 1))))

1(add-hook 'prog-mode-hook #'my/setup-folding)

(defun my/tsf--foldable-types ()
  "Node-type strings treesit-fold can fold in the current buffer (comments excluded)."
  (let (types)
    (dolist (entry treesit-fold-range-alist)
      (when (derived-mode-p (car entry))
        (dolist (rule (cdr entry))
          (let ((name (format "%s" (car rule))))
            (unless (string-match-p "comment" name)
              (push name types))))))
    types))

(defun my/tsf--foldable-p (node types)
  "Non-nil if NODE is a multi-line node whose type is in TYPES."
  (and (member (treesit-node-type node) types)
       (< (line-number-at-pos (treesit-node-start node))
          (line-number-at-pos (treesit-node-end node)))))

(defun my/tsf--context-node (types)
  "Innermost foldable node containing point, or nil."
  (let ((node (treesit-node-at (point)))
        (pt (point))
        found)
    (while (and node (not found))
      (if (and (my/tsf--foldable-p node types)
               (<= (treesit-node-start node) pt)
               (< pt (treesit-node-end node)))
          (setq found node)
        (setq node (treesit-node-parent node))))
    found))

(defun my/tsf--collect (root types level)
  "Foldable descendants of ROOT exactly LEVEL foldable levels down."
  (let (result)
    (cl-labels ((walk (n depth)
                  (dolist (c (treesit-node-children n t))
                    (if (my/tsf--foldable-p c types)
                        (if (= (1+ depth) level)
                            (push c result)
                          (walk c (1+ depth)))
                      (walk c depth)))))
      (walk root 0))
    (nreverse result)))

(defun my/tsf--fold-overlays (beg end)
  "treesit-fold overlays between BEG and END."
  (seq-filter (lambda (ov)
                (let ((inv (overlay-get ov 'invisible)))
                  (and (symbolp inv) inv
                       (string-prefix-p "treesit-fold" (symbol-name inv)))))
              (overlays-in beg end)))

(defun my/tsf-hide-level (level)
  "Fold all foldable nodes LEVEL levels below the enclosing fold."
  (interactive "p")
  (let* ((types (my/tsf--foldable-types))
         (ctx (or (my/tsf--context-node types)
                  (treesit-buffer-root-node))))
    (save-excursion
      (dolist (n (my/tsf--collect ctx types level))
        (goto-char (treesit-node-start n))
        (ignore-errors (treesit-fold-close))))))

(defun my/tsf-toggle-level-at-point (level)
  "If any fold exists in the enclosing block, open them; else hide LEVEL."
  (interactive "p")
  (let* ((types (my/tsf--foldable-types))
         (ctx (or (my/tsf--context-node types)
                  (treesit-buffer-root-node)))
         (ovs (my/tsf--fold-overlays (treesit-node-start ctx)
                                     (treesit-node-end ctx))))
    (if ovs
        (mapc #'delete-overlay ovs)
      (my/tsf-hide-level level))))

(defun my/treesit-fold-toggle-all ()
  "If any fold exists, open everything; else close all."
  (interactive)
  (if (seq-some (lambda (ov) (eq (overlay-get ov 'invisible) 'treesit-fold))
                (overlays-in (point-min) (point-max)))
      (treesit-fold-open-all)
    (treesit-fold-close-all)))

;; Hideshow version of the level toggle
(defun my/hs-block-bounds ()
  "Return (BEG . END) of the enclosing hideshow block, or nil."
  (save-excursion
    (when (if (boundp 'hs-find-block-beginning-function) ; Emacs 31+
              (funcall hs-find-block-beginning-function)
            (hs-find-block-beginning))
      (let ((beg (point)))
        (funcall (if (boundp 'hs-forward-sexp-function)
                     hs-forward-sexp-function
                   hs-forward-sexp-func)
                 1)
        (cons beg (point))))))

(defun my/hs-toggle-level-at-point (level)
  "Open folds in the enclosing block if any exist; else hide LEVEL."
  (let* ((bounds (my/hs-block-bounds))
         (beg (if bounds (car bounds) (point-min)))
         (end (if bounds (cdr bounds) (point-max)))
         (ovs (seq-filter (lambda (ov) (overlay-get ov 'hs))
                          (overlays-in beg end))))
    (cond (ovs (mapc #'delete-overlay ovs))
          ;; Top level, level 1: fold all top-level blocks, keep comments
          ((and (not bounds) (= level 1))
           (let ((hs-hide-comments-when-hiding-all nil))
             (save-excursion (hs-hide-all))))
          (t (save-excursion (hs-hide-level level))))))

;; Dispatcher
(defun my/toggle-level-at-point (level)
  "Toggle folds LEVEL deep using whichever backend is active."
  (interactive "p")
  (cond ((bound-and-true-p treesit-fold-mode)
         (my/tsf-toggle-level-at-point level))
        ((bound-and-true-p hs-minor-mode)
         (my/hs-toggle-level-at-point level))
        (t (user-error "No folding backend in this buffer"))))

;; (use-package hideshow
;;     :hook (prog-mode . hs-minor-mode)
;;     :config
;;     (setq hs-hide-comments-when-hiding-all nil)
;;     (setq hs-isearch-open t)

;;     (defun my/hs--block-bounds ()
;;       "Return (BEG . END) of the block enclosing point, or the whole buffer."
;;       (save-excursion
;;         (if (hs-find-block-beginning)
;;             (let ((beg (match-beginning 0)))
;;               (goto-char beg)
;;               (funcall hs-forward-sexp-func 1)
;;               (cons beg (point)))
;;             (cons (point-min) (point-max)))))

;;     (defun my/hs-toggle-level-at-point (level)
;;       "If any fold exists in the current block, show them all; else hide LEVEL."
;;       (interactive "p")
;;       (pcase-let ((`(,beg . ,end) (my/hs--block-bounds)))
;;         (if (seq-some (lambda (ov) (overlay-get ov 'hs))
;;                       (overlays-in beg end))
;;             (save-restriction
;;               (narrow-to-region beg end)
;;               (hs-show-all))
;;             (hs-hide-level level))))

;;     :bind (:map hs-minor-mode-map
;;                 ("C-<tab>" . hs-toggle-hiding)
;;                 ("C-<iso-lefttab>" .   my/hs-toggle-level-at-point)))

(defun my-goto-definition (event)
  (interactive "e")
  (mouse-set-point event)
  (call-interactively #'xref-find-definitions))

;; multi cursors ---
(use-package multiple-cursors
    :ensure t
    :config
    (define-key mc/keymap (kbd "<return>") nil)
    )

;; key bindings ---

(global-set-key (kbd "M-i") 'indent-relative)           ;; indent-relative
(global-set-key (kbd "M-g i") 'consult-imenu)           ;; imenu
(global-set-key (kbd "C-x b") 'consult-buffer)          ;; replace string
(global-set-key (kbd "C-x C-b") 'consult-buffer)        ;; avoid fat fingers
(global-set-key (kbd "C-ù") 'goto-matching-parenthesis) ;; go to matching parenthesis
(global-set-key (kbd "<C-down-mouse-1>") #'ignore)      ;; remove binding
(define-key prog-mode-map (kbd "<C-mouse-1>") #'my-goto-definition) ;; go to symbol definition
(define-key prog-mode-map (kbd "<mouse-8>") 'xref-go-back) ;; go back from symbol definition
(define-key prog-mode-map (kbd "<mouse-9>") 'xref-go-forward)
(global-unset-key (kbd "M-<down-mouse-1>"))
(global-set-key (kbd "M-<mouse-1>") 'mc/add-cursor-on-click) ; add new cursors (C-g to return to 1 cursor)
(global-unset-key (kbd "C-x n"))
(global-set-key (kbd "C-x C-n") 'mc/mark-next-like-this) ; add a new cursor on the line under
(global-set-key (kbd "C-c h") 'replace-string)                      ;; replace string
(global-set-key (kbd "C-S-s") 'consult-grep)                        ;; project-level pattern search
(global-set-key [M-right] 'forward-sexp)
(global-set-key [M-left] 'backward-sexp)
(global-set-key (kbd "C-x t") 'treemacs)         ;; toggle treemacs
(global-set-key (kbd "RET") 'newline-and-indent) ;; indent after newline
(global-set-key (kbd "C-j") 'join-line)          ;; join line with previous one
(global-set-key (kbd "C-$") 'window-swap-states) ;; join line with previous one

(defvar my/android-notes-path "/content/storage/com.android.externalstorage.documents/primary:Documents%2Fnotes%2Forg_notes")
(when (eq system-type 'android)
  (global-set-key (kbd "<volume-up>") (lambda () (interactive) (find-file (concat  my/android-notes-path "/Notes.org"))))
 )
