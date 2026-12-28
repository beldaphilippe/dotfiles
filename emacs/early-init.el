;; -*- lexical-binding: t; -*-

(dolist (mode
         '(tool-bar-mode       ;; Remove toolbar
           scroll-bar-mode     ;; Remove scrollbars
           menu-bar-mode))     ;; Remove menu bar
  (funcall mode 0))

;; Android app only: make Termux programs available
(when (eq system-type 'android)
  (setenv "PATH" (format "%s:%s" "/data/data/com.termux/files/usr/bin"
                         (getenv "PATH")))
  (push "/data/data/com.termux/files/usr/bin" exec-path))
