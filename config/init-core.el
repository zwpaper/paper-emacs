;;; init-core.el --- Core editor and OS settings -*- lexical-binding: t; -*-

;;; Commentary:
;; Core Emacs behavior, encoding, backups, macOS integration, and built-in tools.

;;; Code:

;; Encoding: UTF-8 everywhere with Unix line endings
(setenv "LANG" "en_US.UTF-8")
(setq-default buffer-file-coding-system 'utf-8-unix)
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(set-selection-coding-system 'utf-8)
(setq locale-coding-system 'utf-8)

;; Backups and auto-saves in temporary directory
(setq backup-directory-alist `((".*" . ,temporary-file-directory))
      auto-save-file-name-transforms `((".*" ,temporary-file-directory t))
      backup-by-copying t
      delete-old-versions t
      kept-new-versions 6
      kept-old-versions 2
      version-control t)

;; Editing defaults
(setq-default indent-tabs-mode nil
              tab-width 4)
(setq electric-indent-mode nil
      column-number-mode t
      require-final-newline t
      shift-select-mode nil
      scroll-conservatively 1
      dired-dwim-target t
      bookmark-save-flag 1)

;; Confirm before quitting Emacs (default yes after 10s timeout)
(setq confirm-kill-emacs
      (lambda (_prompt) (y-or-n-p-with-timeout "Whether to quit Emacs: " 10 "y")))

;; Save cursor position in visited files
(save-place-mode 1)

;; Recent files
(use-package recentf
  :ensure nil
  :init
  (recentf-mode 1)
  :custom
  (recentf-save-file (expand-file-name "recentf" user-emacs-directory))
  (recentf-max-menu-items 100)
  (recentf-max-saved-items 200))

;; GPG encryption support
(use-package epa-file
  :ensure nil
  :config
  (epa-file-enable)
  (setq epg-pinentry-mode 'loopback))

;; Built-in keybinding hints (Emacs 30+)
(when (fboundp 'which-key-mode)
  (which-key-mode 1))

;; Render ANSI colors in compilation buffers (built-in since Emacs 28)
(use-package ansi-color
  :ensure nil
  :hook (compilation-filter . ansi-color-compilation-filter))

;; Additional PATH entries
(dolist (dir '("/opt/homebrew/bin" "/usr/local/bin"))
  (when (file-directory-p dir)
    (add-to-list 'exec-path dir)))

;; macOS clipboard helpers
(defun my/pasteboard-copy ()
  "Copy active region to macOS system pasteboard."
  (interactive)
  (when (use-region-p)
    (shell-command-on-region (region-beginning) (region-end) "pbcopy")))

(defun my/pasteboard-paste ()
  "Paste from macOS system pasteboard via `pbpaste'."
  (interactive)
  (shell-command-on-region
   (point) (if (use-region-p) (mark) (point)) "pbpaste" nil t))

(defun my/pasteboard-cut ()
  "Cut active region to macOS system pasteboard."
  (interactive)
  (when (use-region-p)
    (my/pasteboard-copy)
    (delete-region (region-beginning) (region-end))))

;; macOS-specific settings
(when (eq system-type 'darwin)
  (when (display-graphic-p)
    (use-package exec-path-from-shell
      :config
      (exec-path-from-shell-initialize))

    (tooltip-mode -1)
    (setq ns-pop-up-frames nil
          ns-use-proxy-icon nil
          frame-title-format nil)

    ;; Isolate Emacs kill-ring from macOS system pasteboard;
    ;; use Cmd+C / Cmd+V / Cmd+X to interact with the system clipboard.
    (setq interprogram-cut-function nil
          interprogram-paste-function nil)

    (global-set-key (kbd "s-c") #'my/pasteboard-copy)
    (global-set-key (kbd "s-v") #'my/pasteboard-paste)
    (global-set-key (kbd "s-x") #'my/pasteboard-cut)))

(provide 'init-core)
;;; init-core.el ends here
