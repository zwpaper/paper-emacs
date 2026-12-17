;;; init.el --- Personal Emacs configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Native Emacs Lisp entry point for zwPapEr's Emacs configuration (Emacs 29/30+).

;;; Code:

;; Keep Customize settings separate from init.el.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file 'noerror 'nomessage))

;; Package management
(require 'package)
(setq package-archives
      '(("gnu"          . "https://mirrors.tuna.tsinghua.edu.cn/elpa/gnu/")
        ("nongnu"       . "https://mirrors.tuna.tsinghua.edu.cn/elpa/nongnu/")
        ("melpa"        . "https://mirrors.tuna.tsinghua.edu.cn/elpa/melpa/")
        ("melpa-stable" . "https://mirrors.tuna.tsinghua.edu.cn/elpa/stable-melpa/")))
(package-initialize)

;; Emacs 29+ includes `use-package' as a built-in package.
(require 'use-package)
(setq use-package-always-ensure t)

;; Load paths
(add-to-list 'load-path (expand-file-name "config" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "plugin" user-emacs-directory))

;; Load configuration modules
(require 'init-core)
(require 'init-ui)
(require 'init-edit)
(require 'init-completion)
(require 'init-window)
(require 'init-git)
(require 'init-org)
(require 'init-input)
(require 'init-term)
(require 'init-languages)

(provide 'init)
;;; init.el ends here
