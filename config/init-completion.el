;;; init-completion.el --- Minibuffer completion (Ivy/Counsel/Swiper) -*- lexical-binding: t; -*-

;;; Commentary:
;; Consolidated Ivy, Swiper, Counsel, and Ivy-Rich configuration.

;;; Code:

(use-package ivy
  :init
  (ivy-mode 1)
  :custom
  (ivy-use-selectable-prompt t)
  (ivy-use-virtual-buffers t)
  (enable-recursive-minibuffers t)
  :bind (("C-c C-r" . ivy-resume)))

(use-package swiper
  :after ivy
  :bind (("C-s" . swiper)))

(use-package counsel
  :after ivy
  :bind (("M-y"     . counsel-yank-pop)
         ("M-x"     . counsel-M-x)
         ("C-c g"   . counsel-git)
         ("C-c j"   . counsel-git-grep)
         ("C-c k"   . counsel-rg)
         ("C-x C-f" . counsel-find-file)
         ("C-x r m" . counsel-bookmark)
         :map minibuffer-local-map
         ("C-r" . counsel-minibuffer-history)))

(use-package ivy-rich
  :after ivy
  :init (ivy-rich-mode 1)
  :config
  (defun my/ivy-rich-switch-buffer-directory (orig-fun &rest args)
    (cl-letf (((symbol-function 'directory-file-name) #'file-name-directory))
      (apply orig-fun args)))
  (advice-add 'ivy-rich--switch-buffer-directory
              :around #'my/ivy-rich-switch-buffer-directory))

(use-package all-the-icons-ivy-rich
  :if (display-graphic-p)
  :after (ivy-rich all-the-icons)
  :custom
  (all-the-icons-ivy-rich-icon-size 0.8)
  :init (all-the-icons-ivy-rich-mode 1))

(provide 'init-completion)
;;; init-completion.el ends here
