;;; init-term.el --- Terminal and DevOps tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Vterm and Kubernetes integration.

;;; Code:

(global-unset-key (kbd "M-m"))

(use-package vterm
  :bind (("M-m n" . vterm)
         ("M-m r" . rename-buffer)
         :map vterm-mode-map
         ("C-c C-c" . vterm-send-C-c)
         ("M-m"     . nil)))

(use-package kubernetes
  :commands (kubernetes-overview))

(provide 'init-term)
;;; init-term.el ends here
