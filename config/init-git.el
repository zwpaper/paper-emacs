;;; init-git.el --- Git and Magit configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Magit and optional delta syntax highlighting.

;;; Code:

(use-package magit
  :bind ("C-x g" . magit-status))

(use-package magit-delta
  :if (executable-find "delta")
  :after magit
  :hook (magit-mode . magit-delta-mode)
  :config
  (setq magit-delta-default-dark-theme "OneHalfDark"
        magit-delta-delta-args
        '("--max-line-distance" "0.6"
          "--color-only"
          "--minus-style" "normal red"
          "--plus-style" "normal green")))

(provide 'init-git)
;;; init-git.el ends here
