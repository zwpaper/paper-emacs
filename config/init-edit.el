;;; init-edit.el --- Text editing enhancements -*- lexical-binding: t; -*-

;;; Commentary:
;; Thing-edit, hungry delete, multiple-cursors, avy, whitespace,
;; aggressive-indent, pangu-spacing, flyspell, and yasnippet.

;;; Code:

;; Thing-edit (local plugin)
(when (file-directory-p (expand-file-name "plugin/thing-edit" user-emacs-directory))
  (global-unset-key (kbd "C-w"))
  (global-unset-key (kbd "M-w"))
  (use-package thing-edit
    :load-path "plugin/thing-edit"
    :ensure nil
    :bind (("C-w C-w" . thing-cut-word)
           ("M-w M-w" . thing-copy-word)
           ("C-w C-r" . thing-cut-region-or-line)
           ("M-w M-r" . thing-copy-region-or-line)
           ("C-w C-s" . thing-cut-sexp)
           ("M-w M-s" . thing-copy-sexp)
           ("C-w C-f" . thing-cut-filename)
           ("M-w M-f" . thing-copy-filename)
           ("C-w C-u" . thing-cut-url)
           ("M-w M-u" . thing-copy-url)
           ("C-w C-p" . thing-cut-parentheses)
           ("M-w M-p" . thing-copy-parentheses)
           ("C-w C-c" . thing-cut-comment)
           ("M-w M-c" . thing-copy-comment)
           ("C-w C-b" . thing-cut-whole-buffer)
           ("M-w M-b" . thing-copy-whole-buffer))))

(declare-function electric-pair-delete-pair "elec-pair")

;; Smart hungry delete
(defun moon-hungry-delete ()
  "Smart and clean delete.
If at the beginning of a line, delete all whitespace before and after point
and move point to the previous line."
  (interactive)
  (if (or (region-active-p)
          (<= (car (syntax-ppss)) 0))
      (if (member (char-before) '(?{ ?\[ ?\())
          (call-interactively #'electric-pair-delete-pair)
        (call-interactively #'backward-delete-char-untabify))
    (let* ((point (point))
           (bolt (save-excursion
                   (beginning-of-line)
                   (skip-chars-forward " \t")
                   (point)))
           (beg (save-excursion
                  (while (member (char-before) '(?\n ?\s ?\t))
                    (backward-char))
                  (point)))
           (end (save-excursion
                  (goto-char bolt)
                  (while (member (char-after) '(?\n ?\s ?\t))
                    (forward-char))
                  (point))))
      (if (<= point bolt)
          (progn
            (delete-region beg end)
            (unless (eql (char-after) ?\))
              (call-interactively #'newline))
            (when (eql (point) end)
              (delete-region beg end)
              (insert ?\s)))
        (if (member (char-before) '(?{ ?\[ ?\())
            (call-interactively #'electric-pair-delete-pair)
          (call-interactively #'backward-delete-char-untabify))))))

(global-set-key (kbd "<C-backspace>") #'moon-hungry-delete)

;; Multiple cursors
(use-package multiple-cursors
  :bind (("C-c C-l" . mc/edit-lines)
         ("C-c C-n" . mc/mark-next-like-this)
         ("C-c C-p" . mc/mark-previous-like-this)
         ("C-c C-a" . mc/mark-all-like-this)))

;; Quick jump
(use-package avy
  :bind (("C-M-[" . avy-goto-char-2)))

;; Whitespace visualization and cleanup
(use-package whitespace
  :ensure nil
  :hook (((prog-mode outline-mode conf-mode markdown-mode yaml-mode yaml-ts-mode) . whitespace-mode)
         (before-save . whitespace-cleanup))
  :config
  (setq whitespace-line-column fill-column
        whitespace-action '(auto-cleanup)
        whitespace-style '(face trailing space-before-tab empty space-after-tab)))

;; Auto re-indent
(use-package aggressive-indent
  :config
  (global-aggressive-indent-mode 1)
  (add-to-list 'aggressive-indent-excluded-modes 'go-ts-mode)
  (add-to-list 'aggressive-indent-excluded-modes 'rust-ts-mode))

;; CJK / Latin spacing
(use-package pangu-spacing
  :hook ((org-mode markdown-mode gfm-mode) . pangu-spacing-mode)
  :config
  (setq pangu-spacing-real-insert-separtor t))

;; Spell checking (enabled only when aspell is installed)
(use-package flyspell
  :ensure nil
  :if (executable-find "aspell")
  :hook ((prog-mode . flyspell-prog-mode)
         (text-mode . flyspell-mode))
  :custom
  (ispell-program-name "aspell")
  (ispell-extra-args '("--sug-mode=ultra" "--lang=en_US" "--camel-case")))

;; Snippets
(use-package yasnippet
  :config
  (define-key yas-minor-mode-map (kbd "C-o") #'yas-expand)
  (yas-global-mode 1))

(use-package yasnippet-snippets
  :after yasnippet)

(provide 'init-edit)
;;; init-edit.el ends here
