;;; init-input.el --- Rime input method configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Emacs-rime configuration with smart English/Chinese predicates and cursor color indicator.

;;; Code:

(declare-function rime-force-enable "rime")

(use-package rime
  :custom
  (default-input-method "rime")
  (rime-user-data-dir (expand-file-name "rime/" user-emacs-directory))
  (rime-share-data-dir (expand-file-name "~/Library/Rime"))
  (rime-librime-root (expand-file-name "plugin/librime/dist" user-emacs-directory))
  (rime-show-candidate 'posframe)
  (rime-posframe-fixed-position t)
  (rime-disable-predicates
   '(rime-predicate-hydra-p
     rime-predicate-in-code-string-p
     rime-predicate-ace-window-p
     rime-predicate-after-alphabet-char-p
     rime-predicate-current-uppercase-letter-p
     rime-predicate-punctuation-after-ascii-p
     rime-predicate-punctuation-line-begin-p
     rime-predicate-prog-in-code-p))
  :bind (("M-j" . +rime-convert-string-at-point)
         :map rime-mode-map
         ("C-`" . rime-send-keybinding))
  :preface
  (defvar my/input-method-cursor-color "Orange"
    "Cursor color when Rime Chinese input is active.")

  (defvar my/default-cursor-color nil
    "Default text cursor color.")

  (defun +rime-force-enable ()
    "Activate `rime' and force Chinese input state."
    (interactive)
    (let ((input-method "rime"))
      (unless (string= current-input-method input-method)
        (activate-input-method input-method))
      (rime-force-enable)))

  (defun +rime-convert-string-at-point ()
    "Convert the ASCII string before point into Chinese via Rime."
    (interactive)
    (+rime-force-enable)
    (let* ((string (if (use-region-p)
                       (buffer-substring-no-properties (region-beginning) (region-end))
                     (buffer-substring-no-properties (line-beginning-position) (point))))
           code
           length)
      (if (string-match "\\([a-z'-]+\\|[[:punct:]]\\) *$" string)
          (progn
            (setq code (replace-regexp-in-string "^[-']" "" (match-string 0 string))
                  length (length code)
                  code (replace-regexp-in-string " +" "" code))
            (if (use-region-p)
                (delete-region (region-beginning) (region-end))
              (when (> length 0)
                (delete-char (- length))))
            (when (> length 0)
              (setq unread-command-events
                    (append (listify-key-sequence code) unread-command-events))))
        (message "`+rime-convert-string-at-point' did nothing."))))

  (defun my/change-cursor-color-on-input-method ()
    "Update cursor color depending on whether Rime Chinese input is active."
    (when (and (display-graphic-p)
               (fboundp 'rime--should-enable-p)
               (fboundp 'rime--should-inline-ascii-p))
      (set-cursor-color
       (if (and current-input-method
                (rime--should-enable-p)
                (not (rime--should-inline-ascii-p)))
           my/input-method-cursor-color
         my/default-cursor-color))))

  :config
  (when (display-graphic-p)
    (setq my/default-cursor-color (or (frame-parameter nil 'cursor-color) "white"))
    (add-hook 'post-command-hook #'my/change-cursor-color-on-input-method)))

(provide 'init-input)
;;; init-input.el ends here
