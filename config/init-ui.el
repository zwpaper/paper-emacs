;;; init-ui.el --- UI, theme, fonts, and visual enhancements -*- lexical-binding: t; -*-

;;; Commentary:
;; Theme, modeline, fonts, icons, dashboard, ibuffer, and visual feedback.

;;; Code:

;; Basic UI settings
(blink-cursor-mode -1)
(global-display-line-numbers-mode 1)
(global-display-fill-column-indicator-mode 1)
(setopt display-fill-column-indicator-column 80)
(setq inhibit-compacting-font-caches t)

;; Fonts (macOS GUI)
(when (and (eq system-type 'darwin) (display-graphic-p))
  ;; 如果配置好，这24个汉字与下面个48英文字母应该等长
  ;; here are 24 chinese and 48 english chars, ended.
  (when (find-font (font-spec :family "Hack Nerd Font"))
    (set-face-attribute 'default nil
                        :family "Hack Nerd Font"
                        :height 140
                        :weight 'normal
                        :width 'normal))
  (when (find-font (font-spec :family "PingFang SC"))
    (set-fontset-font t 'han (font-spec :family "PingFang SC" :size 16))
    (set-fontset-font t 'cjk-misc (font-spec :family "PingFang SC" :size 16))))

;; Icons
(use-package nerd-icons)
(use-package all-the-icons)

;; Modeline
(use-package doom-modeline
  :init (doom-modeline-mode 1))

;; Theme
(use-package doom-themes
  :config
  (setq doom-themes-enable-bold t
        doom-themes-enable-italic t)
  (load-theme 'doom-nord t)

  ;; Ensure theme loads properly on newly created frames (daemon/terminal)
  (add-hook 'after-make-frame-functions
            (lambda (frame)
              (with-selected-frame frame
                (load-theme 'doom-nord t))))

  (doom-themes-visual-bell-config)
  (doom-themes-org-config))

;; Startup dashboard
(use-package dashboard
  :if (display-graphic-p)
  :config
  (setq dashboard-banner-logo-title "Welcome to Black Magic"
        dashboard-startup-banner (expand-file-name "config/ironman.png" user-emacs-directory)
        dashboard-items '((recents   . 10)
                          (bookmarks . 10)))
  (dashboard-setup-startup-hook))

;; IBuffer
(use-package ibuffer
  :ensure nil
  :bind ("C-x C-b" . ibuffer))

(use-package all-the-icons-ibuffer
  :if (display-graphic-p)
  :hook (ibuffer-mode . all-the-icons-ibuffer-mode))

(use-package ibuffer-projectile
  :hook (ibuffer . (lambda ()
                     (ibuffer-projectile-set-filter-groups)
                     (unless (eq ibuffer-sorting-mode 'alphabetic)
                       (ibuffer-do-sort-by-alphabetic)))))

;; Visual extras
(use-package nyan-mode
  :if (display-graphic-p)
  :hook (after-init . nyan-mode))

(use-package emojify
  :if (display-graphic-p)
  :hook (org-mode . emojify-mode))

;; Pulse current line on jumps and window switches
(use-package pulse
  :ensure nil
  :preface
  (defun my/pulse-momentary-line (&rest _)
    "Pulse the current line."
    (pulse-momentary-highlight-one-line (point) 'next-error))

  (defun my/pulse-momentary (&rest _)
    "Pulse the current line or xref target."
    (if (fboundp 'xref-pulse-momentarily)
        (xref-pulse-momentarily)
      (my/pulse-momentary-line)))

  (defun my/recenter-and-pulse (&rest _)
    "Recenter and pulse the current line."
    (recenter)
    (my/pulse-momentary))

  (defun my/recenter-and-pulse-line (&rest _)
    "Recenter and pulse the current line."
    (recenter)
    (my/pulse-momentary-line))

  :hook (((dumb-jump-after-jump
           imenu-after-jump) . my/recenter-and-pulse)
         ((bookmark-after-jump
           magit-diff-visit-file
           next-error) . my/recenter-and-pulse-line))
  :init
  (dolist (cmd '(recenter-top-bottom
                 other-window ace-window windmove-do-window-select
                 pager-page-down pager-page-up
                 symbol-overlay-basic-jump))
    (advice-add cmd :after #'my/pulse-momentary-line))
  (dolist (cmd '(pop-to-mark-command
                 pop-global-mark
                 goto-last-change))
    (advice-add cmd :after #'my/recenter-and-pulse)))

;; Parentheses, blocks, and indentation guides
(use-package highlight-parentheses
  :hook (prog-mode . highlight-parentheses-mode))

(use-package highlight-blocks
  :commands highlight-blocks-mode
  :config
  (defvar highlight-blocks--rainbow-colors
    '("#064b57" "#FFCACA" "#FFFFBA" "#CACAFF" "#CAFFCA" "#FFBAFF"))
  (setq highlight-blocks-max-face-count (length highlight-blocks--rainbow-colors))

  (dotimes (i (length highlight-blocks--rainbow-colors))
    (face-spec-set
     (intern (format "highlight-blocks-depth-%d-face" (1+ i)))
     `((((class color) (background dark))  :background ,(nth i highlight-blocks--rainbow-colors))
       (((class color) (background light)) :background ,(nth i highlight-blocks--rainbow-colors)))
     'face-defface-spec))

  (defun highlight-blocks--get-bounds ()
    "Return only the innermost enclosing block bounds."
    (let ((result '())
          (parse-sexp-ignore-comments t))
      (condition-case nil
          (let* ((parse-state (syntax-ppss))
                 (starting-pos (if (or (nth 3 parse-state)
                                       (nth 4 parse-state))
                                   (nth 8 parse-state)
                                 (point)))
                 (begins (nreverse (nth 9 parse-state)))
                 (end starting-pos)
                 (i 0))
            (while (or (eq highlight-blocks-max-innermost-block-count t)
                       (< i highlight-blocks-max-innermost-block-count))
              (setq end (scan-lists end 1 1))
              (push (cons (pop begins) end) result)
              (setq i (1+ i))))
        (scan-error))
      (last result))))

(use-package indent-guide
  :hook ((prog-mode yaml-mode yaml-ts-mode) . indent-guide-mode)
  :config
  (set-face-foreground 'indent-guide-face "dimgray")
  (setq indent-guide-delay 0.2))

(provide 'init-ui)
;;; init-ui.el ends here
