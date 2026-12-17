;;; init-window.el --- Window management and popup rules -*- lexical-binding: t; -*-

;;; Commentary:
;; Windmove, winner-mode, ace-window with hydra, and shackle popup rules.

;;; Code:

(require 'cl-lib)
(declare-function aw-window-list "ace-window")
(declare-function aw-switch-to-window "ace-window")

;; Directional window selection
(use-package windmove
  :ensure nil
  :hook (after-init . windmove-default-keybindings))

;; Restore old window configurations
(use-package winner
  :ensure nil
  :commands (winner-undo winner-redo)
  :hook (after-init . winner-mode)
  :custom
  (winner-boring-buffers '("*Completions*"
                           "*Compile-Log*"
                           "*inferior-lisp*"
                           "*Fuzzy Completions*"
                           "*Apropos*"
                           "*Help*"
                           "*cvs*"
                           "*Buffer List*"
                           "*Ibuffer*"
                           "*esh command on file*")))

;; Hydra support for window management
(use-package major-mode-hydra
  :defer t)

;; Quickly switch and manage windows
(use-package ace-window
  :preface
  (defun my/toggle-window-split ()
    "Toggle between horizontal and vertical split when 2 windows exist."
    (interactive)
    (when (= (count-windows) 2)
      (let* ((this-win-buffer (window-buffer))
             (next-win-buffer (window-buffer (next-window)))
             (this-win-edges (window-edges (selected-window)))
             (next-win-edges (window-edges (next-window)))
             (this-win-2nd (not (and (<= (car this-win-edges)
                                         (car next-win-edges))
                                     (<= (cadr this-win-edges)
                                         (cadr next-win-edges)))))
             (splitter (if (= (car this-win-edges)
                              (car (window-edges (next-window))))
                           #'split-window-horizontally
                         #'split-window-vertically)))
        (delete-other-windows)
        (let ((first-win (selected-window)))
          (funcall splitter)
          (when this-win-2nd (other-window 1))
          (set-window-buffer (selected-window) this-win-buffer)
          (set-window-buffer (next-window) next-win-buffer)
          (select-window first-win)
          (when this-win-2nd (other-window 1))))))

  (defun aw--select-window (number)
    "Select the window matching NUMBER."
    (when (numberp number)
      (let ((found nil))
        (dolist (win (aw-window-list))
          (when (and (window-live-p win)
                     (eq number (string-to-number (or (window-parameter win 'ace-window-path) ""))))
            (setq found t)
            (aw-switch-to-window win)))
        (unless found
          (message "No specified window: %d" number)))))
  :custom
  (aw-keys '(?a ?s ?d ?f ?q ?w ?e ?r))
  :custom-face
  (aw-leading-char-face ((t (:inherit font-lock-keyword-face :bold t :height 3.0))))
  (aw-mode-line-face ((t (:inherit mode-line-emphasis :bold t))))
  :bind (([remap other-window] . ace-window)
         ("C-M-o" . ace-window)
         ("C-c w" . window-management/body))
  :hook (emacs-startup . ace-window-display-mode)
  :config
  (require 'pretty-hydra)
  (add-to-list 'aw-dispatch-alist '(?w window-management/body) t)

  (defvar window-management--title
    (if (and (display-graphic-p) (fboundp 'all-the-icons-faicon))
        (concat (all-the-icons-faicon "windows" :v-adjust -0.05 :height 1) " Window Management")
      "Window Management"))

  (pretty-hydra-define window-management
    (:title window-management--title :foreign-keys warn :quit-key "q")
    ("Actions"
     (("TAB" other-window "switch")
      ("x" ace-delete-window "delete" :exit t)
      ("m" ace-delete-other-windows "maximize" :exit t)
      ("s" ace-swap-window "swap" :exit t)
      ("a" ace-select-window "select" :exit t)
      ("f" toggle-frame-fullscreen "fullscreen" :exit t))
     "Resize"
     (("h" shrink-window-horizontally "←")
      ("j" enlarge-window "↓")
      ("k" shrink-window "↑")
      ("l" enlarge-window-horizontally "→")
      ("n" balance-windows "balance"))
     "Split"
     (("b" split-window-right "horizontally")
      ("v" split-window-below "vertically")
      ("t" my/toggle-window-split "toggle"))
     "Zoom"
     (("+" text-scale-increase "in")
      ("=" text-scale-increase "in")
      ("-" text-scale-decrease "out")
      ("0" (text-scale-increase 0) "reset"))))

  ;; Select window via M-1 ... M-9
  (dotimes (n 9)
    (let ((idx (1+ n)))
      (global-set-key (kbd (format "M-%d" idx))
                      (lambda ()
                        (interactive)
                        (aw--select-window idx))))))

;; Enforce rules for popup windows
(defvar shackle--popup-window-list nil)
(defvar-local shackle--current-popup-window nil)
(put 'shackle--current-popup-window 'permanent-local t)

(use-package shackle
  :commands shackle-display-buffer
  :hook (after-init . shackle-mode)
  :bind ("C-h z" . shackle-last-popup-buffer)
  :preface
  (defun shackle-display-buffer-hack (fn buffer alist plist)
    (let ((window (funcall fn buffer alist plist)))
      (setq shackle--current-popup-window window)
      (when (plist-get plist :autoclose)
        (push (cons window buffer) shackle--popup-window-list))
      window))

  (defun shackle-close-popup-window-hack (&rest _)
    "Close current popup window via `C-g'."
    (setq shackle--popup-window-list
          (cl-loop for (window . buffer) in shackle--popup-window-list
                   if (and (window-live-p window)
                           (equal (window-buffer window) buffer))
                   collect (cons window buffer)))
    (when (and (called-interactively-p 'interactive)
               (not (region-active-p)))
      (if (one-window-p)
          (let ((window (selected-window)))
            (when (equal (buffer-local-value 'shackle--current-popup-window
                                             (window-buffer window))
                         window)
              (winner-undo)))
        (let ((window (caar shackle--popup-window-list))
              (buffer (cdar shackle--popup-window-list)))
          (when (and (window-live-p window)
                     (equal (window-buffer window) buffer))
            (delete-window window)
            (pop shackle--popup-window-list))))))

  :config
  (defun shackle-last-popup-buffer ()
    "View last popup buffer."
    (interactive)
    (ignore-errors
      (display-buffer shackle-last-buffer)))

  (advice-add #'keyboard-quit :before #'shackle-close-popup-window-hack)
  (advice-add #'shackle-display-buffer :around #'shackle-display-buffer-hack)

  (setq shackle-default-size 0.4
        shackle-default-alignment 'below
        shackle-default-rule nil
        shackle-rules
        '((("*Help*" "*Apropos*") :select t :size 0.3 :align 'below :autoclose t)
          (compilation-mode :select t :size 0.3 :align 'below :autoclose t)
          ("*Completions*" :size 0.3 :align 'below :autoclose t)
          ("*Pp Eval Output*" :size 15 :align 'below :autoclose t)
          ("*Backtrace*" :select t :size 15 :align 'below)
          (("*Warnings*" "*Messages*") :size 0.3 :align 'below :autoclose t)
          ("^\\*.*Shell Command.*\\*$" :regexp t :size 0.3 :align 'below :autoclose t)
          ("\\*[Wo]*Man.*\\*" :regexp t :select t :align 'below :autoclose t)
          ("*Calendar*" :select t :size 0.3 :align 'below)
          (("*shell*" "*eshell*" "*ielm*") :popup t :size 0.3 :align 'below)
          ("^\\*vc-.*\\*$" :regexp t :size 0.3 :align 'below :autoclose t)
          ("\\*ivy-occur .*\\*" :regexp t :select t :size 0.3 :align 'below)
          ((" *Org todo*" "*Org Dashboard*" "*Org Select*") :select t :size 0.4 :align 'below :autoclose t)
          (" *Install vterm" :size 0.35 :same t :align 'below)
          (("*Gofmt Errors*" "*Go Test*") :select t :size 0.3 :align 'below :autoclose t)
          (" *Flycheck checkers*" :select t :size 0.3 :align 'below :autoclose t)
          ((flycheck-error-list-mode flymake-diagnostics-buffer-mode)
           :select t :size 0.25 :align 'below :autoclose t)
          ((grep-mode rg-mode) :select t :size 0.4 :align 'below)
          (Buffer-menu-mode :select t :size 20 :align 'below :autoclose t)
          ((process-menu-mode cargo-process-mode) :select t :size 0.3 :align 'below :autoclose t)
          (tabulated-list-mode :size 0.4 :align 'below))))

(provide 'init-window)
;;; init-window.el ends here
