;;; early-init.el --- Early initialization -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded before `init.el' and before GUI frame creation (Emacs 27+).

;;; Code:

;; Defer garbage collection during startup for faster init.
(defvar my/default-file-name-handler-alist file-name-handler-alist)
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6
      file-name-handler-alist nil)

(add-hook 'emacs-startup-hook
          (lambda ()
            "Restore GC and file-name-handler settings after startup."
            (setq file-name-handler-alist my/default-file-name-handler-alist
                  gc-cons-threshold (* 16 1024 1024)
                  gc-cons-percentage 0.1)
            (add-function :after after-focus-change-function
                          (lambda ()
                            (unless (frame-focus-state)
                              (garbage-collect))))))

;; Native compilation settings (Emacs 29+)
(when (featurep 'native-compile)
  (setq native-comp-jit-compilation t
        native-comp-async-report-warnings-errors 'silent))

;; Prevent package.el from initializing before init.el configures archives.
(setq package-enable-at-startup nil)

;; Avoid unnecessary frame resizing when setting fonts.
(setq frame-inhibit-implied-resize t
      inhibit-startup-message t)

;; Disable UI chrome before the initial frame is created to prevent flicker.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars . nil) default-frame-alist)

(when (eq system-type 'darwin)
  (push '(ns-transparent-titlebar . t) default-frame-alist)
  (push '(ns-appearance . dark) default-frame-alist))

;;; early-init.el ends here
