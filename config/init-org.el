;;; init-org.el --- Org-mode, GTD, capture, journal, and Deft -*- lexical-binding: t; -*-

;;; Commentary:
;; Org-mode configuration, GTD workflow, capture templates, journal helpers,
;; exporters (GFM, Hugo), and Deft.

;;; Code:

(declare-function org-get-todo-state "org")
(declare-function org-goto-sibling "org")
(declare-function org-todo "org")
(declare-function org-display-inline-images "org")
(declare-function org-redisplay-inline-images "org")
(declare-function org-end-of-subtree "org")
(declare-function org-capture-put "org-capture")
(declare-function org-capture-get "org-capture")
(declare-function org-capture-put-target-region-and-position "org-capture")

(defconst my/org-path (expand-file-name "~/OneDrive/org-mode")
  "Root directory for Org files.")

(defun my/org-path-concat (&rest parts)
  "Join PARTS relative to `my/org-path'."
  (apply #'file-name-concat my/org-path parts))

(defun draft-buffer ()
  "Open personal draft Org buffer at the end of file."
  (interactive)
  (find-file (my/org-path-concat "personal.draft.org"))
  (goto-char (point-max)))

(defun zjournal-filename ()
  "Return the path to the current month's journal file."
  (my/org-path-concat "journal" (format-time-string "%Y-%m.org")))

(defun zjournal-open ()
  "Open the current month's journal file."
  (interactive)
  (find-file (zjournal-filename)))

(defun zjournal-template ()
  "Open the Org journal yasnippet template."
  (interactive)
  (find-file (expand-file-name "snippets/org-mode/journal" user-emacs-directory)))

(global-set-key (kbd "C-x j o") #'zjournal-open)
(global-set-key (kbd "C-x j t") #'zjournal-template)

(use-package org
  :ensure nil
  :defer t
  :bind (("C-c l" . org-store-link)
         ("C-c a" . org-agenda)
         :map org-mode-map
         ("C-M-f"        . org-do-demote)
         ("C-M-b"        . org-do-promote)
         ("C-M-p"        . org-move-subtree-up)
         ("C-M-n"        . org-move-subtree-down)
         ("C-M-<return>" . org-insert-todo-subheading)
         ("C-c i"        . org-insert-image))
  :hook ((org-mode . (lambda ()
                       (org-display-inline-images t)
                       (add-hook 'before-save-hook #'org-redisplay-inline-images nil 'local)))
         (org-after-todo-statistics . my/org-summary-todo))
  :preface
  (defun my/org-current-is-todo ()
    (string= "TODO" (org-get-todo-state)))

  (defun my/org-agenda-skip-all-siblings-but-first ()
    "Skip all but the first non-done entry."
    (let (should-skip-entry)
      (unless (my/org-current-is-todo)
        (setq should-skip-entry t))
      (save-excursion
        (while (and (not should-skip-entry) (org-goto-sibling t))
          (when (my/org-current-is-todo)
            (setq should-skip-entry t))))
      (when should-skip-entry
        (or (outline-next-heading)
            (goto-char (point-max))))))

  (defun my/org-summary-todo (_n-done n-not-done)
    "Switch entry to DONE when all subentries are done, to TODO otherwise."
    (let ((org-log-done nil))
      (org-todo (if (= n-not-done 0) "DONE" "TODO"))))

  :config
  (setq org-src-fontify-natively t
        org-image-actual-width '(600)
        org-default-notes-file (my/org-path-concat "inbox.org")
        org-refile-targets '((org-agenda-files :maxlevel . 5))
        org-log-done 'time
        org-log-into-drawer t
        org-log-state-notes-insert-after-drawers nil
        org-todo-keywords '((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d)")
                            (sequence "WAITING(w@/!)" "HOLD(h@/!)" "|" "CANCELLED(c@/!)")
                            (sequence "PROJECT" "TARGET" "MAYBE" "|"))
        org-todo-keyword-faces
        '(("NEXT"    . (:foreground "red" :weight bold))
          ("PROJECT" . (:foreground "green" :weight bold))
          ("TARGET"  . (:foreground "purple" :weight bold))
          ("MAYBE"   . (:foreground "gray"))
          ("HOLD"    . (:foreground "gray"))
          ("WAITING" . "magenta"))
        org-tag-alist '(("#errand"   . ?e)
                        ("#office"   . ?o)
                        ("#home"     . ?h)
                        ("#computer" . ?c)
                        (:newline)
                        ("HOLD"      . ?H)))

  (defun org-insert-image ()
    "Insert a PNG image from the macOS clipboard using `pngpaste'."
    (interactive)
    (unless (executable-find "pngpaste")
      (user-error "Cannot find `pngpaste' in PATH (install via `brew install pngpaste')"))
    (let* ((dir (expand-file-name "images" default-directory))
           (image-file (expand-file-name
                        (concat (buffer-name) (format-time-string "_%Y%m%d_%H%M%S.png"))
                        dir)))
      (unless (file-exists-p dir)
        (make-directory dir t))
      (shell-command (format "pngpaste %s" (shell-quote-argument image-file)))
      (org-insert-link nil (concat "file:" image-file) "")
      (message "Saved image to %s" image-file))
    (org-display-inline-images))

  (setq org-agenda-custom-commands
        '(("o" "At the office" tags-todo "#office"
           ((org-agenda-overriding-header "#office")
            (org-agenda-skip-function #'my/org-agenda-skip-all-siblings-but-first)))
          ("j" "Job, work tasks" tags-todo "+CATEGORY=\"Work\"+todo=\"TODO\""
           ((org-agenda-overriding-header "Work")
            (org-agenda-skip-function #'my/org-agenda-skip-all-siblings-but-first)))
          ("h" "At the home" tags-todo "#home"
           ((org-agenda-overriding-header "Home")))
          ("p" "Priority" tags-todo "+PRIORITY=\"A\"")
          ("w" "Waiting" todo "WAITING")
          ("n" "Next" todo "NEXT")
          ("r" . "Review")
          ("ry" "Closed Yesterday"
           tags (concat "+TODO=\"DONE\"+CLOSED>=\""
                        (format-time-string "[%Y-%m-%d]"
                                            (time-subtract (current-time) (days-to-time 1)))
                        "\""))
          ("rw" "Get Current: Review Previous Week"
           ((agenda "" ((org-agenda-start-day
                         (concat "-" (number-to-string (+ 13 (nth 6 (decode-time)))) "d"))
                        (org-agenda-span (+ 14 (nth 6 (decode-time))))
                        (org-agenda-repeating-timestamp-show-all t)
                        (org-agenda-entry-types '(:deadline :timestamp :sexp))
                        (org-agenda-show-log t)
                        (org-agenda-prefix-format "%-12t% s")))))))

  (org-babel-do-load-languages 'org-babel-load-languages
                               '((shell . t))))

(use-package org-protocol
  :ensure nil
  :after org)

(use-package org-capture
  :ensure nil
  :bind ("C-c c" . org-capture)
  :config
  (defun org-capture-template-goto-link ()
    (org-capture-put :target (list 'file+headline
                                   (nth 1 (org-capture-get :target))
                                   (org-capture-get :annotation)))
    (org-capture-put-target-region-and-position)
    (widen)
    (let ((hd (nth 2 (org-capture-get :target))))
      (goto-char (point-min))
      (if (re-search-forward
           (format org-complex-heading-regexp-format (regexp-quote hd)) nil t)
          (org-end-of-subtree)
        (goto-char (point-max))
        (or (bolp) (insert "\n"))
        (insert "* " hd "\n"))))

  (setq org-capture-templates
        '(("b" "Book Reading Task" entry
           (file+headline (lambda () (my/org-path-concat "tasks" "readList.org")) "inbox")
           "* TODO %^{Book Name}\n%u\n%a\n" :clock-in t :clock-resume t)
          ("w" "Work Task" entry
           (file+headline (lambda () (my/org-path-concat "tasks" "inbox.org")) "Work")
           "* TODO %^{Task Name}\n%u\n%a\n" :clock-in t :clock-resume t)
          ("t" "Personal Task" entry
           (file+headline (lambda () (my/org-path-concat "tasks" "inbox.org")) "Personal")
           "* TODO %^{Task Name}\n%u\n%a\n" :clock-in t :clock-resume t)
          ("n" "Notes" entry
           (file+headline (lambda () (my/org-path-concat "tasks" "inbox.org")) "Notes")
           "* %^{heading} %t %^g\n  %?\n")
          ("j" "Journal Note" entry
           (file+olp+datetree (lambda () (zjournal-filename)))
           "* %T %?\n  %i\n  From: %a" :empty-lines 1 :prepend t)
          ("l" "Notes with link" plain
           (file+function (lambda () (my/org-path-concat "notes" "inbox.org"))
                          org-capture-template-goto-link)
           "  %U - %?\n\n  %:initial" :empty-lines 1))))

(use-package ox-gfm
  :after ox)

(use-package ox-hugo
  :after ox)

(use-package org-bullets
  :hook (org-mode . org-bullets-mode)
  :custom
  (org-bullets-bullet-list '("Ⅰ" "Ⅱ" "Ⅲ" "Ⅳ" "Ⅴ" "Ⅵ" "Ⅶ" "Ⅷ" "Ⅸ" "Ⅹ")))

(use-package deft
  :bind ("M-s M-o" . deft)
  :custom
  (deft-extensions '("md" "markdown" "tex" "org"))
  (deft-recursive t)
  (deft-use-filename-as-title t))

(provide 'init-org)
;;; init-org.el ends here
