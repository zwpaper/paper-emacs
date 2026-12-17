;;; init-languages.el --- Programming languages, Tree-sitter, and Flycheck -*- lexical-binding: t; -*-

;;; Commentary:
;; Built-in Tree-sitter mode remapping, Flycheck, Go, Rust, Lua, YAML/Helm,
;; Markdown, Docker, Fish, Groovy, and Beancount.

;;; Code:

(require 'project)

;; Built-in Tree-sitter (Emacs 29+)
(when (and (fboundp 'treesit-available-p) (treesit-available-p))
  (require 'treesit)
  (global-set-key (kbd "C-M-a") #'treesit-beginning-of-defun)
  (global-set-key (kbd "C-M-e") #'treesit-end-of-defun)

  (setq major-mode-remap-alist
        '((c-mode          . c-ts-mode)
          (c++-mode        . c++-ts-mode)
          (conf-toml-mode  . toml-ts-mode)
          (csharp-mode     . csharp-ts-mode)
          (css-mode        . css-ts-mode)
          (go-mode         . go-ts-mode)
          (go-mod-mode     . go-mod-ts-mode)
          (java-mode       . java-ts-mode)
          (js-mode         . js-ts-mode)
          (javascript-mode . js-ts-mode)
          (json-mode       . json-ts-mode)
          (js-json-mode    . json-ts-mode)
          (python-mode     . python-ts-mode)
          (ruby-mode       . ruby-ts-mode)
          (rust-mode       . rust-ts-mode)
          (sh-mode         . bash-ts-mode)
          (yaml-mode       . yaml-ts-mode)))

  ;; Built-in TypeScript / TSX Tree-sitter modes
  (add-to-list 'auto-mode-alist '("\\.ts\\'"  . typescript-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))

  (defun show-current-function-name ()
    "Display the enclosing Tree-sitter function signature in the echo area."
    (interactive)
    (let ((node (treesit-node-at (point)))
          branch
          function-node
          function-name-node
          args-node
          return-type-node)
      (while node
        (push (treesit-node-type node) branch)
        (if (member (treesit-node-type node)
                    '("function" "function_declaration" "defun" "method" "method_declaration"))
            (setq function-node node
                  node nil)
          (setq node (treesit-node-parent node))))
      (when function-node
        (setq function-name-node (treesit-node-child-by-field-name function-node "name")
              args-node          (treesit-node-child-by-field-name function-node "parameters")
              return-type-node   (treesit-node-child-by-field-name function-node "return_type")))
      (if function-name-node
          (message "Function: %s(%s) -> %s"
                   (treesit-node-text function-name-node)
                   (if args-node (treesit-node-text args-node) "")
                   (if return-type-node (treesit-node-text return-type-node) ""))
        (message "Tree branch: %s" (mapconcat #'identity (nreverse branch) " -> ")))))

  (global-set-key (kbd "M-n f") #'show-current-function-name))

;; Syntax checking (Flycheck)
(use-package flycheck
  :hook (after-init . global-flycheck-mode)
  :custom
  (flycheck-indication-mode 'right-fringe)
  (flycheck-emacs-lisp-load-path 'inherit)
  (flycheck-check-syntax-automatically '(save mode-enabled))
  :config
  (setq-default flycheck-disabled-checkers '(emacs-lisp-checkdoc)))

(use-package flycheck-golangci-lint
  :after flycheck
  :hook ((go-mode go-ts-mode) . flycheck-golangci-lint-setup))

(use-package flycheck-posframe
  :if (display-graphic-p)
  :after flycheck
  :hook (flycheck-mode . flycheck-posframe-mode)
  :config
  (flycheck-posframe-configure-pretty-defaults))

(use-package flycheck-popup-tip
  :if (not (display-graphic-p))
  :after flycheck
  :hook (flycheck-mode . flycheck-popup-tip-mode))

;; Go (Tree-sitter)
(defun my/project-root-or-default ()
  "Return the current project root directory, or `default-directory'."
  (if-let* ((proj (project-current)))
      (project-root proj)
    default-directory))

(use-package go-ts-mode
  :ensure nil
  :mode "\\.go\\'"
  :init
  (let ((gobrew-bin (expand-file-name "~/.gobrew/current/bin")))
    (when (file-directory-p gobrew-bin)
      (add-to-list 'exec-path gobrew-bin)))
  :custom
  (go-ts-mode-indent-offset 4)
  :bind (:map go-ts-mode-map
              ("C-c C-r" . my/project-compile)
              ("C-c C-i" . my/project-image)
              ("C-c C-p" . my/project-image-push))
  :config
  (with-eval-after-load 'exec-path-from-shell
    (exec-path-from-shell-copy-envs '("GOPATH" "GO111MODULE" "GOPROXY")))

  (setq compilation-read-command nil)

  (defvar my/go-tools
    '("golang.org/x/tools/gopls@latest"
      "golang.org/x/tools/cmd/goimports@latest"
      "github.com/josharian/impl@latest"
      "github.com/fatih/gomodifytags@latest"
      "github.com/davidrjenni/reftools/cmd/fillstruct@latest"
      "github.com/golangci/golangci-lint/cmd/golangci-lint@latest")
    "Go CLI tools installed via `go install'.")

  (defun go-update-tools ()
    "Install or update Go CLI tools via `go install'."
    (interactive)
    (unless (executable-find "go")
      (user-error "Unable to find `go' in `exec-path'"))
    (message "Installing Go tools...")
    (dolist (pkg my/go-tools)
      (let ((pkg pkg))
        (set-process-sentinel
         (start-process "go-tools" "*Go Tools*" "go" "install" "-v" pkg)
         (lambda (proc _)
           (let ((status (process-exit-status proc)))
             (if (= 0 status)
                 (message "Installed %s" pkg)
               (message "Failed to install %s (exit %d)" pkg status))))))))

  (defun my/project-compile ()
    "Run `make build' in the current project root."
    (interactive)
    (let ((default-directory (my/project-root-or-default)))
      (compile "make build")))

  (defun my/project-image ()
    "Run `make image' in the current project root."
    (interactive)
    (let ((default-directory (my/project-root-or-default))
          (compilation-scroll-output t))
      (compile "make image")))

  (defun my/project-image-push ()
    "Run `make push' in the current project root."
    (interactive)
    (let ((default-directory (my/project-root-or-default)))
      (compile "make push"))))

(use-package go-fill-struct
  :commands go-fill-struct)

(use-package go-impl
  :commands go-impl)

(use-package go-tag
  :after go-ts-mode
  :bind (:map go-ts-mode-map
              ("C-c t" . go-tag-add)
              ("C-c T" . go-tag-remove))
  :custom
  (go-tag-args '("-transform" "camelcase")))

;; Other languages
(use-package rust-mode
  :mode "\\.rs\\'")

(use-package lua-mode
  :mode "\\.lua\\'")

(use-package yaml-mode
  :mode "\\.ya?ml\\'")

(define-derived-mode helm-mode yaml-mode "helm"
  "Major mode for editing Kubernetes Helm templates.")

;; Inline Mermaid diagram rendering in Markdown buffers
(defvar my/mermaid-cache-dir
  (expand-file-name "mermaid-cache" temporary-file-directory)
  "Directory used to cache rendered Mermaid PNG diagrams.")

(defvar my/mermaid-theme "dark"
  "Mermaid CLI theme (`dark', `default', `forest', or `neutral').")

(defun my/mermaid--find-mmdc ()
  "Locate the `mmdc' executable."
  (or (executable-find "mmdc")
      (let ((volta-mmdc (expand-file-name "~/.volta/bin/mmdc")))
        (when (file-executable-p volta-mmdc) volta-mmdc))))

(defun my/mermaid--chrome-path ()
  "Return the system Chrome executable path on macOS if available."
  (seq-find #'file-executable-p
            '("/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
              "/Applications/Chromium.app/Contents/MacOS/Chromium"
              "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge")))

(defun my/mermaid--block-at-point ()
  "Return plist (:start :end :code) for the fenced ```mermaid block at point."
  (save-excursion
    (let ((orig (point))
          (open-re "^[ \t]*```[ \t]*mermaid\\b.*$")
          (close-re "^[ \t]*```[ \t]*$"))
      (end-of-line)
      (when (re-search-backward open-re nil t)
        (let ((code-start (1+ (line-end-position))))
          (forward-line 1)
          (when (re-search-forward close-re nil t)
            (let ((code-end (line-beginning-position))
                  (block-end (line-end-position)))
              (when (and (<= code-start orig) (<= orig block-end))
                (list :start code-start
                      :end block-end
                      :code (buffer-substring-no-properties code-start code-end))))))))))

(defun my/mermaid--clear-overlay-at (pos)
  "Remove any Mermaid preview overlay at POS."
  (dolist (ov (overlays-in (max (point-min) (1- pos))
                           (min (point-max) (1+ pos))))
    (when (overlay-get ov 'my/mermaid-overlay)
      (delete-overlay ov))))

(defun my/mermaid--show-inline (buffer pos png-file)
  "Attach an inline PNG-FILE overlay at POS in BUFFER."
  (when (and (buffer-live-p buffer) (file-exists-p png-file))
    (with-current-buffer buffer
      (my/mermaid--clear-overlay-at pos)
      (let* ((max-w (if (display-graphic-p)
                        (max 300 (min 900 (- (window-body-width nil t) 40)))
                      800))
             (img (create-image png-file 'png nil :max-width max-w))
             (ov (make-overlay pos pos)))
        (overlay-put ov 'my/mermaid-overlay t)
        (overlay-put ov 'evaporate t)
        (overlay-put ov 'after-string
                     (concat "\n" (propertize " " 'display img) "\n"))))))

(defun my/mermaid--render-code (code callback)
  "Render Mermaid CODE to a cached PNG and invoke CALLBACK with its path."
  (let ((mmdc (my/mermaid--find-mmdc)))
    (unless mmdc
      (user-error "Cannot find `mmdc' (install via `npm install -g @mermaid-js/mermaid-cli')"))
    (unless (file-directory-p my/mermaid-cache-dir)
      (make-directory my/mermaid-cache-dir t))
    (let* ((hash (secure-hash 'sha1 (concat my/mermaid-theme "\n" code)))
           (mmd-file (expand-file-name (concat hash ".mmd") my/mermaid-cache-dir))
           (png-file (expand-file-name (concat hash ".png") my/mermaid-cache-dir)))
      (if (file-exists-p png-file)
          (funcall callback png-file)
        (with-temp-file mmd-file
          (insert code))
        (let* ((chrome (my/mermaid--chrome-path))
               (process-environment
                (if chrome
                    (cons (concat "PUPPETEER_EXECUTABLE_PATH=" chrome)
                          process-environment)
                  process-environment)))
          (message "Rendering Mermaid diagram...")
          (make-process
           :name "mmdc-render"
           :buffer " *mmdc-render*"
           :command (list mmdc
                          "-i" mmd-file
                          "-o" png-file
                          "-t" my/mermaid-theme
                          "-b" "transparent"
                          "-s" "2")
           :sentinel
           (lambda (proc _event)
             (when (eq (process-status proc) 'exit)
               (if (and (= (process-exit-status proc) 0)
                        (file-exists-p png-file))
                   (progn
                     (funcall callback png-file)
                     (message "Mermaid diagram rendered."))
                 (message "Mermaid render failed (see buffer ` *mmdc-render*')"))))))
        nil))))

(defun my/markdown-mermaid-render-at-point ()
  "Render the fenced ```mermaid block at point inline below the block."
  (interactive)
  (let ((block (my/mermaid--block-at-point)))
    (unless block
      (user-error "Point is not inside a ```mermaid code block"))
    (let ((buf (current-buffer))
          (pos (copy-marker (plist-get block :end))))
      (my/mermaid--render-code
       (plist-get block :code)
       (lambda (png-file)
         (my/mermaid--show-inline buf (marker-position pos) png-file)
         (set-marker pos nil))))))

(defun my/markdown-mermaid-render-buffer (&optional silent)
  "Render all fenced ```mermaid blocks in the current Markdown buffer inline.
When SILENT is non-nil, suppress echo-area messages when no blocks are found."
  (interactive)
  (when (and (display-graphic-p) (my/mermaid--find-mmdc))
    (let ((buf (current-buffer))
          (count 0))
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*```[ \t]*mermaid\\b.*$" nil t)
          (let ((code-start (1+ (line-end-position))))
            (when (re-search-forward "^[ \t]*```[ \t]*$" nil t)
              (let ((code (buffer-substring-no-properties code-start (line-beginning-position)))
                    (pos (copy-marker (line-end-position))))
                (setq count (1+ count))
                (my/mermaid--render-code
                 code
                 (lambda (png-file)
                   (my/mermaid--show-inline buf (marker-position pos) png-file)
                   (set-marker pos nil))))))))
      (cond
       ((> count 0)
        (unless silent
          (message "Rendering %d Mermaid diagram(s)..." count)))
       ((not silent)
        (message "No ```mermaid blocks found in buffer."))))))

(defun my/markdown-mermaid-auto-setup ()
  "Auto-render Mermaid diagrams on open and refresh on save in GUI Emacs."
  (when (display-graphic-p)
    (my/markdown-mermaid-render-buffer t)
    (add-hook 'after-save-hook
              (lambda () (my/markdown-mermaid-render-buffer t))
              nil t)))

(defun my/markdown-mermaid-clear ()
  "Remove all inline Mermaid diagram overlays in the current buffer."
  (interactive)
  (remove-overlays (point-min) (point-max) 'my/mermaid-overlay t)
  (message "Cleared Mermaid previews."))

(defun my/markdown-mermaid-open-at-point ()
  "Render the ```mermaid block at point and open it in another window."
  (interactive)
  (let ((block (my/mermaid--block-at-point)))
    (unless block
      (user-error "Point is not inside a ```mermaid code block"))
    (my/mermaid--render-code
     (plist-get block :code)
     (lambda (png-file)
       (find-file-other-window png-file)))))

(use-package markdown-mode
  :commands (markdown-mode gfm-mode)
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'"       . gfm-mode)
         ("\\.markdown\\'" . markdown-mode))
  :hook (markdown-mode . my/markdown-mermaid-auto-setup)
  :bind (:map markdown-mode-map
              ("C-c m p" . my/markdown-mermaid-render-at-point)
              ("C-c m a" . my/markdown-mermaid-render-buffer)
              ("C-c m c" . my/markdown-mermaid-clear)
              ("C-c m o" . my/markdown-mermaid-open-at-point))
  :config
  (when-let* ((pandoc (executable-find "pandoc")))
    (setq markdown-command pandoc)))

(use-package markdown-toc
  :commands (markdown-toc-generate-toc markdown-toc-refresh-toc))

(use-package docker
  :commands docker)

(use-package dockerfile-mode
  :mode "Dockerfile\\'")

(use-package fish-mode
  :mode "\\.fish\\'")

(use-package groovy-mode
  :mode "\\.groovy\\'")

;; Local Beancount mode
(use-package beancount
  :if (file-directory-p (expand-file-name "plugin/beancount-mode" user-emacs-directory))
  :load-path "plugin/beancount-mode"
  :ensure nil
  :mode ("\\.bean\\'" . beancount-mode))

(provide 'init-languages)
;;; init-languages.el ends here
