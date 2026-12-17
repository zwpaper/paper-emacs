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

(use-package markdown-mode
  :commands (markdown-mode gfm-mode)
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'"       . gfm-mode)
         ("\\.markdown\\'" . markdown-mode))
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
