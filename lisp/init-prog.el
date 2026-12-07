;;; -*- lexical-binding: t -*-

(use-package yasnippet
  :straight t
  :commands yas-global-mode
  :hook (after-init . yas-global-mode)
  :config
  (setq yas-triggers-in-field t
        yas-verbosity 0))

(use-package web-mode
  :straight t
  :defer t
  :config
  (setq web-mode-markup-indent-offset 2
        web-mode-code-indent-offset 2
        web-mode-css-indent-offset 2))

(use-package embrace
  :straight t
  :commands embrace-commander
  :bind
  (:map global-map
        ("C-c b" . embrace-commander)))

(use-package css-mode
  :straight nil
  :defer t
  :config
  (setq css-indent-offset 2))

(use-package js
  :straight nil
  :defer t
  :config
  (setq js-indent-level 2))

(use-package smartparens
  :straight t
  :commands smartparens-global-mode
  :hook (after-init . smartparens-global-mode)
  :bind (:map smartparens-mode-map
              ("C-M-f" . sp-forward-sexp)
              ("C-M-b" . sp-backward-sexp)
              ("C-M-u" . sp-backward-up-sexp)
              ("C-M-d" . sp-down-sexp)
              ("C-M-p" . sp-backward-down-sexp)
              ("C-M-n" . sp-up-sexp)
              )
  :custom
  (sp-ignore-modes-list '(minibuffer-inactive-mode)) ; Enable in `minibuffer-mode'
  :config
  (require 'smartparens-config)
  (sp-local-pair 'org-mode "$" "$" :unless '(sp-point-after-word-p)))


(use-package treesit
  :straight nil
  :config
  ;; Emacs-31
  (setq treesit-auto-install-grammar t
        treesit-enabled-modes t)
  (add-to-list 'treesit-language-source-alist
               '((c "https://github.com/tree-sitter/tree-sitter-c")
                 (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
                 (python "https://github.com/tree-sitter/tree-sitter-python")
                 (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
                 (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
                 (rust "https://github.com/tree-sitter/tree-sitter-rust")
                 (toml            "https://github.com/tree-sitter/tree-sitter-toml")
                 (dockerfile      "https://github.com/camdencheek/tree-sitter-dockerfile")
                 (org             "https://github.com/milisims/tree-sitter-org")
                 (yaml            "https://github.com/tree-sitter-grammars/tree-sitter-yaml")
                 (markdown        "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src")
                 (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src")
                 (typst "https://github.com/uben0/tree-sitter-typst"))))

(use-package electric
  :straight nil
  :commands (electric-indent-local-mode electric-pair-mode electric-quote-mode electric-indent-mode)
  :hook (prog-mode . electric-indent-local-mode)
  :config
  ;; only enable electric in `prog-mode'
  (electric-pair-mode -1)
  (electric-quote-mode -1)
  (electric-indent-mode -1))

(use-package paren
  :straight nil
  :commands show-paren-local-mode
  :hook (prog-mode . show-paren-local-mode)
  :config
  (custom-set-faces
   '(show-paren-match ((t :inherit 'bold))))
  (setq show-paren-style 'parenthesis
        show-paren-when-point-in-periphery t
        show-paren-when-point-inside-paren t
        show-paren-context-when-offscreen 'overlay))

(use-package tex-mode
  :straight nil
  :mode "\\`\\(README\\|CHANGELOG\\|COPYING\\|LICENSE\\)\\'"
  :hook
  ((text-mode . turn-on-auto-fill)
   (prog-mode . (lambda () (setq-local sentence-end-double-space t))))
  :config
  (setq sentence-end-double-space nil
        sentence-end-without-period nil
        colon-double-space nil
        use-hard-newlines nil
        adaptive-fill-mode t))

;;;; Arch Linux and AUR package scripts
(use-package sh-script
  :straight nil
  :mode ("PKGBUILD" . sh-mode))

(use-package conf-mode
  :straight nil
  :mode ("\\`dircolors\\'" "\\.\\(service\\|timer\\)\\'"))

;;;; Emacs live documentation feedback
(use-package eldoc
  :straight nil
  :commands eldoc-mode
  :hook (prog-mode . eldoc-mode)
  :config
  (defun +eldoc-message-no-resize (format-string &rest args)
    "Display ElDoc on a single echo-area line without resizing windows."
    (let ((message-log-max nil)
          (message-truncate-lines t)
          (resize-mini-windows nil))
      (if format-string
          (message "%s" (car (split-string (apply #'format format-string args) "\n")))
        (message nil))))
  (setq eldoc-message-function #'+eldoc-message-no-resize
        eldoc-echo-area-use-multiline-p nil))

;;;; Built-in on-the-fly diagnostics
(use-package flymake
  :straight nil
  :commands flymake-mode
  :bind (:map flymake-mode-map
              ("M-g f" . consult-flymake)
              ("C-c ! n" . flymake-goto-next-error)
              ("C-c ! p" . flymake-goto-prev-error)
              ("C-c ! l" . flymake-show-buffer-diagnostics)
              ("C-c ! L" . flymake-show-project-diagnostics))
  :custom
  (flymake-fringe-indicator-position 'left-fringe)
  (flymake-show-diagnostics-at-end-of-line nil))

;; [so-long] Workaround for long one-line file
(use-package so-long
  :straight nil
  :commands global-so-long-mode
  :hook ((after-init . global-so-long-mode)
	 ((so-long-mode prog-mode fundamental-mode) . +so-long-settings))
  :config
  ;; improve long line performance
  (defun +so-long-settings ()
    (setq bidi-display-reordering nil))

  ;; Saveplace should not operate in large/long files
  (add-to-list 'so-long-variable-overrides '(save-place-alist . nil)))

(use-package markdown-mode
  :disabled                             ;; Emacs-31 built-in markdown-ts-mode
  :straight t
  :defer t
  :config
  (setq markdown-enable-html t
        markdown-italic-underscore t
        markdown-header-scaling t
        markdown-asymmetric-header t
        markdown-nested-imenu-heading-index t
        markdown-fontify-code-blocks-natively t
        markdown-enable-highlighting-syntax t)
  (add-to-list 'markdown-code-lang-modes '("rust" . rust-mode)))

(use-package markdown-ts-mode
  :straight nil
  :defer t)

(use-package csv-mode
  :straight t
  :commands (csv-align-mode))

;; Highlight TODO keywords
(use-package hl-todo
  :straight t
  :commands hl-todo-mode
  :hook (prog-mode . hl-todo-mode)
  :config
  (cl-callf append hl-todo-keyword-faces
    '(("BUG"   . "#ee5555")
      ("FIX"   . "#0fa050")
      ("PROJ"  . "#447f44")
      ("IDEA"  . "#0fa050")
      ("INFO"  . "#0e9030")
      ("TWEAK" . "#fe9030")
      ("PERF"  . "#e09030"))))

(use-package rust-mode
  :straight t
  :defer t
  :bind (:map rust-mode-map
              ("C-c C-f" . apheleia-format-buffer))
  :init
  (setq rust-mode-treesitter-derive t
        rust-format-goto-problem nil
        rust-format-on-save nil))

(use-package rustic
  :straight t
  :mode ("\\.rs\\'" . rustic-mode)
  :custom
  (rustic-lsp-client (pcase cw-emacs-lsp-client
                       ('lsp-mode 'lsp-mode)
                       ('eglot 'eglot)
                       (_ nil)))
  (rustic-format-trigger nil)
  (rustic-cargo-use-last-stored-arguments t)
  (rustic-analyzer-command '("rustup" "run" "stable" "rust-analyzer")))

(use-package yaml-mode
  :straight t)

(use-package toml-mode
  :straight t)

(use-package envrc
  :straight t
  :commands envrc-global-mode
  :hook (emacs-startup . envrc-global-mode))

(use-package python
  :straight nil
  :defer t
  :custom
  (python-indent-guess-indent-offset t)
  ;; Don't emit warning
  (python-indent-guess-indent-offset-verbose nil))

(use-package aggressive-indent
  :straight t
  :commands (aggressive-indent-mode aggressive-indent-global-mode)
  :hook
  (lisp-mode . aggressive-indent-mode))

(use-package highlight-defined
  :straight t
  :commands highlight-defined-mode
  :hook (emacs-lisp-mode . highlight-defined-mode))

(use-package hideshow
  :straight nil
  :commands hs-minor-mode
  :hook ((prog-mode conf-mode yaml-mode) . hs-minor-mode)
  :bind (:map hs-minor-mode-map
              ([C-tab] . hs-toggle-hiding))
  :config
  (defun cw/hs-display-code-line-counts (ov)
    (when (eq 'code (overlay-get ov 'hs))
      (overlay-put ov 'display
                   (let ((lines (number-to-string (count-lines (overlay-start ov) (overlay-end ov)))))
                     (concat " "
                             (propertize (concat "  .. L" lines " ") 'face '(:inherit shadow :height 0.8 :box t))
                             " "))
                   )))
  (setq hs-set-up-overlay #'cw/hs-display-code-line-counts)
  (setq hs-allow-nesting t))

(use-package eat
  :disabled
  :straight (:host codeberg :repo "akib/emacs-eat"
                   :files ("*.el" ("term" "term/*.el") "*.texi"
                           "*.ti" ("terminfo/e" "terminfo/e/*")
                           ("terminfo/65" "terminfo/65/*")
                           ("integration" "integration/*")
                           (:exclude ".dir-locals.el" "*-tests.el")))
  :commands eat)

(use-package ghostel
  :straight (:host github :repo "dakra/ghostel"
                   :files (:defaults "etc" "src" "vendor" "build.zig" "build.zig.zon" "symbols.map"))
  :commands (ghostel ghostel-compile-global-mode)
  :hook ((emacs-startup . ghostel-compile-global-mode)
         (after-init . ghostel-status-indicator-mode))
  :bind (
         :map ghostel-semi-char-mode-map
         ("C-s" . consult-line)
         ("M-o" . ace-window))
  :custom
  (ghostel-compile-global-mode-excluded-modes '(grep-mode rg-mode))
  (ghostel-module-directory
   (expand-file-name "var/ghostel/" user-emacs-directory))
  :config
  (setq ghostel-enable-file-detection nil)
  )

(use-package ghostel-tmux
  :disabled
  :straight (:host github :repo "dakra/ghostel-tmux")
  :after ghostel
  :custom
  (ghostel-tmux-prefix-key "C-t")
  :config
  (ghostel-tmux-takeover-mode 1)
  ;; C-t | to horizontal split
  (when-let* ((cmd (keymap-lookup ghostel-tmux-prefix-map "%")))
    (keymap-set ghostel-tmux-prefix-map "|"
                (lambda () (interactive)
                  (ghostel-tmux-command "split-window -h -c '#{pane_current_path}'")))
    (keymap-unset ghostel-tmux-prefix-map "%" t))
  ;; C-t - to vertical split
  (when-let* ((cmd (keymap-lookup ghostel-tmux-prefix-map "\"")))
    (keymap-set ghostel-tmux-prefix-map "-"
                (lambda () (interactive)
                  (ghostel-tmux-command "split-window -v -c '#{pane_current_path}'")))
    (keymap-unset ghostel-tmux-prefix-map "\"" t))
  (setq ghostel-tmux-tab-name-function
      (lambda (window)
        (format "%s:%s%s%s"
                (plist-get window :index)
                (plist-get window :name)
                (cond ((plist-get window :bell) "!")
                      ((plist-get window :activity) "#")
                      (t ""))
                (or (plist-get window :status) "")))))

(use-package rexel
  :straight (:host github :repo "dakra/rexel" :files (:defaults "extensions/consult-rexel/*.el"))
  :hook (after-init . consult-rexel-mode)
  :bind-keymap ("C-c C-r" . rexel-prefix-map)
  :bind (("C-x m" . consult-rexel)
         :map project-prefix-map
         ("r" . consult-rexel--project)
         :map rexel-prefix-map
         ("r" . consult-rexel)
         ("t" . consult-rexel-tab))
  :config
  (add-to-list 'project-switch-commands '(consult-rexel-project "Rexel") t)
  :custom
  ;; show a session's focused block instead of asking what to show
  (rexel-attach-display 'focused)
  ;; In a project, M-x rexel uses the project's session
  (rexel-default-session-function #'rexel-project-session-label)
  ;; TODO: add remote server, e.g. over Tailscale or ssh
  )


(use-package mermaid-mode
  :straight t
  :defer t)

(use-package zig-ts-mode
  :straight (:host codeberg :repo "meow_king/zig-ts-mode")
  :mode ("\\.\\(?:zig\\|zon\\)\\'" . zig-ts-mode)
  :init
  (add-to-list 'treesit-language-source-alist
               '(zig "https://github.com/tree-sitter-grammars/tree-sitter-zig")))

(provide 'init-prog)
