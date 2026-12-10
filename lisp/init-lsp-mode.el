;;; init-lsp-mode.el --- LSP Mode + Corfu/Orderless configuration -*- lexical-binding: t -*-

(require 'init-corfu)

(use-package lsp-mode
  :straight t
  :commands (lsp lsp-deferred)
  :init
  (setq lsp-use-plists t)

  (defun +lsp-zig-deferred ()
    "Start `lsp-mode' for Zig without semantic tokens or inlay hints."
    ;; ZLS 0.17.0 can panic in type analysis for either request.
    (setq-local lsp-semantic-tokens-enable nil
                lsp-inlay-hint-enable nil)
    (lsp-deferred))

  (defun +lsp-mode-setup-completion ()
    "Integrate `lsp-mode' CAPF with Corfu, Cape, and Orderless."
    (when lsp-completion-mode
      (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
            '(orderless))
      ;; Use `string-prefix-p' so extending the current prefix reuses the cached
      ;; completion table instead of forcing a synchronous LSP round-trip per char.
      (setq-local completion-at-point-functions
                  (cons (cape-capf-buster #'lsp-completion-at-point #'string-prefix-p)
                        (remq #'lsp-completion-at-point
                              completion-at-point-functions)))))
  ;; Like built-in `eglot-flymake-backend', this backend only reads diagnostics
  ;; already reported by the LSP server, so it is safe on untrusted buffers.
  (put 'lsp-diagnostics--flymake-backend 'flymake-always-safe t)

  (defun +lsp-mode-clear-flymake-backends ()
    "Clear major-mode Flymake backends before LSP enables `flymake-mode'."
    ;; Avoid redundant/untrusted major-mode backends (e.g. `python-flymake',
    ;; `rust-ts-flymake') running alongside LSP, matching Eglot's behavior.
    (setq-local flymake-diagnostic-functions nil))

  (with-eval-after-load 'lsp-diagnostics
    (advice-add #'lsp-diagnostics--flymake-setup :before #'+lsp-mode-clear-flymake-backends))

  (defun +lsp-mode-setup-flymake ()
    "Ensure Flymake starts its LSP backend if `flymake-mode' was already active."
    (when (and lsp-diagnostics-mode
               (bound-and-true-p flymake-mode)
               (null (bound-and-true-p lsp-diagnostics--flymake-report-fn)))
      (flymake-start)))
  (defun +lsp-signature-echo (str)
    "Show single-line signature STR in the echo area without resizing windows."
    (unless (active-minibuffer-window)
      (let ((message-log-max nil)
            (message-truncate-lines t)
            (resize-mini-windows nil))
        (if str
            (message "%s" (car (split-string str "\n")))
          (message nil)))))

  :hook (((python-mode
           python-ts-mode
           c-mode c-ts-mode
           c++-mode c++-ts-mode)
          . lsp-deferred)
         (zig-ts-mode . +lsp-zig-deferred)
         (lsp-completion-mode . +lsp-mode-setup-completion)
         (lsp-diagnostics-mode . +lsp-mode-setup-flymake)
         (lsp-mode . lsp-enable-which-key-integration))
  :bind (:map lsp-mode-map
              ("C-c C-f" . apheleia-format-buffer)
              ("C-c ! g" . +lsp-request-diagnostics))
  :custom
  (lsp-session-file (expand-file-name "var/lsp-session-v1" user-emacs-directory))
  (lsp-log-io nil)
  (lsp-idle-delay 0.500)
  (lsp-keep-workspace-alive nil)
  ;; Completion: use Corfu + Cape instead of company-mode
  (lsp-completion-provider :none)
  ;; Diagnostics: delegate to Flymake and hide LSP's duplicate modeline counter
  (lsp-diagnostics-provider :flymake)
  (lsp-modeline-diagnostics-enable nil)
  ;; Formatting: delegate to Apheleia instead of LSP
  (lsp-enable-indentation nil)
  (lsp-enable-on-type-formatting nil)
  (lsp-before-save-edits nil)
  (lsp-format-buffer-on-save nil)
  ;; UI & echo area behavior
  (lsp-modeline-code-actions-enable nil)
  (lsp-signature-auto-activate '(:on-trigger-char :on-server-request))
  (lsp-signature-render-documentation nil)
  (lsp-signature-function #'+lsp-signature-echo)
  (lsp-eldoc-enable-hover nil)
  (lsp-eldoc-render-all nil)
  (lsp-enable-symbol-highlighting nil)
  (lsp-semantic-tokens-enable t)
  (lsp-headerline-breadcrumb-enable t)
  (lsp-headerline-breadcrumb-enable-diagnostics nil)
  (lsp-lens-enable nil)                 ;; disable run/debug/references lenses
  (lsp-log-max nil)                     ;; disable log
  (lsp-inlay-hint-enable nil)
  ;; Rust Analyzer tuning
  (lsp-rust-all-features t)
  (lsp-rust-all-targets t)
  (lsp-rust-analyzer-lru-capacity 1024)
  (lsp-rust-analyzer-display-lifetime-elision-hints-enable "skip_trivial")
  (lsp-rust-analyzer-display-lifetime-elision-hints-use-parameter-names t)
  (lsp-rust-analyzer-closure-return-type-hints "always")
  (lsp-rust-analyzer-discriminants-hints "always")
  :config
  ;; Upstream `lsp-method-requirements' registers synthetic names (e.g.
  ;; "textDocument/semanticTokensRangeProvider") rather than the actual JSON-RPC
  ;; method names, causing `lsp--find-workspaces-for' to broadcast semanticTokens
  ;; requests to every workspace—which crashes add-on servers like `ruff' before
  ;; their `initialized' handshake completes.
  (dolist (method '("textDocument/semanticTokens/full"
                    "textDocument/semanticTokens/full/delta"
                    "textDocument/semanticTokens/range"))
    (setf (alist-get method lsp-method-requirements nil nil #'equal)
          '(:capability :semanticTokensProvider)))

  ;; `lsp-mode' calls `lsp-diagnostics--request-pull-diagnostics' immediately on
  ;; every keystroke in `lsp--after-change' (ignoring `lsp-idle-delay').
  ;; Debounce it onto a dedicated idle timer, or set the delay to nil for manual-only.
  (defcustom +lsp-pull-diagnostics-idle-delay nil
    "Seconds of idle time before requesting LSP pull diagnostics.
Set to nil to disable automatic pull diagnostics and run them manually
with `+lsp-request-diagnostics' (`C-c ! g')."
    :type '(choice (number :tag "Idle seconds")
                   (const :tag "Manual only" nil))
    :group 'lsp-mode)

  (defvar-local +lsp-pull-diagnostics--timer nil)
  (defvar-local +lsp-pull-diagnostics--workspaces nil)
  (defvar +lsp-pull-diagnostics--force nil)

  (defun +lsp-debounce-pull-diagnostics (orig-fn workspace)
    "Debounce `lsp-diagnostics--request-pull-diagnostics' until truly idle."
    (if +lsp-pull-diagnostics--force
        (funcall orig-fn workspace)
      (when (timerp +lsp-pull-diagnostics--timer)
        (cancel-timer +lsp-pull-diagnostics--timer)
        (setq +lsp-pull-diagnostics--timer nil))
      (when (numberp +lsp-pull-diagnostics-idle-delay)
        (cl-pushnew workspace +lsp-pull-diagnostics--workspaces :test #'eq)
        (let ((buf (current-buffer)))
          (setq +lsp-pull-diagnostics--timer
                (run-with-idle-timer
                 +lsp-pull-diagnostics-idle-delay
                 nil
                 (lambda ()
                   (when (buffer-live-p buf)
                     (with-current-buffer buf
                       (setq +lsp-pull-diagnostics--timer nil)
                       (let ((workspaces (prog1 (nreverse +lsp-pull-diagnostics--workspaces)
                                           (setq +lsp-pull-diagnostics--workspaces nil)))
                             (active (lsp-workspaces)))
                         (dolist (ws workspaces)
                           (when (memq ws active)
                             (with-lsp-workspace ws
                               (funcall orig-fn ws))))))))))))))

  (defun +lsp-request-diagnostics ()
    "Manually request LSP pull diagnostics for the current buffer."
    (interactive)
    (when (timerp +lsp-pull-diagnostics--timer)
      (cancel-timer +lsp-pull-diagnostics--timer)
      (setq +lsp-pull-diagnostics--timer nil))
    (setq +lsp-pull-diagnostics--workspaces nil)
    (let ((+lsp-pull-diagnostics--force t))
      (dolist (ws (lsp-workspaces))
        (with-lsp-workspace ws
          (lsp-diagnostics--request-pull-diagnostics ws)))))

  (advice-add #'lsp-diagnostics--request-pull-diagnostics
              :around #'+lsp-debounce-pull-diagnostics)

  ;; emacs-lsp-booster: offload JSON parsing into Elisp bytecode in a Rust sidecar.
  (defun +lsp-booster-advice-json-parse (old-fn &rest args)
    "Parse `emacs-lsp-booster' bytecode when present, otherwise call OLD-FN."
    (or
     (when (equal (following-char) ?#)
       (let ((bytecode (read (current-buffer))))
         (when (byte-code-function-p bytecode)
           (funcall bytecode))))
     (apply old-fn args)))

  (advice-add (if (progn (require 'json)
                         (fboundp 'json-parse-buffer))
                  #'json-parse-buffer
                #'json-read)
              :around #'+lsp-booster-advice-json-parse)

  (defun +lsp-booster-advice-final-command (old-fn cmd &optional test?)
    "Prepend `emacs-lsp-booster' to LSP server CMD when available."
    (let ((orig-result (funcall old-fn cmd test?)))
      (if (and (not test?)
               (not (file-remote-p default-directory))
               lsp-use-plists
               (not (functionp 'json-rpc-connection))
               (executable-find "emacs-lsp-booster"))
          (let* ((prog (car orig-result))
                 (resolved (or (executable-find prog) prog)))
            (cl-list* "emacs-lsp-booster" "--" resolved (cdr orig-result)))
        orig-result)))

  (advice-add #'lsp-resolve-final-command
              :around #'+lsp-booster-advice-final-command))

(use-package lsp-ui
  :straight t
  :commands lsp-ui-mode
  :custom
  (lsp-ui-doc-enable t)
  (lsp-ui-doc-show-with-cursor nil)
  (lsp-ui-doc-show-with-mouse t)
  (lsp-ui-sideline-enable t)
  (lsp-ui-sideline-delay 0.5)
  (lsp-ui-sideline-show-diagnostics t)
  (lsp-ui-sideline-show-hover nil)
  (lsp-ui-sideline-show-code-actions nil)
  :config
  (defun +lsp-ui-doc-border-color ()
    "Return a subtle divider/border color from the active theme."
    (or (face-foreground 'vertical-border nil t)
        (face-foreground 'shadow nil t)
        "gray50"))

  (defun +lsp-ui-doc-sync-theme ()
    "Match `lsp-ui-doc-border' to the active theme."
    (setq lsp-ui-doc-border (+lsp-ui-doc-border-color)))

  (defun +lsp-ui-doc-handle-hr-lines ()
    "Render Markdown horizontal rules as clean, theme-matched full-width lines."
    (let ((color (+lsp-ui-doc-border-color))
          next)
      (goto-char (point-min))
      (while (setq next (next-single-property-change (or next (point-min)) 'markdown-hr))
        (when (get-text-property next 'markdown-hr)
          (goto-char next)
          (let ((bolp (bolp))
                (before (char-before)))
            (delete-region (point) (save-excursion (forward-visible-line 1) (point)))
            (insert
             (concat
              (when (and bolp before (not (eq before ?\n)))
                (propertize "\n" 'face '(:height 0.4)))
              (propertize "\n" 'face (list :overline color :height 0.5 :extend t)))))
          (setq next (point))))))

  (with-eval-after-load 'lsp-ui-doc
    (+lsp-ui-doc-sync-theme)
    (add-hook 'modus-themes-after-load-theme-hook #'+lsp-ui-doc-sync-theme)
    (advice-add #'lsp-ui-doc--handle-hr-lines :override #'+lsp-ui-doc-handle-hr-lines)))

(provide 'init-lsp-mode)
;;; init-lsp-mode.el ends here
