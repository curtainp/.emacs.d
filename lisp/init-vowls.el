;;; init-vowls.el --- Vowls LSP client configuration -*- lexical-binding: t -*-

(require 'init-corfu)

(use-package vow
  :straight (:type git :host github :repo "conao3/vow.el")
  :defer t)

(use-package vowls
  :straight (:type git :host github :repo "conao3/vowls.el")
  :commands (vowls-ensure vowls-mode)
  :init
  (defun +vowls-zig-ensure ()
    "Start Vowls for Zig without semantic tokens or inlay hints."
    ;; ZLS 0.17.0 can panic in type analysis for either request.
    (setq-local vowls-semantic-tokens nil
                vowls-inlay-hints nil)
    (vowls-ensure))

  (defun +vowls-clear-flymake-backends ()
    "Clear major-mode Flymake backends before Vowls attaches its own."
    ;; Avoid redundant/untrusted major-mode backends (e.g. `python-flymake')
    ;; running alongside Vowls, matching Eglot's behavior.
    (unless (bound-and-true-p vowls--flymake-backends)
      (setq-local flymake-diagnostic-functions nil)))

  (with-eval-after-load 'vowls-diagnostics
    (advice-add #'vowls--diagnostics-setup :before #'+vowls-clear-flymake-backends))

  (defun +vowls-completion-table-advice (orig-fn session)
    "Fix `test-completion' when candidate label differs from `filterText'.
`corfu-complete' calls `test-completion' (action `lambda') on the inserted
candidate label before calling `corfu--done' and `:exit-function'.  Upstream
`vowls--completion-table' filters candidates by matching the label against each
candidate's `filterText', which returns nil for function labels containing
parameter signatures (e.g. \"printf(const char *fmt, ...)\").  That leaves
Corfu open and prevents `vowls--completion-exit' (and `yas-expand-snippet')
from running."
    (let ((table (funcall orig-fn session)))
      (lambda (string pred action)
        (if (eq action 'lambda)
            (cl-some (lambda (entry)
                       (test-completion string (vowls--answer-candidates (cdr entry)) pred))
                     (vowls--session-answers session))
          (funcall table string pred action)))))

  (with-eval-after-load 'vowls-completion
    (advice-add #'vowls--completion-table :around #'+vowls-completion-table-advice))
  :hook (((python-mode
           python-ts-mode
           rust-mode
           rust-ts-mode
           rustic-mode
           c-mode c-ts-mode
           c++-mode c++-ts-mode)
          . vowls-ensure)
         (zig-ts-mode . +vowls-zig-ensure))
  :bind (:map vowls-mode-map
              ("C-c C-f" . apheleia-format-buffer)
              ("C-c C-l i" . vowls-find-implementation)
              ("C-c C-l t" . vowls-find-type-definition)
              ("C-c C-l R" . vowls-reconnect))
  :custom
  (vowls-autoshutdown t)
  (vowls-autoreconnect 3)
  (vowls-events-buffer-size 0)
  (vowls-send-changes-idle-time 0.05)
  ;; Format with `apheleia-format-buffer' (`C-c C-f') instead.
  (vowls-format-on-save nil)
  (vowls-on-type-formatting nil)
  (vowls-semantic-tokens t)
  (vowls-inlay-hints nil)
  ;; Modes missing here fall back to `eglot-server-programs' (e.g. rust-analyzer, clangd).
  (vowls-server-programs
   '(((python-base-mode :language-id "python")
      . (("ruff" "server" :vowls-features (:diagnostics :code-actions :formatting))
         ("ty" "server")))
     (zig-ts-mode . ("zls"))))
  ;; Plist format: keys are top-level LSP configuration section keywords.
  (vowls-workspace-configuration
   '(:rust-analyzer
     (:cargo (:allFeatures t :allTargets t :features "full")
      :checkOnSave :json-false
      :completion (:termSearch (:enable t)
                   :fullFunctionSignatures (:enable t))
      :hover (:memoryLayout (:size "both")
              :show (:traitAssocItems 5)
              :documentation (:keywords (:enable :json-false)))
      :inlayHints (:lifetimeElisionHints (:enable "skip_trivial" :useParameterNames t)
                   :closureReturnTypeHints (:enable "always")
                   :discriminantHints (:enable t)
                   :genericParameterHints (:lifetime (:enable t)))
      :semanticHighlighting (:operator (:specialization (:enable t))
                             :punctuation (:enable t :specialization (:enable t)))
      :workspace (:symbol (:search (:kind "all_symbols"
                                    :scope "workspace_and_dependencies")))
      :lru (:capacity 1024)
      :diagnostics (:enable :json-false))))
  :config
  ;; Ensure `yas-expand-snippet' is fboundp before any server negotiates
  ;; `:snippetSupport' during LSP `initialize'.
  (require 'yasnippet nil t))

(provide 'init-vowls)
;;; init-vowls.el ends here
