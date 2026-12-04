;;; init-eglot.el -*- lexical-binding: t -*-

(require 'init-corfu)

;; Eglot (built-in since Emacs 29)
(use-package eglot
  :straight nil
  :commands (eglot eglot-ensure)
  :init
  (defun +eglot-zig-ensure ()
    "Start Eglot for Zig without semantic tokens or inlay hints."
    (require 'eglot)
    ;; ZLS 0.17.0 can panic in type analysis for either request.
    (setq-local eglot-ignored-server-capabilities
                (seq-uniq
                 (append '(:semanticTokensProvider :inlayHintProvider)
                         eglot-ignored-server-capabilities)))
    (eglot-ensure))
  :hook (((python-mode
           python-ts-mode
           rust-mode
           rust-ts-mode
           c-ts-mode c++-ts-mode
           c-mode c++-mode)
          . eglot-ensure)
         (zig-ts-mode . +eglot-zig-ensure))
  :bind
  (:map eglot-mode-map
        ("C-c C-f" . apheleia-format-buffer)
        ("C-c e i" . eglot-find-implementation)
        ("C-c e a" . refactor)
        ("C-c e r" . eglot-rename))
  :config
  (setq eglot-autoshutdown t
        eglot-sync-connect nil          ;; make LSP initialize in the background, which prevent eglot blocking the UI
        eglot-extend-to-xref t
        eglot-events-buffer-config '(:size 0 :format full) ;; no log
        ;; Keep the server closer to the live buffer so completion
        ;; doesn't lag behind fast typing.
        eglot-send-changes-idle-time 0.05
        eglot-documentation-renderer 'markdown-ts-view-mode
        eglot-code-action-indications nil ;; disable automatic code action indicators to reduce background polling
        ;; format with `apheleia-format-buffer' instead.
        eglot-ignored-server-capabilities '(:documentFormattingProvider
                                            :documentOnTypeFormattingProvider
                                            :documentRangeFormattingProvider)
        eglot-report-progress 'messages)
  (setq-local eldoc-documentation-strategy 'eldoc-documentation-compose-eagerly)
  (setq-default eglot-workspace-configuration
                '(
                  (:rust-analyzer . (:cargo (:allFeatures t :allTargets t :features "full")
                                            :checkOnSave :json-false
                                            :completion (:termSearch (:enable t)
                                                                     :fullFunctionSignatures (:enable t))
                                            :hover (:memoryLayout (:size "both")
                                                                  :show (:traitAssocItems 5)
                                                                  :documentation (:keywords (:enable :json-false)))
                                            :inlayHints(;:bindingModeHints (:enable t)
                                                        :lifetimeElisionHints (:enable "skip_trivial" :useParameterNames t)
                                                        :closureReturnTypeHints (:enable "always")
                                                        :discriminantHints (:enable t)
                                                        :genericParameterHints (:lifetime (:enable t)))
                                            :semanticHighlighting (:operator (:specialization (:enable t))
                                                                             :punctuation (:enable t :specialization (:enable t)))
                                            :workspace (:symbol (:search (:kind "all_symbols"
                                                                                :scope "workspace_and_dependencies")))
                                            :lru (:capacity 1024)
                                            :diagnostics (:enable :json-false)))
                  )))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs '(zig-ts-mode . ("zls")))
  (add-to-list
   'eglot-server-programs
   '((python-base-mode :language-id "python")
     . ("ty" "server"))))

(provide 'init-eglot)
