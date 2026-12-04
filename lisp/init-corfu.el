;;; init-corfu.el --- In-buffer completion with Corfu and Cape -*- lexical-binding: t -*-

;; Corfu: in-buffer completion UI
(use-package corfu
  :straight (:files (:defaults "extensions/*.el"))
  :commands (global-corfu-mode corfu-mode)
  :hook ((prog-mode conf-mode yaml-mode text-mode) . corfu-mode)
  :bind (:map corfu-map
              ("TAB" . corfu-complete)
              ("<tab>" . corfu-complete)
              ("RET" . nil)
              ("S-SPC" . corfu-insert-separator))
  :custom
  (corfu-auto t)
  (corfu-on-exact-match 'insert)        ; insert if there is only single candidates
  (corfu-min-width 20)
  (corfu-cycle t)
  ;; (corfu-preselect 'prompt)
  (corfu-quit-no-match t)
  (corfu-preview-current nil))

;; Corfu popup info (documentation popup)
(use-package corfu-popupinfo
  :straight nil
  :after corfu
  :hook (corfu-mode . corfu-popupinfo-mode)
  :custom
  (corfu-popupinfo-delay '(0.5 . 0.2))
  (corfu-popupinfo-max-height 15)
  (corfu-popupinfo-max-width 80)
  :config
  (set-face-attribute 'corfu-popupinfo nil
                      :inherit 'corfu-default))

;; Nerd-icons for corfu
(use-package nerd-icons-corfu
  :straight t
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

;; Cape: completion backends (file, dabbrev, etc.)
(use-package cape
  :straight t
  :bind ("C-c e" . cape-prefix-map)
  :hook (((prog-mode conf-mode yaml-mode text-mode) . +completion-add-default-capfs)
         ;; cape-tex inserts Unicode characters, not literal LaTeX commands.
         ;; Keep Org and TeX input compatible with pdfLaTeX.
         (markdown-mode . +completion-add-tex-capfs))
  :init
  (defun +completion-add-capfs (&rest capfs)
    "Append CAPFS to the buffer-local `completion-at-point-functions'."
    (dolist (capf capfs)
      (unless (memq capf completion-at-point-functions)
        (setq-local completion-at-point-functions
                    (append completion-at-point-functions (list capf))))))

  (defun +completion-add-default-capfs ()
    (+completion-add-capfs #'cape-file #'cape-dabbrev #'cape-emoji))

  (defun +completion-add-tex-capfs ()
    (+completion-add-capfs #'cape-tex)))

(provide 'init-corfu)
;;; init-corfu.el ends here
