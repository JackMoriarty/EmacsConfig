;; -*- lexical-binding: t; -*-
(use-package rust-mode
  :straight t
  :defer t
  :config
  (setq rust-format-on-save nil)
  (setq rust-format-show-buffer nil)
  :hook
  ((rust-mode rust-ts-mode) . (lambda () (setq-local indent-tabs-mode nil))))

(use-package cargo-mode
  :straight t
  :defer t
  :hook
  ((rust-mode rust-ts-mode) . cargo-minor-mode)
  :config
  (setq compilation-scroll-output t))

(provide 'init-rust)
;;; init-rust.el ends here
