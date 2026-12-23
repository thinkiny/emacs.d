;; -*- lexical-binding: t; -*-

(use-package rust-mode
  :init
  (setq rust-mode-treesitter-derive t))

(use-package cargo-mode)

(defun rust-mode-setup ()
  (setq indent-tabs-mode nil)
  (eglot-ensure))

(add-hook 'rust-mode-hook #'rust-mode-setup)

(provide 'init-rust)
