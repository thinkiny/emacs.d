;; -*- lexical-binding: t; -*-

(use-package lua-mode)
(use-package ruby-end)

(defun lua-mode-setup ()
  (eglot-ensure)
  (ruby-end-mode))

(add-hook 'lua-mode-hook #'lua-mode-setup)

(provide 'init-lua)
