;; -*- lexical-binding: t; -*-

(require 'haskell-ts-mode)

(with-eval-after-load 'eglot
  (defvar eglot-server-programs)
  (add-to-list 'eglot-server-programs
               '(haskell-ts-mode . ("haskell-language-server-wrapper" "--lsp"))))

(defun haskell-ts-mode-setup ()
  (eglot-ensure))

(add-hook 'haskell-ts-mode-hook #'haskell-ts-mode-setup)

(provide 'init-haskell)
