;; -*- lexical-binding: t; -*-

(setq auto-mode-alist
      (append '(("SConstruct\\'" . python-ts-mode)
                ("SConscript\\'" . python-ts-mode))
              auto-mode-alist))

(add-to-list 'auto-mode-alist '("\\.py\\'" . python-ts-mode))
(use-package pip-requirements)

;; use https://github.com/joaotavora/rassumfrassum
(with-eval-after-load 'eglot
  (set-eglot-server-program '(python-mode python-ts-mode) '("rass-python")))

(use-package pyvenv-auto
  :custom
  (pyvenv-auto-mode t))

(use-package sphinx-doc
  :config
  (setq sphinx-doc-include-types t)
  (define-key sphinx-doc-mode-map (kbd "C-c d i") #'sphinx-doc))

(defun python-ts-mode-setup ()
  (sphinx-doc-mode)
  ;; (setq-local enable-format-at-save nil)
  ;; (enable-format-all-mode)
  (eglot-ensure))

(add-hook 'python-ts-mode-hook #'python-ts-mode-setup)

(provide 'init-python)
