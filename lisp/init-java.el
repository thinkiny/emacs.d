;; -*- lexical-binding: t; -*-

(use-package java-snippets)
(use-package groovy-mode)
(use-package java-ts-mode)
(use-package android-mode)

(add-to-list 'auto-mode-alist '("\\.gradle\\'" . groovy-mode))
(add-to-list 'auto-mode-alist '("\\.java\\'" . java-ts-mode))

(defconst java-style
  '((c-basic-offset . 4)
    (tab-width . 4)
    (c-offsets-alist . ((statement-cont . (max c-lineup-cascaded-calls
                                               (min c-lineup-multi-inher c-lineup-java-inher)))))))

(with-eval-after-load 'eglot
  (require 'init-eglot-java))

(defun java-ts-mode-setup ()
  (eglot-java-mode)
  (eglot-ensure)
  ;;(google-set-c-style-with-offset 4)
  ;;(c-toggle-auto-newline -1)
  (yas-activate-extra-mode 'java-mode)
  (setq fill-column 100)
  (local-set-key (kbd "C-c t") #'eglot-java-run-test)
  (local-set-key (kbd "C-c b") #'eglot-java-project-build-task)
  (local-set-key (kbd "C-c u") #'eglot-java-project-build-refresh))

(add-hook 'java-ts-mode-hook #'java-ts-mode-setup)

(use-package jal
  :custom
  (jal-auto-setup t)
  :config
  (jal-eglot-java-mode 1)
  (defun jal-find-agents-if-java-ts-mode (original-function server)
    (when (memq 'java-ts-mode (eglot--major-modes server))
      (funcall original-function server)))
  (advice-add 'jal--eglot-connect-hook-find-agents
              :around #'jal-find-agents-if-java-ts-mode))

(provide 'init-java)
;;; init-java ends here
