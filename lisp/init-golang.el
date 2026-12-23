;; -*- lexical-binding: t; -*-

(use-package go-mode)

;; project
(require 'project)

(defun project-find-go-module (dir)
  (when-let* ((root (locate-dominating-file dir "go.mod")))
    (cons 'go-module root)))

(cl-defmethod project-root ((project (head go-module)))
  (cdr project))

(defun go-get-tag-name(name)
  (string-inflection-snake-case-function name))

(defun go-insert-generate-tag (name line)
  (when (string-match "^\\s-+\\(\\S-+\\)\\s-+\\S-+" line)
    (let ((tag (format " `%s:\"%s\"`"
                       name
                       (go-get-tag-name (match-string 1 line)))))
      (end-of-line)
      (when (re-search-backward "\\s-+//" (line-beginning-position) t)
        (goto-char (match-beginning 0)))
      (insert tag))))

(defun go-generate-tag (name)
  (save-excursion
    (re-search-backward "{$" nil t)
    (forward-line 1)
    (while (and (not (eobp))
                (not (= (char-after (line-beginning-position)) ?})))
      (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
        (unless (string-match-p "^\\s-*//\\|`" line)
          (go-insert-generate-tag name line)))
      (forward-line 1))))

(defun go-generate-tag-json()
  (interactive)
  (go-generate-tag "json"))

(defun go-generate-tag-form()
  (interactive)
  (go-generate-tag "form"))

(with-eval-after-load 'eglot
  ;; rass-golang: rass -- gopls -- golangci-lint-langserver
  ;; go install golang.org/x/tools/gopls@latest
  ;; go install github.com/thinkiny/golangci-lint-langserver@default-option
  (set-eglot-server-program '(go-mode go-ts-mode) '("rass-golang")))

(defun go-mode-setup ()
  (eglot-ensure)
  (subword-mode)
  (local-set-key (kbd "C-c g j") #'go-generate-tag-json)
  (local-set-key (kbd "C-c g f") #'go-generate-tag-form))

(with-eval-after-load 'go-ts-mode
  (setq go-ts-mode-indent-offset 4))

(add-auto-mode 'go-ts-mode "\\.go")
(add-hook 'go-mode-hook #'go-mode-setup)
(add-hook 'go-ts-mode-hook #'go-mode-setup)

(provide 'init-golang)
