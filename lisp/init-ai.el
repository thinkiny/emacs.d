;;; init-ai.el --- init-ai -*- lexical-binding: t -*-

(use-package claude-code-ide
  :ensure t
  :vc (:url "https://github.com/thinkiny/claude-code-ide.el" :rev "emacs")
  :bind (:map global-map
              ("C-c y" . claude-code-ide-menu))
  :config
  (setq claude-code-ide-debug nil)
  (setq claude-code-ide-cli-debug nil)
  (setq claude-code-ide-emacs-prompt "# IMPORTANT
- Treat the executeCode tool as an absolute last resort, using it only if no other tool can resolve the request.
- Avoid reading any binary file (e.g., PDF or EPUB) or any files where the filename begins and ends with an asterisk, (e.g. *web* or *elfeed*).
- Line numbers are 1-based, column numbers are 0-based.")
  (setq claude-code-ide-terminal-initialization-delay 1)
  (setq claude-code-ide-terminal-backend 'ghostel)
  (setq claude-code-ide-show-claude-window-in-ediff nil)
  (setq claude-code-ide-window-side 'right
        claude-code-ide-window-width 80
        claude-code-ide-use-side-window nil)
  (claude-code-ide-emacs-tools-setup)

  ;; add more tools
  (require 'claude-extra-mcp-tools)
  (claude-extra-mcp-tools-setup))

(setq display-buffer-alist
      (assoc-delete-all "\\*claude-code" display-buffer-alist))
(add-to-list 'display-buffer-alist
             '("\\*claude-code"
               (claude-code--display-buffer)
               (direction . right)
               (window-width . 0.5)))

(defun claude-code--display-buffer (buffer alist)
  "Display BUFFER on the right, or in the selected window if already split."
  (if (one-window-p t)
      (display-buffer-in-direction buffer alist)
    (display-buffer-same-window buffer alist)))

(use-package agent-shell
  :bind (:map global-map
              ("C-c a s" . agent-shell))
  :config
  (setq agent-shell-header-style 'text)
  (setq agent-shell-show-config-icons nil)
  (setq agent-shell-show-welcome-message nil)
  (let ((proxy-env-args
         (mapcan (lambda (pair)
                   (list (car pair) (cdr pair)))
                 (local-proxy-env-alist))))
    (setq agent-shell-cursor-environment
          (apply #'agent-shell-make-environment-variables
                 (append proxy-env-args '(:inherit-env t))))))

(provide 'init-ai)
