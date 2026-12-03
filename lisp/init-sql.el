;;; init-sql.el --- Support for SQL -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(use-package pgsql)
(use-package mysql)

(use-package redis
  :vc (:url "https://github.com/LuciusChen/redis.el.git"
            :rev :newest)
  :after clutch)

(use-package ob-clutch
  :vc (:url "https://github.com/LuciusChen/ob-clutch.git"
            :rev :newest)
  :after clutch)

(use-package clutch
  :mode (("\\.sql\\'" . clutch-mode))
  :mode (("\\.rd\\'" . clutch-redis-mode))
  :bind
  (:map clutch-result-mode-map
        ("j" . clutch-result-down-cell)
        ("k" . clutch-result-up-cell)
        ("f" . clutch-result-next-cell)
        ("b" . clutch-result-prev-cell)
        ("F" . clutch-result-fullscreen-toggle)
   :map clutch-mode-map
   ("C-x C-e" . clutch-execute-dwim))
  :config
  (setq clutch-result-window-height 0.4)
  (unbind-key (kbd "M-<") 'clutch-result-mode-map)
  (unbind-key (kbd "M->") 'clutch-result-mode-map))

(use-package sqlite-mode-extras
  :bind (:map
         sqlite-mode-map
         ("n" . next-line)
         ("p" . previous-line)
         ("b" . sqlite-mode-extras-backtab-dwim)
         ("f" . sqlite-mode-extras-tab-dwim)
         ("+" . sqlite-mode-extras-add-row)
         ("D" . sqlite-mode-extras-delete-row-dwim)
         ("C" . sqlite-mode-extras-compose-and-execute)
         ("E" . sqlite-mode-extras-execute)
         ("S" . sqlite-mode-extras-execute-and-display-select-query)
         ("DEL" . sqlite-mode-extras-delete-row-dwim)
         ("g" . sqlite-mode-extras-refresh)
         ("<backtab>" . sqlite-mode-extras-backtab-dwim)
         ("<tab>" . sqlite-mode-extras-tab-dwim)
         ("RET" . sqlite-mode-extras-ret-dwim)))

(provide 'init-sql)
;;; init-sql.el ends here
