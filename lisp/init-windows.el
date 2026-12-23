;; -*- lexical-binding: t; -*-

(use-package ace-window)
(use-package transpose-frame)

(global-set-key (kbd "C-x o") 'ace-window)
(global-set-key (kbd "C-x x") 'ace-swap-window)
(global-set-key (kbd "C-c x") 'transpose-frame)
(global-set-key (kbd "C-c [") 'windmove-left)
(global-set-key (kbd "C-c ]") 'windmove-right)
(global-set-key (kbd "C-c k") 'windmove-up)
(global-set-key (kbd "C-c j") 'windmove-down)
(global-set-key (kbd "C-x c c") 'clone-indirect-buffer)

(defun crux-transpose-windows (arg)
  "Transpose the buffers shown in two windows.
Prefix ARG determines if the current windows buffer is swapped
with the next or previous window, and the number of
transpositions to execute in sequence."
  (interactive "p")
  (let ((selector (if (>= arg 0) 'next-window 'previous-window)))
    (while (/= arg 0)
      (let ((this-win (window-buffer))
            (next-win (window-buffer (funcall selector))))
        (set-window-buffer (selected-window) next-win)
        (set-window-buffer (funcall selector) this-win)
        (select-window (funcall selector)))
      (setq arg (if (cl-plusp arg) (1- arg) (1+ arg))))))

(use-package winner
  :config
  (global-set-key (kbd "C-c 9") #'winner-undo)
  (global-set-key (kbd "C-c 0") #'winner-redo)
  (winner-mode t))


;; change window size
(require 'windmove)
(defun change-window-size-up()
  (interactive)
  (if (windmove-find-other-window 'up)
      (call-interactively 'enlarge-window)
    (call-interactively 'shrink-window)))

(defun change-window-size-down()
  (interactive)
  (let ((down-wind (windmove-find-other-window 'down)))
    (if (and down-wind (not (eq down-wind (minibuffer-window))))
        (call-interactively 'enlarge-window)
      (call-interactively 'shrink-window))))

(defun change-window-size-left()
  (interactive)
  (if (windmove-find-other-window 'left)
      (call-interactively 'enlarge-window-horizontally)
    (call-interactively 'shrink-window-horizontally)))

(defun change-window-size-right()
  (interactive)
  (if (windmove-find-other-window 'right)
      (call-interactively 'enlarge-window-horizontally)
    (call-interactively 'shrink-window-horizontally)))

(global-set-key (kbd "C-c TAB") 'crux-transpose-windows)
(global-set-key (kbd "C-M-<left>") 'change-window-size-left)
(global-set-key (kbd "C-M-<right>") 'change-window-size-right)
(global-set-key (kbd "C-M-<down>") 'change-window-size-down)
(global-set-key (kbd "C-M-<up>") 'change-window-size-up)

;; maximize window
(defun frame-toggle-maximized-with-dock ()
  (interactive)
  (if platform-macos-p
      (toggle-frame-maximized-macos)
    (toggle-frame-maximized)))

(defun get-current-frame-maximized()
  (eq (frame-parameter nil 'fullscreen) 'maximized))

(global-set-key (kbd "C-c m m") 'frame-toggle-maximized-with-dock)
(global-set-key (kbd "C-c m f") 'toggle-frame-fullscreen)

(require 'project)
;; unset allkeys
(setf (cdr project-prefix-map) nil)

;;(require 'init-workgroups)
(require 'init-persp)

(defun split-window-right-recent ()
  "Split window horizontally and display the most recent buffer."
  (interactive)
  (split-window-right)
  (with-selected-window (next-window)
    (switch-to-buffer (persp-other-buffer (current-buffer)))))

(defun split-window-below-recent ()
  "Split window vertically and display the most recent buffer."
  (interactive)
  (split-window-below)
  (with-selected-window (next-window)
    (switch-to-buffer (persp-other-buffer (current-buffer)))))

(provide 'init-windows)
