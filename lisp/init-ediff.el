;; -*- lexical-binding: t; -*-

;; ztree
(use-package ediff
  :bind (:map global-map
              ("C-c d e" . ediff-directories))
  :config
  (setq ediff-diff-options "-a"))

(use-package ztree
  :bind (:map global-map
         ("C-c d z" . ztree-diff)
         ("C-c d ." . ztree-dir))
  :config
  (define-key ztreediff-mode-map (kbd "g") #'ztree-diff-partial-rescan)
  (define-key ztreediff-mode-map (kbd "n") #'ztree-next-line)
  (define-key ztreediff-mode-map (kbd "p") #'ztree-previous-line))

(with-eval-after-load 'ztree-view
  (define-key ztree-mode-map (kbd "n") #'ztree-next-line)
  (define-key ztree-mode-map (kbd "p") #'ztree-previous-line))

(with-eval-after-load 'ztree-diff
  (defun ztree-diff-ediff-quit-hook-function ()
    (set-window-configuration (pop ztree-diff-ediff-previous-window-configurations))
    (unless (ztree-diff-partial-rescan)
      (ztree-refresh-buffer))
    (remove-hook 'ediff-quit-hook #'ztree-diff-ediff-quit-hook-function)))

;; ediff basic settings
(setq-default ediff-split-window-function 'split-window-horizontally
              ediff-window-setup-function 'ediff-setup-windows-plain)

;; ediff visual-line
(defvar my-ediff-visual-line-mode-states nil)

(defun my-ediff-prepare-buffer-hook ()
  "Save `visual-line-mode` state and enable it for ediff."
  (let ((buf (current-buffer)))
    (setq my-ediff-visual-line-mode-states
          (assq-delete-all buf my-ediff-visual-line-mode-states))
    (push (cons buf visual-line-mode)
          my-ediff-visual-line-mode-states))
  (visual-line-mode 1))

(defun my-ediff-cleanup-hook ()
  "Restore `visual-line-mode` state after ediff quits."
  (dolist (buf (list ediff-buffer-A ediff-buffer-B ediff-buffer-C))
    (when (buffer-live-p buf)
      (if-let* ((entry (assq buf my-ediff-visual-line-mode-states)))
          (with-current-buffer buf
            (visual-line-mode (if (cdr entry) 1 -1))))))

  (setq my-ediff-visual-line-mode-states
        (cl-remove-if-not (lambda (entry) (buffer-live-p (car entry)))
                          my-ediff-visual-line-mode-states)))

(with-eval-after-load 'ediff-init
  (add-hook 'ediff-prepare-buffer-hook #'my-ediff-prepare-buffer-hook)
  (add-hook 'ediff-cleanup-hook #'my-ediff-cleanup-hook))

;; Mapped buffers name related files without visiting their contents.
(defun ediff--ignore-mapped-file-buffer (orig file &rest args)
  "Make ORIG visit FILE instead of reusing a mapped non-file buffer."
  (if-let* ((buffer (get-file-buffer file))
            ((buffer-local-boundp 'buffer-local-file-mapping-p buffer))
            ((buffer-local-value 'buffer-local-file-mapping-p buffer)))
      (with-current-buffer buffer
        (let ((buffer-file-name nil))
          (apply orig file args)))
    (apply orig file args)))

(with-eval-after-load 'ediff
  (advice-add 'ediff-find-file :around #'ediff--ignore-mapped-file-buffer))

;; ediff-quit
(with-eval-after-load 'ediff-util
  (advice-add 'ediff-quit :around
              (lambda (orig &rest args)
                (let ((real-y-or-n-p (symbol-function 'y-or-n-p)))
                  (cl-letf (((symbol-function 'y-or-n-p)
                             (lambda (prompt)
                               (if (string-match-p "Quit this Ediff session" prompt)
                                   t
                                 (funcall real-y-or-n-p prompt)))))
                    (apply orig args))))))

;; ediff-directories: make top-level =h consistent with sub-session =h.
;; override to compare only common files.
(with-eval-after-load 'ediff-diff
  (defun ediff-same-file-contents-lists (entries-1 entries-2 filter-re)
    (let* ((names-1 (mapcar #'file-name-nondirectory entries-1))
           (names-2 (mapcar #'file-name-nondirectory entries-2))
           (common-names (seq-intersection names-1 names-2 #'string=))
           (continue t))
      (dolist (name common-names continue)
        (when continue
          (let ((f1 (seq-find (lambda (e) (string= (file-name-nondirectory e) name))
                              entries-1))
                (f2 (seq-find (lambda (e) (string= (file-name-nondirectory e) name))
                              entries-2)))
            (unless (ediff-same-contents f1 f2 filter-re)
              (setq continue nil))))))))

(defun ediff-hide-identical-sessions ()
  "Toggle hiding of identical sessions."
  (interactive)
  (let* ((hidden (bound-and-true-p ediff--identical-hidden))
         (from (if hidden ?I ?H))
         (to (if hidden nil ?I)))
    (unless hidden
      (ediff-meta-mark-equal-files ?h))
    (dolist (elt (cdr ediff-meta-list))
      (when (eq (ediff-get-session-status elt) from)
        (ediff-set-session-status elt to)))
    (setq-local ediff--identical-hidden (not hidden))
    (ediff-update-meta-buffer (current-buffer) 'must-redraw)))

(add-hook 'ediff-meta-buffer-keymap-setup-hook
          (lambda ()
            (define-key ediff-meta-buffer-map "H"
                        #'ediff-hide-identical-sessions)))

(add-hook 'ediff-after-session-group-setup-hook #'ediff-hide-identical-sessions)

(defvar-local ediff-focus-buffer--window-configuration nil
  "Window configuration to restore when this Ediff view is killed.")

(defun ediff-focus-buffer--restore-layout ()
  "Restore the layout saved before opening the current Ediff view."
  (when ediff-focus-buffer--window-configuration
    (set-window-configuration ediff-focus-buffer--window-configuration)))

(defun ediff-focus-buffer (&optional variant)
  "View Ediff VARIANT in one window until the view is killed.
VARIANT defaults to B; A and C can also be specified.  Edits in the
view change the original buffer, which remains alive for Ediff."
  (interactive)
  (let* ((variant (or variant 'B))
         (target-buffer (pcase variant
                          ('A (bound-and-true-p ediff-buffer-A))
                          ('B (bound-and-true-p ediff-buffer-B))
                          ('C (bound-and-true-p ediff-buffer-C)))))
    (unless (buffer-live-p target-buffer)
      (user-error "Target Ediff buffer %s is not active" variant))
    (let* ((configuration (current-window-configuration))
           (view (with-current-buffer target-buffer
                   (clone-indirect-buffer nil nil t)))
           (ready nil))
      (unwind-protect
          (progn
            (switch-to-buffer view)
            (delete-other-windows)
            (with-current-buffer view
              (setq-local ediff-focus-buffer--window-configuration configuration)
              (add-hook 'kill-buffer-hook #'ediff-focus-buffer--restore-layout nil t))
            (setq ready t))
        (unless ready
          (set-window-configuration configuration)
          (when (buffer-live-p view)
            (kill-buffer view)))))))

(defun ediff-focus-buffer--setup-keymap ()
  "Bind `ediff-focus-buffer' in the Ediff control panel."
  (define-key ediff-mode-map "f" #'ediff-focus-buffer))

(add-hook 'ediff-keymap-setup-hook #'ediff-focus-buffer--setup-keymap)

(provide 'init-ediff)
