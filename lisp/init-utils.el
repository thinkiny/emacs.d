;;; init-utils.el --- some useful functions -*- lexical-binding: t -*-
(require 'subr-x)
(require 'cl-lib)
(use-package async :ensure t)

;;----------------------------------------------------------------------------
;; Handier way to add modes to auto-mode-alist
;;----------------------------------------------------------------------------
(defun add-auto-mode (mode &rest patterns)
  "Add entries to `auto-mode-alist' to use `MODE' for all given file `PATTERNS'."
  (dolist (pattern patterns)
    (add-to-list 'auto-mode-alist (cons pattern mode))))

;;----------------------------------------------------------------------------
;; Delete the current file
;;----------------------------------------------------------------------------
(defun delete-this-file ()
  "Delete the current file, and kill the buffer."
  (interactive)
  (or (buffer-file-name) (error "No file is currently being edited"))
  (when (yes-or-no-p (format "Really delete '%s'?"
                             (file-name-nondirectory buffer-file-name)))
    (delete-file (buffer-file-name))
    (kill-this-buffer)))

;;----------------------------------------------------------------------------
;; Rename the current file
;;----------------------------------------------------------------------------
(defun rename-file-and-buffer ()
  "Rename the current buffer and file it is visiting."
  (interactive)
  (let ((filename (buffer-file-name)))
    (if (not (and filename (file-exists-p filename)))
        (message "Buffer is not visiting a file!")
      (let ((new-name (read-file-name "New name: " filename)))
        (cond
         ((vc-backend filename) (vc-rename-file filename new-name))
         (t
          (rename-file filename new-name t)
          (set-visited-file-name new-name t t)))))))

(defun process-insertion-filter (proc string)
  (when (buffer-live-p (process-buffer proc))
    (display-buffer (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      ;;(read-only-mode 0)
      (let ((moving (= (point) (process-mark proc))))
        (save-excursion
          (goto-char (process-mark proc))
          (insert string)
          (set-marker (process-mark proc) (point)))
        (if moving (goto-char (process-mark proc))))
      ;;(read-only-mode 1)
      )))

(defun unbind-all-keys (keymap)
  (map-keymap (lambda (key _)
                (define-key keymap (vector key) nil))
              keymap))

(defun deserialize-from-file (file)
  "Read a lisp expression from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (cl-first (read-from-string
               (buffer-substring-no-properties (point-min) (point-max))))))

(defun serialize-to-file (file to-persist)
  "Serialize TO-PERSIST to FILE."
  (with-demoted-errors
      "Failed to persist file: %S"
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (erase-buffer)
      (insert (prin1-to-string to-persist)))))

(defun execute-command(name cmd)
  (interactive)
  (let ((process (start-file-process name nil "/bin/bash" "-c" "-l" cmd " &")))
    (set-process-sentinel process
                          (lambda (process event)
                            (princ (format "%s: %s" process event))))))

;; resolve symlink correct
(defun advice/ignore-file-truename (old-fn &rest args)
  (cl-letf (((symbol-function 'file-truename) #'identity))
    (apply old-fn args)))

(defun ignore-file-truename (&rest funcs)
  (dolist (func funcs)
    (advice-add func :around #'advice/ignore-file-truename)))

;; init platform
(defconst platform-macos-p (eq system-type 'darwin)
  "Non-nil when running on macOS.")
(defconst platform-linux-p (eq system-type 'gnu/linux)
  "Non-nil when running on GNU/Linux.")
(defconst platform-windows-p (eq system-type 'windows-nt)
  "Non-nil when running on Windows.")

;; themes
(defvar load-theme-hook nil)
(defmacro after-load-theme (&rest body)
  `(add-hook 'load-theme-hook (lambda () ,@body)))

(defmacro with-eval-after-load-theme (mode &rest body)
  `(progn
     (eval-after-load ,mode (lambda () ,@body))
     (add-hook 'load-theme-hook
               (lambda ()
                 (when (featurep ,mode)
                   ,@body)))))

;; proxy
(defvar local-proxy-endpoint-change-functions nil
  "Normal hook run when `local-proxy-endpoint' is set via Customize.
Functions read the current `local-proxy-endpoint' directly.")

(defun local-proxy-endpoint--set (symbol value)
  "Customize `:set' for `local-proxy-endpoint'.
Store VALUE, then run `local-proxy-endpoint-change-functions'."
  (custom-set-default symbol value)
  (run-hooks 'local-proxy-endpoint-change-functions))

(defcustom local-proxy-endpoint nil
  "Host and port of the local HTTP proxy, e.g. \"127.0.0.1:1087\".
When nil, proxy-related functions behave as if no proxy is configured."
  :set #'local-proxy-endpoint--set
  :type '(choice (string :tag "Host:Port")
                 (const :tag "No proxy" nil)))

(defvar local-proxy-no-proxy-regexp "^\\(localhost\\|10\\..*\\|192\\.168\\..*\\)")

(defun local-proxy-http-url ()
  "Return HTTP proxy URL from `local-proxy-endpoint'."
  (when local-proxy-endpoint
    (format "http://%s" local-proxy-endpoint)))

(defun local-proxy-url-proxy-services ()
  "Build `url-proxy-services' value from the local proxy settings."
  (when local-proxy-endpoint
    `(("no_proxy" . ,local-proxy-no-proxy-regexp)
      ("http" . ,local-proxy-endpoint)
      ("https" . ,local-proxy-endpoint))))

(defun local-proxy-env-alist ()
  "Return proxy environment variables in alist form."
  (let ((proxy-url (local-proxy-http-url)))
    (when proxy-url
      `(("HTTP_PROXY" . ,proxy-url)
        ("HTTPS_PROXY" . ,proxy-url)
        ("http_proxy" . ,proxy-url)
        ("https_proxy" . ,proxy-url)))))

(defun set-proxy()
  (interactive)
  (setq url-proxy-services (local-proxy-url-proxy-services)))

(defun unset-proxy()
  (interactive)
  (setq url-proxy-services nil))

(defun advice/use-proxy-local (func &rest args)
  (defvar url-proxy-services)
  (let ((proxy-services (local-proxy-url-proxy-services)))
    (if proxy-services
        (let ((url-proxy-services proxy-services))
          (apply func args))
      (apply func args))))

(defun use-proxy-local(&rest funcs)
  (dolist (func funcs)
    (advice-add func :around #'advice/use-proxy-local)))

;; HTTP and package download proxy advice
(use-proxy-local 'url-retrieve)
(use-proxy-local 'aio-url-retrieve)
(use-proxy-local 'package--with-response-buffer-1)

;; common string
(defun common-string-length (a b &optional idx)
  (setq idx (or idx 0))
  (if (and (< idx (length a))
           (< idx (length b))
           (char-equal (aref a idx) (aref b idx)))
      (common-string-length a b (+ idx 1))
    idx))

;; ignore errors
(defun advice/ignore-errors (old-fn &rest args)
  (ignore-errors
    (apply old-fn args)))

;; dummy func
(defun dummy-func(&rest _)
  (interactive))

;; find-longest-matching
(defun find-longest-matching(str str-list)
  "Find the longest matching string from STR-LIST that is a prefix of STR."
  (when str-list
    (let ((best-match nil)
          (best-length 0))
      (dolist (str-item str-list)
        (when (and (string-prefix-p str-item str)
                   (> (length str-item) best-length))
          (setq best-match str-item
                best-length (length str-item))))
      best-match)))

(defun find-longest-matching-value(target alist)
  "Find the longest key in ALIST that matches TARGET and return its value.
Returns nil if no key matches TARGET or if ALIST is empty."
  (when alist
    (let ((longest-pair nil)  ; Starts as nil
          (longest-length 0))
      (dolist (pair alist)
        (let* ((key (car pair))
               (key-length (length key)))
          (when (and (string-prefix-p key target)
                     (> key-length longest-length))
            (setq longest-length key-length)
            (setq longest-pair pair))))
      (when longest-pair
        (cdr longest-pair)))))


;; string-inflection
(use-package string-inflection :ensure t)

(provide 'init-utils)
