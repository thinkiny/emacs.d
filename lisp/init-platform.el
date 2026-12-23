;; -*- lexical-binding: t; -*-

(when platform-macos-p
  (require 'init-mac))

(when platform-linux-p
  (require 'init-linux))

(when platform-windows-p
  (require 'init-nt))

(provide 'init-platform)
