;;; package -- my-swift-mode -*- Mode: Emacs-Lisp; lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:
;;; Code:

(require 'eglot)
(require 'font-lock)
(require 'my-fontify-braces)
(require 'swift-mode)

(defun my/swift-find-sourcekit-lsp ()
  "Locate path to sourcekit-lsp executable."
  (or (executable-find "sourcekit-lsp")
      (and (eq system-type 'darwin)
           (string-trim (shell-command-to-string "xcrun -f sourcekit-lsp")))
      "/usr/local/swift/usr/bin/sourcekit-lsp"))

(defun my/swift-mode-hook ()
  "Custom Swift mode."
  (setq swift-mode:basic-offset 2)
  (add-to-list 'eglot-server-programs `((swift-mode swift-ts-mode) ,(my/swift-find-sourcekit-lsp)))
  (eglot-ensure)
  (my/fontify-braces)
  (font-lock-mode t)
  (show-paren-mode t))

(provide 'my-swift-mode)
;;; my-swift-mode.el ends here
