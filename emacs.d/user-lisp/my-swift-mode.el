;;; package -- my-swift-mode -*- Mode: Emacs-Lisp; lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:
;;; Code:

;; I'd much prefer to use eglot, but seems like others still prefer LSP...
;; (require 'eglot)

(require 'font-lock)
(require 'my-fontify-braces)
(require 'swift-mode)

(use-package lsp-mode
  :commands lsp
  :ensure t)

(use-package lsp-ui
  :ensure t)

(defun my/swift-find-sourcekit-lsp ()
  "Locate path to sourcekit-lsp executable."
  (or (executable-find "sourcekit-lsp")
      (and (eq system-type 'darwin)
           (string-trim (shell-command-to-string "xcrun -f sourcekit-lsp")))
      "/usr/local/swift/usr/bin/sourcekit-lsp"))

(use-package lsp-sourcekit
  :ensure t
  :after lsp-mode
  :custom (lsp-sourcekit-executable (my/swift-find-sourcekit-lsp)))

;;;###autoload
(defun my/swift-mode-hook ()
  "Custom Swift mode."
  (setq swift-mode:basic-offset 2)
  (my/fontify-braces)
  (font-lock-mode t)
  (show-paren-mode t)
  (lsp))

(provide 'my-swift-mode)
;;; my-swift-mode.el ends here
