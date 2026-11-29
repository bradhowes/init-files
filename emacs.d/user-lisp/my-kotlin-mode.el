;;; package -- my-kotlin-mode -*- Mode: Emacs-Lisp; lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:
;;; Code:

;; Install ktlsp -- https://github.com/pepegar/ktlsp
;;
;; % brew install rust
;; % cargo install --git https://github.com/pepegar/ktlsp ktlsp
;;
;; NOTE: `exec-path` must be updated to include the `~/.cargo/bin` directory. This is already done in the `my/env-setup`
;; method in `my-env.el` file. Either restart Emacs or just run the function via `M-: (my/env-setup)`.
;;

(require 'eglot)
(require 'treesit)

(add-to-list 'treesit-language-source-alist '(kotlin . ("https://github.com/fwcd/tree-sitter-kotlin")))

(use-package kotlin-ts-mode
  :defines (kotlin-mode kotlin-ts-mode)
  :ensure t)

(require 'font-lock)
(require 'my-fontify-braces)

;;;###autoload
(defun my/kotlin-mode-hook ()
  "Customize Kotlin mode."

  ;; Overrides existing setting of "kotlin-language-server".
  (add-to-list 'eglot-server-programs '((kotlin-mode kotlin-ts-mode) "ktlsp"))
  (eglot-ensure)

  (font-lock-mode t)
  (my/fontify-braces)
  (show-paren-mode t))

(provide 'my-kotlin-mode)

;;; my-kotlin-mode.el ends here
