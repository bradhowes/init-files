;;; package -- my-lisp-mode -*- Mode: Emacs-Lisp; lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:
;;; Code:

(require 'font-lock)
(require 'my-insert-block-comment)
(require 'my-fontify-braces)
(require 'yasnippet)
(require 'yasnippet-snippets)

(defun my/elisp-expand-function-args (symbol status)
  "Expand SYMBOL arguments when STATUS is \='finished."
  (when (and (eq status 'finished)
             (fboundp (intern-soft symbol))
             (not (nth 3 (syntax-ppss)))) ; Avoid expanding inside strings
    (let* ((sym (intern-soft symbol))
           (arglist (help-function-arglist sym t)))
      (when (listp arglist)
        (let ((idx 1)
              (snippet-parts '()))
          (dolist (arg arglist)
            (unless (memq arg '(&optional &rest &key &aux &body))
              (push (format "${%d:%s}" idx arg) snippet-parts)
              (setq idx (1+ idx))))
          (when snippet-parts
            (yas-expand-snippet
             (concat " " (mapconcat #'identity (nreverse snippet-parts) " ") ")"))))))))

;; Attach to elisp-completion-at-point via advice
(advice-add 'elisp-completion-at-point :filter-return
            (lambda (capf)
              (when capf
                (append capf (list :exit-function #'my/elisp-expand-function-args)))))

(defun my/lisp-insert-block-comment ()
  "Insert block comment."
  (interactive)
  (my/insert-block-comment #'newline-and-indent ";;" nil nil))

(defun my/eval-this-defun (arg)
  "Eval last sexp ARG."
  (interactive "P")
  (save-excursion
    (end-of-defun)
    (eval-last-sexp arg)))

;;;###autoload
(defun my/lisp-data-mode-hook ()
  "Custom Lisp-Data mode."
  (my/fontify-braces)
  (font-lock-mode t)
  (show-paren-mode t)
  (flymake-mode 0))

(defun my/noisy-check-parens ()
  "Execute `check-parens' and notify if OK."
  (interactive)
  (check-parens)
  (message "Ok"))

;;;###autoload
(defun my/lisp-mode-hook ()
  "Customize Lisp mode."
  (setq elisp-flymake-byte-compile-load-path load-path
        eldoc-documentation-functions '(elisp-eldoc-var-docstring
                                        elisp-eldoc-funcall
                                        flymake-eldoc-function)
        elisp-fontify-semantically t)
  (keymap-local-set "C-c p" #'my/noisy-check-parens)
  (my/fontify-braces)
  (font-lock-mode t)
  (show-paren-mode t)
  (yas-minor-mode 1)
  (flymake-mode 1)
  (keymap-local-set "C-x C-e" #'my/eval-this-defun)
  (keymap-local-set "C-x M-e" #'eval-last-sexp)
  (keymap-local-set "C-M-;" #'my/lisp-insert-block-comment)
  (keymap-local-set "C-<return>" #'eval-print-last-sexp)
  (which-function-mode 1))

(provide 'my-lisp-mode)
;;; my-lisp-mode.el ends here
