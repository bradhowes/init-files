;;; package -- my-python-mode -*- Mode: Emacs-Lisp; lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:

(require 'python)
(require 'pyvenv)
(require 'font-lock)
(require 'doxygen)
(require 'my-fontify-braces)
(require 'yasnippet)
(require 'yasnippet-snippets)

;;; Code:

(defun my/python-insert-block-comment ()
  "Insert block comment."
  (interactive)
  (insert "#")
  (newline-and-indent)
  (insert "#")
  (python-indent-line)
  (newline-and-indent)
  (insert "#")
  (python-indent-line)
  (forward-line -1)
  (end-of-line)
  (insert " "))

(defun my/python-newline ()
  "Really?"
  (interactive)
  (newline)
  (indent-for-tab-command))

(defun my/string-trim (string)
  "Trim STRING."
  (replace-regexp-in-string "\\(^[ \t]*\\|[ \t]*$\\)" "" string))

(defun my/python-doxygen-insert-prepped-comment (prefix found)
  "Insert a Doxygen comment block and fill it with some tags.
Thiss will represent the data contained in FOUND. The comment and its
contents are indented with the value PREFIX. Places point at the
end of the first line of the comment block."
  (let ((begin (nth 0 found))
	(info (nth 2 found)))
    (goto-char begin)
    (insert prefix "## ")
    (doxygen-push-marker)
    (when doxygen-insert-summary
      (insert (nth 1 info))
      (doxygen-push-marker))
    (save-excursion
      (insert "\n")
      (let ((args (mapcar 'my/string-trim (nth 2 info))))
	(message "%s %s" args (nth 0 args))
	(when args
	  (if (string-equal "self" (nth 0 args))
	      (setq args (cdr args)))
	  (mapc (function (lambda (a)
                            (insert prefix "# \\param " a " ")
                            (doxygen-push-marker)
                            (insert "\n")))
                args)))
      (when (nth 0 info)
	(insert prefix "# \\return " )
	(doxygen-push-marker)
	(insert "\n"))
      (insert prefix "#\n"))))

(defun my/python-doxygen-insert-empty-comment ()
  "Insert an empty Doxygen comment block.
The point is left at the end of the first line.
The comment is indented with PREFIX."
  (indent-according-to-mode)
  (let ((prefix (doxygen-line-prefix)))
    (beginning-of-line)
    (insert prefix "## ")
    (doxygen-push-marker)
    (save-excursion (insert "\n" prefix "#\n"))))

(defun my/python-doxygen-insert-block-comment ()
  "Insert a Doxygen block comment for the next non-blank line."
  (interactive "*")
  (let ((found (doxygen-find-declaration)))
    (if found
	(my/python-doxygen-insert-prepped-comment (progn
						    (goto-char (nth 0 found))
						    (doxygen-line-prefix))
						  found)
      (my/python-doxygen-insert-empty-comment))
    (doxygen-update-markers)))

;;;###autoload
(defun my/python-mode-hook ()
  "Custom hook for Python moode."
  (setq python-indent-offset 2)
  (font-lock-mode t)
  (auto-fill-mode 1)
  (yas-minor-mode 1)
  (my/fontify-braces)
  (keymap-local-set "C-M-;" #'my/python-insert-block-comment)
  (keymap-local-set "C-c C-M-;" #'my/python-doxygen-insert-block-comment)
  (pyvenv-mode 1))

;;;###autoload
(defun my/inferior-python-mode-hook ()
  "Custom hook for `inferior-python-mode`."
  (keymap-local-set "C-c C-r" #'comint-kill-region))

(provide 'my-python-mode)

;;; my-python-mode.el ends here
