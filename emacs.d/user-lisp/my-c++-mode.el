;;; package -- my/c++-mode -*- Mode: Emacs-Lisp; lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:
;;; Code:

(require 'cc-cmds)
(require 'cc-mode)
(require 'cc-styles)                  ; for c-setup-paragraph-variables
(require 'c-ts-mode)
(require 'doxygen)
(require 'eglot)
(require 'flyspell)
(require 'format-all)
(require 'indent-bars)


(require 'my-customizations)
(require 'my-c-mode-common)
(require 'my-insert-block-comment)

(define-skeleton my/c++-class-skeleton
  "Insert a C++ class skeleton."
  (read-string "Name: "
	       (file-name-sans-extension
		(file-name-nondirectory (buffer-file-name))))
  "class " str " " _ \n
  "{\npublic:\n\n"
  "private:\n};\n")

(define-skeleton my/c++-copyright-skeleton
  "Insert a C++ copyright comment."
  nil
  "// (C) Copyright 2024, 2026 Brad Howes. All rights reserved.\n"
  "//\n\n"
)

(when (not my/use-c-ts-mode)
  (defvar c++-mode-abbrev-table)
  (define-abbrev-table 'c++-mode-abbrev-table ())
  (define-abbrev c++-mode-abbrev-table "cc" "" 'my/c++-class-skeleton)
  (define-abbrev c++-mode-abbrev-table "cr" "" 'my/c++-copyright-skeleton))

(defun my/c++-include-tag (&optional namespace)
  "Insert an include statement.
If NAMESPACE is present, so something."
  (let* ((file (file-name-nondirectory (buffer-file-name)))
	 (name (file-name-sans-extension file))
	 (tag (concat name "_" (file-name-extension file))))
    (upcase (if (and namespace (length> namespace 0))
		(concat namespace "_" tag)
	      tag))))

(defun my/c++-class-name ()
  "Obtain a C++ class name from the buffer's file name."
  (file-name-sans-extension (file-name-nondirectory (buffer-file-name))))

(defun my/c++-source-header (&optional namespace)
  "Insert the basics of a C++ source header.
Setup a namespace with NAMESPACE name if non-nil."
  (interactive)
  (let ((name (my/c++-class-name)))
    (insert "// -*= C++ -*-\n//\n")
    (copyright)
    (insert "\n//\n\n#include \"" name ".h\"\n\n")
    (when (and namespace (length> namespace 0))
      (insert "using namespace " namespace ";\n\n" ))
    (insert name "::" name "(")
    (doxygen-push-marker)
    (insert ")")
    (newline-and-indent)
    (insert "{")
    (indent-according-to-mode)
    (newline-and-indent)
    (doxygen-push-marker)
    (newline-and-indent)
    (insert "}")
    (indent-according-to-mode)
    (newline-and-indent)
    (newline-and-indent)
    (insert name "::~" name "()")
    (newline-and-indent)
    (insert "{")
    (indent-according-to-mode)
    (newline-and-indent)
    (doxygen-push-marker)
    (newline-and-indent)
    (insert "}")
    (indent-according-to-mode)
    (newline-and-indent)
    (newline-and-indent)
    (doxygen-update-markers)))

(defun my/c++-new-class (name)
  "Insert a new C++ class template with NAME."
  (interactive "MName: ")
  (when (length> name 0)
    (insert "class " name)
    (doxygen-push-marker)
    (newline-and-indent)
    (insert "{")
    (newline-and-indent)
    (insert "public:")
    (indent-according-to-mode)
    (newline-and-indent)
    (insert name "(")
    (doxygen-push-marker)
    (insert ");")
    (newline-and-indent)
    (insert "~" name "();")
    (newline-and-indent)
    (doxygen-push-marker)
    (insert "\nprivate:")
    (indent-according-to-mode)
    (end-of-line)
    (doxygen-push-marker)
    (newline-and-indent)
    (insert "};")
    (indent-according-to-mode)
    (newline-and-indent)
    (doxygen-update-markers)))

(defun my/c++-full-include-header (namespace)
  "Insert C++ header with NAMESPACE namespace."
  (interactive "MNamespace: ")
  (let ((tag (my/c++-include-tag namespace)))
    (insert "#ifndef " tag " // -*- C++ -*-")
    (comment-dwim nil)
    (end-of-line)
    (insert "\n#define " tag "\n//\n")
    (copyright)
    (insert "\n//\n\n")
    (when (length> namespace 0)
      (insert "namespace " namespace " {\n\n"))
    (my/c++-new-class (my/c++-class-name))
    (goto-char (point-max))
    (when (length> namespace 0)
      (insert "\n} // end namespace " namespace))
    (insert "\n#endif\n")))

(defun my/c++-insert-header (namespace)
  "Insert new header for NAMESPACE."
  (interactive "MNamespace: ")
  (goto-char (point-min))
  (let ((extension (file-name-extension (buffer-file-name))))
    (cond ((string-match "[Hh]" extension)
	   (my/c++-full-include-header namespace))
	  (t
	   (my/c++-source-header namespace)))
    (goto-char (nth 0 doxygen-marks))))

(defun my/c++-insert-block-comment ()
  "Insert block comment."
  (interactive)
  (if (assq 'topmost-intro (c-guess-basic-syntax))
      (doxygen-insert-block-comment)
    (my/insert-block-comment 'newline-and-indent "//" "//" "//")))

(defun my/c++-vsemi-status-unknown-p()
  "Unknown what this does."
  nil)

(defun my/c++-at-vsemi-p (&optional pos)
  "Who knows what POS this is."
  (unless pos (setq pos (point)))
  (and (> pos (+ (point-min) 8))
       (string-equal (buffer-substring-no-properties (- pos 8) pos)
		     "Q_OBJECT")))

;; Customize topmost-intro indentation so that all elements inside of a namespace (innamespace) have no
;; indentation unless the element itself is 'namespace'.
;;
(eval-when-compile
  (defvar c-syntactic-context))

(defun my/c++-indent-topmost-intro ()
  "Control the indentation for the LANGELEM."
  (when (assq 'innamespace c-syntactic-context)
    (save-excursion
      (back-to-indentation)
      (if (looking-at "namespace")
          nil
        [0]))))

(defun my/c++-kill-copyright ()
  "Remove the copyright message."
  (interactive)
  (goto-char (point-min))
  (when (re-search-forward "(C) Copyright" nil t)
    (goto-char (match-beginning 0))
    (beginning-of-line 0)
    (if (looking-at "/\\*")
        (progn
          (comment-kill 1)
          (forward-line -1)
          (when (looking-at "^\\s_*$")
            (kill-line 1)))
      (while (looking-at "^//")
        (kill-line 1)))
    (when (looking-at "^\\s_*$")
      (kill-line 1))))

(defun my/c++-cleanup ()
  "Perform various cleanups."
  (interactive)
  (save-excursion

    ;; Remove any previous copyright comment
    ;;
    ;; (my/c++-kill-copyright)

    ;; Detect Doxygen tags (param, return) and make sure that they have a blank line before them so that
    ;; comment refill works properly. Also, if the tag starts with an '@' replace with a '\'
    ;; (goto-char (point-min))
    ;; (while (re-search-forward "[\\\\|@]\\(param\\|return\\)" nil t)
    ;;   (save-excursion
    ;;     (goto-char (match-beginning 0))
    ;;     (when (eq (char-after) ?@)
    ;;       (delete-char 1)
    ;;       (insert ?\\))
    ;;     (forward-line -1)
    ;;     (when (not (looking-at "^\\s-*$"))
    ;;       (end-of-line)
    ;;       (open-line 1))))

    ;; Remove any initial, standalone '//' in a comment block
;;     (goto-char (point-min))
;;     (while (re-search-forward "// *
;; \\s-*// " nil t)
;;       (replace-match "// ")
;;       ;; (c-fill-paragraph))
;;       )

    ;; Refill any Doxygen comment block.
    ;; (format-all-buffer)

    (goto-char (point-min))
    (insert-char ? )
    (format-all-buffer)
    (goto-char (point-min))
    (while (re-search-forward "/\\*\\*" nil t)
      (fill-paragraph))

    (goto-char (point-min))
    (while (re-search-forward "^.\\{127\\}" nil t)
      (fill-paragraph)))

    ;; Remove space after '(' and '[' and before ')' and ']' -- old formatting style that I hate now
    ;; (goto-char (point-min))
    ;; (while (re-search-forward "\\(( \\)\\|\\( )\\)\\|\\(\\[ \\)\\|\\( \\]\\)" nil t)
    ;;   (let ((found (match-string-no-properties 0)))
    ;;     (if (eq (elt found 0) ?\s)
    ;;         (replace-match (substring found 1))
    ;;       (replace-match (substring found 0 1)))))

    ;; Convert system #include <...> statments for non-systemm libraries to be #include "..." instead
    ;; (goto-char (point-min))
    ;; (while (re-search-forward "#include <\\(\\(Qt\\|boost\\|ace\\).*\\)>" nil t)
    ;;   (replace-match "#include \"\\1\""))
    ;; (indent-region (point-min) (point-max) nil))
  (basic-save-buffer))

(defun my/c++-cleanup-file (path)
  "Reformat the file PATH."
  (interactive "fFile: ")
  (find-file path)
  (my/c++-cleanup)
  (kill-buffer (current-buffer)))

(defun my/c++-cleanup-include ()
  "Toggle quote character surrounding path."
  (interactive)
  (save-excursion
    ;; Convert system #include <...> statments for non-systemm libraries to be #include "..." instead
    (goto-char (point-min))
    (while (re-search-forward "#include \"\\(\\(Qt\\|boost\\|ace\\).*\\)\"" nil t)
      (replace-match "#include <\\1\>")))
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "#include \"UnitTest/UnitTest.h\"" nil t)
      (replace-match "#include \"UnitTest/TestObj.h\"")))

  (basic-save-buffer))

    ;; (when (looking-at "#include \\([\"<]\\)\\(.*\\)\\([\">]\\)")
    ;;   (let ((quote (match-string-no-properties 1)))
    ;;     (if (string= quote "<")
    ;;         (replace-match "#include \"\\2\"")
    ;;       (replace-match "#include <\\2>"))))))

(defun my/c++-forward-doc-comment (arg)
  "Move to the next ARG comment."
  (interactive "p")
  (let ((count (or arg 1)))
    (when (re-search-forward "/\\*\\*$" nil nil count)
      (forward-line 1)
      (recenter))))

(defun my/c++-backward-doc-comment (arg)
  "Move to the next ARG comment."
  (interactive "p")
  (let ((count (- (+ (or arg 1) 1))))
    (when (re-search-forward "/\\*\\*$" nil nil count)
      (forward-line 1)
      (recenter))))

(defun my/c++-use-pragma-once ()
  "Transform #ifdef guard into #pragma once."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (if (derived-mode-p 'c-mode)
        (insert "// (C) Copyright 2024 Brad Howes. All rights reserved. -*- C++ -*-\n\n#pragma once\n")
      (when (re-search-forward "#ifndef \\(.*_H\\)[^\n]*\n#define \\1[^\n]*\n" nil t)
        (replace-match "// (C) Copyright 2024 Brad Howes. All rights reserved. -*- C++ -*-\n\n#pragma once\n")
        (goto-char (point-max))
        (beginning-of-line)
        (while (looking-at "^\\s-*$")
          (beginning-of-line 0))
        (when (looking-at "^#endif")
          (beginning-of-line 0)
          (while (looking-at "^\\s-*$")
            (beginning-of-line 0))
          (beginning-of-line 2)
          (delete-region (point) (point-max)))))
    (basic-save-buffer)))

(defun my/c++-edit-all-files-named-in-buffer (p)
  "Edit all files that are referenced in current buffer.
They are assumed to be relative to the buffer that holds
them. This routine moves to the first line and acts on each
line, calling the given P on each one."
  (interactive "aFunction: ")
  (let ((cwd default-directory))
    (point-min)
    (while (looking-at "^.+$")
      (let* ((partial (match-string-no-properties 0))
             (path (file-name-concat cwd partial))
             (buf (find-file-noselect path)))
        (message "Editing %s" partial)
        (with-current-buffer buf
          (funcall p))
        (kill-buffer buf))
      (beginning-of-line 2)))
  (message "Done."))

(defun my/c++-on-include-line ()
  "T if point is on a C/C++ include line or Obj-C import line."
  (save-excursion
    (beginning-of-line)
    (looking-at-p "^#\\s-*\\(include\\|import\\)\\s-+[\"<]")))

(defun my/flyspell-progmod-verify ()
  "Custom `flyspell-generic-progmode-verify' function for C/C++ modes.
Prohibits spell checking in '#include' strings."
  (and (flyspell-generic-progmode-verify)
       (not (my/c++-on-include-line))))

;; (defun my/c++--indent-style()
;;   "Override the built-in BSD indentation style with some additional rules.
;; Docs: https://www.gnu.org/software/emacs/manual/html_node/elisp/Parser_002dbased-Indentation.html
;; Notes: `treesit-explore-mode' can be very useful to see where you're at in the tree-sitter tree,
;; especially paired with `(setq treesit--indent-verbose t)' to debug what rules is being
;; applied at a given point."
;;   `(;; do not indent preprocessor statements
;;     ((node-is "preproc") column-0 0)
;;     ;; do not indent namespace children
;;     ((n-p-gp nil nil "namespace_definition") grand-parent 0)
;;     ;; append to bsd style
;;     ,@(alist-get 'bsd (c-ts-mode--indent-styles 'cpp))))

(defun my/c++-ts-mode-indent-style ()
  "My custom C++ indentation style."
  `((cpp
     ((n-p-gp nil nil "namespace_definition") grand-parent 0)
     ,@(cdr (car (c-ts-mode--simple-indent-rules 'cpp 'bsd))))))

(defun my/c++-validate-auto-mode-alist ()
  "Validate that `auto-mode-alist' has expected values."
  (dolist (name '("a.cc"
                  "a.hh"
                  "a.ii"
                  "a.inl"
                  "a.mm"
                  "a.cpp"
                  "a.c++"
                  "a.hpp"
                  "a.hxx"
                  "a.h++"))
    (when (not (assoc-default name auto-mode-alist 'string-match))
      (error (format "Unexpected nil for filename '%s' -- update `init.el'" name)))))

(defvar-local my/c++--cmake-is-new-file nil
  "Non-nil if the buffer's file did not exist before this save.")

(defun my/c++--cmake-note-new-file ()
  "Flag a new C++ file in order to rebuild cmake/compile_commands.json.
Only becomes non-nil when there is a `variable/buffer-file-name' value
*and* the file does not yet exist."
  (setq my/c++--cmake-is-new-file (and buffer-file-name (not (file-exists-p buffer-file-name)))))

(defun my/c++--cmake-refresh-compile-commands ()
  "Regenerate cmake/compile_commands.json after the first save of a new file."
  (when my/c++--cmake-is-new-file
    (setq my/c++--cmake-is-new-file nil)
    (when-let* ((root (locate-dominating-file default-directory "cmake/compile_commands.json"))
                (default-directory root))
      (start-process "cmake-refresh" " *cmake-refresh*" "cmake" "-S" "." "-B" "cmake"))))

(defconst my/c++--markdown-item-regexp
  "\\(?:[-+*]\\|[0-9]+[.)]\\|[@\\\\]\\(?:param\\|returns?\\|throws\\)\\(?:\\[[^]]*\\]\\)?\\)[ \t]+"
  "Regexp matching a Markdown list marker and the space after it.")

(defun my/c++--markdown-list-fill-prefix ()
  "Return fill prefix if point is inside a Markdown list item in a comment."
  (when (nth 4 (syntax-ppss))
    (save-excursion
      (beginning-of-line)
      (let ((item-re (concat "\\([ \t]*\\)\\(//+[/!]?\\|/\\*+[*!]?\\)?\\([ \t]*\\)\\("
                             my/c++--markdown-item-regexp "\\)"))
            (stop-re "[ \t]*\\(?://+[/!]?\\|/\\*+[*!]?\\)?[ \t]*\\(?:[@\\\\].*\\)?$"))
        (catch 'done
          (while t
            (cond
             ;; Found the item's first line: build the prefix for its continuation lines.
             ((looking-at item-re)
              (let ((lead (or (match-string 2) "")))
                (throw 'done
                       (concat (match-string 1)
                               ;; Keep `//' leaders; replace a `/*' opener with spaces.
                               (if (string-prefix-p "//" lead) lead (make-string (length lead) ?\s))
                               (match-string 3)
                               (make-string (length (match-string 4)) ?\s)))))
             ;; Blank comment line, Doxygen command, code, or top of buffer: not in a list item.
             ((or (looking-at stop-re)
                  (bobp)
                  (not (save-excursion (end-of-line) (nth 4 (syntax-ppss)))))
              (throw 'done nil)))
            (forward-line -1)))))))

(defun my/c++--markdown-with-list-prefix (orig &rest args)
  "Call ORIG with `fill-prefix' set for Markdown list items in comments.
Pass ARGS as arguments to ORIG."
  (let ((fill-prefix (or fill-prefix (my/c++--markdown-list-fill-prefix))))
    (apply orig args)))

(advice-add 'c-fill-paragraph :around #'my/c++--markdown-with-list-prefix)
(advice-add 'c-do-auto-fill   :around #'my/c++--markdown-with-list-prefix)

(defun my/c++--markdown-paragraph-setup ()
  "Make Markdown list items and Doxygen commands start a new paragraph."
  (setq-local c-paragraph-start
              (concat "\\(?:[ \t]*" my/c++--markdown-item-regexp "\\|[ \t]*[@\\\\]\\|$\\)"))
  (c-setup-paragraph-variables))

(defun my/c++-cc-mode-hook ()
  "Custom C++ mode hook for cc-mode."
  (require 'cc-mode)
  (require 'cc-vars)
  (require 'cc-engine)
  (c-add-style "My C++ Style" my/c-style t)
  (c-set-offset 'innamespace 0)
  (setq c-at-vsemi-p-fn 'my/c++-at-vsemi-p
        indent-bars-spacing-override 4
        c-basic-offset 2
	c-vsemi-status-unknown-p-fn 'my/c++-vsemi-status-unknown-p
        c-block-comment-prefix ""
        c-doc-comment-style 'doxygenf
        flyspell-generic-check-word-predicate #'my/flyspell-progmod-verify))

(defun my/c++-c-ts-mode-hook ()
  "Custom C++ mode hook for `c-ts-mode'."
  (require 'c-ts-mode)
  (setopt c-ts-indent-offset 2
          c-ts-mode-indent-style 'my/c++-ts-mode-indent-style))

;;;###autoload
(defun my/c++-mode-hook ()
  "Custom C++ mode hook."

  (my/c++-validate-auto-mode-alist)
  (my/c-mode-common)
  (abbrev-mode 1)
  (setq flyspell-generic-check-word-predicate #'my/flyspell-progmod-verify)

  (if my/use-c-ts-mode
      (my/c++-c-ts-mode-hook)
    (my/c++-cc-mode-hook))

  (add-hook 'before-save-hook #'my/c++--cmake-note-new-file)
  (add-hook 'after-save-hook #'my/c++--cmake-refresh-compile-commands)

  (my/c++--markdown-paragraph-setup)

  (indent-bars-mode 1)
  (local-set-key [(f1)] #'eldoc-doc-buffer)
  (local-set-key [(f7)] #'compile)
  (local-set-key [(control c)(control i)] #'my/c++-copyright-skeleton)
  (local-set-key [(control meta \;)] #'my/c++-insert-block-comment)
  (local-set-key [(f8)] #'my/c++-forward-doc-comment)
  (local-set-key [(meta f8)] #'my/c++-backward-doc-comment)
  (when (project-current nil default-directory)
    (eglot-ensure)))

(defun my/c++-mode-remap ()
    "Remap c++-mode to c++-ts-mode."
    (add-to-list 'major-mode-remap-alist '(c++-mode . c++-ts-mode)))

(provide 'my/c++-mode)
;;; my-c++-mode.el ends here
