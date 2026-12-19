;;; package -- my/c-mode-common -*- Mode: Emacs-Lisp; lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:
;;; Code:

(require 'c-ts-mode)
(require 'doxygen)
(require 'font-lock)
(require 'project)

(autoload 'my/fontify-braces "my-fontify-braces")
(autoload 'subword-backward "subword")
(autoload 'subword-forward "subword")

(font-lock-add-keywords 'c++-mode
                        '(("\\<\\(constexpr\\|final\\|noexcept\\|nullptr\\)\\>" . 'font-lock-keyword-face)))

(define-skeleton my/c-include-statement
  "Skeleton C/C++/ObjC include statement.
Inserts #include\"\" and leaves
the insertion point between the double-quotation marks. Use a PREFIx to insert
<> instead of \"\"."
  nil
  (if (eq major-mode 'objc-mode)
      "#import "
    "#include ")
  (if (null current-prefix-arg)
      "\""
    "<")
  -
  (if (null current-prefix-arg)
      "\""
    ">")
  \n)

(defun my/get-sysroot ()
  "Fetch the value of SYSROOT."
  (let ((path (string-trim-right (shell-command-to-string "xcrun bash -c 'echo $SDKROOT'"))))
    (message "SDKROOT: %s" path)
    path))

(defconst my/c++-include-dir
  (concat (my/get-sysroot) "/usr/include/c++/v1")
  ;; (let ((tmp "/usr/include/c++/4.2.1"))
  ;;   (if (shell-command "gcc -v" "*foo*")
  ;;       (with-current-buffer "*foo*"
  ;;         (goto-char (point-min))
  ;;         (if (search-forward-regexp
  ;;              "--prefix=\\([^ ]+\\).*--with-gxx-include-dir=\\(\\S +\\)"
  ;;              (point-max) t)
  ;;             (setq tmp (concat (match-string 1) (match-string 2))))))
  ;;   (kill-buffer "*foo*")
  ;;  tmp)
  "Determine the location of the standard include files.
This is based off of the `SYSROOT` environment value from `xcrun env`.")

(defconst my/c-on-include-line-re
  "#\\(import\\|include\\)[^\"<]+[\"<]\\([^>\"]+\\)[>\"]"
  "Regular expression that matches a lines containing a C/C++/ObjC include.")

(defconst my/c-locate-include-file-re
  "\\(\\(.*\\)/\\)*\\([^/]+\\)"
  "Regular expression that separates include path into directory and file.
Group 1: directory + '/'
Group 2: directory sans trailing '/'
Group 3: file sans any directory prefix")

(defvar my/c-locate-include-dirs
  (list
   "./\\1\\3"				; Locate file in local directory
   "~/src/Mine/sidecar/\\1\\3"          ; In SideCar source tree
   "/opt/homebrew/include/\\1\\3"
   "/opt/homebrew/Cellar/qt@5/5.15.5_3/include/\\1\\3.h"        ; Handle Qt '#include "DIR/File"'
   "/System/Library/Frameworks/\\2.framework/Headers/\\3" ; In MacOS X framewks
   (concat my/c++-include-dir "/\\1\\3")		  ; in toolchain installation
   "/usr/include/\\1\\3")				  ; in OS includes
  "List of replacement patterns.")

(defun my/c-locate-include-file (tail proc)
  "Attempt to locate an include file with path ending in TAIL.
If found, invoke
the PROC method in order to show it. Relies on `my/c-locate-include-dirs'
variable to build complete paths."
  (let ((dirs my/c-locate-include-dirs)
        ;; Group 1: directory + '/'
        ;; Group 2: directory sans trailing '/'
        ;; Group 3: file sans any directory prefix
	(path (string-match my/c-locate-include-file-re tail)))
    (while (and dirs
		(setq path (replace-match (car dirs) nil nil tail))
		(not (file-exists-p path)))
      (setq dirs (cdr dirs)))
    (if dirs
	(funcall proc path)
      (error "Unable to locate file for '%s'" tail ))))

(defun my/c-expand-include-file (proc)
  "Locate include file using PROC."
  (let ((p nil))
    (save-excursion
      (beginning-of-line)
      (if (looking-at my/c-on-include-line-re)
	  (my/c-locate-include-file (match-string-no-properties 2) proc)
	(setq p (search-forward-regexp my/c-on-include-line-re (point-max) t))))
    (when p (goto-char p))))

(defun my/c-find-include-file ()
  "If on an empty line, insert the `my/c-include-statement' skeleton.
Otherwise, attempt to open the an include file."
  (interactive)
  (if (looking-at "^[ \t]*$")
      (my/c-include-statement)
    (my/c-expand-include-file (function find-file))))

(defun my/c-find-include-file-other-window ()
  "Attempt to open an include file in another window from the current one."
  (interactive)
  (my/c-expand-include-file (function find-file-other-window)))

(defun my/c-find-include-file-other-frame ()
  "Attempt to open an include file in another frame from the current one."
  (interactive)
  (my/c-expand-include-file (function find-file-other-frame)))

(defun my/c--find-file-with-extension (base extensions default)
  "Attempt to locate a file called BASE.
Look for files with an extension found in the list of
EXTENSIONS. If the list is empty, use DEFAULT as the extension."
  (let ((found (seq-find (lambda (e)
                           (let ((path (file-name-with-extension base e)))
                             (if (file-exists-p path)
                                 path
                               nil)))
                         extensions)))
    (if found
        found
      (file-name-with-extension base default))))

(defun my/c--find-file-with-extension-in-project (files file extensions)
  "Attempt to locate a file called FILE in FILES.
Iterates over the extension in EXTENSIONS and checks for an entry in FILES that
ends with the candidate. If EXTENSIONS is empty or no match in FILES is found,
create a file name with DEFAULT as the extension."
  (let ((candidates (mapcar (lambda (ext) (file-name-with-extension file ext)) extensions)))
    (seq-filter (lambda (file)
                  (seq-filter (lambda (can)
                                (string-suffix-p can file t))
                              candidates))
                files)))

(defun my/c--twin-file-path ()
  "Locate the twin of the current source file.
For instance, if the current file
has `cc' for its extension, attempt to locate and edit a file with the
same name but with an extension of `h'. Supports C/C++/ObjC file
extensions.

Returns a file path to use with `find-file'."
  (let* ((file (file-name-nondirectory (buffer-file-name)))
         (alternates (if (string-match "[hH][hxp]*" (file-name-extension file))
                         ;; Include file
	                 (cond
	                  ((string-match "ObjC" mode-name) '(("m" "mm") "mm"))
	                  ((string-match "C++.*" mode-name) '(("cc" "cpp" "cxx" "C" "mm") "cc"))
	                  (t '(("cc" "cpp" "c" "C" "cp" "m" "mm") "cc")))
                       ;; Source file.
	               (cond
	                ((string-match "ObjC" mode-name) '(("h" "hh") "h"))
	                ((string-match "C++.*" mode-name) '(("hh" "hpp" "hxx" "HH") "hh"))
	                (t '(("h" "hh" "hpp" "hxx" "H" "HH") "h"))))))
    (if (project-current)
        (let ((found (my/c--find-file-with-extension-in-project (project-files (project-current))
                                                                file
                                                                (car alternates))))
          (if found
              (car found)
            (file-name-with-extension file (cadr alternates))))
      (my/c--find-file-with-extension file (car alternates) (cadr alternates)))))

(defun my/c-find-twin ()
  "Locate the twin of the current buffer and show in the current window."
  (interactive)
  (find-file (my/c--twin-file-path)))

(defun my/c-find-twin-other-window ()
  "Locate the twin of the current buffer and show in another window."
  (interactive)
  (find-file-other-window (my/c--twin-file-path)))

(defun my/c-find-twin-other-frame ()
  "Locate the twin of the current buffer and show in another frame."
  (interactive)
  (find-file-other-frame (my/c--twin-file-path)))

(defun my/convert-to-c++ ()
  "Convert the contents of the current buffer to one that represents C++ code."
  (interactive)
  (goto-char (point-min))
  (insert "// -*- C++ -*-\n")
  (while (re-search-forward "[ \t]+" nil t)
    (replace-match " " nil t))
  (goto-char (point-min))
  (while (re-search-forward "#include <\\(.*/.*\\\)>" nil t)
    (replace-match "#include \"\\1\"" nil nil))
  (goto-char (point-min))
  (while (re-search-forward "\\([^<:]\\)\\([a-z]*[io]stream\\b\\)" nil t)
    (replace-match "\\1std::\\2" nil nil))
  (c++-mode)
  (indent-region (point-min) (point-max) nil))

(defconst my/objc-hanging-braces-alist
  '((brace-list-open)
    (brace-entry-open)
    (statement-cont)
    (substatement-open after)
    (block-close . c-snug-do-while)
    (extern-lang-open after)
    (namespace-open)
    (module-open after)
    (defun-open after)
    (composition-open after)
    (inexpr-class-open after)
    (inexpr-class-close before))
  "My Objective C hanging braces alist.")

(defconst my/c-hanging-braces-alist
  (assq-delete-all 'defun-open (copy-alist my/objc-hanging-braces-alist))
  "My C/C++ hanging braces alist.")

(defconst my/base-style
  '("stroustrup")
  "My base style.")

(defconst my/c-style
  (append (copy-alist my/base-style)
	  (list (cons 'c-hanging-braces-alist my/c-hanging-braces-alist)))
  "My C/C++ style.")

(defconst my/objc-style
  (append (copy-alist my/base-style)
	  (list (cons 'c-hanging-braces-alist my/objc-hanging-braces-alist)))
  "My Objective C style.")

(defun view-qt-doc-default (&optional pos)
  "Make a guess at a default Qt document entry based on the text at POS.
If POS is nil, the current point is used."
  (let (word)
    (save-excursion
      (if pos (goto-char pos))
      ;; Default man entry title is any word the cursor is on, or if
      ;; cursor not on a word, then nearest preceding word.
      (skip-chars-backward "-a-zA-Z0-9._+")
      (let ((start (point)))
	(skip-chars-forward "-a-zA-Z0-9._+")
	(setq word (buffer-substring-no-properties start (point))))
      (if (string-match "[._]+$" word)
	  (setq word (substring word 0 (match-beginning 0))))
      ;; If looking at something like *strcat(... , remove the '*'
      (if (string-match "^*" word)
	  (setq word (substring word 1)))
      ;; If looking at something like ::strcat(... , remove the '::'
      (if (string-match "^.*::" word)
	  (setq word (substring word (match-end 0))))
      )
    word))

(defvar view-qt-doc-history nil "Qt doc read history.")

(defun view-qt-doc (class)
  "Show the Qt documentation for CLASS."
  (interactive
   (list (let* ((default-entry (view-qt-doc-default))
		(input (read-string
			(format "Qt class:%s"
				(if (string= default-entry "")
				    ": "
				  (format " (default %s): " default-entry)))
			nil 'view-qt-doc-history default-entry)))
	   (if (string= input "")
	       (error "No Qt class given")
	     input))))
  (browse-url (concat "file:///opt/sidecar/qt/doc/html/"
			 (downcase class)
			 ".html")))

(defvar-local my/c-oos-build-directory-name nil
  "The name of the directory used for an out-of-source build.
It is expected to exist in the root of the project as defined
by `(project-root (project-current))'.")

(defun my/c-has-oos-build-directory-p ()
  "Determine if there is an out-of-source build directory to use."
  (let* ((proj (project-current))
         (root (when proj (project-root proj))))
    (and proj
         root
         my/c-oos-build-directory-name
         (file-exists-p (file-name-concat root my/c-oos-build-directory-name)))))

(defun my/c-get-oos-build-directory (path)
  "Locate the out-of-source build directory for PATH.
Only valid if `my/c-has-oos-build-directory-p' is T, otherwise nil is returned.
Expects that source hierarchy is mirrored in the build hierarchy, but will also
try to move up the hierarchy until a match is made or until the out-of-source
build directory is reached."
  (when (my/c-has-oos-build-directory-p)
    ;; `my/c-oss-build-directory-name' is not nil due to check above.
    (let* ((root (file-name-as-directory (file-truename (project-root (project-current)))))
           (build-root (file-name-as-directory (file-name-concat root my/c-oos-build-directory-name)))
           (dir (file-name-directory (file-truename path)))
           (build-dir (string-replace root build-root dir)))
      (while (and (not (file-exists-p build-dir))
                  (not (string= build-dir root)))
        (setq build-dir (file-name-directory (directory-file-name build-dir))))
      build-dir)))

(defun my/c-get-oos-compile-command (path)
  "Create a custom `make' command for PATH.
The returned make command will change directory to the appropriate build
directory for the given PATH before beginning the `make' process."
  (if (or (null path)
          (null (project-current))
          (file-exists-p "Makefile")
          (file-exists-p "makefile")
          (file-exists-p "GNUMakefile"))
      "make"
    (if-let* ((build-dir (my/c-get-oos-build-directory path)))
        (concat "make -C " build-dir)
      "make")))

(defun my/c-get-oos-compile-command-for-buffer ()
  "Create a custom `make' command for buffer file.
The returned make command will change directory to the appropriate build
directory for the given PATH before beginning the `make' process."
  (my/c-get-oos-compile-command (buffer-file-name)))

(defun my/c-use-oos-compile-command (path)
  "Use custom build command for PATH if it exists."
  (set (make-local-variable 'compile-command) (my/c-get-oos-compile-command path)))

(defun my/c-update-oos-compile-command ()
  "Update the `compile-command' after updating local variables."
  (my/c-use-oos-compile-command (buffer-file-name)))

(defun my/c-oos-rebuild-compile-commands ()
  "Invoke cmake to regenerate the compile_commands.json file."
  (call-process-shell-command (concat "cd " (project-root (project-current)) "&& cmake -S . -B cmake")))

;; (defun my/open-block-c-mode (id action context)
;;   "Add new line after inserting pair of braces.
;; ID ACTION CONTEXT."
;;   (when (eq action 'insert)
;;     (newline)
;;     (newline)
;;     (indent-according-to-mode)
;;     (forward-line -1)
;;     (indent-according-to-mode)))

(defun my/create-newline-and-enter-sexp (&rest _ignored)
  "Open a new brace or bracket expression, with relevant newlines and indent."
  (newline)
  (indent-according-to-mode)
  (forward-line -1)
  (indent-according-to-mode))

;;;###autoload
(defun my/c-mode-common ()
  "Common hook for C/C++ modes."
  (setq c-ts-indent-offset 2)

  (unless (boundp 'my/c-c-c-4-keymap)
    (define-prefix-command 'my/c-c-c-4-keymap))

  (keymap-local-set "C-c C-f" #'my/c-find-twin)

  (keymap-local-set "C-c C-M-f" #'subword-forward)
  (keymap-local-set "C-c C-M-b" #'subword-backward)

  ;; (keymap-local-set "C-c C-M-u" #'my/capitalize-nomenclature)
  ;; (keymap-local-set "C-c C-M-d)] #'my/forward-delete-nomenclature)

  (keymap-local-set "C-c d" doxygen-keymap)
  (keymap-local-set "C-c ;" #'doxygen-insert-block-comment)
  (keymap-local-set "C-c M-;" #'doxygen-insert-inline-comment)

  (keymap-local-set "C-c i" #'my/c-find-include-file)
  (keymap-local-set "C-c q" #'view-qt-doc)

  (keymap-local-set "C-c 4" 'my/c-c-c-4-keymap)
  (keymap-local-set "C-c 4 i" #'my/c-find-include-file-other-window)
  (keymap-local-set "C-c 4 f" #'my/c-find-twin-other-window)

  (unless (boundp 'my/c-c-c-5-keymap)
    (define-prefix-command 'my/c-c-c-5-keymap))

  (keymap-local-set "<f5>" #'next-error)
  (keymap-local-set "C-c 5" 'my/c-c-c-5-keymap)
  (keymap-local-set "C-c 5 i" #'my/c-find-include-file-other-frame)

  ;; (semantic-mode 1)
  (my/c-use-oos-compile-command (buffer-file-name))
  (add-hook 'hack-local-variables-hook #'my/c-update-oos-compile-command)
  ;; No IMenu support in IDL files.
  ;;
  (unless (string-equal (file-name-extension (buffer-name)) "idl")
    (condition-case err (imenu-add-menubar-index)
      (imenu-unavailable
       (let ((inhibit-message t))
         (message "Warning: %s" (error-message-string err))))))

  (my/fontify-braces)

  ;; (sp-local-pair 'c-mode "{" nil :post-handlers '(:add my/open-block-c-mode))
  ;; (sp-local-pair 'c++-mode "{" nil :post-handlers '(:add my/create-newline-and-enter-sexp))
  (auto-fill-mode 1)
  (font-lock-mode 1)
  (show-paren-mode t))

(provide 'my-c-mode-common)
;;; my-c-mode-common.el ends here
