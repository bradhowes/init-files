;;; my-functions.el --- useful free functions -*- lexical-binding: t; -*-
;;; -----1---------2---------3---------4---------5---------6---------7---------8---------9---------0---------1---------2------
;;; Commentary:
;;;
;;; Utility functions. For speed, minimize the number of `require' statements; use `autoload' as much as possible.
;;;
;;; Code:

(require 'corfu)
(require 'crm)
(require 'unicode-fonts)
;; (require 'undo-tree)

(defvar my/horizontal-scroll-repeat-map
  (let ((map (make-sparse-keymap)))
    (define-key map "<" #'scroll-left)
    (define-key map ">" #'scroll-right)
    (define-key map "," #'scroll-left)
    (define-key map "." #'scroll-right)
    map)
  "Custom keymap for horizontal scrolling repeat mode.")

(put 'scroll-left 'repeat-map 'my/horizontal-scroll-repeat-map)
(put 'scroll-right 'repeat-map 'my/horizontal-scroll-repeat-map)

(autoload 'consult-info "consult")
(autoload 'my/tmp-dir "my-env")

(defun my/init--use-utf8 ()
  "Always work in the UTF-8 coding system."
  (let ((coding-system 'utf-8))
    (set-charset-priority 'unicode)
    (prefer-coding-system coding-system)

    (dolist (v (list 'locale-coding-system
                     'coding-system-for-read
                     'coding-system-for-write))
      (set v coding-system))

    (dolist (p (list #'set-terminal-coding-system
                     #'set-keyboard-coding-system
                     #'set-selection-coding-system
                     #'prefer-coding-system))
      (funcall p coding-system))))

(defun my/init--setup-fonts ()
  "Setup fonts for proper UTF-8 rendering."

  (unicode-fonts-setup)

  (when (eq system-type 'darwin)
    ;; 1. Apple Color Emoji (Emacs 28+ built-in 'emoji script)
    (set-fontset-font t 'emoji "Apple Color Emoji" nil 'prepend)

    ;; 2. Apple SF Symbols (Supplementary Private Use Area-B)
    (set-fontset-font t '(#x100000 . #x10fffd) "SF Pro Display" nil 'prepend)

    ;; 3. Nerd Font Icons (Replace "Symbols Nerd Font Mono" with your installed Nerd Font)
    (let ((nerd-font "Symbols Nerd Font Mono"))
      ;; Seti-UI + Custom
      (set-fontset-font t '(#xe5fa . #xe6b5) nerd-font nil 'prepend)
      ;; Devicons
      (set-fontset-font t '(#xe700 . #xe7c5) nerd-font nil 'prepend)
      ;; Font Awesome & Font Awesome Extension
      (set-fontset-font t '(#xf000 . #xf2e0) nerd-font nil 'prepend)
      (set-fontset-font t '(#xe200 . #xe2a9) nerd-font nil 'prepend)
      ;; Material Design Icons
      (set-fontset-font t '(#xf0001 . #xf1af0) nerd-font nil 'prepend)
      ;; Weather Icons & Octicons
      (set-fontset-font t '(#xe300 . #xe3e3) nerd-font nil 'prepend)
      (set-fontset-font t '(#xf400 . #xf532) nerd-font nil 'prepend)
      (set-fontset-font t '(#x2665 . #x26a1) nerd-font nil 'append)
      ;; Powerline Symbols & Extra
      (set-fontset-font t '(#xe0a0 . #xe0d4) nerd-font nil 'prepend)
      ;; IEC Power Symbols & Font Logos
      (set-fontset-font t '(#x23fb . #x23fe) nerd-font nil 'prepend)
      (set-fontset-font t '(#xf300 . #xf372) nerd-font nil 'prepend)
      ;; Pomicons & Codicons
      (set-fontset-font t '(#xe000 . #xe00a) nerd-font nil 'prepend)
      (set-fontset-font t '(#xea60 . #xebeb) nerd-font nil 'prepend))

    ;; 4. General Unicode Symbols & Math Fallback
    (set-fontset-font t 'symbol "Apple Symbols" nil 'append))

  (setq face-font-rescale-alist
        '(("Apple Color Emoji" . 0.80)
          ("Symbols Nerd Font Mono" . 0.88)
          ("SF Pro Display" . 0.88)
          ("Apple Symbols")))
  (setq inhibit-compacting-font-caches t))

(defun my/init--file-backup-strategy ()
  "File backup strategy.
Put backup and autosave files in their own directories inside our own
`~/tmp' directory. \(From https://emacs.stackexchange.com/a/36/17097)"
  (let* ((tmp-dir (my/tmp-dir))
         (backup-dir (file-name-as-directory (file-name-concat tmp-dir "emacs_backups")))
         (auto-saves-dir (file-name-as-directory (file-name-concat tmp-dir "emacs_autosaves")))
         (auto-saves-file-prefix (file-name-concat auto-saves-dir ".saves-"))
         (undo-tree-history-dir (file-name-as-directory (file-name-concat tmp-dir "undo_trees"))))
    (dolist (dir (list backup-dir auto-saves-dir undo-tree-history-dir))
      (unless (file-directory-p dir)
        (make-directory dir t)))
    (setopt fbackup-directory-alist `(("." . ,backup-dir))
            auto-save-file-name-transforms `((".*" ,auto-saves-dir t))
            ;; Tramp as well but note slight change in pattern
            tramp-backup-directory-alist `((".*" . ,backup-dir))
            tramp-auto-save-directory auto-saves-dir
            auto-save-list-file-prefix auto-saves-file-prefix)))

;;;###autoload
(defun my/after-init-emacs-init ()
  "Custom Emacs init."

  (my/init--use-utf8)
  (my/init--setup-fonts)

  (setq-default bidi-inhibit-bpa t
                bidi-paragraph-direction 'left-to-right)

  (setq read-process-output-max (* 64 1024 1024)
	process-adaptive-read-buffering nil
        ;; debug-on-error t
        frame-title-format (let ((buffer-directory '(:eval (abbreviate-file-name default-directory))))
                             (if (not (display-graphic-p))
                                 (list (concat (system-name) " ") buffer-directory)
                               buffer-directory))
        load-path-filter-function #'load-path-filter-cache-directory-files)

  (ffap-bindings)
  (put 'narrow-to-region 'disabled nil)
  (put 'scroll-left 'disabled nil)
  (fset 'yes-or-no-p 'y-or-n-p)

  (advice-add #'completing-read-multiple :filter-args #'my/crm-indicator)
  (abbrev-mode 1)

  (when (file-exists-p custom-file)
    (load custom-file 'noerror))

  (when (eq system-type 'gnu/linux)
    (set-face-background 'default "undefined"))

  (when (eq system-type 'darwin)
    (custom-set-variables
     '(insert-directory-program "gls"))
    (when (display-graphic-p)
      (custom-set-variables
       '(frame-resize-pixelwise t))))

  (my/init--file-backup-strategy))

;;;###autoload
(defun my/beginning-of-line-text (arg)
  "Augment behavior of `beginning-of-line-text'.

After calling `beginning-of-line' and ARG is 1 (or nil), call
`beginning-of-line-text' again and see if point moved. If not, invoke
`beginning-of-line' to move to start of line."
  (interactive "^p")
  (or arg (setq arg 1))
  (when (/= arg 1)
    (beginning-of-line-text arg))
  (let ((orig (point)))
    (beginning-of-line-text 1)
    (when (= orig (point))
      (beginning-of-line 1))))

(defun my/consult-info-emacs ()
  "Search Emacs info."
  (interactive)
  (consult-info "emacs" "autotype" "cape" "corfu" "denote" "embark" "magit" "marginalia" "orderless" "vertico"))

(autoload 'compile-multi "compile-multi")

(defun my/crm-indicator(args)
  "Custom CRM indicator for ARGS."
  (cons (format "[CRM%s] %s"
                (replace-regexp-in-string "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" "" crm-separator)
                (car args))
        (cdr args)))

(autoload 'cape-dabbrev "cape")
(autoload 'cape-file "cape")
(autoload 'cape-elisp-block "cape")

;;;###autoload
(defun my/cape-initialize ()
  "Initialize cape."
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block))

(autoload 'global-corfu-mode "corfu")
(autoload 'corfu-popupinfo-mode "corfu-popupinfo")

;;;###autoload
(defun my/corfu-initialize ()
  "Custom corfu initialize."
  (global-corfu-mode 1)
  (corfu-popupinfo-mode 1))

(autoload 'diff-hl-flydiff-mode "diff-hl-flydiff")
(autoload 'global-diff-hl-mode "diff-hl")
(autoload 'global-diff-hl-show-hunk-mouse-mode "diff-hl-show-hunk")

;;;###autoload
(defun my/compile ()
  "Invoke `compile-multi' or `compile' depending on context."
  (interactive)
  (if (and (fboundp 'compile-multi--config-tasks)
           (compile-multi--config-tasks))
      (call-interactively #'compile-multi)
    (call-interactively #'compile)))

;;;###autoload
(defun my/copy-file-name-to-clipboard ()
  "Copy the current buffer file name to the clipboard."
  (interactive)
  (when-let* ((filename (if (equal major-mode 'dired-mode)
                            default-directory
                          (buffer-file-name))))
    (kill-new filename)
    (message "Copied buffer file name '%s' to the clipboard." filename)))

;;;###autoload
(defun my/describe-symbol-at-point ()
  "Immediately show help for symbol at point if it exists.
If help buffer is visible and it is showing help for the
symbol, then hide it."
  (interactive)
  (describe-symbol (symbol-at-point) (help-buffer))
  (select-window (get-buffer-window (help-buffer))))

;;;###autoload
(defun my/diff-hl-initialize()
  "Customize diff-hl."
  (diff-hl-flydiff-mode t)
  (global-diff-hl-mode t)
  (global-diff-hl-show-hunk-mouse-mode t))

;;;###autoload
(defun my/display-prefix (arg)
  "Display the value of the raw prefix ARG.
For debugging purposes."
  (interactive "P")
  (message "%s" arg))

;;;###autoload
(defun my/dump-hashtable (hashtable)
  "Show the contents of HASHTABLE."
  (interactive "Xhash table: ")
  (when (hash-table-p hashtable)
    (let ((tmp (get-buffer-create "*dump*")))
      (switch-to-buffer-other-window tmp)
      (erase-buffer)
      (maphash (lambda (key value)
                 (insert key " -> " value "\n")) hashtable))))

;;;###autoload
(defun my/goto-mark ()
  "Move back to mark without enabling transient mode."
  (interactive)
  (set-mark-command 4))

(defun my/hms-to-dec (lat-lon &optional allow-neg)
  "Convert latitude and logitude LAT-LON into two decimal values.
A latitude and longitude consists of three (3) components: degrees,
minutes, and seconds. All are floating point values but they have
different suffixes. Degrees end with `°', minutes end with `\'' and
seconds end with `\"' followed by a direction indicator: `N/S' for
latitude and `E/W' for longitude. If ALLOW-NEG is not nil, then
direction indicators are not present; instead the sign of the degrees
value indicates the direction.

Examples:
- (hms-to-dec \"37°26'36.42\"N 06°15'14.28\"W\") -> (37.44345 -6.25396666667).
- (hms-to-dec \"37°26'36.42\" -06°15'14.28\"\", t) -> (37.44345 -6.25396666667)."
  (let* ((args-len (if allow-neg 3 4))
         (args-list (seq-partition (split-string lat-lon "[°'\" ]" t) args-len))
         (len-list (mapcar 'length args-list)))
    (when (or (/= (length len-list) 2)
              (any (lambda (len) (/= len args-len)) len-list))
      (error "Malformed lat-lon value %s" lat-lon))
    (mapcar (lambda (args)
              (seq-let (h m s d) args
                (string-to-number (calc-eval (format "deg(%s@ %s' %s\")*%d" h m s
                                                     (if (member d '("S" "W")) -1 1))))))
            args-list)))

;;;###autoload
(defmacro my/hook (name &rest code)
  "Create a custom hook with NAME and CODE.
Returns NAME as a function symbol.

TODO: intent was to use this in a `:hook' feature of `use-package', but
this does not work right now, and I suspect it is due to the internal
machinery of `use-package'."
  `(progn
     (defun ,name ()
       "Custom hook."
       ,@code)
     (function ,name)))

;;;###autoload
(defun my/indent-buffer ()
  "Reindent the whole buffer."
  (interactive)
  (indent-region (point-min) (point-max) nil))

;;;###autoload
(defun my/is-valid-directory (dir)
  "Check if DIR is valid, returning it if so or nil if not.
Note that `file-directory-p' returns t if the (string) length of DIR is
zero (0), so we detect that and report that as false."
  (and (> (length dir) 0)
       (file-directory-p dir)
       dir))

(autoload 'global-ligature-mode "ligature")
(autoload 'ligature-set-ligatures "ligature")

(defun my/launch-ssh-emacs (host)
  "Launch X11 Emacs on remote HOST."
  (interactive)
  (message "Starting Emacs on %s..." host)
  (start-process
   (concat "ssh-" host)
   (concat " *ssh-" host "*")
   "/usr/bin/ssh"
   "-Y"
   host
   "exec /opt/homebrew/bin/emacs"))

;;;###autoload
(defun my/ligature-initialize ()
  "Custom ligature init."
  (ligature-set-ligatures
   'prog-mode
   '("|||>" "<|||" "<==>" "<!--" "####" "~~>" "***" "||=" "||>"
     ":::" "::=" "=:=" "===" "==>" "=!=" "=>>" "=<<" "=/=" "!=="
     "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<"
     "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
     "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###" "#_(" "..<"
     "..." "+++" "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~="
     "~>" "~-" "**" "*>" "*/" "||" "|}" "|]" "|=" "|>" "|-" "{|"
     "[|" "]#" "::" ":=" ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:"
     ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:"
     "<$" "<=" "<>" "<-" "<<" "<+" "</" "#{" "#[" "#:" "#=" "#!"
     "##" "#(" "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:"
     "?=" "?." "??" ";;" "/*" "/=" "/>" "//" "__" "~~" "(*" "*)"
     "\\\\" "://" "www"))
  (global-ligature-mode t))

(autoload 'magit-status-setup-buffer "magit-status")
(autoload 'my/init-files "my-env")

;;;###autoload
(defun my/magit-init-files ()
  "Show magit buffer for `init-files' repo."
  (interactive)
  (magit-status-setup-buffer (my/init-files)))

(autoload 'marginalia-mode "marginalia")
(autoload 'nerd-icons-completion-mode "nerd-icons-completion")
(autoload 'nerd-icons-completion-marginalia-setup "nerd-icons-completion")

;;;###autoload
(defun my/marginalia-initialize ()
  "Custom marginalia init."
  (marginalia-mode 1)
  (nerd-icons-completion-marginalia-setup))

;;;###autoload
(defun my/mark-line (&optional arg)
  "Blah blah ARG blah."
  (interactive "p")
  (unless mark-active
    (beginning-of-line)
    (push-mark)
    (setq mark-active t))
  (forward-line arg))

;;;###autoload
(defun my/matching-paren ()
  "When point is on a paren-type character, jump to its twin.
If just after closing paren move to it and then jump."
  (interactive)
  (cond ((looking-at " ?[[({]" t)
	 (forward-sexp 1)
	 (forward-char -1))
	((or (looking-at "[]})]" t)
             (save-excursion            ; check one character back
               (forward-char -1)
               (looking-at "[]})]" t)))
	 (forward-char 1)
	 (forward-sexp -1))
	(t
	 nil)))

(autoload 'nerd-icons-corfu-formatter "nerd-icons-corfu")

;;;###autoload
(defun my/nerd-icons-corfu-initialize ()
  "Custom nerd-icons-corfu init."
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(autoload 'popper-mode "popper")
(autoload 'popper-echo-mode "popper-echo")

;;;###autoload
(defun my/popper-initialize ()
  "Custom popper init."
  (popper-mode)
  (popper-echo-mode))

;;;###autoload
(defun my/reload-buffer ()
  "Reload the current buffer from disk.
Checks to see if buffer needs saving, aborting the reload if changes not saved.
Useful for Elisp content or changes to mode settings."
  (interactive)
  (let ((filename (buffer-file-name)))
    (when (and (not buffer-read-only)
               filename
               (or (not (buffer-modified-p))
                   (and (string= "yes" (read-answer "Save changes? "
                                                    '(("yes" ?y "save buffer")
                                                      ("quit" ?q "abort"))))
                        (progn (save-buffer) t))))
      (find-alternate-file filename)
      (message "Reloaded."))))

;;;###autoload
(defun my/remove-all-text-properties ()
  "Remove all text properties from the current buffer."
  (interactive)
  (let* ((inhibit-read-only t)
         (start (or (region-beginning) (point-min)))
         (end (or (region-end) (point-max))))
    (set-text-properties start end nil)))

;;;###autoload
(defun my/replace-region-with-calc-eval (start end)
  "Treat text in range START END as calc expression.
Replace selection with evaluation result."
  (interactive "r")
  (when (and start end)
    (let* ((eq (buffer-substring-no-properties start end))
           (result (calc-eval eq)))
      (if (stringp result)
          (replace-region-contents start end result)
        (message "%s" (cadr result))))))

;;;###autoload
(defun my/set-mark-no-activate ()
  "Push `point' to `mark-ring' but does not activate the region."
  (interactive)
  (push-mark (point) t nil))

;;;###autoload
(defun my/sort-lines-by-integer-key (pattern &optional direction)
  "Sort lines by an integer value that is found via PATTERN in a line.
The sort is in increasing numerical order if DIRECTION is nil; otherwise
it is in descending order."
  (save-excursion
    (save-restriction
      (narrow-to-region (region-beginning) (region-end))
      (goto-char (point-min))
      (let ((inhibit-field-text-motion t))
        (sort-subr direction
                   #'forward-line       ; NEXTRECFUN
                   #'end-of-line        ; ENDRECFUN
                   (lambda ()                ; STARTKEYFUN -- returns numeric key
                     (when (looking-at pattern)
                       (string-to-number (match-string 0))))
                   nil                  ; ENDKEYFUN
                   nil)))))             ; PREDICATE

;;;###autoload
(defun my/sort-lines-by-leading-integer (arg)
  "Sort lines in current region by extracting integer values from start of line.
If ARG is not nil, sort in descending order.
Nothing fancy about parsing, it just matches any number at the beginning of
the line, ignoring any whitespace characters. If that fails, then the sort
will treat the whole line as a value to compare against."
  (interactive "P")
  (my/sort-lines-by-integer-key "^\\s *[0-9]+" arg))

;;;###autoload
(defun my/trusted-content-p (original-response)
  "Advice for `trusted-content-p' to trust the `*scratch*' buffer.
Honors ORIGINAL-RESPONSE when not nil and then checks the buffer's name
if it is `*scratch*'. This is a loosening of security but the risk is
very small for me, and it remove the obnoxious message at startup about
the buffer having untrusted content."
  (or original-response
      (buffer-name "*scratch*")))

(autoload 'ultra-scroll-mode "ultra-scroll")

;;;###autoload
(defun my/ultra-scroll-initialize ()
  "Custom `ultra-scroll' init."
  (setq scroll-conservatively 3
        scroll-margin 0)
  (ultra-scroll-mode 1))

(provide 'my-functions)

;;; my-functions.el ends here.
