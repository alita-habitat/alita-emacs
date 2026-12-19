;;; alita-lang-md.el --- Markdown file routing -*- lexical-binding: t; -*-

(let ((root (file-name-directory (or (locate-library "alita-lang-md") load-file-name))))
  (dolist (dir '("edit" "shared" "obsidian" "obsidian/mode" "obsidian/navigation"
                 "obsidian/render" "obsidian/document" "obsidian/service" "obsidian/process"))
    (add-to-list 'load-path (expand-file-name dir root))))

(require 'alita-lang-md-shared-vault)
(autoload 'alita-obsidian-open "alita-lang-md-obsidian" nil t)
(autoload 'alita-obsidian-start "alita-lang-md-obsidian" nil t)
(autoload 'markdown-mode "markdown-mode" nil t)
(add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-mode))

(defvar alita-md--started nil)

(defun alita-md--reader-available-p ()
  (or (not (autoloadp (symbol-function 'alita-obsidian-open)))
      (locate-library "alita-lang-md-obsidian")))

(defun alita-md--start ()
  (when (and (not alita-md--started) (alita-md--reader-available-p))
    (setq alita-md--started t)
    (condition-case err
        (alita-obsidian-start)
      (error (setq alita-md--started nil)
             (message "Obsidian startup: %s" (error-message-string err))))))

(defun alita-md-edit (file)
  "Visit FILE as editable Markdown, reusing any unsaved source buffer."
  (interactive "fMarkdown file: ")
  (find-file file))

(defun alita-md--read ()
  "Switch the current Vault source to its reader."
  (interactive)
  (unless (and buffer-file-name (alita-md-vault-root buffer-file-name))
    (user-error "This file is outside an Obsidian Vault"))
  (alita-obsidian-open buffer-file-name))

(defun alita-md--start-for-source ()
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (alita-md--start)))

(add-hook 'markdown-mode-hook #'alita-md--start-for-source)

(with-eval-after-load 'markdown-mode
  (require 'alita-lang-md-edit)
  (define-key markdown-mode-map (kbd "C-c C-r") #'alita-md--read))

(defun alita-md--reader-file (file &optional wildcards)
  "Return the absolute path for a direct reader visit, or nil."
  (when (and (member (downcase (or (file-name-extension file) "")) '("md" "markdown"))
             (not (file-remote-p file))
             (not (and wildcards (string-match-p "[[*?]" file)))
             (file-regular-p file)
             (alita-md-vault-root file)
             (alita-md--reader-available-p))
    (expand-file-name file)))

(declare-function recentf-add-file "recentf" (filename))

(defun alita-md--open-reader (file)
  (alita-md--start)
  (prog1 (alita-obsidian-open file)
    ;; A reader has no buffer-file-name for recentf's find-file hook.
    (when (bound-and-true-p recentf-mode)
      (recentf-add-file file))))

(defvar alita-md--visit-target nil
  "File selected by a UI callback that calls find-file noninteractively.")

(defun alita-md--tree-visit (open widget &rest args)
  "Keep the tree's editor selection and sidebar behavior around OPEN."
  (let ((alita-md--visit-target (widget-get widget :path)))
    (apply open widget args)))

(defun alita-md--herdr-visit (open app payload)
  "Mark only a file selected by Herdr's open command."
  (let ((alita-md--visit-target (and (eq (plist-get payload :kind) 'file)
                                     (plist-get payload :path))))
    (funcall open app payload)))

(defun alita-md-reader-file (&optional buffer)
  "Return the note displayed by a reader BUFFER without visiting its source."
  (with-current-buffer (or buffer (current-buffer))
    (and (fboundp 'alita-obsidian-current-file)
         (alita-obsidian-current-file))))

(defun alita-md--tree-editor-file (original frame)
  "Let the tree follow a reader without setting its buffer-file-name."
  (or (funcall original frame)
      (let ((window (frame-selected-window frame)))
        (unless (window-parameter window 'window-side)
          (alita-md-reader-file (window-buffer window))))))

(with-eval-after-load 'alita-file-tree
  (advice-add 'alita-file-tree-open-file :around #'alita-md--tree-visit)
  (advice-add 'alita-file-tree-editor-file :around #'alita-md--tree-editor-file))

(with-eval-after-load 'herdr-app
  (advice-add 'herdr-app--command-effect-open-file :around #'alita-md--herdr-visit))

(defun alita-md--route (display &optional primary)
  "Build advice for a user visit with optional alternate DISPLAY function.
PRIMARY enables plugin callbacks for the plain find-file command."
  (lambda (visit file &optional wildcards)
    (let* ((selected (and primary (equal file alita-md--visit-target)))
           (alita-md--visit-target nil)
           (path (and (or selected (called-interactively-p 'any))
                      (alita-md--reader-file file wildcards))))
      (if path
          (if display
              (funcall display (save-window-excursion (alita-md--open-reader path)))
            (alita-md--open-reader path))
        (funcall visit file wildcards)))))

(defun alita-md--dired-visit (visit command file)
  "Keep Dired's bindings while making its file visit a user command."
  (funcall visit (if (memq command '(find-file find-file-other-window find-file-other-frame))
                     (lambda (name) (funcall-interactively command name))
                   command)
           file))

(declare-function dired-get-file-for-visit "dired" ())

(defun alita-md--dired-display (display)
  "Preview a Vault note without selecting its window."
  (if-let* ((path (and (called-interactively-p 'any)
                       (alita-md--reader-file (dired-get-file-for-visit)))))
      (display-buffer (save-window-excursion (alita-md--open-reader path)) t)
    (funcall display)))

(with-eval-after-load 'dired
  (advice-add 'dired-display-file :around #'alita-md--dired-display)
  (advice-add 'dired--find-file :around #'alita-md--dired-visit))

(defvar argi)

(defun alita-md--command-position ()
  "Recover the +LINE[:COLUMN] preceding this file for asynchronous rendering."
  (let* ((tail (last command-line-args (+ 3 (length command-line-args-left))))
         (prefix (if (member (cadr tail) '("--visit" "--file" "--find-file"
                                          "-visit" "-file" "-find-file"))
                     (car tail) (cadr tail))))
    (when (and prefix (string-match "\\`[+]\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\'" prefix))
      (cons (string-to-number (match-string 1 prefix))
            (string-to-number (or (match-string 2 prefix) "0"))))))

(defun alita-md--command-visit (visit file &rest args)
  "Return a reader only for command-line-1's own file argument.
Leave display, file history and consumption of line options to Emacs."
  (if (and (bound-and-true-p argi)
           (eq (cadr (backtrace-frame 1 'find-file-noselect)) 'command-line-1)
           (alita-md--reader-file file))
      (save-window-excursion
        (alita-md--start)
        (alita-obsidian-open file (alita-md--command-position)))
    (apply visit file args)))

(advice-add 'find-file-noselect :around #'alita-md--command-visit)
(add-hook 'emacs-startup-hook
          (lambda () (advice-remove 'find-file-noselect #'alita-md--command-visit)))

(dolist (entry '((find-file)
                 (find-file-read-only)
                 (find-file-read-only-other-window . switch-to-buffer-other-window)
                 (find-file-read-only-other-frame . switch-to-buffer-other-frame)
                 (find-file-other-window . switch-to-buffer-other-window)
                 (find-file-other-frame . switch-to-buffer-other-frame)))
  (advice-add (car entry) :around (alita-md--route (cdr entry) (eq (car entry) 'find-file))
              '((name . alita-md--route))))

(provide 'alita-lang-md)
