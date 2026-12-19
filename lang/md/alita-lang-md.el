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

(defun alita-md--open-reader (file)
  (alita-md--start)
  (alita-obsidian-open file))

(defun alita-md--route (display)
  "Build advice for a user visit with optional alternate DISPLAY function."
  (lambda (visit file &optional wildcards)
    (if-let* ((path (and (called-interactively-p 'any)
                         (alita-md--reader-file file wildcards))))
        (if display
            (funcall display (save-window-excursion (alita-md--open-reader path)))
          (alita-md--open-reader path))
      (funcall visit file wildcards))))

(defvar argi)
(defun alita-md--command-line (&optional switch)
  "Handle a positional Vault note or an explicit file SWITCH."
  (let ((name (if switch (or (pop command-line-args-left)
                             (error "Missing file for %s" switch))
                argi)))
    (when (and (stringp name) (or switch (not (string-prefix-p "-" name))))
      (let* ((file (expand-file-name (command-line-normalize-file-name name)
                                     command-line-default-directory))
             (path (alita-md--reader-file file)))
        (when (or switch path)
          (setq inhibit-startup-screen t)
          (if path (alita-md--open-reader path) (find-file file)))))))

(dolist (entry '((find-file)
                 (find-file-other-window . switch-to-buffer-other-window)
                 (find-file-other-frame . switch-to-buffer-other-frame)))
  (advice-add (car entry) :around (alita-md--route (cdr entry))
              '((name . alita-md--route))))

(add-hook 'command-line-functions #'alita-md--command-line)
(dolist (switch '("-visit" "-file" "-find-file"))
  (add-to-list 'command-switch-alist (cons switch #'alita-md--command-line) t))
(provide 'alita-lang-md)
