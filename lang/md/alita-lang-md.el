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

(defvar alita-md--editing nil)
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
  (let ((alita-md--editing t))
    (find-file file)))

(defun alita-md--read ()
  "Switch the current Vault source to its reader."
  (interactive)
  (unless (and buffer-file-name (alita-md-vault-root buffer-file-name))
    (user-error "This file is outside an Obsidian Vault"))
  (alita-obsidian-open buffer-file-name))

(with-eval-after-load 'markdown-mode
  (require 'alita-lang-md-edit)
  (define-key markdown-mode-map (kbd "C-c C-r") #'alita-md--read))

(defun alita-md--route (visit file &optional nowarn raw wildcards)
  "Route local Markdown before VISIT creates a source buffer."
  (if (or raw
          (not (member (downcase (or (file-name-extension file) "")) '("md" "markdown")))
          (file-remote-p file)
          (and wildcards (string-match-p "[[*?]" file))
          (file-directory-p file))
      (funcall visit file nowarn raw wildcards)
    (alita-md--start)
    (if (and (not alita-md--editing) (file-regular-p file)
             (alita-md-vault-root file) (alita-md--reader-available-p))
        ;; Preserve find-file-noselect's window contract even for interactive openers.
        (save-window-excursion
          (let ((result (alita-obsidian-open (expand-file-name file))))
            (if (bufferp result) result (current-buffer))))
      (funcall visit file nowarn raw wildcards))))

(advice-add 'find-file-noselect :around #'alita-md--route)
(provide 'alita-lang-md)
