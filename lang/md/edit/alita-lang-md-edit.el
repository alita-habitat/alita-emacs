;;; alita-lang-md-edit.el --- Markdown editing -*- lexical-binding: t; -*-

(defun markdown-mode-dark-theme ()
  "Apply a dark palette to the current Markdown buffer."
  (dolist (face '((markdown-header-face-1 . "#e7b77c")
                  (markdown-header-face-2 . "#8bc8c0")
                  (markdown-header-face-3 . "#a99ac0")
                  (markdown-link-face . "#f18e73")
                  (markdown-url-face . "#f18e73")
                  (markdown-inline-code-face . "#a7cf8b")))
    (face-remap-add-relative (car face) :foreground (cdr face))))

(require 'alita-lang-md-edit-obsidian)
(require 'alita-lang-md-edit-lsp)
(require 'alita-lang-md-edit-xref)
(require 'alita-lang-md-edit-performance)

(setq markdown-fontify-code-blocks-natively t)
(add-hook 'markdown-mode-hook #'markdown-mode-dark-theme)

(provide 'alita-lang-md-edit)
