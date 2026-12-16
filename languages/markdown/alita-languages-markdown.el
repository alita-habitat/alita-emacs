;;; alita-languages-markdown.el --- Markdown editing -*- lexical-binding: t; -*-

(defun markdown-mode-dark-theme ()
  "Apply a dark palette to the current Markdown buffer."
  (dolist (face '((markdown-header-face-1 . "#e7b77c")
                  (markdown-header-face-2 . "#8bc8c0")
                  (markdown-header-face-3 . "#a99ac0")
                  (markdown-link-face . "#f18e73")
                  (markdown-url-face . "#f18e73")
                  (markdown-inline-code-face . "#a7cf8b")))
    (face-remap-add-relative (car face) :foreground (cdr face))))

(use-package markdown-mode
  :mode ("\\.md\\'" . markdown-mode)
  :hook (markdown-mode . markdown-mode-dark-theme)
  :custom
  (markdown-fontify-code-blocks-natively t))

(use-package alita-languages-markdown-obsidian
  :load-path "languages/markdown"
  :after markdown-mode)

(use-package alita-languages-markdown-lsp
  :load-path "languages/markdown"
  :after markdown-mode)

(use-package alita-languages-markdown-xref
  :load-path "languages/markdown"
  :after (markdown-mode alita-languages-markdown-obsidian alita-languages-markdown-lsp))

(use-package alita-languages-markdown-performance
  :load-path "languages/markdown"
  :after markdown-mode)

(provide 'alita-languages-markdown)
