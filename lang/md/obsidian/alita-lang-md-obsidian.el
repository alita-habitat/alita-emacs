;;; alita-lang-md-obsidian.el --- Obsidian reader commands -*- lexical-binding: t; -*-
(require 'alita-lang-md-obsidian-mode)

(defun alita-obsidian-start ()
  "Start the resident parser."
  (interactive)
  (alita-obsidian-mode-start))

(defun alita-obsidian-current-file ()
  "Return the current reader's path, or nil outside a reader."
  (alita-obsidian-mode-current-file))

(defun alita-obsidian-open (file &optional position)
  "Display FILE in a dedicated reader and return its buffer.
POSITION is an optional pair of one-based source line and column."
  (interactive (list (or buffer-file-name (alita-obsidian-mode-current-file)
                         (read-file-name "Read note: "))))
  (alita-obsidian-mode-open (expand-file-name file) position))

(provide 'alita-lang-md-obsidian)
