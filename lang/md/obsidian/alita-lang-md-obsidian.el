;;; alita-lang-md-obsidian.el --- Obsidian reader commands -*- lexical-binding: t; -*-
(require 'alita-lang-md-obsidian-mode)

(defun alita-obsidian-start ()
  "Start the resident parser."
  (interactive)
  (alita-obsidian-mode-start))

(defun alita-obsidian-open (file)
  "Display FILE in a dedicated reader and return its buffer."
  (interactive (list (or buffer-file-name (alita-obsidian-mode-current-file)
                         (read-file-name "Read note: "))))
  (alita-obsidian-mode-open (expand-file-name file)))

(provide 'alita-lang-md-obsidian)
