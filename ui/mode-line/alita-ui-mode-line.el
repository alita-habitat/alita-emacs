;;; alita-ui-mode-line.el --- Mode Line Config -*- lexical-binding: t; -*-

(defvar ui-mode-line--original nil)
(define-minor-mode ui-mode-line-mode
  "Show file status and cursor position in the mode line."
  :global t :group 'mode-line
  (if ui-mode-line-mode
      (progn
        (unless ui-mode-line--original
          (setq ui-mode-line--original (default-value 'mode-line-format)))
        (setq-default mode-line-format
                      '("  " (:eval (cond ((derived-mode-p 'ui-dashboard-mode) "Home")
                                          ((derived-mode-p 'alita-file-tree-mode) "Files")
                                          (t "%b")))
                        (:eval (when (and buffer-file-name (buffer-modified-p)) "  ● Unsaved"))
                        mode-line-format-right-align
                        (:eval (cond ((derived-mode-p 'ui-dashboard-mode) "Emacs  ")
                                     ((derived-mode-p 'alita-file-tree-mode) "M-k M-b  ")
                                     (t '(" " mode-name "   Line %l  Col %C  ")))))))
    (setq-default mode-line-format ui-mode-line--original)
    (setq ui-mode-line--original nil))
  (force-mode-line-update t))

(provide 'alita-ui-mode-line)
