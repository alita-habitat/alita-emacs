;;; alita-lang-md-shared-vault.el --- Vault detection -*- lexical-binding: t; -*-

(defun alita-md-vault-root (file)
  "Return the absolute directory of FILE's nearest local Vault, or nil."
  (unless (file-remote-p file)
    (let ((locate-dominating-stop-dir-regexp "\\`\\'"))
      (when-let* ((root (locate-dominating-file
                         (file-name-directory (expand-file-name file))
                         (lambda (dir)
                           (file-directory-p (expand-file-name ".obsidian" dir))))))
        (expand-file-name root)))))

(provide 'alita-lang-md-shared-vault)
