;;; alita-languages-markdown-obsidian.el --- Obsidian wiki links -*- lexical-binding: t; -*-

(require 'seq)
(require 'subr-x)

(defvar obsidian-markdown-following-link nil)
(defvar-local obsidian-markdown-buffer-p nil
  "Whether this Markdown buffer visits a file inside an Obsidian Vault.")

(defun obsidian-markdown-detect-buffer ()
  "Record Vault membership for the current Markdown buffer."
  (setq obsidian-markdown-buffer-p
        (and buffer-file-name
             (let ((locate-dominating-stop-dir-regexp "\\`\\'"))
               (locate-dominating-file
                (file-name-directory buffer-file-name)
                (lambda (directory)
                  (file-directory-p (expand-file-name ".obsidian" directory)))))
             t)))

(defun obsidian-markdown-follow-wiki-link (follow name &optional other)
  "Use the Vault opener for NAME or delegate to the original FOLLOW."
  (if obsidian-markdown-buffer-p
      (obsidian-markdown-open-wiki-link name other)
    (funcall follow name other)))

(defun obsidian-markdown--wiki-link-file (name)
  "Resolve wiki link NAME to a file path in the Vault, or nil."
  (when buffer-file-name
    (let* ((default-directory (file-name-directory buffer-file-name))
           (obsidian-markdown-following-link t))
      (expand-file-name (markdown-convert-wiki-link-to-filename name)))))

(defun obsidian-markdown-open-wiki-link (name other)
  "Open wiki link NAME using the target file's normal major mode.
When OTHER is non-nil, switch to the next window before opening it."
  (unless buffer-file-name
    (user-error "Must be visiting a file"))
  (let ((filename (obsidian-markdown--wiki-link-file name)))
    (unless (file-exists-p filename)
      (user-error "Wiki link target not found: %s" name))
    (when other
      (other-window 1))
    (find-file filename)))

(defun obsidian-markdown-find-wiki-link (directory filename skip-current)
  "Look for FILENAME from DIRECTORY up to the Vault root.
When SKIP-CURRENT is non-nil, the native resolver already searched
the starting subtree for FILENAME."
  (let* ((suffix (concat "/" (string-remove-prefix "./" filename)))
         (regexp (concat "\\`" (regexp-quote (file-name-nondirectory filename)) "\\'"))
         previous
         found)
    (while (and directory (not found))
      (unless (and skip-current (not previous))
        (setq found
              (seq-find
               (lambda (candidate) (string-suffix-p suffix candidate))
               (directory-files-recursively
                directory regexp nil
                (lambda (subdirectory)
                  (not (equal (file-name-as-directory subdirectory) previous)))))))
      (let ((parent (file-name-directory (directory-file-name directory))))
        (setq previous directory
              directory (unless (or found (equal directory parent)
                                    (file-directory-p
                                     (expand-file-name ".obsidian" directory)))
                          parent))))
    found))

(defun obsidian-markdown-resolve-wiki-link (resolve name)
  "Use RESOLVE for NAME, then try the Vault fallback when following a link."
  (let ((filename (funcall resolve name)))
    (or (when (and obsidian-markdown-following-link buffer-file-name)
          (save-match-data
            (let ((directory (file-name-directory buffer-file-name)))
              (unless (file-exists-p (expand-file-name filename directory))
                (let* ((target (if (file-name-extension name) name filename))
                       (local-path (expand-file-name target directory)))
                  (if (file-regular-p local-path)
                      local-path
                    (obsidian-markdown-find-wiki-link
                     directory target
                     (and (equal target filename)
                          (equal filename (file-name-nondirectory filename))
                          (memq 'sub-directories markdown-wiki-link-search-type)))))))))
        filename)))

(defun obsidian-markdown--url-file (url)
  "Resolve a Markdown URL to a local file, or nil."
  (when (and (stringp url)
             (not (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" url))
             (not (string-prefix-p "#" url))
             buffer-file-name)
    (let ((file (expand-file-name (car (split-string url "#"))
                                  (file-name-directory buffer-file-name))))
      (when (file-exists-p file) file))))

(defun obsidian-markdown-link-location-at-point ()
  "Return (FILE . LINE) for the link at point, or nil."
  (cond
   ((markdown-wiki-link-p)
    (let ((file (obsidian-markdown--wiki-link-file (markdown-wiki-link-link))))
      (when (and file (file-exists-p file))
        (cons file 1))))
   ((markdown-link-p)
    (let ((url (nth 3 (markdown-link-at-pos (point)))))
      (when-let* ((file (obsidian-markdown--url-file url)))
        (cons file 1))))))

(add-hook 'markdown-mode-hook #'obsidian-markdown-detect-buffer)

(with-eval-after-load 'markdown-mode
  (setq markdown-enable-wiki-links t
        markdown-wiki-link-alias-first nil
        markdown-wiki-link-search-type '(sub-directories)
        markdown-link-space-sub-char " ")
  (advice-add 'markdown-follow-wiki-link :around #'obsidian-markdown-follow-wiki-link)
  (advice-add 'markdown-convert-wiki-link-to-filename
              :around #'obsidian-markdown-resolve-wiki-link))

(provide 'alita-languages-markdown-obsidian)
