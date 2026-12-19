;;; alita-lang-md-shared-link.el --- Local Markdown link paths -*- lexical-binding: t; -*-

(require 'generator)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(declare-function alita-md-vault-root "alita-lang-md-shared-vault" (file))

(defun alita-md-link--decode (text)
  (decode-coding-string (url-unhex-string (encode-coding-string text 'utf-8)) 'utf-8))

(defun alita-md-link-parts (target)
  "Return decoded (PATH . ANCHOR) for a raw TARGET, excluding display text."
  (let* ((raw (string-trim target "\\(?:!?\\[\\[\\|<\\)" "\\(?:\\]\\]\\|>\\)"))
         (link (string-trim (car (split-string raw "|"))))
         (hash (string-search "#" link)))
    (cons (alita-md-link--decode (substring link 0 hash))
          (when (and hash (< (1+ hash) (length link)))
            (alita-md-link--decode (substring link (1+ hash)))))))

(defun alita-md-resource-file (file root extensions)
  "Return FILE only for a regular resource of EXTENSIONS within ROOT.
Check the actual target on every use, including after symlink changes."
  (when (and file root (not (file-remote-p file))
             (file-in-directory-p file root)
             (member (downcase (or (file-name-extension (file-truename file)) "")) extensions)
             (file-regular-p file))
    file))

(defun alita-md-resolve-resource (target source root extensions &optional direct-only)
  "Resolve automatic TARGET from SOURCE, confined to the host ROOT.
DIRECT-ONLY avoids recursive searches for missing resources during polling."
  (when (and root (file-in-directory-p source root))
    (alita-md-resource-file (if direct-only
                                (alita-md-resolve-link target source root t)
                              (alita-md-resolve-link target source root))
                            root extensions)))

(defvar alita-md-link-index-function nil
  "Optional function returning a basename index for the requested vault root.")

(defun alita-md-link--subdir-p (dir)
  (and (not (string-prefix-p "." (file-name-nondirectory dir)))
       (not (file-symlink-p dir))))

(defun alita-md-link--key (path)
  ;; Keep extensionless and .md candidates in a single traversal order.
  (string-remove-suffix ".md" (file-name-nondirectory path)))

(iter-defun alita-md-link-build-index (dir index)
  "Populate INDEX under DIR, yielding between entries.
Visit files before subdirectories in reverse order so pushing candidates
reproduces the depth-first order of `directory-files-recursively'."
  (let (dirs)
    (dolist (path (nreverse (condition-case nil
                                (directory-files dir t directory-files-no-dot-files-regexp)
                              (file-error nil))))
      (iter-yield nil)
      (if (file-directory-p path)
          (when (alita-md-link--subdir-p path)
            (push (file-name-as-directory path) dirs))
        (push path (gethash (alita-md-link--key path) index))))
    ;; Native recursion sorts directory names with their trailing slash,
    ;; so "a-b/" precedes "a/".  Visit in reverse because we push files.
    (dolist (directory (sort dirs #'string>))
      (let ((sub (directory-file-name directory)))
        (iter-yield nil)
        (when (alita-md-link--subdir-p sub)
          (iter-yield-from (alita-md-link-build-index sub index)))))))

(defun alita-md-link-nearest (root dir names &optional skip-current)
  "Find NAMES by suffix under ROOT, preferring the closest tree to DIR.
SKIP-CURRENT excludes the subtree already searched by a native resolver."
  (let* ((bases (mapcar #'file-name-nondirectory names))
         (index (and alita-md-link-index-function
                     (funcall alita-md-link-index-function root)))
         (paths (when index (gethash (alita-md-link--key (car bases)) index)))
         (regexp (concat (regexp-opt bases) "\\'"))
         previous found)
    (while (and dir (string-prefix-p root dir) (not found))
      (unless (and skip-current (not previous))
        (setq found
              (seq-find
               (lambda (path)
                 (and (string-prefix-p dir path)
                      (not (and previous (string-prefix-p previous path)))
                      (seq-some (lambda (name) (string-suffix-p (concat "/" name) path))
                                names)
                      (file-in-directory-p path root) (file-regular-p path)))
               (if index paths
                 (directory-files-recursively
                  dir regexp nil
                  (lambda (sub)
                    (and (alita-md-link--subdir-p sub)
                         (not (equal (file-name-as-directory sub) previous)))))))))
      (setq previous dir
            dir (unless (equal root dir)
                  (file-name-directory (directory-file-name dir)))))
    found))

(defun alita-md-resolve-link (target source &optional restrict-root direct-only)
  "Resolve local TARGET relative to SOURCE, returning a file without anchor.
With DIRECT-ONLY, check only the source directory and vault root.
With RESTRICT-ROOT, check containment before probing any file.
Explicit relative paths never fall back to another same-named note."
  (when (and (stringp target) source (not (string-empty-p target)))
    (save-match-data
      (let* ((parts (alita-md-link-parts target))
             (path (car parts))
             (dir (file-name-directory (expand-file-name source)))
             (vault (or restrict-root (alita-md-vault-root source)))
             (eligible (lambda (file)
                         (and (or (not restrict-root)
                                  (and (not (file-remote-p file))
                                       (file-in-directory-p file restrict-root)))
                              (file-regular-p file))))
             (root (and vault (file-name-as-directory (expand-file-name vault))))
             (names (if (string-suffix-p ".md" path t) (list path)
                      (list path (concat path ".md")))))
        (cond
         ((string-empty-p path) (and (cdr parts)
                                     (expand-file-name source)))
         ((or (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" path)
              (file-remote-p path)) nil)
         (t
          (or (seq-find eligible
                        (mapcar (lambda (name) (expand-file-name name dir)) names))
              (when (and root (string-prefix-p root dir)
                         (not (file-name-absolute-p path))
                         (not (string-match-p "\\`\\.\\.?/" path)))
                (or (and (or direct-only (file-name-directory path))
                         (seq-find eligible
                                   (mapcar (lambda (name) (expand-file-name name root))
                                           names)))
                    (unless direct-only (alita-md-link-nearest root dir names)))))))))))

(provide 'alita-lang-md-shared-link)
;;; alita-lang-md-shared-link.el ends here
