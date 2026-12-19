;;; alita-lang-md-shared-link.el --- Local Markdown link paths -*- lexical-binding: t; -*-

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

(defun alita-md-link--nearest (root dir names)
  "Find NAMES by suffix under ROOT, preferring the closest tree to DIR."
  (let ((regexp (concat (regexp-opt (mapcar #'file-name-nondirectory names)) "\\'"))
        previous found)
    (while (and dir (string-prefix-p root dir) (not found))
      (setq found
            (seq-find
             (lambda (path)
               (and (file-in-directory-p path root) (file-regular-p path)
                    (seq-some (lambda (name) (string-suffix-p (concat "/" name) path))
                              names)))
             (directory-files-recursively
              dir regexp nil
              (lambda (sub)
                (and (not (file-symlink-p sub))
                     (not (string-prefix-p "." (file-name-nondirectory sub)))
                     (not (equal (file-name-as-directory sub) previous))))))
            previous dir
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
                    (unless direct-only (alita-md-link--nearest root dir names)))))))))))

(provide 'alita-lang-md-shared-link)
;;; alita-lang-md-shared-link.el ends here
