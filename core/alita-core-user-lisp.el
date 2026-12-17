;;; alita-core-user-lisp.el --- Local development plugins -*- lexical-binding: t; -*-

(require 'seq)

(defvar emacs-cache-directory)

(defun alita-user-lisp-entries (&optional config-directory)
  "Return (PACKAGE . SOURCE) entries under CONFIG-DIRECTORY's user-lisp."
  (let ((root (expand-file-name "user-lisp" (or config-directory
                                               user-emacs-directory))))
    (when (file-directory-p root)
      (delq nil
            (mapcar
             (lambda (path)
               (cond
                ((file-directory-p path)
                 (cons (intern (file-name-nondirectory path))
                       (directory-file-name (file-truename path))))
                ((file-symlink-p path)
                 (display-warning 'user-lisp
                                  (format "Local plugin link is unavailable: %s" path))
                 nil)))
             (directory-files root t directory-files-no-dot-files-regexp))))))

(defun alita-user-lisp-files (source)
  "Return Lisp source files under SOURCE, excluding tests and hidden paths."
  (directory-files-recursively
   source "\\(?:\\`\\|/\\)[^./][^/]*\\.el\\'" nil
   (lambda (directory)
     (let ((name (file-name-nondirectory directory)))
       (not (or (string-prefix-p "." name)
                (member name '("test" "tests"))))))))

(defun alita-user-lisp-directories (root files)
  "Return ROOT and the distinct directories containing FILES."
  (delete-dups
   (cons root (mapcar (lambda (file)
                        (directory-file-name (file-name-directory file)))
                      files))))

(defun alita-user-lisp-cache-path (entry files)
  "Return the cache directory for plugin ENTRY with the current source FILES.
Include file identity and metadata so edits, deletions and checkout switches
invalidate byte code and autoloads together."
  (when (bound-and-true-p emacs-cache-directory)
    (let ((identity
           (mapcar (lambda (file)
                     (let* ((target (file-symlink-p file))
                            (attrs (file-attributes (if target (file-truename file) file)
                                                    'integer)))
                       (list (if target (cons file target) file)
                             (file-attribute-modification-time attrs)
                             (file-attribute-status-change-time attrs)
                             (file-attribute-size attrs)
                             (file-attribute-inode-number attrs)
                             (file-attribute-device-number attrs))))
                   files)))
      (expand-file-name
       (format "local-lisp/%s/%s/%s" emacs-version (symbol-name (car entry))
               (secure-hash 'sha256 (prin1-to-string (cons (cdr entry) identity))))
       emacs-cache-directory))))

(defun alita-user-lisp-index (directory)
  "Name the autoload index in a plugin cache DIRECTORY."
  (expand-file-name ".autoloads.el" directory))

(defun alita-user-lisp-activate (entries &optional source-only)
  "Put local plugin ENTRIES before package.el directories.
Return the cached autoload indexes.  With SOURCE-ONLY, use only the
canonical source paths for the cache worker."
  (let (indexes)
    (dolist (entry (reverse entries))
      (let* ((root (cdr entry))
             (files (alita-user-lisp-files root))
             (source-dirs (alita-user-lisp-directories root files))
             (cache (unless source-only (alita-user-lisp-cache-path entry files)))
             (index (when cache (alita-user-lisp-index cache)))
             (directories source-dirs))
        (when (and index (file-readable-p index))
          (push index indexes)
          (setq directories
                (append (mapcar (lambda (dir)
                                  (if (equal dir root) cache
                                    (expand-file-name (file-relative-name dir root)
                                                      cache)))
                                source-dirs)
                        source-dirs)))
        (setq load-path (append directories
                                (seq-remove (lambda (directory)
                                              (member directory directories))
                                            load-path)))))
    indexes))

(defun alita-user-lisp-load-autoloads (indexes)
  "Load INDEXES after personal command autoloads are set."
  (dolist (index indexes)
    (load index 'noerror 'nomessage 'nosuffix)))

(defun alita-user-lisp-shadow-installed (entries)
  "Prevent installed copies of ENTRIES from contributing autoloads."
  (dolist (entry entries)
    (let ((package (car entry)))
      (when (seq-some
             (lambda (directory)
               (and (file-directory-p directory)
                    (directory-files
                     directory nil
                     (concat "\\`" (regexp-quote (symbol-name package))
                             "\\(?:-[0-9].*\\)?\\'"))))
             (cons package-user-dir package-directory-list))
        ;; Only a collision needs package.el's load-list settings.  The
        ;; ordinary quickstart path can activate packages without package.el.
        (require 'package)
        ;; Emacs can read an existing quickstart even when its flag is nil.
        ;; Use a separate path so startup cannot read the unfiltered index.
        (unless (string-suffix-p ".local-shadow" package-quickstart-file)
          (setq package-quickstart-file (concat package-quickstart-file ".local-shadow")))
        (setq package-quickstart nil
              package-load-list (cons (list package nil) package-load-list))))))

(defun alita-user-lisp--skip-stale-autoloads (prepare &optional just-activate file force)
  "Use our explicit startup paths and let manual preparation call PREPARE."
  (unless (and just-activate (null file) (null force))
    (funcall prepare just-activate file force)))

(provide 'alita-core-user-lisp)
