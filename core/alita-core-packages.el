;;; alita-core-packages.el --- Install missing ELPA packages -*- lexical-binding: t; -*-

(require 'seq)

(with-eval-after-load 'package
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
  (add-to-list 'package-archive-priorities '("melpa" . -1)))

(defun ensure-elpa--package-vc-entry-p (entry)
  "Return non-nil when ENTRY is a package-vc package description."
  (and (consp entry) (symbolp (car entry))))

(defun ensure-elpa--without-key (plist key)
  "Return PLIST without KEY and its value."
  (let (result)
    (while plist
      (unless (eq (car plist) key)
        (setq result
              (append result (list (car plist) (cadr plist)))))
      (setq plist (cddr plist)))
    result))

(defun ensure-elpa--install-package-vc (entry)
  "Install package-vc ENTRY using its `:rev' revision."
  (require 'package-vc)
  (let* ((name (car entry))
         (properties (cdr entry))
         (revision (plist-get properties :rev))
         (specification
          (cons name (ensure-elpa--without-key properties :rev))))
    (package-vc-install specification revision)))

(defun alita-core-packages--activate-installed (packages)
  "Activate eligible installed packages without reading archive catalogs.
Respect `package-load-list', including disabled local shadows.  Return
non-nil if every requested entry in PACKAGES is active and its library
is available.  Return nil when the fast path is unavailable or incomplete
so the caller can use normal initialization and install missing packages."
  (let ((cache (concat package-quickstart-file "c")))
    (when (and (not (bound-and-true-p package--initialized))
               (or (not package-quickstart)
                   (and (file-readable-p cache)
                        (not (file-newer-than-file-p package-user-dir cache)))))
      ;; With local shadows we cannot use the combined autoloads.  Emacs
      ;; can still activate the installed packages without reading archives.
      (unless (bound-and-true-p package--activated)
        (package-activate-all))
      (seq-every-p
       (lambda (entry)
         (let ((name (or (car-safe entry) entry)))
           (and (memq name package-activated-list)
                (locate-library (symbol-name name)))))
       packages))))

(defvar find-library-source-path)

(defun ensure-elpa--reload-installed-files (reload desc &rest args)
  ;; Emacs 31 mistakes its preloaded theme-loaddefs.el for the identically
  ;; named Ef file.  The latter needs palettes defined by individual themes.
  ;; During first installation only reload files actually loaded from Ef.
  (if (eq (package-desc-name desc) 'ef-themes)
      (let ((find-library-source-path (list (package-desc-dir desc))))
        (apply reload desc args))
    (apply reload desc args)))

(defun ensure-elpa-packages (packages)
  "Initialize package.el and install any missing PACKAGES.

Each item is either an ELPA package symbol or a package-vc descriptor:

  (PACKAGE :url URL :lisp-dir DIRECTORY :rev REVISION)

The package name remains a flat entry in the caller's package list."
  (unless (alita-core-packages--activate-installed packages)
    (require 'package)
    (unless package--initialized
      (package-initialize))
    (let* ((regular-packages (seq-filter #'symbolp packages))
           (package-vc-entries
            (seq-filter #'ensure-elpa--package-vc-entry-p packages))
           (missing (seq-remove #'package-installed-p regular-packages)))
      (when missing
        (condition-case err
            (package-refresh-contents)
          (error (display-warning 'package (error-message-string err))))
        (dolist (pkg missing)
          (condition-case err
              (if (eq pkg 'ef-themes)
                  (progn
                    (advice-add 'package--reload-previously-loaded :around
                                #'ensure-elpa--reload-installed-files)
                    (unwind-protect (package-install pkg t)
                      (advice-remove 'package--reload-previously-loaded
                                     #'ensure-elpa--reload-installed-files)))
                (package-install pkg t))
            (error (display-warning
                    'package
                    (format "Could not install %s: %s"
                            pkg (error-message-string err)))))))
      (dolist (entry package-vc-entries)
        (unless (package-installed-p (car entry))
          (condition-case err
              (ensure-elpa--install-package-vc entry)
            (error
             (display-warning
              'package
              (format "Could not install package-vc %s: %s"
                      (car entry) (error-message-string err))))))))
    (when package-quickstart
      (package-quickstart-refresh))))

(provide 'alita-core-packages)
