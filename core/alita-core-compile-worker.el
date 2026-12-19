;;; alita-core-compile-worker.el --- Unified cache worker -*- lexical-binding: t; -*-

;;; Commentary:

;; Rebuild the Alita cache from a throw-away batch Emacs.  The worker owns
;; three things:
;;
;;   1. the package quickstart index (`package-quickstart-file'),
;;   2. ELN files for the configuration, the local plugins,
;;      Ghostel and the packages that are loaded interactively,
;;   3. per-plugin byte code and autoload indexes,
;;   4. the advised `run-hooks' subr trampoline.
;;
;; Entries whose source has not changed are skipped.  Emacs ignores an
;; ELN whose source is newer, and this worker uses the same timestamp
;; check when rebuilding.  No generated file is written into the Vault,
;; an existing entry is only replaced after its replacement compiled,
;; and a lock directory keeps two Emacsen from building the same cache
;; at once.

;;; Code:

;; This worker is the only place that compiles native code.  Disable JIT
;; compilation before comp or package is loaded; explicit `native-compile'
;; calls below still work.
(setq native-comp-jit-compilation nil)
(when (boundp 'native-comp-deferred-compilation)
  (setq native-comp-deferred-compilation nil))

(require 'bytecomp)
(require 'cl-lib)
(require 'comp)
(require 'loaddefs-gen)
(require 'package)
(require 'seq)

(defvar config-compile--root nil
  "Directory of the configuration being compiled.")

(defvar config-compile--cache nil
  "Cache directory being rebuilt.")

(defvar config-compile--worker-lock-file nil
  "Lock link that serialises builds of `config-compile--cache'.")

(defun config-compile--pass (original &rest args)
  (apply original args))

;;;; Locking

(defun config-compile--worker-lock-pid (file)
  "Return the process id recorded in the lock symlink FILE, or nil."
  (when-let* ((target (file-symlink-p file)))
    (let ((pid (string-to-number target)))
      (and (> pid 0) pid))))

(defun config-compile--worker-live-pid-p (pid)
  "Return non-nil when PID names a live process."
  (and (integerp pid) (> pid 0)
       (condition-case nil (process-attributes pid) (error nil))
       t))

(defun config-compile--worker-delete-lock (file)
  "Remove lock FILE whatever kind of file it is."
  (cond
   ((file-symlink-p file) (ignore-errors (delete-file file)))
   ((file-directory-p file) (ignore-errors (delete-directory file t)))
   ((file-exists-p file) (ignore-errors (delete-file file)))))

(defun config-compile--worker-release-lock (file)
  "Remove lock FILE when this process owns it."
  (when (eq (config-compile--worker-lock-pid file) (emacs-pid))
    (config-compile--worker-delete-lock file)))

(defun config-compile--worker-acquire-lock (file)
  "Take the lock symlink FILE, replacing a stale one.
`make-symbolic-link' is atomic, so exactly one Emacs wins the race.  A
lock whose recorded process is still alive is left alone and reported as
a running build; a stale lock is renamed aside before it is deleted so
two waiters cannot delete a fresh lock."
  (let ((owned nil) (busy nil) (attempt 0))
    (while (and (not owned) (not busy) (< attempt 3))
      (setq attempt (1+ attempt))
      (condition-case nil
          (progn
            (make-symbolic-link (number-to-string (emacs-pid)) file)
            (setq owned t))
        (file-error
         (let ((pid (config-compile--worker-lock-pid file)))
           (if (and pid (/= pid (emacs-pid)) (config-compile--worker-live-pid-p pid))
               (setq busy t)
             (let ((stale (format "%s.stale-%d-%d"
                                  file (emacs-pid) attempt)))
               (when (ignore-errors (rename-file file stale) t)
                 (config-compile--worker-delete-lock stale))))))))
    owned))

;;;; Cache parts

(defun config-compile--quickstart-needed-p ()
  "Return non-nil when the package quickstart index is missing or stale."
  (let ((compiled (concat package-quickstart-file "c")))
    (or (not (file-readable-p compiled))
        (file-newer-than-file-p package-user-dir compiled))))

(defun config-compile--refresh-quickstart ()
  "Regenerate the package quickstart index when it is out of date."
  (if (not (config-compile--quickstart-needed-p))
      (message "Quickstart index is current")
    (message "Rebuilding the package quickstart index")
    (package-quickstart-refresh)
    (unless (file-readable-p (concat package-quickstart-file "c"))
      (error "The quickstart index was not byte-compiled"))))

(defun config-compile--config-files ()
  "Return the configuration modules worth precompiling.
The two entry files are left alone: their value is the `use-package'
expansion at startup, which the byte compiler cannot reproduce."
  (let (files)
    (dolist (directory '("core" "editor" "keys" "languages" "lang" "themes"
                         "ui" "integrations"))
      (let ((path (expand-file-name directory config-compile--root)))
        (when (file-directory-p path)
          (setq files
                (append files (directory-files-recursively path "\\.el\\'"))))))
    files))

(defun config-compile--load-path-files (files)
  "Make every directory holding FILES loadable during compilation."
  (dolist (file files)
    (let ((directory (file-name-directory file)))
      (unless (member directory load-path)
        (push directory load-path)))))

(defun config-compile--compilable-p (file)
  "Return non-nil when FILE can produce a native entry.
Generated autoload files are skipped: they have no native output."
  (not (string-match-p "-autoloads\\.el\\'" file)))

(defun config-compile--library-files (names)
  "Return the Lisp sources of the installed library NAMES.
`locate-library' prefers byte code, but a native entry is derived from
the source file, so ask for the `.el' explicitly.  A package that is not
installed is reported and skipped instead of failing the whole build."
  (let (files)
    (dolist (name names)
      (let ((source (or (locate-library (concat name ".el"))
                        (locate-library name))))
        (if (and source (equal (file-name-extension source) "el"))
            (push source files)
          (message "Skipping %s: no Lisp source installed" name))))
    files))

(defun config-compile--ghostel-files ()
  "Return Ghostel's own Lisp files so the first terminal starts compiled."
  (when-let* ((library (locate-library "ghostel")))
    (directory-files (file-name-directory library) t "\\.el\\'")))

(defun config-compile--local-plugin-files ()
  "Return source files from the development plugins used at startup."
  (mapcan (lambda (entry) (alita-user-lisp-files (cdr entry)))
          (alita-user-lisp-entries config-compile--root)))

(defun config-compile--build-local-plugin (entry)
  "Publish a complete byte-code and autoload directory for local plugin ENTRY."
  (let* ((root (cdr entry))
         (files (alita-user-lisp-files root))
         (cache (alita-user-lisp-cache-path entry files)))
    (when (and files (not (file-readable-p (alita-user-lisp-index cache))))
      (make-directory (file-name-directory cache) t)
      (let ((staging (make-temp-file (concat cache ".build-") 'directory)))
        (unwind-protect
            (let* ((byte-compile-error-on-warn nil)
                   (byte-compile-dest-file-function
                    (lambda (file)
                      (expand-file-name (concat (file-relative-name file root) "c")
                                        staging)))
                   (links
                    (mapcar (lambda (file)
                              (let ((link (expand-file-name (file-relative-name file root)
                                                            staging)))
                                (make-directory (file-name-directory link) t)
                                (make-symbolic-link file link)
                                link))
                            files)))
              (dolist (file files)
                (let ((result (byte-compile-file file))
                      (output (byte-compile-dest-file file)))
                  (unless (or (eq result 'no-byte-compile)
                              (and result (file-readable-p output)))
                    (error "No byte code for %s" file))
                  (when (file-exists-p output)
                    ;; Emacs rejects a matching ELN older than the selected
                    ;; ELC.  Keep its source timestamp when reusing that ELN.
                    (set-file-times output
                                    (file-attribute-modification-time
                                     (file-attributes (file-truename file)))))))
              (loaddefs-generate (alita-user-lisp-directories staging links)
                                 (alita-user-lisp-index staging)
                                 nil ";;; Local plugin autoloads\n" nil t)
              (unless (equal cache (alita-user-lisp-cache-path
                                    entry (alita-user-lisp-files root)))
                (error "Local plugin changed during compilation: %s" root))
              (rename-file staging cache)
              (message "Built local byte code and autoloads for %s" (car entry)))
          (when (file-directory-p staging)
            (delete-directory staging t)))))))

(defun config-compile--prepare-trampoline ()
  "Make sure the advised `run-hooks' trampoline exists in this cache."
  (unwind-protect
      (advice-add 'run-hooks :around #'config-compile--pass)
    (advice-remove 'run-hooks #'config-compile--pass))
  (let ((directory (expand-file-name comp-native-version-dir
                                     (car native-comp-eln-load-path))))
    (unless (directory-files directory nil "run_hooks.*\\.eln\\'")
      (message "Warning: run-hooks trampoline was not cached"))))

;;;; Building

(defun config-compile--compile-file (file eln)
  "Compile FILE into ELN.
Return non-nil when a new entry was written and nil when the existing
entry already matches FILE."
  (let ((target (comp-el-to-eln-filename file)))
    (unless (file-in-directory-p target eln)
      (error "Output %s is outside the Emacs cache" target))
    (if (and (file-readable-p target)
             (not (file-newer-than-file-p file target)))
        nil
      (message "Compiling %s" (file-relative-name file config-compile--root))
      (unless (and (native-compile file target)
                   (file-readable-p target))
        (error "No native output for %s" file))
      t)))

(defun config-compile--build ()
  "Build every cache part and return the number of failed files.
This never removes a cache entry: a failed compilation leaves the old,
still valid entry in place."
  (let* ((eln (expand-file-name "eln-cache/" config-compile--cache))
         (built 0) (skipped 0) (failed nil)
         (files
          (seq-filter
           #'config-compile--compilable-p
           (sort (delete-dups
                  (append (config-compile--config-files)
                          (config-compile--local-plugin-files)
                          (config-compile--ghostel-files)
                          (config-compile--library-files
                           '("markdown-mode" "consult" "vertico" "orderless"))))
                 #'string<))))
    (require 'use-package)
    ;; Native compilation loads each source in a child Emacs, so every
    ;; sibling directory must be reachable while the files are built.
    (config-compile--load-path-files files)
    (config-compile--prepare-trampoline)
    (dolist (file files)
      (condition-case err
          (if (config-compile--compile-file file eln)
              (cl-incf built)
            (cl-incf skipped))
        (error
         (push (cons file err) failed)
         (message "Failed: %s: %s"
                  (file-relative-name file config-compile--root)
                  (error-message-string err)))))
    (dolist (entry (alita-user-lisp-entries config-compile--root))
      (condition-case err
          (unless (seq-some (lambda (failure)
                             (file-in-directory-p (car failure) (cdr entry)))
                           failed)
            (config-compile--build-local-plugin entry))
        (error
         (push (cons (cdr entry) err) failed)
         (message "Failed: %s: %s" (cdr entry) (error-message-string err)))))
    (config-compile--refresh-quickstart)
    (message "Cache: %d compiled, %d current, %d failed, %d total"
             built skipped (length failed) (length files))
    failed))

(defun config-compile--worker ()
  "Build the cache in a separate batch Emacs, honouring the build lock."
  (unless (and noninteractive (native-comp-available-p))
    (error "Cache rebuild requires a native-capable batch Emacs"))
  (let ((root (getenv "CONFIG_COMPILE_ROOT")))
    (unless root
      (error "CONFIG_COMPILE_ROOT is required"))
    (setq config-compile--root (file-name-as-directory root)))
  ;; The cache module is the single source of truth for the cache layout.
  (load (expand-file-name "core/alita-core-cache.el" config-compile--root)
        nil 'nomessage)
  (setq native-comp-jit-compilation nil
        config-compile--cache emacs-cache-directory
        config-compile--worker-lock-file
        (expand-file-name "rebuild-cache.lock" config-compile--cache))
  (load (expand-file-name "core/alita-core-user-lisp.el" config-compile--root)
        nil 'nomessage)
  (let ((local-plugins (alita-user-lisp-entries config-compile--root)))
    (let ((package-quickstart package-quickstart)
          (package-quickstart-file package-quickstart-file)
          (package-load-list package-load-list))
      (alita-user-lisp-shadow-installed local-plugins)
      (package-initialize))
    (alita-user-lisp-activate local-plugins 'source-only))
  (let ((exit 0))
    (if (not (config-compile--worker-acquire-lock config-compile--worker-lock-file))
        (message "Cache rebuild already running for %s"
                 config-compile--cache)
      (unwind-protect
          (when (config-compile--build)
            (setq exit 1))
        (config-compile--worker-release-lock config-compile--worker-lock-file)))
    (kill-emacs exit)))

(provide 'alita-core-compile-worker)
