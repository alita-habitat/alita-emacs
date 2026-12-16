;;; local-cache-tests.el --- Local plugin cache regression -*- lexical-binding: t; -*-

;; Run with emacs -Q --batch -L core -l test/local-cache-tests.el
;;          -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'find-func)
(require 'alita-core-user-lisp)
(require 'alita-core-compile-worker)

(defvar emacs-cache-directory)
(defvar alita-check--expect-bytecomp-error)

(defun alita-local-cache-test--write (file contents)
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert ";;; -*- lexical-binding: t; -*-\n" contents "\n")))

(ert-deftest alita-local-cache-publishes-complete-plugin-versions ()
  (let* ((sandbox (make-temp-file "alita-local-cache-" 'directory))
         (emacs-cache-directory (expand-file-name "cache/" sandbox))
         (config (expand-file-name "config" sandbox))
         (link (expand-file-name "user-lisp/cache-fixture" config))
         (root (expand-file-name "first version" sandbox))
         (other (expand-file-name "second version" sandbox))
         (file (expand-file-name "nested/cache-fixture.el" root))
         (base-load-path load-path)
         (load-path base-load-path)
         (vc-follow-symlinks t)
         source entry first output)
    (unwind-protect
        (progn
          (should-not (alita-user-lisp-entries config))
          (make-directory (file-name-directory link) t)
          (make-symbolic-link root link)
          (should-not (alita-user-lisp-entries config))
          (setq source ";;;###autoload\n(defun cache-fixture () (interactive) 'first)\n(provide 'cache-fixture)")
          (alita-local-cache-test--write file source)
          (setq entry (car (alita-user-lisp-entries config)))
          (should (equal (cdr entry) (file-truename root)))
          (alita-user-lisp-activate (list entry))
          (should (file-equal-p file (locate-library "cache-fixture")))
          (config-compile--build-local-plugin entry)
          (setq first (alita-user-lisp-cache-path
                       entry (alita-user-lisp-files (cdr entry))))
          (setq output (expand-file-name "nested/cache-fixture.elc" first))
          (should (file-readable-p output))
          (let ((stamp (file-attribute-modification-time (file-attributes output))))
            (config-compile--build-local-plugin entry)
            (should (equal stamp (file-attribute-modification-time
                                  (file-attributes output)))))
          (setq load-path base-load-path)
          (alita-user-lisp-load-autoloads (alita-user-lisp-activate (list entry)))
          (should (autoloadp (symbol-function 'cache-fixture)))
          (should (eq 'first (cache-fixture)))
          (should (byte-code-function-p (symbol-function 'cache-fixture)))
          ;; Release the visited source before the fixture rewrites it twice.
          (let ((buffer (car (find-function-noselect 'cache-fixture))))
            (should (file-equal-p file (buffer-file-name buffer)))
            (kill-buffer buffer))
          (unload-feature 'cache-fixture t)
          (should-not (directory-files-recursively root "\\.elc\\'"))
          (should-not (find-buffer-visiting file))
          (alita-local-cache-test--write file "(")
          (let ((load-path base-load-path))
            (alita-user-lisp-activate (list entry))
            (let ((alita-check--expect-bytecomp-error t))
              (should-error (config-compile--build-local-plugin entry)))
            (should (file-readable-p output))
            (should (file-equal-p file (locate-library "cache-fixture"))))
          (alita-local-cache-test--write file source)
          (config-compile--build-local-plugin entry)
          (alita-local-cache-test--write
           (expand-file-name "nested/cache-fixture.el" other)
           (replace-regexp-in-string "'first" "'second" source t t))
          (make-symbolic-link other link t)
          (setq entry (car (alita-user-lisp-entries config)))
          (config-compile--build-local-plugin entry)
          (setq load-path base-load-path)
          (alita-user-lisp-load-autoloads (alita-user-lisp-activate (list entry)))
          (should (eq 'second (cache-fixture)))
          (delete-file link)
          (should-not (alita-user-lisp-entries config)))
      (when (featurep 'cache-fixture) (unload-feature 'cache-fixture t))
      (let ((buffer (find-buffer-visiting file)))
        (when buffer (kill-buffer buffer)))
      (delete-directory sandbox t))))

(ert-deftest alita-local-cache-loads-native-code-built-before-byte-code ()
  (skip-unless (native-comp-available-p))
  (let* ((sandbox (make-temp-file "alita-local-native-" 'directory))
         (emacs-cache-directory (expand-file-name "cache/" sandbox))
         (native-comp-eln-load-path (copy-sequence native-comp-eln-load-path))
         (root (file-truename (expand-file-name "src" sandbox)))
         (file (expand-file-name "cache-native-fixture.el" root))
         (entry (cons 'cache-native-fixture root))
         (load-path (cons root load-path)))
    (unwind-protect
        (progn
          (alita-local-cache-test--write
           file "(defun cache-native-fixture () t)\n(provide 'cache-native-fixture)")
          (startup-redirect-eln-cache (expand-file-name "eln-cache/" emacs-cache-directory))
          (let ((eln (native-compile file)))
            (should (file-readable-p eln))
            ;; Model a rebuild that reuses a valid older ELN.
            (set-file-times eln (time-add (file-attribute-modification-time
                                           (file-attributes file)) 1))
            (let ((cache (alita-user-lisp-cache-path entry (list file))))
              (config-compile--build-local-plugin entry)
              (should (equal (file-attribute-modification-time (file-attributes file))
                             (file-attribute-modification-time
                              (file-attributes (expand-file-name
                                                "cache-native-fixture.elc" cache)))))
              (alita-user-lisp-activate (list entry))
              (require 'cache-native-fixture)
              (should (native-comp-function-p (symbol-function 'cache-native-fixture))))))
      (when (featurep 'cache-native-fixture) (unload-feature 'cache-native-fixture t))
      (delete-directory sandbox t))))
