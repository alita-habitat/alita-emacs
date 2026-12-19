;;; install-regression.el --- Package-vc install acceptance -*- lexical-binding: t; -*-

(require 'ert)
(require 'package)
(require 'package-vc)
(require 'subr-x)

(defun alita-install-test--recipe (package)
  (let ((prefix (if (eq package 'herdr-emacs) "ALITA_HERDR" "ALITA_TREE")))
    (list (list package :url (getenv (concat prefix "_URL")) :lisp-dir "src")
          (getenv (concat prefix "_REV")))))

(defun alita-install-test--source (package symbol)
  (let* ((root (expand-file-name (symbol-name package) package-user-dir))
         (source (symbol-file symbol 'defun)))
    (should (package-installed-p package))
    (should (file-readable-p (expand-file-name (format "src/%s.elc" package) root)))
    (should (and source (file-in-directory-p source (expand-file-name "src" root))))
    (let ((default-directory root))
      (with-temp-buffer
        (should (zerop (process-file "git" nil t nil "rev-parse" "HEAD")))
        (should (equal (string-trim (buffer-string))
                       (cadr (alita-install-test--recipe package))))))
    (message "Loaded %S from %s" package source)))

(defun alita-install-test--tree-visible ()
  (let ((window (get-buffer-window "*File Tree*")))
    (and (window-live-p window)
         (eq (buffer-local-value 'major-mode (window-buffer window))
             'alita-file-tree-mode))))

(defun alita-install-test--herdr-layout-tree (missing)
  "Exercise the installed public file-tree command, optionally with MISSING dependency."
  (require 'herdr-emacs)
  (let ((app (herdr-app-start)))
    (unwind-protect
        (progn
          (herdr-layout-activate-frame (herdr-app-layout app) (selected-frame))
          (call-interactively #'alita-herdr-file-tree-toggle)
          (if missing
              (progn
                (should-not (alita-install-test--tree-visible))
                (should-not (plist-get (herdr-layout-ui-tree
                                        (herdr-layout-ui-state (herdr-app-layout app)))
                                       :visible))
                (should (with-current-buffer "*Messages*"
                          (save-excursion
                            (goto-char (point-min))
                            (search-forward "Install alita-file-tree" nil t)))))
            (should (alita-install-test--tree-visible))))
      (herdr-app-stop))))

(defun alita-install-test--no-install (&rest args)
  (error "Unexpected package install or refresh on reuse: %S" args))

(defun alita-install-test--config-start (reuse)
  (setq user-emacs-directory (expand-file-name "~/.emacs.d/"))
  (should-not (file-symlink-p (directory-file-name user-emacs-directory)))
  (should-not (file-exists-p (expand-file-name "user-lisp" user-emacs-directory)))
  (unless reuse
    (should-not (file-exists-p (expand-file-name "~/.emacs.cache"))))
  (when reuse
    (dolist (function '(package-refresh-contents package-install package-vc-install))
      (advice-add function :before #'alita-install-test--no-install)))
  ;; Batch startup has already run. Collect only callbacks registered while
  ;; loading this configuration and leave interactive UI startup out.
  (let ((after-init-hook nil)
        (emacs-startup-hook nil))
    (load (expand-file-name "early-init.el" user-emacs-directory) nil t)
    ;; Exercise terminal-only builds even on a GUI-capable development host.
    (when reuse
      (mapc #'fmakunbound '(scroll-bar-mode horizontal-scroll-bar-mode set-fontset-font)))
    (load (expand-file-name "init.el" user-emacs-directory) nil t)
    (run-hooks 'after-init-hook)
    (dolist (callback '(ui-open-startup-file-tree ui-dashboard-start herdr-file-tree-start))
      (remove-hook 'emacs-startup-hook callback))
    (run-hooks 'emacs-startup-hook))
  (dolist (module '(alita-core alita-languages alita-editor alita-ui
                    alita-ui-font alita-core-ghostel))
    (should (featurep module)))
  (should (custom-theme-enabled-p 'ef-dark))
  (should (file-in-directory-p package-user-dir (expand-file-name "~")))
  (dolist (pkg '(markdown-mode ef-themes consult orderless vertico vertico-posframe
                 kkp ace-jump-mode ace-window multiple-cursors dashboard nerd-icons ghostel))
    (should (package-installed-p pkg)))
  (load (expand-file-name "test/md-routing.el" user-emacs-directory))
  (alita-test-md-routing)
  (call-interactively #'ui-toggle-file-tree)
  (should (alita-install-test--tree-visible))
  (call-interactively #'ui-toggle-file-tree)
  (alita-install-test--source 'alita-file-tree 'alita-file-tree-toggle)
  (unwind-protect
      (progn
        (call-interactively #'alita-herdr-start)
        (should (herdr-app-active-p))
        (should (featurep 'ghostel-module))
        (call-interactively #'alita-herdr-file-tree-toggle)
        (should (alita-install-test--tree-visible))
        (alita-install-test--source 'herdr-emacs 'herdr-emacs-start))
    (when (herdr-app-active-p)
      (call-interactively #'alita-herdr-stop))))

(defun alita-install-test--cold-visits ()
  "Check native visits without inheriting the startup process's loaded modes."
  (let* ((process-environment (copy-sequence process-environment))
         (home (expand-file-name "../visit/" (expand-file-name "~")))
         (default-directory home)
         (paths (append (mapcar (lambda (lib) (file-name-directory (locate-library lib)))
                                '("herdr-emacs" "alita-file-tree" "markdown-mode"))
                        (mapcar (lambda (path) (expand-file-name path user-emacs-directory))
                                '("lang/md" "ui/icons" "ui/dashboard" "integrations/herdr")))))
    (setenv "HOME" home)
    (setenv "ALITA_RESULTS" nil)
    (with-temp-buffer
      (let ((status
             (apply #'call-process (expand-file-name invocation-name invocation-directory)
                    nil t nil "-Q" "--batch"
                    (append (mapcan (lambda (path) (list "-L" path)) paths)
                            (list "-l" (expand-file-name "test/strict-ert.el" user-emacs-directory)
                                  "-l" (expand-file-name "test/md-visit-tests.el" user-emacs-directory)
                                  "--eval" (prin1-to-string
                                            '(alita-check-run
                                              '(md-visit-native md-visit-parser-discovery
                                                md-visit-cli))))))))
        (unless (equal status 0)
          (ert-fail (list "Cold visit checks failed" status (buffer-string))))
        (message "Cold visit checks passed: md-visit-native md-visit-parser-discovery md-visit-cli")))))

(defun alita-install-test--rebuild ()
  (call-interactively #'config-rebuild-cache)
  (let ((process config-compile--process)
        (deadline (+ (float-time) 240)))
    (should (processp process))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output process 0.25))
    (with-current-buffer (process-buffer process)
      (princ (buffer-string)))
    (should (eq 'exit (process-status process)))
    (should (zerop (process-exit-status process)))
    (should (file-readable-p package-quickstart-file))))

(ert-deftest alita-install-regression ()
  (let ((action (getenv "ALITA_INSTALL_ACTION")))
    (pcase action
      ((or "first-start" "reuse" "rebuild")
       (alita-install-test--config-start (not (equal action "first-start")))
       (when (equal action "first-start")
         (alita-install-test--cold-visits))
       (when (equal action "rebuild")
         (alita-install-test--rebuild)))
      (_
       (setq package-archives nil
             package-vc--archive-data-alist '((offline))
             package-vc-register-as-project nil)
       (package-initialize)
       (pcase action
         ("install-herdr"
          (apply #'package-vc-install (alita-install-test--recipe 'herdr-emacs)))
         ("missing-tree"
          (should-not (locate-library "alita-file-tree"))
          (alita-install-test--herdr-layout-tree t))
         ("install-tree"
          (apply #'package-vc-install (alita-install-test--recipe 'alita-file-tree)))
         ("standalone"
          (should-not (featurep 'alita-file-tree))
          (call-interactively #'alita-file-tree)
          (should (alita-install-test--tree-visible))
          (call-interactively #'alita-file-tree-toggle)
          (alita-install-test--source 'alita-file-tree 'alita-file-tree)
          (alita-install-test--herdr-layout-tree nil)
          (alita-install-test--source 'herdr-emacs 'herdr-emacs-start))
         (_ (error "Unknown install regression action: %s" action)))))))

(load (expand-file-name "strict-ert.el" (file-name-directory load-file-name)))
;; Keep the real reader out of both the cold autoload probe and config startup.
;; Standalone has its own Emacs process and uses only local fixtures.
(if (not (equal (getenv "ALITA_INSTALL_ACTION") "standalone"))
    (alita-check-run '(alita-install-regression))
  (let ((dir (file-name-directory load-file-name)))
    (dolist (suite '("alita-obsidian-navigation" "md-shared-link"
                     "obsidian-bases" "obsidian-core" "obsidian-dashboard-layout"
                     "obsidian-embed" "obsidian-image-fit" "obsidian-image-service"
                     "obsidian-image-slice" "obsidian-image-view" "obsidian-layout"
                     "obsidian-offline" "obsidian-reader-resize" "obsidian-render"
                     "obsidian-spacing" "obsidian-style" "obsidian-video"))
      (load (expand-file-name (concat suite "-tests.el") dir))))
  ;; Editable source buffers need no external Markdown mode in this phase.
  (let ((auto-mode-alist (cons '("\\.md\\'" . text-mode) auto-mode-alist)))
    (alita-check-run '(alita-install-regression
                       alita-obsidian-render-prose alita-obsidian-render-table-list
                       obs-integration-table-tiny-window alita-nav-async-history
                       alita-image-service-cache-and-force alita-embed-resize
                       obs-core-stream-and-stale obs-core-cancel-reader-and-isolate-timeout))))
