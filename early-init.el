;;; early-init.el --- Startup settings -*- lexical-binding: t; -*-

;; Native compilation is manual.  Set this before use-package, comp, or any
;; configuration module is loaded so no JIT jobs are queued at startup.
(setq native-comp-jit-compilation nil
      user-lisp-auto-scrape nil)
(when (boundp 'native-comp-deferred-compilation)
  (setq native-comp-deferred-compilation nil))

(let ((normal-gc-threshold gc-cons-threshold))
  (setq gc-cons-threshold (* 64 1024 1024))
  (add-hook 'emacs-startup-hook
            (lambda ()
              (redisplay)
              (setq gc-cons-threshold normal-gc-threshold)
              (garbage-collect))))

;; Redirect the ELN cache before use-package loads its dependencies, so their
;; compiled entries are found and no compilation is queued against the default
;; user cache.
(load (expand-file-name "core/alita-core-cache" user-emacs-directory)
      nil 'nomessage)

(add-to-list 'load-path (expand-file-name "core" user-emacs-directory))
(require 'alita-core-user-lisp)
(advice-add 'prepare-user-lisp :around #'alita-user-lisp--skip-stale-autoloads)
(add-hook 'after-init-hook
          (lambda ()
            (advice-remove 'prepare-user-lisp #'alita-user-lisp--skip-stale-autoloads)))
(defvar alita-startup-local-plugins (alita-user-lisp-entries))
(alita-user-lisp-shadow-installed alita-startup-local-plugins)

(require 'use-package)
(use-package alita-core-cache
  :load-path "core"
  :demand t)

(use-package alita-core-packages
  :load-path "core"
  :demand t
  :config
  (ensure-elpa-packages
   '(markdown-mode ef-themes consult orderless vertico vertico-posframe
     kkp ace-jump-mode ace-window multiple-cursors dashboard nerd-icons
     (ghostel
      :url "https://github.com/dakra/ghostel"
      :lisp-dir "lisp"
      :rev "5e84f96b8c157d407b4dde0e0d53cefd50af9675"))))

;; Unpublished or private plugin repositories are declared per installation.
;; Keep the built-in dependency setup ahead of these optional recipes.
(defvar alita-startup-plugin-sources nil
  "Package-vc entries for plugins supplied by this installation.")
(load (expand-file-name "package-sources.el" user-emacs-directory)
      'noerror 'nomessage 'nosuffix)
(when alita-startup-plugin-sources
  (ensure-elpa-packages
   (seq-remove (lambda (entry)
                 (assq (car entry) alita-startup-local-plugins))
               alita-startup-plugin-sources)))

(defvar alita-startup-local-indexes
  (alita-user-lisp-activate alita-startup-local-plugins))
