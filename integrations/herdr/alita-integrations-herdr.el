;;; alita-integrations-herdr.el --- Local Herdr Emacs source entry -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded on demand from `init.el' when a public Herdr command is invoked.
;; The local checkout supplies the lightweight public command definitions.
;; An installed copy can set up its own source directories when requested. All
;; lifecycle behavior (dependency checks, Ghostel compatibility, M-k
;; handling, frontend startup, Core connection and cleanup) belongs to the
;; Herdr Emacs package itself, so an ordinary Emacs startup never touches
;; Ghostel or the Herdr frontend.

;;; Code:

(declare-function alita-user-lisp-entries "alita-core-user-lisp" (&optional config-directory))
(declare-function alita-user-lisp-activate "alita-core-user-lisp" (entries &optional source-only))

(defvar alita-startup-local-plugins)

(unless (featurep 'alita-core-user-lisp)
  (load (expand-file-name "../../core/alita-core-user-lisp"
                          (file-name-directory (or load-file-name buffer-file-name)))
        nil 'nomessage))

(defvar herdr-config-source-directory nil
  "Canonical root of the configured local Herdr Emacs sources.")

(let* ((config-root
        (expand-file-name "../.."
                          (file-name-directory (or load-file-name buffer-file-name))))
       (started (boundp 'alita-startup-local-plugins))
       (local (assq 'herdr-emacs (if started alita-startup-local-plugins
                                  (alita-user-lisp-entries config-root)))))
  (when (and local (not started))
    (alita-user-lisp-activate (list local)))
  (setq herdr-config-source-directory (cdr local)))

(defvar herdr-layout-view-state-directory)

(defun alita-integrations-herdr--load-frontend ()
  "Load the Herdr frontend with room for first-load allocations."
  (let ((gc-cons-threshold (max gc-cons-threshold (* 16 1024 1024))))
    (require 'herdr-emacs nil 'noerror)))

(unless (or (locate-library "herdr-commands-public")
            (and (locate-library "herdr-emacs")
                 (alita-integrations-herdr--load-frontend)))
  (user-error "Herdr Emacs is unavailable. Check %s or the installed package"
              (expand-file-name "user-lisp/herdr-emacs" user-emacs-directory)))

(require 'herdr-commands-public)

;; The public command still owns the lifecycle.  Restore the normal GC
;; threshold before it starts Ghostel or connects to Core.
(advice-add 'alita-herdr-start :before
            (lambda (&rest _) (alita-integrations-herdr--load-frontend))
            '((name . alita-integrations-herdr-load-frontend)))

;; Preserve the personal local View cache location without making the
;; package depend on any emacs.d-only variable.
(with-eval-after-load 'herdr-layout-frame-view
  (when (and (boundp 'emacs-cache-directory)
             (stringp (symbol-value 'emacs-cache-directory))
             (not (string-empty-p
                   (symbol-value 'emacs-cache-directory))))
    (setq herdr-layout-view-state-directory
          (symbol-value 'emacs-cache-directory))))

(provide 'alita-integrations-herdr)

;;; alita-integrations-herdr.el ends here
