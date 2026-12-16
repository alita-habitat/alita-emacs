;;; alita-core-ghostel.el --- Ghostel policy and provisioning -*- lexical-binding: t; -*-

;;; Commentary:

;; Ghostel is only loaded when a terminal is actually requested.  The policy
;; below must be in place before that happens, so this module runs at
;; startup; the library itself is required by `alita-ghostel-ensure' only
;; for standalone Ghostel commands.  Herdr Emacs owns its own lifecycle and
;; reads these Ghostel settings through Ghostel itself.

;;; Code:

(defvar alita-ghostel--ensured nil
  "Non-nil once the Ghostel native module was loaded successfully.")

;; `emacs-cache-directory' comes from `alita-core-cache', which the entry
;; files load first.  Loading this module on its own (tests, REPL) keeps
;; Ghostel's own defaults instead of inventing a second cache location.
(when (boundp 'emacs-cache-directory)
  (setq ghostel-module-directory
        (expand-file-name "native-modules/ghostel/" emacs-cache-directory)
        ghostel-module-auto-install 'download))

(defun alita-ghostel-ensure ()
  "Load Ghostel and prepare its native module.
Idempotent: after a successful run only a vanished module is checked
again, so repeated Ghostel starts register nothing and reinstall nothing.
A missing library or module only warns, so callers can degrade instead
of aborting on a dependency that is not installed."
  (condition-case err
      (progn
        (require 'ghostel)
        (unless (and alita-ghostel--ensured (featurep 'ghostel-module))
          (ghostel-ensure-module)
          (setq alita-ghostel--ensured t)))
    (error
     (display-warning
      'ghostel
      (format "Ghostel native module unavailable: %s"
              (error-message-string err))
      :warning))))

(provide 'alita-core-ghostel)
