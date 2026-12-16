;;; alita-core-cache.el --- Keep generated state outside the Vault -*- lexical-binding: t; -*-

;;; Commentary:

;; Every generated file lives under `emacs-cache-directory'.  The package
;; quickstart index carries the Emacs version in its name so an upgrade can
;; never load an index built by another Emacs, and the ELN directory is
;; versioned by Emacs itself.

;;; Code:

(declare-function project-known-project-roots "project" ())
(declare-function project-root "project" (project))
(declare-function project--write-project-list "project" ())
(declare-function recentf-enabled-p "recentf" ())
(declare-function recentf-load-list "recentf" ())
(declare-function recentf-save-list "recentf" ())

(defvar package-vc-register-as-project)
(defvar project--list)
(defvar project-list-exclude)
(defvar recentf-auto-cleanup)
(defvar recentf-filename-handlers)
(defvar recentf-list)

;;; Cache locations

(defconst emacs-cache-directory
  (file-name-as-directory
   (expand-file-name "~/.emacs.cache/")))

(dolist (dir '("projects" "eln-cache" "auto-save-list"))
  (make-directory (expand-file-name dir emacs-cache-directory) t))

(setq package-user-dir (expand-file-name "elpa/" emacs-cache-directory)
      package-quickstart-file
      (expand-file-name (format "package-quickstart-%s.el" emacs-version)
                        emacs-cache-directory)
      package-quickstart t
      auto-save-list-file-prefix (expand-file-name "auto-save-list/saves-" emacs-cache-directory)
      project-list-file (expand-file-name "projects/projects.eld" emacs-cache-directory)
      recentf-save-file (expand-file-name "projects/recentf.eld" emacs-cache-directory)
      tramp-persistency-file-name (expand-file-name "tramp" emacs-cache-directory)
      custom-file (expand-file-name "custom.el" emacs-cache-directory))

(when (fboundp 'startup-redirect-eln-cache)
  (startup-redirect-eln-cache (expand-file-name "eln-cache/" emacs-cache-directory)))

;;; History path handling

(defun config-history--truename (path)
  "Return local PATH with symlinks resolved, leaving remote names untouched."
  (if (file-remote-p path)
      path
    (condition-case nil
        (file-truename path)
      (error path))))

(defun config-history--local-real-directory (path)
  "Return PATH as a canonical local directory, or unchanged when remote."
  (if (file-remote-p path)
      path
    (file-name-as-directory
     (config-history--truename (expand-file-name path)))))

(defun config-history--path-forms (path)
  "Return expanded PATH and its local truename when they differ."
  (let* ((expanded (expand-file-name path))
         (real (config-history--truename expanded)))
    (if (equal expanded real) (list expanded) (list expanded real))))

(defun config-history--excluded-forms-p (forms &optional directory-forms)
  "Return non-nil when path FORMS match generated history rules.
DIRECTORY-FORMS, when non-nil, is reused for the excluded directories."
  (let ((directories
         (or directory-forms
             (append (config-history--path-forms emacs-cache-directory)
                     (config-history--path-forms package-user-dir)))))
    (or (catch 'found
          (dolist (dir directories)
            (let ((directory (file-name-as-directory dir)))
              (dolist (form forms)
                (when (string-prefix-p directory (file-name-as-directory form))
                  (throw 'found t)))))
          nil)
        (catch 'found
          (dolist (form forms)
            (when (or (string-match-p "\\`/private/tmp/herdr-" form)
                      (string-match-p "/Herdr Emacs/\\.temp\\(?:/\\|\\'\\)" form))
              (throw 'found t)))
          nil))))

(defun config-history--excluded-path-p (path)
  "Return non-nil when local PATH is generated history to exclude."
  (and (stringp path)
       (not (file-remote-p path))
       (config-history--excluded-forms-p (config-history--path-forms path))))

;;; Projects

(defun config-history--project-excluded-p (project)
  "Return non-nil when PROJECT should stay out of the project list."
  (let ((root (cond
               ((stringp project) project)
               ((fboundp 'project-root)
                (ignore-errors (project-root project))))))
    (and root (config-history--excluded-path-p root))))

(defun config-history--filter-remember-dir (args)
  "Resolve local project roots before `project--remember-dir' stores them."
  (let ((root (car args)))
    (cons (if (stringp root)
              (config-history--local-real-directory root)
            root)
          (cdr args))))

(with-eval-after-load 'project
  (unless (memq #'config-history--project-excluded-p project-list-exclude)
    (setq project-list-exclude
          (cons #'config-history--project-excluded-p project-list-exclude)))
  (unless (advice-member-p #'config-history--filter-remember-dir
                           'project--remember-dir)
    (advice-add 'project--remember-dir :filter-args
                #'config-history--filter-remember-dir)))

(with-eval-after-load 'package-vc
  (setq package-vc-register-as-project nil))

;;; Recent Files

(defun config-history--local-real-file (filename)
  "Resolve local symlinks in FILENAME, leaving remote names untouched."
  (if (file-remote-p filename)
      filename
    (config-history--truename (expand-file-name filename))))

(with-eval-after-load 'recentf
  (setq recentf-auto-cleanup 'never
        recentf-filename-handlers
        '(config-history--local-real-file abbreviate-file-name)))

;;; Manual cleanup

(defun config-history--normalize-projects ()
  "Normalize `project--list' and save it when changed.
Return counts followed by save status and any error string."
  (let ((seen (make-hash-table :test #'equal))
        (old project--list)
        (kept nil)
        (removed 0)
        (merged 0)
        (converted 0)
        (directory-forms
         (append (config-history--path-forms emacs-cache-directory)
                 (config-history--path-forms package-user-dir))))
    (dolist (entry old)
      (let ((path (car entry)))
        (if (file-remote-p path)
            (push entry kept)
          (let* ((expanded (expand-file-name path))
                 (real (and (file-directory-p expanded)
                            (file-name-as-directory
                             (config-history--truename expanded)))))
            (cond
             ((null real)
              (setq removed (1+ removed)))
             ((config-history--excluded-forms-p (list expanded real)
                                                directory-forms)
              (setq removed (1+ removed)))
             ((gethash real seen)
              (setq merged (1+ merged)))
             (t
              (puthash real t seen)
              (let ((stored (abbreviate-file-name real)))
                (unless (equal stored (abbreviate-file-name expanded))
                  (setq converted (1+ converted)))
                (push (list stored) kept))))))))
    (setq kept (nreverse kept))
    (if (equal kept old)
        (list removed merged converted t nil)
      (let ((save-error
             (condition-case err
                 (progn
                   (setq project--list kept)
                   (project--write-project-list)
                   nil)
               (error (error-message-string err)))))
        (if save-error
            (progn
              (setq project--list old)
              (list removed merged converted nil save-error))
          (list removed merged converted t nil))))))

(defun config-history--save-recentf ()
  "Save `recentf-list' and return t on success, or the warning string.
`recentf-save-list' catches write errors and emits a warning itself."
  (let (warnings)
    (let ((capture (lambda (_type message &optional _level &rest args)
                     (push (if args (apply #'format message args) message)
                           warnings))))
      (advice-add 'display-warning :override capture)
      (unwind-protect
          (recentf-save-list)
        (advice-remove 'display-warning capture)))
    (if warnings (car warnings) t)))

(defun config-history--normalize-recentf ()
  "Normalize `recentf-list' and save it when changed.
Return counts followed by save status and any error string."
  (let ((seen (make-hash-table :test #'equal))
        (old recentf-list)
        (kept nil)
        (removed 0)
        (merged 0)
        (converted 0))
    (dolist (file old)
      (if (file-remote-p file)
          (push file kept)
        (let* ((expanded (expand-file-name file))
               (real (and (file-exists-p expanded)
                          (config-history--truename expanded))))
          (cond
           ((null real)
            (setq removed (1+ removed)))
           ((gethash real seen)
            (setq merged (1+ merged)))
           (t
            (puthash real t seen)
            (let ((stored (abbreviate-file-name real)))
              (unless (equal stored (abbreviate-file-name expanded))
                (setq converted (1+ converted)))
              (push stored kept)))))))
    (setq kept (nreverse kept))
    (if (equal kept old)
        (list removed merged converted t nil)
      (let ((saved (progn
                     (setq recentf-list kept)
                     (config-history--save-recentf))))
        (if (eq saved t)
            (list removed merged converted t nil)
          (setq recentf-list old)
          (list removed merged converted nil saved))))))

(defun config-clean-history ()
  "Remove missing, excluded, duplicate, and aliased history entries."
  (interactive)
  (require 'project)
  (require 'recentf)
  (unless (or (recentf-enabled-p) recentf-list)
    (let ((inhibit-message t))
      (recentf-load-list)))
  (project-known-project-roots)
  (let* ((projects (config-history--normalize-projects))
         (recents (config-history--normalize-recentf))
         (failures
          (delq nil (list
                     (unless (nth 3 projects)
                       (format "projects (%s)" (nth 4 projects)))
                     (unless (nth 3 recents)
                       (format "recent files (%s)" (nth 4 recents)))))))
    (if failures
        (message "History cleanup save failed for %s; rerun config-clean-history to retry"
                 (mapconcat #'identity failures "; "))
      (message "History cleaned: projects %d removed, %d merged, %d converted; recent files %d removed, %d merged, %d converted"
               (nth 0 projects) (nth 1 projects) (nth 2 projects)
               (nth 0 recents) (nth 1 recents) (nth 2 recents)))))

(provide 'alita-core-cache)
