;;; alita-ui-dashboard.el --- Dashboard configuration -*- lexical-binding: t; -*-

;; Loaded by alita-ui.el.

(require 'subr-x)

(defun ui-dashboard-enter-project (directory)
  "Open a blank buffer in project DIRECTORY."
  (let* ((root (file-name-as-directory (expand-file-name directory)))
         (name (file-name-nondirectory (directory-file-name root)))
         (buffer (generate-new-buffer (format "*%s*" (if (string-empty-p name) root name)))))
    (with-current-buffer buffer
      (setq default-directory root))
    (switch-to-buffer buffer)))

(defun ui-dashboard-forget-project ()
  "Remove only the project record on the current Dashboard row."
  (interactive)
  (let ((directory
         (save-excursion
           (end-of-line)
           (when (and (dashboard--on-path-item-p)
                      (eq (dashboard--current-section) 'projects))
             (dashboard--current-item-in-path)))))
    (unless directory
      (user-error "Select a project in Dashboard first"))
    (when (yes-or-no-p (format "Remove project %s from the list? " directory))
      (project-forget-project directory)
      (dashboard-refresh-buffer))))

(use-package dashboard
  :if (package-installed-p 'dashboard)
  :commands dashboard-open
  :bind (:map dashboard-mode-map
              ("d" . ui-dashboard-forget-project))
  :custom
  (dashboard-banner-logo-title "Thinking in Emacs")
  (dashboard-startup-banner 'logo)
  (dashboard-center-content t)
  (dashboard-items '((recents . 10)
                     (bookmarks . 5)
                     (projects . 10)))
  (dashboard-projects-backend 'project-el)
  (dashboard-projects-switch-function #'ui-dashboard-enter-project)
  :config
  (setq dashboard-startupify-list
        (remq #'dashboard-insert-footer dashboard-startupify-list)))

(defun ui-dashboard-startup ()
  "Open the dashboard when it is installed."
  (when (package-installed-p 'dashboard)
    (dashboard-open)))

(provide 'alita-ui-dashboard)
;;; alita-ui-dashboard.el ends here
