;;; alita-themes.el --- Emacs theme selection -*- lexical-binding: t; -*-

(use-package ef-themes
  :demand t
  :config
  (modus-themes-load-theme 'ef-dark)
  (set-face-attribute 'region nil
                      :background "#2855a4"
                      :foreground "#ffffff"))

(add-to-list 'custom-theme-load-path
             (expand-file-name "matrix/" (file-name-directory load-file-name)))

(defun ui-theme-select (theme)
  "Replace the current theme with THEME."
  (interactive (list (intern (completing-read "Theme: " (custom-available-themes) nil t))))
  (load-theme theme (eq theme 'matrix) t)
  (mapc #'disable-theme custom-enabled-themes)
  (enable-theme theme))

(provide 'alita-themes)
