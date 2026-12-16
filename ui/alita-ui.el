;;; alita-ui.el --- Emacs interface settings -*- lexical-binding: t; -*-

(setq ring-bell-function 'ignore
      inhibit-startup-message t
      initial-scratch-message nil)

(menu-bar-mode -1)
(tool-bar-mode -1)
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(when (fboundp 'horizontal-scroll-bar-mode) (horizontal-scroll-bar-mode -1))
(xterm-mouse-mode 1)
(global-hl-line-mode t)

(defvar ui-icons-mode)
(defvar ui-icons-refresh-hook)
(defvar alita-file-tree-label-function)
(declare-function ui-file-label "alita-ui-icons" (name &optional folder))
(declare-function alita-file-tree-refresh-visible "alita-file-tree" ())

(defun ui-file-tree-label (name folder)
  "Return the Alita file tree label for NAME, marking FOLDER directories.
Use Nerd Icons when the personal icon extension is enabled, otherwise
keep plain text."
  (if (and (bound-and-true-p ui-icons-mode)
           (fboundp 'ui-file-label))
      (ui-file-label name folder)
    name))

(defun ui-refresh-file-tree ()
  "Refresh the visible Alita file tree after icon or theme changes."
  (when (featurep 'alita-file-tree)
    (alita-file-tree-refresh-visible)))

(add-hook 'ui-icons-refresh-hook #'ui-refresh-file-tree)

(with-eval-after-load 'alita-file-tree
  (setq alita-file-tree-label-function #'ui-file-tree-label))
(when (featurep 'alita-file-tree)
  (setq alita-file-tree-label-function #'ui-file-tree-label))

(defun ui-toggle-file-tree ()
  "Toggle the file tree, using Herdr Layout when its frame mode is active."
  (interactive)
  (require 'alita-file-tree)
  (if (and (fboundp 'herdr-layout-frame-mode-active-p)
           (herdr-layout-frame-mode-active-p))
      (progn
        (require 'herdr-commands-public)
        (alita-herdr-file-tree-toggle))
    (alita-file-tree-toggle)))

(defun ui-open-startup-file-tree ()
  "Show the dashboard unless a Herdr-managed pane owns the initial view."
  (when (and (not noninteractive) (not (daemonp))
             (eq (window-buffer) (get-buffer "*scratch*")))
    (when (equal (current-message) (startup-echo-area-message))
      (message nil))
    (cond
     ;; The managed directory pane owns the initial tree and focus.
     ((equal (getenv "HERDR_EMACS_DIRECTORY") "1") nil)
     ;; Herdr Layout owns the tree and its focus transition.  The retired TUI
     ;; socket watcher must not start here.
     ((and (not (display-graphic-p))
           (getenv "HERDR_PANE_ID") (getenv "HERDR_SOCKET_PATH"))
      nil)
     ((ui-dashboard-startup)))))

(use-package alita-themes
  :if (package-installed-p 'ef-themes)
  :load-path "themes"
  :demand t)

(use-package alita-ui-dashboard
  :load-path "ui/dashboard"
  :demand t)

(use-package alita-file-tree
  :commands (alita-file-tree alita-file-tree-toggle)
  :init
  (add-hook 'emacs-startup-hook #'ui-open-startup-file-tree)
  :bind ("M-k M-b" . ui-toggle-file-tree))

(use-package alita-ui-windows
  :load-path "ui/windows"
  :demand t)

(use-package alita-integrations-herdr-file-tree
  :load-path "integrations/herdr"
  :if (equal (getenv "HERDR_EMACS_DIRECTORY") "1")
  :demand t
  :config
  (add-hook 'emacs-startup-hook #'herdr-file-tree-start))

(when (display-graphic-p)
  (setq-default line-spacing 3)
  (use-package alita-ui-icons
    :load-path "ui/icons"
    :demand t :config (ui-icons-mode 1))
  (use-package alita-ui-mode-line
    :load-path "ui/mode-line"
    :demand t :config (ui-mode-line-mode 1))
  (require 'alita-ui-dashboard-render))

(provide 'alita-ui)
