;;; init.el --- Alita Emacs entry -*- lexical-binding: t; -*-

(use-package alita-languages
  :load-path "languages"
  :demand t)

(use-package alita-editor
  :load-path "editor"
  :demand t)

(use-package alita-ui
  :load-path "ui"
  :demand t)

(use-package alita-ui-font
  :load-path "ui/font"
  :demand t)

;; Ghostel and its native module are only loaded when a terminal is
;; requested, either by `M-x ghostel' or by `M-x alita-herdr-start'.
(use-package alita-core-ghostel
  :load-path "core"
  :demand t)

(use-package ghostel
  :if (package-installed-p 'ghostel)
  :commands (ghostel ghostel-new ghostel-exec ghostel-other
             ghostel-next ghostel-previous ghostel-list-buffers)
  :config
  (alita-ghostel-ensure))

;; Public Herdr commands are autoloaded from the package command layer.
;; Loading this integration stays deferred until a command is invoked; it
;; does not load Ghostel or the Herdr frontend by itself.
(use-package alita-integrations-herdr
  :load-path "integrations/herdr"
  :commands (alita-herdr-start
             alita-herdr-stop
             alita-herdr-space-new
             alita-herdr-space-close
             alita-herdr-space-rename
             alita-herdr-space-select
             alita-herdr-space-next
             alita-herdr-space-prev
             alita-herdr-tab-new
             alita-herdr-tab-rename
             alita-herdr-tab-select
             alita-herdr-pane-split
             alita-herdr-pane-close
             alita-herdr-select-terminal
             alita-herdr-focus-agent
             alita-herdr-file-tree-toggle
             alita-herdr-file-tree-follow
             alita-herdr-file-tree-pin
             alita-herdr-open-file-at-point
             alita-herdr-sidebar-toggle
             alita-herdr-sidebar-focus-spaces
             alita-herdr-sidebar-focus-agents
             alita-herdr-commands))

(require 'alita-core)
(load custom-file 'noerror 'nomessage)
(when (display-graphic-p)
  (load-theme 'matrix t))

;; Let personal command autoloads keep their integration entry points.
(alita-user-lisp-load-autoloads alita-startup-local-indexes)
