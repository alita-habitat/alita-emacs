;;; alita-editor.el --- Editing defaults and completion -*- lexical-binding: t; -*-

(use-package alita-keys-unbind :load-path "keys" :demand t)
(require 'alita-editor-editing)
(require 'alita-editor-backup)
(require 'alita-keys)
(require 'alita-editor-completion)

(provide 'alita-editor)
