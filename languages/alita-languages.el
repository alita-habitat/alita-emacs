;;; alita-languages.el --- Language configuration entry -*- lexical-binding: t; -*-

(use-package alita-languages-markdown
  :if (package-installed-p 'markdown-mode)
  :load-path "languages/markdown"
  :demand t)

;; Keep code actions available through ElDoc and M-x without gutter icons.
(with-eval-after-load 'eglot
  (setq eglot-code-action-indications '(eldoc-hint)))

;; Diagnostics keep their inline underline without reserving a margin.
(with-eval-after-load 'flymake
  (setq flymake-fringe-indicator-position nil
        flymake-margin-indicator-position nil))

(provide 'alita-languages)
