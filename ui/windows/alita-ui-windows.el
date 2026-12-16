;;; alita-ui-windows.el --- Window selection -*- lexical-binding: t; -*-

;;; Commentary:

;; Window interaction configuration.  Window selection uses ace-window's
;; native command and is loaded on demand from its key binding.

;;; Code:

(defconst alita-ui-windows-labels
  (number-sequence ?a ?z)
  "Labels for selecting windows in the current frame.")

(use-package ace-window
  :if (package-installed-p 'ace-window)
  :commands (ace-select-window)
  :bind ("C-x o" . ace-select-window)
  :config
  (setq aw-keys alita-ui-windows-labels
        aw-scope 'frame
        aw-dispatch-when-more-than 1
        aw-dispatch-alist nil
        aw-make-frame-char nil))

(provide 'alita-ui-windows)
;;; alita-ui-windows.el ends here
