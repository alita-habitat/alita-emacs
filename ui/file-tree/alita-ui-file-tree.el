;;; alita-ui-file-tree.el --- Compatibility load entry for Alita File Tree -*- lexical-binding: t; -*-

;;; Commentary:

;; Historical emacs.d feature name for the file tree.  The implementation is
;; provided by the standalone Alita File Tree plugin; this entry only loads
;; that plugin and preserves the old feature name.

;;; Code:

(require 'file-tree)
(provide 'alita-ui-file-tree)

;;; alita-ui-file-tree.el ends here
