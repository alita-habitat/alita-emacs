;;; alita-languages-markdown-xref.el --- Markdown xref chain -*- lexical-binding: t; -*-

(require 'xref)
(require 'cl-lib)

(defun markdown-xref-backend-activate ()
  "Select the Markdown xref backend for the current buffer."
  'markdown-xref-backend)

(defun markdown-xref-backend--eglot-managed-p ()
  "Return non-nil when the current buffer is managed by Eglot."
  (and (fboundp 'eglot-managed-p) (eglot-managed-p)))

(cl-defmethod xref-backend-identifier-at-point
  ((_backend (eql markdown-xref-backend)))
  (or (when (markdown-xref-backend--eglot-managed-p)
        (ignore-errors (xref-backend-identifier-at-point 'eglot)))
      (thing-at-point 'symbol t)
      ""))

(cl-defmethod xref-backend-definitions
  ((_backend (eql markdown-xref-backend)) id)
  (or (when (markdown-xref-backend--eglot-managed-p)
        (ignore-errors (xref-backend-definitions 'eglot id)))
      (when-let* ((location (obsidian-markdown-link-location-at-point)))
        (list (xref-make
               (file-name-nondirectory (car location))
               (xref-make-file-location
                (car location) (cdr location) 0))))))

(cl-defmethod xref-backend-references
  ((_backend (eql markdown-xref-backend)) id)
  (when (markdown-xref-backend--eglot-managed-p)
    (ignore-errors (xref-backend-references 'eglot id))))

(cl-defmethod xref-backend-apropos
  ((_backend (eql markdown-xref-backend)) pattern)
  (when (markdown-xref-backend--eglot-managed-p)
    (ignore-errors (xref-backend-apropos 'eglot pattern))))

(defun markdown-xref-find-definitions ()
  "Jump to a definition using the Markdown xref chain."
  (interactive)
  (let ((xref-backend-functions (list #'markdown-xref-backend-activate)))
    (xref-find-definitions
     (xref-backend-identifier-at-point 'markdown-xref-backend))))

(defun markdown-xref-find-definitions-at-mouse (event)
  "Jump to the definition at the mouse EVENT."
  (interactive "e")
  (mouse-set-point event)
  (markdown-xref-find-definitions))

(defun markdown-xref-backend-setup ()
  "Install the Markdown xref command and mouse bindings."
  (define-key markdown-mode-map (kbd "M-.") #'markdown-xref-find-definitions)
  (when (keymapp markdown-mode-mouse-map)
    (define-key markdown-mode-mouse-map [mouse-2] nil)
    (define-key markdown-mode-mouse-map [follow-link] nil)
    (define-key markdown-mode-mouse-map [mouse-1]
                #'markdown-xref-find-definitions-at-mouse))
  (define-key markdown-mode-map (kbd "C-c C-o") nil))

(add-hook 'markdown-mode-hook #'markdown-xref-backend-setup)

(provide 'alita-languages-markdown-xref)
