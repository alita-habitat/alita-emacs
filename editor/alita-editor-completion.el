;;; alita-editor-completion.el --- Minibuffer completion settings -*- lexical-binding: t; -*-

(use-package vertico
  :if (package-installed-p 'vertico)
  :demand t
  :config
  (vertico-mode 1))

(defun completion-vertico-posframe-setup ()
  "Load and enable `vertico-posframe-mode' on the first minibuffer use.
The negative hook depth runs this before `vertico--setup', so even the
first completion is displayed in the child frame."
  (unless (bound-and-true-p vertico-posframe-mode)
    (require 'vertico-posframe)
    (vertico-posframe-mode 1)))

(use-package vertico-posframe
  :if (package-installed-p 'vertico-posframe)
  :defer t
  :init
  (unless (display-graphic-p)
    (add-hook 'minibuffer-setup-hook #'completion-vertico-posframe-setup -10)))

(defun consult-line-from-region ()
  "Search the current buffer, starting with the active region if any."
  (interactive)
  (let ((initial (when (use-region-p)
                   (prog1 (buffer-substring-no-properties
                           (region-beginning) (region-end))
                     (deactivate-mark)))))
    (consult-line initial (and current-prefix-arg t))))

(use-package orderless
  :if (package-installed-p 'orderless)
  :demand t)

(use-package consult
  :if (package-installed-p 'consult)
  :bind (("C-s" . consult-line-from-region)
         ("C-S-s" . consult-ripgrep))
  :config
  (setf (alist-get 'styles (alist-get 'consult-location completion-category-overrides))
        (if (featurep 'orderless) '(orderless substring) '(substring))))

(provide 'alita-editor-completion)
