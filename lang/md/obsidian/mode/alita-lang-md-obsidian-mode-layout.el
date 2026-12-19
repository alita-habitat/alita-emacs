;;; alita-lang-md-obsidian-mode-layout.el --- Reader columns -*- lexical-binding: t; -*-
(require 'disp-table)
(require 'alita-lang-md-shared-vault)
(require 'alita-lang-md-obsidian-document)

(defun alita-obsidian-layout-prose-width (window)
  "Return the prose limit for WINDOW in pixels (columns on terminals)."
  (if (display-graphic-p (window-frame window)) 700 100))

(defvar-local alita-obsidian-layout-width-function #'alita-obsidian-layout-prose-width
  "Function of WINDOW returning the reader width limit in pixels or TTY columns.
Called in the reader buffer so a dashboard can choose a different limit.")

(defvar-local alita-obsidian-layout--enabled nil
  "Whether this buffer uses the reader layout.")

(defvar alita-obsidian-layout--minimum (cons 0 0)
  "Shrinkable margins, shared by identity with newly split windows.")

(defun alita-obsidian-layout--release (window)
  (when (eq (window-parameter window 'min-margins) alita-obsidian-layout--minimum)
    (set-window-parameter window 'min-margins nil)))

(defun alita-obsidian-layout--buffer-change (window)
  ;; Emacs runs this hook in both the previous and the new buffer.
  (unless (buffer-local-value 'alita-obsidian-layout--enabled (window-buffer window))
    (alita-obsidian-layout--release window)))

(defun alita-obsidian-layout--fit (window)
  ;; Splits and frame resizes check the minimum before size hooks can
  ;; refit the column.  Leave explicit user minima alone.
  (unless (window-parameter window 'min-margins)
    (set-window-parameter window 'min-margins alita-obsidian-layout--minimum))
  ;; After a large shrink Emacs clamps the body to zero.  Drop the stale
  ;; margins before measuring, since adding them back would overestimate it.
  (when (zerop (window-body-width window t))
    (set-window-margins window nil nil))
  ;; Recover the pre-margin width, excluding fringes, dividers and scrollbars.
  ;; Using total columns instead would lose fractional cells on pixel resizes.
  (let* ((cell (frame-char-width (window-frame window)))
         (old (window-margins window))
         (available (+ (window-body-width window t)
                       (* cell (+ (or (car old) 0) (or (cdr old) 0)))))
         (limit (funcall alita-obsidian-layout-width-function window))
         (padding (min 2 (/ available (* 36 cell))))
         (margin (max padding (ceiling (- available limit) (* 2 cell))))
         (width (and (> margin 0) margin)))
    (unless (equal old (cons width width))
      (set-window-margins window width width))))

(defun alita-obsidian-layout-update (&optional _window)
  "Fit each view independently before shared grids and images measure it."
  (dolist (window (get-buffer-window-list nil nil t))
    (alita-obsidian-layout--fit window)))

(defun alita-obsidian-layout--reset ()
  (setq alita-obsidian-layout--enabled nil)
  (dolist (window (get-buffer-window-list nil nil t))
    (alita-obsidian-layout--release window)
    (set-window-margins window nil nil)))

(defun alita-obsidian-layout-setup ()
  "Install display-only wrapping and window-local margins for this reader."
  ;; Resolve the vault path once, before the first fit.  Both inline and
  ;; external Bases use the same dashboard paths.
  (when-let* ((file alita-obsidian-file)
              ((member (file-name-nondirectory file) '("Emacs.md" "Habitat.md")))
              (root (alita-md-vault-root file))
              (pixels (pcase (file-relative-name file root)
                        ("Gemini/Habitat/Emacs/Emacs.md" 1280)
                        ("Gemini/Habitat/Habitat.md" 1320))))
    (setq-local alita-obsidian-layout-width-function
                (lambda (window)
                  ;; Use the same 700 px to 100 columns ratio as prose.
                  (if (display-graphic-p (window-frame window))
                      pixels (/ pixels 7)))))
  (setq-local alita-obsidian-layout--enabled t
              left-margin-width nil right-margin-width nil
              truncate-lines nil truncate-partial-width-windows nil
              word-wrap t
              fringe-indicator-alist
              (cons '(continuation nil nil)
                    (assq-delete-all 'continuation (copy-sequence fringe-indicator-alist)))
              buffer-display-table
              (copy-sequence (or buffer-display-table standard-display-table
                                 (make-display-table))))
  (set-display-table-slot buffer-display-table 'wrap ?\s)
  (add-hook 'window-size-change-functions #'alita-obsidian-layout-update -50 t)
  (add-hook 'window-buffer-change-functions #'alita-obsidian-layout--buffer-change nil t)
  (add-hook 'kill-buffer-hook #'alita-obsidian-layout--reset nil t)
  (add-hook 'change-major-mode-hook #'alita-obsidian-layout--reset nil t)
  (alita-obsidian-layout-update))

(provide 'alita-lang-md-obsidian-mode-layout)
;;; alita-lang-md-obsidian-mode-layout.el ends here
