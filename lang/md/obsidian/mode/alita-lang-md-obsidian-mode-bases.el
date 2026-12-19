;;; alita-lang-md-obsidian-mode-bases.el --- Coordinate embedded Bases -*- lexical-binding: t; -*-

(require 'alita-lang-md-obsidian-render-bases)
(require 'alita-lang-md-obsidian-service-bases)

(require 'alita-lang-md-obsidian-document)
(defvar-local alita-obsidian-bases--pending nil)

(defvar-local alita-obsidian-bases--timers nil)

(defun alita-obsidian-bases--cancel ()
  (mapc #'cancel-timer alita-obsidian-bases--timers)
  (setq alita-obsidian-bases--timers nil)
  (dolist (job alita-obsidian-bases--pending)
    (set-marker (car job) nil)
    (when (cdr job) (funcall (cdr job))))
  (setq alita-obsidian-bases--pending nil))

(defun alita-obsidian-bases--finish (job target source line previous rows err)
  (let ((marker (car job)))
    (when-let* ((buffer (marker-buffer marker)))
      (with-current-buffer buffer
        (setq alita-obsidian-bases--pending (delq job alita-obsidian-bases--pending))
        (save-restriction
          (widen)
          (when (eq target (get-text-property marker 'alita-embed))
            (unless (and previous (not err) (equal rows (car previous)))
              ;; Follow insertions by the preceding embed, but stay at
              ;; the front of our own table when replacing it.
              (let ((start (marker-position marker)))
                (alita-obsidian-bases-replace
                 start (next-single-property-change start 'alita-embed nil (point-max))
                 target source line (alita-obsidian-bases-display target rows err))
                (set-marker marker start)))
            ;; Only a successful query may schedule a successor.  A manual
            ;; refresh retries failures, including unregistered Vaults.
            (unless err
              (alita-obsidian-bases--schedule marker target source line (list rows)))))))))

(defun alita-obsidian-bases--query (marker target source line previous)
  "Keep the previous table visible while querying its live dependencies."
  (if (not (or noninteractive (get-buffer-window (current-buffer) 'visible)))
      (alita-obsidian-bases--schedule marker target source line previous)
    (let ((job (cons marker nil)))
      (push job alita-obsidian-bases--pending)
      (setcdr job (alita-obsidian-bases-query
                   target source
                   (apply-partially #'alita-obsidian-bases--finish
                                    job target source line previous))))))

(defun alita-obsidian-bases--schedule (marker target source line result)
  (let (timer)
    (setq timer
          (run-at-time
           2 nil
           (lambda ()
             (when-let* ((buffer (marker-buffer marker)))
               (with-current-buffer buffer
                 (setq alita-obsidian-bases--timers (delq timer alita-obsidian-bases--timers))
                 (save-restriction
                   (widen)
                   (when (eq target (get-text-property marker 'alita-embed))
                     (alita-obsidian-bases--query marker target source line result))))))))
    (push timer alita-obsidian-bases--timers)))

(defun alita-obsidian-bases--start (start end target)
  ;; A marker in deleted text can land on an identical query in a new note body.
  ;; Give each occurrence its own string identity for callbacks and timers.
  (let ((target (copy-sequence target))
        (source (or (get-text-property start 'alita-source) alita-obsidian-file))
        (line (or (get-text-property start 'alita-line) 1)))
    ;; Follow preceding replacements even before our own query starts.
    (let ((pos (marker-position start)))
      (alita-obsidian-bases-replace pos end target source line (format "⏳ %s" target))
      (set-marker start pos))
    (alita-obsidian-bases--query start target source line nil)))

(defun alita-obsidian-bases--scan (beg limit)
  "Start queries only for the rendered region from BEG to LIMIT."
  (let ((pos beg) regions)
    (while (< pos limit)
      (let* ((target (get-text-property pos 'alita-embed))
             (end (next-single-property-change pos 'alita-embed nil limit)))
        (when (and (stringp target)
                   (not (string-match-p "\\`https?://" target))
                   (string-match-p "\\.base\\(?:#.*\\)?\\'" target))
          ;; Some renderers include the block separator in the property.
          (let ((limit (if (eq (char-before end) ?\n) (1- end) end)))
            (when (> limit pos)
              (push (list (copy-marker pos t) (copy-marker limit) target) regions))))
        (setq pos end)))
    (dolist (region (nreverse regions))
      (apply #'alita-obsidian-bases--start region))))

(defun alita-obsidian-bases-refresh ()
  "Requery embedded Bases in the current reading buffer."
  (interactive)
  (alita-obsidian-bases--cancel)
  (save-restriction
    (widen)
    (alita-obsidian-bases--scan (point-min) (point-max))))

(defun alita-obsidian-bases-setup ()
  "Enable Bases for the current reading buffer."
  (add-hook 'alita-obsidian-after-embed-hook #'alita-obsidian-bases--scan nil t)
  (add-hook 'alita-obsidian-after-render-hook #'alita-obsidian-bases-refresh -10 t)
  (add-hook 'alita-obsidian-before-refresh-hook #'alita-obsidian-bases--cancel nil t)
  (add-hook 'kill-buffer-hook #'alita-obsidian-bases--cancel nil t)
  (add-hook 'change-major-mode-hook #'alita-obsidian-bases--cancel nil t))

(provide 'alita-lang-md-obsidian-mode-bases)
;;; alita-lang-md-obsidian-mode-bases.el ends here
