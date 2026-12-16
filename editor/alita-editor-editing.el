;;; alita-editor-editing.el --- Global editing settings -*- lexical-binding: t; -*-

(global-auto-revert-mode t)
(delete-selection-mode t)

(setq mouse-1-double-click-prefer-symbols t)

(defun select-next-region-match (replace)
  "Select the next match for the region, keeping this selection unless REPLACE."
  (unless (require 'multiple-cursors nil t)
    (user-error "Multiple Cursors is unavailable"))
  (let* ((start (region-beginning))
         (end (region-end))
         (bounds (save-excursion
                   (goto-char start)
                   (bounds-of-thing-at-point 'symbol)))
         (text (regexp-quote (buffer-substring-no-properties start end)))
         (pattern (if (equal bounds (cons start end))
                      (concat "\\_<" text "\\_>")
                    text))
         (selected (cons (cons start end)
                         (mapcar (lambda (cursor)
                                   (cons (mc/cursor-beg cursor)
                                         (mc/cursor-end cursor)))
                                 (mc/all-fake-cursors))))
         (case-fold-search nil)
         (match (save-excursion
                  (goto-char end)
                  (or (find-unselected-region-match pattern nil selected)
                      (progn
                        (goto-char (point-min))
                        (find-unselected-region-match pattern end selected))))))
    (unless match
      (user-error "No more unselected matches"))
    (unless replace
      (mc/create-fake-cursor-at-point))
    (goto-char (cdr match))
    (push-mark (car match) t t)
    (mc/maybe-multiple-cursors-mode)))

(defun find-unselected-region-match (pattern limit selected)
  "Find PATTERN before LIMIT, excluding the SELECTED regions."
  (catch 'match
    (while (re-search-forward pattern limit t)
      (let ((start (match-beginning 0))
            (end (match-end 0)))
        (unless (seq-some (lambda (region)
                            (and (< start (cdr region)) (< (car region) end)))
                          selected)
          (throw 'match (cons start end)))))))

(defun select-identifier-or-next-match ()
  "Select the identifier at point or add the next match for the region."
  (interactive)
  (if (use-region-p)
      (select-next-region-match nil)
    (let ((bounds (bounds-of-thing-at-point 'symbol)))
      (unless bounds
        (user-error "No identifier at point"))
      (goto-char (cdr bounds))
      (push-mark (car bounds) t t))))

(defun skip-region-match ()
  "Replace the latest selection with the next match."
  (interactive)
  (unless (use-region-p)
    (user-error "Select a match first"))
  (select-next-region-match t))

(keymap-global-set "C-d" #'select-identifier-or-next-match)
(keymap-global-set "C-k C-d" #'skip-region-match)

(with-eval-after-load 'multiple-cursors-core
  (add-to-list 'mc/cmds-to-run-once #'select-identifier-or-next-match)
  (add-to-list 'mc/cmds-to-run-once #'skip-region-match))

(provide 'alita-editor-editing)
