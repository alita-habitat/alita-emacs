;;; alita-lang-md-obsidian-render-callout.el --- Reader folds -*- lexical-binding: t; -*-
(require 'alita-lang-md-obsidian-render-style)

(defvar alita-obsidian-render--callout-path nil
  "Enclosing Callout titles and types, independent of source offsets.")

(defun alita-obsidian-render--set-fold (body closed)
  (overlay-put body 'invisible closed)
  (let ((start (or (previous-single-property-change (overlay-start body) 'alita-fold)
                   (point-min))))
    (with-silent-modifications
      (put-text-property start (1+ start) 'display (if closed "▸" "▾")))))

(defun alita-obsidian-render-restore-folds (beg middle end)
  "Match new folds in BEG..MIDDLE to old ones in MIDDLE..END.
Match repeated paths in document order.  A changed +/- resets the fold."
  (let ((states (make-hash-table :test #'equal)))
    (dolist (body (sort (overlays-in middle end)
                        (lambda (a b) (> (overlay-start a) (overlay-start b)))))
      (when-let* ((key (overlay-get body 'alita-fold-path)))
        (push (overlay-get body 'invisible) (gethash key states))))
    (when (> (hash-table-count states) 0)
      (dolist (body (sort (overlays-in beg middle)
                          (lambda (a b) (< (overlay-start a) (overlay-start b)))))
        (when-let* ((key (overlay-get body 'alita-fold-path))
                    (saved (gethash key states)))
          (alita-obsidian-render--set-fold body (car saved))
          (puthash key (cdr saved) states))))))

(defun alita-obsidian-render-toggle ()
  "Toggle the Callout at the current header without changing its children."
  (interactive)
  (let ((body (get-text-property (point) 'alita-fold)))
    (when (and (overlayp body) (eq (overlay-buffer body) (current-buffer)))
      (alita-obsidian-render--set-fold body (not (overlay-get body 'invisible))))))

(defconst alita-obsidian-render--title-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map [tab] #'alita-obsidian-render-toggle)
    (define-key map (kbd "TAB") #'alita-obsidian-render-toggle)
    map)
  "Leave Return and clicks on title links to reader navigation.")

(defconst alita-obsidian-render-callout-map
  (let ((map (copy-keymap alita-obsidian-render--title-link-map)))
    (define-key map [return] #'alita-obsidian-render-toggle)
    (define-key map (kbd "RET") #'alita-obsidian-render-toggle)
    (define-key map [mouse-1]
                (lambda (event)
                  (interactive "e")
                  (mouse-set-point event)
                  (alita-obsidian-render-toggle)))
    map))

(defun alita-obsidian-render--fold (start beg closed path)
  "Make START..BEG control the body through point, keyed by PATH."
  ;; An evaporating overlay follows replacements inside its body.
  (let ((body (make-overlay beg (point))))
    (overlay-put body 'alita-fold-path path)
    (overlay-put body 'evaporate t)
    (overlay-put body 'invisible closed)
    (put-text-property start beg 'alita-fold body)
    (let ((p start))
      (while (< p beg)
        (let ((end (next-single-property-change p 'alita-target nil beg)))
          (if (get-text-property p 'alita-target)
              (put-text-property p end 'keymap alita-obsidian-render--title-link-map)
            (add-text-properties
             p end (list 'keymap alita-obsidian-render-callout-map
                         'mouse-face 'highlight 'help-echo "TAB toggle folding")))
          (setq p end))))))

(defun alita-obsidian-render--base-source (child line render)
  "Keep embedded query source accessible without filling the dashboard."
  (let ((start (point))
        (source (or (alist-get 'line (alist-get 'start (alist-get 'position child))) line)))
    (insert (propertize "▾" 'display "▸")
            (propertize " Bases query source\n" 'face 'shadow))
    (put-text-property start (point) 'alita-line source)
    (let ((beg (point)))
      (funcall render child line)
      (alita-obsidian-render--fold
       start beg t (cons 'base alita-obsidian-render--callout-path)))))

(defun alita-obsidian-render-callout (node line render)
  "Insert NODE at source LINE using RENDER for each child.
A title is a paragraph on the marker line.  Without one, keep
the first paragraph in the fold and supply the Callout type."
  (let* ((meta (alist-get 'callout node))
         (kind (downcase (or (alist-get 'type meta) "note")))
         (wave (equal kind "wave"))
         (fold (alist-get 'fold meta))
         (toggle (member fold '("+" "-")))
         (children (alist-get 'children node))
         (first (car children))
         (pos (alist-get 'start (alist-get 'position first)))
         (title (and (equal (alist-get 'type first) "paragraph")
                     (= line (or (alist-get 'line pos) line))
                     (pop children)))
         (start (point)))
    (when toggle (insert (propertize "▾" 'display (if (equal fold "-") "▸" "▾")) " "))
    (when wave (insert "WAVE "))
    (if title
        (funcall render title line)
      (unless wave (insert (capitalize kind)))
      (insert "\n"))
    (alita-obsidian-render-style-title start (point) kind)
    (let* ((beg (point))
           (alita-obsidian-render--callout-path
            (cons (list kind fold (buffer-substring-no-properties start beg))
                  alita-obsidian-render--callout-path)))
      (put-text-property start beg 'alita-callout
                         (mapcar #'car alita-obsidian-render--callout-path))
      (dolist (child children)
        (let ((row (point)))
          (if (and (equal (alist-get 'type child) "code")
                   (equal (alist-get 'lang child) "base"))
              (alita-obsidian-render--base-source child line render)
            (funcall render child line))
          (when (and wave (< row (point)) (equal (alist-get 'type child) "paragraph"))
            (add-text-properties row (point) '(line-prefix "  " wrap-prefix "  "))
            (alita-obsidian-render-style-wave-row row (point)))))
      (when (and toggle (< beg (point)))
        (alita-obsidian-render--fold
         start beg (equal fold "-") alita-obsidian-render--callout-path)))))

(provide 'alita-lang-md-obsidian-render-callout)
;;; alita-lang-md-obsidian-render-callout.el ends here
