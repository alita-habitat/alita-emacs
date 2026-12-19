;;; alita-lang-md-obsidian-render-bases.el --- Native Bases tables -*- lexical-binding: t; -*-

(require 'alita-lang-md-obsidian-document)
(require 'cl-lib)
(require 'subr-x)

(defun alita-obsidian-bases--link (label target)
  (propertize label 'alita-target target 'face 'link 'mouse-face 'highlight
              'help-echo target))

(defun alita-obsidian-bases--cell (value)
  (cond
   ((or (null value) (eq value :null)) "")
   ((eq value :false) "false")
   ((eq value t) "true")
   ((and (consp (car-safe value)) (symbolp (caar value)) (stringp (alist-get 'path value)))
    (alita-obsidian-bases--link
     (or (alist-get 'displayText value) (alist-get 'path value))
     (alist-get 'path value)))
   ((and (consp (car-safe value)) (symbolp (caar value)))
    (mapconcat (lambda (pair) (alita-obsidian-bases--cell (cdr pair))) value ", "))
   ((consp value)
    (mapconcat #'alita-obsidian-bases--cell value ", "))
   (t
    (replace-regexp-in-string
     "\\[\\[\\([^]|]+\\)\\(?:|\\([^]]+\\)\\)?\\]\\]"
     (lambda (link)
       (let ((target (match-string 1 link)))
         (alita-obsidian-bases--link (or (match-string 2 link) target) target)))
     (replace-regexp-in-string "[\n\r\t]+" " " (format "%s" value)) t t))))

(defun alita-obsidian-bases--row (columns row)
  (let ((path (or (alist-get 'file.path row) (alist-get 'path row))))
    (mapcar
     (lambda (column)
       (let* ((value (alist-get column row))
              (cell (alita-obsidian-bases--cell value))
              (target (cond ((memq column '(file.path path)) value)
                            ((and (stringp value) (string-suffix-p ".md" value t))
                             value)
                            ((memq column '(file.name name title)) path))))
         (if (and (stringp target) (not (string-empty-p cell))
                  (not (text-property-not-all 0 (length cell) 'alita-target nil cell)))
             (alita-obsidian-bases--link cell target)
           cell)))
     columns)))

(defvar alita-obsidian-bases-layouts nil
  "Presentation options keyed by exact embed target, including view.
For example, ((\"Projects.base#Projects\" :layout cards)
              (\"Tasks.base#Habitat\" :group area)).
GROUP names a returned column symbol.  Preserve contiguous runs and
the original row order.  Without explicit options use a flat table.")

(defun alita-obsidian-bases--cards (rows omit &optional dashboard)
  (mapconcat
   (lambda (row)
     (let* ((columns (delq omit (mapcar #'car row)))
            (cells (alita-obsidian-bases--row columns row)))
       (concat (propertize "◆ " 'face 'bold)
               (string-join
                (cl-mapcar (lambda (key cell)
                             (if (and dashboard (eq key 'entry)) cell
                               (concat (propertize (symbol-name key) 'face 'bold)
                                       "  " cell)))
                           columns cells)
                "\n  "))))
   rows "\n\n"))

(defun alita-obsidian-bases--task-id (row)
  "Read the task ID after the optional CLI icon name."
  (let ((id (alist-get 'ID row)))
    (if (stringp id) (string-trim-left id "[^,]+, *") "")))

(defun alita-obsidian-bases--order (row)
  (let ((value (alist-get 'order row)))
    (cond ((numberp value) value)
          ((stringp value) (string-to-number value))
          (t 1.0e+INF))))

(defun alita-obsidian-bases--dashboard-row (row hidden)
  "Hide auxiliary columns in ROW and translate known CLI badges."
  (let ((id (alist-get 'ID row))
        (visible (cl-remove-if (lambda (pair) (memq (car pair) hidden)) row)))
    (when (and (stringp id) (string-match "\\`\\([^,]+\\), *" id))
      (when-let* ((badge (cdr (assoc (match-string 1 id)
                                     '(("check" . "✓") ("ban" . "⊘")
                                       ("circle-play" . "▶") ("circle" . "○"))))))
        (setq visible (copy-alist visible))
        (setf (alist-get 'ID visible) (replace-match (concat badge " ") t t id))))
    visible))

(defun alita-obsidian-bases--dashboard (rows options)
  "Sort dashboard ROWS before hiding the helper fields in OPTIONS."
  (let ((hidden (plist-get options :hide))
        (group (plist-get options :group)))
    (pcase (plist-get options :sort)
      ('order (setq rows (sort rows :key #'alita-obsidian-bases--order :lessp #'<)))
      ('ID (setq rows (sort rows :key #'alita-obsidian-bases--task-id
                            :lessp #'string-version-lessp))))
    ;; Stable sorting keeps task IDs ordered within each project.
    (when group
      (setq rows (sort rows :key (lambda (row)
                                   (alita-obsidian-bases--cell (alist-get group row)))
                       :lessp #'string-lessp)))
    (mapcar (lambda (row) (alita-obsidian-bases--dashboard-row row hidden)) rows)))

(defun alita-obsidian-bases--view (target rows)
  (let* ((dashboard (alita-obsidian-document-base-layout target))
         (options (or dashboard (cdr (assoc target alita-obsidian-bases-layouts))))
         (rows (if dashboard (alita-obsidian-bases--dashboard rows options) rows))
         (render (if (eq (plist-get options :layout) 'cards)
                     (lambda (members omit)
                       (alita-obsidian-bases--cards members omit dashboard))
                   #'alita-obsidian-bases-table))
         (key (plist-get options :group)))
    (if (not (and key (cl-some (lambda (row) (assq key row)) rows)))
        (funcall render rows nil)
      (let (sections)
        (while rows
          (let* ((value (alist-get key (car rows)))
                 (label (car (alita-obsidian-bases--row
                              (list key) (list (cons key value)))))
                 members)
            (while (and rows (equal value (alist-get key (car rows))))
              (push (pop rows) members))
            (push (concat (propertize "▸ " 'face 'bold)
                          (if (string-blank-p label) "Ungrouped" label)
                          "\n" (funcall render (nreverse members) key))
                  sections)))
        (string-join (nreverse sections) "\n\n")))))

(defun alita-obsidian-bases-table (rows &optional omit)
  "Format ROWS in returned order, hiding optional column OMIT."
  (let* ((columns (delq omit (cl-remove-duplicates
                              (cl-loop for row in rows append (mapcar #'car row))
                              :from-end t)))
         (header (mapcar (lambda (key) (propertize (symbol-name key) 'face 'bold))
                         columns))
         (lines (cons header (mapcar (apply-partially #'alita-obsidian-bases--row columns)
                                     rows)))
         (widths (mapcar #'string-width header)))
    (dolist (line (cdr lines))
      (setq widths (cl-mapcar #'max widths (mapcar #'string-width line))))
    (mapconcat
     (lambda (line)
       (string-trim-right
        (string-join
         (cl-mapcar (lambda (cell width)
                      (concat cell (make-string (- width (string-width cell)) ?\s)))
                    line widths)
         "  │ ")))
     lines "\n")))

(defun alita-obsidian-bases-display (target rows err)
  "Return native text for TARGET, isolating any query or formatting error."
  (condition-case failure
      (cond (err (propertize (format "⚠ %s — %s" target err) 'face 'error))
            (rows (alita-obsidian-bases--view target rows))
            (t (format "%s — 0 rows" target)))
    (error (propertize (format "⚠ %s — %s" target (error-message-string failure))
                       'face 'error))))

(defun alita-obsidian-bases-replace (start end target source line text)
  "Replace START to END with TEXT and keep TARGET, SOURCE and LINE for refresh."
  (let ((properties (list 'alita-bases-result t 'alita-embed target
                          'alita-source source 'alita-line line))
        (inhibit-read-only t))
    (with-silent-modifications
      (save-excursion
        (goto-char start)
        (delete-region start end)
        (insert text)
        (add-text-properties start (point) properties)))))

(provide 'alita-lang-md-obsidian-render-bases)
;;; alita-lang-md-obsidian-render-bases.el ends here
