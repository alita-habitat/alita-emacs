;;; alita-lang-md-obsidian-render-table.el --- Markdown grids -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'map)
(require 'subr-x)
(require 'alita-lang-md-obsidian-render-style)

(defface alita-obsidian-render-table-header
  '((t :inherit alita-obsidian-section :weight bold))
  "Heading cells in ordinary Markdown tables." :group 'alita-obsidian)

(defface alita-obsidian-render-table-rule
  '((((background dark)) :background "#78899e")
    (t :background "#8393a4"))
  "Solid grid lines, independent of box glyph metrics." :group 'alita-obsidian)

(defface alita-obsidian-render-table-horizontal
  '((((background dark)) :overline "#78899e")
    (t :overline "#8393a4"))
  "Horizontal rules across the padding above each row." :group 'alita-obsidian)

(cl-defstruct alita-obsidian-render-table rows align columns geometry)

(defun alita-obsidian-render-table--measure (text)
  (if (display-graphic-p) (string-pixel-width text (current-buffer))
    (string-width text)))

(defun alita-obsidian-render-table--geometry ()
  ;; Shared text must fit every view.  Leave room for the cursor at EOL.
  (let* ((windows (or (get-buffer-window-list nil nil t) (list (selected-window))))
         (unit (max 1 (alita-obsidian-render-table--measure " "))))
    (list (max 1 (- (apply #'min (mapcar (lambda (w) (window-body-width w t)) windows))
                    unit))
          unit (alita-obsidian-render-table--measure "\u4e2dW") (display-graphic-p))))

(defun alita-obsidian-render-table--widths (rows count available minimum)
  "Cap long columns equally, redistributing space unused by short columns."
  (let ((widths (make-vector count minimum)))
    (dolist (row rows)
      (cl-loop for cell in (cdr row) for i from 0 do
               (dolist (part (split-string cell "\n" nil))
                 (aset widths i (max (aref widths i)
                                     (alita-obsidian-render-table--measure part))))))
    (let ((remaining count))
      (dolist (i (sort (number-sequence 0 (1- count))
                       (lambda (a b) (< (aref widths a) (aref widths b)))))
        (aset widths i (min (aref widths i) (max minimum (/ available remaining))))
        (cl-decf available (aref widths i))
        (cl-decf remaining)))
    widths))

(defun alita-obsidian-render-table--wrap (cell width)
  "Return (OFFSET . TEXT) fragments without stripping spaces or inline faces."
  (let ((base 0) result)
    (dolist (part (split-string cell "\n" nil))
      (if (<= (alita-obsidian-render-table--measure part) width)
          (push (cons base part) result)
        ;; Probe whole styled substrings so kerning and fallback fonts count.
        ;; Exponential bounds keep the work local even for very long URLs.
        (let* ((pos 0)
               (ends (vconcat (cons 0 (mapcar (lambda (g) (cl-incf pos (length g)))
                                               (string-glyph-split part)))))
               (last (1- (length ends))) (i 0))
          (while (< i last)
            (let ((lo (1+ i)) (hi (min last (+ i 2))) (start (aref ends i)))
              (cl-flet ((fits (n)
                          (<= (alita-obsidian-render-table--measure
                               (substring part start (aref ends n))) width)))
                (while (and (< hi last) (fits hi))
                  (setq lo hi hi (min last (+ hi (- hi i)))))
                (while (< lo hi)
                  (let ((mid (/ (+ lo hi 1) 2)))
                    (if (fits mid) (setq lo mid) (setq hi (1- mid))))))
              ;; Prefer a nearby word break, never strand a long word.
              (when (< lo last)
                (let ((j lo))
                  (while (and (> j (+ i (/ (- lo i) 2)))
                              (/= (aref part (1- (aref ends j))) ?\s))
                    (cl-decf j))
                  (when (> j (+ i (/ (- lo i) 2))) (setq lo j))))
              (push (cons (+ base start) (substring part start (aref ends lo))) result)
              (setq i lo)))))
      (cl-incf base (1+ (length part))))
    (nreverse result)))

(defun alita-obsidian-render-table--space (width)
  (if (display-graphic-p)
      (insert (propertize " " 'display `(space :width (,width))))
    (insert (make-string width ?\s))))

(defun alita-obsidian-render-table--vertical ()
  (insert (if (display-graphic-p)
              (propertize "│" 'face 'alita-obsidian-render-table-rule
                          'display '(space :width (1)))
            "│")))

(defun alita-obsidian-render-table--rule (widths pad kind line)
  (let ((start (point))
        (chars (pcase kind ('top "┌─┬┐") ('head "╞═╪╡") ('bottom "└─┴┘") (_ "├─┼┤")))
        (height (if (eq kind 'head) 2 1)))
    ;; Each junction extends the vertical through the padding.  Overlines
    ;; stay thin regardless of the font's descent or reader line spacing.
    (cl-flet ((segment (index width)
                (if (display-graphic-p)
                    (insert (propertize (string (aref chars index))
                                        'display `(space :width (,width) :height (,height) :ascent 100)
                                        'line-spacing 0
                                        'face (if (or (eq kind 'bottom) (= index 1))
                                                  'alita-obsidian-render-table-horizontal
                                                'alita-obsidian-render-table-rule)))
                  (insert-char (aref chars index) width))))
      (segment 0 1)
      (cl-loop for width across widths for i from 0 do
               (when (> i 0) (segment 2 1))
               (segment 1 (+ width pad pad)))
      (segment 3 1))
    (insert (propertize "\n" 'line-spacing 0 'line-height (list height height)
                        'face '(:height 10)))
    (put-text-property start (point) 'alita-line line)))

(defun alita-obsidian-render-table--row (row index widths pad align line column)
  (let ((parts (cl-loop for w across widths for i from 0
                        collect (alita-obsidian-render-table--wrap (or (nth i row) "") w))))
    (while (cl-some #'identity parts)
      (let ((start (point)))
        (alita-obsidian-render-table--vertical)
        (cl-loop for tail on parts for w across widths for i from 0
                 for fragment = (pop (car tail))
                 for text = (or (cdr fragment) "")
                 for gap = (max 0 (- w (alita-obsidian-render-table--measure text)))
                 for left = (pcase (nth i align)
                              ("right" gap) ("center" (/ gap 2)) (_ 0))
                 do (alita-obsidian-render-table--space (+ pad left))
                 (let ((beg (point)))
                   (insert text)
                   (put-text-property beg (point) 'alita-table-fragment
                                      (list index (+ column i) (car fragment))))
                 (alita-obsidian-render-table--space (+ pad (- gap left)))
                 (alita-obsidian-render-table--vertical))
        (insert (propertize "\n" 'line-spacing 0))
        (put-text-property start (point) 'alita-line line)))))

(defun alita-obsidian-render-table--draw (table line geometry)
  (pcase-let* ((`(,limit ,unit ,sample ,gui) geometry)
               (columns (alita-obsidian-render-table-columns table))
               (rows (alita-obsidian-render-table-rows table))
               (start (point))
               (minimum (if gui sample 2))
               ;; If even one glyph per column cannot fit, continue the
               ;; logical row in bands, retaining the original cell order.
               (count (min columns (max 1 (/ (1- limit) (+ minimum (if gui 3 1))))))
               (pad (min unit (max (if gui 1 0)
                                   (/ (- (/ (1- limit) count) minimum 1) 2))))
               (budget (- limit 1 (* count (1+ (* 2 pad)))))
               (widths (if (= count columns)
                           (alita-obsidian-render-table--widths rows count budget minimum)
                         (make-vector count (max 1 (/ budget count))))))
    (alita-obsidian-render-table--rule widths pad 'top line)
    (cl-loop for tail on rows for row = (car tail) for i from 0
             for source = (+ line (car row)) do
             (cl-loop for column from 0 below columns by count do
                      (when (> column 0)
                        (alita-obsidian-render-table--rule widths pad nil source))
                      (alita-obsidian-render-table--row
                       (nthcdr column (cdr row)) i widths pad
                       (nthcdr column (alita-obsidian-render-table-align table))
                       source column))
             (alita-obsidian-render-table--rule
              widths pad (cond ((null (cdr tail)) 'bottom) ((zerop i) 'head)) source))
    (when gui
      (insert (propertize "\n" 'face '(:height 0.5) 'line-spacing 0
                          'alita-line (+ line (caar (last rows))))))
    (setf (alita-obsidian-render-table-geometry table) geometry)
    (put-text-property start (point) 'alita-table table)))

(defun alita-obsidian-render-table (node line render)
  "Render NODE at LINE.  Cache styled cells with relative source lines."
  (let* ((children (alist-get 'children node))
         (count (cl-loop for row in children maximize (length (alist-get 'children row))))
         (rows
          (with-temp-buffer
            (cl-loop for row in children for first = t then nil
                     for source = (or (map-nested-elt row '(position start line)) line)
                     collect
                     (cons (- source line)
                           (cl-loop for cell in (alist-get 'children row)
                                    do (erase-buffer)
                                    (funcall render cell source)
                                    ;; Keep inline targets, but never insert an embed body
                                    ;; into a grid.  Tabs must have a fixed width before layout.
                                    (remove-list-of-text-properties (point-min) (point-max)
                                                                    '(alita-embed))
                                    (subst-char-in-region (point-min) (point-max) ?\t ?\s)
                                    (when first
                                      (add-face-text-property (point-min) (point-max)
                                                              'alita-obsidian-render-table-header t))
                                    collect (buffer-string)))))))
    (when (and count (> count 0))
      (alita-obsidian-render-table--draw
       (make-alita-obsidian-render-table :rows rows :columns count :align (alist-get 'align node))
       line (alita-obsidian-render-table--geometry)))))

(defun alita-obsidian-render-table--relocate (pos beg middle end)
  "Find POS in replacement BEG..MIDDLE before deleting MIDDLE..END."
  (when (and (<= middle pos) (< pos end) (get-text-property pos 'alita-table))
    (let* ((key 'alita-table-fragment)
           (source (get-text-property pos 'alita-source))
           (line (get-text-property pos 'alita-line))
           (fragment (get-text-property pos key))
           (offset (when fragment
                     (+ (nth 2 fragment) (- pos (previous-single-property-change
                                                (1+ pos) key nil middle)))))
           (p beg) best distance)
      (while (< p middle)
        (let* ((new (get-text-property p key))
               (next (next-single-property-change p key nil middle)))
          (when (and new (equal source (get-text-property p 'alita-source))
                     (or (null fragment)
                         (and (= (car fragment) (car new)) (= (cadr fragment) (cadr new)))))
            (let ((delta (abs (- line (get-text-property p 'alita-line)))))
              (when (and (or (null distance) (< delta distance)
                             (and offset (= delta distance)))
                         (or (null offset) (<= (nth 2 new) offset)))
                (setq distance delta
                      best (if offset (min (1- next) (+ p (- offset (nth 2 new)))) p)))))
          (setq p next)))
      best)))

(defun alita-obsidian-render-table-restore (beg middle end)
  "Preserve per-window positions in tables replaced during refresh or resize."
  (dolist (window (get-buffer-window-list nil nil t))
    ;; Window starts normally point at a border.  Anchor to the first
    ;; fragment on that visual line, including wrapped continuation lines.
    (when-let* ((top (window-start window))
                ((<= middle top)) ((< top end)) ((get-text-property top 'alita-table))
                (anchor (save-excursion
                          (goto-char top)
                          (or (and (get-text-property top 'alita-table-fragment) top)
                              (next-single-property-change top 'alita-table-fragment
                                                           nil (line-end-position)))))
                (start (alita-obsidian-render-table--relocate anchor beg middle end)))
      (set-window-start window (save-excursion (goto-char start) (line-beginning-position)) t))
    (when-let* ((pos (alita-obsidian-render-table--relocate (window-point window) beg middle end)))
      (set-window-point window pos)))
  (when-let* ((pos (alita-obsidian-render-table--relocate (point) beg middle end)))
    (goto-char pos)))

(defun alita-obsidian-render-table-reflow ()
  "Rebuild only grids whose available width or font metrics changed."
  (let ((p (point-min)) (inhibit-read-only t) (modified (buffer-modified-p))
        geometry)
    (unwind-protect
        (while (< p (point-max))
          (let ((table (get-text-property p 'alita-table))
                (end (next-single-property-change p 'alita-table nil (point-max))))
            (when (and table
                       (not (equal (alita-obsidian-render-table-geometry table)
                                   (or geometry (setq geometry (alita-obsidian-render-table--geometry))))))
              (let ((line (get-text-property p 'alita-line))
                    (source (get-text-property p 'alita-source))
                    (size (- end p)))
                ;; Insert first so surrounding fold overlays and tail markers
                ;; survive even when the table occupies the entire fold.
                (setq end
                      (save-excursion
                        (goto-char p)
                        (alita-obsidian-render-table--draw
                         (copy-alita-obsidian-render-table table) line geometry)
                        (put-text-property p (point) 'alita-source source)
                        (point)))
                (alita-obsidian-render-table-restore p end (+ end size))
                (delete-region end (+ end size))))
            (setq p end)))
      (restore-buffer-modified-p modified))))

(provide 'alita-lang-md-obsidian-render-table)
;;; alita-lang-md-obsidian-render-table.el ends here
