;;; alita-lang-md-obsidian-render-embed.el --- Inline transclusions -*- lexical-binding: t; -*-
(require 'subr-x)
(require 'alita-lang-md-obsidian-render-style)

(declare-function alita-obsidian-render-node "alita-lang-md-obsidian-render" (node file))

(defun alita-obsidian-render-embed-width (alias)
  "Fit an image to the narrowest visible window and optional ALIAS."
  (let ((windows (or (get-buffer-window-list nil nil t) (list (selected-window)))))
    (min (if (and alias (string-match "\\`\\([0-9]+\\)\\(?:x[0-9]+\\)?\\'" alias))
             (max 1 (string-to-number (match-string 1 alias)))
           most-positive-fixnum)
         (apply #'min (mapcar (lambda (win)
                                (max 1 (- (window-body-width win t)
                                          (frame-char-width (window-frame win)))))
                              windows)))))

(defmacro alita-obsidian-render-embed--with-edit (&rest body)
  "Update the reader without adding undo entries or marking it edited."
  (declare (indent 0))
  `(let ((inhibit-read-only t)
         (buffer-undo-list t)
         (modified (buffer-modified-p)))
     (unwind-protect
         (save-restriction
           (widen)
           (save-excursion ,@body))
       (restore-buffer-modified-p modified))))

(defun alita-obsidian-render-embed-slot (beg end)
  "Keep the link at BEG..END navigable and reserve space for its body."
  (alita-obsidian-render-embed--with-edit
   (goto-char end)
   (insert "\n\n")
   (set-text-properties end (point) nil)
   (let ((slot (make-overlay beg (point) nil t nil)))
     (overlay-put slot 'evaporate t)
     (overlay-put slot 'header-length (1+ (- end beg)))
     (unless (get-text-property beg 'alita-target)
       (put-text-property beg end 'alita-target (get-text-property beg 'alita-embed)))
     slot)))

(defun alita-obsidian-render-embed-line-height ()
  "Return the reader's image row height, or nil on a terminal."
  (when (display-graphic-p)
    (let ((line-spacing (or (plist-get default-text-properties 'line-spacing)
                            line-spacing)))
      (max 1 (default-line-height)))))

(defun alita-obsidian-render-embed--rows (image file step)
  "Insert contiguous pixel slices of IMAGE, falling back to FILE's name."
  (let* ((size (and step (image-size image t)))
         (height (cdr size)))
    (if (and height (> height step))
        (let ((y 0))
          (alita-obsidian-render-style-leading)
          (while (< y height)
            (when (> y 0) (insert "\n"))
            (insert (propertize " " 'display
                                (list (list 'slice 0 y (car size) (min step (- height y)))
                                      image)))
            (setq y (+ y step))))
      (insert (propertize (file-name-nondirectory file) 'display image)))))

(defun alita-obsidian-render-embed--image (slot file width)
  "Rebuild SLOT at WIDTH, keeping each window at its relative image row."
  (let* ((header (overlay-start slot))
         (target (get-text-property header 'alita-target))
         (beg (+ header (overlay-get slot 'header-length)))
         (end (1- (overlay-end slot)))
         (step (alita-obsidian-render-embed-line-height))
         (image (create-image file nil nil :max-width width))
         (was-sliced (eq (car-safe (car-safe (get-text-property beg 'display))) 'slice))
         (pos (point))
         (old-mark (mark t))
         (deactivate-mark nil)
         (windows (mapcar (lambda (w) (list w (window-start w) (window-point w)))
                          (get-buffer-window-list nil nil t)))
         finish)
    (unless image (error "Cannot display image"))
    (alita-obsidian-render-embed--with-edit
      (delete-region beg end)
      (goto-char beg)
      (alita-obsidian-render-embed--rows image file step)
      (setq finish (point))
      (add-text-properties beg finish
                           (list 'alita-target target 'help-echo target
                                 'alita-source (get-text-property header 'alita-source)
                                 'alita-line (get-text-property header 'alita-line)
                                 'mouse-face 'highlight))
      ;; Include the slot's terminating newline.  Its font metrics and
      ;; extra leading would otherwise separate adjacent image rows.
      (add-text-properties beg (1+ finish) '(line-height t line-spacing 0))
      ;; A normal newline on the last slice can lift its baseline and
      ;; leave a seam.  Use the existing paragraph newline as the gap.
      (when (eq (char-after (1+ finish)) ?\n)
        (if (get-text-property (1+ finish) 'alita-body-end)
            (progn
              (put-text-property (1+ finish) (+ finish 2) 'alita-image-end t)
              (alita-obsidian-render-style-boundary (+ finish 2)))
          (put-text-property finish (1+ finish) 'invisible t)
          (unless (get-text-property (1+ finish) 'line-height)
            (add-text-properties (1+ finish) (+ finish 2)
                                 '(line-height t alita-image-end t)))))
      ;; An invisible prefix shifts the first slice's mouse hit box by a row.
      (when (get-text-property header 'alita-auto-label)
        (put-text-property header beg 'display "")))
    (overlay-put slot 'image-path file)
    (overlay-put slot 'image-step step)
    (let* ((sliced (eq (car-safe (car-safe (get-text-property beg 'display))) 'slice))
           (map-pos
            (lambda (old)
              (when (and (< beg end) (<= beg old end))
                (cond
                 ((= old end) finish)
                 ;; Each row occupies a space and a newline.  Map the
                 ;; first and last rows exactly, rounding in row units.
                 ((and was-sliced sliced)
                  (+ beg (* 2 (round (* (/ (- old beg) 2) (- finish beg 1))
                                     (- end beg 1)))))
                 ((or was-sliced sliced) beg)
                 (t (min old (1- finish))))))))
      (when-let* ((new (funcall map-pos pos))) (goto-char new))
      (when-let* ((new (and old-mark (funcall map-pos old-mark))))
        (set-marker (mark-marker) new))
      (dolist (entry windows)
        (when-let* ((new (funcall map-pos (nth 2 entry))))
          (set-window-point (car entry) new))
        (when-let* ((new (funcall map-pos (cadr entry))))
          (set-window-start (car entry) new t))))
    (cons beg finish)))

(defun alita-obsidian-render-embed-resize (slot width)
  "Reflow the cached image in SLOT to WIDTH."
  (alita-obsidian-render-embed--image slot (overlay-get slot 'image-path) width))

(defun alita-obsidian-render-embed-body (slot content &optional file width appendp)
  "Replace SLOT body with a message, image of WIDTH or nodes from FILE.
When APPENDP is non-nil, extend an existing batch.  Return inserted bounds."
  (if width
      (alita-obsidian-render-embed--image slot file width)
    (let ((start (+ (overlay-start slot) (overlay-get slot 'header-length))))
      (alita-obsidian-render-embed--with-edit
        (unless appendp
          ;; A previously displayed image can fail during reflow or refresh.
          (when (get-text-property (overlay-start slot) 'alita-auto-label)
            (remove-text-properties (overlay-start slot) start '(display nil)))
          (let ((end (overlay-end slot)))
            (when (get-text-property end 'alita-image-end)
              (remove-text-properties end (1+ end) '(line-height nil alita-image-end nil)))
            (delete-region start (1- end)))
          (set-text-properties start (1+ start) nil))
        (goto-char (1- (overlay-end slot)))
        (let ((beg (point)))
          (if (stringp content)
              (insert (propertize content 'face 'shadow))
            (dolist (node content) (alita-obsidian-render-node node file)))
          (cons beg (point)))))))

(provide 'alita-lang-md-obsidian-render-embed)
;;; alita-lang-md-obsidian-render-embed.el ends here
