;;; alita-lang-md-obsidian-mode.el --- Read-only note lifecycle -*- lexical-binding: t; -*-
(require 'alita-lang-md-obsidian-render-style)
(require 'alita-lang-md-obsidian-render-table)
(require 'alita-lang-md-obsidian-document)
(require 'alita-lang-md-obsidian-service)
(require 'alita-lang-md-obsidian-navigation)
(require 'alita-lang-md-obsidian-mode-layout)
(require 'alita-lang-md-obsidian-mode-embed)
(require 'alita-lang-md-obsidian-mode-bases)
(require 'alita-lang-md-obsidian-mode-wave)
(declare-function alita-md-edit "alita-lang-md" (file))
(declare-function alita-obsidian-render-node "alita-lang-md-obsidian-render" (node file))

(declare-function alita-obsidian-render-restore-folds
                  "alita-lang-md-obsidian-render-callout" (beg middle end))

(defvar-local alita-obsidian--blocks nil)
(defvar-local alita-obsidian--revision nil)
(defvar alita-obsidian--revision-serial 0)
(defvar-local alita-obsidian--job nil)
(defvar-local alita-obsidian--poll nil)
(defvar-local alita-obsidian--stamp nil)
(defvar-local alita-obsidian--await-clean-source nil
  "Refresh from disk when a previewed draft or protected conflict clears.")
(defvar-local alita-obsidian--seek nil)
(defvar alita-obsidian--readers (make-hash-table :test #'equal :weakness 'value))

(cl-defstruct alita-obsidian--job revision old incoming queue timer)

(defun alita-obsidian-mode-current-file ()
  "Return the source path of the current reader, if any."
  alita-obsidian-file)

(defun alita-obsidian-mode-start ()
  "Start the shared parser."
  (alita-obsidian-service-start))

(defun alita-obsidian--stamp ()
  (when-let* ((attrs (file-attributes alita-obsidian-file)))
    (list (file-attribute-modification-time attrs)
          (file-attribute-size attrs) (file-attribute-inode-number attrs))))

(defun alita-obsidian--dirty-source ()
  (when-let* ((source (find-buffer-visiting alita-obsidian-file)))
    (when (buffer-modified-p source) source)))

(defun alita-obsidian--draft ()
  (when-let* ((source (alita-obsidian--dirty-source)))
    (with-current-buffer source
      (save-restriction
        (widen)
        (buffer-substring-no-properties (point-min) (point-max))))))

(defun alita-obsidian--check (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((stamp (alita-obsidian--stamp)))
        (cond
         ((not (equal alita-obsidian--stamp stamp))
          (if (alita-obsidian--dirty-source)
              (progn
                (setq alita-obsidian--stamp stamp
                      alita-obsidian--await-clean-source t
                      header-line-format "File changed on disk. Unsaved edits preserved.")
                (message "%s" header-line-format))
            (alita-obsidian-refresh)))
         ((and alita-obsidian--await-clean-source
               (not (alita-obsidian--dirty-source)))
          (alita-obsidian-refresh)))))))

(defun alita-obsidian--cancel ()
  (alita-obsidian-service-cancel-parses)
  (when-let* ((job alita-obsidian--job)
              (timer (alita-obsidian--job-timer job)))
    (cancel-timer timer))
  (setq alita-obsidian--job nil))

(defvar-local alita-obsidian--table-timer nil)

(defun alita-obsidian--resize-media (&optional _window)
  "Coalesce redisplay events and wait for any in-flight block patch."
  (when alita-obsidian--table-timer (cancel-timer alita-obsidian--table-timer))
  (setq alita-obsidian--table-timer
        (run-at-time
         .04 nil
         (lambda (buffer)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (setq alita-obsidian--table-timer nil)
               (unless alita-obsidian--job
                 (alita-obsidian-render-table-reflow)
                 (alita-obsidian-embed-refresh t)))))
         (current-buffer))))

(defun alita-obsidian--cleanup ()
  (when alita-obsidian--table-timer (cancel-timer alita-obsidian--table-timer))
  (alita-obsidian--cancel)
  (when alita-obsidian--poll (cancel-timer alita-obsidian--poll))
  (remhash alita-obsidian-file alita-obsidian--readers))

(defun alita-obsidian--insert (block)
  (unless (fboundp 'alita-obsidian-render-node)
    (require 'alita-lang-md-obsidian-render))
  (setf (alita-obsidian-document-block-start block) (point-marker))
  (alita-obsidian-render-node (alita-obsidian-document-block-node block) alita-obsidian-file)
  (setf (alita-obsidian-document-block-node block) nil))

(defun alita-obsidian--boundary (blocks i)
  (if (< i (length blocks))
      (marker-position (alita-obsidian-document-block-start (aref blocks i)))
    (point-max)))

(defun alita-obsidian--reuse (old i block)
  (unless (eq block (aref old i))
    (let* ((previous (aref old i))
           (shift (- (alita-obsidian-document-block-line block)
                     (alita-obsidian-document-block-line previous)))
           (pos (alita-obsidian--boundary old i))
           (end (alita-obsidian--boundary old (1+ i))))
      (setf (alita-obsidian-document-block-start block) (alita-obsidian-document-block-start previous)
            (alita-obsidian-document-block-node block) nil)
      (unless (zerop shift)
        (while (< pos end)
          (let ((next (next-property-change pos nil end))
                (line (get-text-property pos 'alita-line)))
            (when (and line (equal (get-text-property pos 'alita-source) alita-obsidian-file))
              (put-text-property pos next 'alita-line (+ line shift)))
            (setq pos next)))))))

(defun alita-obsidian--patch (old new)
  "Return a continuation that updates one block per call.
Reuse the common ends before inserting the new middle.  Keep the old
middle until the last insertion so markers in the tail follow the edit."
  (pcase-let* ((`(,prefix ,a ,b) (alita-obsidian-document-change old new))
               (beg (alita-obsidian--boundary old prefix))
               (size (- (alita-obsidian--boundary old a) beg))
               (cursor (copy-marker beg t))
               (i 0) (j a) (k prefix))
    (lambda ()
      (cond
       ((< i prefix)
        (alita-obsidian--reuse old i (aref new i))
        (cl-incf i))
       ((< j (length old))
        (alita-obsidian--reuse old j (aref new (+ b (- j a))))
        (cl-incf j))
       ((< k b)
        (save-excursion
          (goto-char cursor)
          (alita-obsidian--insert (aref new k)))
        (cl-incf k))
       (t
        (when (and (> size 0) (> cursor beg)
                   (fboundp 'alita-obsidian-render-restore-folds))
          (alita-obsidian-render-restore-folds beg cursor (+ cursor size))
          (alita-obsidian-render-table-restore beg cursor (+ cursor size)))
        (delete-region cursor (+ cursor size))
        ;; The first surviving block may now follow a reused paragraph.
        (alita-obsidian-render-style-boundary cursor)
        (when (< b (length new))
          ;; An insertion leaves all coincident tail markers behind,
          ;; including the first visible block after hidden definitions.
          (let ((tail b))
            (while (and (< tail (length new)) (< (alita-obsidian--boundary new tail) cursor))
              (set-marker (alita-obsidian-document-block-start (aref new tail)) cursor)
              (cl-incf tail)))
          (when (and (zerop size) (> cursor beg))
            (when (= (point) beg) (goto-char cursor))
            (dolist (window (get-buffer-window-list nil nil t))
              (when (= (window-point window) beg) (set-window-point window cursor))
              (when (= (window-start window) beg) (set-window-start window cursor t)))))
        nil)))))

(defun alita-obsidian--locate (line)
  "Seek the first host position at or after source LINE."
  (goto-char (point-min))
  (catch 'located
    (while (< (point) (point-max))
      (let ((end (next-single-property-change (point) 'alita-source nil (point-max))))
        (when (equal (get-text-property (point) 'alita-source) alita-obsidian-file)
          (while (< (point) end)
            (when (and (>= (or (get-text-property (point) 'alita-line) 0) line)
                       (not (alita-obsidian-embed-in-body-p (point))))
              (throw 'located nil))
            (goto-char (next-single-property-change (point) 'alita-line nil end))))
        (goto-char end)))))

(defun alita-obsidian--complete (new)
  (setq alita-obsidian--revision (alita-obsidian--job-revision alita-obsidian--job)
        alita-obsidian--blocks new alita-obsidian--job nil)
  (when alita-obsidian--seek
    (alita-obsidian--locate (car alita-obsidian--seek))
    (when (> (cdr alita-obsidian--seek) 0)
      (move-to-column (1- (cdr alita-obsidian--seek))))
    (setq alita-obsidian--seek nil))
  (set-buffer-modified-p nil)
  (condition-case err
      (run-hooks 'alita-obsidian-after-render-hook)
    (error (message "Obsidian hook: %s" (error-message-string err)))))

(defun alita-obsidian--decode-block (item old)
  "Resolve a reuse reference against OLD, or index a full parser node."
  (if (not (equal (alist-get 'type item) "readerReuse"))
      (alita-obsidian-document-block item)
    (let ((index (alist-get 'index item))
          (line (alist-get 'line item)))
      (unless (and (natnump index) (< index (length old)) (integerp line) (> line 0))
        (error "Invalid readerReuse reference"))
      ;; Keep OLD intact until the entire stream succeeds.  Its markers
      ;; and line numbers are still needed to shift source properties.
      (let ((previous (aref old index)))
        (if (= line (alita-obsidian-document-block-line previous))
            previous
          (make-alita-obsidian-document-block
           :key (alita-obsidian-document-block-key previous) :line line))))))

(defun alita-obsidian--step (job)
  (let ((item (pop (alita-obsidian--job-queue job)))
        (old (alita-obsidian--job-old job)))
    (cond
     ((eq item 'done)
      (let ((new (vconcat (nreverse (alita-obsidian--job-incoming job)))))
        (if (not old) (alita-obsidian--complete new)
          ;; A refresh interrupting a patch must rebuild from a clean buffer.
          (setq alita-obsidian--blocks nil)
          (push (cons (alita-obsidian--patch old new) new)
                (alita-obsidian--job-queue job)))))
     ((functionp (car item))
      (if (funcall (car item))
          (push item (alita-obsidian--job-queue job))
        (alita-obsidian--complete (cdr item))))
     (t
      (let ((block (alita-obsidian--decode-block item old)))
        (push block (alita-obsidian--job-incoming job))
        (unless old
          (save-excursion
            (goto-char (point-max))
            (alita-obsidian--insert block))))))))

(defun alita-obsidian--fail (reason)
  (alita-obsidian--cancel)
  (setq alita-obsidian--blocks nil)
  (erase-buffer)
  (insert (format "Obsidian Parse failed — %s\n\ng Retry    C-c C-r Edit source\n" reason))
  (goto-char (point-min))
  (set-buffer-modified-p nil))

(defun alita-obsidian--drain (buffer job)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq job alita-obsidian--job)
        (let ((inhibit-read-only t) (deadline (+ (float-time) .008)))
          (setf (alita-obsidian--job-timer job) nil)
          (condition-case err
              (progn
                (while (and (eq job alita-obsidian--job)
                            (alita-obsidian--job-queue job) (< (float-time) deadline))
                  (alita-obsidian--step job))
                (when (alita-obsidian--job-queue job)
                  (setf (alita-obsidian--job-timer job)
                        (run-at-time .001 nil #'alita-obsidian--drain buffer job))))
            (error (alita-obsidian--fail (error-message-string err)))))))))

(defun alita-obsidian-refresh (&rest _)
  "Refresh from unsaved source text, falling back to the disk file.
Interactively, also retry failed embedded note parses."
  (interactive)
  (run-hooks 'alita-obsidian-before-refresh-hook)
  (when (called-interactively-p 'any)
    (alita-obsidian-embed-retry-failed-notes))
  (alita-obsidian--cancel)
  (let* ((buffer (current-buffer))
         (draft (alita-obsidian--draft))
         (revision (number-to-string (cl-incf alita-obsidian--revision-serial)))
         (job (make-alita-obsidian--job :old alita-obsidian--blocks :revision revision))
         (inhibit-read-only t)
         (alita-obsidian-parse-revisions
          (cons revision (and alita-obsidian--blocks alita-obsidian--revision))))
    (setq alita-obsidian--job job
          alita-obsidian--stamp (alita-obsidian--stamp)
          alita-obsidian--await-clean-source (and draft t))
    (unless alita-obsidian--blocks (erase-buffer))
    (unless draft
      (setq header-line-format alita-obsidian-render-header))
    (alita-obsidian-parse
     alita-obsidian-file draft
     (lambda (nodes done reason)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when (eq job alita-obsidian--job)
             (let ((inhibit-read-only t))
               (if reason (alita-obsidian--fail reason)
                 (setf (alita-obsidian--job-queue job)
                       (nconc (alita-obsidian--job-queue job) (copy-sequence nodes)
                              (when done (list 'done))))
                 (unless (alita-obsidian--job-timer job)
                   (alita-obsidian--drain buffer job)))))))))))

(defun alita-obsidian-edit ()
  "Visit the corresponding source line via the Markdown router."
  (interactive)
  (let ((line (get-text-property (point) 'alita-line))
        (file (or (get-text-property (point) 'alita-source) alita-obsidian-file)))
    (alita-md-edit file)
    (when (and line (equal file buffer-file-name))
      (goto-char (point-min))
      (forward-line (1- line)))))

(define-derived-mode alita-obsidian-mode special-mode "Obsidian"
  "Read a rendered note."
  (alita-obsidian-render-style-setup)
  (setq-local revert-buffer-function #'alita-obsidian-refresh)
  (buffer-disable-undo)
  (add-hook 'window-size-change-functions #'alita-obsidian--resize-media nil t)
  ;; The narrowest view can disappear without resizing the other views.
  (add-hook 'window-buffer-change-functions #'alita-obsidian--resize-media nil t)
  (add-hook 'text-scale-mode-hook #'alita-obsidian--resize-media nil t)
  (add-hook 'alita-obsidian-after-render-hook #'alita-obsidian--resize-media nil t)
  (add-hook 'kill-buffer-hook #'alita-obsidian--cleanup nil t)
  (add-hook 'change-major-mode-hook #'alita-obsidian--cleanup nil t))

(add-hook 'alita-obsidian-mode-hook #'alita-obsidian-navigation-setup)
(add-hook 'alita-obsidian-mode-hook #'alita-obsidian-embed-setup)
(add-hook 'alita-obsidian-mode-hook #'alita-obsidian-bases-setup)
(add-hook 'alita-obsidian-mode-hook #'alita-obsidian-wave-setup)

(add-hook 'alita-obsidian-mode-hook #'alita-obsidian-layout-setup -50)

(define-key alita-obsidian-mode-map (kbd "g") #'alita-obsidian-refresh)
(define-key alita-obsidian-mode-map (kbd "C-c C-r") #'alita-obsidian-edit)

(defun alita-obsidian-mode-open (file &optional position)
  "Display a reader for absolute FILE, without visiting its source.
Seek to source POSITION (line . column) after rendering."
  (let ((line (when (equal file buffer-file-name) (line-number-at-pos nil t)))
        (buffer (or (gethash file alita-obsidian--readers)
                    (generate-new-buffer (format "*Obsidian: %s*" (file-name-nondirectory file))))))
    (switch-to-buffer buffer)
    (unless (derived-mode-p 'alita-obsidian-mode)
      (delay-mode-hooks (alita-obsidian-mode))
      (alita-obsidian-render-style-leading)
      (setq alita-obsidian-file file default-directory (file-name-directory file)
            alita-obsidian--poll (run-at-time .5 .5 #'alita-obsidian--check buffer))
      (puthash file buffer alita-obsidian--readers)
      (run-mode-hooks))
    (setq alita-obsidian--seek (or position (and line (cons line 0))))
    (alita-obsidian-refresh)
    buffer))

(provide 'alita-lang-md-obsidian-mode)
