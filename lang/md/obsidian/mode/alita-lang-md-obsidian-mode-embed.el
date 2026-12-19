;;; alita-lang-md-obsidian-mode-embed.el --- Track embedded resources -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'alita-lang-md-obsidian-render-embed)

(require 'alita-lang-md-shared-link)
(require 'alita-lang-md-shared-vault)
(declare-function alita-obsidian-parse "alita-lang-md-obsidian-service" (file text callback))
(require 'alita-lang-md-obsidian-document)
(defvar-local alita-obsidian-after-embed-hook nil
  "Functions called with the start and end of each inserted note batch.")
(defvar-local alita-obsidian-embed--slots nil)
(defvar-local alita-obsidian-embed--timer nil)
(defvar-local alita-obsidian-embed--paused nil)

(defun alita-obsidian-embed-in-body-p (pos)
  "Return non-nil inside an embedded copy, even for same-file sections.
The link header itself still belongs to the enclosing note."
  (cl-some (lambda (slot)
             (when-let* ((header (overlay-get slot 'header-length)))
               (>= pos (+ (overlay-start slot) header))))
           (overlays-at pos)))

(defun alita-obsidian-embed--title (node)
  (or (alist-get 'value node) (alist-get 'displayText node)
      (mapconcat #'alita-obsidian-embed--title (alist-get 'children node) "")))

(defun alita-obsidian-embed--block (node id)
  (unless (member (alist-get 'type node) '("comment" "obsidianComment"))
    (if (equal id (alist-get 'id node)) node
      (cl-some (lambda (child) (alita-obsidian-embed--block child id))
               (alist-get 'children node)))))

(defun alita-obsidian-embed--select (nodes fragment)
  "Select a block or a section up to the next peer or higher heading."
  (cond
   ((string-empty-p fragment) nodes)
   ((string-prefix-p "^" fragment)
    (let ((block (cl-some (lambda (node)
                            (alita-obsidian-embed--block node (substring fragment 1)))
                          nodes)))
      (unless block (error "Missing block %s" fragment))
      ;; Top-level list chunks share the original block ID.
      (if (and (equal (alist-get 'type block) "list") (memq block nodes))
          (cl-loop for node in (memq block nodes)
                   while (and (equal (alist-get 'type node) "list")
                              (equal (substring fragment 1) (alist-get 'id node)))
                   collect node)
        (list block))))
   (t
    (let (depth selected)
      (catch 'end
        (dolist (node nodes)
          (when (equal "heading" (alist-get 'type node))
            (cond
             (depth (when (<= (alist-get 'depth node) depth) (throw 'end nil)))
             ((string-equal-ignore-case fragment (string-trim (alita-obsidian-embed--title node)))
              (setq depth (alist-get 'depth node)))))
          (when depth (push node selected))))
      (unless depth (error "Missing heading %s" fragment))
      (nreverse selected)))))

(defun alita-obsidian-embed--current-p (slot token)
  (and (overlay-buffer slot) (eq token (overlay-get slot 'request))))

(defun alita-obsidian-embed--error (slot err)
  (overlay-put slot 'request nil)
  (alita-obsidian-render-embed-body slot (error-message-string err)))

(defun alita-obsidian-embed--insert (slot token file nodes ancestry &optional appendp)
  "Yield between groups of blocks, checking for replacement before each group."
  (when (alita-obsidian-embed--current-p slot token)
    (with-current-buffer (overlay-buffer slot)
      (condition-case err
          (let* ((batch (cl-loop repeat 2 while nodes collect (pop nodes)))
                 (bounds (alita-obsidian-render-embed-body
                          slot batch file nil appendp))
                 (end (copy-marker (cdr bounds) t)))
            (run-hook-with-args 'alita-obsidian-after-embed-hook (car bounds) end)
            (alita-obsidian-embed--scan (car bounds) end ancestry)
            (if (null nodes)
                (overlay-put slot 'request nil)
              (run-at-time 0 nil #'alita-obsidian-embed--insert
                           slot token file nodes ancestry t)))
        (error (alita-obsidian-embed--error slot err))))))

(defun alita-obsidian-embed--parse (slot file fragment ancestry)
  (let ((token (gensym)) chunks)
    (overlay-put slot 'request token)
    (alita-obsidian-parse
     file nil
     (lambda (nodes done failure)
       (when (alita-obsidian-embed--current-p slot token)
         (with-current-buffer (overlay-buffer slot)
           (condition-case err
               (progn
                 (when failure
                   (overlay-put slot 'parse-failed t)
                   (error "Parse failed %s" failure))
                 (push nodes chunks)
                 (when done
                   (alita-obsidian-embed--insert
                    slot token file
                    (alita-obsidian-embed--select (apply #'append (nreverse chunks)) fragment)
                    ancestry)))
             (error (alita-obsidian-embed--error slot err)))))))))

(defconst alita-obsidian-embed--images
  '("png" "jpg" "jpeg" "gif" "svg" "webp" "bmp" "avif" "tiff"))

(defvar-local alita-obsidian-embed--index nil)
(defvar-local alita-obsidian-embed--pending nil)
(defvar-local alita-obsidian-embed--worker nil)

(defun alita-obsidian-embed--schedule (iterator index)
  (let ((buffer (current-buffer)))
    (setq alita-obsidian-embed--worker
          (run-at-time
           0.01 nil
           (lambda ()
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (alita-obsidian-embed--step iterator index))))))))

(defun alita-obsidian-embed--step (iterator index)
  "Limit both directory traversal and delivery to short timer slices."
  (setq alita-obsidian-embed--worker nil)
  (let ((deadline (+ (float-time) 0.006)))
    (while (and alita-obsidian-embed--pending (< (float-time) deadline))
      (if alita-obsidian-embed--index
          (let ((slot (pop alita-obsidian-embed--pending)))
            (overlay-put slot 'searching nil)
            (alita-obsidian-embed--update slot))
        (condition-case nil
            (iter-next iterator)
          (iter-end-of-sequence
           (setq alita-obsidian-embed--index index)))))
    (when alita-obsidian-embed--pending
      (alita-obsidian-embed--schedule iterator index))))

(defun alita-obsidian-embed--cancel-search ()
  (when alita-obsidian-embed--worker
    (cancel-timer alita-obsidian-embed--worker))
  (setq alita-obsidian-embed--worker nil
        alita-obsidian-embed--pending nil
        alita-obsidian-embed--index nil))

(defun alita-obsidian-embed--index-for (slot root)
  (or alita-obsidian-embed--index
      (progn
        (unless alita-obsidian-embed--pending
          (let ((index (make-hash-table :test 'equal)))
            (alita-obsidian-embed--schedule (alita-md-link-build-index root index) index)))
        ;; A moved target may still have a parse callback in flight.
        (when (overlay-get slot 'request)
          (overlay-put slot 'request nil)
          (overlay-put slot 'stamp nil))
        (unless (overlay-get slot 'searching)
          (overlay-put slot 'searching t)
          (push slot alita-obsidian-embed--pending))
        (throw 'alita-embed-pending nil))))

(defun alita-obsidian-embed--resolve (slot path source imagep polling)
  (let ((root (alita-md-vault-root alita-obsidian-file))
        (types (if imagep alita-obsidian-embed--images '("md")))
        (known (car (overlay-get slot 'stamp)))
        (alita-md-link-index-function
         (lambda (dir) (alita-obsidian-embed--index-for slot dir))))
    (cond ((string-empty-p path) (alita-md-resource-file source root types))
          ((alita-md-resource-file known root types))
          (t
           ;; A disappeared target warrants a new search.  A known miss
           ;; only needs direct probes, even after the host drops its index.
           (when (and polling known (not alita-obsidian-embed--pending))
             (setq alita-obsidian-embed--index nil))
           (alita-md-resolve-resource
            path source root types
            (and polling (overlay-get slot 'stamp) (not known)))))))

(defun alita-obsidian-embed--update (slot &optional polling)
  (when (overlay-buffer slot)
    (alita-obsidian-embed--update-local slot polling)))

(defun alita-obsidian-embed--update-local (slot polling)
  (catch 'alita-embed-pending
    (condition-case err
        (let* ((target (overlay-get slot 'target))
               (source (overlay-get slot 'source))
               (path (car (split-string target "#")))
               (fragment (substring target (min (length target) (1+ (length path)))))
               (ancestry (overlay-get slot 'ancestry))
               (imagep (member (downcase (or (file-name-extension (car (alita-md-link-parts path))) ""))
                               alita-obsidian-embed--images))
               (width (and imagep (alita-obsidian-render-embed-width (overlay-get slot 'alias))))
               (file (alita-obsidian-embed--resolve slot path source imagep polling))
               (attrs (and file (file-attributes (file-truename file))))
               (stamp (list file (file-attribute-modification-time attrs)
                            (file-attribute-size attrs) (file-attribute-inode-number attrs))))
          (overlay-put slot 'local-image imagep)
          (if (equal stamp (overlay-get slot 'stamp))
              (when (and imagep (overlay-get slot 'image-width)
                         (alita-obsidian-embed--reflow-p slot width))
                (alita-obsidian-render-embed-resize slot width)
                (overlay-put slot 'image-width width))
            (overlay-put slot 'image-width nil)
            (overlay-put slot 'stamp stamp)
            (overlay-put slot 'parse-failed nil)
            (overlay-put slot 'request nil)
            (unless (and attrs (file-regular-p file))
              (error "Missing %s %s" (if imagep "image" "note") path))
            (let ((key (cons (file-truename file) fragment)))
              (cond
               (imagep
                (when (fboundp 'clear-image-cache) (clear-image-cache file))
                (alita-obsidian-render-embed-body slot nil file width)
                (overlay-put slot 'image-width width))
               ((member key ancestry) (error "Circular embed %s" target))
               ((>= (length ancestry) 16) (error "Embed depth exceeded"))
               (t (alita-obsidian-embed--parse slot file fragment (cons key ancestry)))))))
      (error
       (if (overlay-get slot 'local-image)
           (alita-obsidian-embed--failure slot (error-message-string err))
         (alita-obsidian-embed--error slot err))))))

(autoload 'alita-obsidian-service-image-fetch "alita-lang-md-obsidian-service-image")

(autoload 'alita-obsidian-service-image-watch "alita-lang-md-obsidian-service-image")

(defun alita-obsidian-image-refresh ()
  "Download the remote image at point again, keeping it visible until success."
  (interactive)
  (let ((slot (cl-find-if (lambda (ov) (and (overlay-get ov 'remote)
                                            (overlay-get ov 'image-file)))
                          (overlays-at (point)))))
    (unless slot (user-error "Place point on a displayed remote image"))
    (unless (overlay-get slot 'request)
      (alita-obsidian-embed--retry slot))))

(defun alita-obsidian-image-retry (&optional event)
  "Retry a failed image at point or mouse EVENT, bypassing the cache."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (when event (mouse-set-point event))
  (let ((slot (get-text-property (point) 'alita-image-retry)))
    (unless (and slot (overlay-buffer slot))
      (user-error "Place point on a failed image to retry"))
    (alita-obsidian-embed--retry slot)))

(defun alita-obsidian-embed--retry (slot)
  (unless (overlay-get slot 'remote)
    (unless alita-obsidian-embed--pending
      (setq alita-obsidian-embed--index nil))
    (overlay-put slot 'stamp nil))
  (if alita-obsidian-embed--paused
      (progn
        (overlay-put slot 'force t)
        (overlay-put slot 'resume t))
    (if (overlay-get slot 'remote)
        (alita-obsidian-embed--fetch slot t)
      (alita-obsidian-embed--update slot))))

(defconst alita-obsidian-embed--retry-map
  (let ((map (make-sparse-keymap)))
    (dolist (key (list (kbd "RET") [return] [mouse-1]))
      (define-key map key #'alita-obsidian-image-retry))
    map))

(defun alita-obsidian-embed--unwatch (slot)
  (when-let* ((cancel (overlay-get slot 'image-unwatch)))
    (overlay-put slot 'image-unwatch nil)
    (funcall cancel)))

(defun alita-obsidian-embed--failure (slot reason)
  (alita-obsidian-embed--unwatch slot)
  (overlay-put slot 'image-file nil)
  (overlay-put slot 'image-width nil)
  (alita-obsidian-render-embed-body
   slot (propertize (format "Image failed (%s). Retry with click or RET" reason)
                    'alita-image-retry slot 'keymap alita-obsidian-embed--retry-map
                    'mouse-face 'highlight)))

(defun alita-obsidian-embed--reflow-p (slot width)
  (or (not (equal width (overlay-get slot 'image-width)))
      (not (equal (alita-obsidian-render-embed-line-height)
                  (overlay-get slot 'image-step)))))

(defun alita-obsidian-embed--fit (slot)
  (when-let* ((file (overlay-get slot 'image-file))
              (width (alita-obsidian-render-embed-width (overlay-get slot 'alias))))
    (when (alita-obsidian-embed--reflow-p slot width)
      (condition-case err
          (progn
            (if (overlay-get slot 'image-width)
                (alita-obsidian-render-embed-resize slot width)
              (alita-obsidian-render-embed-body slot nil file width))
            (overlay-put slot 'image-width width))
        (error (alita-obsidian-embed--failure slot (error-message-string err)))))))

(defun alita-obsidian-embed--published (slot)
  ;; Pending readers get their own completion callback for this publication.
  (when (and (overlay-buffer slot) (not (overlay-get slot 'request)))
    (with-current-buffer (overlay-buffer slot)
      (overlay-put slot 'image-width nil)
      (unless alita-obsidian-embed--paused
        (alita-obsidian-embed--fit slot)))))

(defun alita-obsidian-embed--fetch-error (slot reason)
  (if (overlay-get slot 'image-file)
      (message "Image refresh failed (%s). Retry with M-x alita-obsidian-image-refresh" reason)
    (alita-obsidian-embed--failure slot reason)))

(defun alita-obsidian-embed--fetch (slot &optional force)
  (let ((token (gensym)))
    (overlay-put slot 'request token)
    (overlay-put slot 'force force)
    (unless (overlay-get slot 'image-file)
      (alita-obsidian-render-embed-body slot "Loading image…"))
    (condition-case err
        (overlay-put
         slot 'unsubscribe
         (alita-obsidian-service-image-fetch
          (overlay-get slot 'target)
          (lambda (file reason)
            (when (alita-obsidian-embed--current-p slot token)
              (with-current-buffer (overlay-buffer slot)
                (overlay-put slot 'request nil)
                (overlay-put slot 'unsubscribe nil)
                (if (not file)
                    (alita-obsidian-embed--fetch-error slot reason)
                  ;; The cache path and layout can be unchanged for new bytes.
                  (alita-obsidian-embed--unwatch slot)
                  (overlay-put slot 'image-unwatch
                               (alita-obsidian-service-image-watch
                                file (lambda () (alita-obsidian-embed--published slot))))
                  (overlay-put slot 'image-width nil)
                  (overlay-put slot 'image-file file)
                  (alita-obsidian-embed--fit slot)))))
          force))
      (error
       (overlay-put slot 'request nil)
       (alita-obsidian-embed--fetch-error slot (error-message-string err))))))

(defun alita-obsidian-embed--unsubscribe (slot)
  (when-let* ((cancel (overlay-get slot 'unsubscribe)))
    (overlay-put slot 'request nil)
    (overlay-put slot 'unsubscribe nil)
    (funcall cancel)))

(defun alita-obsidian-embed--prune ()
  (setq alita-obsidian-embed--slots
        (cl-delete-if (lambda (slot)
                        (unless (overlay-buffer slot)
                          (alita-obsidian-embed--unwatch slot)
                          (alita-obsidian-embed--unsubscribe slot)
                          t))
                      alita-obsidian-embed--slots)))

(defun alita-obsidian-embed--scan (beg end ancestry)
  ;; Work backwards so expanding a link cannot move unprocessed positions.
  (let ((pos beg) ranges)
    (while (< pos end)
      (let* ((target (get-text-property pos 'alita-embed))
             (next (next-single-property-change pos 'alita-embed nil end)))
        (when (and (stringp target)
                   (or (string-match-p "\\`https?://" target)
                       (not (string-match-p "\\.base\\(?:[#|]\\|\\'\\)" target)))
                   (not (cl-some (lambda (ov) (and (= pos (overlay-start ov))
                                                   (overlay-get ov 'ancestry)))
                                 (overlays-at pos))))
          (push (list pos next target) ranges))
        (setq pos next)))
    (pcase-dolist (`(,start ,stop ,raw) ranges)
      (let* ((remote (string-match-p "\\`https?://" raw))
             (parts (if remote (list raw) (split-string raw "|")))
             (slot (alita-obsidian-render-embed-slot start stop)))
        (overlay-put slot 'target (car parts))
        (overlay-put slot 'alias (or (cadr parts) (get-text-property start 'alita-image-width)))
        (overlay-put slot 'source (or (get-text-property start 'alita-source)
                                      (caar ancestry)))
        (overlay-put slot 'ancestry ancestry)
        (push slot alita-obsidian-embed--slots)
        (if remote
            (progn
              (overlay-put slot 'remote t)
              (alita-obsidian-embed--fetch slot))
          (alita-obsidian-embed--update slot))))))

(defun alita-obsidian-embed-refresh (&optional images-only)
  "Refresh changed resources without reparsing the host note.
With IMAGES-ONLY, limit layout updates to previously displayed images."
  (interactive)
  (unless alita-obsidian-embed--paused
    (save-match-data
      (save-restriction
        (widen)
        (alita-obsidian-embed--prune)
        (when (and (called-interactively-p 'any)
                   (not alita-obsidian-embed--pending))
          (setq alita-obsidian-embed--index nil))
        (dolist (slot alita-obsidian-embed--slots)
          (when (or (not images-only) (overlay-get slot 'image-width))
            (if (overlay-get slot 'remote)
                (alita-obsidian-embed--fit slot)
              (alita-obsidian-embed--update slot (not (called-interactively-p 'any))))))))))

(defun alita-obsidian-embed--stop ()
  (alita-obsidian-embed--cancel-search)
  (when alita-obsidian-embed--timer
    (cancel-timer alita-obsidian-embed--timer)
    (setq alita-obsidian-embed--timer nil))
  (mapc #'alita-obsidian-embed--unsubscribe alita-obsidian-embed--slots)
  (mapc #'alita-obsidian-embed--unwatch alita-obsidian-embed--slots)
  (mapc #'delete-overlay alita-obsidian-embed--slots)
  (setq alita-obsidian-embed--slots nil))

(defun alita-obsidian-embed-retry-failed-notes ()
  "Queue failed parses for retry if their slots survive the host refresh."
  (dolist (slot alita-obsidian-embed--slots)
    (when (overlay-get slot 'parse-failed)
      (overlay-put slot 'stamp nil)
      (overlay-put slot 'resume t))))

(defun alita-obsidian-embed--before-refresh ()
  ;; Incremental patches snapshot the old region length across timer slices.
  ;; Freeze embed edits until surviving slots are known.
  (setq alita-obsidian-embed--paused t)
  (dolist (slot alita-obsidian-embed--pending)
    (overlay-put slot 'searching nil)
    (overlay-put slot 'resume t))
  (alita-obsidian-embed--cancel-search)
  (dolist (slot alita-obsidian-embed--slots)
    (cond
     ((overlay-get slot 'unsubscribe)
      (overlay-put slot 'resume t)
      (alita-obsidian-embed--unsubscribe slot))
     ((overlay-get slot 'request)
      ;; Invalidate pending note parse callbacks and partial insertions.
      (overlay-put slot 'request nil)
      (overlay-put slot 'stamp nil)
      (overlay-put slot 'resume t)))))

(defun alita-obsidian-embed--after-render ()
  (setq alita-obsidian-embed--paused nil)
  (alita-obsidian-embed--prune)
  (dolist (slot alita-obsidian-embed--slots)
    (when (and (overlay-get slot 'remote) (overlay-get slot 'image-file)
               (not (overlay-get slot 'image-width)))
      (alita-obsidian-embed--fit slot))
    (when (overlay-get slot 'resume)
      (overlay-put slot 'resume nil)
      (if (overlay-get slot 'remote)
          (alita-obsidian-embed--fetch slot (overlay-get slot 'force))
        (alita-obsidian-embed--update slot))))
  (alita-obsidian-embed--scan (point-min) (point-max)
                             (list (cons (file-truename alita-obsidian-file) "")))
  (when (and alita-obsidian-embed--slots (not alita-obsidian-embed--timer))
    (let ((buffer (current-buffer)))
      (setq alita-obsidian-embed--timer
            (run-at-time 1 1 (lambda ()
                               (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
                                 (with-current-buffer buffer
                                   (alita-obsidian-embed-refresh)))))))))

(defun alita-obsidian-embed-setup ()
  "Enable image and note expansion for the current reader."
  (add-hook 'alita-obsidian-before-refresh-hook #'alita-obsidian-embed--before-refresh nil t)
  (add-hook 'alita-obsidian-after-render-hook #'alita-obsidian-embed--after-render nil t)
  (add-hook 'kill-buffer-hook #'alita-obsidian-embed--stop nil t)
  (add-hook 'change-major-mode-hook #'alita-obsidian-embed--stop nil t))

(provide 'alita-lang-md-obsidian-mode-embed)
;;; alita-lang-md-obsidian-mode-embed.el ends here
