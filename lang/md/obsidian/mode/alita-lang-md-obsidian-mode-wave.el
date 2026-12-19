;;; alita-lang-md-obsidian-mode-wave.el --- Live Dashboard badges -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'text-property-search)
(require 'alita-lang-md-obsidian-document)
(require 'alita-lang-md-obsidian-service)
(require 'alita-lang-md-shared-vault)
(require 'alita-lang-md-shared-link)

(defvar-local alita-obsidian-wave--generation nil)
(defvar-local alita-obsidian-wave--timer nil)
(defvar-local alita-obsidian-wave--overlays nil)

(defun alita-obsidian-wave--clear ()
  (setq alita-obsidian-wave--generation nil)
  (when alita-obsidian-wave--timer
    (cancel-timer alita-obsidian-wave--timer)
    (setq alita-obsidian-wave--timer nil))
  (mapc #'delete-overlay alita-obsidian-wave--overlays)
  (setq alita-obsidian-wave--overlays nil))

(defun alita-obsidian-wave--badge (yaml)
  "Read only top-level task fields from parser-confirmed YAML."
  (let ((case-fold-search nil))
    (when (and yaml (string-match-p "^task_id:[ \t]+[\"']?T[0-9]+" yaml)
               (string-match "^status:[ \t]+[\"']?\\([[:alpha:] ]+?\\)[\"']?[ \t]*\\(?:#.*\\)?$" yaml))
      (let* ((status (match-string 1 yaml))
             (style (pcase status
                      ("Done" '("✓ " success))
                      ("Blocked" '("⊘ " error))
                      ("In Progress" '("▶ " font-lock-constant-face))
                      ("Open" '("○ " shadow)))))
        (when style
          (propertize (car style) 'face (cadr style) 'help-echo status))))))

(defun alita-obsidian-wave--update (file overlays stamp)
  "Request FILE asynchronously.  Discard responses superseded by another STAMP."
  (when-let* ((reader (overlay-buffer (car overlays))))
    (with-current-buffer reader
      (let (badge)
        (alita-obsidian-parse
         file nil
         (lambda (nodes done error)
           (dolist (node nodes)
             (when (equal (alist-get 'type node) "yaml")
               (setq badge (alita-obsidian-wave--badge (alist-get 'value node)))))
           (when done
             (dolist (ov overlays)
               (when (and (overlay-buffer ov) (eq stamp (overlay-get ov 'wave-stamp)))
                 (overlay-put ov 'before-string (unless error badge))
                 (when error (overlay-put ov 'wave-stamp nil)))))))))))

(defun alita-obsidian-wave--poll (cards root)
  (maphash
   (lambda (file overlays)
     (let* ((attrs (and (alita-md-resource-file file root '("md"))
                        (file-attributes (file-truename file))))
            (stamp (and attrs (list (file-attribute-modification-time attrs)
                                    (file-attribute-inode-number attrs)
                                    (file-attribute-size attrs)))))
       (unless (equal stamp (overlay-get (car overlays) 'wave-stamp))
         (dolist (ov overlays)
           (overlay-put ov 'wave-stamp stamp)
           (overlay-put ov 'before-string nil))
         (when stamp (alita-obsidian-wave--update file overlays stamp)))))
   cards))

(defun alita-obsidian-wave--card (target root dirs)
  "Resolve explicit paths or short names in project and child Tasks folders."
  (let* ((path (car (alita-md-link-parts target)))
         (name (if (string-suffix-p ".md" path) path (concat path ".md"))))
    (when (and (not (file-name-absolute-p name))
               (not (string-equal-ignore-case (file-name-nondirectory name) "README.md")))
      (let ((matches
             (cl-loop for dir in (if (file-name-directory name)
                                     (list default-directory root) dirs)
                      for file = (expand-file-name name dir)
                      when (alita-md-resource-file file root '("md"))
                      collect file)))
        (setq matches (delete-dups matches))
        (unless (cdr matches) (car matches))))))

(defun alita-obsidian-wave--index (node index &optional parent)
  "Index task links by source line, retaining exact Callout boundaries."
  (let* ((kind (when-let* ((meta (alist-get 'callout node))
                          ((listp meta)))
                 (alist-get 'type meta)))
         (inside (if kind (downcase kind) parent))
         (line (map-nested-elt node '(position start line)))
         (type (alist-get 'type node)))
    (cond
     ((member type '("comment" "obsidianComment")) nil)
     ((and (equal inside "wave") (equal type "internalLink"))
      (puthash (cons line (alist-get 'target node)) t index))
     ((and (member inside '("desk" "queue"))
           (equal type "code") (equal (alist-get 'lang node) "base"))
      (puthash line 'base index))
     (t (dolist (child (alist-get 'children node))
          (alita-obsidian-wave--index child index inside))))))

(defun alita-obsidian-wave--attach (index root)
  (let* ((cards (make-hash-table :test #'equal))
         (dirs (cons (expand-file-name "Tasks/" default-directory)
                     (cl-loop for dir in (directory-files default-directory t "^[^.]")
                              when (and (not (file-symlink-p dir)) (file-directory-p dir))
                              collect (expand-file-name "Tasks/" dir))))
         (pos (point-min)))
    (while (< pos (point-max))
      (let* ((line (get-text-property pos 'alita-line))
             (target (get-text-property pos 'alita-target))
             (fold (get-text-property pos 'alita-fold))
             (end (min (next-single-property-change pos 'alita-line nil (point-max))
                       (next-single-property-change pos 'alita-target nil (point-max)))))
        (when (equal (get-text-property pos 'alita-source) alita-obsidian-file)
          (cond
           ((and target (gethash (cons line target) index))
            (when-let* ((file (alita-obsidian-wave--card target root dirs))
                        (ov (make-overlay pos end)))
              (push ov alita-obsidian-wave--overlays)
              (push ov (gethash file cards))))
           ;; Keep the disclosure arrow and the actual source fold usable.
           ((and (eq (gethash line index) 'base) (overlayp fold)
                 (eq (car (overlay-get fold 'alita-fold-path)) 'base)
                 (> (- end pos) 2))
            (let ((ov (make-overlay (1+ pos) (1- end))))
              (overlay-put ov 'display
                           (propertize " CLI unavailable for inline Base · Show source"
                                       'face 'shadow))
              (push ov alita-obsidian-wave--overlays)))))
        (setq pos end)))
    (when (> (hash-table-count cards) 0)
      (setq alita-obsidian-wave--timer
            (run-at-time 0 1 #'alita-obsidian-wave--poll cards root)))))

(defun alita-obsidian-wave--refresh ()
  (alita-obsidian-wave--clear)
  ;; The renderer keeps line numbers but drops Callout types and fence
  ;; languages.  Only request the AST again for a rendered Wave dashboard.
  (save-excursion
    (goto-char (point-min))
    (when-let* ((file alita-obsidian-file)
                ((text-property-search-forward 'alita-callout "wave"
                                               (lambda (kind path) (equal kind (car path)))))
                (root (alita-md-vault-root file))
                ((alita-md-resource-file file root '("md"))))
      (let ((buffer (current-buffer))
            (generation (setq alita-obsidian-wave--generation (list file)))
            (index (make-hash-table :test #'equal))
            (source (find-buffer-visiting file)))
        (alita-obsidian-parse
         file (when (and source (buffer-modified-p source))
                (with-current-buffer source
                  (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
         (lambda (nodes done error)
           (when (and (not error) (buffer-live-p buffer))
             (with-current-buffer buffer
               (when (eq generation alita-obsidian-wave--generation)
                 (dolist (node nodes) (alita-obsidian-wave--index node index))
                 (when done
                   (save-restriction (widen) (alita-obsidian-wave--attach index root))))))))))))

(defun alita-obsidian-wave-setup ()
  "Enable live task badges in this Obsidian reader."
  (add-hook 'alita-obsidian-before-refresh-hook #'alita-obsidian-wave--clear nil t)
  (add-hook 'alita-obsidian-after-render-hook #'alita-obsidian-wave--refresh nil t)
  (add-hook 'kill-buffer-hook #'alita-obsidian-wave--clear nil t)
  (add-hook 'change-major-mode-hook #'alita-obsidian-wave--clear nil t))

(provide 'alita-lang-md-obsidian-mode-wave)
;;; alita-lang-md-obsidian-mode-wave.el ends here
