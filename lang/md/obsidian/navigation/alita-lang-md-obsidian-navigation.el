;;; alita-lang-md-obsidian-navigation.el --- Reader xrefs -*- lexical-binding: t; -*-

(require 'xref)
(require 'alita-lang-md-obsidian-service)
(require 'alita-lang-md-shared-link)
(declare-function alita-md-vault-root "alita-lang-md-shared-vault" (file))
(require 'alita-lang-md-obsidian-document)
(defvar-local alita-obsidian-navigation--ready nil)
(defvar-local alita-obsidian-navigation--pending nil)

(cl-defstruct alita-obsidian-navigation-location file line)

(cl-defmethod xref-location-group ((loc alita-obsidian-navigation-location))
  (alita-obsidian-navigation-location-file loc))

(cl-defmethod xref-location-line ((loc alita-obsidian-navigation-location))
  (alita-obsidian-navigation-location-line loc))

(defun alita-obsidian-navigation--position (line)
  "Map LINE to a rendered position, skipping transcluded source ranges."
  (let ((pos (point-min)) previous hit)
    (while (and (< pos (point-max)) (not hit))
      (when (equal alita-obsidian-file (get-text-property pos 'alita-source))
        (when-let* ((n (get-text-property pos 'alita-line)))
          (cond ((= n line) (setq hit pos))
                ((< n line) (setq previous pos)))))
      (setq pos (min (next-single-property-change pos 'alita-line nil (point-max))
                     (next-single-property-change pos 'alita-source nil (point-max)))))
    (or hit previous (point-min))))

(defun alita-obsidian-navigation--refreshing ()
  (setq alita-obsidian-navigation--ready nil))

(defun alita-obsidian-navigation--rendered ()
  (setq alita-obsidian-navigation--ready t)
  (when-let* ((line alita-obsidian-navigation--pending))
    (setq alita-obsidian-navigation--pending nil)
    (goto-char (alita-obsidian-navigation--position line))))

(cl-defmethod xref-location-marker ((loc alita-obsidian-navigation-location))
  ;; Request the same user visit as C-x C-f, scoped to this reader jump.
  ;; Keep display and history under xref's control.
  (let ((file (xref-location-group loc))
        (line (xref-location-line loc)))
    (with-current-buffer (save-window-excursion
                           (funcall-interactively #'find-file file))
      (unless (equal alita-obsidian-file file)
        (user-error "Reader unavailable for %s" file))
      (setq alita-obsidian-navigation--pending
            (unless alita-obsidian-navigation--ready line))
      (copy-marker (if alita-obsidian-navigation--ready
                       (alita-obsidian-navigation--position line)
                     (point-min))))))

(defun alita-obsidian-navigation--anchor-line (file anchor)
  "Locate ANCHOR before switching, including hidden block IDs.
Match the reader's input: unsaved edits take precedence over disk.
Skip fenced code examples."
  (with-temp-buffer
    (if-let* ((live (find-buffer-visiting file))
              ((buffer-modified-p live)))
        (insert (with-current-buffer live
                  (save-restriction
                    (widen)
                    (buffer-substring-no-properties (point-min) (point-max)))))
      (insert-file-contents file))
    (goto-char (point-min))
    (let* ((block (string-prefix-p "^" anchor))
           (parts (split-string anchor "#" t "[ \t]+"))
           (candidate
            (concat "^ *\\(```+\\|~~~+\\)\\|"
                    (if block
                        (concat "\\(?:^\\|[ \t]\\)" (regexp-quote anchor) "[ \t]*$")
                      "^ \\{0,3\\}\\(#\\{1,6\\}\\)[ \t]+\\(.+?\\)\\(?:[ \t]+#+\\)?[ \t]*$")))
           levels result)
      (while (and (not result) (re-search-forward candidate nil t))
        (cond
         ((match-string 1)
          (unless (re-search-forward (concat "^ *" (match-string 1) "+[ \t]*$") nil t)
            (goto-char (point-max))))
         (block (setq result (line-number-at-pos)))
         (t
          (let ((level (length (match-string 2)))
                (title (match-string 3)))
            (while (and levels (<= level (car levels))) (pop levels))
            (when-let* ((want (nth (length levels) parts)))
              (when (or (string-equal-ignore-case title want)
                        (string-equal-ignore-case
                         (replace-regexp-in-string "[ \t]+" "-" title) want))
                (push level levels)
                (when (= (length levels) (length parts))
                  (setq result (line-number-at-pos)))))))))
      (or result (user-error "Anchor #%s not found in %s" anchor file)))))

(defun alita-obsidian-navigation--source ()
  (or (get-text-property (point) 'alita-source) alita-obsidian-file))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql alita-obsidian)))
  (or (get-text-property (point) 'alita-target)
      ;; Query results retain the embed for refresh, even on plain cells.
      (unless (get-text-property (point) 'alita-bases-result)
        (get-text-property (point) 'alita-embed))))

(defvar alita-obsidian-navigation--resolved nil
  "Already resolved (ID . FILE) during a synchronous xref jump.")

(defun alita-obsidian-navigation--resolve (id)
  (or (and (equal id (car alita-obsidian-navigation--resolved))
           (cdr alita-obsidian-navigation--resolved))
      (alita-md-resolve-link id (alita-obsidian-navigation--source))
      (user-error "Link target not found: %s" id)))

(defun alita-obsidian-navigation--item (file line summary)
  (xref-make summary (make-alita-obsidian-navigation-location :file file :line line)))

(cl-defmethod xref-backend-definitions ((_backend (eql alita-obsidian)) id)
  (let* ((file (alita-obsidian-navigation--resolve id))
         (anchor (cdr (alita-md-link-parts id))))
    (list (alita-obsidian-navigation--item
           file (if anchor (alita-obsidian-navigation--anchor-line file anchor) 1)
           id))))

(defun alita-obsidian-follow-link ()
  "Follow the reader link at point."
  (interactive)
  (let ((id (or (xref-backend-identifier-at-point 'alita-obsidian)
                (user-error "No link here"))))
    (cond
     ((string-match-p "\\`\\(?:https?\\|mailto\\):" id) (browse-url id))
     (t
      (let ((file (alita-obsidian-navigation--resolve id)))
        (if (string-suffix-p ".md" file t)
            (let ((alita-obsidian-navigation--resolved (cons id file)))
              (xref-find-definitions id))
          (xref-push-marker-stack)
          (find-file file)))))))

(defun alita-obsidian-navigation--mouse (event)
  (interactive "e")
  (mouse-set-point event)
  (when (xref-backend-identifier-at-point 'alita-obsidian)
    (alita-obsidian-follow-link)))

(defun alita-obsidian-navigation--backend () 'alita-obsidian)

(defun alita-obsidian-navigation--search (target done &optional sync)
  (alita-obsidian-service-backlinks
   target
   (lambda (matches err)
     (funcall done (mapcar (lambda (match)
                             (apply #'alita-obsidian-navigation--item match))
                           matches)
              err))
   sync))

(cl-defmethod xref-backend-references ((_backend (eql alita-obsidian)) id)
  ;; Generic xref expects a list.  The interactive reader command is async.
  (let (results failure)
    (alita-obsidian-navigation--search
     (alita-obsidian-navigation--resolve id)
     (lambda (refs err)
       (setq results refs failure err))
     t)
    (when failure (user-error "Backlink search failed: %s" failure))
    results))

(defvar-local alita-obsidian-navigation--cancel nil)

(defun alita-obsidian-navigation--stop ()
  (when alita-obsidian-navigation--cancel
    (funcall alita-obsidian-navigation--cancel)
    (setq alita-obsidian-navigation--cancel nil)))

(defun alita-obsidian-backlinks ()
  "Show backlinks to the link at point, or to this note."
  (interactive)
  (let* ((id (xref-backend-identifier-at-point 'alita-obsidian))
         (file (if id (alita-obsidian-navigation--resolve id) alita-obsidian-file))
         (origin (current-buffer))
         (window (selected-window)))
    (alita-obsidian-navigation--stop)
    (setq alita-obsidian-navigation--cancel
          (alita-obsidian-navigation--search
           file
           (lambda (refs err)
             (when (and (window-live-p window) (eq origin (window-buffer window)))
               (with-selected-window window
                 (setq alita-obsidian-navigation--cancel nil)
                 (cond (err (message "Backlink search failed: %s" err))
                       ((null refs) (message "No backlinks to %s" file))
                       (t (xref-push-marker-stack)
                          (funcall xref-show-xrefs-function (lambda () refs)
                                   (list (cons 'window window))))))))))))

(defun alita-obsidian-navigation-setup ()
  "Install buffer-local reader navigation."
  (add-hook 'kill-buffer-hook #'alita-obsidian-navigation--stop nil t)
  (add-hook 'change-major-mode-hook #'alita-obsidian-navigation--stop nil t)
  (add-hook 'xref-backend-functions #'alita-obsidian-navigation--backend nil t)
  (add-hook 'alita-obsidian-before-refresh-hook #'alita-obsidian-navigation--refreshing nil t)
  (add-hook 'alita-obsidian-after-render-hook #'alita-obsidian-navigation--rendered t t)
  (use-local-map (copy-keymap (or (current-local-map) (make-sparse-keymap))))
  (dolist (key '("M-." "RET"))
    (local-set-key (kbd key) #'alita-obsidian-follow-link))
  (local-set-key [return] #'alita-obsidian-follow-link)
  (local-set-key [mouse-1] #'alita-obsidian-navigation--mouse)
  (local-set-key (kbd "M-?") #'alita-obsidian-backlinks)
  (local-set-key (kbd "M-,") #'xref-go-back)
  (local-set-key (kbd "C-M-,") #'xref-go-forward))

(provide 'alita-lang-md-obsidian-navigation)
;;; alita-lang-md-obsidian-navigation.el ends here
