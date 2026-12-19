;;; alita-lang-md-obsidian-render.el --- Native Obsidian blocks -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'alita-lang-md-obsidian-render-style)
(require 'alita-lang-md-obsidian-render-table)
(require 'alita-lang-md-obsidian-render-callout)

(defun alita-obsidian-render--optional (key node)
  "Read nullable KEY from NODE parsed with Emacs JSON defaults."
  (let ((value (alist-get key node)))
    (unless (eq value :null) value)))

(defun alita-obsidian-render--line (node fallback)
  (or (alist-get 'line (alist-get 'start (alist-get 'position node))) fallback))

(defun alita-obsidian-render--lines (text line)
  "Map literal TEXT to successive source lines starting at LINE."
  (let ((start 0) end)
    (while (setq end (string-search "\n" text start))
      (insert (propertize (substring text start (1+ end)) 'alita-line line))
      (setq start (1+ end) line (1+ line)))
    (insert (propertize (substring text start) 'alita-line line))))

(defun alita-obsidian-render--video-url-p (target)
  "Recognize remote video files and player URLs without fetching TARGET."
  (let ((case-fold-search t))
    (when (string-match
           (rx bos "http" (? "s") "://" (group (+ (not (any ":/?#")))) (? ":" (+ digit))
               (group "/" (* (not (any "?#"))))) target)
      (let ((host (downcase (match-string 1 target)))
            (path (match-string 2 target)))
        (or (string-match-p
             (rx "." (or "mp4" "m4v" "webm" "mov" "mkv" "avi" "ogv" "mpeg" "mpg"
                         "flv" "wmv" "m3u8") eos)
             path)
            ;; Match player routes precisely so thumbnails remain images.
            (pcase host
              ((or "youtu.be" "www.youtu.be" "b23.tv")
               (string-match-p (rx bos "/" (+ (any alnum "_-")) (? "/") eos) path))
              ((or "youtube.com" "www.youtube.com" "m.youtube.com" "music.youtube.com"
                   "youtube-nocookie.com" "www.youtube-nocookie.com")
               (or (and (equal path "/watch")
                        (string-match-p
                         (rx bos (* (not (any "?#"))) "?"
                             (* (seq (* (not (any "#&"))) "&"))
                             "v=" (any alnum "_-"))
                         target))
                   (string-match-p
                    (rx bos "/" (or "embed" "shorts" "live" "v") "/"
                        (+ (any alnum "_-")) (? "/") eos) path)))
              ((or "vimeo.com" "www.vimeo.com" "player.vimeo.com")
               (string-match-p (rx bos "/" (? "video/") (+ digit) (? "/") eos) path))
              ((or "bilibili.com" "www.bilibili.com" "m.bilibili.com")
               (string-match-p (rx bos "/video/" (or "BV" "av") (+ alnum) (? "/") eos) path))))))))

(defun alita-obsidian-render--link (node line)
  (let* ((target (or (alist-get 'target node) (alist-get 'url node) ""))
         (embed (member (alist-get 'type node) '("image" "embed")))
         (video (and embed (alita-obsidian-render--video-url-p target)))
         (alias (alita-obsidian-render--optional 'alias node))
         (caption (and embed (or (alita-obsidian-render--optional 'alt node) alias)))
         (label (or (alita-obsidian-render--optional 'displayText node) target))
         (start (point)))
    (cond
     (video
      (let ((text (or (alita-obsidian-render--optional 'alt node) alias)))
        (insert (if (and text (string-match-p "[^[:space:]]" text)) text target))))
     (embed
      ;; Markdown stores the size in alt, wiki embeds in alias.
      (when (and caption
                 (string-match (rx (or bos "|") (group (+ digit) (? "x" (+ digit))) eos)
                               caption))
        (setq alias (match-string 1 caption)
              caption (substring caption 0 (match-beginning 0))))
      (unless (and caption (string-match-p "[^[:space:]]" caption))
        (setq caption nil))
      (insert "〔" (or caption (file-name-nondirectory target)) "〕")
      (unless caption (put-text-property start (point) 'alita-auto-label t)))
     ((alist-get 'children node)
      (dolist (child (alist-get 'children node))
        (alita-obsidian-render--node child line)))
     (t (insert (or alias (file-name-nondirectory label)))))
    (add-face-text-property start (point) 'link t)
    (add-text-properties start (point)
                         (list 'alita-target target 'help-echo target
                               'mouse-face 'highlight))
    (when (and embed (not video))
      ;; Adjacent occurrences need distinct property runs even for the same URL.
      (put-text-property start (point) 'alita-embed (copy-sequence target))
      (when alias (put-text-property start (point) 'alita-image-width alias)))))

(defun alita-obsidian-render--list (node line indent)
  (let ((ordered (eq t (alist-get 'ordered node)))
        (number (or (alita-obsidian-render--optional 'start node) 1)))
    (dolist (item (alist-get 'children node))
      (let* ((row (alita-obsidian-render--line item line))
             (mark (alita-obsidian-render--optional 'checklist item))
             (prefix (concat indent (if ordered (format "%d. " number) "• ")
                             (cond
                              ((and mark (not (member mark '(" " "x" "X"))))
                               (format "[%s] " mark))
                              ((eq t (alist-get 'checked item)) "☑ ")
                              ((or mark (eq :false (alist-get 'checked item))) "☐ ")
                              (t ""))))
             (pad (make-string (string-width prefix) ?\s)))
        (insert (propertize prefix 'face 'font-lock-constant-face 'alita-line row))
        (dolist (child (alist-get 'children item))
          (if (equal (alist-get 'type child) "list")
              (progn (unless (bolp) (insert "\n"))
                     (alita-obsidian-render--list child row pad))
            (when (bolp) (insert pad))
            (let ((beg (point)))
              (alita-obsidian-render--node child row)
              (put-text-property beg (point) 'wrap-prefix pad))))
        (unless (bolp) (insert "\n"))
        (cl-incf number)))))

(defun alita-obsidian-render--face (type node)
  (pcase type
    ("heading" (alita-obsidian-render-heading-face (or (alist-get 'depth node) 1)))
    ("strong" 'bold) ("emphasis" 'italic)
    ("highlight" 'highlight) ("delete" '(:strike-through t))
    ("blockquote" 'font-lock-doc-face)))

(defun alita-obsidian-render--node (node parent-line)
  (let* ((line (alita-obsidian-render--line node parent-line))
         (start (point))
         (type (alist-get 'type node))
         (value (alist-get 'value node))
         (children (alist-get 'children node)))
    (pcase type
      ((or "yaml" "blockId" "comment" "obsidianComment" "definition") nil)
      ((or "link" "internalLink" "embed" "image")
       (alita-obsidian-render--link node line))
      ("tag" (insert (propertize (concat "#" (alist-get 'name node)) 'face 'font-lock-keyword-face)))
      ("thematicBreak" (insert (propertize "────────────\n" 'face 'shadow)))
      ("break" (insert "\n"))
      ("html" (insert (if (string-match-p "^<br */?>$" value) "\n" value)))
      ((or "code" "inlineCode")
       ;; Fences consume a source line even without a language tag.
       (let* ((end (alist-get 'end (alist-get 'position node)))
              (last (alist-get 'line end))
              (fence (and (equal type "code")
                          (or (alita-obsidian-render--optional 'lang node)
                              (and last (> (- last line) (cl-count ?\n value)))))))
         (alita-obsidian-render--lines value (if fence (1+ line) line)))
       (add-face-text-property start (point) '(:inherit (fixed-pitch font-lock-string-face)))
       (when (equal type "code") (insert "\n")))
      ("table" (unless (bolp) (insert "\n"))
       (alita-obsidian-render-table node line #'alita-obsidian-render--node))
      ("list" (alita-obsidian-render--list node line ""))
      ((and "blockquote" (guard (alita-obsidian-render--optional 'callout node)))
       (alita-obsidian-render-callout node line #'alita-obsidian-render--node))
      (_
       (when (equal type "blockquote") (insert "│ "))
       (if children
           (dolist (child children) (alita-obsidian-render--node child line))
         (when value (alita-obsidian-render--lines value line)))
       (let ((face (alita-obsidian-render--face type node)))
         (when face (add-face-text-property start (point) face t)))
       (when (member type '("heading" "paragraph"))
         (insert "\n"))))
    ;; Fill only gaps such as punctuation, preserving child mappings.
    (let ((p start))
      (while (< p (point))
        (let ((end (next-single-property-change p 'alita-line nil (point))))
          (unless (get-text-property p 'alita-line)
            (put-text-property p end 'alita-line line))
          (setq p end))))))

(defun alita-obsidian-render-node (node file)
  "Insert a complete parseRemark block NODE from FILE at point.
Leave hidden metadata empty.  The caller controls buffer writability."
  (let ((start (point)))
    (alita-obsidian-render--node node 1)
    (when (< start (point))
      (unless (bolp)
        (insert (propertize "\n" 'alita-line (alita-obsidian-render--line node 1))))
      (alita-obsidian-render-style-block
       start (point) (unless (alita-obsidian-render--optional 'callout node)
                       (alist-get 'type node)))
      (put-text-property start (point) 'alita-source (expand-file-name file)))))

(provide 'alita-lang-md-obsidian-render)
;;; alita-lang-md-obsidian-render.el ends here
