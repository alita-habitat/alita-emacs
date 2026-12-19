;;; alita-lang-md-obsidian-render-style.el --- Reader typography -*- lexical-binding: t; -*-

(require 'face-remap)

(defgroup alita-obsidian nil
  "Obsidian reader typography."
  :group 'faces)

(defface alita-obsidian-header
  '((((class color) (min-colors 89) (background dark))
     :background "#202734" :box (:line-width 5 :color "#202734"))
    (((class color) (min-colors 89))
     :background "#e7eff4" :box (:line-width 5 :color "#e7eff4"))
    (t :inherit mode-line))
  "Reader header padding and background.")

(defface alita-obsidian-accent
  '((((class color) (min-colors 89) (background dark)) :foreground "#efc18c")
    (((class color) (min-colors 89)) :foreground "#875014")
    (t :inherit font-lock-constant-face))
  "Primary title and Wave accent.")

(defface alita-obsidian-section
  '((((class color) (min-colors 89) (background dark)) :foreground "#8cd2c4")
    (((class color) (min-colors 89)) :foreground "#106860")
    (t :inherit font-lock-type-face))
  "Section accent.")

(defface alita-obsidian-reader-link
  '((((class color) (min-colors 89) (background dark)) :foreground "#92c6fc" :underline nil)
    (((class color) (min-colors 89)) :foreground "#215e9b" :underline nil)
    (t :underline nil :weight bold))
  "Reader links retain mouse highlighting.")

(defface alita-obsidian-wave
  '((t :inherit alita-obsidian-accent :weight bold :height 0.9))
  "Compact Wave label.")

(defface alita-obsidian-wave-link
  '((t :inherit default :underline nil))
  "Use body text for linked Wave descriptions.")

(defconst alita-obsidian-render-header "   Obsidian    /    Reader")

(defun alita-obsidian-render-style-setup ()
  "Apply typography only to this reader and its windows."
  (setq-local header-line-format alita-obsidian-render-header
              line-spacing 0.32 left-margin-width 3 right-margin-width 3)
  ;; The reader may already be displayed when its major mode starts.
  (dolist (window (get-buffer-window-list))
    (set-window-margins window left-margin-width right-margin-width))
  (face-remap-add-relative 'link 'alita-obsidian-reader-link)
  (face-remap-add-relative 'header-line '(:weight bold :height 0.95)
                           'alita-obsidian-section 'alita-obsidian-header))

(defun alita-obsidian-render-heading-face (depth)
  "Scale headings at DEPTH relative to the reader font."
  (list :weight 'bold :height (or (nth (1- depth) '(1.85 1.32 1.22 1.15 1.1 1.05)) 1.0)
        :inherit (if (= depth 1) 'alita-obsidian-accent 'alita-obsidian-section)))

(defun alita-obsidian-render-style-leading ()
  "Use newline leading from the outset so slices never shift wrapped text.
Buffer leading separates image rows even with line-height t.  A default
property yields to explicit block and row spacing, unlike an overlay."
  (when (and line-spacing (not (equal line-spacing 0)))
    (setq-local default-text-properties
                (cons 'line-spacing (cons line-spacing default-text-properties))
                line-spacing 0)))

(defun alita-obsidian-render-style-boundary (pos)
  "Set the gap before POS on the preceding body block's newline."
  (when (and (> pos (point-min)) (get-text-property (1- pos) 'alita-body-end))
    (let ((gap (if (get-text-property pos 'alita-heading-start) 2.4 1.1)))
      (put-text-property (1- pos) pos 'line-spacing gap)
      ;; The empty line after an image occupies the gap itself.
      (when (get-text-property (1- pos) 'alita-image-end)
        (put-text-property (1- pos) pos 'line-height (list 1 gap))))))

(defun alita-obsidian-render-style-block (start end type)
  "Space a top-level block of TYPE at START..END without adding text.
Only body blocks own a variable gap.  Consecutive headings keep
a single trailing gap, and tables and callouts own their own rows."
  (pcase type
    ("heading"
     (put-text-property start (1+ start) 'alita-heading-start t)
     (put-text-property (1- end) end 'line-spacing 0.75))
    ((or "paragraph" "list" "blockquote" "code")
     (put-text-property (1- end) end 'alita-body-end t)
     (alita-obsidian-render-style-boundary end)))
  (alita-obsidian-render-style-boundary start))

(defun alita-obsidian-render-style-title (start end kind)
  "Style a callout of KIND from START through its newline at END."
  (add-face-text-property
   start end
   (pcase kind
     ("wave" 'alita-obsidian-wave)
     ("studio" '(:inherit shadow :height 0.84 :weight bold))
     (_ '(:inherit alita-obsidian-section :weight bold :height 1.28)))
   t)
  ;; A taller newline separates groups without introducing searchable text.
  (put-text-property (1- end) end 'face '(:height 1.55))
  (put-text-property (1- end) end 'line-spacing 0.3))

(defun alita-obsidian-render-style-wave-row (start end)
  "Style Wave links from START to END without replacing their targets."
  (put-text-property (1- end) end 'line-spacing 0.28)
  (while (< start end)
    (let ((next (next-single-property-change start 'alita-target nil end)))
      (when (get-text-property start 'alita-target)
        (add-face-text-property start next 'alita-obsidian-wave-link))
      (setq start next))))

(provide 'alita-lang-md-obsidian-render-style)
;;; alita-lang-md-obsidian-render-style.el ends here
