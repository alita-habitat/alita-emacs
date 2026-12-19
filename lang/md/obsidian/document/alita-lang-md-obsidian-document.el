;;; alita-lang-md-obsidian-document.el --- Top-level block identity -*- lexical-binding: t; -*-
(require 'map)
(require 'cl-lib)

(defvar alita-obsidian-before-refresh-hook nil
  "Run before the reader starts replacing blocks.")
(defvar alita-obsidian-after-render-hook nil
  "Run without arguments in the reader after the final block.")
(defvar-local alita-obsidian-file nil)

(defun alita-obsidian-document-base-layout (target)
  "Return the dashboard layout for an exact embedded Base TARGET."
  (pcase target
    ("Gemini/Habitat/Emacs/Bases/Projects.base#Projects"
     '(:layout cards :hide (path)))
    ("Gemini/Habitat/Emacs/Bases/Tasks.base#Emacs"
     '(:sort ID :hide (path)))
    ("Gemini/Habitat/Bases/Tasks.base#Habitat"
     '(:view "Reader" :sort ID :group project :hide (path)))
    ((or "Gemini/Habitat/Bases/Ecosystem.base#Ecosystem"
         "Gemini/Habitat/Bases/Workflows.base#Workflows"
         "Gemini/Habitat/Bases/Ideas.base#Ideas")
     '(:view "Reader" :layout cards :sort order :hide (path order)))))

(cl-defstruct alita-obsidian-document-block key line start node)

(defun alita-obsidian-document--relative (tree line)
  ;; Keep relative line spans and columns, independent of absolute offsets.
  (cond ((not (consp tree)) tree)
        ((eq (car tree) 'position)
         (mapcar (lambda (edge)
                   (when-let* ((pos (alist-get edge (cdr tree))))
                     (cons (- (alist-get 'line pos) line) (alist-get 'column pos))))
                 '(start end)))
        ((symbolp (car tree))
         (cons (car tree) (alita-obsidian-document--relative (cdr tree) line)))
        (t (mapcar (lambda (child) (alita-obsidian-document--relative child line)) tree))))

(defun alita-obsidian-document-block (node)
  "Index NODE without retaining its parse tree after rendering."
  (let ((line (or (map-nested-elt node '(position start line)) 1))
        (print-length nil) (print-level nil))
    (make-alita-obsidian-document-block
     :line line :node node
     :key (secure-hash 'sha256
                       (prin1-to-string (alita-obsidian-document--relative node line))))))

(defun alita-obsidian-document-change (old new)
  "Return (prefix-length old-end new-end) for a single changed range."
  (let ((beg 0) (a (length old)) (b (length new)))
    (cl-flet ((same (i j)
                (equal (alita-obsidian-document-block-key (aref old i))
                       (alita-obsidian-document-block-key (aref new j)))))
      (while (and (< beg (min a b)) (same beg beg)) (cl-incf beg))
      (while (and (> (min a b) beg) (same (1- a) (1- b)))
        (cl-decf a) (cl-decf b)))
    (list beg a b)))

(provide 'alita-lang-md-obsidian-document)
