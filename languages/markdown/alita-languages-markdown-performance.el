;;; alita-languages-markdown-performance.el --- Markdown Performance -*- lexical-binding: t; -*-

;; markdown-mode builds its entire candidate list eagerly, probing two
;; grammar libraries per fence even when neither mode could be selected.
(defun markdown-performance--markdown-language (original lang)
  (let* ((lower (downcase lang))
         (eligible #'markdown--lang-mode-predicate)
         (mapped (cl-find-if eligible (list (cdr (assoc lang markdown-code-lang-modes))
                                            (cdr (assoc lower markdown-code-lang-modes))))))
    (cond
     (mapped mapped)
     ((or (funcall eligible (intern-soft (concat lang "-ts-mode")))
          (funcall eligible (intern-soft (concat lower "-ts-mode"))))
      (funcall original lang))
     (t (cl-find-if eligible
                    (list (intern-soft (concat lang "-mode"))
                          (intern-soft (concat lower "-mode"))))))))
(with-eval-after-load 'markdown-mode
  (when (fboundp 'markdown--lang-mode-predicate)
    (advice-add 'markdown-get-lang-mode :around #'markdown-performance--markdown-language)))

;; A link is styled as a link until navigation checks its destination.
(defvar markdown-performance--painting-links nil)
(defun markdown-performance--paint-links (paint &rest args)
  (let ((markdown-performance--painting-links t))
    (apply paint args)))
(defun markdown-performance--link-target (resolve name)
  (if (and markdown-performance--painting-links buffer-file-name
           (bound-and-true-p obsidian-markdown-buffer-p))
      buffer-file-name
    (funcall resolve name)))
(with-eval-after-load 'markdown-mode
  (dolist (fn '(markdown-fontify-wiki-links markdown-fontify-region-wiki-links))
    (advice-add fn :around #'markdown-performance--paint-links))
  (advice-add 'markdown-convert-wiki-link-to-filename :around #'markdown-performance--link-target))

(provide 'alita-languages-markdown-performance)
