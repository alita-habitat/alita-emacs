;;; obsidian-spacing-tests.el --- Reader block spacing -*- lexical-binding: t; -*-
(require 'ert)
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian-mode)
(require 'alita-lang-md-obsidian-render)

(defun obs-spacing-lines ()
  (save-excursion
    (goto-char (point-min))
    (let (rows)
      (while (< (point) (point-max))
        (push (or (get-char-property (line-end-position) 'line-spacing)
                  line-spacing) rows)
        (forward-line))
      (nreverse rows))))

(ert-deftest obs-spacing-blocks ()
  (with-temp-buffer
    (setq-local line-spacing 0.32)
    (dolist (node '(((type . "heading") (value . "\u9996"))
                    ((type . "heading") (value . "A\nB"))
                    ((type . "paragraph") (value . "\u4e00\ntwo"))
                    ((type . "list")
                     (children ((children ((type . "paragraph") (value . "a"))))
                               ((children ((type . "paragraph") (value . "b"))))))
                    ((type . "blockquote") (children ((type . "paragraph") (value . "\u5f15"))))
                    ((type . "code") (value . "  x\n    y"))
                    ((type . "paragraph") (value . "end"))
                    ((type . "heading") (value . "H"))))
      (alita-obsidian-render-node node "/tmp/a.md"))
    (should (equal (buffer-string) "\u9996\nA\nB\n\u4e00\ntwo\n• a\n• b\n│ \u5f15\n  x\n    y\nend\nH\n"))
    (pcase-let ((`(,adj ,inner ,after ,hard ,para ,item ,list-end ,quote-end
                         ,code ,code-end ,before ,last) (obs-spacing-lines)))
      (should (> before para after hard))
      (should (= adj after last))
      (should (= inner hard item code line-spacing))
      (should (= list-end quote-end code-end para)))))

(ert-deftest obs-spacing-patch-reused-edges ()
  (with-temp-buffer
    (setq-local alita-obsidian-file "/tmp/a.md")
    (let ((old []) (p '((type . "paragraph") (value . "p")))
          (h '((type . "heading") (value . "h"))))
      (dolist (nodes (list (list p p h) (list p h) (list p h p h) (list p p h)))
        (let* ((new (vconcat (mapcar #'alita-obsidian-document-block nodes)))
               (step (alita-obsidian--patch old new)))
          (while (funcall step))
          (setq old new)
          (should (equal (obs-spacing-lines)
                         (with-temp-buffer
                           (dolist (node nodes) (alita-obsidian-render-node node "/tmp/a.md"))
                           (obs-spacing-lines)))))))))

(ert-deftest obs-spacing-stable-before-image-load ()
  (save-window-excursion
    (let ((file (make-temp-file "spacing" nil ".md")) reader)
      (unwind-protect
          (cl-letf (((symbol-function 'alita-obsidian-refresh) #'ignore))
            (setq reader (alita-obsidian-mode-open file))
            (with-current-buffer reader
              (should (zerop line-spacing))
              (should (= 0.32 (plist-get default-text-properties 'line-spacing)))))
        (when (buffer-live-p reader) (kill-buffer reader))
        (delete-file file)))))

(ert-deftest obs-spacing-slices-preserve-leading ()
  (with-temp-buffer
    (setq-local line-spacing 0.32)
    (insert (propertize "p\n" 'line-spacing 1.1) "img")
    (let ((slot (alita-obsidian-render-embed-slot 3 6)))
      (cl-letf (((symbol-function 'create-image) (lambda (&rest _) '(image :type png)))
                ((symbol-function 'alita-obsidian-render-embed-line-height) (lambda () 20))
                ((symbol-function 'image-size) (lambda (&rest _) '(42 . 45))))
        (alita-obsidian-render-embed-body slot nil "/tmp/img.png" 42))
      (should (equal (obs-spacing-lines) '(1.1 0.32 0 0 0))))))

(provide 'obsidian-spacing-tests)
;;; obsidian-spacing-tests.el ends here
