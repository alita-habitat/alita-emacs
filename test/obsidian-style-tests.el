;;; obsidian-style-tests.el --- Reader presentation -*- lexical-binding: t; -*-
(require 'ert)
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian)
(require 'alita-lang-md-obsidian-render)

(ert-deftest obs-style-reader-local ()
  (let ((original face-remapping-alist))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (alita-obsidian-mode)
        (should (string-match-p "Reader" header-line-format))
        (should (> (car (window-margins)) 0))
        (should (> line-spacing 0))
        (should (assq 'link face-remapping-alist))))
    (should (equal original face-remapping-alist))))

(ert-deftest obs-style-wave-preserves-link ()
  (with-temp-buffer
    (alita-obsidian-render-node
     '((type . "blockquote") (callout (type . "wave"))
       (children ((type . "paragraph") (value . "X"))
                 ((type . "paragraph")
                  (children ((type . "internalLink") (target . "doc") (alias . "Go"))))))
     "/tmp/a.md")
    (should (equal (buffer-string) "WAVE X\nGo\n"))
    (should (equal (get-text-property 8 'alita-target) "doc"))
    (should (eq 'alita-obsidian-wave (get-text-property 1 'face)))
    (should (memq 'alita-obsidian-wave-link (get-text-property 8 'face)))))
