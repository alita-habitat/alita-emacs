;;; backlinks-rg.el --- Match literal -e patterns in a test vault -*- lexical-binding: t; -*-

(require 'json)
(let ((args command-line-args-left)
      (coding-system-for-read 'utf-8-unix)
      (coding-system-for-write 'utf-8-unix)
      patterns found)
  (while args
    (when (equal (pop args) "-e")
      (push (pop args) patterns)))
  (let ((regexp (regexp-opt patterns))
        (case-fold-search nil))
    (dolist (file (directory-files-recursively "." "\\.md\\'"))
      (unless (equal (file-name-nondirectory file) "README.md")
        (with-temp-buffer
          (insert-file-contents file)
          (while (re-search-forward regexp nil t)
            (setq found t)
            (let ((line (buffer-substring (line-beginning-position)
                                          (line-end-position))))
              (princ (json-encode
                      (list :type "match"
                            :data (list :path (list :text file)
                                        :lines (list :text line)
                                        :line_number (line-number-at-pos)))))
              (terpri))
            (forward-line 1))))))
  (kill-emacs (if found 0 1)))
