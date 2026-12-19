;;; obsidian-bases-navigation-tests.el --- Bases reader round trips -*- lexical-binding: t; -*-

(require 'ert)
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian)
(require 'alita-lang-md-obsidian-mode-bases)
(require 'alita-lang-md-obsidian-navigation)

(defun alita-bases-test-wait ()
  (with-timeout (8 (ert-fail "Reader timeout"))
    (while (or alita-obsidian--job alita-obsidian-bases--pending)
      (accept-process-output nil .02)))
  (should buffer-read-only)
  (should (derived-mode-p 'alita-obsidian-mode)))

(ert-deftest alita-bases-reader-round-trips ()
  (skip-unless (getenv "ALITA_OBSIDIAN_PARSER"))
  ;; Supply T40 rows at the service boundary, without assuming CLI metadata.
  (let* ((root (make-temp-file "bases reader " t))
         (panel (expand-file-name "Panel.md" root))
         (history (cons nil nil))
         (xref-history-storage (lambda () history))
         (alita-obsidian-bases-layouts
          '(("P.base#Projects" :layout cards)
            ("H.base#Habitat" :group area)))
         (rows '(("T.base#All Tasks"
                  ((status . "✅") (id . "T33") (title . "[[A#Details|\u4efb\u52a1\u522b\u540d]]")
                   (project . "[[P|\u9879\u76ee\u5165\u53e3]]") (deps . "[[B|T31]], [[C|T40]]"))
                  ((status . "○") (id . "T34") (title . "Unknown")))
                 ("P.base#Projects"
                  ((name . "[[P|\u9879\u76ee\u4e00]]") (summary . "First"))
                  ((name . "[[Q|\u9879\u76ee\u4e8c]]") (summary . "Second")))
                 ("H.base#Habitat"
                  ((area . "[[P|\u7532\u7ec4]]") (name . "[[B|\u6210\u5458\u4e00]]"))
                  ((area . "[[P|\u7532\u7ec4]]") (name . "[[C|\u6210\u5458\u4e8c]]"))
                  ((area . "[[Q|\u4e59\u7ec4]]") (name . "[[A|\u6210\u5458\u4e09]]"))
                  ((name . "\u672a\u5f52\u7c7b")))))
         origin)
    (unwind-protect
        (save-window-excursion
          (make-directory (expand-file-name ".obsidian" root))
          (dolist (id '("A" "B" "C" "P" "Q"))
            (with-temp-file (expand-file-name (concat id ".md") root)
              (insert "# " id "\n\n## Details\n")))
          (with-temp-file panel
            (dolist (view rows) (insert "![[" (car view) "]]\n\n")))
          (cl-letf (((symbol-function 'alita-obsidian-bases-query)
                     (lambda (target _source done)
                       (let ((timer (run-at-time .01 nil done (cdr (assoc target rows)) nil)))
                         (lambda () (cancel-timer timer))))))
            (setq origin (funcall-interactively #'find-file panel))
            (alita-bases-test-wait)
            (goto-char 1)
            (dolist (s '("✅" "T33" "\u4efb\u52a1\u522b\u540d" "\u9879\u76ee\u5165\u53e3" "T31" "T40" "○" "T34"
                         "Unknown" "\u9879\u76ee\u4e00" "First" "\u9879\u76ee\u4e8c" "Second" "\u7532\u7ec4"
                         "\u6210\u5458\u4e00" "\u6210\u5458\u4e8c" "\u4e59\u7ec4" "\u6210\u5458\u4e09" "\u672a\u5f52\u7c7b"))
              (should (search-forward s)))
            (should (= 1 (how-many "\u7532\u7ec4" 1 (point-max))))
            (should (string-match-p "\u9879\u76ee\u4e00\n.*First" (buffer-string)))
            (pcase-dolist (`(,label ,id ,heading)
                           '(("\u4efb\u52a1\u522b\u540d" "A" "Details") ("T31" "B") ("T40" "C")
                             ("\u9879\u76ee\u5165\u53e3" "P") ("\u9879\u76ee\u4e00" "P") ("\u9879\u76ee\u4e8c" "Q")
                             ("\u7532\u7ec4" "P") ("\u6210\u5458\u4e8c" "C") ("\u4e59\u7ec4" "Q") ("\u6210\u5458\u4e09" "A")))
              (goto-char 1)
              (search-forward label)
              (let ((pos (1- (point))))
                (if (member label '("\u4efb\u52a1\u522b\u540d" "T31" "T40" "\u9879\u76ee\u4e00" "\u7532\u7ec4"))
                    (funcall (key-binding [mouse-1])
                             (list 'mouse-1 (list (selected-window) pos '(0 . 0) 0)))
                  (goto-char pos)
                  (call-interactively (key-binding (kbd "RET"))))
                (alita-bases-test-wait)
                (should (equal alita-obsidian-file
                               (expand-file-name (concat id ".md") root)))
                (should (looking-at (or heading id)))
                (call-interactively (key-binding (kbd "M-,")))
                (should (eq origin (current-buffer)))
                (should (= pos (point)))))))
      (dolist (buf (buffer-list))
        (when-let* ((file (buffer-local-value 'alita-obsidian-file buf))
                    ((file-in-directory-p file root)))
          (kill-buffer buf)))
      (alita-obsidian-process-stop)
      (delete-directory root t))))

;;; obsidian-bases-navigation-tests.el ends here
