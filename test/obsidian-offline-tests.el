;;; obsidian-offline-tests.el --- Parser-independent reader regressions -*- lexical-binding: t; -*-
(require 'ert)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian)
(require 'alita-lang-md-obsidian-mode-bases)
(require 'alita-lang-md-obsidian-navigation)

(ert-deftest alita-bases-plain-cell ()
  (with-temp-buffer
    (alita-obsidian-bases-replace
     1 1 "Tasks.base" "Panel.md" 3
     (alita-obsidian-bases-table '(((title . "Unknown") (deps . "T90, T91")))))
    (goto-char 1)
    (should-not (xref-backend-identifier-at-point 'alita-obsidian))
    (search-forward "T90")
    (should-error (alita-obsidian-follow-link) :type 'user-error)
    (should (equal "Tasks.base" (get-text-property (point) 'alita-embed)))))

(ert-deftest alita-bases-groups-preserve-links-and-runs ()
  (let* ((alita-obsidian-bases-layouts '(("G.base" :group file.path)))
         (rows '(((file.path . "A.md") (name . "Alpha"))
                 ((file.path . "B.md") (name . "Beta"))
                 ((file.path . "A.md") (name . "Again"))))
         (text (alita-obsidian-bases-display "G.base" rows nil)))
    (should (= 3 (cl-count ?▸ text)))
    (dolist (label '("Alpha" "A.md" "Again"))
      (should (equal "A.md" (get-text-property (string-search label text)
                                               'alita-target text))))))

(ert-deftest obs-wave-status-fields ()
  (dolist (pair '(("Open" . "○") ("Done" . "✓") ("Blocked" . "⊘") ("In Progress" . "▶")))
    (let ((badge (alita-obsidian-wave--badge
                  (format "task_id: T01\nstatus: '%s'\n" (car pair)))))
      (should (string-prefix-p (cdr pair) badge))
      (should (facep (get-text-property 0 'face badge)))))
  (should-not (alita-obsidian-wave--badge "status: Done"))
  (should-not (alita-obsidian-wave--badge "task_id: T01\n  status: Done"))
  (should-not (alita-obsidian-wave--badge "task_id: T01\nstatus: Unknown")))

(ert-deftest obs-wave-late-status ()
  (with-temp-buffer
    (insert "Task")
    (let ((ov (make-overlay 1 5)) callbacks)
      (cl-letf (((symbol-function 'alita-obsidian-parse)
                 (lambda (_file _text callback) (push callback callbacks))))
        (dolist (stamp '(old new))
          (overlay-put ov 'wave-stamp stamp)
          (alita-obsidian-wave--update "card" (list ov) stamp))
        (funcall (car callbacks) '(((type . "yaml") (value . "task_id: T01\nstatus: Done"))) t nil)
        (funcall (cadr callbacks) nil t "late failure")
        (should (string-prefix-p "✓" (overlay-get ov 'before-string)))))))

(ert-deftest obs-wave-poll-submits-in-owning-reader ()
  (with-temp-buffer
    (let ((reader (current-buffer)) (ov (make-overlay 1 1)) owner)
      ;; Timer dispatch can run while another reader is current.
      (with-temp-buffer
        (cl-letf (((symbol-function 'alita-obsidian-parse)
                   (lambda (&rest _) (setq owner (current-buffer)))))
          (alita-obsidian-wave--update "card" (list ov) 'stamp)
          (should (eq owner reader)))))))

(ert-deftest obs-integration-table-tiny-window ()
  (require 'alita-lang-md-obsidian-render)
  (with-temp-buffer
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 10)))
      (alita-obsidian-render-node
       '((type . "table")
         (children . (((children . (((value . "\u4e2d")) ((value . "B")) ((value . "C")) ((value . "D")))))
                      ((children . (((value . "")) ((value . "\u957f\u8bcd")) ((value . "XYZ"))))))))
       "/tmp/test.md"))
    (goto-char 1)
    (while (not (eobp))
      (should (< (string-width (buffer-substring (point) (line-end-position))) 10))
      (forward-line))
    (should (equal (replace-regexp-in-string "[^\u4e2dBCD\u957f\u8bcdXYZ]" "" (buffer-string))
                   "\u4e2dBCD\u957f\u8bcdXYZ"))))

(ert-deftest obs-integration-command-line-reader ()
  (let* ((root (make-temp-file "md-cli" t))
         (file (expand-file-name "note.md" root))
         (lib (file-name-directory (locate-library "alita-lang-md"))))
    (unwind-protect
        (with-temp-buffer
          (make-directory (expand-file-name ".obsidian" root))
          (write-region "# Heading" nil file)
          (let ((default-directory root))
            (should
             (zerop
              (call-process
               (expand-file-name invocation-name invocation-directory)
               nil t nil "-Q" "--batch" "-L" lib "-l" "alita-lang-md"
               "note.md" "--eval"
               "(unless (derived-mode-p 'alita-obsidian-mode) (error \"Expected reader\"))"
               "--visit" "note.md" "--eval"
               (prin1-to-string
                `(unless (and (derived-mode-p 'alita-obsidian-mode)
                              (not (find-buffer-visiting ,file))
                              (not (featurep 'markdown-mode)))
                   (error "Expected a cold reader"))))))))
      (delete-directory root t))))

(ert-deftest obs-integration-workspace-edit ()
  (require 'eglot)
  (let* ((root (make-temp-file "md-workspace" t))
         (file (expand-file-name "note.md" root))
         (auto-mode-alist nil)
         (edit '(:range (:start (:line 0 :character 2)
                         :end (:line 0 :character 5)) :newText "new")))
    (unwind-protect
        (save-window-excursion
          (make-directory (expand-file-name ".obsidian" root))
          (write-region "# old" nil file)
          (cl-letf (((symbol-function 'eglot--confirm-server-edits) #'ignore))
            (eglot--apply-workspace-edit
             nil `(:documentChanges
                   [(:textDocument (:uri ,(eglot-path-to-uri file) :version nil)
                     :edits [,edit])]) 'eglot-rename))
          (should (find-buffer-visiting file))
          (with-current-buffer (find-buffer-visiting file)
            (should (equal "# new" (buffer-string)))
            (should (buffer-modified-p))))
      (when-let* ((buf (find-buffer-visiting file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (delete-directory root t))))
