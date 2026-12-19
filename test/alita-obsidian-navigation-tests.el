;;; alita-obsidian-navigation-tests.el --- T31 standalone tests -*- lexical-binding: t; -*-
(require 'ert)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian-navigation)

(defmacro alita-nav-test-with-vault (&rest body)
  (declare (indent 0))
  `(let* ((root (make-temp-file "nav-" t))
          (home (expand-file-name "Home.md" root))
          (source (expand-file-name "sub/Note.md" root))
          (dest (expand-file-name "sub/Other.md" root))
          (reader (generate-new-buffer " *nav-reader*"))
          (origin (generate-new-buffer " *nav-home*"))
          (history (cons nil nil)) (xref-history-storage (lambda () history)))
     (unwind-protect
         (save-window-excursion
           (make-directory (file-name-directory source))
           (with-temp-file home (insert "[[Other]]\n"))
           (with-temp-file source (insert "[[Other#\u6807\u9898|alias]]\n[link](Other.md)\n"))
           (with-temp-file dest (insert "```\n# \u6807\u9898\n```\n## \u6807\u9898\ntext ^abc\n"))
           (with-temp-file (expand-file-name "Other.md" root))
           (cl-letf (((symbol-function 'alita-md-vault-root) (lambda (_) root))
                     ((symbol-function 'alita-obsidian-start) #'ignore)
                     ((symbol-function 'alita-obsidian-open)
                      (lambda (file) (should (equal dest file))
                        (switch-to-buffer reader))))
             (dolist (buf (list origin reader))
               (switch-to-buffer buf)
               (use-local-map (make-sparse-keymap))
               (setq-local alita-obsidian-file (if (eq buf origin) home dest))
               (alita-obsidian-navigation-setup))
             (switch-to-buffer origin)
             (insert "A " (propertize "alias" 'alita-target "Other#\u6807\u9898"
                                      'alita-source source))
             (goto-char 4)
             ,@body))
       (kill-buffer reader) (kill-buffer origin)
       (delete-directory root t))))

(ert-deftest alita-nav-resolve ()
  (alita-nav-test-with-vault
   (with-temp-file (expand-file-name "A B.png" root))
   (should (equal dest (alita-md-resolve-link "[[Other#\u6807\u9898|alias]]" source)))
   (should (equal source (alita-md-resolve-link "#^a" source)))
   (should (equal dest (alita-md-resolve-link "sub/Other.md#^abc" home)))
   (should (equal (expand-file-name "A B.png" root)
                  (alita-md-resolve-link "../A%20B.png" source)))
   (should-not (alita-md-resolve-link "./Note" home))
   (should-not (alita-md-resolve-link "https://site/Other" source))
   (should-not (alita-md-resolve-link "missing" source))))

(ert-deftest alita-nav-async-history ()
  (alita-nav-test-with-vault
   (should (eq (xref-find-backend) 'alita-obsidian))
   (call-interactively (key-binding (kbd "M-.")))
   (should (eq reader (current-buffer)))
   (insert (propertize "embedded\n" 'alita-source home 'alita-line 4)
           (propertize "\u6807\u9898\n" 'alita-source dest 'alita-line 4)
           (propertize "text\n" 'alita-source dest 'alita-line 5))
   (run-hooks 'alita-obsidian-after-render-hook)
   (should (looking-at "\u6807\u9898"))
   (xref-go-back)
   (should (and (eq origin (current-buffer)) (= (point) 4)))
   (xref-go-forward)
   (should (looking-at "\u6807\u9898"))
   (xref-go-back)
   (put-text-property 3 8 'alita-target "Other#^abc")
   (call-interactively (key-binding (kbd "RET")))
   (should (looking-at "text"))
   (goto-char 1)
   (run-hooks 'alita-obsidian-after-render-hook)
   (should (= (point) 1))))

(ert-deftest alita-nav-missing-and-external ()
  (alita-nav-test-with-vault
   (dolist (id '("Other#absent" "missing"))
     (put-text-property 3 8 'alita-target id)
     (should-error (alita-obsidian-follow-link) :type 'user-error)
     (should (eq origin (current-buffer))))
   (let (url)
     (cl-letf (((symbol-function 'browse-url) (lambda (u) (setq url u))))
       (put-text-property 3 8 'alita-target "https://example.org/#a")
       (alita-obsidian-follow-link)
       (should (equal url "https://example.org/#a"))))))

(ert-deftest alita-nav-backlinks-missing-ripgrep ()
  (alita-nav-test-with-vault
   (let ((exec-path (list root)))
     (should (equal '(user-error "Backlinks require ripgrep")
                    (should-error (call-interactively (key-binding (kbd "M-?")))
                                  :type 'user-error))))))

(defconst alita-nav-test-rg-fixture
  (expand-file-name "fixtures/backlinks-rg.el" (file-name-directory load-file-name)))

(defun alita-nav-test-install-rg (root)
  "Run the fixture in a child Emacs as rg in ROOT."
  (let ((program (expand-file-name "rg" root))
        (emacs (expand-file-name invocation-name invocation-directory)))
    (with-temp-file program
      (insert "#!/bin/sh\nexec " (shell-quote-argument emacs)
              " -Q --batch -l " (shell-quote-argument alita-nav-test-rg-fixture)
              " -- \"$@\"\n"))
    (set-file-modes program #o700)))

(defmacro alita-nav-test-with-search (&rest body)
  "Use real ripgrep when available, otherwise install a Vault-local matcher."
  (declare (indent 0))
  `(alita-nav-test-with-vault
     (let ((exec-path exec-path))
       (unless (executable-find "rg")
         (alita-nav-test-install-rg root)
         (push root exec-path))
       ,@body)))

(ert-deftest alita-nav-backlinks ()
  (alita-nav-test-with-search
   (let ((refs (xref-backend-references 'alita-obsidian "Other")))
     (should (= 2 (length refs)))
     (dolist (ref refs)
       (should (equal source (xref-location-group (xref-item-location ref))))))
   (dolist (name '("Project.v2.md" "Project.md" "Project.v2.pdf"))
     (with-temp-file (expand-file-name name (file-name-directory source))))
   (with-temp-file source
     (insert "[[Project.v2]]\n[[Project.v2.md|\u522b\u540d]]\n[[Project]]\n"
             "[[Project.v2.pdf|Project.v2]]\n[[Other|Project.v2.md]]\n"
             "[link](Project%2Ev2#section)\n"))
   (dolist (case '(("Project.v2" 1 2 6) ("Project" 3)))
     (let ((refs (xref-backend-references 'alita-obsidian (car case))))
       (should (equal (cdr case)
                      (mapcar (lambda (ref)
                                (let ((loc (xref-item-location ref)))
                                  (should (equal source (xref-location-group loc)))
                                  (xref-location-line loc)))
                              refs)))))))

(ert-deftest alita-nav-local-anchor-and-encoded-title ()
  (alita-nav-test-with-vault
   (should (equal dest (alita-md-resolve-link "[[#\u6807\u9898]]" dest)))
   (switch-to-buffer reader)
   (insert (propertize "start\n" 'alita-source dest 'alita-line 1
                       'alita-target "#%E6%A0%87%E9%A2%98")
           (propertize "\u6807\u9898\n" 'alita-source dest 'alita-line 4))
   (goto-char 1)
   (run-hooks 'alita-obsidian-after-render-hook)
   (alita-obsidian-follow-link)
   (should (looking-at "\u6807\u9898"))
   (xref-go-back)
   (should (= 1 (point)))))

(ert-deftest alita-nav-mouse-attachment ()
  (alita-nav-test-with-vault
   (let ((pdf (expand-file-name "sub/file.pdf" root)) opened)
     (with-temp-file pdf)
     (put-text-property 3 8 'alita-target "file.pdf")
     (cl-letf (((symbol-function 'mouse-set-point) (lambda (_) (goto-char 4)))
               ((symbol-function 'find-file) (lambda (file) (setq opened file))))
       (goto-char 1)
       (funcall (key-binding [mouse-1]) nil)
       (should (equal opened pdf))))))

(ert-deftest alita-nav-asynchronous-backlinks ()
  (alita-nav-test-with-search
   (let* (items
          (xref-show-xrefs-function
           (lambda (fetch _options) (setq items (funcall fetch)))))
     (call-interactively (key-binding (kbd "M-?")))
     (should-not items)
     (with-timeout (3 (ert-fail "No backlinks returned"))
       (while (not items) (accept-process-output nil 0.05)))
     (dolist (item items)
       (should (equal source (xref-location-group (xref-item-location item)))))
     (should (equal '(1 2) (mapcar (lambda (item)
                                     (xref-location-line (xref-item-location item)))
                                   items))))))

(ert-deftest alita-nav-heading-scope ()
  (alita-nav-test-with-vault
   (with-temp-file dest
     (insert "# Parent\n## Some Title\n# Next\n## Wrong\n"))
   (let ((item (car (xref-backend-definitions 'alita-obsidian
                                              "Other#Parent#some-title"))))
     (should (= 2 (xref-location-line (xref-item-location item)))))
   (should-error (xref-backend-definitions 'alita-obsidian "Other#Parent#Wrong")
                 :type 'user-error)
   ;; The reader can refresh before auto-revert catches up.
   (let ((create-lockfiles nil))
     (with-temp-buffer
       (insert-file-contents dest t)
       (set-buffer-modified-p nil)
       (with-temp-file dest (insert "Intro\n# Parent\n## Renamed\n"))
       (cl-flet ((jump-line (id)
                   (with-current-buffer origin
                     (xref-location-line
                      (xref-item-location
                       (car (xref-backend-definitions 'alita-obsidian id)))))))
         (should (= 3 (jump-line "Other#Parent#Renamed")))
         (should-not (buffer-modified-p))
         (should (looking-at "# Parent"))
         (erase-buffer)
         (insert "# Draft\n")
         (with-temp-file dest (insert "# Disk\n"))
         (should (= 1 (jump-line "Other#Draft")))
         (should (buffer-modified-p))
         (should (equal (buffer-string) "# Draft\n")))))))

(ert-deftest alita-nav-routed-reader ()
  (require 'alita-lang-md-obsidian)
  (require 'alita-lang-md-obsidian-render)
  (let* ((root (make-temp-file "nav-integration-" t))
         (file (expand-file-name "Note.md" root))
         (alita-obsidian-mode-hook '(alita-obsidian-navigation-setup))
         (history (cons nil nil))
         (xref-history-storage (lambda () history))
         reader callback)
    (unwind-protect
        (save-window-excursion
          (make-directory (expand-file-name ".obsidian" root))
          (with-temp-file file (insert "Intro\n# Title\n"))
          (cl-letf (((symbol-function 'alita-obsidian-start) #'ignore)
                    ((symbol-function 'alita-obsidian-parse)
                     (lambda (_file _text done) (setq callback done))))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (alita-obsidian-navigation-setup)
              (alita-obsidian-render-node
               '((type . "internalLink") (target . "Note#Title")
                 (alias . "alias") (displayText . "alias"))
               (expand-file-name "Origin.md" root))
              (goto-char 1)
              (alita-obsidian-follow-link)
              (setq reader (current-buffer))
              (should (derived-mode-p 'alita-obsidian-mode))
              (funcall callback
                       '(((type . "paragraph") (value . "Intro")
                          (position (start (line . 1) (offset . 0))))
                         ((type . "heading") (depth . 1) (value . "Title")
                          (position (start (line . 2) (offset . 6)))))
                       t nil)
              (should (looking-at "Title"))
              (should-not (find-buffer-visiting file)))))
      (when (buffer-live-p reader) (kill-buffer reader))
      (delete-directory root t))))
;;; alita-obsidian-navigation-tests.el ends here

(ert-deftest alita-nav-reused-reader-waits-for-new-lines ()
  (with-temp-buffer
    (setq-local alita-obsidian-file "/tmp/reader.md")
    (alita-obsidian-navigation-setup)
    (run-hooks 'alita-obsidian-after-render-hook)
    (run-hooks 'alita-obsidian-before-refresh-hook)
    (cl-letf (((symbol-function 'find-file) (lambda (&rest _) (current-buffer))))
      (xref-location-marker (make-alita-obsidian-navigation-location
                             :file alita-obsidian-file :line 4)))
    (insert "intro\n" (propertize "Target" 'alita-source alita-obsidian-file 'alita-line 4))
    (goto-char (point-min))
    (run-hooks 'alita-obsidian-after-render-hook)
    (should (looking-at "Target"))))
