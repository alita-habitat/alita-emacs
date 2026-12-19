;;; md-shared-link-tests.el --- Vault fallback compatibility -*- lexical-binding: t; -*-
(require 'ert)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-edit-obsidian)
(defvar markdown-wiki-link-search-type)

(ert-deftest alita-md-shared-wiki-fallback ()
  (let* ((root (make-temp-file "wiki" t))
         (source (expand-file-name "here/host.md" root))
         (near (expand-file-name "here/sub/Two Words.md" root))
         (far (expand-file-name "other/Two Words.md" root))
         (native (lambda (_) "Two Words.md"))
         (markdown-wiki-link-search-type nil)
         (obsidian-markdown-following-link t))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name source)
          (make-directory (expand-file-name ".obsidian" root))
          (dolist (file (list near far))
            (make-directory (file-name-directory file) t)
            (write-region "x" nil file nil 'silent))
          (should (equal near (alita-md-resolve-link "Two Words" source)))
          (should (equal near (obsidian-markdown-resolve-wiki-link native "Two_Words")))
          (setq markdown-wiki-link-search-type '(sub-directories))
          (should (equal far (obsidian-markdown-resolve-wiki-link native "Two_Words")))
          (should (equal near (obsidian-markdown-resolve-wiki-link
                               (lambda (_) "Two Words.md.md") "Two Words.md")))
          (should (equal "../other/Two Words.md"
                         (obsidian-markdown-resolve-wiki-link
                          (lambda (_) "../other/Two Words.md") "Two Words")))
          (let ((obsidian-markdown-following-link nil))
            (should (equal "Two Words.md"
                           (obsidian-markdown-resolve-wiki-link native "Two_Words")))))
      (delete-directory root t))))

(ert-deftest alita-md-shared-index-order ()
  (let* ((root (file-name-as-directory (make-temp-file "wiki" t)))
         (index (make-hash-table :test #'equal))
         (alita-md-link-index-function nil))
    (unwind-protect
        (progn
          (dolist (name '("a/X.md" "a-b/X.md" "X.md"))
            (let ((file (expand-file-name name root)))
              (make-directory (file-name-directory file) t)
              (write-region "x" nil file nil 'silent)))
          (iter-do (_ (alita-md-link-build-index root index)))
          (let ((expected (alita-md-link-nearest root root '("X.md")))
                (alita-md-link-index-function (lambda (_) index)))
            (should (equal expected (alita-md-link-nearest root root '("X.md"))))))
      (delete-directory root t))))

;;; md-shared-link-tests.el ends here
