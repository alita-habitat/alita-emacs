;;; obsidian-render-tests.el --- Reader blocks -*- lexical-binding: t; -*-

(require 'ert)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian-render)

(defun alita-obsidian-render-test--insert (json)
  (alita-obsidian-render-node
   (with-temp-buffer
     (insert json)
     (goto-char (point-min))
     (json-parse-buffer :object-type 'alist :array-type 'list))
   "/tmp/note.md")
  (goto-char (point-min)))

(ert-deftest alita-obsidian-render-prose ()
  (with-temp-buffer
    (alita-obsidian-render-test--insert
     "{\"type\":\"root\",\"children\":[{\"type\":\"yaml\",\"value\":\"hidden\"},
       {\"type\":\"heading\",\"depth\":1,\"position\":{\"start\":{\"line\":6}},\"children\":[
       {\"type\":\"internalLink\",\"target\":\"path/name#part\",\"alias\":\"Here\"},
       {\"type\":\"embed\",\"target\":\"photo.png\",\"alias\":\"200\"}]},
       {\"type\":\"code\",\"value\":\"**literal**\\n[[link]]\"}]}")
    (should (looking-at "Here"))
    (should (equal (get-text-property 1 'alita-source) "/tmp/note.md"))
    (should (= (get-text-property 1 'alita-line) 6))
    (should (equal (get-text-property 1 'alita-target) "path/name#part"))
    (search-forward "photo.png")
    (should (equal (get-text-property (1- (point)) 'alita-embed) "photo.png"))
    (search-forward "**literal**\n[[link]]")
    (should-not (get-text-property (1- (point)) 'alita-target))
    (should (eq (char-before (point-max)) ?\n))))

(ert-deftest alita-obsidian-render-table-list ()
  (with-temp-buffer
    (alita-obsidian-render-test--insert
     "{\"type\":\"root\",\"children\":[
       {\"type\":\"list\",\"ordered\":true,\"start\":3,\"children\":[
       {\"type\":\"listItem\",\"checked\":false,\"children\":[{\"type\":\"text\",\"value\":\"todo\"}]}]},
       {\"type\":\"table\",\"children\":[
       {\"type\":\"tableRow\",\"children\":[{\"type\":\"tableCell\",\"children\":[{\"type\":\"text\",\"value\":\"\u7f16\u53f7\"}]},{\"type\":\"text\",\"value\":\"Title\"}]},
       {\"type\":\"tableRow\",\"children\":[{\"type\":\"text\",\"value\":\"1\"},{\"type\":\"link\",\"url\":\"a.md\",\"children\":[{\"type\":\"text\",\"value\":\"One\"}]}]}]}]}")
    (search-forward "3. ☐ todo")
    (search-forward "Title")
    (let ((column (current-column)))
      (search-forward "One")
      (should (= column (+ 2 (current-column))))
      (should (equal (get-text-property (1- (point)) 'alita-target) "a.md")))))

(ert-deftest alita-obsidian-render-nested-fold ()
  (with-temp-buffer
    (alita-obsidian-render-test--insert
     "{\"type\":\"blockquote\",\"callout\":{\"type\":\"voyage\",\"fold\":\"+\"},\"children\":[
       {\"type\":\"paragraph\",\"children\":[{\"type\":\"text\",\"value\":\"Tasks\"}]},
       {\"type\":\"blockquote\",\"callout\":{\"type\":\"wave\",\"fold\":\"-\"},\"children\":[
       {\"type\":\"paragraph\",\"children\":[{\"type\":\"text\",\"value\":\"03\"}]},
       {\"type\":\"paragraph\",\"children\":[{\"type\":\"text\",\"value\":\"T29\"}]}]},
       {\"type\":\"paragraph\",\"children\":[{\"type\":\"text\",\"value\":\"After\"}]}]}")
    (let* ((outer (search-forward "Tasks"))
           (inner (search-forward "WAVE 03"))
           (task (1- (search-forward "T29")))
           (after (1- (search-forward "After")))
           (buffer-read-only t))
      (should (invisible-p task))
      (should-not (invisible-p after))
      (goto-char outer)
      (alita-obsidian-render-toggle)
      (should (invisible-p after))
      (alita-obsidian-render-toggle)
      (should (invisible-p task))
      (goto-char inner)
      (alita-obsidian-render-toggle)
      (should-not (invisible-p task))
      (let ((inhibit-read-only t)) (erase-buffer))
      (should-not (overlays-in (point-min) (point-max))))))

(ert-deftest alita-obsidian-render-null-fields ()
  (with-temp-buffer
    (alita-obsidian-render-test--insert
     "{\"type\":\"blockquote\",\"callout\":null,\"children\":[
       {\"type\":\"list\",\"ordered\":false,\"start\":null,\"children\":[
       {\"type\":\"listItem\",\"checked\":null,\"checklist\":null,\"children\":[
       {\"type\":\"internalLink\",\"alias\":null,\"displayText\":\"dir/Name\",\"target\":\"dir/Name\"}]}]}]}")
    (should (equal (buffer-string) "│ • Name\n"))))

(ert-deftest alita-obsidian-render-implicit-title ()
  (with-temp-buffer
    (alita-obsidian-render-test--insert
     "{\"type\":\"blockquote\",\"callout\":{\"type\":\"tip\",\"fold\":\"-\"},
       \"position\":{\"start\":{\"line\":8}},\"children\":[
       {\"type\":\"paragraph\",\"position\":{\"start\":{\"line\":9}},
        \"children\":[{\"type\":\"text\",\"value\":\"Body\"}]}]}")
    (search-forward "Tip")
    (should-not (invisible-p (point)))
    (search-forward "Body")
    (should (invisible-p (1- (point))))))

(ert-deftest alita-obsidian-render-source-lines ()
  (with-temp-buffer
    (alita-obsidian-render-node
     '((type . "code") (lang . :null) (value . "alpha\nbeta")
       (position (start (line . 7)) (end (line . 10))))
     "/tmp/note.md")
    (should (= (get-text-property 1 'alita-line) 8))
    (should (= (get-text-property 7 'alita-line) 9))
    (alita-obsidian-render-node
     '((type . "list") (children ((type . "listItem") (checked . t)
                                  (checklist . "/") (children ((type . "text") (value . "doing"))))))
     "/tmp/note.md")
    (should (search-backward "[/] doing" nil t))))

(provide 'obsidian-render-tests)
;;; obsidian-render-tests.el ends here
