;;; obsidian-callout-tests.el --- Real parser reader checks -*- lexical-binding: t; -*-
;; Set ALITA_OBSIDIAN_PARSER to the CLI.
(require 'ert)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian-navigation)
(require 'alita-lang-md-obsidian)

(defun obs-callout-wait (ready)
  (let ((deadline (+ 10 (float-time))))
    (while (and (not (funcall ready)) (< (float-time) deadline))
      (accept-process-output nil .02))
    (should (funcall ready)))
  (goto-char (point-min)))

(defmacro obs-callout-reader (text &rest body)
  (declare (indent 1))
  `(let* ((file (make-temp-file "callout" nil ".md" ,text))
          (done nil)
          (alita-obsidian-after-render-hook (list (lambda () (setq done t))))
          reader)
     (save-window-excursion
       (unwind-protect
           (progn
             (setq reader (alita-obsidian-open file))
             (obs-callout-wait (lambda () done))
             ,@body)
         (when (buffer-live-p reader) (kill-buffer reader))
         (alita-obsidian-process-stop)
         (delete-file file)))))

(defconst obs-callout-emacs-sample
  (concat "> [!studio] [[Gemini/Habitat/Habitat|HABITAT]]\n"
          "> > [!desk] Projects\n"
          "> > ![[Gemini/Habitat/Emacs/Bases/Projects.base#Projects]]\n> >\n"
          "> > ```base\n> > filters: []\n> > ```\n>\n"
          "> > [!voyage] Tasks\n"
          (mapconcat
           (lambda (i)
             (format "> > > [!wave] %02d\n> > > *T%02d　Demo* [[card-%d|%s]]\n"
                     i i i (if (= i 3) "\u6d4b\u8bd5\u957f\u6807\u9898\u5728\u7a84\u7a97\u53e3\u7684\u6362\u884c\u548c\u7f29\u8fdb\u6548\u679c" "Example")))
           (number-sequence 1 7) "> >\n")
          ">\n> > [!queue]- All Tasks\n> > Summary\n"))

(defconst obs-callout-habitat-sample
  (concat "> [!habitat] HABITAT\n"
          "> > [!fleet] Ecosystem\n> > Alpha\n>\n"
          "> > [!queue]- All Tasks\n> > Beta\n>\n"
          "> > [!routes] Workflows\n> > Gamma\n>\n"
          "> > [!horizon] Ideas\n> > Delta\n"))

(defun obs-callout-find (label)
  (goto-char (1- (search-forward label)))
  (point))

(defun obs-callout-key (key)
  (should (eq (key-binding (kbd key)) 'alita-obsidian-render-toggle))
  (call-interactively (key-binding (kbd key))))

(ert-deftest obs-callout-emacs-dashboard ()
  (obs-callout-reader obs-callout-emacs-sample
    (split-window-right 36)
    (should (<= (window-body-width) 36))
    (should-not truncate-lines)
    (should-not truncate-partial-width-windows)
    (should (equal (get-text-property (obs-callout-find "HABITAT") 'alita-target)
                   "Gemini/Habitat/Habitat"))
    (search-forward "Projects")
    (should (equal (get-text-property (obs-callout-find "Projects.base") 'alita-embed)
                   "Gemini/Habitat/Emacs/Bases/Projects.base#Projects"))
    (obs-callout-find "Bases")
    (should (invisible-p (1+ (line-end-position))))
    (obs-callout-key "<return>")
    (should-not (invisible-p (1+ (line-end-position))))
    (search-forward "Tasks")
    (dotimes (i 7)
      (obs-callout-find (format "WAVE %02d" (1+ i)))
      (should (equal (get-text-property (point) 'alita-callout)
                     '("wave" "voyage" "studio")))
      (when (= i 2)
        (obs-callout-find "\u6d4b\u8bd5\u957f\u6807\u9898")
        (should (equal (get-text-property (point) 'alita-target) "card-3"))
        (should (= (get-text-property (point) 'alita-line)
                   (with-temp-buffer
                     (insert-file-contents file)
                     (search-forward "[[card-3|\u6d4b\u8bd5\u957f\u6807\u9898")
                     (line-number-at-pos))))
        (should (> (string-width (buffer-substring (line-beginning-position)
                                                   (line-end-position)))
                   (window-body-width)))
        (should (equal (get-text-property (point) 'wrap-prefix) "  "))
        (should (< (get-text-property (line-end-position) 'line-spacing) .3))))
    (let ((end (point)))
      (obs-callout-find "All Tasks")
      (should (equal (get-text-property (point) 'alita-callout) '("queue" "studio")))
      (should (invisible-p (1+ (line-end-position))))
      (should-not (invisible-p end))
      (obs-callout-key "TAB")
      (should-not (invisible-p (1+ (line-end-position)))))))

(ert-deftest obs-callout-habitat-dashboard ()
  (obs-callout-reader obs-callout-habitat-sample
    (search-forward "HABITAT")
    (cl-mapc (lambda (label line kind)
               (obs-callout-find label)
               (should (equal (get-text-property (point) 'alita-callout)
                              (list kind "habitat")))
               (should (= line (get-text-property (point) 'alita-line)))
               (should-not (invisible-p (point))))
             '("Ecosystem" "All Tasks" "Workflows" "Ideas")
             '(2 5 8 11)
             '("fleet" "queue" "routes" "horizon"))
    (should-not (string-match-p "\\[!" (buffer-string)))))

(ert-deftest obs-callout-literals-and-keys ()
  (obs-callout-reader
      "> [!note]+ Outer\n> > [!tip]- First\n> > ```md\n> > [!note] fake\n> > ```\n>\n> > [!tip] Second\n> > [[Note]]\n>\n> > \\[!tip] escaped\n\n> ordinary\n"
    (let* ((outer (obs-callout-find "Outer"))
           (first (obs-callout-find "First"))
           (fake (obs-callout-find "[!note] fake"))
           (second (obs-callout-find "Second"))
           (link (obs-callout-find "Note"))
           (escaped (obs-callout-find "[!tip] escaped"))
           (outside (obs-callout-find "ordinary")))
      (should (invisible-p fake))
      (should-not (invisible-p second))
      (should (equal (get-text-property link 'alita-target) "Note"))
      (dolist (pos (list fake escaped outside))
        (should-not (get-text-property pos 'alita-fold)))
      (goto-char outer)
      (obs-callout-key "RET")
      (should (invisible-p second))
      (should-not (invisible-p outside))
      (obs-callout-key "TAB")
      (should (invisible-p fake))
      (goto-char first)
      (obs-callout-key "<tab>")
      (should-not (invisible-p fake)))))

(ert-deftest obs-callout-refresh ()
  (let ((text "> [!note]+ Outer\n> > [!tip]- First\n> > ![[Bases/Projects.base#Projects]]\n>\n> > [!tip]- Second\n> > old\n"))
    (obs-callout-reader text
      (obs-callout-find "First")
      (obs-callout-key "TAB")
      (setq done nil)
      (with-temp-file file (insert "intro\n\n" (string-replace "old" "updated" text)))
      (alita-obsidian-refresh)
      (obs-callout-wait (lambda () done))
      (obs-callout-find "First")
      (should (equal (get-text-property (line-beginning-position) 'display) "▾"))
      (obs-callout-find "Projects.base")
      (should (equal (get-text-property (point) 'alita-embed) "Bases/Projects.base#Projects"))
      (should-not (invisible-p (point)))
      (should (invisible-p (obs-callout-find "updated"))))))

(ert-deftest obs-callout-link-key-precedence ()
  (obs-callout-reader "> [!tip]+ Title [[Note|Alias]]\n> body\n"
    (obs-callout-find "Title")
    (obs-callout-key "RET")
    (obs-callout-find "Alias")
    (should (eq (key-binding (kbd "RET")) 'alita-obsidian-follow-link))
    (should (eq (key-binding [return]) 'alita-obsidian-follow-link))
    (should (invisible-p (save-excursion (obs-callout-find "body"))))
    (obs-callout-key "TAB")
    (should-not (invisible-p (obs-callout-find "body")))))
