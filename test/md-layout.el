;;; md-layout.el --- Project naming and Markdown architecture checks -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'subr-x)

(defconst md-layout-layers
  '((entry edit shared obsidian)
    (edit shared) (shared)
    (obsidian shared mode)
    (mode shared navigation render document service)
    (navigation shared document service)
    (render shared document)
    (document shared)
    (service shared document process)
    (process shared)))

(defun md-layout-layer (name)
  "Map a feature or public symbol NAME to its layer."
  (cond
   ((equal name "alita-md-edit") 'entry)
   ((equal name "alita-md-vault-root") 'shared)
   ((string-match "\\`alita-\\(?:lang-md-\\)?obsidian-\\([^-]+\\)" name)
    (let ((part (intern (match-string 1 name))))
      (if (assq part (nthcdr 4 md-layout-layers)) part 'obsidian)))
   ((string-prefix-p "alita-lang-md-edit" name) 'edit)
   ((string-prefix-p "alita-lang-md-shared" name) 'shared)
   ((equal name "alita-lang-md-obsidian") 'obsidian)
   ((string-prefix-p "alita-lang-md" name) 'entry)))

(defun md-layout-walk (form visit)
  (while (consp form)
    (md-layout-walk (car form) visit)
    (setq form (cdr form)))
  (when form (funcall visit form)))

(defun md-layout-forms (file)
  "Read top-level forms in FILE without loading it."
  (with-temp-buffer
    (insert-file-contents file)
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (goto-char (point-min))
    (when (looking-at "#!") (forward-line))
    (cl-loop while (progn (forward-comment (point-max)) (not (eobp)))
             collect (read (current-buffer)))))

(defun md-layout-project-name-p (path forms)
  "Check PATH and its top-level feature declarations in FORMS."
  (let* ((case-fold-search nil)
         (base (file-name-base path))
         (dir (file-name-directory path))
         (prefix (when dir (concat "alita-" (subst-char-in-string
                                             ?/ ?- (directory-file-name dir)))))
         (provides (cl-loop for form in forms
                            when (memq (car-safe form) '(provide provide-theme))
                            collect (list (car form) (cadr form))))
         (matches (equal provides `((provide ',(intern base))))))
    (and (string-match-p "\\`[a-z0-9]+\\(?:-[a-z0-9]+\\)*\\'" base)
         (cond
          ((member path '("init.el" "early-init.el")) (null provides))
          ((equal path "themes/matrix/matrix-theme.el")
           (equal provides '((provide-theme 'matrix))))
          ((equal path "ui/file-tree/file-tree.el") matches)
          ;; Test suites and command-line scripts can be loaded directly.
          ((string-match-p "\\`\\(?:test\\|tools\\)/" path) (or (null provides) matches))
          (t (and prefix matches
                  (or (equal base prefix) (string-prefix-p (concat prefix "-") base))))))))

(defun md-layout-project-errors (root)
  "Check project Lisp files under ROOT, excluding local and generated files."
  (let (errors)
    (dolist (file (directory-files-recursively
                   root "\\.el\\'" nil
                   (lambda (dir)
                     (not (member (file-relative-name dir root)
                                  '(".git" "user-lisp" "eln-cache"))))))
      (let ((path (file-relative-name file root)))
        (unless (or (equal path "package-sources.el")
                    (md-layout-project-name-p path (md-layout-forms file)))
          (push (list 'name path) errors))))
    errors))

(defun md-layout-struct-symbols (form)
  "Collect the type and generated definitions without evaluating FORM."
  (let ((symbols (list (if (consp (cadr form)) (caadr form) (cadr form)))))
    ;; Let cl-defstruct resolve optional constructors and slot prefixes.
    ;; Only descend through definition containers, never into function bodies.
    (cl-labels ((index (definition)
                  (pcase (car-safe definition)
                    ((or 'progn 'eval-and-compile) (mapc #'index (cdr definition)))
                    ((or 'define-inline 'defun 'cl-defun 'cl-defsubst 'defvar)
                     (push (cadr definition) symbols))
                    ('defalias (push (cadadr definition) symbols)))))
      (index (macroexpand-1 form)))
    (nreverse symbols)))

(defun md-layout-errors (root)
  "Return naming, dependency and cycle violations under ROOT."
  (let ((owners (make-hash-table :test 'eq))
        (edges (make-hash-table :test 'eq))
        (done nil) files errors)
    ;; Index declarations before looking for references, including callbacks.
    (dolist (file (directory-files-recursively root "\\.el\\'"))
      (let* ((path (file-relative-name file root))
             (dir (file-name-directory path))
             (prefix (if dir
                         (concat "alita-lang-md-"
                                 (replace-regexp-in-string "/" "-" (directory-file-name dir)))
                       "alita-lang-md"))
             (base (file-name-base file))
             (feature (intern base))
             (layer (md-layout-layer base))
             (forms (md-layout-forms file)) provides)
        (unless (and (member (car (split-string path "/"))
                             '("alita-lang-md.el" "edit" "obsidian" "shared"))
                     (if dir (or (equal base prefix) (string-prefix-p (concat prefix "-") base))
                       (equal base prefix))
                     (or (equal base "alita-lang-md") (not (eq layer 'entry)))
                     (or (not (eq layer 'obsidian)) (equal base "alita-lang-md-obsidian")))
          (push (list 'name path) errors))
        (dolist (form forms)
          (pcase (car-safe form)
            ('provide (push (cadr form) provides))
            ((or 'defun 'defmacro 'defsubst 'cl-defun 'defvar 'defvar-local
                 'defconst 'defcustom 'defface 'define-derived-mode 'define-minor-mode
                 'cl-defstruct)
             (let* ((decls (if (eq (car form) 'cl-defstruct)
                               (md-layout-struct-symbols form)
                             (list (cadr form))))
                    (sym (car decls)))
               (dolist (decl decls) (puthash decl feature owners))
               (when (and (assq layer (nthcdr 3 md-layout-layers))
                          (not (string-prefix-p "alita-obsidian-" (symbol-name sym))))
                 (push (list 'name path sym) errors))))))
        (unless (equal provides (list (list 'quote feature)))
          (push (list 'name path provides) errors))
        (puthash feature feature owners)
        (push (list feature layer forms) files)))
    (pcase-dolist (`(,feature ,layer ,forms) files)
      (md-layout-walk
       forms
       (lambda (sym)
         (when (symbolp sym)
           (let* ((name (symbol-name sym))
                  (owner (gethash sym owners))
                  (target (md-layout-layer (symbol-name (or owner sym)))))
             ;; Switching back to the router is a callback, not a load edge.
             (when (and owner (not (eq owner feature)) (not (eq sym 'alita-md-edit)))
               (cl-pushnew owner (gethash feature edges)))
             (when (and (memq layer '(shared obsidian mode navigation render document service))
                        (or (string-prefix-p "process-" name)
                            (string-prefix-p "set-process-" name)
                            (memq sym '(make-process make-pipe-process make-network-process
                                        start-process start-file-process call-process call-process-region
                                        start-process-shell-command start-file-process-shell-command
                                        shell-command shell-command-to-string async-shell-command
                                        delete-process accept-process-output interrupt-process
                                        signal-process get-process))))
               (push (list 'layer feature sym) errors))
             (when (and (eq layer 'shared)
                        (string-match-p "\\`\\(.*-mode\\'\\|markdown-\\|eglot\\|flymake\\)" name))
               (push (list 'layer feature sym) errors))
             (when (and target (not (eq layer target)))
               (when (string-match-p "--" name)
                 (push (list 'private feature sym) errors))
               (unless (or (memq target (cdr (assq layer md-layout-layers)))
                           (and (eq sym 'alita-md-edit)
                                (memq layer '(obsidian mode navigation))))
                 (push (list 'layer feature sym) errors))))))))
    (cl-labels ((visit (node stack)
                  (cond ((memq node stack) (push (list 'cycle node stack) errors))
                        ((not (memq node done))
                         (dolist (next (gethash node edges))
                           (visit next (cons node stack)))
                         (push node done)))))
      (dolist (file files) (visit (car file) nil)))
    (delete-dups errors)))

(provide 'md-layout)
