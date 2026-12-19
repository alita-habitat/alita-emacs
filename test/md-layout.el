;;; md-layout.el --- Static checks for lang/md -*- lexical-binding: t; -*-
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
             forms provides)
        (unless (and (member (car (split-string path "/"))
                             '("alita-lang-md.el" "edit" "obsidian" "shared"))
                     (if dir (or (equal base prefix) (string-prefix-p (concat prefix "-") base))
                       (equal base prefix))
                     (or (equal base "alita-lang-md") (not (eq layer 'entry)))
                     (or (not (eq layer 'obsidian)) (equal base "alita-lang-md-obsidian")))
          (push (list 'name path) errors))
        (with-temp-buffer
          (insert-file-contents file)
          (emacs-lisp-mode)
          (goto-char (point-min))
          (while (progn (forward-comment (point-max)) (not (eobp)))
            (let ((form (read (current-buffer))))
              (push form forms)
              (pcase (car-safe form)
                ('provide (push (cadr form) provides))
                ((or 'defun 'defmacro 'defsubst 'cl-defun 'defvar 'defvar-local
                     'defconst 'defcustom 'defface 'define-derived-mode 'define-minor-mode)
                 (let ((sym (cadr form)))
                   (puthash sym feature owners)
                   (when (and (assq layer (nthcdr 3 md-layout-layers))
                              (not (string-prefix-p "alita-obsidian-" (symbol-name sym))))
                     (push (list 'name path sym) errors))))))))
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
