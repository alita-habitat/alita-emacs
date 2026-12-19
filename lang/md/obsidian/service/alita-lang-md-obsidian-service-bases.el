;;; alita-lang-md-obsidian-service-bases.el --- Official Bases CLI -*- lexical-binding: t; -*-

(require 'alita-lang-md-obsidian-process)
(require 'alita-lang-md-obsidian-document)
(require 'cl-lib)
(require 'seq)
(require 'json)
(require 'subr-x)
(declare-function alita-md-vault-root "alita-lang-md" (file))
(require 'alita-lang-md-shared-link)

(defvar alita-obsidian-bases-program "obsidian"
  "Executable for official Obsidian CLI queries.")

(defun alita-obsidian-bases--program ()
  "Resolve the default CLI for GUI sessions with a minimal search path."
  (if (equal alita-obsidian-bases-program "obsidian")
      (or (executable-find "obsidian")
          (executable-find "/usr/local/bin/obsidian")
          (executable-find (expand-file-name "~/.local/bin/obsidian"))
          alita-obsidian-bases-program)
    alita-obsidian-bases-program))

(defun alita-obsidian-bases-command (target source)
  "Build an argument list for TARGET inside SOURCE's vault."
  (let* ((root (or (alita-md-vault-root source) (error "No vault for %s" source)))
         (parts (string-split target "#"))
         (file (alita-md-resolve-resource (car parts) source root '("base")))
         (view (or (plist-get (alita-obsidian-document-base-layout target) :view)
                   (string-join (cdr parts) "#"))))
    (unless (and file (file-name-absolute-p file)
                 (string-suffix-p ".base" file t)
                 (file-regular-p file) (file-in-directory-p file root))
      (error "Missing or external Base: %s" (car parts)))
    (append (list (alita-obsidian-bases--program)
                  (concat "vault=" (file-name-nondirectory (directory-file-name root)))
                  "base:query" (concat "path=" (file-relative-name file root))
                  "format=json")
            (unless (string-empty-p view) (list (concat "view=" view))))))

(defun alita-obsidian-bases--result (status)
  "Return (ROWS ERROR) for CLI output and exit STATUS."
  (goto-char (point-min))
  (skip-chars-forward " \t\r\n")
  ;; CLI errors can arrive on stdout with a successful exit code.
  (if (and (zerop status) (eq (char-after) ?\[))
      (let ((rows (json-parse-buffer :object-type 'alist :array-type 'list)))
        (skip-chars-forward " \t\r\n")
        (unless (and (eobp) (seq-every-p (lambda (row)
                                           (and (consp row) (seq-every-p #'consp row)))
                                         rows))
          (error "Invalid base:query response"))
        (list rows nil))
    (list nil (format "base:query (%s) %s" status
                      (string-trim (buffer-substring-no-properties
                                    (point) (min (point-max) (+ (point) 300))))))))

(defun alita-obsidian-bases-query (target source callback)
  "Query TARGET from SOURCE.  Call CALLBACK with rows and error.
Return a cancellation function, or nil on startup failure."
  (condition-case err
      (alita-obsidian-process-run
       "base:query" (alita-obsidian-bases-command target source)
       #'alita-obsidian-bases--result callback)
    (error (funcall callback nil (error-message-string err)) nil)))

(provide 'alita-lang-md-obsidian-service-bases)
;;; alita-lang-md-obsidian-service-bases.el ends here
