;;; alita-lang-md-obsidian-service.el --- Parser protocol -*- lexical-binding: t; -*-
(require 'alita-lang-md-obsidian-process)
(require 'alita-lang-md-shared-link)
(require 'alita-lang-md-shared-vault)

(defun alita-obsidian-service-start ()
  "Warm the shared parser without blocking unrelated Markdown visits."
  (condition-case err (alita-obsidian-process-start)
    (error (message "Obsidian: %s" (error-message-string err)) nil)))

(defun alita-obsidian-service-cancel-parses ()
  "Release outstanding parser callbacks and timers for this reader."
  (alita-obsidian-process-cancel-buffer))

(defvar alita-obsidian-parse-revisions nil
  "Reader-only (REVISION . PREVIOUS) for a single streaming request.")

(defun alita-obsidian-parse (file text-or-nil callback)
  "Stream FILE or TEXT-OR-NIL to CALLBACK as (nodes done error)."
  ;; Clear the binding before dispatch, including synchronous callbacks
  ;; that may start independent parses for embedded notes.
  (let ((revision (car alita-obsidian-parse-revisions))
        (previous (cdr alita-obsidian-parse-revisions))
        (alita-obsidian-parse-revisions nil))
    (alita-obsidian-process-request
     `((path . ,(expand-file-name file)) (stream . t) (chunkLists . t)
       ,@(when revision `((revision . ,revision)))
       ,@(when previous `((previous . ,previous)))
       ,@(when text-or-nil `((text . ,text-or-nil))))
     (lambda (reply failure)
       (let ((reason (or failure (alist-get 'error reply))))
         (funcall callback (alist-get 'nodes reply)
                  (or (and reason t) (alist-get 'done reply)) reason))))))

(defconst alita-obsidian-service--link-regexp
  (rx (or (seq "[[" (group (+ (not (any "]|")))) (any "]|"))
          (seq "](" (* blank) (or (seq "<" (group (+ (not (any ">")))) ">")
                                  (group (+ (not (any blank ")")))))))))

(defun alita-obsidian-service--references (event root target)
  "Turn a ripgrep match EVENT into reader locations under ROOT for TARGET."
  (when (equal (alist-get 'type event) "match")
    (let* ((data (alist-get 'data event))
           (path (alist-get 'text (alist-get 'path data)))
           (line (alist-get 'text (alist-get 'lines data)))
           (source (and path (expand-file-name path root)))
           (start 0))
      (when (and line (not (equal source target))
                 (alita-md-resource-file source root '("md")))
        (catch 'found
          (while (string-match alita-obsidian-service--link-regexp line start)
            (setq start (match-end 0))
            (let* ((id (or (match-string 1 line) (match-string 2 line)
                           (match-string 3 line)))
                   (name (file-name-nondirectory (car (alita-md-link-parts id)))))
              (when (and (equal (file-name-base target)
                                (if (string-suffix-p ".md" name t)
                                    (file-name-base name)
                                  name))
                         (equal target (alita-md-resolve-resource id source root '("md"))))
                (throw 'found
                       (list
                        source (alist-get 'line_number data) (string-trim line)))))))))))

(defun alita-obsidian-service-backlinks (target done &optional sync)
  "Call DONE with saved Vault references to TARGET and any error.
Return a cancellation function for asynchronous callers."
  (let* ((root (or (alita-md-vault-root target) (user-error "No Vault here")))
         (default-directory (file-name-as-directory root))
         (rg (or (executable-find "rg") (user-error "Backlinks require ripgrep")))
         refs)
    (unless (alita-md-resource-file target root '("md"))
      (user-error "Not a Vault note: %s" target))
    (alita-obsidian-process-run
     "obsidian-backlinks"
     (list rg "--json" "--no-config" "--no-ignore" "--no-follow" "-g" "*.md"
           "-g" "!README.md" "-F" "-e" (file-name-base target) "-e" "%" ".")
     (lambda (status)
       (if (memq status '(0 1)) (list (nreverse refs) nil)
         (list nil (format "ripgrep exited %s" status))))
     done
     (lambda (event)
       (when-let* ((ref (alita-obsidian-service--references event root target)))
         (push ref refs)))
     sync)))

(provide 'alita-lang-md-obsidian-service)
