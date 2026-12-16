;;; alita-languages-markdown-lsp.el --- Markdown Oxide LSP -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)
(require 'flymake)

(defun markdown-oxide--link-target (beg end)
  "Return the target of a wiki or Markdown link overlapping BEG..END."
  (save-excursion
    (goto-char (max (point-min) (- beg 200)))
    (let ((limit (min (point-max) (+ end 200)))
          found)
      (while (re-search-forward
              "\\(?:\\[\\[\\([^]]+\\)\\]\\]\\)\\|\\(?:\\[[^]]*\\](\\([^)]+\\))\\)"
              limit t)
        (when (and (<= (match-beginning 0) end)
                   (<= beg (match-end 0)))
          (setq found (or (match-string 1) (match-string 2)))))
      found)))

(defun markdown-oxide--non-md-target-p (target)
  "Return non-nil when TARGET points to a non-Markdown file."
  (let* ((target (car (split-string target "[|#]")))
         (extension (file-name-extension target)))
    (and extension
         (not (member (downcase extension) '("md" "markdown"))))))

(defun markdown-oxide--non-md-diagnostic-p (diag)
  "Return non-nil for an unresolved non-Markdown reference DIAG."
  (and (string-match-p "markdown[-_]oxide"
                       (or (flymake-diagnostic-origin diag) ""))
       (string-match-p "Unresolved Reference"
                       (or (flymake-diagnostic-message diag) ""))
       (when-let* ((target (markdown-oxide--link-target
                            (flymake-diagnostic-beg diag)
                            (flymake-diagnostic-end diag))))
         (markdown-oxide--non-md-target-p target))))

(defun markdown-oxide--non-md-link-at-point-p ()
  "Return non-nil when point is on a non-Markdown link."
  (when-let* ((target (cond
                       ((markdown-wiki-link-p)
                        (markdown-wiki-link-link))
                       ((markdown-link-p)
                        (nth 3 (markdown-link-at-pos (point)))))))
    (markdown-oxide--non-md-target-p target)))

(defun markdown-oxide--suppress-non-md-code-action-suggestion (orig &rest args)
  "Skip Eglot's code-action hint for non-Markdown links at point."
  (if (and (derived-mode-p 'markdown-mode)
           (markdown-oxide--non-md-link-at-point-p))
      (progn
        (when (and (boundp 'eglot--suggestion-overlay)
                   (overlayp eglot--suggestion-overlay))
          (delete-overlay eglot--suggestion-overlay))
        nil)
    (apply orig args)))

(defun markdown-oxide--filter-diagnostics (orig diags mode)
  "Drop non-Markdown unresolved diagnostics before reporting to Flymake."
  (funcall orig
           (if (derived-mode-p 'markdown-mode)
               (seq-remove #'markdown-oxide--non-md-diagnostic-p diags)
             diags)
           mode))

(with-eval-after-load 'eglot
  (setf (alist-get 'markdown-mode eglot-server-programs)
        '("markdown-oxide"))
  (unless (advice-member-p #'markdown-oxide--filter-diagnostics
                           'eglot--flymake-report-2)
    (advice-add 'eglot--flymake-report-2
                :around #'markdown-oxide--filter-diagnostics))
  (unless (advice-member-p #'markdown-oxide--suppress-non-md-code-action-suggestion
                           'eglot-code-action-suggestion)
    (advice-add 'eglot-code-action-suggestion
                :around #'markdown-oxide--suppress-non-md-code-action-suggestion)))

(defun markdown-oxide--load-eglot ()
  "Skip the expensive U+2B4D probe in Eglot’s indicator choices on macOS."
  ;; Eglot probes even unused alternatives while building its Customize menu.
  ;; Omit this one optional choice only while loading.  Normal rendering and
  ;; the user's selected indicator are unaffected.
  (when (and (eq system-type 'darwin) (display-graphic-p)
             (not (featurep 'eglot)))
    (let ((displayable (symbol-function 'char-displayable-p)))
      (cl-letf (((symbol-function 'char-displayable-p)
                 (lambda (char)
                   (and (/= char ?⭍) (funcall displayable char)))))
        (require 'eglot)))))

(defun markdown-lsp-oxide-maybe-start ()
  "Start Markdown Oxide for Markdown buffers inside a project."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (project-current nil (file-name-directory buffer-file-name))
             (executable-find "markdown-oxide"))
    (markdown-oxide--load-eglot)
    (eglot-ensure)))

(add-hook 'markdown-mode-hook #'markdown-lsp-oxide-maybe-start)

(provide 'alita-languages-markdown-lsp)
