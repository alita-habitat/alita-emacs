;;; obsidian.el --- Standalone offline note reader -*- lexical-binding: t; -*-

;; emacs -Q -l tools/obsidian.el [--] [NOTE ...]
;; Put Emacs options before -l.  All remaining arguments are local notes.
;; ALITA_OBSIDIAN_PARSER overrides ../bin/obsidian-parser.

(let* ((root (expand-file-name "../" (file-name-directory load-file-name)))
       (parser (getenv "ALITA_OBSIDIAN_PARSER"))
       (notes (if (equal (car command-line-args-left) "--")
                  (cdr command-line-args-left)
                command-line-args-left)))
  (setq command-line-args-left nil
        inhibit-startup-screen t)
  (setenv "ALITA_OBSIDIAN_PARSER"
          (if (and parser (not (equal parser "")))
              (expand-file-name parser)
            (expand-file-name "../bin/obsidian-parser" root)))

  ;; Expose only these installed packages.  The router autoloads Markdown
  ;; when the user explicitly switches to source.
  (dolist (package '("markdown-mode" "modus-themes" "ef-themes"))
    (dolist (base '("~/.emacs.d/elpa/" "~/.emacs.cache/elpa/"))
      (dolist (dir (file-expand-wildcards (concat base package "-[0-9]*") t))
        (add-to-list 'load-path dir))))
  (when (locate-library "ef-dark-theme")
    (condition-case err
        (progn (require 'ef-themes) (modus-themes-load-theme 'ef-dark))
      (error (message "Using default theme (%s)" (error-message-string err)))))
  (when (display-graphic-p)
    (when (find-font (font-spec :family "JetBrainsMono Nerd Font"))
      (set-face-attribute 'default nil :family "JetBrainsMono Nerd Font"))
    (when (find-font (font-spec :family "NeoXiHei Code"))
      (dolist (script '(han cjk-misc))
        (set-fontset-font t script (font-spec :family "NeoXiHei Code")))))

  (add-to-list 'load-path (expand-file-name "lang/md" root))
  (require 'alita-lang-md)
  ;; Resolve every relative name before opening a reader changes directories.
  (dolist (file (if notes (mapcar #'expand-file-name notes)
                  (list (expand-file-name "../vault/Gemini/Habitat/Emacs/Emacs.md" root))))
    (unless (and (not (file-remote-p file)) (file-readable-p file) (file-regular-p file))
      (user-error "Cannot read local note %s" file))
    (alita-obsidian-open file)))
