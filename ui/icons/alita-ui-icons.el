;;; alita-ui-icons.el --- Icons Config -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)

(defvar nerd-icons-font-family)
(declare-function nerd-icons-icon-for-file "nerd-icons" (file &rest arg-overrides))
(declare-function nerd-icons-mdicon "nerd-icons" (icon-name &rest args))

(defface ui-icon '((t :inherit font-lock-function-name-face))
  "File and folder icon color." :group 'faces)

(defconst ui-icon-nerd-families
  '("JetBrainsMono Nerd Font"
    "Symbols Nerd Font Mono" "Symbols Nerd Font"
    "JetBrainsMono Nerd Font Mono")
  "Nerd Font families used for icons, preferring the body font family.")

(defvar ui-icon-nerd-family 'unchecked
  "Installed Nerd Font family, or nil when none is available.")

(defvar ui-icon-nerd-font nil
  "Opened Nerd Font used to verify that an icon glyph exists.")

(defvar ui-icon-cache (make-hash-table :test 'equal))
(defconst ui-icon-cache-limit 4096)
(defconst ui-icon-height 1.15
  "Nerd Font icon height, calibrated to the file tree settings glyph.")
(defconst ui-icon-v-adjust 0.0
  "Baseline adjustment shared by every icon.")

(defun ui-icon--nerd-font ()
  "Return the Nerd Font family, detecting it once per session.
Return nil on a non-graphical frame or when no Nerd Font is installed."
  (when (eq ui-icon-nerd-family 'unchecked)
    (setq ui-icon-nerd-family
          (and (display-graphic-p)
               (require 'nerd-icons nil t)
               (seq-find (lambda (family)
                           (when-let* ((entity (find-font (font-spec :family family))))
                             (unless ui-icon-nerd-font
                               (setq ui-icon-nerd-font (ignore-errors (open-font entity))))
                             family))
                         ui-icon-nerd-families)))
    (when ui-icon-nerd-family
      (setq nerd-icons-font-family ui-icon-nerd-family)))
  ui-icon-nerd-family)

(defun ui-icon--nerd (kind name)
  "Return a Nerd Icons glyph for KIND and NAME, or nil when unavailable."
  (when (ui-icon--nerd-font)
    (condition-case nil
        (let ((icon (if (eq kind 'folder)
                        (nerd-icons-mdicon "nf-md-folder"
                                           :face 'ui-icon :height ui-icon-height
                                           :v-adjust ui-icon-v-adjust)
                      (nerd-icons-icon-for-file
                       (or name (if (stringp kind) (concat "file." kind) "file"))
                       :face 'ui-icon :height ui-icon-height
                       :v-adjust ui-icon-v-adjust))))
          (when (or (null ui-icon-nerd-font)
                    (font-has-char-p ui-icon-nerd-font (aref icon 0)))
            icon))
      (error nil))))

(defun ui-icon (kind &optional name)
  "Return the cached icon for KIND, an extension or `folder', and NAME.
Return nil when no Nerd Font icon is available."
  (let* ((folder (eq kind 'folder))
         (key (if folder 'folder
                (cons 'file (downcase (or name (if (stringp kind) kind ""))))))
         (icon (gethash key ui-icon-cache 'ui-icon--missing)))
    (if (not (eq icon 'ui-icon--missing))
        icon
      (setq icon (ui-icon--nerd kind name))
      (when (>= (hash-table-count ui-icon-cache) ui-icon-cache-limit)
        (clrhash ui-icon-cache))
      (puthash key icon ui-icon-cache)
      icon)))

(define-minor-mode ui-icons-mode
  "Show file icons in the dashboard and sidebar."
  :global t :group 'faces
  (run-hooks 'ui-icons-refresh-hook))

(defun ui-file-label (name &optional folder)
  (let ((icon (and ui-icons-mode
                   (ui-icon (if folder 'folder (file-name-extension name))
                            (substring-no-properties name)))))
    (if icon (concat icon " " name) name)))

(defun ui-icons-refresh (&rest _)
  (clrhash ui-icon-cache)
  (run-hooks 'ui-icons-refresh-hook))
(add-hook 'enable-theme-functions #'ui-icons-refresh)
(add-hook 'disable-theme-functions #'ui-icons-refresh)

(provide 'alita-ui-icons)
