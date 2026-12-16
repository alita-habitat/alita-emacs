;;; alita-ui-font.el --- Latin and CJK font selection -*- lexical-binding: t; -*-

;;; Commentary:

;; Use JetBrainsMono Nerd Font for Latin text while keeping Han characters and
;; CJK punctuation on NeoXiHei Code.  Emacs selects script-specific glyphs
;; through the default fontset; the default face remains the Latin baseline.

;;; Code:

(defconst font-config-latin-family "JetBrainsMono Nerd Font"
  "Latin monospace family used by editable Emacs buffers.")

(defconst font-config-cjk-family "NeoXiHei Code"
  "CJK family used for Han glyphs and CJK punctuation.")

(defun font-config-apply ()
  "Apply the Latin face family and the CJK fontset mappings."
  (dolist (face '(default fixed-pitch fixed-pitch-serif))
    (set-face-attribute face nil :family font-config-latin-family))
  (when (fboundp 'set-fontset-font)
    ;; Avoid a full font fallback search for Eglot’s action indicator.
    (when (and (eq system-type 'darwin) (display-graphic-p))
      (set-fontset-font t ?↯ "Apple Symbols"))
    (dolist (script '(han cjk-misc))
      (set-fontset-font
       t script (font-spec :family font-config-cjk-family)))))

(font-config-apply)

(add-hook 'emacs-startup-hook #'font-config-apply)

(when (boundp 'enable-theme-functions)
  (add-hook 'enable-theme-functions
            (lambda (&rest _arguments)
              (font-config-apply))))

(provide 'alita-ui-font)

;;; alita-ui-font.el ends here
