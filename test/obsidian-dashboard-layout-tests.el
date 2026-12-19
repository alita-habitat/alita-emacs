;;; obsidian-dashboard-layout-tests.el --- Dashboard columns -*- lexical-binding: t; -*-
(require 'ert)
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian)

(ert-deftest obs-dashboard-layout-vault-paths ()
  (cl-letf (((symbol-function 'alita-md-vault-root) (lambda (_) "/vault/"))
            ((symbol-function 'alita-obsidian-refresh) #'ignore))
    (save-window-excursion
      (let (readers)
        (unwind-protect
            (dolist (case '(("Clip.md" 700)
                            ("Gemini/Habitat/Emacs/Emacs.md" 1280)
                            ("Gemini/Habitat/Habitat.md" 1320)
                            ("Archive/Gemini/Habitat/Habitat.md" 700)
                            ("Emacs.md" 700)
                            ("Clip.md" 700)))
              (push (alita-obsidian-mode-open (concat "/vault/" (car case))) readers)
              (let ((width alita-obsidian-layout-width-function)
                    (pixels (cadr case)))
                (cl-letf (((symbol-function 'display-graphic-p) #'always))
                  (should (= pixels (funcall width (selected-window)))))
                (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
                  (should (= (/ pixels 7) (funcall width (selected-window)))))))
          (mapc #'kill-buffer (delete-dups readers)))))))

;;; obsidian-dashboard-layout-tests.el ends here
