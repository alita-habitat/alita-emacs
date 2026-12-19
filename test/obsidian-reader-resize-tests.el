;;; obsidian-reader-resize-tests.el --- Shrinking centered columns -*- lexical-binding: t; -*-
(require 'ert)
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian)

(ert-deftest obs-reader-default-split-and-shrink ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((minimum (window-min-size nil t nil t)))
        (alita-obsidian-mode)
        (setq-local alita-obsidian-layout-width-function (lambda (_) 30))
        (alita-obsidian-layout-update)
        (should (= 30 (window-body-width)))
        (let ((other (split-window-right)))
          (alita-obsidian-layout-update)
          ;; One terminal column belongs to the separator on the left.
          (should (= 29 (window-body-width)))
          (should (= 30 (window-body-width other)))
          (delete-window other))
        (alita-obsidian-layout-update)
        (should (= minimum (window-min-size nil t nil t)))))))

(ert-deftest obs-reader-release-minimum-on-buffer-change ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (alita-obsidian-mode)
      (let ((reader (current-buffer)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (with-current-buffer reader
            (run-hook-with-args 'window-buffer-change-functions (selected-window)))
          (should-not (window-parameter nil 'min-margins)))))))

(ert-deftest obs-reader-respect-explicit-minimum ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((original (window-parameter nil 'min-margins)))
        (unwind-protect
            (progn
              (set-window-parameter nil 'min-margins '(1 . 2))
              (alita-obsidian-mode)
              (should (equal '(1 . 2) (window-parameter nil 'min-margins)))
              (fundamental-mode)
              (should (equal '(1 . 2) (window-parameter nil 'min-margins))))
          (set-window-parameter nil 'min-margins original))))))

(ert-deftest obs-reader-image-paragraph-gap ()
  (with-temp-buffer
    (insert "img\nnext\n")
    (alita-obsidian-render-style-block 1 5 "paragraph")
    (let ((slot (alita-obsidian-render-embed-slot 1 4)))
      (cl-letf (((symbol-function 'create-image) (lambda (&rest _) '(image :type png)))
                ((symbol-function 'alita-obsidian-render-embed-line-height) (lambda () 20))
                ((symbol-function 'image-size) (lambda (&rest _) '(42 . 45))))
        (dolist (width '(42 32))
          (alita-obsidian-render-embed-body slot nil "/tmp/image.png" width)
          (let ((end (overlay-end slot)))
            (should (= 1.1 (get-text-property end 'line-spacing)))
            ;; The last slice must end on its own metric-free newline.
            (should-not (invisible-p (1- end)))
            (should (eq t (get-text-property (1- end) 'line-height)))
            (should (equal '(1 1.1) (get-text-property end 'line-height)))
            (should (eq t (get-text-property (- end 3) 'line-height)))))))))

(provide 'obsidian-reader-resize-tests)
;;; obsidian-reader-resize-tests.el ends here
