;;; alita-core-performance.el --- Performance Monitor -*- lexical-binding: t; -*-

(defun performance-monitor--visit (fn &rest args)
  "Keep slow visit timings in Messages without logging file names."
  (let ((start (float-time)) (gc gc-elapsed) (count gcs-done))
    (unwind-protect (apply fn args)
      (let ((elapsed (- (float-time) start)))
        (when (> elapsed 0.25)
          (let ((inhibit-message t))
            (message "[File] File visit %.0f ms, GC %d / %.0f ms"
                     (* 1000 elapsed) (- gcs-done count) (* 1000 (- gc-elapsed gc)))))))))

(define-minor-mode performance-monitor-mode
  "Record slow file visits and GC times in Messages."
  :global t :group 'files
  (if performance-monitor-mode
      (advice-add 'find-file-noselect :around #'performance-monitor--visit)
    (advice-remove 'find-file-noselect #'performance-monitor--visit)))

(provide 'alita-core-performance)
