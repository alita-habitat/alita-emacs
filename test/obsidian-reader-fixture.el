;;; obsidian-reader-fixture.el --- Exercise reader cleanup -*- lexical-binding: t; -*-

(defmacro alita-test-with-reader (&rest body)
  "Run BODY in a new buffer whose cleanup hooks run even if BODY fails."
  (declare (indent 0) (debug t))
  ;; with-temp-buffer suppresses kill-buffer-hook and leaks repeating timers.
  (let ((reader (make-symbol "reader")))
    `(let ((,reader (generate-new-buffer " *test reader*")))
       (unwind-protect (with-current-buffer ,reader ,@body)
         (when (buffer-live-p ,reader) (kill-buffer ,reader))))))

(provide 'obsidian-reader-fixture)
;;; obsidian-reader-fixture.el ends here
