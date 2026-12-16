;;; alita-core-compile.el --- Rebuild the Alita cache -*- lexical-binding: t; -*-

;;; Commentary:

;; `config-rebuild-cache' starts the cache worker in its own batch Emacs:
;; no window, no focus change and no work in the editing session.  The
;; worker owns the build lock, so several Emacsen cannot rebuild one cache
;; at the same time.  `config-compile-cache' is kept as the old name.

;;; Code:

(defconst config-compile--directory (file-name-directory load-file-name))

(defconst config-compile--lock-file
  (expand-file-name "rebuild-cache.lock" emacs-cache-directory))

(defconst config-compile--buffer-name "*Compile Cache*")

(defvar config-compile--process nil
  "Worker process started by this Emacs session.")

(defun config-compile--lock-pid ()
  "Return the process id recorded in the build lock, or nil."
  (when-let* ((target (file-symlink-p config-compile--lock-file)))
    (let ((pid (string-to-number target)))
      (and (> pid 0) pid))))

(defun config-compile--build-running-p ()
  "Return non-nil when a live worker owns the build lock."
  (let ((pid (config-compile--lock-pid)))
    (and pid
         (/= pid (emacs-pid))
         (condition-case nil (process-attributes pid) (error nil))
         t)))

(defun config-compile--summary (buffer)
  "Return the worker's last `Cache:' summary line from BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (when (re-search-backward "^Cache: .*$" nil t)
        (match-string-no-properties 0)))))

(defun config-compile--start (buffer)
  "Start the worker writing to BUFFER and return its process."
  (let ((process-environment (copy-sequence process-environment))
        (default-directory config-compile--directory)
        (emacs (expand-file-name invocation-name invocation-directory))
        (worker (expand-file-name "alita-core-compile-worker.el"
                                  config-compile--directory)))
    ;; The worker uses the standard cache layout from `emacs-cache-directory'.
    (setenv "CONFIG_COMPILE_ROOT" user-emacs-directory)
    (make-process
     :name "config-rebuild-cache" :buffer buffer :connection-type 'pipe
     ;; The worker never needs to be confirmed before Emacs exits.
     :noquery t
     :command (list emacs "-Q" "--batch" "-l" worker
                    "-f" "config-compile--worker")
     :sentinel
     (lambda (process _event)
       (when (memq (process-status process) '(exit signal))
         (let* ((ok (and (eq (process-status process) 'exit)
                         (zerop (process-exit-status process))))
                (summary (config-compile--summary (process-buffer process))))
           (when (eq process config-compile--process)
             (setq config-compile--process nil))
           (message "%s%s"
                    (if ok "Cache rebuild complete" "Cache rebuild failed")
                    (if summary (concat " — " summary)
                      " — see *Compile Cache*"))))))))

;;;###autoload
(defun config-rebuild-cache ()
  "Rebuild the Alita caches in the background.
Quickstart, local byte code and autoloads, native code (ELN), and the
advised `run-hooks' trampoline are refreshed incrementally.  Valid entries
are skipped.  A fresh Emacs startup selects the rebuilt local indexes."
  (interactive)
  (cond
   ((process-live-p config-compile--process)
    (message "Cache rebuild already running — see *Compile Cache*"))
   ((config-compile--build-running-p)
    (message "Cache rebuild already running in another Emacs"))
   (t
    (let ((log (get-buffer-create config-compile--buffer-name)))
      (with-current-buffer log
        (let ((inhibit-read-only t))
          (erase-buffer)))
      (setq config-compile--process (config-compile--start log))
      (message "Rebuilding caches in the background — see *Compile Cache*")))))

;;;###autoload
(defalias 'config-compile-cache #'config-rebuild-cache)
(defalias 'alita-rebuild-cache #'config-rebuild-cache)
(defalias 'alita-compile-cache #'config-rebuild-cache)

(provide 'alita-core-compile)
