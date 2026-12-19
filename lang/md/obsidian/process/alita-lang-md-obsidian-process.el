;;; alita-lang-md-obsidian-process.el --- Persistent JSON lines transport -*- lexical-binding: t; -*-
(require 'json)
(require 'cl-lib)
(require 'subr-x)

(defvar alita-obsidian-process--worker nil)
(defvar alita-obsidian-process--serial 0)
(defvar alita-obsidian-process--pending (make-hash-table :test #'eql))

(cl-defstruct alita-obsidian-process--request owner callback timer)

(defun alita-obsidian-process-cancel-buffer ()
  "Forget pending parses submitted by the current buffer without notifying callers."
  (maphash (lambda (id request)
             (when (eq (current-buffer) (alita-obsidian-process--request-owner request))
               (cancel-timer (alita-obsidian-process--request-timer request))
               (remhash id alita-obsidian-process--pending)))
           alita-obsidian-process--pending))

(defun alita-obsidian-process--finish (id response error-message)
  (when-let* ((request (gethash id alita-obsidian-process--pending)))
    (cancel-timer (alita-obsidian-process--request-timer request))
    (if (or error-message (alist-get 'error response) (eq t (alist-get 'done response)))
        (remhash id alita-obsidian-process--pending)
      (setf (alita-obsidian-process--request-timer request) (alita-obsidian-process--timeout id)))
    (condition-case err
        (funcall (alita-obsidian-process--request-callback request) response error-message)
      (error (message "Obsidian callback failed: %s" (error-message-string err))))))

(defun alita-obsidian-process--timeout (id)
  (let (timer)
    (setq timer
          (run-at-time
           90 nil
           (lambda ()
             (when-let* ((request (gethash id alita-obsidian-process--pending))
                         ((eq timer (alita-obsidian-process--request-timer request))))
               ;; Retire a stalled worker before the callback can retry.
               (if (= 1 (hash-table-count alita-obsidian-process--pending))
                   (alita-obsidian-process-stop "Parser timed out")
                 (alita-obsidian-process--finish id nil "Parser timed out"))))))))

(defun alita-obsidian-process-stop (&optional reason)
  "Stop the parser and notify outstanding callers of REASON."
  (when-let* ((worker alita-obsidian-process--worker))
    (setq alita-obsidian-process--worker nil)
    (when (timerp (process-get worker 'drain))
      (cancel-timer (process-get worker 'drain)))
    (delete-process worker)
    (when (buffer-live-p (process-buffer worker))
      (kill-buffer (process-buffer worker)))
    (dolist (id (hash-table-keys alita-obsidian-process--pending))
      (alita-obsidian-process--finish id nil (or reason "Parser stopped")))))

(defun alita-obsidian-process--schedule (worker)
  (unless (process-get worker 'drain)
    (process-put worker 'drain
                 (run-at-time .001 nil #'alita-obsidian-process--drain worker))))

(defun alita-obsidian-process--drain (worker)
  ;; Decode a single complete frame per turn, outside the process filter.
  (when (eq worker alita-obsidian-process--worker)
    (process-put worker 'drain nil)
    (condition-case err
        (when-let* ((reply
                     (with-current-buffer (process-buffer worker)
                       (goto-char (point-min))
                       (when-let* ((end (search-forward "\n" nil t)))
                         (goto-char (point-min))
                         (prog1 (save-restriction
                                  (narrow-to-region (point-min) end)
                                  (json-parse-buffer :object-type 'alist :array-type 'list
                                                     :null-object nil :false-object nil))
                           (delete-region (point-min) end)
                           (when (> (buffer-size) 0)
                             (alita-obsidian-process--schedule worker)))))))
          (unless (and (integerp (alist-get 'id reply))
                       (or (stringp (alist-get 'error reply))
                           (and (assq 'done reply) (memq (alist-get 'done reply) '(nil t))
                                (assq 'nodes reply) (listp (alist-get 'nodes reply)))))
            (error "Invalid parser response"))
          (alita-obsidian-process--finish (alist-get 'id reply) reply nil))
      (error (alita-obsidian-process-stop (error-message-string err))))))

(defun alita-obsidian-process--program ()
  "Resolve the parser without changing the GUI session's search path."
  (if-let* ((override (getenv "ALITA_OBSIDIAN_PARSER")))
      (or (executable-find override)
          (error "ALITA_OBSIDIAN_PARSER is not executable: %s" override))
    (or (executable-find "obsidian-parser")
        (executable-find (expand-file-name "~/.local/bin/obsidian-parser"))
        (error "Cannot find obsidian-parser in exec-path or ~/.local/bin; set ALITA_OBSIDIAN_PARSER"))))

(defun alita-obsidian-process-start ()
  "Return the shared parser, starting it on demand."
  (unless (process-live-p alita-obsidian-process--worker)
    (alita-obsidian-process-stop "Parser exited")
    (let ((program (alita-obsidian-process--program))
          (default-directory temporary-file-directory))
      (setq alita-obsidian-process--worker
            (make-process
             :name "obsidian-parser" :command (list program)
             :connection-type 'pipe :coding 'utf-8-unix :noquery t
             :stderr (get-buffer-create " *obsidian-parser stderr*")
             :filter (lambda (worker chunk)
                       (when (eq worker alita-obsidian-process--worker)
                         (with-current-buffer (process-buffer worker)
                           (goto-char (point-max))
                           (insert chunk))
                         (when (string-search "\n" chunk)
                           (alita-obsidian-process--schedule worker))))
             :sentinel (lambda (worker event)
                         (when (and (eq worker alita-obsidian-process--worker)
                                    (not (process-live-p worker)))
                           (alita-obsidian-process-stop (concat "Parser " event))))))
      (set-process-buffer alita-obsidian-process--worker
                          (generate-new-buffer " *obsidian-parser*"))))
  alita-obsidian-process--worker)

(defun alita-obsidian-process-request (fields callback)
  "Send FIELDS and invoke CALLBACK with each response and transport error."
  (let ((id (cl-incf alita-obsidian-process--serial)))
    (condition-case err
        (let ((worker (alita-obsidian-process-start)))
          (puthash id (make-alita-obsidian-process--request
                       :owner (current-buffer) :callback callback
                       :timer (alita-obsidian-process--timeout id))
                   alita-obsidian-process--pending)
          (condition-case send-error
              (process-send-string worker
                                   (concat (json-serialize (cons (cons 'id id) fields)) "\n"))
            (error (alita-obsidian-process--finish id nil (error-message-string send-error)))))
      (error (funcall callback nil (error-message-string err))))
    id))

(defun alita-obsidian-process-run (name command decode callback &optional event sync)
  "Run COMMAND and return a cancellation function.
DECODE runs in the output buffer with the exit status and returns
arguments for CALLBACK (value and error).  EVENT consumes JSON lines
as they arrive.  Wait only when SYNC is required by a synchronous API."
  (let ((output (generate-new-buffer (format " *%s*" name))) proc timer closed)
    (cl-labels
        ((cancel ()
           (setq closed t)
           (when timer (cancel-timer timer))
           (when proc
             (set-process-sentinel proc #'ignore)
             (when (process-live-p proc) (delete-process proc)))
           (when (buffer-live-p output) (kill-buffer output)))
         (finish (result)
           (unless closed
             (cancel)
             (apply callback result)))
         (consume (_ chunk)
           (condition-case err
               (with-current-buffer output
                 (goto-char (point-max))
                 (insert chunk)
                 (goto-char (point-min))
                 (while (search-forward "\n" nil t)
                   (let ((line (buffer-substring-no-properties (point-min) (1- (point)))))
                     (delete-region (point-min) (point))
                     (funcall event (json-parse-string line :object-type 'alist :array-type 'list)))))
             (error (finish (list nil (error-message-string err))))))
         (sentinel (worker message)
           (when (and (not closed) (memq (process-status worker) '(exit signal)))
             (finish
              (condition-case err
                  (with-current-buffer output
                    (cond ((eq (process-status worker) 'signal) (list nil message))
                          ((and event (> (buffer-size) 0)) (list nil "Incomplete JSON line"))
                          (t (funcall decode (process-exit-status worker)))))
                (error (list nil (error-message-string err))))))))
      (condition-case err
          (setq proc (make-process :name name :buffer output :noquery t
                                   :command command :coding 'utf-8-unix :connection-type 'pipe
                                   :filter (and event #'consume) :sentinel #'sentinel)
                timer (run-at-time 30 nil #'finish (list nil (concat name " timed out"))))
        (error (finish (list nil (error-message-string err)))))
      (when sync
        (unwind-protect
            (while (not closed) (accept-process-output proc .1))
          (unless closed (cancel))))
      (unless closed #'cancel))))

;;; HTTP image downloads

(defconst alita-obsidian-process-image-max-bytes (* 10 1024 1024))

(defun alita-obsidian-process-image-url-p (url)
  "Accept HTTP(S) URL with a nonempty authority and no userinfo."
  (and (stringp url)
       (<= (length url) 8192)
       (let ((case-fold-search t))
         (and (string-match-p (rx string-start (or "http" "https") "://"
                                  (+ (not (any "/?#@"))) (or string-end (any "/?#")))
                              url)
              (not (string-match-p (rx (or space cntrl "\\")) url))))))

(defun alita-obsidian-process-image--decode (status)
  (let ((response (string-trim-right (buffer-string))))
    (cond ((/= status 0) (list nil (format "Image transfer failed (%d)" status)))
          ((equal response "200") (list t nil))
          ((string-match "\\`30[12378] \\(.*\\)\\'" response)
           (list (match-string 1 response) nil))
          (t (list nil "Unexpected image HTTP response")))))

(defun alita-obsidian-process-image-validate (file callback)
  "Decode FILE asynchronously and report success or failure to CALLBACK.
Return a function that cancels decoding and removes any temporary output."
  (let* ((default-directory temporary-file-directory)
         output
         (command
          (cond
           ((and (eq system-type 'darwin) (executable-find "sips"))
            (setq output (make-temp-file "obsidian-decode-" nil ".png"))
            ;; A proportional one-pixel limit can round the short side to zero.
            ;; Only the disposable decode probe needs fixed dimensions.
            (list "sips" "-s" "format" "png" "-z" "1" "1" file "--out" output))
           ((executable-find "magick") (list "magick" (concat file "[0]") "null:"))
           ((executable-find "ffmpeg")
            (list "ffmpeg" "-v" "error" "-xerror" "-nostdin" "-protocol_whitelist" "file"
                  "-f" "image2pipe" "-i" file "-frames:v" "1" "-abort_on" "empty_output"
                  "-f" "null" "-"))
           ;; Legacy ImageMagick on Linux.  Windows convert.exe manages volumes.
           ((and (eq system-type 'gnu/linux) (executable-find "convert"))
            (list "convert" (concat file "[0]") "null:"))
           (t (error "Keeping cached image: refresh needs sips, ImageMagick or FFmpeg")))))
    (let ((stop
           (alita-obsidian-process-run
            "obsidian-decode" command
            (lambda (status)
              (if (and (zerop status)
                       (or (not output) (> (file-attribute-size (file-attributes output)) 0)))
                  (list t nil)
                (list nil "Image decoding failed")))
            (lambda (ok err)
              (when output (ignore-errors (delete-file output)))
              (funcall callback ok err)))))
      (lambda ()
        (when stop (funcall stop))
        (when output (ignore-errors (delete-file output)))))))

(defun alita-obsidian-process-image-download (url temp callback)
  "Download URL into TEMP and call CALLBACK with success and error.
Return a cancellation function.  Validate each redirect before following it."
  (let ((default-directory temporary-file-directory)
        (deadline (+ (float-time) 20))
        stop)
    (cl-labels
        ((request (target hops)
           (let ((seconds (floor (- deadline (float-time)))))
             (cond
              ((or (< seconds 1) (> hops 4)
                   (not (alita-obsidian-process-image-url-p target)))
               (funcall callback nil "Unsafe image URL or redirect limit reached"))
              ((not (executable-find "curl"))
               (funcall callback nil "Image download requires curl"))
              (t
               ;; Disable curlrc and globbing.  Only metadata goes
               ;; through Emacs.  curl resolves relative Location headers.
               (setq stop
                     (alita-obsidian-process-run
                      "obsidian-image"
                      (list "curl" "--disable" "--silent" "--globoff"
                            "--proto" "=http,https"
                            "--disallow-username-in-url"
                            "--connect-timeout" "5" "--max-time" (number-to-string seconds)
                            "--max-filesize" (number-to-string alita-obsidian-process-image-max-bytes)
                            "--output" temp "--write-out" "%{http_code} %{redirect_url}"
                            "--url" target)
                      #'alita-obsidian-process-image--decode
                      (lambda (value err)
                        (if (stringp value)
                            (request value (1+ hops))
                          (funcall callback value err))))))))))
      (request url 0)
      (lambda () (when stop (funcall stop))))))

(add-hook 'kill-emacs-hook #'alita-obsidian-process-stop)
(provide 'alita-lang-md-obsidian-process)
