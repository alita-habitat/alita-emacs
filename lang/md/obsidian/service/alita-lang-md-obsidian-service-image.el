;;; alita-lang-md-obsidian-service-image.el --- Shared image cache -*- lexical-binding: t; -*-
(require 'alita-lang-md-obsidian-process)
(require 'image)
(require 'cl-lib)

(defvar alita-obsidian-service-image-cache-directory
  (expand-file-name "obsidian-images/"
                    (or (bound-and-true-p emacs-cache-directory) "~/.emacs.cache/"))
  "Local directory for downloaded Obsidian images.")

(cl-defstruct (alita-obsidian-service-image--job
               (:conc-name alita-obsidian-service-image--))
  url file listeners temp stop broken-attrs)

(defvar alita-obsidian-service-image--jobs (make-hash-table :test #'equal))
(defvar alita-obsidian-service-image--queue nil)
(defvar alita-obsidian-service-image--active 0)

(defvar alita-obsidian-service-image--watchers (make-hash-table :test #'equal))

(defun alita-obsidian-service-image-watch (file callback)
  "Call CALLBACK on each successful publication of FILE until canceled.
Return a zero-argument function that removes this subscription."
  (let ((watchers alita-obsidian-service-image--watchers))
    (push callback (gethash file watchers))
    (lambda ()
      (let ((rest (delq callback (gethash file watchers))))
        (if rest (puthash file rest watchers) (remhash file watchers))))))

(defun alita-obsidian-service-image--valid-p (file)
  "Check format boundaries for both cached and newly downloaded images.
Read at most 64 header bytes and 12 trailer bytes on the reader thread."
  (when-let* ((attrs (file-attributes file))
              ((null (file-attribute-type attrs)))
              ((file-regular-p file))
              (size (file-attribute-size attrs))
              ((<= 26 size alita-obsidian-process-image-max-bytes)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file nil 0 (min size 64))
      (let ((head (buffer-string)))
        (erase-buffer)
        (insert-file-contents-literally file nil (- size 12) size)
        (pcase (image-type-from-data head)
          ('png (and (>= size 57)
                     (equal (substring head 8 16) "\0\0\0\15IHDR")
                     (equal (buffer-string) "\0\0\0\0IEND\256B\140\202")))
          ('jpeg (and (string-prefix-p "\377\330\377" head)
                      (string-suffix-p "\377\331" (buffer-string))))
          ('gif (and (member (substring head 0 6) '("GIF87a" "GIF89a"))
                     (string-suffix-p "\0;" (buffer-string))))
          ('webp
           ;; RIFF stores the length after the first eight bytes, little endian.
           (and (member (substring head 12 16) '("VP8 " "VP8L" "VP8X"))
                (= (- size 8)
                   (cl-loop for i from 0 below 4
                            sum (ash (aref head (+ 4 i)) (* 8 i)))))))))))

(defun alita-obsidian-service-image--finish (job file err)
  (remhash (alita-obsidian-service-image--file job) alita-obsidian-service-image--jobs)
  (when-let* ((temp (alita-obsidian-service-image--temp job)))
    (ignore-errors (delete-file temp))
    (cl-decf alita-obsidian-service-image--active))
  (run-at-time 0 nil #'alita-obsidian-service-image--pump)
  ;; Notify existing displays before the requesting readers install theirs.
  (when file
    (dolist (watch (gethash file alita-obsidian-service-image--watchers))
      (condition-case failure
          (funcall watch)
        (error (message "Image watcher: %s" (error-message-string failure))))))
  (dolist (entry (alita-obsidian-service-image--listeners job))
    (when (car entry)
      (condition-case failure
          (funcall (car entry) file err)
        (error (message "Image callback: %s" (error-message-string failure)))))))

(defun alita-obsidian-service-image--publish (job ok failure)
  (let ((temp (alita-obsidian-service-image--temp job))
        (file (alita-obsidian-service-image--file job)))
    (condition-case err
        (progn
          (unless ok (error "%s" failure))
          ;; An external decoder may support formats this Emacs cannot show.
          (when (and (display-graphic-p) (not (create-image temp nil nil :max-width 1)))
            (error "Image format unavailable in this Emacs"))
          (rename-file temp file t)
          (when (fboundp 'clear-image-cache)
            (clear-image-cache file))
          (alita-obsidian-service-image--finish job file nil))
      (error (alita-obsidian-service-image--finish job nil (error-message-string err))))))

(defun alita-obsidian-service-image--validate (job ok failure)
  "Decode the candidate outside Emacs before replacing any cached bytes."
  (let ((temp (alita-obsidian-service-image--temp job))
        (file (alita-obsidian-service-image--file job)))
    (condition-case err
        (progn
          (unless ok (error "%s" failure))
          (unless (alita-obsidian-service-image--valid-p temp)
            (error "Invalid or oversized image"))
          ;; Discard only the original broken entry, ignoring access time.
          (when-let* ((broken (alita-obsidian-service-image--broken-attrs job))
                      ((equal broken (nthcdr 5 (file-attributes file)))))
            (delete-file file))
          ;; A cold download needs only curl.  Never overwrite a file
          ;; that appeared concurrently without validating the candidate.
          (if (file-exists-p file)
              (setf (alita-obsidian-service-image--stop job)
                    (alita-obsidian-process-image-validate
                     temp (apply-partially #'alita-obsidian-service-image--publish job)))
            (rename-file temp file nil)
            (when (and (alita-obsidian-service-image--broken-attrs job)
                       (fboundp 'clear-image-cache))
              (clear-image-cache file))
            (alita-obsidian-service-image--finish job file nil)))
      (error (alita-obsidian-service-image--finish job nil (error-message-string err))))))

(defun alita-obsidian-service-image--start (job)
  (let* ((file (alita-obsidian-service-image--file job))
         (dir (file-name-directory file))
         (url (alita-obsidian-service-image--url job)))
    (condition-case err
        (progn
          (make-directory dir t)
          ;; Remember the broken entry so a failed download can be retried.
          (when-let* ((attrs (file-attributes file))
                      ((null (file-attribute-type attrs)))
                      ((file-regular-p file))
                      ((<= (file-attribute-size attrs) alita-obsidian-process-image-max-bytes))
                      ((not (alita-obsidian-service-image--valid-p file))))
            (setf (alita-obsidian-service-image--broken-attrs job) (nthcdr 5 attrs)))
          (let ((temp (make-temp-file (expand-file-name ".download-" dir))))
            (setf (alita-obsidian-service-image--temp job) temp)
            (cl-incf alita-obsidian-service-image--active)
            (setf (alita-obsidian-service-image--stop job)
                  (alita-obsidian-process-image-download
                   url temp
                   (apply-partially #'alita-obsidian-service-image--validate job)))))
      (error (alita-obsidian-service-image--finish job nil (error-message-string err))))))

(defun alita-obsidian-service-image--pump ()
  (when (and alita-obsidian-service-image--queue (< alita-obsidian-service-image--active 4))
    (alita-obsidian-service-image--start (pop alita-obsidian-service-image--queue))))

(defun alita-obsidian-service-image--subscribe (url file callback)
  "Share downloads only between readers that need fresh bytes."
  (let* ((jobs alita-obsidian-service-image--jobs)
         (entry (list callback))
         (job (or (gethash file jobs)
                  (let ((new (make-alita-obsidian-service-image--job :url url :file file)))
                    (puthash file new jobs)
                    (setq alita-obsidian-service-image--queue
                          (nconc alita-obsidian-service-image--queue (list new)))
                    (run-at-time 0 nil #'alita-obsidian-service-image--pump)
                    new))))
    (push entry (alita-obsidian-service-image--listeners job))
    (lambda ()
      (setcar entry nil)
      (when (eq job (gethash file jobs))
        (setf (alita-obsidian-service-image--listeners job)
              (delq entry (alita-obsidian-service-image--listeners job)))
        (unless (alita-obsidian-service-image--listeners job)
          (setq alita-obsidian-service-image--queue
                (delq job alita-obsidian-service-image--queue))
          (when-let* ((stop (alita-obsidian-service-image--stop job))) (funcall stop))
          (alita-obsidian-service-image--finish job nil nil))))))

(defun alita-obsidian-service-image-fetch (url callback &optional force)
  "Fetch URL and asynchronously call CALLBACK with (absolute-file error-message).
FORCE bypasses disk cache.  Return a zero-argument unsubscribe function."
  (let* ((file (expand-file-name (secure-hash 'sha256 url)
                                 alita-obsidian-service-image-cache-directory))
         stop
         ;; Check each reader's cache before joining a possible forced refresh.
         (timer
          (run-at-time
           0 nil
           (lambda ()
             (cond
              ((or (file-remote-p file) (not (alita-obsidian-process-image-url-p url)))
               (funcall callback nil "Invalid image URL or cache directory"))
              ((and (not force)
                    (ignore-errors (alita-obsidian-service-image--valid-p file)))
               (funcall callback file nil))
              (t (setq stop (alita-obsidian-service-image--subscribe url file callback))))))))
    (lambda ()
      (cancel-timer timer)
      (when stop (funcall stop)))))

(provide 'alita-lang-md-obsidian-service-image)
