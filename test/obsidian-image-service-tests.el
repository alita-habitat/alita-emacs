;;; obsidian-image-service-tests.el --- Offline HTTP image checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'obsidian-reader-fixture
         (expand-file-name "obsidian-reader-fixture" (file-name-directory load-file-name)))
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian-service-image)

(ert-deftest alita-image-preserve-cache-on-unsupported-format ()
  (let* ((dir (make-temp-file "unsupported-image" t))
         (old (expand-file-name "cached" dir))
         (candidate (expand-file-name "download" dir))
         (alita-obsidian-service-image--active 1)
         (job (make-alita-obsidian-service-image--job :file old :temp candidate)))
    (unwind-protect
        (progn
          (write-region "old" nil old nil 'silent)
          (write-region "new" nil candidate nil 'silent)
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'create-image) #'ignore))
            (alita-obsidian-service-image--publish job t nil))
          (should-not (file-exists-p candidate))
          (with-temp-buffer
            (insert-file-contents old)
            (should (equal (buffer-string) "old"))))
      (delete-directory dir t))))

(defun alita-image-test-wait (ready)
  (let ((end (+ 3 (float-time))))
    (while (and (not (funcall ready)) (< (float-time) end))
      (accept-process-output nil .02))
    (should (funcall ready))))

(defmacro alita-image-test-with (&rest body)
  (declare (indent 0))
  `(let* ((dir (make-temp-file "image-test" t))
          (alita-obsidian-service-image-cache-directory (expand-file-name "cache" dir))
          (exec-path (cons dir exec-path))
          (program (expand-file-name "curl" dir))
          (url "https://pbs.twimg.com/media/x?format=jpg&name=large")
          (log (expand-file-name "log" dir))
          results
          (callback (lambda (file err) (push (list file err) results))))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "pic" dir)
             (set-buffer-multibyte nil)
             (insert (base64-decode-string
                      "R0lGODlhAQABAIAAAAAAAP///ywAAAAAAQABAAACAUwAOw==")))
           (with-temp-file program
             (insert "#!/bin/sh
cd \"$(dirname \"$0\")\"
echo \"$@\" >> log
while [ $# -gt 0 ]; do
  case $1 in --output) out=$2;; --url) url=$2;; esac
  shift
done
case $url in
  */redirect) echo '302 file:///private/example';;
  */login) echo '302 https://user:pass@example.org/a';;
  */loop) echo '302 https://example.org/loop';;
  */next) echo '301 https://example.org/pic';;
  */bad) echo '<html>' > \"$out\"; echo 200;;
  */slow) exec sleep 10;;
  *) cp pic \"$out\"; echo 200;;
esac\n"))
           (set-file-modes program #o700)
           ,@body)
       (delete-directory dir t))))

(ert-deftest alita-image-service-cache-and-force ()
  ;; A cold read still works with curl alone.  A refresh without a
  ;; decoder must leave that file intact and report how to retry.
  (alita-image-test-with
    (let ((exec-path (list dir)))
      (alita-obsidian-service-image-fetch url callback)
      (alita-image-test-wait (lambda () results))
      (let ((cached (caar results)))
        (should (file-regular-p cached))
        (with-temp-file (expand-file-name "pic" dir)
          (set-buffer-multibyte nil)
          (insert "GIF89a" (make-string 26 0) "\0;"))
        (alita-obsidian-service-image-fetch url callback t)
        (alita-image-test-wait (lambda () (cdr results)))
        (should-not (caar results))
        (should (string-search "ImageMagick" (cadar results)))
        (with-temp-buffer
          (insert-file-contents-literally cached)
          (should (= 1 (char-after 7)))))))
  ;; Windows ships an unrelated filesystem utility named convert.exe.
  (let ((system-type 'windows-nt) programs)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name &rest _) (push name programs) nil)))
      (should-error (alita-obsidian-process-image-validate "unused" #'ignore))
      (should-not (member "convert" programs))))
  (alita-image-test-with
    (let ((cancel (alita-obsidian-service-image-fetch url callback)))
      (alita-obsidian-service-image-fetch url callback)
      (funcall cancel)
      (should-not results)
      (alita-image-test-wait (lambda () results))
      (pcase-let ((`((,file nil)) results))
        (should (file-name-absolute-p file))
        (should (file-exists-p file))
        (alita-obsidian-service-image-fetch url callback)
        (should (= 1 (length results)))
        (alita-image-test-wait (lambda () (= 2 (length results))))
        (should (equal (car results) (cadr results)))
        (delete-file (expand-file-name "pic" dir))
        (alita-obsidian-service-image-fetch url callback t)
        (let (ordinary)
          (alita-obsidian-service-image-fetch
           url (lambda (path err) (setq ordinary (list path err))))
          (alita-image-test-wait (lambda () (and ordinary (= 3 (length results)))))
          (should (equal ordinary (list file nil))))
        (should (stringp (cadar results)))
        (should (file-exists-p file))
        (with-temp-buffer
          (insert-file-contents log)
          (should (= 2 (count-lines (point-min) (point-max))))
          (dolist (flag '("--max-time" "--max-filesize" "--disable" "--proto" "--globoff"))
            (should (string-search flag (buffer-string)))))))))

(ert-deftest alita-image-service-reject-unsafe ()
  (alita-image-test-with
    (dolist (target '("file:///etc/passwd" "https://a:b@host/a" "https://host/a\n"
                      "https://host/redirect" "https://host/login" "https://host/bad"
                      "https://host/loop"))
      (setq results nil)
      (alita-obsidian-service-image-fetch target callback)
      (should-not results)
      (alita-image-test-wait (lambda () results))
      (should-not (caar results))
      (should (stringp (cadar results))))
    (with-temp-buffer
      (insert-file-contents log)
      (should-not (string-match-p "file:/\\|@" (buffer-string))))
    (should-not (directory-files alita-obsidian-service-image-cache-directory nil
                                 directory-files-no-dot-files-regexp))))

(ert-deftest alita-image-service-limit-cancel-and-redirect ()
  (alita-image-test-with
    (let ((stops (cl-loop for i below 8 collect
                          (alita-obsidian-service-image-fetch
                           (format "http://host/%d/slow" i) callback))))
      (unwind-protect
          (progn
            (alita-image-test-wait (lambda () (file-exists-p log)))
            (accept-process-output nil .15)
            (with-temp-buffer
              (insert-file-contents log)
              (should (<= 1 (count-lines (point-min) (point-max)) 4))))
        (mapc #'funcall (reverse stops)))
      (alita-obsidian-service-image-fetch "http://host/next" callback)
      (alita-image-test-wait (lambda () results))
      (should (= 1 (length results)))
      (should (file-exists-p (caar results))))))

(ert-deftest alita-image-service-default-directory ()
  (should (equal alita-obsidian-service-image-cache-directory
                 (expand-file-name "obsidian-images/"
                                   (or (bound-and-true-p emacs-cache-directory)
                                       "~/.emacs.cache/")))))

(ert-deftest alita-image-service-shared-success-and-size-limit ()
  (alita-image-test-with
    (let ((alita-obsidian-process-image-max-bytes 20))
      (alita-obsidian-service-image-fetch url callback)
      (alita-image-test-wait (lambda () results))
      (should (stringp (cadar results))))
    (setq results nil)
    (dotimes (_ 2) (alita-obsidian-service-image-fetch url callback))
    (alita-image-test-wait (lambda () (= 2 (length results))))
    (should (equal (car results) (cadr results)))
    (should (file-exists-p (caar results)))
    (with-temp-buffer
      (insert-file-contents log)
      (should (= 2 (count-lines (point-min) (point-max))))
      (should-not (string-search "--proxy" (buffer-string))))))

(ert-deftest alita-image-service-cancel-queued-force ()
  (alita-image-test-with
    (alita-obsidian-service-image-fetch url callback)
    (alita-image-test-wait (lambda () results))
    (delete-file (expand-file-name "pic" dir))
    (alita-obsidian-service-image-fetch url callback)
    (funcall (alita-obsidian-service-image-fetch url callback t))
    (alita-image-test-wait (lambda () (cdr results)))
    (should (equal (car results) (cadr results)))
    (should (= 2 (length results)))
    (with-temp-buffer
      (insert-file-contents log)
      (should (= 1 (count-lines (point-min) (point-max)))))))

(ert-deftest alita-image-service-truncated-retry ()
  (alita-image-test-with
    (dolist (encoded
             '("R0lGODlhAQABAIAAAAAAAP///ywAAAAAAQABAAACAUwAOw=="
               "iVBORw0KGgoAAAANSUhEUgAAABAAAAAQCAIAAACQkWg2AAAACXBIWXMAAAABAAAAAQBPJcTWAAAAFElEQVR4nGNkIBGwjGoY1TB8NQAAYgAAPn161xsAAAAASUVORK5CYII="
               "/9j/4AAQSkZJRgABAgAAAQABAAD//gAQTGF2YzYzLjI0LjEwMAD/2wBDAAgEBAQEBAUFBQUFBQYGBgYGBgYGBgYHBwcICAgHBwcGBgcHCAgICAkJCQgICAgJCQoKCgwMCwsODg4RERT/xABLAAEBAAAAAAAAAAAAAAAAAAAACAEBAAAAAAAAAAAAAAAAAAAAABABAAAAAAAAAAAAAAAAAAAAABEBAAAAAAAAAAAAAAAAAAAAAP/AABEIABAAEAMBIgACEQADEQD/2gAMAwEAAhEDEQA/AJ/AB//Z"
               "UklGRhoAAABXRUJQVlA4TA0AAAAvAAAAEAcQERGIiP4HAA=="))
      (let* ((bytes (base64-decode-string encoded))
             (target (concat url "&format=" (substring encoded 0 4)))
             (pic (expand-file-name "pic" dir)))
        (dolist (length (list 16 (1- (length bytes)) (length bytes)))
          (with-temp-file pic
            (set-buffer-multibyte nil)
            (insert (substring bytes 0 length)))
          (setq results nil)
          (alita-obsidian-service-image-fetch target callback)
          (alita-image-test-wait (lambda () results))
          (if (= length (length bytes))
              (should (file-regular-p (caar results)))
            (should-not (caar results))
            (should (stringp (cadar results)))))))))

(ert-deftest alita-image-service-refresh-at-point ()
  ;; Exercise real replacement decoding for 960x480, 1x1024 and 1024x1 PNGs.
  (alita-image-test-with
    (alita-obsidian-service-image-fetch url callback)
    (alita-image-test-wait (lambda () results))
    (let ((cached (caar results)))
      (dolist (encoded
               '("iVBORw0KGgoAAAANSUhEUgAAA8AAAAHgAQAAAABCnjkpAAAAT0lEQVR4nO3BgQAAAADDoPlT3+AEVQEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA8Azi4AABNIpbGAAAAABJRU5ErkJggg=="
                 "iVBORw0KGgoAAAANSUhEUgAAAAEAAAQAAQAAAAAIfQ6SAAAAF0lEQVR4nGNgGAWjYBSMglEwCkbBSAMACAAAAYEzfLYAAAAASUVORK5CYII="
                 "iVBORw0KGgoAAAANSUhEUgAABAAAAAABAQAAAABodeGYAAAADElEQVR4nGNgGGAAAACBAAFuXGsbAAAAAElFTkSuQmCC"))
        (let ((bytes (base64-decode-string encoded)))
          (with-temp-file (expand-file-name "pic" dir)
            (set-buffer-multibyte nil)
            (insert bytes))
          (setq results nil)
          (alita-obsidian-service-image-fetch url callback t)
          (alita-image-test-wait (lambda () results))
          (should (equal results (list (list cached nil))))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally cached)
            (should (equal bytes (buffer-string))))))))
  (require 'alita-lang-md-obsidian-mode)
  (require 'alita-lang-md-obsidian-render)
  (alita-image-test-with
    (let* ((pic (expand-file-name "pic" dir))
           (bytes (lambda (file)
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally file)
                      (buffer-string))))
           (a (funcall bytes pic))
           (b (copy-sequence a))
           (width 320) cleared)
      ;; Change the second GIF palette entry without changing size or URL.
      (aset b 16 0)
      (cl-letf (((symbol-function 'create-image)
                 (lambda (file &rest _) (list 'image :data (funcall bytes file))))
                ((symbol-function 'clear-image-cache) (lambda (file) (push file cleared)))
                ((symbol-function 'window-body-width) (lambda (&rest _) width)))
        (dotimes (visit 2)
          (alita-test-with-reader
            (alita-obsidian-mode)
            (setq alita-obsidian-file (expand-file-name "reader.md" dir))
            (let ((inhibit-read-only t))
              (alita-obsidian-render-node `((type . "image") (url . ,url))
                                          alita-obsidian-file)
              (insert "tail"))
            (run-hooks 'alita-obsidian-after-render-hook)
            (cl-labels ((shown ()
                          (goto-char (point-min))
                          (while (and (not (eobp))
                                      (not (eq (car-safe (get-text-property (point) 'display))
                                               'image)))
                            (forward-char))
                          (plist-get (cdr (get-text-property (point) 'display)) :data)))
              (alita-image-test-wait (lambda () (equal (shown) (if (zerop visit) a b))))
              (when (zerop visit)
                (with-temp-file pic (insert "invalid"))
                (call-interactively #'alita-obsidian-image-refresh)
                (should (equal (shown) a))
                (alita-image-test-wait
                 (lambda () (not (cl-some (lambda (o) (overlay-get o 'request))
                                          (overlays-at (point))))))
                (should (equal (shown) a))
                (should-not cleared)
                ;; Valid GIF boundaries alone do not imply decodable pixels.
                (with-temp-file pic
                  (set-buffer-multibyte nil)
                  (insert "GIF89a" (make-string 26 0) "\0;"))
                (call-interactively #'alita-obsidian-image-refresh)
                (alita-image-test-wait
                 (lambda () (not (cl-some (lambda (o) (overlay-get o 'request))
                                          (overlays-at (point))))))
                (should (equal (shown) a))
                (should (equal (funcall bytes
                                        (expand-file-name (secure-hash 'sha256 url)
                                                          alita-obsidian-service-image-cache-directory))
                               a))
                (should-not cleared)
                (with-temp-file pic (set-buffer-multibyte nil) (insert b))
                (call-interactively #'alita-obsidian-image-refresh)
                (alita-image-test-wait (lambda () (equal (shown) b)))
                (should (= 1 (length cleared)))
                (should (equal (funcall bytes (car cleared)) b))
                (setq width 160)
                (alita-obsidian-embed-refresh t)
                (should (equal (shown) b))
                (goto-char (point-max))
                (should-error (alita-obsidian-image-refresh) :type 'user-error))))))
      (with-temp-buffer
        (insert-file-contents log)
        (should (= 4 (count-lines (point-min) (point-max))))))))

(ert-deftest alita-image-service-publication-before-subscription ()
  (require 'alita-lang-md-obsidian-mode)
  (require 'alita-lang-md-obsidian-render)
  (alita-image-test-with
    (alita-test-with-reader
      (alita-obsidian-mode)
      (setq alita-obsidian-file (expand-file-name "reader.md" dir))
      (let ((inhibit-read-only t))
        (alita-obsidian-render-node `((type . "image") (url . ,url)) alita-obsidian-file)
        (insert "tail"))
      (let ((height 10) (layouts 0) complete)
        (cl-letf (((symbol-function 'create-image)
                   (lambda (file &rest _) (list 'image :file file)))
                  ((symbol-function 'alita-obsidian-render-embed-line-height)
                   (lambda () 20))
                  ((symbol-function 'image-size)
                   (lambda (&rest _) (cl-incf layouts) (cons 42 height)))
                  ((symbol-function 'alita-obsidian-process-image-validate)
                   (lambda (_file done) (setq complete done) #'ignore)))
          (run-hooks 'alita-obsidian-after-render-hook)
          (let ((slot (car alita-obsidian-embed--slots)))
            (alita-image-test-wait (lambda () (overlay-get slot 'image-width)))
            ;; Hold another reader's publication until our fetch timer is queued.
            (alita-obsidian-service-image-fetch url callback t)
            (alita-image-test-wait (lambda () complete))
            (setq height 85 layouts 0)
            (alita-obsidian-embed--fetch slot t)
            (funcall complete t nil)
            (setq complete nil)
            (alita-image-test-wait (lambda () complete))
            (funcall complete nil "refresh failed")
            (should (= 5 (count-lines (+ (overlay-start slot) (overlay-get slot 'header-length))
                                      (overlay-end slot))))
            (should (= layouts 1))
            ;; Our own successful publication must also lay out exactly once.
            (setq complete nil height 10 layouts 0)
            (alita-obsidian-embed--fetch slot t)
            (alita-image-test-wait (lambda () complete))
            (funcall complete t nil)
            (should (= layouts 1))))))))

(ert-deftest alita-image-service-recover-invalid-cache ()
  (alita-image-test-with
    (let ((exec-path (list dir))
          events
          (alita-obsidian-service-image--watchers (make-hash-table :test #'equal))
          (file (expand-file-name (secure-hash 'sha256 url)
                                  alita-obsidian-service-image-cache-directory)))
      (make-directory alita-obsidian-service-image-cache-directory)
      (alita-obsidian-service-image-watch file (lambda () (push 'watch events)))
      (dolist (size '(0 33))
        (with-temp-file file
          (set-buffer-multibyte nil)
          (insert-file-contents-literally (expand-file-name "pic" dir) nil 0 size))
        (setq results nil events nil)
        (cl-letf (((symbol-function 'clear-image-cache)
                   (lambda (path)
                     (push (list path (alita-obsidian-service-image--valid-p path)) events))))
          ;; A failed attempt must neither flush nor hide recovery on retry.
          (cl-letf (((symbol-function 'alita-obsidian-process-image-download)
                     (lambda (_url _temp done) (funcall done nil "offline"))))
            (alita-obsidian-service-image-fetch url callback)
            (alita-image-test-wait (lambda () results))
            (should-not (caar results))
            (should-not events))
          (setq results nil)
          (alita-obsidian-service-image-fetch
           url (lambda (path err) (push 'reply events) (funcall callback path err)))
          (alita-image-test-wait (lambda () results)))
        (should (equal events (list 'reply 'watch (list file t))))
        (should (equal results (list (list file nil))))
        (should (alita-obsidian-service-image--valid-p file))))))

(ert-deftest alita-image-service-preserve-concurrent-cache ()
  (alita-image-test-with
    (let ((exec-path (list dir))
          (file (expand-file-name (secure-hash 'sha256 url)
                                  alita-obsidian-service-image-cache-directory)))
      (make-directory alita-obsidian-service-image-cache-directory)
      (with-temp-file file)
      (cl-letf (((symbol-function 'alita-obsidian-process-image-download)
                 (lambda (_url temp done)
                   (copy-file (expand-file-name "pic" dir) file t)
                   (with-temp-file temp
                     (set-buffer-multibyte nil)
                     (insert "GIF89a" (make-string 26 0) "\0;"))
                   (funcall done t nil))))
        (alita-obsidian-service-image-fetch url callback)
        (alita-image-test-wait (lambda () results))
        (should-not (caar results))
        (should (string-search "ImageMagick" (cadar results)))
        (should (alita-obsidian-service-image--valid-p file))
        (with-temp-buffer
          (insert-file-contents-literally file)
          (should (= 1 (char-after 7))))))))

(ert-deftest alita-image-service-shared-slices ()
  (require 'alita-lang-md-obsidian-mode)
  (require 'alita-lang-md-obsidian-render)
  (alita-image-test-with
    (let ((height 10)
          (alita-obsidian-service-image--watchers (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'create-image)
                 (lambda (file &rest _) (list 'image :file file)))
                ((symbol-function 'alita-obsidian-render-embed-line-height)
                 (lambda () 20))
                ((symbol-function 'image-size) (lambda (&rest _) (cons 42 height)))
                ((symbol-function 'window-body-width) (lambda (&rest _) 320)))
        (cl-labels
            ((open-reader (count)
               (alita-obsidian-mode)
               (setq alita-obsidian-file (expand-file-name "reader.md" dir))
               (let ((inhibit-read-only t))
                 (dotimes (_ count)
                   (alita-obsidian-render-node `((type . "image") (url . ,url))
                                               alita-obsidian-file)
                   (insert "tail\n")))
               (run-hooks 'alita-obsidian-after-render-hook)
               (should (= count (length alita-obsidian-embed--slots)))
               (alita-image-test-wait
                (lambda () (cl-every (lambda (s) (overlay-get s 'image-width))
                                     alita-obsidian-embed--slots)))
               alita-obsidian-embed--slots)
             (rows (slot)
               (with-current-buffer (overlay-buffer slot)
                 (count-lines (+ (overlay-start slot) (overlay-get slot 'header-length))
                              (overlay-end slot)))))
          (alita-test-with-reader
            (let ((other (open-reader 1)))
              (alita-test-with-reader
                (let* ((local (open-reader 2))
                       (all (append local other))
                       (slot (car local)))
                  (should (equal (mapcar #'rows all) '(1 1 1)))
                  (dolist (h '(85 10 fail))
                    (if (eq h 'fail)
                        (progn
                          (setq height 85)
                          (with-temp-file (expand-file-name "pic" dir) (insert "bad")))
                      (setq height h))
                    (goto-char (overlay-start slot))
                    (alita-obsidian-image-refresh)
                    (alita-image-test-wait (lambda () (not (overlay-get slot 'request))))
                    (should (equal (mapcar #'rows all)
                                   (if (eq h 85) '(5 5 5) '(1 1 1))))
                    (should (= 3 (length (gethash (overlay-get slot 'image-file)
                                                  alita-obsidian-service-image--watchers)))))
                  (delete-overlay (cadr local))
                  (alita-obsidian-embed--prune)
                  (should-not (overlay-get (cadr all) 'image-unwatch)))))))
        (should (zerop (hash-table-count alita-obsidian-service-image--watchers)))
        (with-temp-buffer
          (insert-file-contents log)
          (should (= 4 (count-lines (point-min) (point-max)))))))))
