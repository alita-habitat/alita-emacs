;;; obsidian-image-service-tests.el --- Offline HTTP image checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian-service-image)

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
        (alita-image-test-wait (lambda () (= 3 (length results))))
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
