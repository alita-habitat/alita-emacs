;;; obsidian-video-tests.el --- Offline video links -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name "../lang/md" (file-name-directory load-file-name)))
(require 'alita-lang-md)
(require 'alita-lang-md-obsidian-mode)
(require 'alita-lang-md-obsidian-render)

(defun alita-video-test-link (node target)
  "Render NODE and follow its expected TARGET without network access."
  (let (visited fetched)
    (cl-letf (((symbol-function 'alita-obsidian-service-image-fetch)
               (lambda (&rest args) (push args fetched) #'ignore))
              ((symbol-function 'browse-url)
               (lambda (url &rest _) (setq visited url))))
      (with-temp-buffer
        (alita-obsidian-mode)
        (setq alita-obsidian-file "/tmp/video.md")
        (let ((inhibit-read-only t))
          (alita-obsidian-render-node node alita-obsidian-file))
        (run-hooks 'alita-obsidian-after-render-hook)
        (should-not fetched)
        (goto-char (point-min))
        (should-not (get-text-property (point) 'alita-embed))
        (should (equal target (get-text-property (point) 'help-echo)))
        (should (commandp (key-binding [mouse-1])))
        (call-interactively (key-binding (kbd "RET")))
        (should (equal target visited))
        (string-trim (buffer-string))))))

(ert-deftest alita-video-remote-links ()
  (dolist (url '("https://www.youtube.com/watch?v=VredFwhPWXg"
                 "https://m.youtube.com/watch?list=xyz&v=VredFwhPWXg#t=7"
                 "https://youtu.be/VredFwhPWXg?si=xyz&t=2"
                 "https://youtube.com/shorts/VredFwhPWXg"
                 "https://www.youtube-nocookie.com/embed/VredFwhPWXg"
                 "https://vimeo.com/123456"
                 "https://www.bilibili.com/video/BV123/"
                 "https://cdn.example/movie.MP4?sig=abc#t=3"
                 "http://cdn.example/a.webm" "https://cdn.example/a.mov"))
    (should (equal url (alita-video-test-link
                        `((type . "image") (alt . :null) (url . ,url)) url)))))

(ert-deftest alita-video-label-and-outer-link ()
  (let ((url "https://youtu.be/VredFwhPWXg"))
    (should (equal "\u6f14\u793a" (alita-video-test-link
                           `((type . "embed") (target . ,url) (alias . "\u6f14\u793a")) url)))
    (should (equal "\u64ad\u653e" (alita-video-test-link
                           `((type . "link") (url . "https://example.org/post")
                             (children . (((type . "image") (alt . "\u64ad\u653e") (url . ,url)))))
                           "https://example.org/post")))))

(ert-deftest alita-video-preserves-images ()
  (dolist (url '("https://i.ytimg.com/vi/id/default.jpg"
                 "https://youtube.com/embed/poster.png"
                 "https://youtu.be/picture.webp"
                 "https://notyoutube.com/watch?v=abc"
                 "https://cdn.example/photo.jpg?file=a.mp4"
                 "https://cdn.example/movie.mp4/cover.jpg"
                 "https://pbs.twimg.com/media/a?format=jpg&name=large"
                 "local.mp4"))
    (with-temp-buffer
      (alita-obsidian-render-node `((type . "image") (url . ,url)) "/tmp/a.md")
      (should (equal url (get-text-property (point-min) 'alita-embed))))))
