;;; obsidian-wave-tests.el --- Dashboard reader integration -*- lexical-binding: t; -*-
(require 'ert)
(let ((root (expand-file-name "../lang/md/" (file-name-directory load-file-name))))
  (dolist (dir '("shared" "obsidian/navigation" "obsidian/mode" "obsidian/render" "obsidian/service"
                 "obsidian/document" "obsidian/process"))
    (add-to-list 'load-path (expand-file-name dir root))))
(require 'alita-lang-md-obsidian-mode)
(require 'alita-lang-md-obsidian-render)

(defun obs-wave-wait (predicate)
  (cl-loop repeat 250 until (funcall predicate) do (accept-process-output nil .02))
  (should (funcall predicate)))

(ert-deftest obs-wave-live-dashboard ()
  (let* ((root (make-temp-file "vault-wave" t))
         (dash (expand-file-name "Gemini/Habitat/Emacs/Emacs.md" root))
         (card (expand-file-name "sub/Tasks/123.md" (file-name-directory dash)))
         reader)
    (save-window-excursion
      (unwind-protect
          (progn
            (make-directory (expand-file-name ".obsidian" root))
            (make-directory (file-name-directory card) t)
            (with-temp-file card (insert "---\ntask_id: T01\nstatus: Open\n---\nstatus: Done"))
            (with-temp-file dash
              (insert "> [!studio] Dashboard\n> > [!desk] Projects\n> > ```base\n> > filters: []\n> > ```\n>\n"
                      "> > [!voyage] Tasks\n> > > [!wave] 01\n> > > *T01　sub* [[123|Inside]]\n>\n"
                      "> > [!queue]- All Tasks\n> > [[123|Outside]]\n\n```yaml\nfilters: []\n```\n"))
            (setq reader (alita-obsidian-mode-open dash))
            (with-current-buffer reader
              (cl-labels ((badge ()
                            (save-excursion
                              (goto-char (point-min))
                              (when (search-forward "Inside" nil t)
                                (get-char-property (1- (point)) 'before-string)))))
                (obs-wave-wait #'badge)
                (let ((text (buffer-substring-no-properties (point-min) (point-max))) (icon (badge)))
                  (should (string-match-p "○" icon))
                  (goto-char (point-min))
                  (search-forward "Bases")
                  (should (string-match-p "CLI" (get-char-property (point) 'display)))
                  (alita-obsidian-render-toggle)
                  (search-forward "filters:")
                  (should-not (invisible-p (point)))
                  (should-not (get-char-property (point) 'display))
                  (search-forward "Outside")
                  (should-not (get-char-property (1- (point)) 'before-string))
                  (search-forward "filters:")
                  (should-not (get-char-property (point) 'display))
                  (with-temp-file card (insert "---\ntask_id: T01\nstatus: \"Done\"\n---"))
                  (obs-wave-wait (lambda () (string-match-p "✓" (or (badge) ""))))
                  (should-not (equal (get-text-property 0 'face icon)
                                     (get-text-property 0 'face (badge))))
                  (should (equal text (buffer-string)))
                  (write-region "\nUpdated\n" nil dash t)
                  (alita-obsidian-refresh)
                  (obs-wave-wait
                   (lambda ()
                     (and (string-match-p "Updated" (buffer-string))
                          (string-match-p "✓" (or (badge) "")))))
                  (should (= 1 (cl-count-if (lambda (o) (overlay-get o 'before-string))
                                            (overlays-in (point-min) (point-max)))))
                  (delete-file card)
                  (obs-wave-wait (lambda () (not (badge))))))))
        (when (buffer-live-p reader) (kill-buffer reader))
        (alita-obsidian-process-stop)
        (delete-directory root t)))))

(ert-deftest obs-wave-status-fields ()
  (dolist (pair '(("Open" . "○") ("Done" . "✓") ("Blocked" . "⊘") ("In Progress" . "▶")))
    (let ((badge (alita-obsidian-wave--badge
                  (format "task_id: T01\nstatus: '%s'\n" (car pair)))))
      (should (string-prefix-p (cdr pair) badge))
      (should (facep (get-text-property 0 'face badge)))))
  (should-not (alita-obsidian-wave--badge "status: Done"))
  (should-not (alita-obsidian-wave--badge "task_id: T01\n  status: Done"))
  (should-not (alita-obsidian-wave--badge "task_id: T01\nstatus: Unknown")))

(ert-deftest obs-wave-late-status ()
  (with-temp-buffer
    (insert "Task")
    (let ((ov (make-overlay 1 5)) callbacks)
      (cl-letf (((symbol-function 'alita-obsidian-parse)
                 (lambda (_file _text callback) (push callback callbacks))))
        (dolist (stamp '(old new))
          (overlay-put ov 'wave-stamp stamp)
          (alita-obsidian-wave--update "card" (list ov) stamp))
        (funcall (car callbacks) '(((type . "yaml") (value . "task_id: T01\nstatus: Done"))) t nil)
        (funcall (cadr callbacks) nil t "late failure")
        (should (string-prefix-p "✓" (overlay-get ov 'before-string)))))))

(ert-deftest obs-wave-poll-submits-in-owning-reader ()
  (with-temp-buffer
    (let ((reader (current-buffer)) (ov (make-overlay 1 1)) owner)
      ;; Timer dispatch can run while another reader is current.
      (with-temp-buffer
        (cl-letf (((symbol-function 'alita-obsidian-parse)
                   (lambda (&rest _) (setq owner (current-buffer)))))
          (alita-obsidian-wave--update "card" (list ov) 'stamp)
          (should (eq owner reader)))))))
