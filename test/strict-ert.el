;;; strict-ert.el --- Require completed passing tests -*- lexical-binding: t; -*-
(require 'ert)

(defvar alita-check--errors nil)
(defvar alita-check--expect-bytecomp-error nil)

(defun alita-check--warning (type message &optional level &rest _)
  (when (or (and (memq level '(:error :emergency))
                 (not (and alita-check--expect-bytecomp-error
                           (eq type 'bytecomp) (eq level :error))))
            (and (eq (or (car-safe type) type) 'ghostel)
                 (string-prefix-p "Ghostel native module unavailable:" message))
            (memq (or (car-safe type) type) '(use-package package)))
    (push message alita-check--errors)))

(defun alita-check--message (format-string &rest args)
  ;; package.el demotes activation errors directly to messages.
  (when (and (stringp format-string)
             (or (string-prefix-p "Error in package--load-files-for-activation:" format-string)
                 (string-prefix-p "Error loading autoloads:" format-string)))
    (push (apply #'format format-string args) alita-check--errors)))

(defun alita-check-run (required)
  "Run the whole suite, requiring each named test in REQUIRED."
  (dolist (name required) (ert-get-test name))
  (let ((alita-check--errors nil) stats)
    (advice-add 'display-warning :before #'alita-check--warning)
    (advice-add 'message :before #'alita-check--message)
    (unwind-protect
        (setq stats (ert-run-tests-batch t))
      (advice-remove 'message #'alita-check--message)
      (advice-remove 'display-warning #'alita-check--warning))
    (when alita-check--errors
      (error "Startup errors: %S" (nreverse alita-check--errors)))
    (unless (and (> (ert-stats-total stats) 0)
                 (= (ert-stats-total stats) (ert-stats-completed stats))
                 (zerop (ert-stats-completed-unexpected stats))
                 (zerop (ert-stats-skipped stats))
                 (cl-every (lambda (test)
                             (ert-test-passed-p (ert-test-most-recent-result test)))
                           (ert-select-tests t t)))
      (error "Required ERT suite incomplete, failed or skipped")))
  (when-let* ((path (getenv "ALITA_RESULTS")))
    (write-region (concat (getenv "ALITA_INSTALL_ACTION") "\n") nil path t 'silent)))
