;;; alita-integrations-herdr-file-tree.el --- Directory pane in Herdr -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'alita-file-tree)

(defvar herdr-file-tree-active nil)
(defvar herdr-file-tree--managed nil)
(defvar herdr-file-tree--lock nil)
(defvar herdr-file-tree--buffer nil)
(defvar herdr-file-tree--editing nil)

(defconst herdr-file-tree--cwd-state-directory "cwd-state")
(defconst herdr-file-tree--cwd-socket-name-length 24)
(defconst herdr-file-tree--cwd-socket-max-length 103)
(defconst herdr-file-tree--cwd-max-pending 65536)

(defvar herdr-file-tree--cwd-server nil
  "Process listening for the focused Herdr pane's directory.")
(defvar herdr-file-tree--cwd-socket nil
  "Socket file `herdr-file-tree--cwd-server' listens on.")
(defvar herdr-file-tree--cwd-socket-identity nil
  "Device and inode of `herdr-file-tree--cwd-socket' when it was bound.")
(defvar herdr-file-tree--cwd-pending (make-hash-table :test #'eq)
  "Incomplete message per Herdr directory connection.")

(defvar-local herdr-file-tree--source nil)

(defun herdr-file-tree--follow-pane (pane)
  "Follow a change to the focused Herdr PANE or its working directory."
  (let ((pane-id (alist-get 'pane_id pane))
        (path (alist-get 'cwd pane)))
    (when (and (stringp pane-id) (not (equal pane-id (getenv "HERDR_PANE_ID")))
               (equal (alist-get 'workspace_id pane) (getenv "HERDR_WORKSPACE_ID"))
               (stringp path) (file-name-absolute-p path) (not (file-remote-p path)))
      (let* ((directory (file-name-as-directory (expand-file-name path)))
             (source (cons pane-id directory)))
        (when (and (not (equal source herdr-file-tree--source))
                   (file-accessible-directory-p directory))
          (let ((root (alita-file-tree-browse-root directory)))
            (setq herdr-file-tree--source source)
            (unless (or (equal root default-directory) (file-equal-p root default-directory))
              (alita-file-tree-show-directory root)
              (setq alita-file-tree-followed-file nil))))))))

(defun herdr-file-tree--cwd-file-identity (path)
  "Return the device and inode of PATH, or nil when PATH is absent."
  (when-let* ((attributes (ignore-errors (file-attributes path))))
    (cons (file-attribute-device-number attributes)
          (file-attribute-inode-number attributes))))

(defun herdr-file-tree--cwd-socket-path ()
  "Return this Space's directory socket, or nil when it cannot be used.
The watcher publishes sockets in the plugin's cwd-state directory.  The
hash keeps the name short enough for the local socket path limit
regardless of the Space identifier."
  (let ((state-root (getenv "HERDR_PLUGIN_STATE_DIR"))
        (base (getenv "HERDR_SOCKET_PATH"))
        (workspace (getenv "HERDR_WORKSPACE_ID")))
    (when (and (stringp state-root) (> (length state-root) 0)
               (stringp base) (> (length base) 0)
               (stringp workspace) (> (length workspace) 0))
      (let* ((name (concat (substring (secure-hash 'sha256
                                                  (concat base "\0" workspace))
                                      0 herdr-file-tree--cwd-socket-name-length)
                           ".sock"))
             (path (expand-file-name
                    name
                    (expand-file-name herdr-file-tree--cwd-state-directory
                                      state-root))))
        (when (<= (string-bytes path) herdr-file-tree--cwd-socket-max-length)
          path)))))

(defun herdr-file-tree--cwd-handle-line (line)
  "Apply one newline-delimited Herdr directory state LINE."
  (when (buffer-live-p herdr-file-tree--buffer)
    (condition-case err
        (let ((pane (json-parse-string line :object-type 'alist)))
          (when (consp pane)
            (with-current-buffer herdr-file-tree--buffer
              (herdr-file-tree--follow-pane pane))
            (herdr-file-tree--exit-if-last-pane pane)))
      (error
       (message "Herdr directory message ignored: %s"
                (error-message-string err))))))

(defun herdr-file-tree--cwd-filter (process chunk)
  "Apply newline-delimited Herdr directory state received on PROCESS."
  (let* ((text (concat (gethash process herdr-file-tree--cwd-pending) chunk))
         (lines (split-string text "\n"))
         (pending (car (last lines))))
    (puthash process
             (if (> (length pending) herdr-file-tree--cwd-max-pending)
                 ""
               pending)
             herdr-file-tree--cwd-pending)
    (dolist (line (butlast lines))
      (when (> (length line) 0)
        (herdr-file-tree--cwd-handle-line line)))))

(defun herdr-file-tree--cwd-sentinel (process _message)
  "Forget PROCESS and remove this Emacs's stale directory socket."
  (remhash process herdr-file-tree--cwd-pending)
  (if (eq process herdr-file-tree--cwd-server)
      (let ((socket herdr-file-tree--cwd-socket)
            (identity herdr-file-tree--cwd-socket-identity))
        (setq herdr-file-tree--cwd-server nil
              herdr-file-tree--cwd-socket nil
              herdr-file-tree--cwd-socket-identity nil)
        (when (and socket
                   (not (process-live-p process))
                   (equal identity (herdr-file-tree--cwd-file-identity socket)))
          (ignore-errors (delete-file socket))))
    (unless (process-live-p process)
      (ignore-errors (delete-process process)))))

(defun herdr-file-tree--stop-cwd-events ()
  "Stop listening for Herdr directory state and remove this Emacs's socket."
  (let ((server herdr-file-tree--cwd-server)
        (socket herdr-file-tree--cwd-socket)
        (identity herdr-file-tree--cwd-socket-identity))
    (setq herdr-file-tree--cwd-server nil
          herdr-file-tree--cwd-socket nil
          herdr-file-tree--cwd-socket-identity nil)
    (clrhash herdr-file-tree--cwd-pending)
    (when (process-live-p server)
      (ignore-errors (delete-process server)))
    ;; Only remove the socket this Emacs created; a restarted Emacs may
    ;; already have replaced the file while an old sentinel is still pending.
    (when (and socket identity
               (equal identity (herdr-file-tree--cwd-file-identity socket)))
      (ignore-errors (delete-file socket)))))

(defun herdr-file-tree--start-cwd-events ()
  "Listen on this Space's socket for the focused Herdr pane's directory."
  (let ((buffer herdr-file-tree--buffer)
        (socket (herdr-file-tree--cwd-socket-path)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (add-hook 'kill-buffer-hook #'herdr-file-tree--stop-cwd-events nil t)
        (add-hook 'change-major-mode-hook #'herdr-file-tree--stop-cwd-events nil t))
      (when (and socket
                 (not (and (process-live-p herdr-file-tree--cwd-server)
                           (equal socket herdr-file-tree--cwd-socket))))
        (herdr-file-tree--stop-cwd-events)
        (condition-case err
            (let ((directory (file-name-directory socket)))
              (make-directory directory t)
              (ignore-errors (set-file-modes directory #o700))
              ;; A crashed Emacs leaves its socket file behind; bind() fails
              ;; on an existing path, so replace it before listening.
              (when (file-exists-p socket)
                (delete-file socket))
              (setq herdr-file-tree--cwd-socket socket
                    herdr-file-tree--cwd-server
                    (make-network-process
                     :name "herdr-cwd"
                     :server t
                     :family 'local
                     :service socket
                     :coding 'utf-8-unix
                     :noquery t
                     :filter #'herdr-file-tree--cwd-filter
                     :sentinel #'herdr-file-tree--cwd-sentinel)
                    herdr-file-tree--cwd-socket-identity
                    (herdr-file-tree--cwd-file-identity socket))
              (add-hook 'kill-emacs-hook #'herdr-file-tree--stop-cwd-events))
          (error
           (setq herdr-file-tree--cwd-server nil
                 herdr-file-tree--cwd-socket nil
                 herdr-file-tree--cwd-socket-identity nil)
           (message "Herdr directory socket unavailable: %s"
                    (error-message-string err))))))))

(defun herdr-file-tree--claim ()
  "Claim the directory role for the current Herdr Space."
  (when-let* ((workspace (getenv "HERDR_WORKSPACE_ID"))
              (socket (getenv "HERDR_SOCKET_PATH")))
    (let* ((key (secure-hash 'sha256 (concat socket ":" workspace)))
           (path (expand-file-name (concat "emacs-herdr-" key) temporary-file-directory))
           (create-lockfiles t))
      (unless (file-locked-p path)
        (condition-case nil
            (cl-letf (((symbol-function 'ask-user-about-lock)
                       (lambda (&rest _) (signal 'file-locked (list path)))))
              (lock-file path)
              (setq herdr-file-tree--lock path))
          (file-locked nil))))))

(defun herdr-file-tree--release ()
  "Release this Emacs instance's directory role."
  (herdr-file-tree--stop-cwd-events)
  (when herdr-file-tree--lock
    (unlock-file herdr-file-tree--lock)
    (setq herdr-file-tree--lock nil)))

(defun herdr-file-tree--request (method params)
  "Return the result of a local Herdr request with METHOD and PARAMS."
  (condition-case nil
      (with-temp-buffer
        (let ((connection (make-network-process
                           :name "herdr-emacs-layout" :buffer (current-buffer)
                           :family 'local :service (getenv "HERDR_SOCKET_PATH")
                           :coding 'utf-8-unix :noquery t))
              (deadline (+ (float-time) 0.4)))
          (unwind-protect
              (progn
                (process-send-string
                 connection
                 (concat (json-serialize (list :id "emacs-layout" :method method :params params))
                         "\n"))
                (while (and (process-live-p connection)
                            (not (save-excursion
                                   (goto-char (point-min))
                                   (search-forward "\n" nil t)))
                            (< (float-time) deadline))
                  (accept-process-output connection 0.03))
                (goto-char (point-min))
                (when (search-forward "\n" nil t)
                  (alist-get 'result
                             (json-parse-string (buffer-substring (point-min) (1- (point)))
                                                :object-type 'alist :array-type 'list))))
            (delete-process connection))))
    (file-error nil)))

(defun herdr-file-tree--tab-pane-count (pane)
  "Return this tab's explicit pane count from state message PANE."
  (let ((tab (getenv "HERDR_TAB_ID"))
        (counts (alist-get 'tab_pane_counts pane)))
    (when (and (stringp tab) (> (length tab) 0) (listp counts))
      (let ((entry
             (seq-find
              (lambda (candidate)
                (and (consp candidate)
                     (symbolp (car candidate))
                     (equal (symbol-name (car candidate)) tab)))
              counts)))
        (when (and entry (integerp (cdr entry)))
          (cdr entry))))))

(defun herdr-file-tree--tab-has-single-pane-p ()
  "Check the current tab with one read-only Herdr pane list request."
  (let ((tab (getenv "HERDR_TAB_ID"))
        (workspace (getenv "HERDR_WORKSPACE_ID")))
    (when (and (stringp tab) (> (length tab) 0)
               (stringp workspace) (> (length workspace) 0))
      (let ((panes
             (alist-get
              'panes
              (herdr-file-tree--request
               "pane.list" (list :workspace_id workspace)))))
        (and (listp panes)
             (= 1
                (seq-count
                 (lambda (pane)
                   (equal (alist-get 'tab_id pane) tab))
                 panes)))))))

(defun herdr-file-tree--exit-if-last-pane (pane)
  "Exit this managed directory Emacs when PANE reports this tab is alone.
The count must be an explicit integer 1, and a final read-only pane list
guards against acting on an older watcher message."
  (when (and herdr-file-tree--managed
             (eql (herdr-file-tree--tab-pane-count pane) 1)
             (herdr-file-tree--tab-has-single-pane-p))
    (kill-emacs 0)))

(defun herdr-file-tree--return-focus ()
  "Return Herdr focus to the source pane when managed Emacs exits."
  (when herdr-file-tree--managed
    (let* ((id (getenv "HERDR_PANE_ID"))
           (source (getenv "HERDR_EMACS_SOURCE_PANE"))
           (current (alist-get 'pane (herdr-file-tree--request "pane.current" (make-hash-table)))))
      (when (equal id (alist-get 'pane_id current))
        (let ((layout (alist-get 'layout
                                 (herdr-file-tree--request "pane.layout" (list :pane_id id)))))
          (unless (and source
                       (seq-some (lambda (pane) (equal (alist-get 'pane_id pane) source))
                                 (alist-get 'panes layout))
                       (herdr-file-tree--request "pane.focus" (list :pane_id source)))
            (herdr-file-tree--request "pane.focus_direction" (list :pane_id id :direction "left"))))))))

(defun herdr-file-tree--resize (columns &optional editing)
  "Resize the managed right pane around a tree of COLUMNS and return that width.
Use the current pane width if COLUMNS is nil.  With EDITING, divide the
tab width among the Emacs pane and its left neighbors."
  (when herdr-file-tree--managed
    (let* ((id (getenv "HERDR_PANE_ID"))
           (params (list :pane_id id))
           (layout (alist-get 'layout (herdr-file-tree--request "pane.layout" params)))
           (panes (alist-get 'panes layout))
           (area (alist-get 'area layout))
           (width (alist-get 'width area))
           (right-pane (seq-find (lambda (pane) (equal (alist-get 'pane_id pane) id)) panes))
           (rect (alist-get 'rect right-pane)))
      (when (and width rect
                 (= (+ (alist-get 'x rect) (alist-get 'width rect))
                    (+ (alist-get 'x area) width))
                 (= (alist-get 'height rect) (alist-get 'height area)))
        (let* ((columns (or columns (alist-get 'width rect)))
               (root (alist-get 'root (alist-get 'layout
                                                (herdr-file-tree--request "layout.export" params))))
               (left-count (1- (length panes)))
               (requested (if editing (max (+ columns window-min-width)
                                           (round width (1+ left-count)))
                            columns)))
          ;; A managed layout keeps Emacs as the right child of the outer split.
          (when (and (equal (alist-get 'direction root) "right")
                     (equal (alist-get 'pane_id (alist-get 'second root)) id)
                     (< requested width)
                     (/= requested (alist-get 'width rect)))
            (herdr-file-tree--request
             "layout.set_split_ratio"
             (list :pane_id id :path [] :ratio (/ (float (- width requested)) width))))
          columns)))))

(defun herdr-file-tree--show-sidebar (width deadline)
  "Show the tree at WIDTH after Herdr has delivered the terminal resize."
  (when (and herdr-file-tree--editing (buffer-live-p herdr-file-tree--buffer)
             (not (get-buffer-window herdr-file-tree--buffer)))
    (if (and (< (frame-width) (+ width window-min-width))
             (< (float-time) deadline))
        (run-at-time 0.04 nil #'herdr-file-tree--show-sidebar width deadline)
      (when (>= (frame-width) (* 2 window-min-width))
        (alita-file-tree-show-sidebar herdr-file-tree--buffer nil
                                (min width (- (frame-width) window-min-width)))))))

(defun herdr-file-tree--notice-file (frame)
  "Widen the directory pane when FRAME first displays a file."
  (when (and (eq frame (selected-frame)) (not herdr-file-tree--editing)
             (alita-file-tree-editor-file frame))
    (setq herdr-file-tree--editing t)
    (let ((width (or (herdr-file-tree--resize nil t) alita-file-tree-width)))
      (run-at-time 0 nil #'herdr-file-tree--show-sidebar width (+ (float-time) 0.8)))))

(defun herdr-file-tree--file-p (buffer)
  "Count source buffers and native readers in the managed pane."
  (or (buffer-local-value 'buffer-file-name buffer)
      (and (fboundp 'alita-md-reader-file) (alita-md-reader-file buffer))))

(defun herdr-file-tree--return-to-tree ()
  "Show only the tree when the last file buffer has been closed."
  (when (and herdr-file-tree--editing
             (not (seq-some #'herdr-file-tree--file-p (buffer-list))))
    (setq herdr-file-tree--editing nil)
    (let* ((sidebar (seq-find (lambda (window)
                               (and (window-parameter window 'window-side)
                                    (eq (window-buffer window) herdr-file-tree--buffer)))
                             (window-list)))
           (width (if sidebar (window-total-width sidebar) alita-file-tree-width)))
      (when sidebar
        (delete-window sidebar))
      (let ((editor (seq-find (lambda (window)
                                (not (window-parameter window 'window-side)))
                              (window-list))))
        (select-window editor)
        (delete-other-windows editor))
      (if (buffer-live-p herdr-file-tree--buffer)
          (switch-to-buffer herdr-file-tree--buffer)
        (alita-file-tree command-line-default-directory t)
        (setq herdr-file-tree--buffer (current-buffer)))
      (herdr-file-tree--start-cwd-events)
      (herdr-file-tree--resize width))))

(defun herdr-file-tree--file-closed ()
  "Check the directory layout after killing a file buffer."
  (when (and herdr-file-tree--editing (herdr-file-tree--file-p (current-buffer)))
    (run-at-time 0 nil #'herdr-file-tree--return-to-tree)))

(defun herdr-file-tree-start ()
  "Start the directory view if this is the first Emacs browsing the Space."
  (setq herdr-file-tree--managed (equal (getenv "HERDR_EMACS_DIRECTORY") "1"))
  (cond
   ((herdr-file-tree--claim)
    (setq herdr-file-tree-active t
          alita-file-tree-side 'right
          alita-file-tree-show-sidebar-after-open nil)
    (add-hook 'kill-emacs-hook #'herdr-file-tree--release)
    (add-hook 'kill-emacs-hook #'herdr-file-tree--return-focus)
    (add-hook 'window-state-change-functions #'herdr-file-tree--notice-file)
    (add-hook 'kill-buffer-hook #'herdr-file-tree--file-closed)
    (alita-file-tree command-line-default-directory t)
    (setq herdr-file-tree--buffer (current-buffer))
    (herdr-file-tree--start-cwd-events)
    (herdr-file-tree--resize alita-file-tree-width)
    t)
   (herdr-file-tree--managed (kill-emacs 75))))

(provide 'alita-integrations-herdr-file-tree)
