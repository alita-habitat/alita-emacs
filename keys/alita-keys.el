;;; alita-keys.el --- Global key customizations -*- lexical-binding: t; -*-

(defun enable-kkp-terminal-bindings ()
  "Enable Escape and, on macOS, clipboard copy for the current terminal."
  (keymap-set local-function-key-map "<escape>" "C-g")
  (when (eq system-type 'darwin)
    (set-terminal-parameter nil 'macos-terminal-copy-enabled t)))

(when (display-graphic-p)
  (define-key key-translation-map (kbd "ESC") (kbd "C-g")))

(defun copy-to-macos-clipboard ()
  "Copy the active region to the macOS clipboard and Emacs kill ring."
  (interactive)
  (unless (use-region-p)
    (user-error "No active selection"))
  (let* ((start (region-beginning))
         (end (region-end))
         (text (buffer-substring-no-properties start end))
         (coding-system-for-write 'utf-8-unix)
         (interprogram-cut-function nil))
    (unless (equal 0 (call-process-region start end "/usr/bin/pbcopy" nil nil))
      (user-error "Could not copy to the macOS clipboard"))
    (kill-new text))
  (deactivate-mark)
  (message "Copied to the macOS clipboard"))

(defun macos-terminal-copy-key (translation)
  "Return TRANSLATION when clipboard copy was enabled for this terminal."
  (when (terminal-parameter nil 'macos-terminal-copy-enabled)
    translation))

(use-package kkp
  :if (and (not (display-graphic-p))
           (package-installed-p 'kkp))
  :demand t
  :config
  (keymap-set key-translation-map "s-c"
              '(menu-item "Copy" [macos-terminal-copy]
                          :filter macos-terminal-copy-key))
  (keymap-global-set "<macos-terminal-copy>" #'copy-to-macos-clipboard)
  (add-hook 'kkp-terminal-setup-complete-hook #'enable-kkp-terminal-bindings)
  ;; Resume KKP when the primary xterm response arrives last.
  (advice-add 'xterm--primary-da-handler :around #'kkp--after-xterm-version)
  (global-kkp-mode 1))

(which-key-mode 1)

(defun swap-window-with-next ()
  "Swap display states with the next window on this frame and follow the buffer."
  (interactive)
  (let* ((current (selected-window))
         (next (next-window current 'no-minibuffer)))
    (unless (eq current next)
      (window-swap-states current next)
      (select-window next))))

(keymap-global-set "M-9" #'swap-window-with-next)

(defun ace-jump-word-or-cjk-char ()
  "Jump to a word start, or to any occurrence of a Han or kana character."
  (interactive)
  (let ((char (read-char "Jump to: " t)))
    (if (memq (aref char-script-table char) '(han kana))
        (ace-jump-char-mode char)
      (ace-jump-word-mode char))))

(use-package ace-jump-mode
  :if (package-installed-p 'ace-jump-mode)
  :commands (ace-jump-char-mode ace-jump-word-mode)
  :bind ("C-j" . ace-jump-word-or-cjk-char))

(provide 'alita-keys)
