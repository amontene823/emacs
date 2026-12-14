;;; am-references-sync.el --- Asynchronous references bisync -*- lexical-binding: t; -*-

(require 'cl-lib)

(defgroup am/references-sync nil
  "Bidirectional references synchronization."
  :group 'files)

(defcustom am/references-sync-directory (expand-file-name "~/references/")
  "Local references directory."
  :type 'directory)

(defcustom am/references-sync-remote "dropbox:references"
  "Rclone references remote."
  :type 'string)

(defcustom am/references-sync-remote-backups "dropbox:references-backups"
  "Recovery directory outside the references tree, on the same remote."
  :type 'string)

(defcustom am/references-sync-state-directory
  (expand-file-name "references-sync/"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state/"))
  "Machine-local persistent sync history, logs and recovery backups."
  :type 'directory)

(defcustom am/references-sync-script
  (expand-file-name "scripts/references-sync.py" user-emacs-directory)
  "Standalone references sync wrapper."
  :type 'file)

(defcustom am/references-sync-python "python3"
  "Python 3.9 or newer executable."
  :type 'string)

(defcustom am/references-sync-idle-seconds 900
  "Idle time before an opt-in automatic sync."
  :type 'integer)

(defvar am/references-sync-process nil)
(defvar am/references-sync--timer nil)
(defvar am/references-sync-auto-mode nil)

(defun am/references-sync--initialized-p ()
  (file-exists-p (expand-file-name "ready.json" am/references-sync-state-directory)))

(defun am/references-sync--running-p ()
  (and (processp am/references-sync-process)
       (process-live-p am/references-sync-process)))

(defun am/references-sync--sentinel (process _event)
  (when (memq (process-status process) '(exit signal))
    (let ((success (and (eq (process-status process) 'exit)
                        (zerop (process-exit-status process)))))
      (when (buffer-live-p (process-buffer process))
        (with-current-buffer (process-buffer process)
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert (if success "\nReferences command completed.\n"
                      "\nReferences command stopped; review this log before retrying.\n")))))
      (unless success
        (when am/references-sync-auto-mode
          (am/references-sync-auto-mode -1)))
      (message (if success "References command completed: see *References Sync*"
                 "References command stopped; automatic sync paused. See *References Sync*")))))

(defun am/references-sync--start (mode &optional rebaseline quiet)
  "Start MODE asynchronously, optionally REBASELINE or keep the log QUIET."
  (when (am/references-sync--running-p)
    (user-error "A references command is already running; see *References Sync*"))
  (unless (file-readable-p am/references-sync-script)
    (user-error "Missing sync script: %s" am/references-sync-script))
  (unless (and (executable-find am/references-sync-python)
               (executable-find "rclone"))
    (user-error "References sync requires Python 3.9+ and rclone 1.66+ on PATH"))
  (when (and (equal mode "sync") (not (am/references-sync--initialized-p)))
    (user-error "Not initialized: run am/references-sync-preview, then am/references-sync-initialize"))
  (let ((dirty
         (cl-remove-if-not
          (lambda (buffer)
            (with-current-buffer buffer
              (and buffer-file-name (buffer-modified-p)
                   (file-in-directory-p buffer-file-name am/references-sync-directory))))
          (buffer-list))))
    (when dirty
      (user-error "Save reference buffers first: %s" (mapconcat #'buffer-name dirty ", "))))
  (let* ((buffer (get-buffer-create "*References Sync*"))
         (command
          (append (list am/references-sync-python "-u" am/references-sync-script mode
                        "--local" (expand-file-name am/references-sync-directory)
                        "--remote" am/references-sync-remote
                        "--remote-backups" am/references-sync-remote-backups
                        "--state-dir" (expand-file-name am/references-sync-state-directory))
                  (when (equal mode "setup") '("--apply"))
                  (when rebaseline '("--rebaseline")))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert (format "\n=== References %s — %s ===\n" mode (current-time-string)))))
    (setq am/references-sync-process
          (make-process :name "references-sync" :buffer buffer :command command
                        :connection-type 'pipe :noquery nil
                        :sentinel #'am/references-sync--sentinel))
    (unless quiet
      (display-buffer buffer '((display-buffer-in-side-window)
                               (side . bottom) (slot . 2) (window-height . 12))))
    (message "References %s started; output in *References Sync*" mode)
    am/references-sync-process))

(defun am/references-sync ()
  "Sync references using this computer's existing baseline."
  (interactive)
  (am/references-sync--start "sync"))

(defun am/references-sync-preview (&optional rebaseline)
  "Preview syncing, or initial setup on a new computer.
With prefix REBASELINE, preview an explicit history reconciliation."
  (interactive "P")
  (am/references-sync--start "preview" rebaseline))

(defun am/references-sync-initialize (&optional rebaseline)
  "Establish this computer's first baseline after reviewing its preview.
This transfers files.  With prefix REBASELINE, explicitly replace an
existing/lost baseline after reviewing a rebaseline preview."
  (interactive "P")
  (am/references-sync--start "setup" rebaseline))

(defun am/references-sync-stop ()
  "Interrupt the running references command without resetting its history."
  (interactive)
  (unless (am/references-sync--running-p)
    (user-error "No references command is running"))
  (interrupt-process am/references-sync-process))

(defun am/references-sync--idle ()
  (when (and (am/references-sync--initialized-p)
             (not (am/references-sync--running-p))
             (not (active-minibuffer-window)))
    (condition-case error
        (am/references-sync--start "sync" nil t)
      (error
       (am/references-sync-auto-mode -1)
       (message "Automatic references sync paused: %s" (error-message-string error))))))

(define-minor-mode am/references-sync-auto-mode
  "Opt in to sync after idle time; never initialize a new computer automatically.
Any failure pauses this mode.  Enable it again after resolving the problem.
Avoid overlapping syncs from different computers; the lock is machine-local."
  :global t
  :group 'am/references-sync
  (when (timerp am/references-sync--timer)
    (cancel-timer am/references-sync--timer))
  (setq am/references-sync--timer nil)
  (when am/references-sync-auto-mode
    (setq am/references-sync--timer
          (run-with-idle-timer am/references-sync-idle-seconds t
                               #'am/references-sync--idle))))

;; Preserve calls from older configuration without retaining one-way uploads.
(defalias 'am/rclone-copy-references #'am/references-sync)

(provide 'am-references-sync)
;;; am-references-sync.el ends here
