;;; diff-gutter.el --- Asynchronous gutter indicators for changed lines -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `diff-gutter-mode' displays markers in the window margin for lines
;; that differ from a reference version of the file (e.g., the git
;; index).  It is inspired by git-gutter, but is organized around
;; *requests* for updates rather than a fixed set of triggers:
;;
;; - Any number of events (edits, saves, idle timers, or explicit calls
;;   to the API) mark a buffer as dirty.
;; - Dirty buffers are only diffed once they are displayed in a window,
;;   after a configurable debounce period.  Multiple requests are
;;   coalesced, and at most one diff process runs per buffer.
;; - Diffs are computed asynchronously by a pluggable backend.  A git
;;   backend is provided.
;;
;; Enable it per buffer via a hook:
;;
;;   (add-hook 'prog-mode-hook #'diff-gutter-mode)
;;
;; External tools can queue updates with `diff-gutter-request-update',
;; `diff-gutter-request-update-file', `diff-gutter-request-update-project',
;; and `diff-gutter-request-update-all'.  For example, to refresh after
;; magit operations:
;;
;;   (add-hook 'magit-post-refresh-hook #'diff-gutter-request-update-project)

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup diff-gutter nil
  "Asynchronous gutter indicators for changed lines."
  :group 'tools
  :prefix "diff-gutter-")

;;;; Customization

(defcustom diff-gutter-backends '(diff-gutter-git-backend)
  "List of diff backends, tried in order.

Each backend is a function called as (BACKEND COMMAND &rest ARGS).
The supported commands are:

  `applicable-p' FILE
     Return non-nil if the backend can compute diffs for FILE.

  `diff' BUFFER CALLBACK
     Asynchronously compute the changes in BUFFER (with respect to
     whatever reference the backend chooses) and call CALLBACK exactly
     once with a list of `diff-gutter-hunk' objects (nil on failure or
     if there are no changes).  The helper `diff-gutter-diff-against'
     can be used to diff a buffer against reference contents.

The first backend that is applicable to a buffer's file is used for
that buffer."
  :type '(repeat function))

(defcustom diff-gutter-debounce-delay 0.3
  "Seconds to wait after the last update request before diffing."
  :type 'number)

(defcustom diff-gutter-update-on-change t
  "If non-nil, request an update whenever the buffer is modified."
  :type 'boolean)

(defcustom diff-gutter-update-on-save t
  "If non-nil, request an update whenever the buffer is saved."
  :type 'boolean)

(defvar diff-gutter--idle-timer nil
  "Global idle timer used to catch changes made outside of Emacs.")

(defcustom diff-gutter-idle-update-delay nil
  "If non-nil, request updates of all buffers after this many idle seconds.

This catches changes to the reference version made outside of
Emacs (e.g., commits or staging from the command line).  Hidden
buffers are only marked as dirty; they are diffed when displayed."
  :type '(choice (const :tag "Disabled" nil) number)
  :set (lambda (sym val)
         (set-default-toplevel-value sym val)
         (when (fboundp 'diff-gutter--update-idle-timer)
           (diff-gutter--update-idle-timer t))))

(defcustom diff-gutter-side 'left
  "Which window margin displays the markers.
Changes take effect the next time `diff-gutter-mode' is enabled."
  :type '(choice (const left) (const right)))

(defcustom diff-gutter-added-sign "+"
  "Marker for added lines."
  :type 'string)

(defcustom diff-gutter-modified-sign "="
  "Marker for modified lines."
  :type 'string)

(defcustom diff-gutter-deleted-sign "-"
  "Marker for the line after which lines were deleted."
  :type 'string)

(defcustom diff-gutter-diff-program "diff"
  "The diff program, which must support unified output and \"-\" for stdin."
  :type 'string)

(defcustom diff-gutter-git-program "git"
  "The git executable used by `diff-gutter-git-backend'."
  :type 'string)

(defcustom diff-gutter-git-revision nil
  "The git revision to compare against.
If nil, compare against the index (like \"git diff\").  Otherwise,
this should be a revision such as \"HEAD\"."
  :type '(choice (const :tag "Index" nil) string))

(defface diff-gutter-added
  '((((class color)) :foreground "green" :weight bold)
    (t :weight bold))
  "Face for the added marker.")

(defface diff-gutter-modified
  '((((class color)) :foreground "magenta" :weight bold)
    (t :weight bold))
  "Face for the modified marker.")

(defface diff-gutter-deleted
  '((((class color)) :foreground "red" :weight bold)
    (t :weight bold))
  "Face for the deleted marker.")

;;;; Hunks

(cl-defstruct (diff-gutter-hunk (:constructor diff-gutter-hunk-create)
                                (:copier nil))
  "A contiguous change, in terms of lines of the current buffer.
TYPE is one of `added', `modified', or `deleted'.  START and END are
inclusive 1-based line numbers (equal for deletions)."
  type start end)

(defconst diff-gutter--hunk-regexp
  "^@@ -[0-9]+\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp matching a unified diff hunk header.")

(defun diff-gutter-parse-unified-diff ()
  "Parse the unified diff (with zero context) in the current buffer.
Return a list of `diff-gutter-hunk' objects in buffer order."
  (save-excursion
    (goto-char (point-min))
    (let (hunks)
      (while (re-search-forward diff-gutter--hunk-regexp nil t)
        (let* ((old-count (if (match-beginning 1)
                              (string-to-number (match-string 1))
                            1))
               (new-start (string-to-number (match-string 2)))
               (new-count (if (match-beginning 3)
                              (string-to-number (match-string 3))
                            1))
               (type (cond ((zerop old-count) 'added)
                           ((zerop new-count) 'deleted)
                           (t 'modified))))
          (push (diff-gutter-hunk-create
                 :type type
                 :start (max 1 new-start)
                 :end (if (eq type 'deleted)
                          (max 1 new-start)
                        (+ new-start new-count -1)))
                hunks)))
      (nreverse hunks))))

;;;; Buffer-local state

(defvar diff-gutter-mode)
(declare-function project-root "project" (project))

(defvar-local diff-gutter--hunks nil
  "The most recently computed hunks for this buffer.")

(defvar-local diff-gutter--dirty nil
  "Non-nil if an update has been requested but not yet started.")

(defvar-local diff-gutter--timer nil
  "The pending debounce timer, if any.")

(defvar-local diff-gutter--in-flight nil
  "A unique token identifying the running diff, or nil.
Results from a diff are discarded unless they carry this token.")

(defvar-local diff-gutter--backend nil
  "The backend selected for this buffer.")

(defvar-local diff-gutter--saved-margins nil
  "The (LEFT . RIGHT) margin widths before the mode was enabled.")

;;;; Rendering

(defun diff-gutter--sign (type)
  "Return the propertized marker string for hunk TYPE."
  (pcase type
    ('added (propertize diff-gutter-added-sign 'face 'diff-gutter-added))
    ('modified (propertize diff-gutter-modified-sign 'face 'diff-gutter-modified))
    ('deleted (propertize diff-gutter-deleted-sign 'face 'diff-gutter-deleted))))

(defun diff-gutter--clear-overlays ()
  "Remove all markers from the current buffer."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'diff-gutter t)))

(defun diff-gutter--put-marker (str)
  "Place a marker overlay displaying STR at point."
  (let ((ov (make-overlay (point) (point))))
    (overlay-put ov 'diff-gutter t)
    (overlay-put ov 'before-string str)))

(defun diff-gutter--render (hunks)
  "Replace the markers in the current buffer with ones for HUNKS."
  (let ((margin (if (eq diff-gutter-side 'right) 'right-margin 'left-margin)))
    (save-excursion
      (save-restriction
        (widen)
        (diff-gutter--clear-overlays)
        (goto-char (point-min))
        (let ((line 1))
          (catch 'eob
            (dolist (hunk hunks)
              (let* ((start (diff-gutter-hunk-start hunk))
                     (end (diff-gutter-hunk-end hunk))
                     (str (propertize " " 'display
                                      `((margin ,margin)
                                        ,(diff-gutter--sign
                                          (diff-gutter-hunk-type hunk))))))
                (when (> start line)
                  (unless (zerop (forward-line (- start line)))
                    (throw 'eob nil))
                  (setq line start))
                (while (<= line end)
                  (diff-gutter--put-marker str)
                  (unless (zerop (forward-line 1))
                    (throw 'eob nil))
                  (setq line (1+ line)))))))))))

;;;; Margins

(defun diff-gutter--margin-width ()
  "Return the number of columns needed to display any marker."
  (max 1
       (string-width diff-gutter-added-sign)
       (string-width diff-gutter-modified-sign)
       (string-width diff-gutter-deleted-sign)))

(defun diff-gutter--refresh-window-margins ()
  "Apply the buffer's margin widths to all windows displaying it."
  (dolist (win (get-buffer-window-list nil nil t))
    (set-window-margins win left-margin-width right-margin-width)))

(defun diff-gutter--setup-margins ()
  "Reserve margin space for markers in the current buffer."
  (setq diff-gutter--saved-margins (cons left-margin-width right-margin-width))
  (let ((width (diff-gutter--margin-width)))
    (if (eq diff-gutter-side 'right)
        (setq right-margin-width (max width (or right-margin-width 0)))
      (setq left-margin-width (max width (or left-margin-width 0)))))
  (diff-gutter--refresh-window-margins))

(defun diff-gutter--restore-margins ()
  "Restore the margins saved by `diff-gutter--setup-margins'."
  (when diff-gutter--saved-margins
    (setq left-margin-width (car diff-gutter--saved-margins)
          right-margin-width (cdr diff-gutter--saved-margins)
          diff-gutter--saved-margins nil)
    (diff-gutter--refresh-window-margins)))

;;;; Scheduling

(defun diff-gutter--visible-p (buffer)
  "Return non-nil if BUFFER is displayed in any window."
  (get-buffer-window buffer t))

(defun diff-gutter--schedule ()
  "Start the debounce timer if the current buffer needs and can be updated.
The buffer must be dirty, visible, and have no diff in flight.  When a
diff is in flight, this is called again once it completes."
  (when (and diff-gutter-mode
             diff-gutter--dirty
             (not diff-gutter--in-flight)
             (diff-gutter--visible-p (current-buffer)))
    (when (timerp diff-gutter--timer)
      (cancel-timer diff-gutter--timer))
    (setq diff-gutter--timer
          (run-with-timer diff-gutter-debounce-delay nil
                          #'diff-gutter--timer-fired (current-buffer)))))

(defun diff-gutter--timer-fired (buffer)
  "Start a diff for BUFFER if it is still dirty and visible."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq diff-gutter--timer nil)
      (when (and diff-gutter-mode
                 diff-gutter--dirty
                 (not diff-gutter--in-flight)
                 (diff-gutter--visible-p buffer))
        (diff-gutter--start)))))

(defun diff-gutter--find-backend ()
  "Return the backend for the current buffer, or nil."
  (or diff-gutter--backend
      (when-let* ((file buffer-file-name))
        (setq diff-gutter--backend
              (cl-find-if (lambda (backend)
                            (funcall backend 'applicable-p file))
                          diff-gutter-backends)))))

(defun diff-gutter--start ()
  "Start an asynchronous diff of the current buffer."
  (setq diff-gutter--dirty nil)
  (let ((backend (diff-gutter--find-backend)))
    (if (not backend)
        (diff-gutter--apply nil)
      (let ((token (list 'diff-gutter))
            (buffer (current-buffer)))
        (setq diff-gutter--in-flight token)
        (condition-case err
            (funcall backend 'diff buffer
                     (lambda (hunks)
                       (diff-gutter--finish buffer token hunks)))
          (error
           (setq diff-gutter--in-flight nil)
           (message "diff-gutter: %s failed: %s"
                    backend (error-message-string err))))))))

(defun diff-gutter--apply (hunks)
  "Record HUNKS as the current changes and display them."
  (setq diff-gutter--hunks hunks)
  (diff-gutter--render hunks))

(defun diff-gutter--finish (buffer token hunks)
  "Handle the HUNKS computed for BUFFER by the diff identified by TOKEN."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and diff-gutter-mode (eq token diff-gutter--in-flight))
        (setq diff-gutter--in-flight nil)
        (diff-gutter--apply hunks)
        ;; Process requests that arrived while the diff was running.
        (diff-gutter--schedule)))))

;;;; Public API

;;;###autoload
(defun diff-gutter-request-update (&optional buffer)
  "Request that the markers in BUFFER (default: current buffer) be updated.
The update happens asynchronously once BUFFER is visible and the
debounce period has elapsed.  Multiple requests are coalesced."
  (interactive)
  (let ((buffer (or buffer (current-buffer))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when diff-gutter-mode
          (setq diff-gutter--dirty t)
          (diff-gutter--schedule))))))

(defun diff-gutter--buffers ()
  "Return all live buffers with `diff-gutter-mode' enabled."
  (cl-remove-if-not (lambda (buf) (buffer-local-value 'diff-gutter-mode buf))
                    (buffer-list)))

;;;###autoload
(defun diff-gutter-request-update-file (file)
  "Request an update of the buffer visiting FILE, if any."
  (when-let* ((buffer (find-buffer-visiting file)))
    (diff-gutter-request-update buffer)))

;;;###autoload
(defun diff-gutter-request-update-directory (dir)
  "Request an update of all buffers visiting files under DIR."
  (let ((dir (file-name-as-directory (expand-file-name dir))))
    (dolist (buffer (diff-gutter--buffers))
      (when-let* ((file (buffer-file-name buffer)))
        (when (file-in-directory-p file dir)
          (diff-gutter-request-update buffer))))))

;;;###autoload
(defun diff-gutter-request-update-project (&optional project)
  "Request an update of all buffers in PROJECT (default: current project)."
  (interactive)
  (require 'project)
  (when-let* ((project (or project (project-current))))
    (diff-gutter-request-update-directory (project-root project))))

;;;###autoload
(defun diff-gutter-request-update-all ()
  "Request an update of all buffers with `diff-gutter-mode' enabled."
  (interactive)
  (mapc #'diff-gutter-request-update (diff-gutter--buffers)))

;;;; Navigation

(defun diff-gutter-next-hunk (arg)
  "Move to the start of the ARGth next hunk (previous if ARG is negative)."
  (interactive "p")
  (let* ((line (line-number-at-pos nil t))
         (starts (mapcar #'diff-gutter-hunk-start diff-gutter--hunks))
         (candidates (if (>= arg 0)
                         (cl-remove-if-not (lambda (s) (> s line)) starts)
                       (reverse (cl-remove-if-not (lambda (s) (< s line)) starts))))
         (target (nth (1- (max 1 (abs arg))) candidates)))
    (if (not target)
        (user-error "No %s hunk" (if (>= arg 0) "next" "previous"))
      (let ((pos (save-excursion
                   (save-restriction
                     (widen)
                     (goto-char (point-min))
                     (forward-line (1- target))
                     (point)))))
        (when (or (< pos (point-min)) (> pos (point-max)))
          (widen))
        (goto-char pos)))))

(defun diff-gutter-previous-hunk (arg)
  "Move to the start of the ARGth previous hunk."
  (interactive "p")
  (diff-gutter-next-hunk (- arg)))

;;;; Idle timer

(defun diff-gutter--update-idle-timer (&optional restart)
  "Start or stop the idle timer as needed.
If RESTART is non-nil, recreate a running timer (e.g., after the delay
changes)."
  (when (and restart diff-gutter--idle-timer)
    (cancel-timer diff-gutter--idle-timer)
    (setq diff-gutter--idle-timer nil))
  (let ((wanted (and diff-gutter-idle-update-delay (diff-gutter--buffers))))
    (cond
     ((and wanted (not diff-gutter--idle-timer))
      (setq diff-gutter--idle-timer
            (run-with-idle-timer diff-gutter-idle-update-delay t
                                 #'diff-gutter-request-update-all)))
     ((and (not wanted) diff-gutter--idle-timer)
      (cancel-timer diff-gutter--idle-timer)
      (setq diff-gutter--idle-timer nil)))))

;;;; Minor mode

(defun diff-gutter--after-change (&rest _)
  "Request an update after a buffer modification, if configured."
  (when diff-gutter-update-on-change
    (diff-gutter-request-update)))

(defun diff-gutter--after-save ()
  "Request an update after saving, if configured."
  (when diff-gutter-update-on-save
    (diff-gutter-request-update)))

(defun diff-gutter--window-buffer-change (_window)
  "Process pending requests when the buffer becomes visible."
  (diff-gutter--schedule))

(defun diff-gutter--cancel-timer ()
  "Cancel the pending debounce timer, if any."
  (when (timerp diff-gutter--timer)
    (cancel-timer diff-gutter--timer))
  (setq diff-gutter--timer nil))

(defun diff-gutter--turn-off ()
  "Disable `diff-gutter-mode' in the current buffer."
  (diff-gutter-mode -1))

;;;###autoload
(define-minor-mode diff-gutter-mode
  "Show markers in the window margin for changed lines.

Markers are updated asynchronously when updates are requested (see
`diff-gutter-request-update') and the buffer is visible.  Only
buffers visiting files are supported."
  :lighter nil
  (if diff-gutter-mode
      (if (not buffer-file-name)
          (setq diff-gutter-mode nil)
        (add-hook 'after-change-functions #'diff-gutter--after-change nil t)
        (add-hook 'after-save-hook #'diff-gutter--after-save nil t)
        (add-hook 'window-buffer-change-functions
                  #'diff-gutter--window-buffer-change nil t)
        (add-hook 'kill-buffer-hook #'diff-gutter--cancel-timer nil t)
        (add-hook 'change-major-mode-hook #'diff-gutter--turn-off nil t)
        (diff-gutter--setup-margins)
        (diff-gutter-request-update))
    (remove-hook 'after-change-functions #'diff-gutter--after-change t)
    (remove-hook 'after-save-hook #'diff-gutter--after-save t)
    (remove-hook 'window-buffer-change-functions
                 #'diff-gutter--window-buffer-change t)
    (remove-hook 'kill-buffer-hook #'diff-gutter--cancel-timer t)
    (remove-hook 'change-major-mode-hook #'diff-gutter--turn-off t)
    (diff-gutter--cancel-timer)
    (diff-gutter--clear-overlays)
    (diff-gutter--restore-margins)
    (setq diff-gutter--hunks nil
          diff-gutter--dirty nil
          diff-gutter--in-flight nil
          diff-gutter--backend nil))
  (diff-gutter--update-idle-timer))

;;;; Diffing helpers

(defun diff-gutter--process-done-p (proc)
  "Return non-nil if PROC has terminated."
  (memq (process-status proc) '(exit signal)))

(defun diff-gutter-diff-against (buffer base callback)
  "Diff the contents of BUFFER against the contents of buffer BASE.

BASE should hold the raw (undecoded) bytes of the reference version.
Asynchronously call CALLBACK with the resulting list of
`diff-gutter-hunk' objects (nil on error).  BASE is not killed.  This
is intended for use by backends."
  (let* ((default-directory (buffer-local-value 'default-directory buffer))
         (coding (or (buffer-local-value 'buffer-file-coding-system buffer)
                     'utf-8-unix))
         (out (generate-new-buffer " *diff-gutter-diff*"))
         (tmp nil))
    (condition-case err
        (progn
          (setq tmp (make-nearby-temp-file "diff-gutter-base"))
          (with-current-buffer base
            (let ((coding-system-for-write 'binary))
              (write-region nil nil tmp nil 'silent)))
          (let ((proc
                 (make-process
                  :name "diff-gutter-diff"
                  :buffer out
                  :command (list diff-gutter-diff-program "-U0"
                                 (file-local-name tmp) "-")
                  :coding (cons 'binary coding)
                  :connection-type 'pipe
                  :noquery t
                  :file-handler t
                  :sentinel
                  (lambda (proc _event)
                    (when (diff-gutter--process-done-p proc)
                      (let ((hunks
                             (and (eq (process-status proc) 'exit)
                                  ;; diff exits with 1 when there are changes.
                                  (<= (process-exit-status proc) 1)
                                  (buffer-live-p out)
                                  (with-current-buffer out
                                    (diff-gutter-parse-unified-diff)))))
                        (when (buffer-live-p out) (kill-buffer out))
                        (ignore-errors (delete-file tmp))
                        (funcall callback hunks)))))))
            (with-current-buffer buffer
              (save-restriction
                (widen)
                (process-send-region proc (point-min) (point-max))))
            (process-send-eof proc)
            proc))
      (error
       (when (buffer-live-p out) (kill-buffer out))
       (when tmp (ignore-errors (delete-file tmp)))
       (message "diff-gutter: diff failed: %s" (error-message-string err))
       (funcall callback nil)
       nil))))

;;;; Git backend

(defun diff-gutter--git-diff (buffer callback)
  "Diff BUFFER against git and call CALLBACK with the hunks."
  (let* ((file (buffer-file-name buffer))
         (default-directory (file-name-directory file))
         (object (concat (or diff-gutter-git-revision "")
                         ":./" (file-name-nondirectory file)))
         (out (generate-new-buffer " *diff-gutter-git*"))
         (err (generate-new-buffer " *diff-gutter-git-stderr*")))
    (condition-case e
        (make-process
         :name "diff-gutter-git"
         :buffer out
         :stderr err
         :command (list diff-gutter-git-program "--no-pager" "show" object)
         :coding 'binary
         :connection-type 'pipe
         :noquery t
         :file-handler t
         :sentinel
         (lambda (proc _event)
           (when (diff-gutter--process-done-p proc)
             (unwind-protect
                 (if (and (eq (process-status proc) 'exit)
                          (zerop (process-exit-status proc))
                          (buffer-live-p buffer))
                     (diff-gutter-diff-against buffer out callback)
                   ;; Untracked file, not in the revision, etc.
                   (funcall callback nil))
               (when (buffer-live-p out) (kill-buffer out))
               (when (buffer-live-p err)
                 (let ((errproc (get-buffer-process err)))
                   (when errproc (delete-process errproc)))
                 (kill-buffer err))))))
      (error
       (kill-buffer out)
       (kill-buffer err)
       (message "diff-gutter: git failed: %s" (error-message-string e))
       (funcall callback nil)
       nil))))

;;;###autoload
(defun diff-gutter-git-backend (command &rest args)
  "The git backend for `diff-gutter-backends'.
See that variable for the meaning of COMMAND and ARGS.  Buffers are
compared against `diff-gutter-git-revision'."
  (pcase command
    ('applicable-p (locate-dominating-file (car args) ".git"))
    ('diff (apply #'diff-gutter--git-diff args))))

(provide 'diff-gutter)
;;; diff-gutter.el ends here
