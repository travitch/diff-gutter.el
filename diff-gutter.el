;;; diff-gutter.el --- Asynchronous gutter indicators for changed lines -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (quicksand "0.1.0"))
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
;;   backend is provided; it runs git in a sandbox (see quicksand.el).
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
(require 'quicksand-run)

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
     once with a sorted list of non-overlapping `diff-gutter-hunk'
     objects (nil on failure or if there are no changes).  The helper
     `diff-gutter-diff-against' can be used to diff a buffer against
     reference contents.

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

(defcustom diff-gutter-staged-sign "$"
  "Marker for lines whose changes are staged (and not modified since).
Only used when `diff-gutter-git-show-staged' is non-nil."
  :type 'string)

(defcustom diff-gutter-staged-modified-sign "?"
  "Marker for lines that were staged and then modified again.
Only used when `diff-gutter-git-show-staged' is non-nil."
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

(defcustom diff-gutter-git-show-staged t
  "If non-nil, the git backend also marks staged changes.

Unstaged changes (index vs. buffer) use the usual markers.  Lines
whose changes are staged (HEAD vs. index) and unmodified since are
marked with `diff-gutter-staged-sign'; staged lines that were modified
again are marked with `diff-gutter-staged-modified-sign'.

This is ignored when `diff-gutter-git-revision' is non-nil."
  :type 'boolean)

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

(defface diff-gutter-staged
  '((((class color)) :foreground "dodger blue" :weight bold)
    (t :weight bold))
  "Face for the staged marker.")

(defface diff-gutter-staged-modified
  '((((class color)) :foreground "dark orange" :weight bold)
    (t :weight bold))
  "Face for the staged-then-modified marker.")

;;;; Hunks

(cl-defstruct (diff-gutter-hunk (:constructor diff-gutter-hunk-create)
                                (:copier nil))
  "A contiguous change, in terms of lines of the current buffer.
TYPE is one of `added', `modified', `deleted', `staged', or
`staged-modified'.  START and END are inclusive 1-based line numbers
\(equal for deletions)."
  type start end)

(defconst diff-gutter--hunk-regexp
  "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp matching a unified diff hunk header.")

(defun diff-gutter--parse-raw-hunks ()
  "Parse the unified diff (with zero context) in the current buffer.
Return a list of (OLD-START OLD-COUNT NEW-START NEW-COUNT) in order."
  (save-excursion
    (goto-char (point-min))
    (let (hunks)
      (while (re-search-forward diff-gutter--hunk-regexp nil t)
        (cl-flet ((num (group default)
                    (if (match-beginning group)
                        (string-to-number (match-string group))
                      default)))
          (push (list (num 1 0) (num 2 1) (num 3 0) (num 4 1)) hunks)))
      (nreverse hunks))))

(defun diff-gutter--raw-hunk-type (raw)
  "Return the hunk type (`added', `deleted', `modified') of RAW."
  (pcase-let ((`(,_ ,old-count ,_ ,new-count) raw))
    (cond ((zerop old-count) 'added)
          ((zerop new-count) 'deleted)
          (t 'modified))))

(defun diff-gutter--raw-hunk-new-lines (raw)
  "Return (START . END), the new-side lines marked for RAW.
Deletions are marked on the line after which lines were deleted."
  (pcase-let ((`(,_ ,_ ,new-start ,new-count) raw))
    (if (zerop new-count)
        (cons (max 1 new-start) (max 1 new-start))
      (cons new-start (+ new-start new-count -1)))))

(defun diff-gutter-parse-unified-diff ()
  "Parse the unified diff (with zero context) in the current buffer.
Return a list of `diff-gutter-hunk' objects in buffer order."
  (mapcar (lambda (raw)
            (let ((lines (diff-gutter--raw-hunk-new-lines raw)))
              (diff-gutter-hunk-create :type (diff-gutter--raw-hunk-type raw)
                                       :start (car lines)
                                       :end (cdr lines))))
          (diff-gutter--parse-raw-hunks)))

(defconst diff-gutter--type-priority
  '((staged . 1) (added . 2) (modified . 2) (deleted . 2) (staged-modified . 3))
  "Which marker wins when several apply to the same line (higher wins).")

(defun diff-gutter--combine-staged (unstaged staged)
  "Combine UNSTAGED and STAGED raw hunks into a list of hunks.

UNSTAGED are raw hunks (see `diff-gutter--parse-raw-hunks') from the
index to the buffer; STAGED are raw hunks from HEAD to the index.
Staged index lines are mapped into buffer lines through UNSTAGED.  A
staged line that falls inside an unstaged change marks that whole
change as `staged-modified'; otherwise it is marked `staged'.
Unstaged changes take precedence over `staged' markers."
  (let ((lines (make-hash-table)))
    (cl-labels ((mark (line type)
                  (let ((old (gethash line lines)))
                    (when (or (null old)
                              (> (alist-get type diff-gutter--type-priority)
                                 (alist-get old diff-gutter--type-priority)))
                      (puthash line type lines))))
                (mark-raw (raw type)
                  (let ((range (diff-gutter--raw-hunk-new-lines raw)))
                    (cl-loop for l from (car range) to (cdr range)
                             do (mark l type)))))
      (dolist (raw unstaged)
        (mark-raw raw (diff-gutter--raw-hunk-type raw)))
      ;; Walk the staged index lines in increasing order alongside the
      ;; unstaged hunks, tracking the index->buffer line offset.
      (let ((rest unstaged)
            (delta 0))
        (dolist (raw staged)
          (pcase-let* ((`(,_ ,_ ,start ,count) raw)
                       ;; A staged deletion is marked at the index line
                       ;; it follows (line 0 means the top of the file).
                       (index-lines (if (zerop count)
                                        (list start)
                                      (number-sequence start (+ start count -1)))))
            (dolist (i index-lines)
              ;; Skip unstaged hunks entirely before index line I.
              (while (and rest
                          (pcase-let ((`(,os ,oc ,_ ,_) (car rest)))
                            (if (zerop oc) (< os i) (< (+ os oc -1) i))))
                (pcase-let ((`(,_ ,oc ,_ ,nc) (pop rest)))
                  (setq delta (+ delta (- nc oc)))))
              (pcase-let ((`(,os ,oc ,_ ,_) (car rest)))
                (if (and rest (> oc 0) (<= os i))
                    ;; The staged line was changed again in the buffer.
                    (mark-raw (car rest) 'staged-modified)
                  (mark (max 1 (+ i delta)) 'staged))))))))
    ;; Collapse runs of identically-marked lines into hunks.
    (let (hunks)
      (dolist (line (sort (hash-table-keys lines) #'<))
        (let ((type (gethash line lines))
              (prev (car hunks)))
          (if (and prev
                   (eq type (diff-gutter-hunk-type prev))
                   (= line (1+ (diff-gutter-hunk-end prev))))
              (setf (diff-gutter-hunk-end prev) line)
            (push (diff-gutter-hunk-create :type type :start line :end line)
                  hunks))))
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
    ('deleted (propertize diff-gutter-deleted-sign 'face 'diff-gutter-deleted))
    ('staged (propertize diff-gutter-staged-sign 'face 'diff-gutter-staged))
    ('staged-modified (propertize diff-gutter-staged-modified-sign
                                  'face 'diff-gutter-staged-modified))))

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
       (string-width diff-gutter-deleted-sign)
       (if diff-gutter-git-show-staged
           (max (string-width diff-gutter-staged-sign)
                (string-width diff-gutter-staged-modified-sign))
         0)))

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

(defun diff-gutter-diff-against (buffer base callback &optional raw)
  "Diff the contents of BUFFER against the contents of buffer BASE.

BASE should hold the raw (undecoded) bytes of the reference version.
Asynchronously call CALLBACK with the resulting list of
`diff-gutter-hunk' objects (nil on error).  If RAW is non-nil, CALLBACK
instead receives a list of (OLD-START OLD-COUNT NEW-START NEW-COUNT).
BASE is not killed.  This is intended for use by backends."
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
                                    (if raw
                                        (diff-gutter--parse-raw-hunks)
                                      (diff-gutter-parse-unified-diff))))))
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

;; Git only computes here: it reads the repository, which may be
;; untrusted, and writes what it finds to its standard output.
(quicksand-define-profile 'diff-gutter-git
  :base 'minimal
  :read '(system program "/etc/gitconfig"
                 ;; For safe.directory.  Not all of the directory, which
                 ;; can have credentials.
                 "~/.gitconfig"
                 (env "XDG_CONFIG_HOME" "~/.config"
                      "git/config" "git/attributes"))
  :environment '("HOME" "XDG_CONFIG_HOME" "LANG=C.UTF-8"
                 "GIT_OPTIONAL_LOCKS=0" "GIT_NO_LAZY_FETCH=1")
  ;; Git opens /dev/null for reading and writing when it starts, and ends
  ;; if it cannot.  This allows opening files that exist for writing, but
  ;; not creating them; all of the sandbox's file systems are read-only.
  :bwrap '(:allow ((open (1 no-bits #o3100)) (openat (2 no-bits #o3100)))))

(defun diff-gutter--git-file-lines (file)
  "Return the non-empty lines of FILE, or nil if it cannot be read."
  (when (and (file-regular-p file) (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (split-string (buffer-string) "[\r\n]+" t))))

(defun diff-gutter--git-object-directories (objects &optional depth)
  "Return the directory OBJECTS and the alternates it borrows from.
DEPTH is the number of alternates followed to get there; like git, stop
after a few."
  (cons objects
        (when (< (or depth 0) 5)
          (cl-loop for line in (diff-gutter--git-file-lines
                                (expand-file-name "info/alternates" objects))
                   unless (string-prefix-p "#" line)
                   append (diff-gutter--git-object-directories
                           (expand-file-name line objects)
                           (1+ (or depth 0)))))))

(defun diff-gutter--git-metadata-paths (root)
  "Return the files and directories with the git metadata for ROOT.
ROOT is the top directory of a working tree.  Its .git may be a file that
refers to a directory elsewhere, for linked worktrees and submodules, and
objects may be borrowed from other repositories.  As the repository says
where these are, leave out any that would expose the home directory."
  (let* ((dot-git (expand-file-name ".git" root))
         (git-dir (if (file-directory-p dot-git)
                      dot-git
                    (when-let* ((line (car (diff-gutter--git-file-lines dot-git)))
                                ((string-prefix-p "gitdir: " line)))
                      (expand-file-name (substring line (length "gitdir: "))
                                        root))))
         (common (and git-dir
                      (expand-file-name
                       (or (car (diff-gutter--git-file-lines
                                 (expand-file-name "commondir" git-dir)))
                           ".")
                       git-dir)))
         (paths (and git-dir
                     (append (list dot-git git-dir common)
                             (diff-gutter--git-object-directories
                              (expand-file-name "objects" common))))))
    (cl-remove-if (lambda (path) (file-in-directory-p "~" path))
                  (delete-dups (mapcar #'directory-file-name paths)))))

(defun diff-gutter--git-run-sandboxed (command root callback)
  "Run the git COMMAND in the directory ROOT, in a sandbox.
Git sees only the metadata of the repository, not the working tree.
CALLBACK is as for `diff-gutter--git-run'."
  (condition-case e
      (quicksand-run
       'diff-gutter-git
       ;; The sandbox has no PATH.
       (cons (or (executable-find (car command))
                 (error "Program `%s' not found" (car command)))
             (cdr command))
       (lambda (status output _errors)
         (if (eql status 0)
             (with-temp-buffer
               (set-buffer-multibyte nil)
               (insert output)
               (funcall callback (current-buffer)))
           (funcall callback nil)))
       :read (diff-gutter--git-metadata-paths root)
       :directory root)
    (error
     (message "diff-gutter: git failed: %s" (error-message-string e))
     (funcall callback nil)
     nil)))

(defun diff-gutter--git-run-remote (command root callback)
  "Run the git COMMAND in the remote directory ROOT, without a sandbox.
CALLBACK is as for `diff-gutter--git-run'."
  (let ((default-directory root)
        (out (generate-new-buffer " *diff-gutter-git*"))
        (err (generate-new-buffer " *diff-gutter-git-stderr*")))
    (cl-flet ((cleanup ()
                (when (buffer-live-p out) (kill-buffer out))
                (when (buffer-live-p err)
                  (when-let* ((errproc (get-buffer-process err)))
                    (delete-process errproc))
                  (kill-buffer err))))
      (condition-case e
          (make-process
           :name "diff-gutter-git"
           :buffer out
           :stderr err
           :command command
           :coding 'binary
           :connection-type 'pipe
           :noquery t
           :file-handler t
           :sentinel
           (lambda (proc _event)
             (when (diff-gutter--process-done-p proc)
               (unwind-protect
                   (funcall callback
                            (and (eq (process-status proc) 'exit)
                                 (zerop (process-exit-status proc))
                                 (buffer-live-p out)
                                 out))
                 (cleanup)))))
        (error
         (cleanup)
         (message "diff-gutter: git failed: %s" (error-message-string e))
         (funcall callback nil)
         nil)))))

(defun diff-gutter--git-run (args root callback)
  "Asynchronously run git with ARGS in ROOT, the top of a working tree.
Call CALLBACK exactly once with a buffer holding git's raw output if it
succeeded, or nil otherwise.  The buffer is killed after CALLBACK
returns.

Git runs in a sandbox, by the profile `diff-gutter-git', unless ROOT is
on a remote host: sandboxes are only for programs on this one."
  (funcall (if (file-remote-p root)
               #'diff-gutter--git-run-remote
             #'diff-gutter--git-run-sandboxed)
           (append (list diff-gutter-git-program "--no-pager"
                         "--literal-pathspecs")
                   args)
           root callback))

(defun diff-gutter--git-locate (file)
  "Return (ROOT . NAME) for FILE, or nil if it is not in a working tree.
ROOT is the top directory of the working tree, and NAME the name of FILE
relative to it.  Symbolic links to directories are resolved, as git does,
but FILE itself may be one."
  (let ((directory (file-truename (file-name-directory file))))
    (when-let* ((root (locate-dominating-file directory ".git")))
      (setq root (expand-file-name root))
      (cons root (file-relative-name
                  (expand-file-name (file-name-nondirectory file) directory)
                  root)))))

(defun diff-gutter--git-diff (buffer callback)
  "Diff BUFFER against `diff-gutter-git-revision' and call CALLBACK."
  (pcase-let ((`(,root . ,name)
               (diff-gutter--git-locate (buffer-file-name buffer))))
    (diff-gutter--git-run
     (list "show" "--no-textconv"
           (concat (or diff-gutter-git-revision "") ":./" name))
     root
     (lambda (out)
       (if (and out (buffer-live-p buffer))
           (diff-gutter-diff-against buffer out callback)
         ;; Untracked file, not in the revision, etc.
         (funcall callback nil))))))

(defun diff-gutter--git-diff-staged (buffer callback)
  "Diff BUFFER, marking both unstaged and staged changes.
Runs the index-vs-buffer and HEAD-vs-index diffs in parallel and calls
CALLBACK with the combined hunks once both finish."
  (pcase-let ((`(,root . ,name)
               (diff-gutter--git-locate (buffer-file-name buffer)))
              (pending 2)
              (failed nil)
              (unstaged nil)
              (staged nil))
    (cl-flet ((finish ()
                (when (zerop (cl-decf pending))
                  (funcall callback
                           (unless failed
                             (diff-gutter--combine-staged unstaged staged))))))
      ;; Index vs. buffer (unstaged changes).
      (diff-gutter--git-run
       (list "show" "--no-textconv" (concat ":./" name))
       root
       (lambda (out)
         (if (and out (buffer-live-p buffer))
             (diff-gutter-diff-against buffer out
                                       (lambda (raw)
                                         (setq unstaged raw)
                                         (finish))
                                       'raw)
           ;; Not in the index (e.g., untracked): show nothing.
           (setq failed t)
           (finish))))
      ;; HEAD vs. index (staged changes).
      (diff-gutter--git-run
       (list "diff" "--cached" "--no-color" "--no-ext-diff" "--no-textconv"
             "-U0" "--" (concat "./" name))
       root
       (lambda (out)
         (if out
             (setq staged (with-current-buffer out
                            (diff-gutter--parse-raw-hunks)))
           (setq failed t))
         (finish))))))

;;;###autoload
(defun diff-gutter-git-backend (command &rest args)
  "The git backend for `diff-gutter-backends'.
See that variable for the meaning of COMMAND and ARGS.  Buffers are
compared against `diff-gutter-git-revision'; see also
`diff-gutter-git-show-staged'.  Git runs in a sandbox, by the profile
`diff-gutter-git'; it can be changed in `quicksand-profiles'."
  (pcase command
    ('applicable-p (diff-gutter--git-locate (car args)))
    ('diff (apply (if (and diff-gutter-git-show-staged
                           (not diff-gutter-git-revision))
                      #'diff-gutter--git-diff-staged
                    #'diff-gutter--git-diff)
                  args))))

(provide 'diff-gutter)
;;; diff-gutter.el ends here
