;;; diff-gutter-test.el --- Tests for diff-gutter -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'diff-gutter)

(defun diff-gutter-test--summary (hunks)
  "Convert HUNKS to a list of (TYPE START END) for comparison."
  (mapcar (lambda (h) (list (diff-gutter-hunk-type h)
                            (diff-gutter-hunk-start h)
                            (diff-gutter-hunk-end h)))
          hunks))

(ert-deftest diff-gutter-test-parse ()
  (with-temp-buffer
    (insert "--- a\n+++ b\n"
            "@@ -0,0 +1,2 @@\n+x\n+y\n"
            "@@ -5 +7 @@\n-a\n+b\n"
            "@@ -9,2 +10,0 @@\n-c\n-d\n"
            "@@ -1 +0,0 @@\n-e\n")
    (should (equal (diff-gutter-test--summary (diff-gutter-parse-unified-diff))
                   '((added 1 2) (modified 7 7) (deleted 10 10) (deleted 1 1))))))

(defmacro diff-gutter-test--with-repo (&rest body)
  "Run BODY with `default-directory' bound to a fresh git repository."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "diff-gutter-test" t)))
          (default-directory dir))
     (unwind-protect
         (progn
           (call-process "git" nil nil nil "init" "-q")
           (call-process "git" nil nil nil "config" "user.email" "t@example.com")
           (call-process "git" nil nil nil "config" "user.name" "t")
           (with-temp-file "f.txt" (insert "1\n2\n3\n4\n5\n6\n"))
           (call-process "git" nil nil nil "add" "f.txt")
           (call-process "git" nil nil nil "commit" "-q" "-m" "init")
           ,@body)
       (delete-directory dir t))))

(defun diff-gutter-test--wait (pred)
  "Wait up to 5 seconds for PRED to return non-nil."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun diff-gutter-test--settled-p (buffer)
  "Return non-nil if BUFFER has no pending work."
  (with-current-buffer buffer
    (not (or diff-gutter--dirty diff-gutter--in-flight diff-gutter--timer))))

(ert-deftest diff-gutter-test-git-end-to-end ()
  (skip-unless (and (executable-find "git") (executable-find "diff")))
  (diff-gutter-test--with-repo
    (let ((diff-gutter-debounce-delay 0.01)
          (buf (find-file-noselect "f.txt")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) buf)
            (with-current-buffer buf
              (diff-gutter-mode 1)
              (should (diff-gutter-test--wait
                       (lambda () (diff-gutter-test--settled-p buf))))
              (should (null diff-gutter--hunks))
              ;; Modify line 2, delete line 4, add a line at the end.
              (goto-char (point-min))
              (forward-line 1)
              (delete-region (point) (line-end-position))
              (insert "two")
              (forward-line 2)
              (delete-region (point) (progn (forward-line 1) (point)))
              (goto-char (point-max))
              (insert "7\n")
              (should (diff-gutter-test--wait
                       (lambda () (and (diff-gutter-test--settled-p buf)
                                       diff-gutter--hunks))))
              (should (equal (diff-gutter-test--summary diff-gutter--hunks)
                             '((modified 2 2) (deleted 3 3) (added 6 6))))
              (should (= 3 (length (overlays-in (point-min) (point-max)))))
              (diff-gutter-mode -1)
              (should (null (overlays-in (point-min) (point-max))))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(ert-deftest diff-gutter-test-hidden-buffers-wait ()
  (skip-unless (and (executable-find "git") (executable-find "diff")))
  (diff-gutter-test--with-repo
    (let ((diff-gutter-debounce-delay 0.01)
          (buf (find-file-noselect "f.txt")))
      (unwind-protect
          (with-current-buffer buf
            (diff-gutter-mode 1)
            (goto-char (point-max))
            (insert "7\n")
            (diff-gutter-request-update-file (buffer-file-name))
            ;; Not visible: stays dirty, nothing runs.
            (accept-process-output nil 0.2)
            (should diff-gutter--dirty)
            (should-not diff-gutter--in-flight)
            (should-not diff-gutter--hunks)
            ;; Displaying the buffer processes the pending request.
            (set-window-buffer (selected-window) buf)
            (run-hook-with-args 'window-buffer-change-functions (selected-window))
            (should (diff-gutter-test--wait
                     (lambda () (and (diff-gutter-test--settled-p buf)
                                     diff-gutter--hunks))))
            (should (equal (diff-gutter-test--summary diff-gutter--hunks)
                           '((added 7 7)))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(ert-deftest diff-gutter-test-untracked ()
  (skip-unless (and (executable-find "git") (executable-find "diff")))
  (diff-gutter-test--with-repo
    (with-temp-file "new.txt" (insert "a\n"))
    (let ((diff-gutter-debounce-delay 0.01)
          (buf (find-file-noselect "new.txt")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) buf)
            (with-current-buffer buf
              (diff-gutter-mode 1)
              (should (diff-gutter-test--wait
                       (lambda () (diff-gutter-test--settled-p buf))))
              (should (null diff-gutter--hunks))))
        (kill-buffer buf)))))

;;; diff-gutter-test.el ends here
