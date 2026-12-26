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

(ert-deftest diff-gutter-test-combine-staged ()
  ;; HEAD -> index: lines 2 and 5 modified.
  ;; index -> buffer: line 5 modified again, line 7 added after line 6.
  (should (equal (diff-gutter-test--summary
                  (diff-gutter--combine-staged '((5 1 5 1) (6 0 7 1))
                                               '((2 1 2 1) (5 1 5 1))))
                 '((staged 2 2) (staged-modified 5 5) (added 7 7))))
  ;; Staged lines are shifted by unstaged insertions/deletions above them.
  (should (equal (diff-gutter-test--summary
                  (diff-gutter--combine-staged '((0 0 1 2) (2 1 3 0))
                                               '((2 0 3 2))))
                 '((added 1 2) (deleted 3 3) (staged 4 5))))
  ;; A staged edit inside a larger unstaged change marks the whole change.
  (should (equal (diff-gutter-test--summary
                  (diff-gutter--combine-staged '((3 3 3 2)) '((4 1 4 1))))
                 '((staged-modified 3 4))))
  ;; Staged deletions: at the top of the file and after an index line.
  (should (equal (diff-gutter-test--summary
                  (diff-gutter--combine-staged nil '((1 1 0 0) (4 2 3 0))))
                 '((staged 1 1) (staged 3 3))))
  ;; Unstaged markers win over plain staged markers on the same line.
  (should (equal (diff-gutter-test--summary
                  (diff-gutter--combine-staged '((3 0 4 1)) '((3 1 3 1))))
                 '((staged 3 3) (added 4 4))))
  (should (null (diff-gutter--combine-staged nil nil))))

(defun diff-gutter-test--git (&rest args)
  "Run git with ARGS, failing the test on error."
  (should (zerop (apply #'call-process "git" nil nil nil args))))

(defun diff-gutter-test--hunks-for (file)
  "Enable the mode on FILE in a visible window and return its hunks."
  (let ((buf (find-file-noselect file)))
    (set-window-buffer (selected-window) buf)
    (with-current-buffer buf
      (diff-gutter-mode 1)
      (should (diff-gutter-test--wait
               (lambda () (diff-gutter-test--settled-p buf))))
      buf)))

(ert-deftest diff-gutter-test-git-staged ()
  (skip-unless (and (executable-find "git") (executable-find "diff")))
  (diff-gutter-test--with-repo
    ;; Stage edits to lines 2 and 5, then edit line 5 again and append.
    (with-temp-file "f.txt" (insert "1\ntwo\n3\n4\nfive\n6\n"))
    (diff-gutter-test--git "add" "f.txt")
    (with-temp-file "f.txt" (insert "1\ntwo\n3\n4\nFIVE\n6\n7\n"))
    (let ((diff-gutter-debounce-delay 0.01)
          (diff-gutter-git-show-staged t)
          (buf nil))
      (unwind-protect
          (progn
            (setq buf (diff-gutter-test--hunks-for "f.txt"))
            (with-current-buffer buf
              (should (equal (diff-gutter-test--summary diff-gutter--hunks)
                             '((staged 2 2) (staged-modified 5 5) (added 7 7))))
              ;; Unsaved edits above the staged line shift it down.
              (goto-char (point-min))
              (insert "0\n")
              (should (diff-gutter-test--wait
                       (lambda () (and (diff-gutter-test--settled-p buf)
                                       (equal (diff-gutter-test--summary
                                               diff-gutter--hunks)
                                              '((added 1 1) (staged 3 3)
                                                (staged-modified 6 6)
                                                (added 8 8))))))))
            ;; Without the option, only unstaged changes are shown.
            (with-current-buffer buf
              (let ((diff-gutter-git-show-staged nil))
                (diff-gutter-request-update)
                (should (diff-gutter-test--wait
                         (lambda () (and (diff-gutter-test--settled-p buf)
                                         (equal (diff-gutter-test--summary
                                                 diff-gutter--hunks)
                                                '((added 1 1) (modified 6 6)
                                                  (added 8 8))))))))))
        (when buf
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest diff-gutter-test-git-staged-new-file ()
  (skip-unless (and (executable-find "git") (executable-find "diff")))
  (diff-gutter-test--with-repo
    (with-temp-file "new.txt" (insert "a\nb\nc\n"))
    (diff-gutter-test--git "add" "new.txt")
    (with-temp-file "new.txt" (insert "A\nb\nc\n"))
    (let ((diff-gutter-debounce-delay 0.01)
          (diff-gutter-git-show-staged t)
          (buf nil))
      (unwind-protect
          (progn
            (setq buf (diff-gutter-test--hunks-for "new.txt"))
            (with-current-buffer buf
              (should (equal (diff-gutter-test--summary diff-gutter--hunks)
                             '((staged-modified 1 1) (staged 2 3))))))
        (when buf (kill-buffer buf))))))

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

;;;; Sandbox

(defun diff-gutter-test--check-staged (file)
  "Stage a change to line 2 of FILE, change line 5, and check the markers."
  (with-temp-file file (insert "1\ntwo\n3\n4\n5\n6\n"))
  (diff-gutter-test--git "-C" (file-name-directory (expand-file-name file))
                         "add" (file-name-nondirectory file))
  (with-temp-file file (insert "1\ntwo\n3\n4\nfive\n6\n"))
  (let* ((diff-gutter-debounce-delay 0.01)
         (buf (diff-gutter-test--hunks-for file)))
    (unwind-protect
        (should (equal (diff-gutter-test--summary
                        (buffer-local-value 'diff-gutter--hunks buf))
                       '((staged 2 2) (modified 5 5))))
      (kill-buffer buf))))

(ert-deftest diff-gutter-test-git-subdirectory ()
  (skip-unless (and (executable-find "git") (executable-find "diff")))
  (diff-gutter-test--with-repo
    (make-directory "a b/c" t)
    (copy-file "f.txt" "a b/c/\303\251 [x].txt")
    (diff-gutter-test--git "add" ".")
    (diff-gutter-test--git "commit" "-q" "-m" "more")
    (diff-gutter-test--check-staged "a b/c/\303\251 [x].txt")
    ;; By way of a symbolic link to the directory.
    (make-symbolic-link "a b/c" "link")
    (diff-gutter-test--git "reset" "-q" "--hard")
    (diff-gutter-test--check-staged "link/\303\251 [x].txt")))

(ert-deftest diff-gutter-test-git-metadata-elsewhere ()
  "Worktrees, alternates and submodules have metadata outside of the tree."
  (skip-unless (and (executable-find "git") (executable-find "diff")))
  (diff-gutter-test--with-repo
    (let ((other (file-name-as-directory
                  (make-temp-file "diff-gutter-test-other" t))))
      (unwind-protect
          (let ((worktree (concat other "worktree"))
                (shared (concat other "shared"))
                (super (concat other "super")))
            (diff-gutter-test--git "worktree" "add" "-q" "-b" "w" worktree)
            (diff-gutter-test--check-staged (concat worktree "/f.txt"))
            (diff-gutter-test--git "clone" "-q" "--shared" "." shared)
            (diff-gutter-test--check-staged (concat shared "/f.txt"))
            (diff-gutter-test--git "init" "-q" super)
            (diff-gutter-test--git "-C" super "-c" "protocol.file.allow=always"
                                   "submodule" "--quiet" "add"
                                   (expand-file-name default-directory) "sub")
            (diff-gutter-test--check-staged (concat super "/sub/f.txt")))
        (delete-directory other t)))))

(ert-deftest diff-gutter-test-git-metadata-paths-home ()
  "A repository cannot have the home directory exposed."
  (let* ((root (file-name-as-directory (make-temp-file "diff-gutter-test" t)))
         (dot-git (concat root ".git")))
    (unwind-protect
        (progn
          (with-temp-file dot-git
            (insert "gitdir: " (expand-file-name "~") "\n"))
          (should-not (cl-some (lambda (path) (file-in-directory-p "~" path))
                               (diff-gutter--git-metadata-paths root)))
          (should (member dot-git (diff-gutter--git-metadata-paths root))))
      (delete-directory root t))))

(ert-deftest diff-gutter-test-git-confined ()
  "Git sees neither the working tree nor the rest of the home directory."
  (skip-unless (and (executable-find "git")
                    (eq 'bwrap (quicksand-current-backend))
                    (executable-find "bwrap")))
  (diff-gutter-test--with-repo
    (let ((root (file-truename default-directory)))
      (cl-flet ((run (&rest args)
                  (let ((result 'pending))
                    (diff-gutter--git-run
                     args root
                     (lambda (out)
                       (setq result (and out (with-current-buffer out
                                               (buffer-string))))))
                    (should (diff-gutter-test--wait
                             (lambda () (not (eq result 'pending)))))
                    result)))
        (should (equal "1\n2\n3\n4\n5\n6\n" (run "show" ":./f.txt")))
        ;; The working tree is not there, so its files seem deleted.
        (should (equal "f.txt\n" (run "ls-files" "--deleted")))
        ;; Neither writing nor starting programs works.
        (should-not (run "config" "x.y" "z"))
        (should-not (run "-c" "alias.x=!true" "x"))))))

;;; diff-gutter-test.el ends here
