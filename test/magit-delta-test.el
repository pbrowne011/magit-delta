;;; magit-delta-test.el --- Tests for magit-delta -*- lexical-binding: t; -*-

;; Run with the load path set up for magit and magit-delta, e.g.
;;   emacs -Q --batch -l init.el -l test/magit-delta-test.el \
;;     -f ert-run-tests-batch-and-exit
;; Requires git and delta in PATH.

;;; Code:
(require 'ert)
(require 'magit)
(require 'magit-delta)
(require 'cl-lib)

(defconst magit-delta-test--delta-config
  "[delta]
    line-numbers = true
    tabs = 8
    max-line-length = 100
    hunk-header-style = omit
"
  "Delta settings that change the text of a diff, if not overridden.")

(defun magit-delta-test--git (dir &rest args)
  (let ((default-directory dir))
    (unless (zerop (apply #'call-process "git" nil nil nil args))
      (error "git %S failed" args))))

(defun magit-delta-test--line (i tag)
  "Return line number I of a test file; TAG marks the lines that change."
  (cond ((= i 10) (format "line %d\tcontains\ta tab %s\n" i tag))
        ((= i 20) (format "line %d %s %s\n" i tag (make-string 150 ?x)))
        (t (format "line %d %s\n" i tag))))

(defun magit-delta-test--write (dir name nlines changed tag)
  "Write NLINES lines to DIR/NAME.
Lines whose number satisfies the predicate CHANGED carry TAG."
  (with-temp-file (expand-file-name name dir)
    (dotimes (i nlines)
      (insert (magit-delta-test--line
               (1+ i) (if (funcall changed (1+ i)) tag "same"))))))

(defmacro magit-delta-test--with-repo (names nlines changed &rest body)
  "Run BODY in a repo where each of NAMES has NLINES lines.
The lines for which the predicate CHANGED is true are modified but
not staged.  `magit-delta-delta-args' point delta at a config that
turns on every setting that changes text, whatever the user has."
  (declare (indent 3))
  `(progn
     (skip-unless (executable-find "delta"))
     (let* ((dir (file-name-as-directory (make-temp-file "magit-delta-test" t)))
            (default-directory dir)
            (process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null"
                                           "GIT_CONFIG_SYSTEM=/dev/null"
                                           "GIT_AUTHOR_NAME=t"
                                           "GIT_AUTHOR_EMAIL=t@t"
                                           "GIT_COMMITTER_NAME=t"
                                           "GIT_COMMITTER_EMAIL=t@t")
                                         process-environment))
            (config (expand-file-name "delta.gitconfig" dir))
            (magit-delta-delta-args `("--true-color" "never" "--color-only"
                                      "--config" ,config)))
       (unwind-protect
           (progn
             (with-temp-file config (insert magit-delta-test--delta-config))
             (magit-delta-test--git dir "init" "-q" "-b" "main")
             (dolist (n ,names)
               (magit-delta-test--write dir n ,nlines #'ignore "old"))
             (magit-delta-test--git dir "add" ".")
             (magit-delta-test--git dir "commit" "-qm" "base")
             (dolist (n ,names)
               (magit-delta-test--write dir n ,nlines ,changed "new"))
             ,@body)
         (delete-directory dir t)))))

(defun magit-delta-test--render (dir with-delta)
  "Return (TEXT . OVERLAY-COUNT) of the status buffer for DIR."
  (let ((default-directory dir)
        (buf (magit-status-setup-buffer dir)))
    (with-current-buffer buf
      (magit-delta-mode (if with-delta 1 -1))
      (magit-refresh-buffer)
      (prog1 (cons (buffer-substring-no-properties (point-min) (point-max))
                   (length (overlays-in (point-min) (point-max))))
        (magit-delta-mode -1)
        (kill-buffer buf)))))

(ert-deftest magit-delta-test-washes-hunks-past-line-1000 ()
  "Delta must not change what Magit sees, even for line numbers >= 1000."
  (magit-delta-test--with-repo '("a.txt" "b.txt" "c.txt") 1200
                               (lambda (i) (= 3 (% i 7)))
                               (let ((off (magit-delta-test--render dir nil))
                                     (on (magit-delta-test--render dir t)))
                                 (should (equal (car off) (car on)))
                                 (should (> (cdr on) 100)))))

(ert-deftest magit-delta-test-stages-a-single-hunk ()
  "Staging the first hunk stages exactly that hunk."
  (magit-delta-test--with-repo '("a.txt") 1200
                               (lambda (i) (memq i '(5 1100)))
                               (let ((buf (magit-status-setup-buffer dir)))
                                 (with-current-buffer buf
                                   (magit-delta-mode 1)
                                   (magit-refresh-buffer)
                                   (goto-char (point-min))
                                   (re-search-forward "^modified +a.txt")
                                   (magit-section-show (magit-current-section))
                                   (re-search-forward "^@@ ")
                                   (should (magit-hunk-section-p (magit-current-section)))
                                   (magit-stage)
                                   (magit-delta-mode -1)
                                   (kill-buffer buf)))
                               (let* ((default-directory dir)
                                      (staged (shell-command-to-string "git diff --cached -U0"))
                                      (unstaged (shell-command-to-string "git diff -U0")))
                                 (should (string-match-p "^\\+line 5 new$" staged))
                                 (should-not (string-match-p "^\\+line 1100 new$" staged))
                                 (should (string-match-p "^\\+line 1100 new$" unstaged))
                                 (should-not (string-match-p "^\\+line 5 new$" unstaged)))))

(provide 'magit-delta-test)
;;; magit-delta-test.el ends here
