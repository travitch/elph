;;; elph-loogle-setup-test.el --- Tests of the installation of Loogle  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The parts of `elph-loogle-setup-local' that do not build Loogle:
;; the choice of the commit for a Lean version, from the history of a
;; throwaway git repository; the files of the builds; the command of
;; the local backend; and the update of `.dir-locals.el'.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-loogle)

(defmacro elph-loogle-setup-test-with-directory (var &rest body)
  "Run BODY with VAR bound to a fresh directory, deleted afterwards."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "elph-loogle" t))))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,var t))))

;;;; Versions and files

(ert-deftest elph-loogle-setup-test-toolchain-version ()
  (should (equal (elph-loogle--toolchain-version "leanprover/lean4:v4.20.0")
                 '(4 20 0)))
  (should (version-list-<
           (elph-loogle--toolchain-version "leanprover/lean4:v4.20.0-rc5")
           (elph-loogle--toolchain-version "v4.20.0")))
  (should-not (elph-loogle--toolchain-version
               "leanprover/lean4:nightly-2024-01-01"))
  (should-not (elph-loogle--toolchain-version "nomeata/lean4:for-loogle")))

(ert-deftest elph-loogle-setup-test-directory-name ()
  (should (equal (elph-loogle--toolchain-directory-name
                  "leanprover/lean4:v4.20.0")
                 "v4.20.0"))
  (should (equal (elph-loogle--toolchain-directory-name
                  "nomeata/lean4:for-loogle")
                 "nomeata-lean4-for-loogle"))
  (should (equal (elph-loogle--toolchain-directory-name "src") "src-")))

(ert-deftest elph-loogle-setup-test-program ()
  (elph-loogle-setup-test-with-directory dir
    (let* ((elph-loogle-directory (expand-file-name "loogle/" dir))
           (root (expand-file-name "project/" dir))
           (elph-loogle-program nil)
           (executable (elph-loogle--build-executable
                        "leanprover/lean4:v4.20.0")))
      (make-directory root t)
      (with-temp-file (expand-file-name "lean-toolchain" root)
        (insert "leanprover/lean4:v4.20.0\n"))
      ;; Not built: the project's own Loogle.
      (should (equal (elph-loogle--program root) '("lake" "env" "loogle")))
      ;; Built: that one.
      (make-directory (file-name-directory executable) t)
      (with-temp-file executable)
      (set-file-modes executable #o755)
      (should (equal (elph-loogle--program root)
                     (list "lake" "env" executable)))
      ;; An explicit command wins.
      (let ((elph-loogle-program '("my-loogle")))
        (should (equal (elph-loogle--program root) '("my-loogle")))))))

;;;; Choosing the commit

(defun elph-loogle-setup-test-git (directory &rest args)
  "Run git with ARGS in DIRECTORY; return its output, trimmed."
  (let ((default-directory directory)
        (process-environment
         (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@example.org"
                   "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@example.org"
                   "GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_NOSYSTEM=1")
                 process-environment)))
    (with-temp-buffer
      (unless (eql 0 (apply #'call-process "git" nil t nil args))
        (error "git %S failed: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(defun elph-loogle-setup-test-commit (directory toolchain)
  "Commit in DIRECTORY, with TOOLCHAIN as lean-toolchain if non-nil.
Return the commit."
  (if toolchain
      (with-temp-file (expand-file-name "lean-toolchain" directory)
        (insert toolchain "\n"))
    (with-temp-file (expand-file-name "other" directory)
      (insert (format "%s\n" (random)))))
  (elph-loogle-setup-test-git directory "add" "-A")
  (elph-loogle-setup-test-git directory "commit" "-q" "-m" "c")
  (elph-loogle-setup-test-git directory "rev-parse" "HEAD"))

(ert-deftest elph-loogle-setup-test-choose-revision ()
  (skip-unless (executable-find "git"))
  (elph-loogle-setup-test-with-directory dir
    (let* ((upstream (expand-file-name "upstream/" dir))
           (clone (expand-file-name "clone/" dir))
           commits)
      (make-directory upstream)
      (elph-loogle-setup-test-git upstream "init" "-q" "-b" "master")
      (push (elph-loogle-setup-test-commit upstream "leanprover/lean4:v4.1.0")
            commits)
      (push (elph-loogle-setup-test-commit upstream nil) commits)
      (push (elph-loogle-setup-test-commit upstream
                                           "leanprover/lean4:v4.3.0-rc1")
            commits)
      (push (elph-loogle-setup-test-commit upstream nil) commits)
      (push (elph-loogle-setup-test-commit
             upstream "leanprover/lean4:nightly-2024-01-01")
            commits)
      (push (elph-loogle-setup-test-commit upstream
                                           "leanprover/lean4:v4.5.0-rc1")
            commits)
      (setq commits (nreverse commits))
      (elph-loogle-setup-test-git dir "clone" "-q" upstream clone)
      (let ((history (elph-loogle--toolchain-history clone))
            (resolve (lambda (revision)
                       (and revision
                            (elph-loogle-setup-test-git clone "rev-parse"
                                                        revision)))))
        (should (equal (mapcar #'cdr history)
                       '("leanprover/lean4:v4.5.0-rc1"
                         "leanprover/lean4:nightly-2024-01-01"
                         "leanprover/lean4:v4.3.0-rc1"
                         "leanprover/lean4:v4.1.0")))
        ;; Newer than every commit: the newest.
        (should (equal (funcall resolve (elph-loogle--choose-revision
                                         history "leanprover/lean4:v4.9.0"))
                       (nth 5 commits)))
        ;; The newest commit with the newest older version.
        (should (equal (funcall resolve (elph-loogle--choose-revision
                                         history "leanprover/lean4:v4.3.0"))
                       (nth 3 commits)))
        (should (equal (funcall resolve (elph-loogle--choose-revision
                                         history "leanprover/lean4:v4.2.0"))
                       (nth 1 commits)))
        ;; Older than every commit: none.
        (should-not (elph-loogle--choose-revision
                     history "leanprover/lean4:v4.0.0"))
        ;; Other toolchains: the same, else the newest.
        (should (equal (funcall resolve
                                (elph-loogle--choose-revision
                                 history "leanprover/lean4:nightly-2024-01-01"))
                       (nth 4 commits)))
        (should (equal (elph-loogle--choose-revision history "my/lean4:fork")
                       "origin/HEAD"))))))

;;;; Directory local variables

(defun elph-loogle-setup-test-read (file)
  "Return the form in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (read (current-buffer))))

(ert-deftest elph-loogle-setup-test-dir-locals ()
  (elph-loogle-setup-test-with-directory root
    (let ((file (expand-file-name ".dir-locals.el" root)))
      ;; A new file.
      (elph-loogle--set-dir-local-backend root 'local)
      (should (equal (elph-loogle-setup-test-read file)
                     '((nil (elph-loogle-backend . local)))))
      ;; Other settings are kept; the backend is replaced.
      (with-temp-file file
        (prin1 '((nil . ((fill-column . 80) (elph-loogle-backend . web)))
                 (lean-mode . ((tab-width . 2))))
               (current-buffer)))
      (elph-loogle--set-dir-local-backend root 'local)
      (let ((alist (elph-loogle-setup-test-read file)))
        (should (equal (alist-get 'elph-loogle-backend (alist-get nil alist))
                       'local))
        (should (equal (alist-get 'fill-column (alist-get nil alist)) 80))
        (should (equal (alist-get 'lean-mode alist) '((tab-width . 2)))))
      ;; Malformed: left alone.
      (with-temp-file file (insert "42"))
      (should-error (elph-loogle--set-dir-local-backend root 'local))
      (should (equal (elph-loogle-setup-test-read file) 42)))))

(ert-deftest elph-loogle-setup-test-dir-locals-buffers ()
  (elph-loogle-setup-test-with-directory root
    (let ((inside (generate-new-buffer "inside"))
          (outside (generate-new-buffer "outside")))
      (unwind-protect
          (progn
            (with-current-buffer inside
              (setq default-directory (expand-file-name "sub/" root)))
            (with-current-buffer outside
              (setq default-directory temporary-file-directory))
            (elph-loogle--set-dir-local-backend root 'local)
            (should (eq (buffer-local-value 'elph-loogle-backend inside)
                        'local))
            (should-not (local-variable-p 'elph-loogle-backend outside)))
        (kill-buffer inside)
        (kill-buffer outside)))))

(ert-deftest elph-loogle-setup-test-backend-safe ()
  (should (safe-local-variable-p 'elph-loogle-backend 'local)))

;;; elph-loogle-setup-test.el ends here
