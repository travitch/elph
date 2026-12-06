;;; nael-loogle-local-test.el --- Tests of the local Loogle backend  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The local backend against `fake-loogle.py', a script that follows
;; Loogle's interactive protocol: the ready line, one JSON line per
;; query, in order, and the failures of the process.  Also the
;; detection of a project's root module from its lakefile.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-loogle)

(defconst nael-loogle-local-test-fake
  (expand-file-name "fake-loogle.py" nael-test-directory)
  "The fake Loogle executable.")

(defmacro nael-loogle-local-test-with (env &rest body)
  "Run BODY in a fresh project using the fake Loogle, with ENV.
ENV is a list of \"VAR=VALUE\" strings added to the environment of
the process.  The project's root is bound to `root'."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (make-temp-file "nael-loogle" t)))
          (default-directory root)
          (process-environment (append ,env process-environment))
          (nael-loogle-program (list (or (executable-find "python3")
                                         "python3")
                                     "-I" nael-loogle-local-test-fake))
          (nael-loogle-module "Demo")
          (nael-loogle-extra-arguments nil)
          (nael-loogle-backend 'local)
          (nael-loogle-process-idle-time nil)
          (nael-loogle--cache nil)
          (nael-loogle--pending (make-hash-table :test #'equal)))
     (with-temp-file (expand-file-name "lean-toolchain" root)
       (insert "leanprover/lean4:v4.0.0\n"))
     (unwind-protect
         (progn ,@body)
       (nael-loogle--stop-all-locals)
       (delete-directory root t))))

(defun nael-loogle-local-test-wait (predicate &optional timeout)
  "Wait until PREDICATE returns non-nil, at most TIMEOUT seconds (5)."
  (let ((end (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun nael-loogle-local-test-local ()
  "Return the local Loogle of the current project."
  (gethash (nael-loogle--local-root) nael-loogle--locals))

(defun nael-loogle-local-test-search (query)
  "Search QUERY with the local backend; return a cons (RESULTS . CANCEL).
RESULTS is a list cell whose car accumulates the results received."
  (let* ((results (list nil))
         (cancel (nael-loogle--local-search
                  query (lambda (result)
                          (setcar results
                                  (append (car results) (list result)))))))
    (cons results cancel)))

(defun nael-loogle-local-test-names (results)
  "Return the name of the first hit, or the error, of each of RESULTS."
  (mapcar (lambda (result)
            (or (nael-loogle-result-error result)
                (nael-loogle-hit-name
                 (aref (nael-loogle-result-hits result) 0))))
          results))

;;;; The protocol

(ert-deftest nael-loogle-local-test-ready-and-answer ()
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with '("FAKE_LOOGLE_READY_DELAY=0.3")
    (let ((search (nael-loogle-local-test-search "List.map")))
      ;; Nothing is sent before the ready line.
      (let ((local (nael-loogle-local-test-local)))
        (should local)
        (should-not (nael-loogle--server-ready local))
        (should (nael-loogle--server-queued local))
        (should (equal (nael-loogle--local-status) "Loogle: indexing…"))
        (should (equal (nael-loogle-backend-status) "Loogle: indexing…")))
      (should (nael-loogle-local-test-wait (lambda () (car (car search))))))
    (should-not (nael-loogle--local-status))
    (let* ((search (nael-loogle-local-test-search "Nat.succ"))
           (_ (nael-loogle-local-test-wait (lambda () (car (car search)))))
           (result (car (car (car search))))
           (hit (aref (nael-loogle-result-hits result) 0)))
      (should (equal (nael-loogle-result-query result) "Nat.succ"))
      (should (equal (nael-loogle-hit-name hit) "Nat.succ"))
      (should (equal (nael-loogle-hit-type hit) ": Nat"))
      (should (equal (nael-loogle-hit-module hit) "Fake.Module"))
      ;; The arguments of the process.
      (should (equal (nael-loogle-hit-doc hit)
                     "--module Demo --json --interactive")))))

(ert-deftest nael-loogle-local-test-error-shape ()
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with nil
    (let ((search (nael-loogle-local-test-search "errX")))
      (should (nael-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((result (car (car (car search)))))
        (should (equal (nael-loogle-result-error result)
                       "unknown identifier 'errX'"))
        (should (equal (nael-loogle-result-suggestions result) '("\"errX\"")))
        (should-not (nael-loogle-result-failure-p result))))))

(ert-deftest nael-loogle-local-test-fifo-and-queue ()
  "One query in flight, one queued; a newer one replaces the queued."
  (skip-unless (executable-find "python3"))
  (let ((log (make-temp-file "nael-loogle-log")))
    (unwind-protect
        (nael-loogle-local-test-with (list (concat "FAKE_LOOGLE_LOG=" log))
          (let ((first (nael-loogle-local-test-search "slow:a")))
            (should (nael-loogle-local-test-wait
                     (lambda ()
                       (nael-loogle--server-in-flight
                        (nael-loogle-local-test-local)))))
            (let* ((second (nael-loogle-local-test-search "b"))
                   (third (nael-loogle-local-test-search "c")))
              ;; "b" was queued and is superseded by "c".
              (should (equal (mapcar #'nael-loogle-result-error (car (car second)))
                             '("Superseded by a newer query")))
              (should (nael-loogle-result-failure-p (car (car (car second)))))
              (should (nael-loogle-local-test-wait (lambda () (car (car third)))))
              (should (equal (nael-loogle-local-test-names (car (car first)))
                             '("slow:a")))
              (should (equal (nael-loogle-local-test-names (car (car third)))
                             '("c")))
              (should (= (length (car (car second))) 1))
              (with-temp-buffer
                (insert-file-contents log)
                (should (equal (buffer-string) "slow:a\nc\n"))))))
      (delete-file log))))

(ert-deftest nael-loogle-local-test-cancel ()
  "A cancelled query in flight has its reply discarded; a queued one
is not sent."
  (skip-unless (executable-find "python3"))
  (let ((log (make-temp-file "nael-loogle-log")))
    (unwind-protect
        (nael-loogle-local-test-with (list (concat "FAKE_LOOGLE_LOG=" log))
          (let ((first (nael-loogle-local-test-search "slow:a")))
            (should (nael-loogle-local-test-wait
                     (lambda ()
                       (nael-loogle--server-in-flight
                        (nael-loogle-local-test-local)))))
            (let ((second (nael-loogle-local-test-search "b")))
              (funcall (cdr first))
              (funcall (cdr second))
              (let ((third (nael-loogle-local-test-search "c")))
                (should (nael-loogle-local-test-wait
                         (lambda () (car (car third)))))
                ;; "slow:a"'s reply was read, not mistaken for "c"'s.
                (should (equal (nael-loogle-local-test-names (car (car third)))
                               '("c")))
                (should-not (car (car first)))
                (should-not (car (car second)))
                (with-temp-buffer
                  (insert-file-contents log)
                  (should (equal (buffer-string) "slow:a\nc\n")))))))
      (delete-file log))))

(ert-deftest nael-loogle-local-test-newlines-and-empty ()
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with nil
    (let ((search (nael-loogle-local-test-search "List.map,\n\"zip\"\n")))
      (should (nael-loogle-local-test-wait (lambda () (car (car search)))))
      (should (equal (nael-loogle-local-test-names (car (car search)))
                     '("List.map, \"zip\""))))
    ;; An empty query would make Loogle exit: it is never sent.
    (let ((search (nael-loogle-local-test-search " \n ")))
      (should (equal (nael-loogle-local-test-names (car (car search)))
                     '("Empty query")))
      (should (nael-loogle--local-live-p (nael-loogle-local-test-local))))))

;;;; Failures

(ert-deftest nael-loogle-local-test-exit-before-ready ()
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with '("FAKE_LOOGLE_FAIL=unknown module Demo")
    (let ((search (nael-loogle-local-test-search "Nat")))
      (should (nael-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((result (car (car (car search)))))
        (should (nael-loogle-result-failure-p result))
        (should (string-match-p "before it was ready"
                                (nael-loogle-result-error result)))
        (should (string-match-p "unknown module Demo"
                                (nael-loogle-result-error result))))
      (should-not (nael-loogle-local-test-local)))
    ;; Through the search core, the failure is not cached.
    (let ((results nil))
      (nael-loogle-search "Nat" (lambda (r) (push r results)))
      (should (nael-loogle-local-test-wait (lambda () results)))
      (should-not (nael-loogle-cached "Nat")))))

(ert-deftest nael-loogle-local-test-exit-mid-query-and-restart ()
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with nil
    (let ((first (nael-loogle-local-test-search "warm-up")))
      (should (nael-loogle-local-test-wait (lambda () (car (car first)))))
      (let ((process (nael-loogle--server-process
                      (nael-loogle-local-test-local))))
        (let ((crash (nael-loogle-local-test-search "crash"))
              (queued nil))
          (setq queued (nael-loogle-local-test-search "after"))
          (should (nael-loogle-local-test-wait (lambda () (car (car crash)))))
          (should (string-match-p "exited (status 2): fake crash"
                                  (nael-loogle-result-error
                                   (car (car (car crash))))))
          (should (nael-loogle-result-failure-p (car (car (car queued)))))
          (should-not (process-live-p process))))
      ;; The next search starts a new process.
      (let ((again (nael-loogle-local-test-search "again")))
        (should (nael-loogle-local-test-wait (lambda () (car (car again)))))
        (should (equal (nael-loogle-local-test-names (car (car again)))
                       '("again")))))))

(ert-deftest nael-loogle-local-test-cannot-start ()
  (nael-loogle-local-test-with nil
    (let* ((nael-loogle-program (list (expand-file-name "no-such-loogle" root)))
           (search (nael-loogle-local-test-search "Nat")))
      (should (string-match-p "Cannot start Loogle"
                              (car (nael-loogle-local-test-names
                                    (car (car search))))))
      (should-not (nael-loogle-local-test-local)))))

(ert-deftest nael-loogle-local-test-idle ()
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with nil
    (let* ((nael-loogle-process-idle-time 0.3)
           (search (nael-loogle-local-test-search "Nat")))
      (should (nael-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((process (nael-loogle--server-process
                      (nael-loogle-local-test-local))))
        (should (nael-loogle-local-test-wait
                 (lambda () (not (process-live-p process)))))
        (should-not (nael-loogle-local-test-local))))))

(ert-deftest nael-loogle-local-test-rebuild ()
  "A process is restarted when its module's .olean changes."
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with nil
    (let ((olean (expand-file-name ".lake/build/lib/lean/Demo.olean" root)))
      (make-directory (file-name-directory olean) t)
      (write-region "1" nil olean)
      (set-file-times olean (encode-time '(0 0 0 1 1 2020 nil nil t)))
      (let ((search (nael-loogle-local-test-search "Nat")))
        (should (nael-loogle-local-test-wait (lambda () (car (car search))))))
      (let ((local (nael-loogle-local-test-local)))
        (should (equal (car (nael-loogle--server-olean local)) olean))
        (nael-loogle-local-test-search "Nat")
        (should (eq (nael-loogle-local-test-local) local))
        (set-file-times olean (encode-time '(0 0 0 1 1 2021 nil nil t)))
        (let ((search (nael-loogle-local-test-search "Int")))
          (should-not (eq (nael-loogle-local-test-local) local))
          (should-not (nael-loogle--local-live-p local))
          (should (nael-loogle-local-test-wait (lambda () (car (car search))))))))))

(ert-deftest nael-loogle-local-test-restart-command ()
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with nil
    (let ((search (nael-loogle-local-test-search "Nat")))
      (should (nael-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((local (nael-loogle-local-test-local)))
        (nael-loogle-restart-local)
        (should-not (nael-loogle--local-live-p local))
        (should-not (nael-loogle-local-test-local))))))

(ert-deftest nael-loogle-local-test-cache-key ()
  "Results of the local backend are cached per project root."
  (skip-unless (executable-find "python3"))
  (nael-loogle-local-test-with nil
    (let ((results nil))
      (nael-loogle-search "Nat" (lambda (r) (push r results)))
      (should (nael-loogle-local-test-wait (lambda () results)))
      (should (equal (nael-loogle-key "Nat") (list 'local root "Nat")))
      (should (nael-loogle-cached "Nat"))
      (let ((default-directory temporary-file-directory))
        (should-not (equal (nael-loogle-key "Nat")
                           (list 'local root "Nat")))))))

;;;; The root module

(defun nael-loogle-local-test-module (file text)
  "Return the root module of a project whose FILE contains TEXT."
  (let ((root (file-name-as-directory (make-temp-file "nael-loogle" t))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name file root) (insert text))
          (nael-loogle-root-module root))
      (delete-directory root t))))

(ert-deftest nael-loogle-local-test-module-toml ()
  (should (equal (nael-loogle-local-test-module
                  "lakefile.toml"
                  "name = \"demo\"\ndefaultTargets = [\"Demo\"]\n\n[[require]]\nname = \"mathlib\"\n\n[[lean_lib]]\nname = \"Aux\"\n\n[[lean_lib]]\nname = \"Demo\"\n")
                 "Demo"))
  ;; A default target that is not a library (an executable).
  (should (equal (nael-loogle-local-test-module
                  "lakefile.toml"
                  "name = \"demo\"\ndefaultTargets = ['demo']\n\n[[lean_lib]]\nname = 'Demo'\n\n[[lean_exe]]\nname = \"demo\"\n")
                 "Demo"))
  (should-not (nael-loogle-local-test-module
               "lakefile.toml" "name = \"demo\"\n[[lean_exe]]\nname = \"demo\"\n")))

(ert-deftest nael-loogle-local-test-module-lean ()
  (should (equal (nael-loogle-local-test-module
                  "lakefile.lean"
                  "import Lake\nopen Lake DSL\n\npackage demo\n\nlean_lib Aux\n\n@[default_target]\nlean_lib «Demo» where\n  -- options\n")
                 "Demo"))
  (should (equal (nael-loogle-local-test-module
                  "lakefile.lean"
                  "import Lake\nopen Lake DSL\npackage demo\nlean_lib Demo.Core where\n@[default_target]\nlean_exe demo\n")
                 "Demo.Core"))
  (let ((nael-loogle-module nil))
    (let ((root (file-name-as-directory (make-temp-file "nael-loogle" t))))
      (unwind-protect
          (should (equal (nael-loogle--local-module root) "Mathlib"))
        (delete-directory root t)))))

(provide 'nael-loogle-local-test)
;;; nael-loogle-local-test.el ends here
