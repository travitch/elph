;;; elph-loogle-local-test.el --- Tests of the local Loogle backend  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The local backend against `fake-loogle.py', a script that follows
;; Loogle's interactive protocol: the ready line, one JSON line per
;; query, in order, and the failures of the process.  Also the
;; detection of a project's root module from its lakefile.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-loogle)

(defconst elph-loogle-local-test-fake
  (expand-file-name "fake-loogle.py" elph-test-directory)
  "The fake Loogle executable.")

(defmacro elph-loogle-local-test-with (env &rest body)
  "Run BODY in a fresh project using the fake Loogle, with ENV.
ENV is a list of \"VAR=VALUE\" strings added to the environment of
the process.  The project's root is bound to `root'."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (make-temp-file "elph-loogle" t)))
          (default-directory root)
          (process-environment (append ,env process-environment))
          (elph-loogle-program (list (or (executable-find "python3")
                                         "python3")
                                     "-I" elph-loogle-local-test-fake))
          (elph-loogle-module "Demo")
          (elph-loogle-extra-arguments nil)
          (elph-loogle-backend 'local)
          (elph-loogle-process-idle-time nil)
          (elph-loogle--cache nil)
          (elph-loogle--pending (make-hash-table :test #'equal)))
     (with-temp-file (expand-file-name "lean-toolchain" root)
       (insert "leanprover/lean4:v4.0.0\n"))
     (unwind-protect
         (progn ,@body)
       (elph-loogle--stop-all-locals)
       (delete-directory root t))))

(defun elph-loogle-local-test-wait (predicate &optional timeout)
  "Wait until PREDICATE returns non-nil, at most TIMEOUT seconds (5)."
  (let ((end (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun elph-loogle-local-test-local ()
  "Return the local Loogle of the current project."
  (gethash (elph-loogle--local-root) elph-loogle--locals))

(defun elph-loogle-local-test-search (query)
  "Search QUERY with the local backend; return a cons (RESULTS . CANCEL).
RESULTS is a list cell whose car accumulates the results received."
  (let* ((results (list nil))
         (cancel (elph-loogle--local-search
                  query (lambda (result)
                          (setcar results
                                  (append (car results) (list result)))))))
    (cons results cancel)))

(defun elph-loogle-local-test-names (results)
  "Return the name of the first hit, or the error, of each of RESULTS."
  (mapcar (lambda (result)
            (or (elph-loogle-result-error result)
                (elph-loogle-hit-name
                 (aref (elph-loogle-result-hits result) 0))))
          results))

;;;; The protocol

(ert-deftest elph-loogle-local-test-ready-and-answer ()
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with '("FAKE_LOOGLE_READY_DELAY=0.3")
    (let ((search (elph-loogle-local-test-search "List.map")))
      ;; Nothing is sent before the ready line.
      (let ((local (elph-loogle-local-test-local)))
        (should local)
        (should-not (elph-loogle--server-ready local))
        (should (elph-loogle--server-queued local))
        (should (equal (elph-loogle--local-status) "Loogle: indexing…"))
        (should (equal (elph-loogle-backend-status) "Loogle: indexing…")))
      (should (elph-loogle-local-test-wait (lambda () (car (car search))))))
    (should-not (elph-loogle--local-status))
    (let* ((search (elph-loogle-local-test-search "Nat.succ"))
           (_ (elph-loogle-local-test-wait (lambda () (car (car search)))))
           (result (car (car (car search))))
           (hit (aref (elph-loogle-result-hits result) 0)))
      (should (equal (elph-loogle-result-query result) "Nat.succ"))
      (should (equal (elph-loogle-hit-name hit) "Nat.succ"))
      (should (equal (elph-loogle-hit-type hit) ": Nat"))
      (should (equal (elph-loogle-hit-module hit) "Fake.Module"))
      ;; The arguments of the process.
      (should (equal (elph-loogle-hit-doc hit)
                     "--module Demo --json --interactive")))))

(ert-deftest elph-loogle-local-test-error-shape ()
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with nil
    (let ((search (elph-loogle-local-test-search "errX")))
      (should (elph-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((result (car (car (car search)))))
        (should (equal (elph-loogle-result-error result)
                       "unknown identifier 'errX'"))
        (should (equal (elph-loogle-result-suggestions result) '("\"errX\"")))
        (should-not (elph-loogle-result-failure-p result))))))

(ert-deftest elph-loogle-local-test-fifo-and-queue ()
  "One query in flight, one queued; a newer one replaces the queued."
  (skip-unless (executable-find "python3"))
  (let ((log (make-temp-file "elph-loogle-log")))
    (unwind-protect
        (elph-loogle-local-test-with (list (concat "FAKE_LOOGLE_LOG=" log))
          (let ((first (elph-loogle-local-test-search "slow:a")))
            (should (elph-loogle-local-test-wait
                     (lambda ()
                       (elph-loogle--server-in-flight
                        (elph-loogle-local-test-local)))))
            (let* ((second (elph-loogle-local-test-search "b"))
                   (third (elph-loogle-local-test-search "c")))
              ;; "b" was queued and is superseded by "c".
              (should (equal (mapcar #'elph-loogle-result-error (car (car second)))
                             '("Superseded by a newer query")))
              (should (elph-loogle-result-failure-p (car (car (car second)))))
              (should (elph-loogle-local-test-wait (lambda () (car (car third)))))
              (should (equal (elph-loogle-local-test-names (car (car first)))
                             '("slow:a")))
              (should (equal (elph-loogle-local-test-names (car (car third)))
                             '("c")))
              (should (= (length (car (car second))) 1))
              (with-temp-buffer
                (insert-file-contents log)
                (should (equal (buffer-string) "slow:a\nc\n"))))))
      (delete-file log))))

(ert-deftest elph-loogle-local-test-cancel ()
  "A cancelled query in flight has its reply discarded; a queued one
is not sent."
  (skip-unless (executable-find "python3"))
  (let ((log (make-temp-file "elph-loogle-log")))
    (unwind-protect
        (elph-loogle-local-test-with (list (concat "FAKE_LOOGLE_LOG=" log))
          (let ((first (elph-loogle-local-test-search "slow:a")))
            (should (elph-loogle-local-test-wait
                     (lambda ()
                       (elph-loogle--server-in-flight
                        (elph-loogle-local-test-local)))))
            (let ((second (elph-loogle-local-test-search "b")))
              (funcall (cdr first))
              (funcall (cdr second))
              (let ((third (elph-loogle-local-test-search "c")))
                (should (elph-loogle-local-test-wait
                         (lambda () (car (car third)))))
                ;; "slow:a"'s reply was read, not mistaken for "c"'s.
                (should (equal (elph-loogle-local-test-names (car (car third)))
                               '("c")))
                (should-not (car (car first)))
                (should-not (car (car second)))
                (with-temp-buffer
                  (insert-file-contents log)
                  (should (equal (buffer-string) "slow:a\nc\n")))))))
      (delete-file log))))

(ert-deftest elph-loogle-local-test-newlines-and-empty ()
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with nil
    (let ((search (elph-loogle-local-test-search "List.map,\n\"zip\"\n")))
      (should (elph-loogle-local-test-wait (lambda () (car (car search)))))
      (should (equal (elph-loogle-local-test-names (car (car search)))
                     '("List.map, \"zip\""))))
    ;; An empty query would make Loogle exit: it is never sent.
    (let ((search (elph-loogle-local-test-search " \n ")))
      (should (equal (elph-loogle-local-test-names (car (car search)))
                     '("Empty query")))
      (should (elph-loogle--local-live-p (elph-loogle-local-test-local))))))

;;;; Failures

(ert-deftest elph-loogle-local-test-exit-before-ready ()
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with '("FAKE_LOOGLE_FAIL=unknown module Demo")
    (let ((search (elph-loogle-local-test-search "Nat")))
      (should (elph-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((result (car (car (car search)))))
        (should (elph-loogle-result-failure-p result))
        (should (string-match-p "before it was ready"
                                (elph-loogle-result-error result)))
        (should (string-match-p "unknown module Demo"
                                (elph-loogle-result-error result))))
      (should-not (elph-loogle-local-test-local)))
    ;; Through the search core, the failure is not cached.
    (let ((results nil))
      (elph-loogle-search "Nat" (lambda (r) (push r results)))
      (should (elph-loogle-local-test-wait (lambda () results)))
      (should-not (elph-loogle-cached "Nat")))))

(ert-deftest elph-loogle-local-test-exit-mid-query-and-restart ()
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with nil
    (let ((first (elph-loogle-local-test-search "warm-up")))
      (should (elph-loogle-local-test-wait (lambda () (car (car first)))))
      (let ((process (elph-loogle--server-process
                      (elph-loogle-local-test-local))))
        (let ((crash (elph-loogle-local-test-search "crash"))
              (queued nil))
          (setq queued (elph-loogle-local-test-search "after"))
          (should (elph-loogle-local-test-wait (lambda () (car (car crash)))))
          (should (string-match-p "exited (status 2): fake crash"
                                  (elph-loogle-result-error
                                   (car (car (car crash))))))
          (should (elph-loogle-result-failure-p (car (car (car queued)))))
          (should-not (process-live-p process))))
      ;; The next search starts a new process.
      (let ((again (elph-loogle-local-test-search "again")))
        (should (elph-loogle-local-test-wait (lambda () (car (car again)))))
        (should (equal (elph-loogle-local-test-names (car (car again)))
                       '("again")))))))

(ert-deftest elph-loogle-local-test-cannot-start ()
  (elph-loogle-local-test-with nil
    (let* ((elph-loogle-program (list (expand-file-name "no-such-loogle" root)))
           (search (elph-loogle-local-test-search "Nat")))
      (should (string-match-p "Cannot start Loogle"
                              (car (elph-loogle-local-test-names
                                    (car (car search))))))
      (should-not (elph-loogle-local-test-local)))))

(ert-deftest elph-loogle-local-test-idle ()
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with nil
    (let* ((elph-loogle-process-idle-time 0.3)
           (search (elph-loogle-local-test-search "Nat")))
      (should (elph-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((process (elph-loogle--server-process
                      (elph-loogle-local-test-local))))
        (should (elph-loogle-local-test-wait
                 (lambda () (not (process-live-p process)))))
        (should-not (elph-loogle-local-test-local))))))

(ert-deftest elph-loogle-local-test-rebuild ()
  "A process is restarted when its module's .olean changes."
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with nil
    (let ((olean (expand-file-name ".lake/build/lib/lean/Demo.olean" root)))
      (make-directory (file-name-directory olean) t)
      (write-region "1" nil olean)
      (set-file-times olean (encode-time '(0 0 0 1 1 2020 nil nil t)))
      (let ((search (elph-loogle-local-test-search "Nat")))
        (should (elph-loogle-local-test-wait (lambda () (car (car search))))))
      (let ((local (elph-loogle-local-test-local)))
        (should (equal (car (elph-loogle--server-olean local)) olean))
        (elph-loogle-local-test-search "Nat")
        (should (eq (elph-loogle-local-test-local) local))
        (set-file-times olean (encode-time '(0 0 0 1 1 2021 nil nil t)))
        (let ((search (elph-loogle-local-test-search "Int")))
          (should-not (eq (elph-loogle-local-test-local) local))
          (should-not (elph-loogle--local-live-p local))
          (should (elph-loogle-local-test-wait (lambda () (car (car search))))))))))

(ert-deftest elph-loogle-local-test-restart-command ()
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with nil
    (let ((search (elph-loogle-local-test-search "Nat")))
      (should (elph-loogle-local-test-wait (lambda () (car (car search)))))
      (let ((local (elph-loogle-local-test-local)))
        (elph-loogle-restart-local)
        (should-not (elph-loogle--local-live-p local))
        (should-not (elph-loogle-local-test-local))))))

(ert-deftest elph-loogle-local-test-cache-key ()
  "Results of the local backend are cached per project root."
  (skip-unless (executable-find "python3"))
  (elph-loogle-local-test-with nil
    (let ((results nil))
      (elph-loogle-search "Nat" (lambda (r) (push r results)))
      (should (elph-loogle-local-test-wait (lambda () results)))
      (should (equal (elph-loogle-key "Nat") (list 'local root "Nat")))
      (should (elph-loogle-cached "Nat"))
      (let ((default-directory temporary-file-directory))
        (should-not (equal (elph-loogle-key "Nat")
                           (list 'local root "Nat")))))))

;;;; The root module

(defun elph-loogle-local-test-module (file text)
  "Return the root module of a project whose FILE contains TEXT."
  (let ((root (file-name-as-directory (make-temp-file "elph-loogle" t))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name file root) (insert text))
          (elph-loogle-root-module root))
      (delete-directory root t))))

(ert-deftest elph-loogle-local-test-module-toml ()
  (should (equal (elph-loogle-local-test-module
                  "lakefile.toml"
                  "name = \"demo\"\ndefaultTargets = [\"Demo\"]\n\n[[require]]\nname = \"mathlib\"\n\n[[lean_lib]]\nname = \"Aux\"\n\n[[lean_lib]]\nname = \"Demo\"\n")
                 "Demo"))
  ;; A default target that is not a library (an executable).
  (should (equal (elph-loogle-local-test-module
                  "lakefile.toml"
                  "name = \"demo\"\ndefaultTargets = ['demo']\n\n[[lean_lib]]\nname = 'Demo'\n\n[[lean_exe]]\nname = \"demo\"\n")
                 "Demo"))
  (should-not (elph-loogle-local-test-module
               "lakefile.toml" "name = \"demo\"\n[[lean_exe]]\nname = \"demo\"\n")))

(ert-deftest elph-loogle-local-test-module-lean ()
  (should (equal (elph-loogle-local-test-module
                  "lakefile.lean"
                  "import Lake\nopen Lake DSL\n\npackage demo\n\nlean_lib Aux\n\n@[default_target]\nlean_lib «Demo» where\n  -- options\n")
                 "Demo"))
  (should (equal (elph-loogle-local-test-module
                  "lakefile.lean"
                  "import Lake\nopen Lake DSL\npackage demo\nlean_lib Demo.Core where\n@[default_target]\nlean_exe demo\n")
                 "Demo.Core"))
  (let ((elph-loogle-module nil))
    (let ((root (file-name-as-directory (make-temp-file "elph-loogle" t))))
      (unwind-protect
          (should (equal (elph-loogle--local-module root) "Mathlib"))
        (delete-directory root t)))))

(provide 'elph-loogle-local-test)
;;; elph-loogle-local-test.el ends here
