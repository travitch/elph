;;; elph-rpc-test.el --- Tests of ELPH's Lean RPC layer  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Sessions, calls, cancellation, reconnection and the release of RPC
;; references, against a fake transport that records what it is asked
;; to send and lets each test answer requests by hand.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'seq)
(require 'elph-rpc)

;;;; References

(ert-deftest elph-rpc-test-collect-refs ()
  (should (equal (length (elph-rpc-collect-refs (list :goals elph-test-goals))) 13))
  ;; Each occurrence counts, since the server counts each one it sends.
  (should (equal (elph-rpc-collect-refs
                  (list :a (vector (elph-test-ref 1) (elph-test-ref 1))))
                 (list (elph-test-ref 1) (elph-test-ref 1)))))

(ert-deftest elph-rpc-test-strip-refs ()
  (should (equal (elph-rpc-strip-refs (list :a (elph-test-ref 1) :b [1 "x"]))
                 '(:a :rpcref :b [1 "x"])))
  (should (equal (elph-rpc-strip-refs (list :goals elph-test-goals))
                 (elph-rpc-strip-refs
                  (list :goals (elph-rpc-strip-refs elph-test-goals))))))

;;;; Sessions and calls

(ert-deftest elph-rpc-test-session-sharing ()
  "Concurrent first calls share one connect request."
  (elph-rpc-test-with-source
    (elph-rpc-call "M" #'identity #'ignore)
    (elph-rpc-call "M" '(:x 1) #'ignore)
    (should (equal (elph-rpc-test-pending-methods) '("$/lean/rpc/connect")))
    (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "42"))
    (should (equal (elph-rpc-test-pending-methods)
                   '("$/lean/rpc/call" "$/lean/rpc/call")))
    (should (equal (elph-rpc-test-pending-param 0 :sessionId) "42"))
    (should (equal (elph-rpc-test-pending-param 0 :method) "M"))
    (should (equal (elph-rpc-test-pending-param 0 :position)
                   '(:line 0 :character 0)))
    ;; A function as PARAMS receives the position parameters.
    (should (equal (elph-rpc-test-pending-param 0 :params)
                   '(:textDocument (:uri "file:///test.lean")
                     :position (:line 0 :character 0))))
    (should (equal (elph-rpc-test-pending-param 1 :params) '(:x 1)))))

(ert-deftest elph-rpc-test-release ()
  "References are released in one batch once no owner remains."
  (elph-rpc-test-with-source
    (let (r1 r2)
      (elph-rpc-call "M" #'identity (lambda (s p) (setq r1 (list s p))))
      (elph-rpc-call "M" #'identity (lambda (s p) (setq r2 (list s p))))
      (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "42"))
      (elph-rpc-test-answer "$/lean/rpc/call"
                            (list :a (elph-test-ref 1)
                                  :b (vector (elph-test-ref 2) (elph-test-ref 1))))
      (elph-rpc-test-answer "$/lean/rpc/call" (list :c (elph-test-ref 3)))
      (should (eq (car r1) 'ok))
      (let ((res (cadr r1)))
        (should (equal (elph-rpc-result-refs res)
                       (list (elph-test-ref 1) (elph-test-ref 2) (elph-test-ref 1))))
        (elph-rpc-retain res)
        (elph-rpc-dispose res)
        (should-not (elph-rpc-test-notifications "$/lean/rpc/release"))
        (elph-rpc-dispose res)
        (elph-rpc-dispose (cadr r2))
        ;; Disposing once too often is harmless.
        (elph-rpc-dispose res)
        (elph-rpc-flush-releases)
        (let ((releases (elph-rpc-test-notifications "$/lean/rpc/release")))
          (should (= 1 (length releases)))
          (should (equal (plist-get (nth 2 (car releases)) :refs)
                         (vector (elph-test-ref 1) (elph-test-ref 2)
                                 (elph-test-ref 1) (elph-test-ref 3))))
          (should (equal (plist-get (nth 2 (car releases)) :sessionId) "42")))))))

(ert-deftest elph-rpc-test-keep-alive ()
  "Live sessions are kept alive; dead connections drop their sessions."
  (elph-rpc-test-with-source
    (elph-rpc-call "M" #'identity #'ignore)
    (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "42"))
    (elph-rpc--keep-alive)
    (should (elph-rpc-test-notifications "$/lean/rpc/keepAlive"))
    (setq elph-rpc-test-live nil)
    (elph-rpc--keep-alive)
    (should (null elph-rpc--sessions))
    (should (null elph-rpc--keep-alive-timer))))

(ert-deftest elph-rpc-test-cancel ()
  "Cancelled calls never deliver, and late results are released."
  (elph-rpc-test-with-source
    (let ((delivered 0))
      ;; Cancelled while connecting: the call is never sent.
      (funcall (elph-rpc-call "M" #'identity (lambda (&rest _) (cl-incf delivered))))
      (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "7"))
      (should (null elph-rpc-test-pending))
      ;; Cancelled while in flight: the request is cancelled.
      (let ((cancel (elph-rpc-call "M" #'identity
                                   (lambda (&rest _) (cl-incf delivered)))))
        (should (equal (elph-rpc-test-pending-methods) '("$/lean/rpc/call")))
        (let ((pending (car elph-rpc-test-pending)))
          (funcall cancel)
          (should (member '(cancel "$/lean/rpc/call") elph-rpc-test-log))
          ;; The server answers anyway.
          (funcall (nth 2 pending) (list :x (elph-test-ref 5)))
          (elph-rpc-flush-releases)
          (should (equal (plist-get (nth 2 (car (elph-rpc-test-notifications
                                                 "$/lean/rpc/release")))
                                    :refs)
                         (vector (elph-test-ref 5))))))
      (should (= delivered 0)))))

(ert-deftest elph-rpc-test-reconnect ()
  "A lost session is reconnected and the call retried once."
  (elph-rpc-test-with-source
    (let (r)
      (elph-rpc-call "M" #'identity (lambda (s p) (setq r (list s p))))
      (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
      (elph-rpc-test-answer "$/lean/rpc/call" nil
                            '(:code -32900 :message "Outdated RPC session"))
      (should (equal (elph-rpc-test-pending-methods) '("$/lean/rpc/connect")))
      (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "2"))
      (should (equal (elph-rpc-test-pending-param 0 :sessionId) "2"))
      (elph-rpc-test-answer "$/lean/rpc/call" nil
                            '(:code -32900 :message "Outdated RPC session"))
      (should (eq (car r) 'error))
      (should (= -32900 (plist-get (cadr r) :code))))))

(ert-deftest elph-rpc-test-connect-error ()
  "A failed connect fails the call and forgets the session."
  (elph-rpc-test-with-source
    (let (r)
      (elph-rpc-call "M" #'identity (lambda (s p) (setq r (list s p))))
      (elph-rpc-test-answer "$/lean/rpc/connect" nil
                            '(:code -32801 :message "closed file"))
      (should (equal r '(error (:code -32801 :message "closed file"))))
      (should (null elph-rpc--sessions)))))

(ert-deftest elph-rpc-test-kill-buffer ()
  "Killing a buffer drops its sessions."
  (elph-rpc-test-with-source
    (elph-rpc-call "M" #'identity #'ignore)
    (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "3"))
    (should elph-rpc--sessions)
    (kill-buffer elph-rpc-test-buffer)
    (should (null elph-rpc--sessions))))

(ert-deftest elph-rpc-test-no-transport ()
  "Without a language server, calls fail at once."
  (with-temp-buffer
    (let (r)
      (should (null (elph-rpc-call "M" nil (lambda (s p) (setq r (list s p))))))
      (should (equal r '(error "no language server"))))))

;;;; Dependent results

(ert-deftest elph-rpc-test-adopt ()
  "An adopted result is released along with its parent, and only then."
  (elph-rpc-test-with-source
    (let (parent child late)
      (elph-rpc-call "M" #'identity (lambda (_ p) (setq parent p)))
      (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
      (elph-rpc-test-answer "$/lean/rpc/call" (list :a (elph-test-ref 1)))
      (elph-rpc-call-at parent "C" (elph-test-ref 1) (lambda (_ p) (setq child p)))
      ;; Calls at a result go to its session, with the reference as is.
      (should (equal (elph-rpc-test-pending-param 0 :sessionId) "1"))
      (should (equal (elph-rpc-test-pending-param 0 :params) (elph-test-ref 1)))
      (elph-rpc-test-answer "$/lean/rpc/call" (list :b (elph-test-ref 2)))
      (should (elph-rpc-adopt parent child))
      (elph-rpc-retain parent)
      (elph-rpc-dispose parent)
      (elph-rpc-flush-releases)
      (should-not (elph-rpc-test-notifications "$/lean/rpc/release"))
      (should (elph-rpc-result-live-p child))
      (elph-rpc-dispose parent)
      (should-not (elph-rpc-result-live-p child))
      (elph-rpc-flush-releases)
      (should (equal (plist-get (nth 2 (car (elph-rpc-test-notifications
                                             "$/lean/rpc/release")))
                                :refs)
                     (vector (elph-test-ref 1) (elph-test-ref 2))))
      ;; A result arriving for a disposed parent is released at once.
      (elph-rpc-call "M" #'identity (lambda (_ p) (setq late p)))
      (elph-rpc-test-answer "$/lean/rpc/call" (list :c (elph-test-ref 3)))
      (should-not (elph-rpc-adopt parent late))
      (should-not (elph-rpc-result-live-p late))
      (elph-rpc-flush-releases)
      (should (equal (plist-get (nth 2 (car (elph-rpc-test-notifications
                                             "$/lean/rpc/release")))
                                :refs)
                     (vector (elph-test-ref 3)))))))

;;;; Diagnostics

(ert-deftest elph-rpc-test-trace-placeholders ()
  (should (equal (elph-rpc-describe-trace-placeholders "(trace)")
                 "[a trace: expand it in the info view's Messages]"))
  (should (equal (elph-rpc-describe-trace-placeholders
                  "unsolved\n(trace)(trace)(trace)\nend")
                 "unsolved\n[3 traces: expand them in the info view's Messages]\nend"))
  (let ((plain "no traces (here)"))
    (should (eq (elph-rpc-describe-trace-placeholders plain) plain))))

(ert-deftest elph-rpc-test-diagnostics-hook ()
  (let* ((seen nil)
         (elph-rpc-diagnostics-functions
          (list (lambda (b) (push b seen)) (lambda (_) (error "Oops")))))
    (with-temp-buffer
      (elph-rpc-diagnostics-changed (current-buffer))
      (should (equal seen (list (current-buffer)))))
    (let ((dead (generate-new-buffer " dead")))
      (kill-buffer dead)
      (elph-rpc-diagnostics-changed dead))
    (should (= 1 (length seen)))))

;;; elph-rpc-test.el ends here
