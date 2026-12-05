;;; nael-rpc-test.el --- Tests of Nael's Lean RPC layer  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Sessions, calls, cancellation, reconnection and the release of RPC
;; references, against a fake transport that records what it is asked
;; to send and lets each test answer requests by hand.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'seq)
(require 'nael-rpc)

;;;; References

(ert-deftest nael-rpc-test-collect-refs ()
  (should (equal (length (nael-rpc-collect-refs (list :goals nael-test-goals))) 13))
  ;; Each occurrence counts, since the server counts each one it sends.
  (should (equal (nael-rpc-collect-refs
                  (list :a (vector (nael-test-ref 1) (nael-test-ref 1))))
                 (list (nael-test-ref 1) (nael-test-ref 1)))))

(ert-deftest nael-rpc-test-strip-refs ()
  (should (equal (nael-rpc-strip-refs (list :a (nael-test-ref 1) :b [1 "x"]))
                 '(:a :rpcref :b [1 "x"])))
  (should (equal (nael-rpc-strip-refs (list :goals nael-test-goals))
                 (nael-rpc-strip-refs
                  (list :goals (nael-rpc-strip-refs nael-test-goals))))))

;;;; Fake transport

(defconst nael-rpc-test-buffer " *nael-rpc-test*"
  "Name of the buffer that the fake transport serves.")

(defvar nael-rpc-test-log nil
  "What the fake transport was asked to do, most recent first.")

(defvar nael-rpc-test-pending nil
  "Requests awaiting an answer: a list of (METHOD PARAMS SUCCESS ERROR).")

(defvar nael-rpc-test-live t
  "Whether the fake connection is alive.")

(defconst nael-rpc-test-connection (list 'connection)
  "The fake connection.")

(nael-rpc-register-transport
 (nael-rpc-make-transport
  :name 'nael-rpc-test
  :connection (lambda ()
                (and (equal (buffer-name) nael-rpc-test-buffer)
                     nael-rpc-test-connection))
  :live-p (lambda (_) nael-rpc-test-live)
  :position-params (lambda ()
                     (list :textDocument (list :uri "file:///test.lean")
                           :position (list :line 0 :character 0)))
  :request (lambda (_connection method params success error)
             (let ((r (list method params success error)))
               (setq nael-rpc-test-pending (append nael-rpc-test-pending (list r)))
               (push (list 'request method) nael-rpc-test-log)
               (lambda ()
                 (push (list 'cancel method) nael-rpc-test-log)
                 (setq nael-rpc-test-pending (delq r nael-rpc-test-pending)))))
  :notify (lambda (_connection method params)
            (push (list 'notify method params) nael-rpc-test-log))))

(defun nael-rpc-test-answer (method &optional result error)
  "Answer the oldest pending request for METHOD with RESULT or ERROR."
  (let ((r (cl-find method nael-rpc-test-pending :key #'car :test #'equal)))
    (setq nael-rpc-test-pending (delq r nael-rpc-test-pending))
    (if error (funcall (nth 3 r) error) (funcall (nth 2 r) result))))

(defun nael-rpc-test-pending-methods ()
  "Return the methods of the pending requests, oldest first."
  (mapcar #'car nael-rpc-test-pending))

(defun nael-rpc-test-pending-param (n key)
  "Return parameter KEY of the Nth pending request."
  (plist-get (nth 1 (nth n nael-rpc-test-pending)) key))

(defun nael-rpc-test-notifications (method)
  "Return the logged notifications for METHOD, most recent first."
  (seq-filter (lambda (e) (and (eq (car e) 'notify) (equal (cadr e) method)))
              nael-rpc-test-log))

(defmacro nael-rpc-test-with-source (&rest body)
  "Run BODY in a fresh buffer that the fake transport serves."
  (declare (indent 0) (debug t))
  `(let ((nael-rpc-test-log nil)
         (nael-rpc-test-pending nil)
         (nael-rpc-test-live t)
         (nael-rpc--sessions nil))
     (unwind-protect
         (with-current-buffer (get-buffer-create nael-rpc-test-buffer)
           ,@body)
       (when (get-buffer nael-rpc-test-buffer)
         (kill-buffer nael-rpc-test-buffer))
       (when (timerp nael-rpc--keep-alive-timer)
         (cancel-timer nael-rpc--keep-alive-timer)
         (setq nael-rpc--keep-alive-timer nil)))))

;;;; Sessions and calls

(ert-deftest nael-rpc-test-session-sharing ()
  "Concurrent first calls share one connect request."
  (nael-rpc-test-with-source
    (nael-rpc-call "M" #'identity #'ignore)
    (nael-rpc-call "M" '(:x 1) #'ignore)
    (should (equal (nael-rpc-test-pending-methods) '("$/lean/rpc/connect")))
    (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "42"))
    (should (equal (nael-rpc-test-pending-methods)
                   '("$/lean/rpc/call" "$/lean/rpc/call")))
    (should (equal (nael-rpc-test-pending-param 0 :sessionId) "42"))
    (should (equal (nael-rpc-test-pending-param 0 :method) "M"))
    (should (equal (nael-rpc-test-pending-param 0 :position)
                   '(:line 0 :character 0)))
    ;; A function as PARAMS receives the position parameters.
    (should (equal (nael-rpc-test-pending-param 0 :params)
                   '(:textDocument (:uri "file:///test.lean")
                     :position (:line 0 :character 0))))
    (should (equal (nael-rpc-test-pending-param 1 :params) '(:x 1)))))

(ert-deftest nael-rpc-test-release ()
  "References are released in one batch once no owner remains."
  (nael-rpc-test-with-source
    (let (r1 r2)
      (nael-rpc-call "M" #'identity (lambda (s p) (setq r1 (list s p))))
      (nael-rpc-call "M" #'identity (lambda (s p) (setq r2 (list s p))))
      (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "42"))
      (nael-rpc-test-answer "$/lean/rpc/call"
                            (list :a (nael-test-ref 1)
                                  :b (vector (nael-test-ref 2) (nael-test-ref 1))))
      (nael-rpc-test-answer "$/lean/rpc/call" (list :c (nael-test-ref 3)))
      (should (eq (car r1) 'ok))
      (let ((res (cadr r1)))
        (should (equal (nael-rpc-result-refs res)
                       (list (nael-test-ref 1) (nael-test-ref 2) (nael-test-ref 1))))
        (nael-rpc-retain res)
        (nael-rpc-dispose res)
        (should-not (nael-rpc-test-notifications "$/lean/rpc/release"))
        (nael-rpc-dispose res)
        (nael-rpc-dispose (cadr r2))
        ;; Disposing once too often is harmless.
        (nael-rpc-dispose res)
        (nael-rpc-flush-releases)
        (let ((releases (nael-rpc-test-notifications "$/lean/rpc/release")))
          (should (= 1 (length releases)))
          (should (equal (plist-get (nth 2 (car releases)) :refs)
                         (vector (nael-test-ref 1) (nael-test-ref 2)
                                 (nael-test-ref 1) (nael-test-ref 3))))
          (should (equal (plist-get (nth 2 (car releases)) :sessionId) "42")))))))

(ert-deftest nael-rpc-test-keep-alive ()
  "Live sessions are kept alive; dead connections drop their sessions."
  (nael-rpc-test-with-source
    (nael-rpc-call "M" #'identity #'ignore)
    (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "42"))
    (nael-rpc--keep-alive)
    (should (nael-rpc-test-notifications "$/lean/rpc/keepAlive"))
    (setq nael-rpc-test-live nil)
    (nael-rpc--keep-alive)
    (should (null nael-rpc--sessions))
    (should (null nael-rpc--keep-alive-timer))))

(ert-deftest nael-rpc-test-cancel ()
  "Cancelled calls never deliver, and late results are released."
  (nael-rpc-test-with-source
    (let ((delivered 0))
      ;; Cancelled while connecting: the call is never sent.
      (funcall (nael-rpc-call "M" #'identity (lambda (&rest _) (cl-incf delivered))))
      (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "7"))
      (should (null nael-rpc-test-pending))
      ;; Cancelled while in flight: the request is cancelled.
      (let ((cancel (nael-rpc-call "M" #'identity
                                   (lambda (&rest _) (cl-incf delivered)))))
        (should (equal (nael-rpc-test-pending-methods) '("$/lean/rpc/call")))
        (let ((pending (car nael-rpc-test-pending)))
          (funcall cancel)
          (should (member '(cancel "$/lean/rpc/call") nael-rpc-test-log))
          ;; The server answers anyway.
          (funcall (nth 2 pending) (list :x (nael-test-ref 5)))
          (nael-rpc-flush-releases)
          (should (equal (plist-get (nth 2 (car (nael-rpc-test-notifications
                                                 "$/lean/rpc/release")))
                                    :refs)
                         (vector (nael-test-ref 5))))))
      (should (= delivered 0)))))

(ert-deftest nael-rpc-test-reconnect ()
  "A lost session is reconnected and the call retried once."
  (nael-rpc-test-with-source
    (let (r)
      (nael-rpc-call "M" #'identity (lambda (s p) (setq r (list s p))))
      (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
      (nael-rpc-test-answer "$/lean/rpc/call" nil
                            '(:code -32900 :message "Outdated RPC session"))
      (should (equal (nael-rpc-test-pending-methods) '("$/lean/rpc/connect")))
      (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "2"))
      (should (equal (nael-rpc-test-pending-param 0 :sessionId) "2"))
      (nael-rpc-test-answer "$/lean/rpc/call" nil
                            '(:code -32900 :message "Outdated RPC session"))
      (should (eq (car r) 'error))
      (should (= -32900 (plist-get (cadr r) :code))))))

(ert-deftest nael-rpc-test-connect-error ()
  "A failed connect fails the call and forgets the session."
  (nael-rpc-test-with-source
    (let (r)
      (nael-rpc-call "M" #'identity (lambda (s p) (setq r (list s p))))
      (nael-rpc-test-answer "$/lean/rpc/connect" nil
                            '(:code -32801 :message "closed file"))
      (should (equal r '(error (:code -32801 :message "closed file"))))
      (should (null nael-rpc--sessions)))))

(ert-deftest nael-rpc-test-kill-buffer ()
  "Killing a buffer drops its sessions."
  (nael-rpc-test-with-source
    (nael-rpc-call "M" #'identity #'ignore)
    (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "3"))
    (should nael-rpc--sessions)
    (kill-buffer nael-rpc-test-buffer)
    (should (null nael-rpc--sessions))))

(ert-deftest nael-rpc-test-no-transport ()
  "Without a language server, calls fail at once."
  (with-temp-buffer
    (let (r)
      (should (null (nael-rpc-call "M" nil (lambda (s p) (setq r (list s p))))))
      (should (equal r '(error "no language server"))))))

;;; nael-rpc-test.el ends here
