;;; nael-test-helper.el --- Shared fixtures for Nael's tests  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Builders for the JSON that Lean's RPC methods return (as parsed by
;; Eglot: plists and vectors), a sample of interactive goals, and a
;; fake RPC transport, which logs the restarts of files too.

;;; Code:

(defconst nael-test-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of Nael's tests.")

(add-to-list 'load-path nael-test-directory)
(add-to-list 'load-path (expand-file-name "../nael" nael-test-directory))

;; Eask runs the tests with its own `user-emacs-directory', where
;; `treesit' would not find the grammars that the user installed.
(with-eval-after-load 'treesit
  (dolist (dir (list "~/.emacs.d/tree-sitter"
                     (expand-file-name "emacs/tree-sitter"
                                       (or (getenv "XDG_CONFIG_HOME")
                                           "~/.config"))))
    (when (file-directory-p dir)
      (add-to-list 'treesit-extra-load-path (expand-file-name dir) t))))

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'nael-rpc)

(defun nael-test-ref (n)
  "Return an RPC reference to object N, in wire format v1."
  (list :__rpcref (number-to-string n)))

(defun nael-test-tag (n pos code &optional diff)
  "Return CODE tagged with object N at subexpression POS and status DIFF."
  (list :tag (vector (append (list :info (nael-test-ref n) :subexprPos pos)
                             (and diff (list :diffStatus diff)))
                     code)))

(defun nael-test-text (string)
  "Return STRING as tagged text."
  (list :text string))

(defun nael-test-append (&rest codes)
  "Return the concatenation of CODES as tagged text."
  (list :append (vconcat codes)))

(defconst nael-test-goals
  (vector
   (list :userName "succ" :goalPrefix "⊢ " :mvarId "m1" :ctx (nael-test-ref 100)
         :isInserted t
         :hyps (vector
                (list :names ["α"] :fvarIds ["f0"] :isType t
                      :type (nael-test-tag 1 "/" (nael-test-text "Type")))
                (list :names ["inst"] :fvarIds ["f1"] :isInstance t
                      :type (nael-test-tag
                             2 "/" (nael-test-append
                                    (nael-test-text "Monad ")
                                    (nael-test-tag 3 "/1" (nael-test-text "m")))))
                (list :names ["x" "y"] :fvarIds ["f2" "f3"]
                      :type (nael-test-tag 4 "/" (nael-test-text "Nat")))
                (list :names ["v"] :fvarIds ["f4"]
                      :type (nael-test-tag 5 "/" (nael-test-text "Nat"))
                      :val (nael-test-tag 6 "/" (nael-test-text "5"))
                      :isRemoved t :isInserted :json-false))
         :type (nael-test-tag
                7 "/" (nael-test-append
                       (nael-test-tag
                        8 "/0/1" (nael-test-append
                                  (nael-test-tag 9 "/0/1/0/1" (nael-test-text "x")
                                                 "wasChanged")
                                  (nael-test-text " +\n    ")
                                  (nael-test-tag 10 "/0/1/1" (nael-test-text "1"))))
                       (nael-test-text " =\n  ")
                       (nael-test-tag 11 "/1" (nael-test-text "y") "willDelete"))))
   ;; A conv goal without case name, hypotheses or optional fields.
   (list :goalPrefix "| " :mvarId "m2" :ctx (nael-test-ref 101) :hyps []
         :type (nael-test-text "a + b")))
  "Interactive goals exercising most of what the renderer handles.
They contain 13 RPC references.")

;;;; Fake RPC transport

;; A transport that records what it is asked to send and lets each
;; test answer requests by hand.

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

(defvar nael-rpc-test-capabilities nil
  "The capabilities of the fake server, a plist.")

(nael-rpc-register-transport
 (nael-rpc-make-transport
  :name 'nael-rpc-test
  :connection (lambda ()
                (and (equal (buffer-name) nael-rpc-test-buffer)
                     nael-rpc-test-connection))
  :live-p (lambda (_) nael-rpc-test-live)
  :position-params (lambda ()
                     (list :textDocument (list :uri "file:///test.lean")
                           :position (list :line (1- (line-number-at-pos))
                                           :character (current-column))))
  :request (lambda (_connection method params success error)
             (let ((r (list method params success error)))
               (setq nael-rpc-test-pending (append nael-rpc-test-pending (list r)))
               (push (list 'request method) nael-rpc-test-log)
               (lambda ()
                 (push (list 'cancel method) nael-rpc-test-log)
                 (setq nael-rpc-test-pending (delq r nael-rpc-test-pending)))))
  :notify (lambda (_connection method params)
            (push (list 'notify method params) nael-rpc-test-log))
  :restart-file (lambda (_connection)
                  (push (list 'restart-file (buffer-name)) nael-rpc-test-log))
  :capability (lambda (_connection keys)
                (let ((value nael-rpc-test-capabilities))
                  (dolist (key keys)
                    (setq value (plist-get value key)))
                  value))))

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

(defun nael-rpc-test-restarts ()
  "Return how many restarts of files the fake transport was asked for."
  (cl-count 'restart-file nael-rpc-test-log :key #'car))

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

(provide 'nael-test-helper)

;;; nael-test-helper.el ends here
