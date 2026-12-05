;;; nael-test-helper.el --- Shared fixtures for Nael's tests  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Builders for the JSON that Lean's RPC methods return (as parsed by
;; Eglot: plists and vectors), and a sample of interactive goals.

;;; Code:

(defconst nael-test-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of Nael's tests.")

(add-to-list 'load-path nael-test-directory)
(add-to-list 'load-path (expand-file-name "../nael" nael-test-directory))

(require 'ert)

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

(provide 'nael-test-helper)

;;; nael-test-helper.el ends here
