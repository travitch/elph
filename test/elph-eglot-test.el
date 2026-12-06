;;; elph-eglot-test.el --- Tests of ELPH's Eglot glue  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The initialization option `hasWidgets' and the handling of
;; published diagnostics, on a `elph-eglot-server' without a server.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-eglot)

(defmacro elph-eglot-test-with-server (server &rest body)
  "Run BODY with SERVER bound to a `elph-eglot-server' on a dummy process."
  (declare (indent 1) (debug t))
  (let ((process (make-symbol "process")))
    `(let* ((,process (make-pipe-process :name "elph-eglot-test" :noquery t))
            (,server (make-instance 'elph-eglot-server :process ,process
                                    :name "elph-eglot-test")))
       (unwind-protect (progn ,@body)
         (delete-process ,process)))))

(ert-deftest elph-eglot-test-has-widgets ()
  (elph-eglot-test-with-server server
    (cl-flet ((options (initargs)
                (setf (eglot--saved-initargs server) initargs)
                (eglot-initialization-options server)))
      (let ((elph-rpc-has-widgets t))
        (should (equal (options nil) '(:hasWidgets t)))
        (should (equal (options '(:initializationOptions (:a 1)))
                       '(:a 1 :hasWidgets t)))
        ;; The user's own setting wins.
        (should (equal (options '(:initializationOptions
                                  (:hasWidgets :json-false)))
                       '(:hasWidgets :json-false))))
      (let ((elph-rpc-has-widgets nil))
        (should (equal (options '(:initializationOptions (:a 1))) '(:a 1)))
        (should (hash-table-p (options nil)))))))

(ert-deftest elph-eglot-test-publish-diagnostics ()
  "Trace placeholders are described for Flymake; the hook runs."
  (elph-eglot-test-with-server server
    (let* ((pushed nil) (changed nil)
           (buffer (get-buffer-create " *elph-eglot-test*"))
           (elph-rpc-diagnostics-functions (list (lambda (b) (push b changed))))
           (diagnostics
            (vector (list :range '(:start (:line 0 :character 0)
                                   :end (:line 0 :character 1))
                          :message "(trace)(trace)" :severity 3)
                    (list :range '(:start (:line 1 :character 0)
                                   :end (:line 1 :character 1))
                          :message "ok (trace)" :severity 1))))
      (unwind-protect
          (cl-letf (((symbol-function 'eglot--flymake-handle-push)
                     (lambda (_server _uri diags &rest _) (setq pushed diags)))
                    ((symbol-function 'eglot--find-buffer-visiting)
                     (lambda (_server _path) buffer)))
            (let ((elph-rpc-has-widgets t))
              (eglot-handle-notification server 'textDocument/publishDiagnostics
                                         :uri "file:///x.lean"
                                         :diagnostics diagnostics :version 1)
              (should (equal (mapcar (lambda (d) (plist-get d :message)) pushed)
                             '("[2 traces: expand them in the info view's Messages]"
                               "ok [a trace: expand it in the info view's Messages]")))
              ;; The server's objects are left alone.
              (should (equal (plist-get (aref diagnostics 0) :message)
                             "(trace)(trace)"))
              (should (equal changed (list buffer))))
            (let ((elph-rpc-has-widgets nil))
              (eglot-handle-notification server 'textDocument/publishDiagnostics
                                         :uri "file:///x.lean"
                                         :diagnostics diagnostics :version 2)
              (should (equal (plist-get (aref pushed 0) :message)
                             "(trace)(trace)"))
              (should (equal changed (list buffer buffer)))))
        (kill-buffer buffer)))))

;;; elph-eglot-test.el ends here
