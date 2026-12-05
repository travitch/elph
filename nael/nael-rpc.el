;;; nael-rpc.el --- Lean's remote procedure calls over LSP  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; The Lean language server offers procedures beyond LSP, such as
;; `Lean.Widget.getInteractiveGoals', through a protocol of its own
;; that is carried by LSP messages (see Lean's
;; Server/ProtocolOverview.lean and Data/Lsp/Extra.lean):
;;
;; - `$/lean/rpc/connect' opens a *session* for one document;
;; - `$/lean/rpc/call' calls a procedure in a session, at a position
;;   of the document;
;; - `$/lean/rpc/keepAlive' must be sent for every session at least
;;   every 10 seconds, or the server drops the session;
;; - results may contain *references* to objects that live in the
;;   server, encoded as {"__rpcref": N} (the "v1" wire format, which
;;   Nael's LSP clients request).  The server counts how many times it
;;   sent each reference; `$/lean/rpc/release' gives them back.
;;
;; This file implements the protocol independently of any LSP client.
;; A client provides a `nael-rpc-transport' (see
;; `nael-rpc-register-transport'): a few functions that send requests
;; and notifications and describe the current buffer.  The Eglot
;; transport lives in `nael-eglot', the lsp-mode one in `nael-lsp'.
;;
;; Sessions are created on the first call for a document, shared by
;; all calls for it (a single connect request serves concurrent first
;; calls), kept alive by one timer for all sessions, and dropped when
;; the buffer is killed or reverted, when the client stops managing
;; it, or when the connection dies.  A call that finds its session
;; gone on the server (after a restart of the file's worker, for
;; example) reconnects and is retried once.
;;
;; The result of a call is a `nael-rpc-result': its JSON value along
;; with the references in it.  Its owner calls `nael-rpc-dispose' when
;; it no longer needs the references; `nael-rpc-retain' adds an owner.
;; Releases are batched into one notification per session.  Results
;; that arrive after their call was cancelled are disposed of here.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup nael-rpc nil
  "Lean's remote procedure calls over LSP."
  :group 'nael
  :link '(emacs-library-link :tag "Source Lisp File" "nael-rpc.el")
  :prefix "nael-rpc-")

(defcustom nael-rpc-keep-alive-interval 5
  "Seconds between two keep-alive notifications for each RPC session.
The Lean server drops a session that it has not heard of for about
30 seconds, and expects a notification every 10 seconds."
  :type 'number
  :group 'nael-rpc)

(defcustom nael-rpc-release-delay 0.5
  "Seconds to collect references to release before telling the server.
The references released in the meantime are sent in one notification
per session."
  :type 'number
  :group 'nael-rpc)

(defconst nael-rpc-needs-reconnect -32900
  "Error code of a call in a session that the server no longer knows.")

;;;; Transports

(cl-defstruct (nael-rpc-transport
               (:constructor nael-rpc-make-transport)
               (:copier nil))
  "How to talk to a Lean language server through one LSP client.

JSON objects are plists with keyword keys and JSON arrays are vectors,
both ways; false is anything but t.

`name' (a symbol) identifies the transport.
`connection' is a function of no arguments, called in a buffer.  It
  returns an object that identifies the connection to the language
  server managing the buffer, or nil if it does not manage it.
`live-p' is a function of a connection, returning non-nil while it
  can still be used.
`position-params' is a function of no arguments, called in a managed
  buffer.  It brings the server up to date with the buffer's text and
  returns the LSP TextDocumentPositionParams of point.
`request' is a function of (CONNECTION METHOD PARAMS SUCCESS ERROR):
  it sends the request METHOD (a string) with PARAMS, then calls
  SUCCESS with the result or ERROR with the error object, a plist with
  at least `:code' and `:message'.  It returns a function that cancels
  the request, with `$/cancelRequest'.  There is no timeout.
`notify' is a function of (CONNECTION METHOD PARAMS) that sends a
  notification."
  name connection live-p position-params request notify)

(defvar nael-rpc-transports nil
  "The registered `nael-rpc-transport's.
A buffer uses the first one that reports a connection for it.")

(defun nael-rpc-register-transport (transport)
  "Register TRANSPORT, replacing any transport of the same name."
  (setq nael-rpc-transports
        (cons transport
              (cl-remove (nael-rpc-transport-name transport)
                         nael-rpc-transports
                         :key #'nael-rpc-transport-name))))

(defun nael-rpc--context ()
  "Return (TRANSPORT . CONNECTION) for the current buffer, or nil."
  (cl-loop for transport in nael-rpc-transports
           for connection = (ignore-errors
                              (funcall (nael-rpc-transport-connection
                                        transport)))
           when connection return (cons transport connection)))

(defun nael-rpc-available-p ()
  "Return non-nil if a language server can be called from this buffer."
  (and (nael-rpc--context) t))

;;;; References

(defun nael-rpc-ref-p (value)
  "Return non-nil if VALUE, a JSON value, is an RPC reference."
  (and (consp value)
       (eq (car value) :__rpcref)
       (consp (cdr value))
       (null (cddr value))))

(defun nael-rpc-collect-refs (value)
  "Return the RPC references in VALUE, a JSON value, in order.
A reference that occurs several times is returned as many times: the
server counts each occurrence."
  (let ((refs nil))
    (cl-labels ((walk (v)
                  (cond ((nael-rpc-ref-p v) (push v refs))
                        ((vectorp v) (mapc #'walk v))
                        ((and (consp v) (keywordp (car v)))
                         (cl-loop for (_key x) on v by #'cddr
                                  do (walk x))))))
      (walk value))
    (nreverse refs)))

(defun nael-rpc-strip-refs (value)
  "Return a copy of VALUE, a JSON value, with its references blanked.
Two results that differ only in their references are `equal' once
stripped."
  (cond ((nael-rpc-ref-p value) :rpcref)
        ((vectorp value) (vconcat (mapcar #'nael-rpc-strip-refs value)))
        ((and (consp value) (keywordp (car value)))
         (cl-loop for (key x) on value by #'cddr
                  collect key collect (nael-rpc-strip-refs x)))
        (t value)))

;;;; Sessions

(cl-defstruct (nael-rpc--session
               (:constructor nael-rpc--make-session)
               (:copier nil))
  transport connection uri
  buffer          ; buffer that opened it, whose death drops it
  id              ; session id, once connected
  connecting      ; non-nil while `$/lean/rpc/connect' is in flight
  waiters         ; while connecting: list of (OK . FAIL)
  releases        ; references waiting to be released, in reverse
  dead)           ; non-nil once dropped

(defvar nael-rpc--sessions nil
  "The live RPC sessions, connected or connecting.")

(defvar nael-rpc--keep-alive-timer nil
  "Timer that keeps every session alive, while there is any.")

(defvar nael-rpc--release-timer nil
  "Timer that sends the waiting releases, or nil.")

(defun nael-rpc--find-session (connection uri)
  "Return the live session of CONNECTION for URI, or nil."
  (cl-find-if (lambda (session)
                (and (eq (nael-rpc--session-connection session) connection)
                     (equal (nael-rpc--session-uri session) uri)))
              nael-rpc--sessions))

(defun nael-rpc--get-session (transport connection uri)
  "Return the session of CONNECTION for URI, creating it if needed.
TRANSPORT is the connection's transport.  A new session is not
connected yet; see `nael-rpc--connect'."
  (or (nael-rpc--find-session connection uri)
      (let ((session (nael-rpc--make-session :transport transport
                                             :connection connection
                                             :uri uri
                                             :buffer (current-buffer))))
        (push session nael-rpc--sessions)
        (add-hook 'kill-buffer-hook #'nael-rpc-drop-buffer nil t)
        ;; Eglot closes the document before reverting the buffer,
        ;; which ends the file's worker on the server.
        (add-hook 'before-revert-hook #'nael-rpc-drop-buffer nil t)
        session)))

(defun nael-rpc--send (session method params)
  "Send the notification METHOD with PARAMS through SESSION's connection."
  (let ((transport (nael-rpc--session-transport session)))
    (funcall (nael-rpc-transport-notify transport)
             (nael-rpc--session-connection session) method params)))

(defun nael-rpc--connection-live-p (session)
  "Return non-nil if SESSION's connection can still be used."
  (ignore-errors
    (funcall (nael-rpc-transport-live-p (nael-rpc--session-transport session))
             (nael-rpc--session-connection session))))

(defun nael-rpc--drop-session (session)
  "Forget SESSION and its references; fail the calls waiting for it."
  (unless (nael-rpc--session-dead session)
    (let ((waiters (nreverse (nael-rpc--session-waiters session))))
      (setf (nael-rpc--session-dead session) t
            (nael-rpc--session-waiters session) nil
            (nael-rpc--session-releases session) nil)
      (setq nael-rpc--sessions (delq session nael-rpc--sessions))
      (unless nael-rpc--sessions
        (when nael-rpc--keep-alive-timer
          (cancel-timer nael-rpc--keep-alive-timer)
          (setq nael-rpc--keep-alive-timer nil)))
      (dolist (waiter waiters)
        (funcall (cdr waiter)
                 (list :code nil :message "RPC session closed"))))))

(defun nael-rpc-drop-buffer (&optional buffer)
  "Drop the RPC sessions opened from BUFFER, the current one by default.
LSP clients call this when they stop managing a buffer.  The server
ends the sessions itself, once it closes the document or misses their
keep-alive notifications."
  (let ((buffer (or buffer (current-buffer))))
    (dolist (session (copy-sequence nael-rpc--sessions))
      (when (eq (nael-rpc--session-buffer session) buffer)
        (nael-rpc--drop-session session)))))

(defun nael-rpc-drop-connection (connection)
  "Drop the RPC sessions of CONNECTION, for example when it shut down."
  (dolist (session (copy-sequence nael-rpc--sessions))
    (when (eq (nael-rpc--session-connection session) connection)
      (nael-rpc--drop-session session))))

(defun nael-rpc--keep-alive ()
  "Keep every connected session alive; drop those of dead connections."
  (dolist (session (copy-sequence nael-rpc--sessions))
    (cond ((not (nael-rpc--connection-live-p session))
           (nael-rpc--drop-session session))
          ((nael-rpc--session-id session)
           (ignore-errors
             (nael-rpc--send session "$/lean/rpc/keepAlive"
                             (list :uri (nael-rpc--session-uri session)
                                   :sessionId (nael-rpc--session-id
                                               session))))))))

(defun nael-rpc--start-keep-alive ()
  "Start the keep-alive timer unless it runs."
  (unless (memq nael-rpc--keep-alive-timer timer-list)
    (setq nael-rpc--keep-alive-timer
          (run-with-timer nael-rpc-keep-alive-interval
                          nael-rpc-keep-alive-interval
                          #'nael-rpc--keep-alive))))

(defun nael-rpc--connect (session ok fail)
  "Call OK with SESSION once it is connected, or FAIL with an error.
If SESSION is connected, call OK right away and return nil.  Otherwise
return a function that forgets OK and FAIL, for cancellation."
  (if (nael-rpc--session-id session)
      (progn (funcall ok session) nil)
    (let ((waiter (cons ok fail)))
      (push waiter (nael-rpc--session-waiters session))
      (unless (nael-rpc--session-connecting session)
        (setf (nael-rpc--session-connecting session) t)
        (let ((transport (nael-rpc--session-transport session)))
          (funcall
           (nael-rpc-transport-request transport)
           (nael-rpc--session-connection session)
           "$/lean/rpc/connect" (list :uri (nael-rpc--session-uri session))
           (lambda (result)
             (setf (nael-rpc--session-connecting session) nil)
             (let ((id (plist-get result :sessionId)))
               (cond
                ((nael-rpc--session-dead session))
                ((not id)
                 (let ((waiters (nreverse (nael-rpc--session-waiters
                                           session))))
                   (nael-rpc--drop-session session)
                   (dolist (waiter waiters)
                     (funcall (cdr waiter)
                              (list :code nil
                                    :message "no RPC session id")))))
                (t
                 (let ((waiters (nreverse (nael-rpc--session-waiters
                                           session))))
                   (setf (nael-rpc--session-id session) id
                         (nael-rpc--session-waiters session) nil)
                   (nael-rpc--start-keep-alive)
                   (dolist (waiter waiters)
                     (funcall (car waiter) session)))))))
           (lambda (error)
             (setf (nael-rpc--session-connecting session) nil)
             ;; Forget the session, so that the next call tries again.
             (let ((waiters (nreverse (nael-rpc--session-waiters session))))
               (setf (nael-rpc--session-waiters session) nil)
               (nael-rpc--drop-session session)
               (dolist (waiter waiters)
                 (funcall (cdr waiter) error)))))))
      (lambda ()
        (setf (nael-rpc--session-waiters session)
              (delq waiter (nael-rpc--session-waiters session)))))))

;;;; Results and releases

(cl-defstruct (nael-rpc-result
               (:constructor nael-rpc--make-result)
               (:copier nil))
  "The result of a remote procedure call.
`value' is the JSON result, `refs' the references in it that are
still held, `params' the TextDocumentPositionParams of the call, for
further calls about the same references; see `nael-rpc-call-at'."
  session value refs params
  (owners 1))

(defun nael-rpc-result-live-p (result)
  "Return non-nil if RESULT's references can still be used in calls."
  (and (> (nael-rpc-result-owners result) 0)
       (not (nael-rpc--session-dead (nael-rpc-result-session result)))))

(defun nael-rpc-result-session-id (result)
  "Return the id of the session of RESULT."
  (nael-rpc--session-id (nael-rpc-result-session result)))

(defun nael-rpc-retain (result)
  "Add an owner to RESULT, who must call `nael-rpc-dispose' too.
Return RESULT."
  (cl-incf (nael-rpc-result-owners result))
  result)

(defun nael-rpc-dispose (result)
  "Remove an owner of RESULT; once it has none, release its references.
Releasing references of a dropped session does nothing."
  (when (> (nael-rpc-result-owners result) 0)
    (when (zerop (cl-decf (nael-rpc-result-owners result)))
      (nael-rpc--release (nael-rpc-result-session result)
                         (nael-rpc-result-refs result))
      (setf (nael-rpc-result-refs result) nil))))

(defun nael-rpc--release (session refs)
  "Queue the release of REFS of SESSION."
  (when (and refs
             (not (nael-rpc--session-dead session))
             (nael-rpc--session-id session))
    (setf (nael-rpc--session-releases session)
          (append (reverse refs) (nael-rpc--session-releases session)))
    (unless (memq nael-rpc--release-timer timer-list)
      (setq nael-rpc--release-timer
            (run-with-timer nael-rpc-release-delay nil
                            #'nael-rpc-flush-releases)))))

(defun nael-rpc-flush-releases ()
  "Send the references waiting to be released, one notification per session."
  (when nael-rpc--release-timer
    (cancel-timer nael-rpc--release-timer)
    (setq nael-rpc--release-timer nil))
  (dolist (session nael-rpc--sessions)
    (when-let* ((refs (nael-rpc--session-releases session)))
      (setf (nael-rpc--session-releases session) nil)
      (when (nael-rpc--connection-live-p session)
        (ignore-errors
          (nael-rpc--send session "$/lean/rpc/release"
                          (list :uri (nael-rpc--session-uri session)
                                :sessionId (nael-rpc--session-id session)
                                :refs (vconcat (nreverse refs)))))))))

;;;; Calls

(defun nael-rpc--call (session method params pos-params retry done)
  "Call METHOD with PARAMS in SESSION at POS-PARAMS; return a canceller.
If the session is gone on the server and RETRY is non-nil, reconnect
with a new session and try once more.  DONE is called once, as for
`nael-rpc-call', unless the canceller is called first."
  (let ((cancelled nil)
        (inner nil))
    (cl-labels
        ((finish (status payload)
           (unless cancelled
             (setq cancelled t inner nil)
             (funcall done status payload)))
         (send (session)
           (unless cancelled
             (let* ((transport (nael-rpc--session-transport session))
                    (connection (nael-rpc--session-connection session))
                    (id (nael-rpc--session-id session)))
               (setq
                inner
                (funcall
                 (nael-rpc-transport-request transport)
                 connection "$/lean/rpc/call"
                 (append pos-params
                         (list :sessionId id :method method :params params))
                 (lambda (value)
                   (let ((result (nael-rpc--make-result
                                  :session session :value value
                                  :refs (nael-rpc-collect-refs value)
                                  :params pos-params)))
                     (if cancelled
                         (nael-rpc-dispose result)
                       (finish 'ok result))))
                 (lambda (error)
                   (let ((buffer (nael-rpc--session-buffer session)))
                     (if (and retry (not cancelled)
                              (eql (plist-get error :code)
                                   nael-rpc-needs-reconnect)
                              (buffer-live-p buffer))
                         (progn
                           (setq retry nil)
                           (nael-rpc--drop-session session)
                           (with-current-buffer buffer
                             (attempt (nael-rpc--get-session
                                       transport connection
                                       (nael-rpc--session-uri session)))))
                       (finish 'error error)))))))))
         (attempt (session)
           (when-let* ((forget (nael-rpc--connect session #'send
                                                  (lambda (error)
                                                    (finish 'error error)))))
             (setq inner forget))))
      (attempt session)
      (lambda ()
        (unless cancelled
          (setq cancelled t)
          (when inner
            (ignore-errors (funcall inner))
            (setq inner nil)))))))

(defun nael-rpc-call (method params done)
  "Call the Lean procedure METHOD at point; return a canceller.

METHOD is a string such as \"Lean.Widget.getInteractiveGoals\".  PARAMS
is its JSON parameters, or a function of the LSP
TextDocumentPositionParams of point that returns them.

DONE is called once with `ok' and a `nael-rpc-result', which the
caller owns and must eventually pass to `nael-rpc-dispose', or with
`error' and an error object (a plist with `:message') or a string.  It
is never called after the returned function has been called; a result
arriving later is disposed of."
  (if-let* ((context (nael-rpc--context)))
      (let* ((transport (car context))
             (connection (cdr context))
             (pos-params (funcall (nael-rpc-transport-position-params
                                   transport)))
             (uri (plist-get (plist-get pos-params :textDocument) :uri))
             (session (nael-rpc--get-session transport connection uri)))
        (nael-rpc--call session method
                        (if (functionp params) (funcall params pos-params)
                          params)
                        pos-params t done))
    (funcall done 'error "no language server")
    nil))

(defun nael-rpc-call-at (result method params done)
  "Call METHOD with PARAMS in the session and at the position of RESULT.
This is for procedures that take references held by RESULT, such as
the `info' of a subexpression of a goal.  There is no reconnection: a
new session would not know the references.  DONE and the return value
are as for `nael-rpc-call'."
  (if (nael-rpc-result-live-p result)
      (nael-rpc--call (nael-rpc-result-session result) method params
                      (nael-rpc-result-params result) nil done)
    (funcall done 'error "RPC session closed")
    nil))

(provide 'nael-rpc)

;;; nael-rpc.el ends here
