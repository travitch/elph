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
;; `nael-rpc-adopt' ties the lifetime of a further result, such as the
;; lazily fetched children of a trace, to the result it came from.
;;
;; The transports also carry plain LSP requests, such as hover, for
;; parts of Nael that should not depend on one LSP client; see
;; `nael-rpc-lsp-request'.
;;
;; The file also holds what LSP clients share about Lean's interactive
;; diagnostics: the option `nael-rpc-has-widgets', the hooks
;; `nael-rpc-diagnostics-functions' and
;; `nael-rpc-publish-diagnostics-functions' and the description of the
;; trace placeholders in plain diagnostics.  Finally, transports know
;; how to restart Lean's processing of a document, which
;; `nael-rpc-restart-file' does for `nael-restart'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)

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

(defcustom nael-rpc-has-widgets t
  "Whether to ask the Lean server for interactive messages.
If non-nil, Nael's LSP clients send the initialization option
`hasWidgets', so that the messages that
`Lean.Widget.getInteractiveDiagnostics' returns keep their structure:
expressions, goals and expandable traces, which the info view's
Messages section shows.  If nil, those messages are plain text.

The server then renders each trace of a diagnostic as the placeholder
\"(trace)\" in the plain diagnostics that Flymake shows; Nael replaces
these with a pointer to the info view, see
`nael-rpc-describe-trace-placeholders'.  Without the option, Flymake
shows the traces in full instead.

The option is read when the server starts: restart it after a change."
  :type 'boolean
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
  notification.
`supports-p', if non-nil, is a function of (CONNECTION METHOD), called
  in a managed buffer.  It returns non-nil if the server handles the
  LSP request METHOD (a string such as \"textDocument/hover\") and the
  client lets it.  If nil, every method is assumed to be handled.
`capability', if non-nil, is a function of (CONNECTION KEYS), called
  in a managed buffer.  KEYS is a list of keywords, a path into the
  server's capabilities, such as (:semanticTokensProvider :legend).
  It returns the JSON value there, or nil if the server does not
  announce it or the client ignores that capability.
`restart-file', if non-nil, is a function of (CONNECTION), called in a
  managed buffer.  It makes the server restart its processing of the
  buffer's document, as the \"Restart File\" command of Lean's VS Code
  extension does: it sends `textDocument/didClose', then
  `textDocument/didOpen' with the buffer's current text and the extra
  parameter `dependencyBuildMode' \"once\", which has Lean rebuild
  the out-of-date imports first.  It also resets what the client
  remembers about the document, as for any reopening."
  name connection live-p position-params request notify supports-p
  capability restart-file)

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

(add-hook 'nael-restart-file-functions #'nael-rpc-drop-buffer -50)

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
further calls about the same references; see `nael-rpc-call-at'.
`dependents' are the results disposed of along with this one; see
`nael-rpc-adopt'."
  session value refs params
  (owners 1)
  dependents)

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
      (setf (nael-rpc-result-refs result) nil)
      (let ((dependents (nreverse (nael-rpc-result-dependents result))))
        (setf (nael-rpc-result-dependents result) nil)
        (mapc #'nael-rpc-dispose dependents)))))

(defun nael-rpc-adopt (parent child)
  "Make PARENT the owner of CHILD, another `nael-rpc-result'.
CHILD is disposed of once PARENT has no owner left.  This is for the
results of calls made with `nael-rpc-call-at' about PARENT's
references, such as the children of a trace, whose references are
needed exactly as long as PARENT's.  The caller gives up its
ownership of CHILD.  If PARENT has no owner left already, dispose of
CHILD now and return nil; otherwise return non-nil."
  (if (> (nael-rpc-result-owners parent) 0)
      (progn (push child (nael-rpc-result-dependents parent)) t)
    (nael-rpc-dispose child)
    nil))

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

;;;; Plain LSP requests

;; The transports also carry the requests of LSP itself, so that other
;; parts of Nael, such as the info view's Hover section, need not know
;; which LSP client manages a buffer.

(defun nael-rpc-lsp-supports-p (method)
  "Return non-nil if the server managing this buffer handles METHOD.
METHOD is an LSP request such as \"textDocument/hover\".  Return nil if
no server manages the buffer; see the transport's `supports-p'."
  (when-let* ((context (nael-rpc--context)))
    (let ((supports (nael-rpc-transport-supports-p (car context))))
      (or (null supports)
          (ignore-errors (funcall supports (cdr context) method))))))

(defun nael-rpc-lsp-capability (&rest keys)
  "Return the server capability at KEYS, a path of keywords, or nil.
For example, (nael-rpc-lsp-capability :semanticTokensProvider :legend)
returns the legend of the server's semantic tokens.  Return nil if no
server manages the buffer, if the server does not announce the
capability, if the client ignores it, or if the transport cannot tell;
see the transport's `capability'."
  (when-let* ((context (nael-rpc--context))
              (capability (nael-rpc-transport-capability (car context))))
    (ignore-errors (funcall capability (cdr context) keys))))

(defun nael-rpc-lsp-request (method params done)
  "Send the LSP request METHOD about point; return a canceller.

METHOD is a string such as \"textDocument/hover\".  PARAMS is its JSON
parameters, or a function of the LSP TextDocumentPositionParams of
point that returns them (`identity' for requests that take just
these).  The server is brought up to date with the buffer first.

DONE is called once with `ok' and the JSON result (nil for null), or
with `error' and an error object (a plist with `:message') or a
string.  It is never called after the returned function has been
called; that function also asks the server to cancel the request."
  (if-let* ((context (nael-rpc--context)))
      (let* ((transport (car context))
             (pos-params (funcall (nael-rpc-transport-position-params
                                   transport)))
             (finished nil)
             (inner
              (funcall (nael-rpc-transport-request transport)
                       (cdr context) method
                       (if (functionp params) (funcall params pos-params)
                         params)
                       (lambda (result)
                         (unless finished
                           (setq finished t)
                           (funcall done 'ok result)))
                       (lambda (error)
                         (unless finished
                           (setq finished t)
                           (funcall done 'error error))))))
        (lambda ()
          (unless finished
            (setq finished t)
            (ignore-errors (funcall inner)))))
    (funcall done 'error "no language server")
    nil))

(defun nael-rpc-uri-to-file (uri)
  "Return the file name of URI, a `file:' URI from the server, or nil.
Percent escapes are decoded as UTF-8; the slash before a Windows
drive letter is dropped."
  (when (and (stringp uri) (string-prefix-p "file://" uri))
    (let* ((path (substring uri (length "file://")))
           ;; Skip the authority, usually empty.
           (path (if (string-match "\\`[^/]*\\(/.*\\)\\'" path)
                     (match-string 1 path)
                   path))
           (path (decode-coding-string (url-unhex-string path) 'utf-8)))
      (if (string-match-p "\\`/[A-Za-z]:" path)
          (substring path 1)
        path))))

;;;; Restarting a file

(defun nael-rpc-restart-file ()
  "Have the server managing this buffer restart its processing of it.
See the `restart-file' function of `nael-rpc-transport'.  Return
non-nil if the restart was requested, nil if no server manages the
buffer or its transport cannot restart files."
  (when-let* ((context (nael-rpc--context))
              (restart (nael-rpc-transport-restart-file (car context))))
    (funcall restart (cdr context))
    t))

;;;; Diagnostics

;; `Lean.Widget.getInteractiveDiagnostics' answers at once with the
;; diagnostics the server has so far, without waiting for the requested
;; lines to be elaborated; the client is expected to call it again
;; whenever the plain diagnostics change (see `handleGetInteractive
;; DiagnosticsRequest' in Lean's Server/FileWorker.lean).  LSP clients
;; tell their users about such changes through this hook.

(defvar nael-rpc-diagnostics-functions nil
  "Functions called when a document's diagnostics may have changed.
Each is called with the buffer of the document, after the server has
published diagnostics for it and when it finishes processing it.
Nael's LSP clients run it, see `nael-rpc-diagnostics-changed'.")

(defun nael-rpc-diagnostics-changed (buffer)
  "Run `nael-rpc-diagnostics-functions' with BUFFER, if live."
  (when (buffer-live-p buffer)
    (with-demoted-errors "Error in `nael-rpc-diagnostics-functions': %S"
      (run-hook-with-args 'nael-rpc-diagnostics-functions buffer))))

(defvar nael-rpc-publish-diagnostics-functions nil
  "Functions called with the diagnostics a server publishes.
Each is called with the buffer of the document and the diagnostics of
a `textDocument/publishDiagnostics' notification: a vector of LSP
Diagnostic objects as plists, the whole set of the document's current
diagnostics, as received from the server.  Nael's LSP clients run it,
see `nael-rpc-diagnostics-published'.")

(defun nael-rpc-diagnostics-published (buffer diagnostics)
  "Tell Nael that the server published DIAGNOSTICS for BUFFER.
Run `nael-rpc-publish-diagnostics-functions', then
`nael-rpc-diagnostics-functions'.  DIAGNOSTICS is as for the former."
  (when (buffer-live-p buffer)
    (with-demoted-errors "Error in `nael-rpc-publish-diagnostics-functions': %S"
      (run-hook-with-args 'nael-rpc-publish-diagnostics-functions
                          buffer diagnostics))
    (nael-rpc-diagnostics-changed buffer)))

(defun nael-rpc-describe-trace-placeholders (message)
  "Return MESSAGE, a plain diagnostic message, with traces described.
When the client announces `hasWidgets' (see `nael-rpc-has-widgets'),
the server replaces each trace of a message by \"(trace)\" in the
plain diagnostics, those that Flymake shows.  Replace each run of these
by a note that says where the traces can be read."
  (if (not (string-search "(trace)" message))
      message
    (replace-regexp-in-string
     "\\(?:(trace)\\)+"
     (lambda (run)
       (let ((n (/ (length run) (length "(trace)"))))
         (if (= n 1)
             "[a trace: expand it in the info view's Messages]"
           (format "[%d traces: expand them in the info view's Messages]"
                   n))))
     message t t)))

(provide 'nael-rpc)

;;; nael-rpc.el ends here
