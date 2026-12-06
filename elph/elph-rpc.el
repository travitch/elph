;;; elph-rpc.el --- Lean's remote procedure calls over LSP  -*- lexical-binding: t; -*-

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
;;   ELPH's LSP clients request).  The server counts how many times it
;;   sent each reference; `$/lean/rpc/release' gives them back.
;;
;; This file implements the protocol independently of any LSP client.
;; A client provides a `elph-rpc-transport' (see
;; `elph-rpc-register-transport'): a few functions that send requests
;; and notifications and describe the current buffer.  The Eglot
;; transport lives in `elph-eglot'.
;;
;; Sessions are created on the first call for a document, shared by
;; all calls for it (a single connect request serves concurrent first
;; calls), kept alive by one timer for all sessions, and dropped when
;; the buffer is killed or reverted, when the client stops managing
;; it, or when the connection dies.  A call that finds its session
;; gone on the server (after a restart of the file's worker, for
;; example) reconnects and is retried once.
;;
;; The result of a call is a `elph-rpc-result': its JSON value along
;; with the references in it.  Its owner calls `elph-rpc-dispose' when
;; it no longer needs the references; `elph-rpc-retain' adds an owner.
;; Releases are batched into one notification per session.  Results
;; that arrive after their call was cancelled are disposed of here.
;; `elph-rpc-adopt' ties the lifetime of a further result, such as the
;; lazily fetched children of a trace, to the result it came from.
;;
;; The transports also carry plain LSP requests, such as hover, for
;; parts of ELPH that should not depend on one LSP client; see
;; `elph-rpc-lsp-request'.
;;
;; The file also holds what LSP clients share about Lean's interactive
;; diagnostics: the option `elph-rpc-has-widgets', the hooks
;; `elph-rpc-diagnostics-functions' and
;; `elph-rpc-publish-diagnostics-functions' and the description of the
;; trace placeholders in plain diagnostics.  Finally, transports know
;; how to restart Lean's processing of a document, which
;; `elph-rpc-restart-file' does for `elph-restart'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)

(defgroup elph-rpc nil
  "Lean's remote procedure calls over LSP."
  :group 'elph
  :link '(emacs-library-link :tag "Source Lisp File" "elph-rpc.el")
  :prefix "elph-rpc-")

(defcustom elph-rpc-keep-alive-interval 5
  "Seconds between two keep-alive notifications for each RPC session.
The Lean server drops a session that it has not heard of for about
30 seconds, and expects a notification every 10 seconds."
  :type 'number
  :group 'elph-rpc)

(defcustom elph-rpc-release-delay 0.5
  "Seconds to collect references to release before telling the server.
The references released in the meantime are sent in one notification
per session."
  :type 'number
  :group 'elph-rpc)

(defcustom elph-rpc-has-widgets t
  "Whether to ask the Lean server for interactive messages.
If non-nil, ELPH's LSP clients send the initialization option
`hasWidgets', so that the messages that
`Lean.Widget.getInteractiveDiagnostics' returns keep their structure:
expressions, goals and expandable traces, which the info view's
Messages section shows.  If nil, those messages are plain text.

The server then renders each trace of a diagnostic as the placeholder
\"(trace)\" in the plain diagnostics that Flymake shows; ELPH replaces
these with a pointer to the info view, see
`elph-rpc-describe-trace-placeholders'.  Without the option, Flymake
shows the traces in full instead.

The option is read when the server starts: restart it after a change."
  :type 'boolean
  :group 'elph-rpc)

(defconst elph-rpc-needs-reconnect -32900
  "Error code of a call in a session that the server no longer knows.")

;;;; Transports

(cl-defstruct (elph-rpc-transport
               (:constructor elph-rpc-make-transport)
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

(defvar elph-rpc-transports nil
  "The registered `elph-rpc-transport's.
A buffer uses the first one that reports a connection for it.")

(defun elph-rpc-register-transport (transport)
  "Register TRANSPORT, replacing any transport of the same name."
  (setq elph-rpc-transports
        (cons transport
              (cl-remove (elph-rpc-transport-name transport)
                         elph-rpc-transports
                         :key #'elph-rpc-transport-name))))

(defun elph-rpc--context ()
  "Return (TRANSPORT . CONNECTION) for the current buffer, or nil."
  (cl-loop for transport in elph-rpc-transports
           for connection = (ignore-errors
                              (funcall (elph-rpc-transport-connection
                                        transport)))
           when connection return (cons transport connection)))

(defun elph-rpc-available-p ()
  "Return non-nil if a language server can be called from this buffer."
  (and (elph-rpc--context) t))

;;;; References

(defun elph-rpc-ref-p (value)
  "Return non-nil if VALUE, a JSON value, is an RPC reference."
  (and (consp value)
       (eq (car value) :__rpcref)
       (consp (cdr value))
       (null (cddr value))))

(defun elph-rpc-collect-refs (value)
  "Return the RPC references in VALUE, a JSON value, in order.
A reference that occurs several times is returned as many times: the
server counts each occurrence."
  (let ((refs nil))
    (cl-labels ((walk (v)
                  (cond ((elph-rpc-ref-p v) (push v refs))
                        ((vectorp v) (mapc #'walk v))
                        ((and (consp v) (keywordp (car v)))
                         (cl-loop for (_key x) on v by #'cddr
                                  do (walk x))))))
      (walk value))
    (nreverse refs)))

(defun elph-rpc-strip-refs (value)
  "Return a copy of VALUE, a JSON value, with its references blanked.
Two results that differ only in their references are `equal' once
stripped."
  (cond ((elph-rpc-ref-p value) :rpcref)
        ((vectorp value) (vconcat (mapcar #'elph-rpc-strip-refs value)))
        ((and (consp value) (keywordp (car value)))
         (cl-loop for (key x) on value by #'cddr
                  collect key collect (elph-rpc-strip-refs x)))
        (t value)))

;;;; Sessions

(cl-defstruct (elph-rpc--session
               (:constructor elph-rpc--make-session)
               (:copier nil))
  transport connection uri
  buffer          ; buffer that opened it, whose death drops it
  id              ; session id, once connected
  connecting      ; non-nil while `$/lean/rpc/connect' is in flight
  waiters         ; while connecting: list of (OK . FAIL)
  releases        ; references waiting to be released, in reverse
  dead)           ; non-nil once dropped

(defvar elph-rpc--sessions nil
  "The live RPC sessions, connected or connecting.")

(defvar elph-rpc--keep-alive-timer nil
  "Timer that keeps every session alive, while there is any.")

(defvar elph-rpc--release-timer nil
  "Timer that sends the waiting releases, or nil.")

(defun elph-rpc--find-session (connection uri)
  "Return the live session of CONNECTION for URI, or nil."
  (cl-find-if (lambda (session)
                (and (eq (elph-rpc--session-connection session) connection)
                     (equal (elph-rpc--session-uri session) uri)))
              elph-rpc--sessions))

(defun elph-rpc--get-session (transport connection uri)
  "Return the session of CONNECTION for URI, creating it if needed.
TRANSPORT is the connection's transport.  A new session is not
connected yet; see `elph-rpc--connect'."
  (or (elph-rpc--find-session connection uri)
      (let ((session (elph-rpc--make-session :transport transport
                                             :connection connection
                                             :uri uri
                                             :buffer (current-buffer))))
        (push session elph-rpc--sessions)
        (add-hook 'kill-buffer-hook #'elph-rpc-drop-buffer nil t)
        ;; Eglot closes the document before reverting the buffer,
        ;; which ends the file's worker on the server.
        (add-hook 'before-revert-hook #'elph-rpc-drop-buffer nil t)
        session)))

(defun elph-rpc--send (session method params)
  "Send the notification METHOD with PARAMS through SESSION's connection."
  (let ((transport (elph-rpc--session-transport session)))
    (funcall (elph-rpc-transport-notify transport)
             (elph-rpc--session-connection session) method params)))

(defun elph-rpc--connection-live-p (session)
  "Return non-nil if SESSION's connection can still be used."
  (ignore-errors
    (funcall (elph-rpc-transport-live-p (elph-rpc--session-transport session))
             (elph-rpc--session-connection session))))

(defun elph-rpc--drop-session (session)
  "Forget SESSION and its references; fail the calls waiting for it."
  (unless (elph-rpc--session-dead session)
    (let ((waiters (nreverse (elph-rpc--session-waiters session))))
      (setf (elph-rpc--session-dead session) t
            (elph-rpc--session-waiters session) nil
            (elph-rpc--session-releases session) nil)
      (setq elph-rpc--sessions (delq session elph-rpc--sessions))
      (unless elph-rpc--sessions
        (when elph-rpc--keep-alive-timer
          (cancel-timer elph-rpc--keep-alive-timer)
          (setq elph-rpc--keep-alive-timer nil)))
      (dolist (waiter waiters)
        (funcall (cdr waiter)
                 (list :code nil :message "RPC session closed"))))))

(defun elph-rpc-drop-buffer (&optional buffer)
  "Drop the RPC sessions opened from BUFFER, the current one by default.
LSP clients call this when they stop managing a buffer.  The server
ends the sessions itself, once it closes the document or misses their
keep-alive notifications."
  (let ((buffer (or buffer (current-buffer))))
    (dolist (session (copy-sequence elph-rpc--sessions))
      (when (eq (elph-rpc--session-buffer session) buffer)
        (elph-rpc--drop-session session)))))

(add-hook 'elph-restart-file-functions #'elph-rpc-drop-buffer -50)

(defun elph-rpc-drop-connection (connection)
  "Drop the RPC sessions of CONNECTION, for example when it shut down."
  (dolist (session (copy-sequence elph-rpc--sessions))
    (when (eq (elph-rpc--session-connection session) connection)
      (elph-rpc--drop-session session))))

(defun elph-rpc--keep-alive ()
  "Keep every connected session alive; drop those of dead connections."
  (dolist (session (copy-sequence elph-rpc--sessions))
    (cond ((not (elph-rpc--connection-live-p session))
           (elph-rpc--drop-session session))
          ((elph-rpc--session-id session)
           (ignore-errors
             (elph-rpc--send session "$/lean/rpc/keepAlive"
                             (list :uri (elph-rpc--session-uri session)
                                   :sessionId (elph-rpc--session-id
                                               session))))))))

(defun elph-rpc--start-keep-alive ()
  "Start the keep-alive timer unless it runs."
  (unless (memq elph-rpc--keep-alive-timer timer-list)
    (setq elph-rpc--keep-alive-timer
          (run-with-timer elph-rpc-keep-alive-interval
                          elph-rpc-keep-alive-interval
                          #'elph-rpc--keep-alive))))

(defun elph-rpc--connect (session ok fail)
  "Call OK with SESSION once it is connected, or FAIL with an error.
If SESSION is connected, call OK right away and return nil.  Otherwise
return a function that forgets OK and FAIL, for cancellation."
  (if (elph-rpc--session-id session)
      (progn (funcall ok session) nil)
    (let ((waiter (cons ok fail)))
      (push waiter (elph-rpc--session-waiters session))
      (unless (elph-rpc--session-connecting session)
        (setf (elph-rpc--session-connecting session) t)
        (let ((transport (elph-rpc--session-transport session)))
          (funcall
           (elph-rpc-transport-request transport)
           (elph-rpc--session-connection session)
           "$/lean/rpc/connect" (list :uri (elph-rpc--session-uri session))
           (lambda (result)
             (setf (elph-rpc--session-connecting session) nil)
             (let ((id (plist-get result :sessionId)))
               (cond
                ((elph-rpc--session-dead session))
                ((not id)
                 (let ((waiters (nreverse (elph-rpc--session-waiters
                                           session))))
                   (elph-rpc--drop-session session)
                   (dolist (waiter waiters)
                     (funcall (cdr waiter)
                              (list :code nil
                                    :message "no RPC session id")))))
                (t
                 (let ((waiters (nreverse (elph-rpc--session-waiters
                                           session))))
                   (setf (elph-rpc--session-id session) id
                         (elph-rpc--session-waiters session) nil)
                   (elph-rpc--start-keep-alive)
                   (dolist (waiter waiters)
                     (funcall (car waiter) session)))))))
           (lambda (error)
             (setf (elph-rpc--session-connecting session) nil)
             ;; Forget the session, so that the next call tries again.
             (let ((waiters (nreverse (elph-rpc--session-waiters session))))
               (setf (elph-rpc--session-waiters session) nil)
               (elph-rpc--drop-session session)
               (dolist (waiter waiters)
                 (funcall (cdr waiter) error)))))))
      (lambda ()
        (setf (elph-rpc--session-waiters session)
              (delq waiter (elph-rpc--session-waiters session)))))))

;;;; Results and releases

(cl-defstruct (elph-rpc-result
               (:constructor elph-rpc--make-result)
               (:copier nil))
  "The result of a remote procedure call.
`value' is the JSON result, `refs' the references in it that are
still held, `params' the TextDocumentPositionParams of the call, for
further calls about the same references; see `elph-rpc-call-at'.
`dependents' are the results disposed of along with this one; see
`elph-rpc-adopt'."
  session value refs params
  (owners 1)
  dependents)

(defun elph-rpc-result-live-p (result)
  "Return non-nil if RESULT's references can still be used in calls."
  (and (> (elph-rpc-result-owners result) 0)
       (not (elph-rpc--session-dead (elph-rpc-result-session result)))))

(defun elph-rpc-result-session-id (result)
  "Return the id of the session of RESULT."
  (elph-rpc--session-id (elph-rpc-result-session result)))

(defun elph-rpc-retain (result)
  "Add an owner to RESULT, who must call `elph-rpc-dispose' too.
Return RESULT."
  (cl-incf (elph-rpc-result-owners result))
  result)

(defun elph-rpc-dispose (result)
  "Remove an owner of RESULT; once it has none, release its references.
Releasing references of a dropped session does nothing."
  (when (> (elph-rpc-result-owners result) 0)
    (when (zerop (cl-decf (elph-rpc-result-owners result)))
      (elph-rpc--release (elph-rpc-result-session result)
                         (elph-rpc-result-refs result))
      (setf (elph-rpc-result-refs result) nil)
      (let ((dependents (nreverse (elph-rpc-result-dependents result))))
        (setf (elph-rpc-result-dependents result) nil)
        (mapc #'elph-rpc-dispose dependents)))))

(defun elph-rpc-adopt (parent child)
  "Make PARENT the owner of CHILD, another `elph-rpc-result'.
CHILD is disposed of once PARENT has no owner left.  This is for the
results of calls made with `elph-rpc-call-at' about PARENT's
references, such as the children of a trace, whose references are
needed exactly as long as PARENT's.  The caller gives up its
ownership of CHILD.  If PARENT has no owner left already, dispose of
CHILD now and return nil; otherwise return non-nil."
  (if (> (elph-rpc-result-owners parent) 0)
      (progn (push child (elph-rpc-result-dependents parent)) t)
    (elph-rpc-dispose child)
    nil))

(defun elph-rpc--release (session refs)
  "Queue the release of REFS of SESSION."
  (when (and refs
             (not (elph-rpc--session-dead session))
             (elph-rpc--session-id session))
    (setf (elph-rpc--session-releases session)
          (append (reverse refs) (elph-rpc--session-releases session)))
    (unless (memq elph-rpc--release-timer timer-list)
      (setq elph-rpc--release-timer
            (run-with-timer elph-rpc-release-delay nil
                            #'elph-rpc-flush-releases)))))

(defun elph-rpc-flush-releases ()
  "Send the references waiting to be released, one notification per session."
  (when elph-rpc--release-timer
    (cancel-timer elph-rpc--release-timer)
    (setq elph-rpc--release-timer nil))
  (dolist (session elph-rpc--sessions)
    (when-let* ((refs (elph-rpc--session-releases session)))
      (setf (elph-rpc--session-releases session) nil)
      (when (elph-rpc--connection-live-p session)
        (ignore-errors
          (elph-rpc--send session "$/lean/rpc/release"
                          (list :uri (elph-rpc--session-uri session)
                                :sessionId (elph-rpc--session-id session)
                                :refs (vconcat (nreverse refs)))))))))

;;;; Calls

(defun elph-rpc--call (session method params pos-params retry done)
  "Call METHOD with PARAMS in SESSION at POS-PARAMS; return a canceller.
If the session is gone on the server and RETRY is non-nil, reconnect
with a new session and try once more.  DONE is called once, as for
`elph-rpc-call', unless the canceller is called first."
  (let ((cancelled nil)
        (inner nil))
    (cl-labels
        ((finish (status payload)
           (unless cancelled
             (setq cancelled t inner nil)
             (funcall done status payload)))
         (send (session)
           (unless cancelled
             (let* ((transport (elph-rpc--session-transport session))
                    (connection (elph-rpc--session-connection session))
                    (id (elph-rpc--session-id session)))
               (setq
                inner
                (funcall
                 (elph-rpc-transport-request transport)
                 connection "$/lean/rpc/call"
                 (append pos-params
                         (list :sessionId id :method method :params params))
                 (lambda (value)
                   (let ((result (elph-rpc--make-result
                                  :session session :value value
                                  :refs (elph-rpc-collect-refs value)
                                  :params pos-params)))
                     (if cancelled
                         (elph-rpc-dispose result)
                       (finish 'ok result))))
                 (lambda (error)
                   (let ((buffer (elph-rpc--session-buffer session)))
                     (if (and retry (not cancelled)
                              (eql (plist-get error :code)
                                   elph-rpc-needs-reconnect)
                              (buffer-live-p buffer))
                         (progn
                           (setq retry nil)
                           (elph-rpc--drop-session session)
                           (with-current-buffer buffer
                             (attempt (elph-rpc--get-session
                                       transport connection
                                       (elph-rpc--session-uri session)))))
                       (finish 'error error)))))))))
         (attempt (session)
           (when-let* ((forget (elph-rpc--connect session #'send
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

(defun elph-rpc-call (method params done)
  "Call the Lean procedure METHOD at point; return a canceller.

METHOD is a string such as \"Lean.Widget.getInteractiveGoals\".  PARAMS
is its JSON parameters, or a function of the LSP
TextDocumentPositionParams of point that returns them.

DONE is called once with `ok' and a `elph-rpc-result', which the
caller owns and must eventually pass to `elph-rpc-dispose', or with
`error' and an error object (a plist with `:message') or a string.  It
is never called after the returned function has been called; a result
arriving later is disposed of."
  (if-let* ((context (elph-rpc--context)))
      (let* ((transport (car context))
             (connection (cdr context))
             (pos-params (funcall (elph-rpc-transport-position-params
                                   transport)))
             (uri (plist-get (plist-get pos-params :textDocument) :uri))
             (session (elph-rpc--get-session transport connection uri)))
        (elph-rpc--call session method
                        (if (functionp params) (funcall params pos-params)
                          params)
                        pos-params t done))
    (funcall done 'error "no language server")
    nil))

(defun elph-rpc-call-at (result method params done)
  "Call METHOD with PARAMS in the session and at the position of RESULT.
This is for procedures that take references held by RESULT, such as
the `info' of a subexpression of a goal.  There is no reconnection: a
new session would not know the references.  DONE and the return value
are as for `elph-rpc-call'."
  (if (elph-rpc-result-live-p result)
      (elph-rpc--call (elph-rpc-result-session result) method params
                      (elph-rpc-result-params result) nil done)
    (funcall done 'error "RPC session closed")
    nil))

;;;; Plain LSP requests

;; The transports also carry the requests of LSP itself, so that other
;; parts of ELPH, such as the info view's Hover section, need not know
;; which LSP client manages a buffer.

(defun elph-rpc-lsp-supports-p (method)
  "Return non-nil if the server managing this buffer handles METHOD.
METHOD is an LSP request such as \"textDocument/hover\".  Return nil if
no server manages the buffer; see the transport's `supports-p'."
  (when-let* ((context (elph-rpc--context)))
    (let ((supports (elph-rpc-transport-supports-p (car context))))
      (or (null supports)
          (ignore-errors (funcall supports (cdr context) method))))))

(defun elph-rpc-lsp-capability (&rest keys)
  "Return the server capability at KEYS, a path of keywords, or nil.
For example, (elph-rpc-lsp-capability :semanticTokensProvider :legend)
returns the legend of the server's semantic tokens.  Return nil if no
server manages the buffer, if the server does not announce the
capability, if the client ignores it, or if the transport cannot tell;
see the transport's `capability'."
  (when-let* ((context (elph-rpc--context))
              (capability (elph-rpc-transport-capability (car context))))
    (ignore-errors (funcall capability (cdr context) keys))))

(defun elph-rpc-lsp-request (method params done)
  "Send the LSP request METHOD about point; return a canceller.

METHOD is a string such as \"textDocument/hover\".  PARAMS is its JSON
parameters, or a function of the LSP TextDocumentPositionParams of
point that returns them (`identity' for requests that take just
these).  The server is brought up to date with the buffer first.

DONE is called once with `ok' and the JSON result (nil for null), or
with `error' and an error object (a plist with `:message') or a
string.  It is never called after the returned function has been
called; that function also asks the server to cancel the request."
  (if-let* ((context (elph-rpc--context)))
      (let* ((transport (car context))
             (pos-params (funcall (elph-rpc-transport-position-params
                                   transport)))
             (finished nil)
             (inner
              (funcall (elph-rpc-transport-request transport)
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

(defun elph-rpc-uri-to-file (uri)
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

(defun elph-rpc-restart-file ()
  "Have the server managing this buffer restart its processing of it.
See the `restart-file' function of `elph-rpc-transport'.  Return
non-nil if the restart was requested, nil if no server manages the
buffer or its transport cannot restart files."
  (when-let* ((context (elph-rpc--context))
              (restart (elph-rpc-transport-restart-file (car context))))
    (funcall restart (cdr context))
    t))

;;;; Diagnostics

;; `Lean.Widget.getInteractiveDiagnostics' answers at once with the
;; diagnostics the server has so far, without waiting for the requested
;; lines to be elaborated; the client is expected to call it again
;; whenever the plain diagnostics change (see `handleGetInteractive
;; DiagnosticsRequest' in Lean's Server/FileWorker.lean).  LSP clients
;; tell their users about such changes through this hook.

(defvar elph-rpc-diagnostics-functions nil
  "Functions called when a document's diagnostics may have changed.
Each is called with the buffer of the document, after the server has
published diagnostics for it and when it finishes processing it.
ELPH's LSP clients run it, see `elph-rpc-diagnostics-changed'.")

(defun elph-rpc-diagnostics-changed (buffer)
  "Run `elph-rpc-diagnostics-functions' with BUFFER, if live."
  (when (buffer-live-p buffer)
    (with-demoted-errors "Error in `elph-rpc-diagnostics-functions': %S"
      (run-hook-with-args 'elph-rpc-diagnostics-functions buffer))))

(defvar elph-rpc-publish-diagnostics-functions nil
  "Functions called with the diagnostics a server publishes.
Each is called with the buffer of the document and the diagnostics of
a `textDocument/publishDiagnostics' notification: a vector of LSP
Diagnostic objects as plists, the whole set of the document's current
diagnostics, as received from the server.  ELPH's LSP clients run it,
see `elph-rpc-diagnostics-published'.")

(defun elph-rpc-diagnostics-published (buffer diagnostics)
  "Tell ELPH that the server published DIAGNOSTICS for BUFFER.
Run `elph-rpc-publish-diagnostics-functions', then
`elph-rpc-diagnostics-functions'.  DIAGNOSTICS is as for the former."
  (when (buffer-live-p buffer)
    (with-demoted-errors "Error in `elph-rpc-publish-diagnostics-functions': %S"
      (run-hook-with-args 'elph-rpc-publish-diagnostics-functions
                          buffer diagnostics))
    (elph-rpc-diagnostics-changed buffer)))

(defun elph-rpc-describe-trace-placeholders (message)
  "Return MESSAGE, a plain diagnostic message, with traces described.
When the client announces `hasWidgets' (see `elph-rpc-has-widgets'),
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

(provide 'elph-rpc)

;;; elph-rpc.el ends here
