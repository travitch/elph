;;; nael-eglot.el --- Eglot for Nael  -*- lexical-binding: t; -*-

;; Copyright © 2024 Free Software Foundation, Inc.
;; Copyright © 2025 Mekeor Melire

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; This file configures `eglot' and `eldoc' for `nael-mode'.  Not only
;; but in particular, it defines the function
;; `nael-eglot-configure-when-managed' which is meant to be locally
;; hooked onto `eglot-managed-mode-hook' in Nael buffers.  When
;; called, it teaches Eglot about some LSP requests information (such
;; as information about the proof goals at point) that are special to
;; the Lean LSP server; and it teaches ElDoc how to display this
;; information.  Lean's `$/lean/fileProgress' notifications are
;; handled by a method of `nael-eglot-server' and displayed by
;; `nael-progress'.  Lean's remote procedure calls, which the info
;; view uses, go through the transport registered with `nael-rpc'.
;; Lean's semantic tokens are requested by `nael-semantic' rather than
;; by `eglot-semantic-tokens-mode', which is turned off meanwhile.
;; Files whose imports changed are restarted by `nael-restart', through
;; `nael-eglot--restart-file'.

;;; Code:

(require 'eglot)
(require 'subr-x)
(require 'treesit)

(require 'nael)
(require 'nael-checked)
(require 'nael-progress)
(require 'nael-restart)
(require 'nael-rpc)
(require 'nael-semantic)

(defgroup nael-eglot nil
  "`eglot' and `eldoc' configured for `nael-mode'."
  :group 'nael
  :group 'eglot
  :link '(emacs-library-link :tag "Source Lisp File" "nael-eglot.el")
  :prefix "nael-eglot-")

(defface nael-eglot-eldoc-header
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Face for section-headers of Nael-specific ElDoc documentations."
  :group 'nael-eglot)

(defvar nael-eglot-eldoc-fontify-buffer "*Nael Eglot ElDoc Fontify*"
  "Name of buffer that is reused in order to fontify Nael code.")

(defun nael-eglot-eldoc-fontify (string)
  "Apply Nael font-lock rules to STRING.

A goal is not a whole Lean module, so most of it ends up inside an
ERROR node of the parse tree.  The font-lock queries still match
within such a node, which suffices to highlight the terms that a goal
is made of."
  (with-current-buffer
      (get-buffer-create nael-eglot-eldoc-fontify-buffer)
    (erase-buffer)
    (insert string)
    ;; Query the grammar quietly: unlike `nael-grammar-ready-p', this
    ;; neither offers to install it nor warns about it, which would be
    ;; inappropriate in an ElDoc callback.
    (when (treesit-ready-p 'lean t)
      (setq-local treesit-primary-parser
                  (treesit-parser-create 'lean))
      ;; Copy the settings because the recomputation below writes the
      ;; enablement of each feature into them, while `nael-mode'
      ;; buffers share those of `nael--font-lock-settings'.
      (setq-local treesit-font-lock-settings
                  (mapcar #'copy-sequence nael--font-lock-settings))
      (setq-local treesit-font-lock-feature-list
                  nael-font-lock-feature-list)
      (treesit-font-lock-recompute-features)
      (treesit-font-lock-fontify-region (point-min) (point-max)))
    (buffer-string)))

(defun nael-eglot-eldoc-goal-fn (cb get)
  "Construct ElDoc CB handler function for Lean LSP goal response with GET."
  (lambda (response)
    (apply
     cb
     (if-let*
         ((goals (funcall get response :goals))
          ((not (seq-empty-p goals)))
          (first-goal (seq-first goals))
          (first-goal (nael-eglot-eldoc-fontify first-goal)))
         (list (concat
                ;; Propertize `\n' so that `:extend' works.
                (propertize "Tactic state:\n"
                            'face 'nael-eglot-eldoc-header)
                "\n"
                ;; Avoid rendering `first-goal' twice.
                (replace-regexp-in-string "^" "  " first-goal)
                (seq-mapcat
                 (lambda (goal)
                   (concat "\n\n" (replace-regexp-in-string
                                   "^" "  "
                                   (nael-eglot-eldoc-fontify goal))))
                 (seq-drop goals 1) 'string))
               :echo first-goal)
       (list nil)))))

(defvar-local nael-eglot--inflight nil
  "Alist mapping each request method to the id of its pending request.

There is at most one pending request per method: issuing a new one
cancels its predecessor; see `nael-eglot--request'.")

(defun nael-eglot--request (method handler)
  "Request METHOD at point and call HANDLER with the response.

HANDLER is called with nil if the request fails.  It is not called at
all if the response no longer applies by the time it arrives: when a
newer request for METHOD has been issued, when point has moved, or when
the buffer has been edited.  ElDoc waits for every backend before
displaying anything, so withholding the callback this way keeps the
whole outdated display off the screen, and leaves what is shown there
until the current position's documentation is ready.

Without this, every cursor stop's response is displayed, even after
point has left the line it describes: stepping through a proof shows
each goal late, then replaces it with the right one moments later.

Any pending request for METHOD is cancelled with `$/cancelRequest',
which the Lean server honours, so that responses nobody will see do
not hold up the one that matters."
  (let* ((server (eglot--current-server-or-lose))
         (buffer (current-buffer))
         (pos (point))
         (tick (buffer-chars-modified-tick))
         (pending (alist-get method nael-eglot--inflight))
         (id nil)
         (current-p
          (lambda ()
            (and (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (prog1 (and (eql (alist-get method nael-eglot--inflight)
                                    id)
                               (= (point) pos)
                               (= (buffer-chars-modified-tick) tick))
                     (when (eql (alist-get method nael-eglot--inflight)
                                id)
                       (setf (alist-get method nael-eglot--inflight
                                        nil t)
                             nil)))))))
         (respond
          (lambda (response)
            (when (funcall current-p)
              (with-current-buffer buffer
                (funcall handler response))))))
    (when pending
      (jsonrpc-notify server :$/cancelRequest (list :id pending)))
    (setq id (car (jsonrpc-async-request
                   server method (eglot--TextDocumentPositionParams)
                   :success-fn respond
                   ;; Includes the server's reply to a cancellation,
                   ;; which `current-p' then rejects.
                   :error-fn (lambda (&rest _) (funcall respond nil))
                   :timeout-fn (lambda () (funcall respond nil)))))
    (setf (alist-get method nael-eglot--inflight) id)))

(defun nael-eglot-eldoc-goal (cb &rest _)
  "ElDoc documentation function for plain goal.

Callback CB is provided to any member of
`eldoc-documentation-functions'.

The request target path is `$/lean/plainGoal' as documented here:
https://leanprover-community.github.io/mathlib4_docs/Lean/Data/Lsp/\
Extra.html#Lean.Lsp.PlainGoal"
  (nael-eglot--request :$/lean/plainGoal
                       (nael-eglot-eldoc-goal-fn cb #'plist-get))
  t)

(defun nael-eglot-eldoc-term-goal-fn (cb get format)
  "Construct ElDoc CB handler function for Lean LSP term-goal response.

Use callback CB, GET to access a slot of the response, and FORMAT as
function to format / render a string, possibly with markup."
  (lambda (response)
    (apply
     cb
     (if-let*
         ((goal (funcall get response :goal))
          ((not (string= "" goal)))
          (doc (funcall format goal)))
         (list (concat
                ;; Propertize `\n' so that `:extend' works.
                (propertize "Expected type:\n"
                            'face 'nael-eglot-eldoc-header)
                "\n" (replace-regexp-in-string "^" "  " doc))
               ;; Don't echo any docstring at all.
               :echo 'skip)
       (list nil)))))

(defun nael-eglot-eldoc-term-goal (cb &rest _)
  "ElDoc documentation function for plain goal.

Callback CB is provided to any member of
`eldoc-documentation-functions'.

The request target path is `$/lean/plainTermGoal' as documented here:
https://leanprover-community.github.io/mathlib4_docs/Lean/Data/Lsp/\
Extra.html#Lean.Lsp.PlainTermGoal"
  (nael-eglot--request :$/lean/plainTermGoal
                       (nael-eglot-eldoc-term-goal-fn
                        cb #'plist-get #'eglot--format-markup))
  t)

;;;; Lean's RPC protocol

(defun nael-eglot--rpc-connection ()
  "Return the Eglot server managing the current buffer, or nil."
  (and (eglot-managed-p) (eglot-current-server)))

(defun nael-eglot--rpc-position-params ()
  "Return the TextDocumentPositionParams of point, after syncing changes."
  ;; Changes are sent to the server on an idle timer; make sure the
  ;; position refers to the text the server knows.
  (eglot--signal-textDocument/didChange)
  (eglot--TextDocumentPositionParams))

(defun nael-eglot--rpc-request (server method params success error)
  "Send the request METHOD with PARAMS to SERVER; return a canceller.
Call SUCCESS with the result or ERROR with the error object.  There is
no timeout: Lean answers requests at positions it has not elaborated
yet once it has."
  (let ((id (car (jsonrpc-async-request
                  server method params
                  :success-fn success
                  :error-fn error
                  :timeout nil))))
    (lambda ()
      (when (jsonrpc-running-p server)
        (jsonrpc-notify server :$/cancelRequest (list :id id))))))

(defun nael-eglot--rpc-notify (server method params)
  "Send the notification METHOD with PARAMS to SERVER, if it runs."
  (when (jsonrpc-running-p server)
    (jsonrpc-notify server method params)))

(defconst nael-eglot--method-capabilities
  '(("textDocument/hover" . :hoverProvider)
    ("textDocument/documentSymbol" . :documentSymbolProvider)
    ("textDocument/semanticTokens/full" . :semanticTokensProvider))
  "Alist mapping LSP request methods to the server capability they need.")

(defun nael-eglot--supports-p (_server method)
  "Return non-nil if the current buffer's server handles METHOD.
Respects `eglot-ignored-server-capabilities'.  Methods without a known
capability are assumed to be handled."
  (if-let* ((capability (cdr (assoc method nael-eglot--method-capabilities))))
      (eglot-server-capable capability)
    t))

(defun nael-eglot--capability (_server keys)
  "Return the capability at KEYS of the current buffer's server.
Respects `eglot-ignored-server-capabilities'."
  (apply #'eglot-server-capable keys))

(defun nael-eglot--did-open-params ()
  "Return the parameters of `textDocument/didOpen' for restarting the buffer.
They are Eglot's, plus `dependencyBuildMode' \"once\" (Lean's
`LeanDidOpenTextDocumentParams'), which has Lean rebuild the imports
that are out of date, once."
  (list :textDocument (eglot--TextDocumentItem)
        :dependencyBuildMode "once"))

(defun nael-eglot--restart-file (server)
  "Have SERVER restart its processing of the current buffer's file.
Close the document and open it again, with the current text of the
buffer, as `nael-restart-file' wants.

Eglot cannot add a parameter to its `textDocument/didOpen', so this
sends the notifications itself and resets the state of the buffer
that Eglot's own `eglot--signal-textDocument/didClose' and
`eglot--signal-textDocument/didOpen' reset: these are internals of
Eglot, kept to this function.  Pending changes are dropped rather than
sent, as Eglot's didOpen does: the text that didOpen sends includes
them, and the idle timer that would send them finds nothing to send."
  (eglot--signal-textDocument/didClose)
  (setq eglot--recent-changes nil
        eglot--docver 0
        eglot--TextDocumentIdentifier-cache nil)
  (eglot--flymake-reset)
  (jsonrpc-notify server :textDocument/didOpen (nael-eglot--did-open-params)))

(nael-rpc-register-transport
 (nael-rpc-make-transport
  :name 'eglot
  :connection #'nael-eglot--rpc-connection
  :live-p #'jsonrpc-running-p
  :position-params #'nael-eglot--rpc-position-params
  :request #'nael-eglot--rpc-request
  :notify #'nael-eglot--rpc-notify
  :supports-p #'nael-eglot--supports-p
  :capability #'nael-eglot--capability
  :restart-file #'nael-eglot--restart-file))

(defun nael-eglot--rpc-when-managed ()
  "Drop the RPC sessions of the current buffer once Eglot stops managing it.
Also forget whether its imports are out of date.  Meant for
`eglot-managed-mode-hook', which also runs when the server shuts down."
  (unless (eglot-managed-p)
    (nael-rpc-drop-buffer)
    (nael-restart-clear)))

(add-hook 'eglot-managed-mode-hook #'nael-eglot--rpc-when-managed)

;;;; Semantic highlighting

;; `nael-semantic' requests Lean's semantic tokens through the
;; transport above and hands highlighting over from tree-sitter to
;; them.  `eglot-semantic-tokens-mode', which Eglot turns on in every
;; buffer it manages, would add the same faces on top of tree-sitter's
;; once more: it is kept off while `nael-semantic-mode' is on.

(defun nael-eglot--semantic-when-managed ()
  "Turn `nael-semantic-mode' on or off as Eglot manages the buffer or not.
Meant for `eglot-managed-mode-hook', which Eglot runs after turning on
`eglot-semantic-tokens-mode'."
  (nael-semantic-when-managed (eglot-managed-p)))

(add-hook 'eglot-managed-mode-hook #'nael-eglot--semantic-when-managed)

(defun nael-eglot--semantic-mode-changed ()
  "Turn Eglot's semantic tokens off while `nael-semantic-mode' is on.
Turn them on again when it is turned off in a managed buffer, for
example when `nael-semantic-highlighting' is set to nil."
  (when (eglot-managed-p)
    (if nael-semantic-mode
        (when eglot-semantic-tokens-mode
          (eglot-semantic-tokens-mode -1))
      (unless eglot-semantic-tokens-mode
        (eglot-semantic-tokens-mode 1)))))

(add-hook 'nael-semantic-mode-hook #'nael-eglot--semantic-mode-changed)

(defun nael-eglot--keep-semantic-tokens-off ()
  "Turn `eglot-semantic-tokens-mode' off again if `nael-semantic-mode' is on.
Eglot turns it on when it starts managing a buffer and after a revert."
  (when (and eglot-semantic-tokens-mode
             (bound-and-true-p nael-semantic-mode))
    (eglot-semantic-tokens-mode -1)))

(add-hook 'eglot-semantic-tokens-mode-hook
          #'nael-eglot--keep-semantic-tokens-off)

(defclass nael-eglot-server (eglot-lsp-server) ()
  "Eglot connection to a Lean language server.

Eglot represents the connection to the server of `nael-mode' buffers
by an instance of this class, so that methods specialized on it can
implement the Lean-specific extensions of LSP, such as the client
capabilities below.")

(cl-defmethod eglot-handle-request
  ((server nael-eglot-server)
   (_method (eql workspace/semanticTokens/refresh)) &rest _)
  "Request the semantic tokens of SERVER's buffers anew.
Lean sends this while it elaborates a document, since it only reports
the tokens of the part processed so far.  The requests are coalesced
by `nael-semantic-refresh'.  Reply null."
  (dolist (buffer (eglot--managed-buffers server))
    (nael-semantic-refresh buffer))
  nil)

(defvar nael-infoview-mode)

;;;###autoload
(defun nael-eglot-configure-when-managed ()
  "Buffer-locally set up ElDoc and Eglot for Nael.

Use ElDoc documentation strategy `compose' and add ElDoc documentation
functions for goal and term goal, unless `nael-infoview-mode' shows
them instead.

`eglot-managed-mode-hook' also runs when Eglot stops managing the
buffer; then remove the functions, which would fail without a server."
  (interactive)
  (if (or (not (eglot-managed-p))
          (bound-and-true-p nael-infoview-mode))
      (progn
        (remove-hook 'eldoc-documentation-functions
                     #'nael-eglot-eldoc-goal 'local)
        (remove-hook 'eldoc-documentation-functions
                     #'nael-eglot-eldoc-term-goal 'local))
    (setq-local eldoc-documentation-strategy
                #'eldoc-documentation-compose)
    (add-hook 'eldoc-documentation-functions
              #'nael-eglot-eldoc-goal -90 'local)
    (add-hook 'eldoc-documentation-functions
              #'nael-eglot-eldoc-term-goal -80 'local)))

;;;###autoload
(defun nael-eglot-configure-when-initialized (_)
  "Buffer-locally correct Eglot's expectations on Lean LSP server.

Since `lake serve' does not output anything, instruct Eglot to not wait
for any output."
  (setq-local eglot-sync-connect
              nil))

(cl-defmethod eglot-client-capabilities ((server nael-eglot-server))
  "Announce Lean-specific capabilities in addition to Eglot's for SERVER."
  ;; Not `incrementalDiagnosticSupport': Eglot's handler of
  ;; `textDocument/publishDiagnostics' replaces a document's
  ;; diagnostics instead of appending to them.  Not
  ;; `silentDiagnosticSupport' either: silent diagnostics would have
  ;; to be filtered out before they reach Flymake.
  (append (cl-call-next-method server)
          (list :lean (list :rpcWireFormat "v1"))))

(defun nael-eglot--progress-when-managed ()
  "Remove the display of Lean's progress once Eglot stops managing.
Meant for the buffer-local `eglot-managed-mode-hook', which also runs
when the server shuts down or the buffer is killed."
  (unless (eglot-managed-p)
    (nael-progress-clear)
    (remove-hook 'eglot-managed-mode-hook
                 #'nael-eglot--progress-when-managed t)))

(cl-defmethod eglot-handle-notification
  ((server nael-eglot-server) (_method (eql $/lean/fileProgress))
   &key textDocument processing &allow-other-keys)
  "Display the ranges of a document that SERVER is still PROCESSING.
TEXTDOCUMENT identifies the document and its version; reports for a
version older than the buffer's are ignored, since the buffer has
changed and a newer report is due.  See `nael-progress-update'."
  (when-let* ((uri (plist-get textDocument :uri))
              (path (expand-file-name (eglot-uri-to-path uri)))
              (buffer (eglot--find-buffer-visiting server path)))
    (with-current-buffer buffer
      (let ((version (plist-get textDocument :version)))
        (unless (and (integerp version) (< version eglot--docver))
          (add-hook 'eglot-managed-mode-hook
                    #'nael-eglot--progress-when-managed nil t)
          (nael-progress-update
           buffer (nael-progress-ranges-from-lsp processing))
          (when (seq-empty-p processing)
            (nael-rpc-diagnostics-changed buffer)))))))

;; The initialization option `hasWidgets' (see `nael-rpc-has-widgets')
;; makes Lean keep the structure of messages for
;; `Lean.Widget.getInteractiveDiagnostics': without it, they are mere
;; text, without expressions, goals or expandable traces.  With it,
;; Lean renders each trace in `textDocument/publishDiagnostics', which
;; is what Flymake shows, as the placeholder "(trace)", since widget
;; clients are expected to fetch the interactive message instead.  The
;; method below replaces these placeholders with a pointer to the info
;; view, and tells the info view that diagnostics changed.

(cl-defmethod eglot-initialization-options ((server nael-eglot-server))
  "Add `hasWidgets' to the initialization options of SERVER.
See `nael-rpc-has-widgets'.  An explicit `hasWidgets' among the
options of `nael-eglot-contact' takes precedence."
  (let ((options (cl-call-next-method server)))
    (cond
     ((not nael-rpc-has-widgets) options)
     ((and (hash-table-p options) (hash-table-empty-p options))
      (list :hasWidgets t))
     ((hash-table-p options)
      (if (or (gethash "hasWidgets" options) (gethash :hasWidgets options)
              (gethash 'hasWidgets options))
          options
        (let ((copy (copy-hash-table options)))
          (puthash (if (cl-some #'stringp (hash-table-keys options))
                       "hasWidgets" 'hasWidgets)
                   t copy)
          copy)))
     ((and (consp options) (keywordp (car options)))
      (if (plist-member options :hasWidgets) options
        (append options (list :hasWidgets t))))
     (t options))))

(cl-defmethod eglot-handle-notification
  ((server nael-eglot-server) (method (eql textDocument/publishDiagnostics))
   &rest args &key uri diagnostics &allow-other-keys)
  "Handle the diagnostics that SERVER publishes for the document URI.
Describe the trace placeholders in DIAGNOSTICS for Flymake (see
`nael-rpc-describe-trace-placeholders'), let Eglot handle them, and
tell Nael with `nael-rpc-diagnostics-published'.  METHOD and ARGS are passed on."
  (when nael-rpc-has-widgets
    (setq args (plist-put
                (copy-sequence args) :diagnostics
                (vconcat
                 (seq-map (lambda (diagnostic)
                            (let ((message (plist-get diagnostic :message)))
                              (if (stringp message)
                                  (plist-put (copy-sequence diagnostic)
                                             :message
                                             (nael-rpc-describe-trace-placeholders
                                              message))
                                diagnostic)))
                          diagnostics)))))
  (apply #'cl-call-next-method server method args)
  (when-let* ((uri)
              (path (expand-file-name (eglot-uri-to-path uri)))
              (buffer (eglot--find-buffer-visiting server path)))
    (nael-rpc-diagnostics-published buffer diagnostics)))

(defcustom nael-eglot-contact (list "lake" "serve")
  "Contact for Eglot server program for `nael-mode'.

See `eglot-server-programs' for requirements of CONTACT.  Unless
CONTACT itself names a class, Eglot represents the connection by an
instance of `nael-eglot-server'."
  :type '(choice (repeat :tag "(PROGRAM [ARGS...])" string)
                 (sexp :tag "Other"))
  :group 'nael-eglot)

(defun nael-eglot-server-program (&optional _interactive _project)
  "Return the contact for `eglot-server-programs' for `nael-mode'.

This is `nael-eglot-contact' marked to be represented by an instance
of `nael-eglot-server', unless it already names a class."
  (let ((contact nael-eglot-contact))
    (if (and (consp contact)
             (symbolp (car contact))
             (not (keywordp (car contact))))
        contact
      (cons 'nael-eglot-server contact))))

(add-to-list 'eglot-server-programs
             (cons 'nael-mode #'nael-eglot-server-program))

(provide 'nael-eglot)

;;; nael-eglot.el ends here
