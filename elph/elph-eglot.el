;;; elph-eglot.el --- Eglot for ELPH  -*- lexical-binding: t; -*-

;; Copyright © 2024 Free Software Foundation, Inc.
;; Copyright © 2025 Mekeor Melire

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; This file configures `eglot' and `eldoc' for `elph-mode'.  Not only
;; but in particular, it defines the function
;; `elph-eglot-configure-when-managed' which is meant to be locally
;; hooked onto `eglot-managed-mode-hook' in ELPH buffers.  When
;; called, it teaches Eglot about some LSP requests information (such
;; as information about the proof goals at point) that are special to
;; the Lean LSP server; and it teaches ElDoc how to display this
;; information.  Lean's `$/lean/fileProgress' notifications are
;; handled by a method of `elph-eglot-server' and displayed by
;; `elph-progress'.  Lean's remote procedure calls, which the info
;; view uses, go through the transport registered with `elph-rpc'.
;; Lean's semantic tokens are requested by `elph-semantic' rather than
;; by `eglot-semantic-tokens-mode', which is turned off meanwhile.
;; Files whose imports changed are restarted by `elph-restart', through
;; `elph-eglot--restart-file'.

;;; Code:

(require 'eglot)
(require 'subr-x)
(require 'treesit)

(require 'elph)
(require 'elph-checked)
(require 'elph-progress)
(require 'elph-restart)
(require 'elph-rpc)
(require 'elph-semantic)

(defgroup elph-eglot nil
  "`eglot' and `eldoc' configured for `elph-mode'."
  :group 'elph
  :group 'eglot
  :link '(emacs-library-link :tag "Source Lisp File" "elph-eglot.el")
  :prefix "elph-eglot-")

(defface elph-eglot-eldoc-header
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Face for section-headers of ELPH-specific ElDoc documentations."
  :group 'elph-eglot)

(defvar elph-eglot-eldoc-fontify-buffer "*ELPH Eglot ElDoc Fontify*"
  "Name of buffer that is reused in order to fontify ELPH code.")

(defun elph-eglot-eldoc-fontify (string)
  "Apply ELPH font-lock rules to STRING.

A goal is not a whole Lean module, so most of it ends up inside an
ERROR node of the parse tree.  The font-lock queries still match
within such a node, which suffices to highlight the terms that a goal
is made of."
  (with-current-buffer
      (get-buffer-create elph-eglot-eldoc-fontify-buffer)
    (erase-buffer)
    (insert string)
    ;; Query the grammar quietly: unlike `elph-grammar-ready-p', this
    ;; neither offers to install it nor warns about it, which would be
    ;; inappropriate in an ElDoc callback.
    (when (treesit-ready-p 'lean t)
      (setq-local treesit-primary-parser
                  (treesit-parser-create 'lean))
      ;; Copy the settings because the recomputation below writes the
      ;; enablement of each feature into them, while `elph-mode'
      ;; buffers share those of `elph--font-lock-settings'.
      (setq-local treesit-font-lock-settings
                  (mapcar #'copy-sequence elph--font-lock-settings))
      (setq-local treesit-font-lock-feature-list
                  elph-font-lock-feature-list)
      (treesit-font-lock-recompute-features)
      (treesit-font-lock-fontify-region (point-min) (point-max)))
    (buffer-string)))

(defun elph-eglot-eldoc-goal-fn (cb get)
  "Construct ElDoc CB handler function for Lean LSP goal response with GET."
  (lambda (response)
    (apply
     cb
     (if-let*
         ((goals (funcall get response :goals))
          ((not (seq-empty-p goals)))
          (first-goal (seq-first goals))
          (first-goal (elph-eglot-eldoc-fontify first-goal)))
         (list (concat
                ;; Propertize `\n' so that `:extend' works.
                (propertize "Tactic state:\n"
                            'face 'elph-eglot-eldoc-header)
                "\n"
                ;; Avoid rendering `first-goal' twice.
                (replace-regexp-in-string "^" "  " first-goal)
                (seq-mapcat
                 (lambda (goal)
                   (concat "\n\n" (replace-regexp-in-string
                                   "^" "  "
                                   (elph-eglot-eldoc-fontify goal))))
                 (seq-drop goals 1) 'string))
               :echo first-goal)
       (list nil)))))

(defvar-local elph-eglot--inflight nil
  "Alist mapping each request method to the id of its pending request.

There is at most one pending request per method: issuing a new one
cancels its predecessor; see `elph-eglot--request'.")

(defun elph-eglot--request (method handler)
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
         (pending (alist-get method elph-eglot--inflight))
         (id nil)
         (current-p
          (lambda ()
            (and (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (prog1 (and (eql (alist-get method elph-eglot--inflight)
                                    id)
                               (= (point) pos)
                               (= (buffer-chars-modified-tick) tick))
                     (when (eql (alist-get method elph-eglot--inflight)
                                id)
                       (setf (alist-get method elph-eglot--inflight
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
    (setf (alist-get method elph-eglot--inflight) id)))

(defun elph-eglot-eldoc-goal (cb &rest _)
  "ElDoc documentation function for plain goal.

Callback CB is provided to any member of
`eldoc-documentation-functions'.

The request target path is `$/lean/plainGoal' as documented here:
https://leanprover-community.github.io/mathlib4_docs/Lean/Data/Lsp/\
Extra.html#Lean.Lsp.PlainGoal"
  (elph-eglot--request :$/lean/plainGoal
                       (elph-eglot-eldoc-goal-fn cb #'plist-get))
  t)

(defun elph-eglot-eldoc-term-goal-fn (cb get format)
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
                            'face 'elph-eglot-eldoc-header)
                "\n" (replace-regexp-in-string "^" "  " doc))
               ;; Don't echo any docstring at all.
               :echo 'skip)
       (list nil)))))

(defun elph-eglot-eldoc-term-goal (cb &rest _)
  "ElDoc documentation function for plain goal.

Callback CB is provided to any member of
`eldoc-documentation-functions'.

The request target path is `$/lean/plainTermGoal' as documented here:
https://leanprover-community.github.io/mathlib4_docs/Lean/Data/Lsp/\
Extra.html#Lean.Lsp.PlainTermGoal"
  (elph-eglot--request :$/lean/plainTermGoal
                       (elph-eglot-eldoc-term-goal-fn
                        cb #'plist-get #'eglot--format-markup))
  t)

;;;; Lean's RPC protocol

(defun elph-eglot--rpc-connection ()
  "Return the Eglot server managing the current buffer, or nil."
  (and (eglot-managed-p) (eglot-current-server)))

(defun elph-eglot--rpc-position-params ()
  "Return the TextDocumentPositionParams of point, after syncing changes."
  ;; Changes are sent to the server on an idle timer; make sure the
  ;; position refers to the text the server knows.
  (eglot--signal-textDocument/didChange)
  (eglot--TextDocumentPositionParams))

(defun elph-eglot--rpc-request (server method params success error)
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

(defun elph-eglot--rpc-notify (server method params)
  "Send the notification METHOD with PARAMS to SERVER, if it runs."
  (when (jsonrpc-running-p server)
    (jsonrpc-notify server method params)))

(defconst elph-eglot--method-capabilities
  '(("textDocument/hover" . :hoverProvider)
    ("textDocument/documentSymbol" . :documentSymbolProvider)
    ("textDocument/semanticTokens/full" . :semanticTokensProvider))
  "Alist mapping LSP request methods to the server capability they need.")

(defun elph-eglot--supports-p (_server method)
  "Return non-nil if the current buffer's server handles METHOD.
Respects `eglot-ignored-server-capabilities'.  Methods without a known
capability are assumed to be handled."
  (if-let* ((capability (cdr (assoc method elph-eglot--method-capabilities))))
      (eglot-server-capable capability)
    t))

(defun elph-eglot--capability (_server keys)
  "Return the capability at KEYS of the current buffer's server.
Respects `eglot-ignored-server-capabilities'."
  (apply #'eglot-server-capable keys))

(defun elph-eglot--did-open-params ()
  "Return the parameters of `textDocument/didOpen' for restarting the buffer.
They are Eglot's, plus `dependencyBuildMode' \"once\" (Lean's
`LeanDidOpenTextDocumentParams'), which has Lean rebuild the imports
that are out of date, once."
  (list :textDocument (eglot--TextDocumentItem)
        :dependencyBuildMode "once"))

(defun elph-eglot--restart-file (server)
  "Have SERVER restart its processing of the current buffer's file.
Close the document and open it again, with the current text of the
buffer, as `elph-restart-file' wants.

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
  (jsonrpc-notify server :textDocument/didOpen (elph-eglot--did-open-params)))

(elph-rpc-register-transport
 (elph-rpc-make-transport
  :name 'eglot
  :connection #'elph-eglot--rpc-connection
  :live-p #'jsonrpc-running-p
  :position-params #'elph-eglot--rpc-position-params
  :request #'elph-eglot--rpc-request
  :notify #'elph-eglot--rpc-notify
  :supports-p #'elph-eglot--supports-p
  :capability #'elph-eglot--capability
  :restart-file #'elph-eglot--restart-file))

(defun elph-eglot--rpc-when-managed ()
  "Drop the RPC sessions of the current buffer once Eglot stops managing it.
Also forget whether its imports are out of date.  Meant for
`eglot-managed-mode-hook', which also runs when the server shuts down."
  (unless (eglot-managed-p)
    (elph-rpc-drop-buffer)
    (elph-restart-clear)))

(add-hook 'eglot-managed-mode-hook #'elph-eglot--rpc-when-managed)

;;;; Semantic highlighting

;; `elph-semantic' requests Lean's semantic tokens through the
;; transport above and hands highlighting over from tree-sitter to
;; them.  `eglot-semantic-tokens-mode', which Eglot turns on in every
;; buffer it manages, would add the same faces on top of tree-sitter's
;; once more: it is kept off while `elph-semantic-mode' is on.

(defun elph-eglot--semantic-when-managed ()
  "Turn `elph-semantic-mode' on or off as Eglot manages the buffer or not.
Meant for `eglot-managed-mode-hook', which Eglot runs after turning on
`eglot-semantic-tokens-mode'."
  (elph-semantic-when-managed (eglot-managed-p)))

(add-hook 'eglot-managed-mode-hook #'elph-eglot--semantic-when-managed)

(defun elph-eglot--semantic-mode-changed ()
  "Turn Eglot's semantic tokens off while `elph-semantic-mode' is on.
Turn them on again when it is turned off in a managed buffer, for
example when `elph-semantic-highlighting' is set to nil."
  (when (eglot-managed-p)
    (if elph-semantic-mode
        (when eglot-semantic-tokens-mode
          (eglot-semantic-tokens-mode -1))
      (unless eglot-semantic-tokens-mode
        (eglot-semantic-tokens-mode 1)))))

(add-hook 'elph-semantic-mode-hook #'elph-eglot--semantic-mode-changed)

(defun elph-eglot--keep-semantic-tokens-off ()
  "Turn `eglot-semantic-tokens-mode' off again if `elph-semantic-mode' is on.
Eglot turns it on when it starts managing a buffer and after a revert."
  (when (and eglot-semantic-tokens-mode
             (bound-and-true-p elph-semantic-mode))
    (eglot-semantic-tokens-mode -1)))

(add-hook 'eglot-semantic-tokens-mode-hook
          #'elph-eglot--keep-semantic-tokens-off)

(defclass elph-eglot-server (eglot-lsp-server) ()
  "Eglot connection to a Lean language server.

Eglot represents the connection to the server of `elph-mode' buffers
by an instance of this class, so that methods specialized on it can
implement the Lean-specific extensions of LSP, such as the client
capabilities below.")

(cl-defmethod eglot-handle-request
  ((server elph-eglot-server)
   (_method (eql workspace/semanticTokens/refresh)) &rest _)
  "Request the semantic tokens of SERVER's buffers anew.
Lean sends this while it elaborates a document, since it only reports
the tokens of the part processed so far.  The requests are coalesced
by `elph-semantic-refresh'.  Reply null."
  (dolist (buffer (eglot--managed-buffers server))
    (elph-semantic-refresh buffer))
  nil)

(defvar elph-infoview-mode)

;;;###autoload
(defun elph-eglot-configure-when-managed ()
  "Buffer-locally set up ElDoc and Eglot for ELPH.

Use ElDoc documentation strategy `compose' and add ElDoc documentation
functions for goal and term goal, unless `elph-infoview-mode' shows
them instead.

`eglot-managed-mode-hook' also runs when Eglot stops managing the
buffer; then remove the functions, which would fail without a server."
  (interactive)
  (if (or (not (eglot-managed-p))
          (bound-and-true-p elph-infoview-mode))
      (progn
        (remove-hook 'eldoc-documentation-functions
                     #'elph-eglot-eldoc-goal 'local)
        (remove-hook 'eldoc-documentation-functions
                     #'elph-eglot-eldoc-term-goal 'local))
    (setq-local eldoc-documentation-strategy
                #'eldoc-documentation-compose)
    (add-hook 'eldoc-documentation-functions
              #'elph-eglot-eldoc-goal -90 'local)
    (add-hook 'eldoc-documentation-functions
              #'elph-eglot-eldoc-term-goal -80 'local)))

;;;###autoload
(defun elph-eglot-configure-when-initialized (_)
  "Buffer-locally correct Eglot's expectations on Lean LSP server.

Since `lake serve' does not output anything, instruct Eglot to not wait
for any output."
  (setq-local eglot-sync-connect
              nil))

(cl-defmethod eglot-client-capabilities ((server elph-eglot-server))
  "Announce Lean-specific capabilities in addition to Eglot's for SERVER."
  ;; Not `incrementalDiagnosticSupport': Eglot's handler of
  ;; `textDocument/publishDiagnostics' replaces a document's
  ;; diagnostics instead of appending to them.  Not
  ;; `silentDiagnosticSupport' either: silent diagnostics would have
  ;; to be filtered out before they reach Flymake.
  (append (cl-call-next-method server)
          (list :lean (list :rpcWireFormat "v1"))))

(defun elph-eglot--progress-when-managed ()
  "Remove the display of Lean's progress once Eglot stops managing.
Meant for the buffer-local `eglot-managed-mode-hook', which also runs
when the server shuts down or the buffer is killed."
  (unless (eglot-managed-p)
    (elph-progress-clear)
    (remove-hook 'eglot-managed-mode-hook
                 #'elph-eglot--progress-when-managed t)))

(cl-defmethod eglot-handle-notification
  ((server elph-eglot-server) (_method (eql $/lean/fileProgress))
   &key textDocument processing &allow-other-keys)
  "Display the ranges of a document that SERVER is still PROCESSING.
TEXTDOCUMENT identifies the document and its version; reports for a
version older than the buffer's are ignored, since the buffer has
changed and a newer report is due.  See `elph-progress-update'."
  (when-let* ((uri (plist-get textDocument :uri))
              (path (expand-file-name (eglot-uri-to-path uri)))
              (buffer (eglot--find-buffer-visiting server path)))
    (with-current-buffer buffer
      (let ((version (plist-get textDocument :version)))
        (unless (and (integerp version) (< version eglot--docver))
          (add-hook 'eglot-managed-mode-hook
                    #'elph-eglot--progress-when-managed nil t)
          (elph-progress-update
           buffer (elph-progress-ranges-from-lsp processing))
          (when (seq-empty-p processing)
            (elph-rpc-diagnostics-changed buffer)))))))

;; The initialization option `hasWidgets' (see `elph-rpc-has-widgets')
;; makes Lean keep the structure of messages for
;; `Lean.Widget.getInteractiveDiagnostics': without it, they are mere
;; text, without expressions, goals or expandable traces.  With it,
;; Lean renders each trace in `textDocument/publishDiagnostics', which
;; is what Flymake shows, as the placeholder "(trace)", since widget
;; clients are expected to fetch the interactive message instead.  The
;; method below replaces these placeholders with a pointer to the info
;; view, and tells the info view that diagnostics changed.

(cl-defmethod eglot-initialization-options ((server elph-eglot-server))
  "Add `hasWidgets' to the initialization options of SERVER.
See `elph-rpc-has-widgets'.  An explicit `hasWidgets' among the
options of `elph-eglot-contact' takes precedence."
  (let ((options (cl-call-next-method server)))
    (cond
     ((not elph-rpc-has-widgets) options)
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
  ((server elph-eglot-server) (method (eql textDocument/publishDiagnostics))
   &rest args &key uri diagnostics &allow-other-keys)
  "Handle the diagnostics that SERVER publishes for the document URI.
Describe the trace placeholders in DIAGNOSTICS for Flymake (see
`elph-rpc-describe-trace-placeholders'), let Eglot handle them, and
tell ELPH with `elph-rpc-diagnostics-published'.  METHOD and ARGS are passed on."
  (when elph-rpc-has-widgets
    (setq args (plist-put
                (copy-sequence args) :diagnostics
                (vconcat
                 (seq-map (lambda (diagnostic)
                            (let ((message (plist-get diagnostic :message)))
                              (if (stringp message)
                                  (plist-put (copy-sequence diagnostic)
                                             :message
                                             (elph-rpc-describe-trace-placeholders
                                              message))
                                diagnostic)))
                          diagnostics)))))
  (apply #'cl-call-next-method server method args)
  (when-let* ((uri)
              (path (expand-file-name (eglot-uri-to-path uri)))
              (buffer (eglot--find-buffer-visiting server path)))
    (elph-rpc-diagnostics-published buffer diagnostics)))

(defcustom elph-eglot-contact (list "lake" "serve")
  "Contact for Eglot server program for `elph-mode'.

See `eglot-server-programs' for requirements of CONTACT.  Unless
CONTACT itself names a class, Eglot represents the connection by an
instance of `elph-eglot-server'."
  :type '(choice (repeat :tag "(PROGRAM [ARGS...])" string)
                 (sexp :tag "Other"))
  :group 'elph-eglot)

(defun elph-eglot-server-program (&optional _interactive _project)
  "Return the contact for `eglot-server-programs' for `elph-mode'.

This is `elph-eglot-contact' marked to be represented by an instance
of `elph-eglot-server', unless it already names a class."
  (let ((contact elph-eglot-contact))
    (if (and (consp contact)
             (symbolp (car contact))
             (not (keywordp (car contact))))
        contact
      (cons 'elph-eglot-server contact))))

(add-to-list 'eglot-server-programs
             (cons 'elph-mode #'elph-eglot-server-program))

(provide 'elph-eglot)

;;; elph-eglot.el ends here
