;;; nael-lsp.el --- Nael and lsp-mode  -*- lexical-binding: t; -*-

;; Copyright © 2025 Mekeor Melire

;; Author: Mekeor Melire <mekeor@posteo.de>
;; Keywords: languages
;; Maintainer: Mekeor Melire <mekeor@posteo.de>
;; Package-Requires: ((emacs "31.1") (lsp-mode "9") (nael "0.8.3"))
;; SPDX-License-Identifier: GPL-3.0-only
;; URL: https://codeberg.org/mekeor/nael
;; Version: 0.8.3

;; This code is licensed under GNU General Public License version 3,
;; see LICENSE.GPL3.

;;; Commentary:

;; This file configures `lsp-mode' for `nael-mode'.  It also provides
;; the `nael-rpc' transport through which Nael's info view calls Lean's
;; remote procedures, and through which `nael-semantic' requests Lean's
;; semantic tokens; lsp-mode's own semantic highlighting is turned off
;; in the buffers where `nael-semantic-mode' is on.  The transport also
;; restarts files whose imports changed, for `nael-restart'.

;;; Code:

(require 'cl-lib)

(require 'lsp-mode)

(require 'nael)
(require 'nael-checked)
(require 'nael-eglot)
(require 'nael-progress)
(require 'nael-restart)
(require 'nael-rpc)
(require 'nael-semantic)

(defgroup nael-lsp nil
  "`lsp-mode' configured for `nael-mode'."
  :group 'nael
  :group 'lsp
  :link '(emacs-library-link :tag "Source Lisp File" "nael-lsp.el")
  :prefix "nael-lsp-")

;;;###autoload
(keymap-set nael-mode-map
            "C-c C-l"
            #'lsp)

(add-to-list 'lsp-language-id-configuration
             (cons 'nael-mode "nael"))

(defvar lsp--cur-version)

(defun nael-lsp--progress-when-managed ()
  "Remove the display of Lean's progress once lsp-mode stops managing.
Meant for the buffer-local `lsp-managed-mode-hook'."
  (unless (bound-and-true-p lsp-managed-mode)
    (nael-progress-clear)
    (remove-hook 'lsp-managed-mode-hook
                 #'nael-lsp--progress-when-managed t)))

(defun nael-lsp--file-progress (_workspace params)
  "Handle Lean's `$/lean/fileProgress' notification with PARAMS.
Reports for a version older than the buffer's are ignored, since the
buffer has changed and a newer report is due.  See
`nael-progress-update'."
  (when-let* ((document (lsp-get params :textDocument))
              (uri (lsp-get document :uri))
              (buffer (find-buffer-visiting (lsp--uri-to-path uri))))
    (with-current-buffer buffer
      (let ((version (lsp-get document :version)))
        (when (and (bound-and-true-p lsp-managed-mode)
                   (not (and (integerp version)
                             (boundp 'lsp--cur-version)
                             (integerp lsp--cur-version)
                             (< version lsp--cur-version))))
          (add-hook 'lsp-managed-mode-hook
                    #'nael-lsp--progress-when-managed nil t)
          (nael-progress-update
           buffer (nael-progress-ranges-from-lsp
                   (lsp-get params :processing)))
          (when (seq-empty-p (lsp-get params :processing))
            (nael-rpc-diagnostics-changed buffer)))))))

(defun nael-lsp--publish-diagnostics (workspace params)
  "Handle `textDocument/publishDiagnostics' with PARAMS from WORKSPACE.
Describe the trace placeholders of the messages for the user (see
`nael-rpc-describe-trace-placeholders'), let lsp-mode handle the
diagnostics, and tell Nael with `nael-rpc-diagnostics-published'."
  (when nael-rpc-has-widgets
    (seq-doseq (diagnostic (lsp-get params :diagnostics))
      (let ((message (lsp-get diagnostic :message)))
        (when (stringp message)
          (lsp-put diagnostic :message
                   (nael-rpc-describe-trace-placeholders message))))))
  (lsp--on-diagnostics workspace params)
  (when-let* ((uri (lsp-get params :uri))
              (buffer (find-buffer-visiting (lsp--uri-to-path uri))))
    (nael-rpc-diagnostics-published
     buffer (and nael-rpc-publish-diagnostics-functions
                 (nael-lsp--to-plist (lsp-get params :diagnostics))))))

(defun nael-lsp--semantic-refresh (workspace _params)
  "Handle `workspace/semanticTokens/refresh' from WORKSPACE.
Request the semantic tokens of its buffers anew; the requests are
coalesced by `nael-semantic-refresh'.  Reply null."
  (dolist (buffer (lsp--workspace-buffers workspace))
    (when (buffer-live-p buffer)
      (nael-semantic-refresh buffer)))
  nil)

(defun nael-lsp--initialization-options ()
  "Return the initialization options for the Lean server.
See `nael-rpc-has-widgets'."
  (and nael-rpc-has-widgets '((hasWidgets . t))))

(lsp-register-client
 (make-lsp-client
  :language-id "nael"
  :major-modes '(nael-mode)
  :new-connection (lsp-stdio-connection '("lake" "serve"))
  :notification-handlers
  (let ((handlers (make-hash-table :test #'equal)))
    (puthash "$/lean/fileProgress" #'nael-lsp--file-progress handlers)
    (puthash "textDocument/publishDiagnostics" #'nael-lsp--publish-diagnostics
             handlers)
    handlers)
  :request-handlers
  (let ((handlers (make-hash-table :test #'equal)))
    (puthash "workspace/semanticTokens/refresh" #'nael-lsp--semantic-refresh
             handlers)
    handlers)
  :initialization-options #'nael-lsp--initialization-options
  :semantic-tokens-faces-overrides
  '(:types (("leanSorryLike" . font-lock-warning-face)))
  ;; Encode RPC references as {"__rpcref": N}, as `nael-rpc' expects.
  :custom-capabilities '((lean . ((rpcWireFormat . "v1"))))
  :server-id 'nael))

;; We could introduce the following interfaces so that we can use
;; destructuring features of Dash like (-lambda ((&nael:Goal :goals
;; :rendered)) (something goals rendered)) but in the context of
;; `nael-lsp-eldoc(-term)-goal', I wasn't yet able to use it like that
;; because sometimes the response will be nil and the destructuring
;; will fail.
;;
;; (lsp-interface
;;  (nael:Goal (:goals :rendered) nil)
;;  (nael:TermGoal (:goal :range) nil))

(defun nael-lsp-eldoc-goal (cb &rest _)
  "`PlainGoal' for `eldoc-documentation-functions'.

CB is the callback provided to members of ElDoc documentation
functions.

https://leanprover-community.github.io/mathlib4_docs/Lean/Data/Lsp/\
Extra.html#Lean.Lsp.PlainGoal"
  (lsp-request-async
   "$/lean/plainGoal"
   (lsp--text-document-position-params)
   (nael-eglot-eldoc-goal-fn cb #'lsp-get)
   :error-handler #'ignore
   :mode 'tick))

(defun nael-lsp-eldoc-term-goal (cb &rest _)
  "`PlainTermGoal' for `eldoc-documentation-functions', using callback CB."
  (lsp-request-async
   "$/lean/plainTermGoal"
   (lsp--text-document-position-params)
   (nael-eglot-eldoc-term-goal-fn cb #'lsp-get #'lsp--render-element)
   :error-handler #'ignore
   :mode 'tick))

;;;; Lean's RPC protocol

(defun nael-lsp--to-plist (value)
  "Return VALUE, a JSON value from lsp-mode, with objects as plists.
lsp-mode decodes JSON objects as hash tables unless `lsp-use-plists'
is set; `nael-rpc' expects plists with keyword keys."
  (cond ((hash-table-p value)
         (let ((plist nil))
           (maphash (lambda (key x)
                      (push (intern (concat ":" key)) plist)
                      (push (nael-lsp--to-plist x) plist))
                    value)
           (nreverse plist)))
        ((vectorp value) (vconcat (mapcar #'nael-lsp--to-plist value)))
        ((and (consp value) (keywordp (car value)))
         (cl-loop for (key x) on value by #'cddr
                  collect key collect (nael-lsp--to-plist x)))
        (t value)))

(defun nael-lsp--rpc-connection ()
  "Return the lsp-mode workspace of Nael managing this buffer, or nil."
  (and (bound-and-true-p lsp-managed-mode)
       (cl-find-if (lambda (workspace)
                     (eq (lsp--client-server-id
                          (lsp--workspace-client workspace))
                         'nael))
                   (lsp-workspaces))))

(defun nael-lsp--rpc-live-p (workspace)
  "Return non-nil if WORKSPACE is initialized and its server runs."
  (eq (lsp--workspace-status workspace) 'initialized))

(defun nael-lsp--rpc-position-params ()
  "Return the TextDocumentPositionParams of point, as a plist."
  (nael-lsp--to-plist (lsp--text-document-position-params)))

(defun nael-lsp--rpc-request (workspace method params success error)
  "Send the request METHOD with PARAMS to WORKSPACE; return a canceller.
Call SUCCESS with the result or ERROR with the error object."
  (let ((token (make-symbol "nael-rpc")))
    (with-lsp-workspace workspace
      (lsp-request-async
       method params
       (lambda (result)
         ;; `lsp--merge-results' turns an array result into a list
         ;; (and an empty one into nil); make it an array again.
         (when (and (consp result) (not (keywordp (car result))))
           (setq result (vconcat result)))
         (funcall success (nael-lsp--to-plist result)))
       :error-handler (lambda (err) (funcall error (nael-lsp--to-plist err)))
       :cancel-token token
       :mode 'detached))
    (lambda () (lsp-cancel-request-by-token token))))

(defun nael-lsp--rpc-notify (workspace method params)
  "Send the notification METHOD with PARAMS to WORKSPACE."
  (with-lsp-workspace workspace
    (lsp-notify method params)))

(defun nael-lsp--capability (_workspace keys)
  "Return the capability at KEYS of the current buffer's server, as a plist."
  (let ((value (lsp--capability (car keys))))
    (dolist (key (cdr keys))
      (setq value (and value (not (symbolp value)) (lsp-get value key))))
    (nael-lsp--to-plist value)))

(defun nael-lsp--restart-file (workspace)
  "Have WORKSPACE's server restart its processing of the current buffer's file.
Close the document and open it again, with the current text of the
buffer and the parameter `dependencyBuildMode' \"once\", which has
Lean rebuild the imports that are out of date, once; see
`nael-restart-file'.

lsp-mode cannot add a parameter to its `textDocument/didOpen', so this
sends the notifications itself.  lsp-mode sends the changes it delays
before any other message, so the old document is up to date when it
is closed.  The buffer stays among the workspace's buffers, and the
document keeps its version, which lsp-mode never resets either."
  (with-lsp-workspace workspace
    (lsp-notify "textDocument/didClose"
                (list :textDocument (lsp--text-document-identifier)))
    (lsp-notify "textDocument/didOpen"
                (list :textDocument
                      (list :uri (lsp--buffer-uri)
                            :languageId (lsp-buffer-language)
                            :version lsp--cur-version
                            :text (lsp--buffer-content))
                      :dependencyBuildMode "once"))))

(nael-rpc-register-transport
 (nael-rpc-make-transport
  :name 'lsp-mode
  :connection #'nael-lsp--rpc-connection
  :live-p #'nael-lsp--rpc-live-p
  :position-params #'nael-lsp--rpc-position-params
  :request #'nael-lsp--rpc-request
  :notify #'nael-lsp--rpc-notify
  :supports-p (lambda (_workspace method) (lsp-feature? method))
  :capability #'nael-lsp--capability
  :restart-file #'nael-lsp--restart-file))

(defun nael-lsp--rpc-when-managed ()
  "Drop the RPC sessions of the buffer once lsp-mode stops managing it.
Also forget whether its imports are out of date.  Meant for
`lsp-managed-mode-hook'."
  (unless (bound-and-true-p lsp-managed-mode)
    (nael-rpc-drop-buffer)
    (nael-restart-clear)))

(add-hook 'lsp-managed-mode-hook #'nael-lsp--rpc-when-managed)

;;;; Semantic highlighting

(defvar lsp-semantic-tokens-mode)
(declare-function lsp-semantic-tokens-mode "lsp-semantic-tokens" (&optional arg))
(declare-function lsp-semantic-tokens--enable "lsp-semantic-tokens" ())

(defun nael-lsp--semantic-when-managed ()
  "Turn `nael-semantic-mode' on or off as lsp-mode manages the buffer.
Meant for `lsp-managed-mode-hook'."
  (nael-semantic-when-managed (bound-and-true-p lsp-managed-mode)))

(add-hook 'lsp-managed-mode-hook #'nael-lsp--semantic-when-managed)

(defun nael-lsp--semantic-mode-changed ()
  "Turn lsp-mode's semantic tokens off while `nael-semantic-mode' is on.
`lsp-semantic-tokens-enable' is set to nil buffer-locally, so that
lsp-mode does not turn them on again when it configures the buffer.
When `nael-semantic-mode' is turned off in a managed buffer, the
global setting is restored."
  (when (bound-and-true-p lsp-managed-mode)
    (if nael-semantic-mode
        (progn
          (setq-local lsp-semantic-tokens-enable nil)
          (when (bound-and-true-p lsp-semantic-tokens-mode)
            (lsp-semantic-tokens-mode -1)))
      (when (local-variable-p 'lsp-semantic-tokens-enable)
        (kill-local-variable 'lsp-semantic-tokens-enable)
        (when (and lsp-semantic-tokens-enable
                   (fboundp 'lsp-semantic-tokens--enable))
          (lsp-semantic-tokens--enable))))))

(add-hook 'nael-semantic-mode-hook #'nael-lsp--semantic-mode-changed)

(defvar nael-infoview-mode)

;;;###autoload
(defun nael-lsp-configure-when-managed ()
  "Buffer-locally set up ElDoc and lsp-mode for Nael.

Use ElDoc documentation strategy `compose' and add ElDoc documentation
functions for proof goal, unless `nael-infoview-mode' shows it
instead.

`lsp-managed-mode-hook' also runs when lsp-mode stops managing the
buffer; then remove the functions, which would fail without a server."
  (interactive)
  (if (or (not (bound-and-true-p lsp-managed-mode))
          (bound-and-true-p nael-infoview-mode))
      (progn
        (remove-hook 'eldoc-documentation-functions
                     #'nael-lsp-eldoc-goal 'local)
        (remove-hook 'eldoc-documentation-functions
                     #'nael-lsp-eldoc-term-goal 'local))
    (setq-local eldoc-documentation-strategy
                #'eldoc-documentation-compose)
    (add-hook 'eldoc-documentation-functions
              #'nael-lsp-eldoc-goal -90 'local)
    (add-hook 'eldoc-documentation-functions
              #'nael-lsp-eldoc-term-goal -80 'local)))

(provide 'nael-lsp)

;;; nael-lsp.el ends here
