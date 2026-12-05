;;; nael-lsp.el --- Nael and lsp-mode  -*- lexical-binding: t; -*-

;; Copyright © 2025 Mekeor Melire

;; Author: Mekeor Melire <mekeor@posteo.de>
;; Keywords: languages
;; Maintainer: Mekeor Melire <mekeor@posteo.de>
;; Package-Requires: ((emacs "29.1") (lsp-mode "9") (nael "0.8.3"))
;; SPDX-License-Identifier: GPL-3.0-only
;; URL: https://codeberg.org/mekeor/nael
;; Version: 0.8.3

;; This code is licensed under GNU General Public License version 3,
;; see LICENSE.GPL3.

;;; Commentary:

;; This file configures `lsp-mode' for `nael-mode'.  It also provides
;; the `nael-rpc' transport through which Nael's info view calls Lean's
;; remote procedures.

;;; Code:

(require 'cl-lib)

(require 'lsp-mode)

(require 'nael)
(require 'nael-eglot)
(require 'nael-progress)
(require 'nael-rpc)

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
                   (lsp-get params :processing))))))))

(lsp-register-client
 (make-lsp-client
  :language-id "nael"
  :major-modes '(nael-mode)
  :new-connection (lsp-stdio-connection '("lake" "serve"))
  :notification-handlers
  (let ((handlers (make-hash-table :test #'equal)))
    (puthash "$/lean/fileProgress" #'nael-lsp--file-progress handlers)
    handlers)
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
       (lambda (result) (funcall success (nael-lsp--to-plist result)))
       :error-handler (lambda (err) (funcall error (nael-lsp--to-plist err)))
       :cancel-token token
       :mode 'detached))
    (lambda () (lsp-cancel-request-by-token token))))

(defun nael-lsp--rpc-notify (workspace method params)
  "Send the notification METHOD with PARAMS to WORKSPACE."
  (with-lsp-workspace workspace
    (lsp-notify method params)))

(nael-rpc-register-transport
 (nael-rpc-make-transport
  :name 'lsp-mode
  :connection #'nael-lsp--rpc-connection
  :live-p #'nael-lsp--rpc-live-p
  :position-params #'nael-lsp--rpc-position-params
  :request #'nael-lsp--rpc-request
  :notify #'nael-lsp--rpc-notify))

(defun nael-lsp--rpc-when-managed ()
  "Drop the RPC sessions of the buffer once lsp-mode stops managing it.
Meant for `lsp-managed-mode-hook'."
  (unless (bound-and-true-p lsp-managed-mode)
    (nael-rpc-drop-buffer)))

(add-hook 'lsp-managed-mode-hook #'nael-lsp--rpc-when-managed)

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
