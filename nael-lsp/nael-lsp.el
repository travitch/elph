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

;; This file configures `lsp-mode' for `nael-mode'.

;;; Code:

(require 'cl-lib)

(require 'lsp-mode)

(require 'nael)
(require 'nael-eglot)
(require 'nael-progress)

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

(defun nael-lsp-infoview-request (method done)
  "Request Lean's METHOD, a keyword, at point for `nael-infoview'.

Call DONE with `ok' and the result or `error' and the error.  Return a
function that cancels the request."
  (let ((token (make-symbol "nael-infoview")))
    (lsp-request-async
     (substring (symbol-name method) 1)
     (lsp--text-document-position-params)
     (lambda (result) (funcall done 'ok result))
     :error-handler (lambda (error) (funcall done 'error error))
     :cancel-token token
     :mode 'detached)
    (lambda () (lsp-cancel-request-by-token token))))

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
