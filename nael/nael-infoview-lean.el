;;; nael-infoview-lean.el --- Lean proof state in Nael's info view  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Sources for `nael-infoview' that show Lean's proof state:
;;
;; - `lean-goal': the tactic state, from `$/lean/plainGoal';
;; - `lean-term-goal': the expected type, from `$/lean/plainTermGoal'.
;;
;; Requests go through Eglot (`nael-eglot-infoview-request') or
;; lsp-mode (`nael-lsp-infoview-request'), whichever manages the
;; buffer.  While `nael-infoview-mode' is on, Nael's ElDoc goal
;; functions are disabled, so that ElDoc only shows the rest (hover,
;; signatures, diagnostics).

;;; Code:

(require 'cl-lib)
(require 'treesit)

(require 'nael)
(require 'nael-infoview)

(declare-function eglot-managed-p "eglot" ())
(declare-function nael-eglot-infoview-request "nael-eglot" (method done))
(declare-function nael-eglot-configure-when-managed "nael-eglot" ())
(declare-function nael-eglot-eldoc-goal "nael-eglot" (cb &rest _))
(declare-function nael-eglot-eldoc-term-goal "nael-eglot" (cb &rest _))
(declare-function nael-lsp-infoview-request "nael-lsp" (method done))
(declare-function nael-lsp-configure-when-managed "nael-lsp" ())
(declare-function nael-lsp-eldoc-goal "nael-lsp" (cb &rest _))
(declare-function nael-lsp-eldoc-term-goal "nael-lsp" (cb &rest _))
(defvar lsp-managed-mode)

(defgroup nael-infoview-lean nil
  "Lean proof state in Nael's info view."
  :group 'nael-infoview
  :prefix "nael-infoview-lean-")

(defcustom nael-infoview-lean-term-goal 'when-no-tactic-state
  "When to show the expected type (Lean's term goal).
`when-no-tactic-state' shows it only where there is no tactic state,
where it is not largely redundant; `always' shows it wherever Lean
reports one."
  :type '(choice (const :tag "Only where there is no tactic state"
                        when-no-tactic-state)
                 (const :tag "Always" always))
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (fboundp 'nael-infoview-lean--define-sources)
           (nael-infoview-lean--define-sources)))
  :group 'nael-infoview-lean)

;;;; Requests

(defun nael-infoview-lean-get (response key)
  "Return the value of KEY in RESPONSE, a plist or hash table, or nil.
Eglot decodes JSON objects as plists, lsp-mode as hash tables unless
`lsp-use-plists' is set."
  (cond ((hash-table-p response)
         (gethash (substring (symbol-name key) 1) response))
        ((listp response) (plist-get response key))))

(defun nael-infoview-lean-request (method)
  "Return a source `:request' function for Lean's LSP METHOD at point."
  (lambda (done)
    (cond ((and (fboundp 'eglot-managed-p) (eglot-managed-p))
           (nael-eglot-infoview-request method done))
          ((bound-and-true-p lsp-managed-mode)
           (nael-lsp-infoview-request method done))
          (t (funcall done 'error "no language server") nil))))

;;;; Fontification

(defvar nael-infoview-lean--fontify-buffer " *nael-infoview-lean-fontify*"
  "Name of the buffer reused to fontify goals.")

(defvar nael-infoview-lean--fontify-settings nil
  "The `nael--font-lock-settings' the fontify buffer was set up from.")

(defvar nael-infoview-lean--cache (make-hash-table :test #'equal)
  "Fontified goals, by their text.")

(defvar nael-infoview-lean-cache-size 500
  "Number of fontified goals kept before the cache is cleared.")

(defun nael-infoview-lean--fontify-setup ()
  "Prepare the current buffer to fontify Lean, unless already done.
Return non-nil if the grammar is available."
  (and (treesit-ready-p 'lean t)
       (or (and (eq nael-infoview-lean--fontify-settings
                    nael--font-lock-settings)
                treesit-primary-parser)
           (progn
             (setq-local treesit-primary-parser
                         (treesit-parser-create 'lean))
             ;; Copy: the recomputation records each feature's
             ;; enablement in the settings, which `nael-mode' buffers
             ;; share.
             (setq-local treesit-font-lock-settings
                         (mapcar #'copy-sequence nael--font-lock-settings))
             (setq-local treesit-font-lock-feature-list
                         nael-font-lock-feature-list)
             (treesit-font-lock-recompute-features)
             (setq nael-infoview-lean--fontify-settings
                   nael--font-lock-settings)
             t))))

(defun nael-infoview-lean-fontify (strings)
  "Return STRINGS, a list of Lean snippets such as goals, fontified.
Snippets not fontified before are inserted together and parsed once;
results are cached by text.  A goal is not a whole Lean module, so
most of it ends up inside an ERROR node of the parse tree; the
font-lock queries still match within such a node."
  (let ((missing (cl-remove-if (lambda (s) (gethash s nael-infoview-lean--cache))
                               (delete-dups (copy-sequence strings)))))
    (when missing
      (when (> (hash-table-count nael-infoview-lean--cache)
               nael-infoview-lean-cache-size)
        (clrhash nael-infoview-lean--cache))
      (with-current-buffer (get-buffer-create
                            nael-infoview-lean--fontify-buffer)
        (let ((ready (nael-infoview-lean--fontify-setup))
              (bounds nil))
          (erase-buffer)
          (dolist (s missing)
            (let ((beg (point)))
              (insert s)
              (push (cons beg (point)) bounds))
            ;; Separate the snippets so that one's unfinished term is
            ;; not continued by the next.
            (insert "\n\n"))
          (when ready
            (treesit-font-lock-fontify-region (point-min) (point-max)))
          (cl-loop for s in missing
                   for (beg . end) in (nreverse bounds)
                   do (puthash s (buffer-substring beg end)
                               nael-infoview-lean--cache)))))
    (mapcar (lambda (s) (gethash s nael-infoview-lean--cache)) strings)))

(defun nael-infoview-lean--indent (string)
  "Return STRING with every line indented by two spaces."
  (replace-regexp-in-string "^" "  " string))

;;;; Sources

(defun nael-infoview-lean-render-goals (response)
  "Render the goals of a `$/lean/plainGoal' RESPONSE, or return nil."
  (when-let* ((goals (nael-infoview-lean-get response :goals))
              ((not (seq-empty-p goals))))
    (mapconcat #'nael-infoview-lean--indent
               (nael-infoview-lean-fontify (append goals nil))
               "\n\n")))

(defun nael-infoview-lean-render-term-goal (response)
  "Render the goal of a `$/lean/plainTermGoal' RESPONSE, or return nil."
  (when-let* ((goal (nael-infoview-lean-get response :goal))
              ((stringp goal))
              ((not (string-empty-p goal))))
    (nael-infoview-lean--indent (car (nael-infoview-lean-fontify
                                      (list goal))))))

(defun nael-infoview-lean--define-sources ()
  "Register the Lean sources with `nael-infoview'."
  (nael-infoview-define-source
   'lean-goal
   :title "Tactic state"
   :order 10
   :delay 0.1
   :request (nael-infoview-lean-request :$/lean/plainGoal)
   :render #'nael-infoview-lean-render-goals
   :key (lambda (response) (nael-infoview-lean-get response :rendered))
   ;; A response without goals means the proof is complete here; no
   ;; response means this is not inside a tactic block.
   :describe-empty (lambda (response) (if response "no goals" "none here"))
   :empty-policy 'keep-dimmed)
  (nael-infoview-define-source
   'lean-term-goal
   :title "Expected type"
   :order 20
   :delay 0.1
   :request (nael-infoview-lean-request :$/lean/plainTermGoal)
   :render #'nael-infoview-lean-render-term-goal
   :key (lambda (response) (nael-infoview-lean-get response :goal))
   :empty-policy 'hide
   :suppress-when (and (eq nael-infoview-lean-term-goal
                           'when-no-tactic-state)
                       '(lean-goal))))

(nael-infoview-lean--define-sources)

;;;; ElDoc and language servers

;;;###autoload
(defun nael-infoview-lean-when-managed ()
  "Turn `nael-infoview-mode' on while a language server manages the buffer.
Meant for `eglot-managed-mode-hook' and `lsp-managed-mode-hook', which
run both when management starts and when it stops; see
`nael-prepare-infoview'."
  (let ((managed (or (and (fboundp 'eglot-managed-p) (eglot-managed-p))
                     (bound-and-true-p lsp-managed-mode))))
    (unless (eq (and managed t) (and nael-infoview-mode t))
      (nael-infoview-mode (if managed 1 -1)))))

(defun nael-infoview-lean--toggle-eldoc ()
  "Disable Nael's ElDoc goal functions while `nael-infoview-mode' is on.
Restore them when it is turned off."
  (if nael-infoview-mode
      (dolist (f '(nael-eglot-eldoc-goal nael-eglot-eldoc-term-goal
                   nael-lsp-eldoc-goal nael-lsp-eldoc-term-goal))
        (remove-hook 'eldoc-documentation-functions f t))
    (cond ((and (fboundp 'eglot-managed-p) (eglot-managed-p))
           (nael-eglot-configure-when-managed))
          ((bound-and-true-p lsp-managed-mode)
           (nael-lsp-configure-when-managed)))))

(defun nael-infoview-lean--managed ()
  "Refresh the views of this buffer once a language server manages it."
  (when nael-infoview-mode
    (nael-infoview-refresh-buffer)))

(defun nael-infoview-lean--mode-hook ()
  "Set up a Nael buffer when `nael-infoview-mode' is toggled."
  (when (derived-mode-p 'nael-mode)
    (nael-infoview-lean--toggle-eldoc)
    (if nael-infoview-mode
        (progn
          (add-hook 'eglot-managed-mode-hook #'nael-infoview-lean--managed 90 t)
          (add-hook 'lsp-managed-mode-hook #'nael-infoview-lean--managed 90 t))
      (remove-hook 'eglot-managed-mode-hook #'nael-infoview-lean--managed t)
      (remove-hook 'lsp-managed-mode-hook #'nael-infoview-lean--managed t))))

(add-hook 'nael-infoview-mode-hook #'nael-infoview-lean--mode-hook)

;; Load the Lean sources along with `nael-infoview'.  A form on the
;; cookie's line goes to the autoloads file only.
;;;###autoload (with-eval-after-load 'nael-infoview (require 'nael-infoview-lean))

(provide 'nael-infoview-lean)

;;; nael-infoview-lean.el ends here
