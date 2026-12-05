;;; nael-infoview-lean.el --- Lean proof state in Nael's info view  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Sources for `nael-infoview' that show Lean's proof state:
;;
;; - `lean-goal': the tactic state, from Lean's RPC procedure
;;   `Lean.Widget.getInteractiveGoals';
;; - `lean-term-goal': the expected type, from
;;   `Lean.Widget.getInteractiveTermGoal'.
;;
;; Calls go through `nael-rpc', whose transports are Eglot
;; (`nael-eglot') and lsp-mode (`nael-lsp').  While `nael-infoview-mode'
;; is on, Nael's ElDoc goal functions are disabled, so that ElDoc only
;; shows the rest (hover, signatures, diagnostics).
;;
;; The goals are rendered from the server's structure, not from text:
;; each goal is its case label, its hypotheses and its target after the
;; goal prefix (`⊢', or `|' in `conv' mode).  The terms are the server's
;; pretty-printed text, with its line breaks and indentation, and with
;; the faces of goal diffs.  Every subexpression that the server tags
;; carries its `SubexprInfo' in the text property
;; `nael-infoview-lean-subexprs'; see `nael-infoview-lean-subexpr-at'.
;; The RPC references in a rendering are released when the section's
;; body is replaced or its view killed.

;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'seq)

(require 'nael)
(require 'nael-infoview)
(require 'nael-rpc)

(declare-function eglot-managed-p "eglot" ())
(declare-function nael-eglot-configure-when-managed "nael-eglot" ())
(declare-function nael-eglot-eldoc-goal "nael-eglot" (cb &rest _))
(declare-function nael-eglot-eldoc-term-goal "nael-eglot" (cb &rest _))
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

(defcustom nael-infoview-lean-highlight-subexpr t
  "Whether to highlight the subexpression at point in an info view.
The innermost subexpression of a goal that the server tagged, which
is what hovering or jumping to a definition from there would be about,
is shown in the face `nael-infoview-lean-subexpr-highlight'."
  :type 'boolean
  :group 'nael-infoview-lean)

;;;; Faces

(defface nael-infoview-lean-case
  '((t :inherit font-lock-keyword-face))
  "Face of the label `case NAME' of a goal."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-goal-prefix
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face of the prefix of a goal's target, such as `⊢'."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-hyp-name
  '((t :inherit font-lock-variable-name-face))
  "Face of the names of a hypothesis."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-instance-name
  '((t :inherit font-lock-builtin-face :slant italic))
  "Face of the names of a hypothesis that is a type-class instance."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-type-name
  '((t :inherit font-lock-type-face))
  "Face of the names of a hypothesis that is a type."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-inserted
  '((t :inherit diff-added))
  "Face of a goal or hypothesis that the previous tactic state lacked.
It applies to the names of a hypothesis, and to the case label and the
prefix of a goal."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-removed
  '((t :inherit diff-removed))
  "Face of a goal or hypothesis that the next tactic state will lack.
It applies to the names of a hypothesis, and to the case label and the
prefix of a goal."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-was-changed
  '((t :inherit diff-refine-added))
  "Face of a subexpression that the last tactic changed."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-was-inserted
  '((t :inherit diff-refine-added))
  "Face of a subexpression that the last tactic inserted."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-was-deleted
  '((t :inherit diff-refine-added))
  "Face of a subexpression that the last tactic deleted."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-will-change
  '((t :inherit diff-refine-removed))
  "Face of a subexpression that the next tactic will change."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-will-insert
  '((t :inherit diff-refine-removed))
  "Face of a subexpression where the next tactic will insert something."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-will-delete
  '((t :inherit diff-refine-removed))
  "Face of a subexpression that the next tactic will delete."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-subexpr-highlight
  '((t :inherit highlight))
  "Face of the subexpression at point; see `nael-infoview-lean-highlight-subexpr'."
  :group 'nael-infoview-lean)

(defconst nael-infoview-lean-diff-faces
  '(("wasChanged" . nael-infoview-lean-was-changed)
    ("willChange" . nael-infoview-lean-will-change)
    ("wasInserted" . nael-infoview-lean-was-inserted)
    ("willInsert" . nael-infoview-lean-will-insert)
    ("wasDeleted" . nael-infoview-lean-was-deleted)
    ("willDelete" . nael-infoview-lean-will-delete))
  "Alist mapping the `diffStatus' of a subexpression to its face.")

;;;; Rendering

;; The text properties of a rendering:
;;
;; - `nael-infoview-lean-subexprs': on the text of each subexpression
;;   that the server tagged, the list of the `SubexprInfo's (JSON plists
;;   with `:info', an RPC reference, `:subexprPos' and `:diffStatus')
;;   of the subexpressions it is part of, innermost first.  Each plist
;;   is a distinct object, so the extent of a subexpression is where it
;;   is `memq' of the property.
;; - `nael-infoview-lean-hyp': on a hypothesis, its JSON plist.
;; - `nael-infoview-lean-goal': on a goal, its JSON plist (with `:ctx').
;; - `nael-infoview-lean-result': on the whole rendering, the
;;   `nael-rpc-result' that holds the references, for further calls with
;;   `nael-rpc-call-at'.

(defun nael-infoview-lean--true-p (value)
  "Return non-nil if VALUE, an optional JSON boolean, is true."
  (eq value t))

(defun nael-infoview-lean--insert-code (code)
  "Insert CODE, a Lean `TaggedText SubexprInfo' as JSON, at point.
The text is the server's, unchanged; see the commentary of this
section for the text properties."
  (cond
   ((stringp (plist-get code :text))
    (insert (plist-get code :text)))
   ((plist-member code :append)
    (mapc #'nael-infoview-lean--insert-code (plist-get code :append)))
   ((plist-member code :tag)
    (let* ((tag (plist-get code :tag))
           (info (aref tag 0))
           (beg (point)))
      (nael-infoview-lean--insert-code (aref tag 1))
      (let ((end (point))
            (pos beg))
        ;; Add INFO as the outermost subexpression of the text, whose
        ;; inner subexpressions were added by the recursive call.
        (while (< pos end)
          (let ((next (next-single-property-change
                       pos 'nael-infoview-lean-subexprs nil end)))
            (put-text-property pos next 'nael-infoview-lean-subexprs
                               (append (get-text-property
                                        pos 'nael-infoview-lean-subexprs)
                                       (list info)))
            (setq pos next)))
        (when-let* ((face (cdr (assoc (plist-get info :diffStatus)
                                      nael-infoview-lean-diff-faces))))
          ;; Append, so that the faces of inner subexpressions win.
          (add-face-text-property beg end face t)))))
   (t (error "Unknown TaggedText: %S" code))))

(defun nael-infoview-lean--diff-face (object)
  "Return the face of OBJECT, a goal or hypothesis, for its diff status."
  (cond ((nael-infoview-lean--true-p (plist-get object :isInserted))
         'nael-infoview-lean-inserted)
        ((nael-infoview-lean--true-p (plist-get object :isRemoved))
         'nael-infoview-lean-removed)))

(defun nael-infoview-lean--insert-hyp (hyp)
  "Insert HYP, a Lean `InteractiveHypothesisBundle' as JSON, at point."
  (let ((beg (point))
        (name-face (cond ((nael-infoview-lean--true-p
                           (plist-get hyp :isInstance))
                          'nael-infoview-lean-instance-name)
                         ((nael-infoview-lean--true-p (plist-get hyp :isType))
                          'nael-infoview-lean-type-name)
                         (t 'nael-infoview-lean-hyp-name)))
        (diff-face (nael-infoview-lean--diff-face hyp))
        ;; As the server's own `InteractiveGoalCore.pretty'.
        (names (cl-remove "[anonymous]" (append (plist-get hyp :names) nil)
                          :test #'equal)))
    (insert (mapconcat (lambda (name)
                         (propertize name 'face
                                     (if diff-face (list diff-face name-face)
                                       name-face)))
                       names " "))
    (insert (if names " : " ": "))
    (nael-infoview-lean--insert-code (plist-get hyp :type))
    (when-let* ((value (plist-get hyp :val)))
      (insert " := ")
      (nael-infoview-lean--insert-code value))
    (put-text-property beg (point) 'nael-infoview-lean-hyp hyp)))

(defun nael-infoview-lean--insert-goal (goal prefix)
  "Insert GOAL, a Lean interactive goal as JSON, at point.
PREFIX is the prefix of the target if GOAL has no `goalPrefix'."
  (let ((beg (point))
        (diff-face (nael-infoview-lean--diff-face goal)))
    (when-let* ((name (plist-get goal :userName)))
      (insert (propertize (concat "case " name)
                          'face (if diff-face
                                    (list diff-face 'nael-infoview-lean-case)
                                  'nael-infoview-lean-case))
              "\n"))
    (seq-doseq (hyp (plist-get goal :hyps))
      (nael-infoview-lean--insert-hyp hyp)
      (insert "\n"))
    (insert (propertize (or (plist-get goal :goalPrefix) prefix)
                        'face (if diff-face
                                  (list diff-face
                                        'nael-infoview-lean-goal-prefix)
                                'nael-infoview-lean-goal-prefix)))
    (nael-infoview-lean--insert-code (plist-get goal :type))
    (put-text-property beg (point) 'nael-infoview-lean-goal goal)))

(defun nael-infoview-lean-render-goals (goals &optional result)
  "Return GOALS, a list or vector of Lean interactive goals, as a string.
Goals are separated by a blank line.  RESULT, if non-nil, is the
`nael-rpc-result' they come from, recorded in the text."
  (with-temp-buffer
    (let ((first t))
      (seq-doseq (goal goals)
        (unless first (insert "\n\n"))
        (setq first nil)
        (nael-infoview-lean--insert-goal goal "⊢ ")))
    (when result
      (put-text-property (point-min) (point-max)
                         'nael-infoview-lean-result result))
    (buffer-string)))

(defun nael-infoview-lean--render-goals (result)
  "Render the goals of RESULT, from `getInteractiveGoals', or return nil."
  (when-let* ((goals (plist-get (nael-rpc-result-value result) :goals))
              ((not (seq-empty-p goals))))
    (nael-infoview-lean-render-goals goals result)))

(defun nael-infoview-lean--render-term-goal (result)
  "Render the goal of RESULT, from `getInteractiveTermGoal', or return nil."
  (when-let* ((goal (nael-rpc-result-value result)))
    (nael-infoview-lean-render-goals (list goal) result)))

(defun nael-infoview-lean-subexpr-at (&optional pos)
  "Return the innermost tagged subexpression at POS, or nil.
The value is a `SubexprInfo' as a JSON plist; the property
`nael-infoview-lean-result' at POS is the RPC result holding its
references.  POS defaults to point."
  (car (get-text-property (or pos (point)) 'nael-infoview-lean-subexprs)))

(defun nael-infoview-lean-subexpr-bounds (info &optional pos)
  "Return (BEG . END) of the subexpression INFO around POS, or nil.
INFO is as returned by `nael-infoview-lean-subexpr-at'."
  (let ((pos (or pos (point)))
        (prop 'nael-infoview-lean-subexprs))
    (when (memq info (get-text-property pos prop))
      (let ((beg pos) (end pos))
        (while (and (> beg (point-min))
                    (memq info (get-text-property (1- beg) prop)))
          (setq beg (previous-single-property-change beg prop nil
                                                     (point-min))))
        (while (and (< end (point-max))
                    (memq info (get-text-property end prop)))
          (setq end (next-single-property-change end prop nil (point-max))))
        (cons beg end)))))

;;;; Highlighting the subexpression at point

(defvar-local nael-infoview-lean--highlight nil
  "Overlay of the highlighted subexpression in an info view, or nil.")

(defun nael-infoview-lean--highlight-at-point ()
  "Highlight the innermost subexpression at point in an info view."
  (let ((bounds (and nael-infoview-lean-highlight-subexpr
                     (when-let* ((info (nael-infoview-lean-subexpr-at)))
                       (nael-infoview-lean-subexpr-bounds info)))))
    (cond
     ((null bounds)
      (when nael-infoview-lean--highlight
        (delete-overlay nael-infoview-lean--highlight)))
     (nael-infoview-lean--highlight
      (move-overlay nael-infoview-lean--highlight (car bounds) (cdr bounds)))
     (t
      (setq nael-infoview-lean--highlight
            (make-overlay (car bounds) (cdr bounds) nil t nil))
      (overlay-put nael-infoview-lean--highlight
                   'face 'nael-infoview-lean-subexpr-highlight)))))

(defun nael-infoview-lean--view-setup ()
  "Set up the highlighting of subexpressions in an info view."
  (add-hook 'post-command-hook #'nael-infoview-lean--highlight-at-point nil t))

(add-hook 'nael-infoview-view-mode-hook #'nael-infoview-lean--view-setup)

;;;; Sources

(defun nael-infoview-lean-request (method)
  "Return a source `:request' function that calls Lean's RPC METHOD.
METHOD takes the TextDocumentPositionParams of point as parameters."
  (lambda (done)
    (nael-rpc-call method #'identity done)))

(defun nael-infoview-lean--key (result)
  "Return what identifies the rendering of RESULT, but its references."
  (cons (nael-rpc-result-session-id result)
        (nael-rpc-strip-refs (nael-rpc-result-value result))))

(defun nael-infoview-lean--define-sources ()
  "Register the Lean sources with `nael-infoview'."
  (nael-infoview-define-source
   'lean-goal
   :title "Tactic state"
   :order 10
   :delay 0.1
   :request (nael-infoview-lean-request "Lean.Widget.getInteractiveGoals")
   :render #'nael-infoview-lean--render-goals
   :key #'nael-infoview-lean--key
   :release #'nael-rpc-dispose
   :retain #'nael-rpc-retain
   ;; A response without goals means the proof is complete here; no
   ;; response means this is not inside a tactic block.
   :describe-empty (lambda (result)
                     (if (nael-rpc-result-value result) "no goals"
                       "none here"))
   :empty-policy 'keep-dimmed)
  (nael-infoview-define-source
   'lean-term-goal
   :title "Expected type"
   :order 20
   :delay 0.1
   :request (nael-infoview-lean-request "Lean.Widget.getInteractiveTermGoal")
   :render #'nael-infoview-lean--render-term-goal
   :key #'nael-infoview-lean--key
   :release #'nael-rpc-dispose
   :retain #'nael-rpc-retain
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
