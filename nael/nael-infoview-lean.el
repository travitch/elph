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
;;   `Lean.Widget.getInteractiveTermGoal';
;; - `lean-messages': the diagnostics on the line of point, from
;;   `Lean.Widget.getInteractiveDiagnostics', with expandable traces
;;   (`nael-infoview-lean-toggle-trace').  The section is refreshed
;;   whenever the server publishes diagnostics for the buffer;
;; - `lean-hover': the full hover information, from LSP's
;;   `textDocument/hover', its markdown rendered by a markdown mode.
;;
;; Calls go through `nael-rpc', whose transports are Eglot
;; (`nael-eglot') and lsp-mode (`nael-lsp').  While `nael-infoview-mode'
;; is on, Nael's ElDoc goal functions are disabled, so that ElDoc only
;; shows the rest (hover, signatures, diagnostics).  Hover is shown by
;; ElDoc only while the info view does not show it: the LSP client's
;; hover function in `eldoc-documentation-functions' is replaced by a
;; wrapper that calls it unless the following view, with a Hover
;; section, is visible (see `nael-infoview-lean-hover-shown-p').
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
(require 'compile)
(require 'diff-mode)
(require 'eldoc)
(require 'seq)
(require 'subr-x)

(require 'nael)
(require 'nael-infoview)
(require 'nael-rpc)

(declare-function eglot-managed-p "eglot" ())
(declare-function eglot-hover-eldoc-function "eglot" (cb &rest _))
(declare-function lsp-eldoc-function "lsp-mode" (cb &rest _))
(declare-function nael-eglot-eldoc-fontify "nael-eglot" (string))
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

(defcustom nael-infoview-lean-hover t
  "Whether the info view shows hover information in a Hover section.
If non-nil, the following view shows the full hover information at
point, from LSP's `textDocument/hover', and while it is visible ElDoc
does not show hover in the echo area; while it is not, ElDoc shows
hover as usual.  If nil, there is no Hover section and ElDoc always
shows hover.  The section is shown where the info view's sources
include `lean-hover', see `nael-infoview-sources-alist'."
  :type 'boolean
  :group 'nael-infoview-lean)

(defcustom nael-infoview-lean-hover-markdown-mode 'auto
  "Major mode that renders the markdown of the Hover section.
If `auto', use `markdown-ts-view-mode' if it and the tree-sitter
grammars `markdown' and `markdown-inline' are available, else
`gfm-view-mode' if the markdown-mode package is installed, else show
the markdown as plain text without the fences of code blocks.  If one
of those two modes, use it if available, else plain text.  If nil,
always plain text.  Any other major mode is used as it is.  Either
way, ```lean code blocks are fontified by `nael-mode' if the Lean
grammar is installed."
  :type '(choice (const :tag "Best available" auto)
                 (const :tag "markdown-ts-view-mode" markdown-ts-view-mode)
                 (const :tag "gfm-view-mode (markdown-mode)" gfm-view-mode)
                 (const :tag "Plain text" nil)
                 (function :tag "Other major mode"))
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

;;;; Rendering messages

;; Lean's messages are `TaggedText MsgEmbed's: text with embedded
;; expressions, goals, widgets and traces, each in a tag whose own
;; text is empty.  Expressions and goals are rendered as above;
;; widgets as their fallback text `alt'; traces as a heading
;;
;;   ▶ [Meta.synthInstance] ✅️ Inhabited Nat
;;
;; on a line of its own, at the column the server laid it out for (its
;; `indent'), followed, while expanded, by its children, each on a new
;; line two columns further in.  The server's layout of the text is
;; kept as it is.
;;
;; The text properties of a rendered message, besides those of
;; expressions and goals:
;;
;; - `nael-infoview-lean-diagnostic': on each diagnostic, its JSON plist.
;; - `nael-infoview-lean-trace': on the heading of a trace (from the
;;   beginning of its line), the trace's JSON plist.  Each trace is a
;;   distinct object, which identifies it.
;; - `nael-infoview-lean-trace-children': on the children of expanded
;;   traces, starting with the newline after the heading, the list of
;;   the traces they belong to, innermost first.  Collapsing a trace
;;   deletes the text that has it in this list.
;; - `nael-infoview-lean-trace-indicator': t on the fold indicator.
;; - `nael-infoview-lean-trace-loading': on the placeholder shown while
;;   the children of a trace are fetched, the trace.

(defcustom nael-infoview-lean-trace-indicators nil
  "Strings marking collapsed and expanded traces, or nil for the default.
The value is (COLLAPSED . EXPANDED), two strings of the same width.
The default is (\"▶\" . \"▼\"), or (\">\" . \"v\") where these cannot
be displayed."
  :type '(choice (const :tag "Default" nil)
                 (cons (string :tag "Collapsed") (string :tag "Expanded")))
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-error
  '((t :inherit compilation-error))
  "Face of the severity of an error in the Messages section."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-warning
  '((t :inherit compilation-warning))
  "Face of the severity of a warning in the Messages section."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-information
  '((t :inherit compilation-info))
  "Face of the severity of an information in the Messages section."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-hint
  '((t :inherit shadow))
  "Face of the severity of a hint in the Messages section."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-message-position
  '((t :inherit compilation-line-number))
  "Face of the position of a message in the Messages section."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-trace-class
  '((t :inherit font-lock-comment-face))
  "Face of the class of a trace, such as `[Meta.synthInstance]'."
  :group 'nael-infoview-lean)

(defface nael-infoview-lean-trace-indicator
  '((t :inherit font-lock-builtin-face))
  "Face of the fold indicator of a trace."
  :group 'nael-infoview-lean)

(defconst nael-infoview-lean--severities
  '((1 "error" nael-infoview-lean-error)
    (2 "warning" nael-infoview-lean-warning)
    (3 "information" nael-infoview-lean-information)
    (4 "hint" nael-infoview-lean-hint))
  "LSP's diagnostic severities: (NUMBER LABEL FACE).")

(defvar-keymap nael-infoview-lean-trace-map
  :doc "Keymap on the headings of traces in an info view."
  "TAB" #'nael-infoview-lean-toggle-trace
  "RET" #'nael-infoview-lean-toggle-trace
  "<mouse-1>" #'nael-infoview-lean-toggle-trace)

(defun nael-infoview-lean--indicator (expanded)
  "Return the fold indicator of a trace, EXPANDED or not, as a string."
  (let ((indicators (or nael-infoview-lean-trace-indicators
                        (if (and (char-displayable-p ?▶)
                                 (char-displayable-p ?▼))
                            '("▶" . "▼")
                          '(">" . "v")))))
    (propertize (if expanded (cdr indicators) (car indicators))
                'face 'nael-infoview-lean-trace-indicator
                'nael-infoview-lean-trace-indicator t)))

(defun nael-infoview-lean--trace-lazy-p (trace)
  "Return non-nil if the children of TRACE must be fetched."
  (plist-member (plist-get trace :children) :lazy))

(defun nael-infoview-lean--trace-leaf-p (trace)
  "Return non-nil if TRACE has no children."
  (let ((children (plist-get trace :children)))
    (and (not (plist-member children :lazy))
         (seq-empty-p (plist-get children :strict)))))

(defun nael-infoview-lean--insert-embed (embed)
  "Insert EMBED, a Lean `MsgEmbed' as JSON, at point."
  (cond
   ((plist-member embed :expr)
    (nael-infoview-lean--insert-code (plist-get embed :expr)))
   ((plist-member embed :goal)
    (nael-infoview-lean--insert-goal (plist-get embed :goal) "⊢ "))
   ((plist-member embed :widget)
    ;; The server's fallback for clients without widgets.
    (nael-infoview-lean--insert-message
     (plist-get (plist-get embed :widget) :alt)))
   ((plist-member embed :trace)
    (nael-infoview-lean--insert-trace (plist-get embed :trace)))
   (t (error "Unknown message embed: %S" embed))))

(defun nael-infoview-lean--insert-message (message)
  "Insert MESSAGE, a Lean `InteractiveMessage' as JSON, at point."
  (cond
   ((stringp (plist-get message :text))
    (insert (plist-get message :text)))
   ((plist-member message :append)
    (seq-doseq (part (plist-get message :append))
      (nael-infoview-lean--insert-message part)))
   ((plist-member message :tag)
    ;; The tag's own text is empty.
    (nael-infoview-lean--insert-embed (aref (plist-get message :tag) 0)))
   (t (error "Unknown message: %S" message))))

(defun nael-infoview-lean--add-to-list-property (beg end prop value)
  "Append VALUE to the list in property PROP of the text from BEG to END."
  (let ((pos beg))
    (while (< pos end)
      (let ((next (next-single-property-change pos prop nil end)))
        (put-text-property pos next prop
                           (append (get-text-property pos prop) (list value)))
        (setq pos next)))))

(defun nael-infoview-lean--insert-trace (trace)
  "Insert TRACE, the JSON plist of a trace embed, at point.
Its heading goes on a line of its own, at the column of its `indent';
its children follow if it is expanded, which it is unless `collapsed'
or its children must be fetched."
  (let ((indent (or (plist-get trace :indent) 0))
        (expanded (not (or (nael-infoview-lean--true-p
                            (plist-get trace :collapsed))
                           (nael-infoview-lean--trace-lazy-p trace))))
        (leaf (nael-infoview-lean--trace-leaf-p trace)))
    ;; Traces are not separated by newlines: the server leaves it to
    ;; clients to put each on a line of its own.
    (unless (save-excursion (skip-chars-backward " ") (bolp))
      (insert "\n"))
    (insert (make-string (max 0 (- indent (current-column))) ?\s))
    (let ((beg (line-beginning-position)))
      (insert (if leaf
                  (make-string (string-width (nael-infoview-lean--indicator
                                              nil))
                               ?\s)
                (nael-infoview-lean--indicator expanded))
              " "
              (propertize (format "[%s]" (plist-get trace :cls))
                          'face 'nael-infoview-lean-trace-class)
              " ")
      (nael-infoview-lean--insert-message (plist-get trace :msg))
      (put-text-property beg (point) 'nael-infoview-lean-trace trace)
      (unless leaf
        (add-text-properties beg (point)
                             (list 'keymap nael-infoview-lean-trace-map
                                   'mouse-face 'highlight
                                   'help-echo "mouse-1, RET, TAB: \
expand or collapse this trace"))))
    (when (and expanded (not leaf))
      (nael-infoview-lean--insert-trace-children
       trace (plist-get (plist-get trace :children) :strict)))))

(defun nael-infoview-lean--insert-trace-children (trace children)
  "Insert CHILDREN, a sequence of messages, as the children of TRACE.
Each goes on a new line, two columns further in than TRACE."
  (let ((beg (point))
        (indent (+ 2 (or (plist-get trace :indent) 0))))
    (seq-doseq (child children)
      (insert "\n" (make-string indent ?\s))
      (nael-infoview-lean--insert-message child))
    (nael-infoview-lean--add-to-list-property
     beg (point) 'nael-infoview-lean-trace-children trace)))

(defun nael-infoview-lean--severity (diagnostic)
  "Return (LABEL FACE) for the severity of DIAGNOSTIC."
  (or (cdr (assq (plist-get diagnostic :severity)
                 nael-infoview-lean--severities))
      (list "message" nil)))

(defun nael-infoview-lean--insert-diagnostic (diagnostic)
  "Insert DIAGNOSTIC, a Lean `InteractiveDiagnostic' as JSON, at point.
A header line with its position (1-based line and column, the column
counting UTF-16 code units as LSP does) and severity is followed by the
message."
  (let ((beg (point))
        (start (plist-get (plist-get diagnostic :range) :start))
        (code (plist-get diagnostic :code)))
    (pcase-let ((`(,label ,face) (nael-infoview-lean--severity diagnostic)))
      (insert (propertize (format "%d:%d"
                                  (1+ (plist-get start :line))
                                  (1+ (plist-get start :character)))
                          'face 'nael-infoview-lean-message-position)
              ": "
              (propertize label 'face face)))
    (when (or (stringp code) (numberp code))
      (insert " " (propertize (format "[%s]" code) 'face 'shadow)))
    (insert "\n")
    (nael-infoview-lean--insert-message (plist-get diagnostic :message))
    (put-text-property beg (point) 'nael-infoview-lean-diagnostic diagnostic)))

(defun nael-infoview-lean-diagnostic-on-line-p (diagnostic line)
  "Return non-nil if DIAGNOSTIC concerns LINE, a 0-based line number.
That is, if its `fullRange' (or else its `range') starts on LINE, or
starts before and ends after LINE's beginning.  This is the filter of
the server's `getInteractiveDiagnostics' for a `lineRange' of LINE
alone: a diagnostic about several lines, such as `unsolved goals' of a
whole proof, is on each of them."
  (let* ((range (or (plist-get diagnostic :fullRange)
                    (plist-get diagnostic :range)))
         (first (plist-get (plist-get range :start) :line))
         (end (plist-get range :end))
         (last (if (eql (plist-get end :character) 0)
                   (1- (plist-get end :line))
                 (plist-get end :line))))
    (or (= first line)
        (and (< first line) (<= line last)))))

(defun nael-infoview-lean-render-messages (diagnostics &optional result)
  "Return DIAGNOSTICS, a sequence of interactive diagnostics, as a string.
They are sorted by position and separated by blank lines.  RESULT, if
non-nil, is the `nael-rpc-result' they come from, recorded in the
text."
  (let ((diagnostics
         (sort (append diagnostics nil)
               :key (lambda (diagnostic)
                      (let ((start (plist-get (plist-get diagnostic :range)
                                              :start)))
                        (list (plist-get start :line)
                              (plist-get start :character)
                              (or (plist-get diagnostic :severity) 0)))))))
    (with-temp-buffer
      (let ((first t))
        (dolist (diagnostic diagnostics)
          (unless first (insert "\n\n"))
          (setq first nil)
          (nael-infoview-lean--insert-diagnostic diagnostic)))
      (when result
        (put-text-property (point-min) (point-max)
                           'nael-infoview-lean-result result))
      (buffer-string))))

(defun nael-infoview-lean--render-diagnostics (result)
  "Render the diagnostics of RESULT on its line, or return nil.
RESULT is from `getInteractiveDiagnostics', called at a position
whose line it is about."
  (let* ((line (plist-get (plist-get (nael-rpc-result-params result)
                                     :position)
                          :line))
         (diagnostics (seq-filter
                       (lambda (diagnostic)
                         (nael-infoview-lean-diagnostic-on-line-p
                          diagnostic line))
                       (nael-rpc-result-value result))))
    (when diagnostics
      (nael-infoview-lean-render-messages diagnostics result))))

;;;; Rendering hover

;; The contents of an LSP Hover are a MarkupContent ({kind, value},
;; markdown or plaintext), a MarkedString (a markdown string, or
;; {language, value}), or an array of MarkedStrings.  Lean sends
;; markdown: the signature in a ```lean code block, then the docstring.
;; Markdown is rendered by a markdown major mode, see
;; `nael-infoview-lean-hover-markdown-mode': `markdown-ts-view-mode'
;; (built into Emacs 31) if its grammars are installed, else
;; `gfm-view-mode' of the markdown-mode package, else the plain
;; fallback `nael-infoview-lean-format-hover-plain'.  The modes fontify
;; ```lean blocks with `nael-mode' if the Lean grammar is installed;
;; the fallback does so with Nael's font-lock rules.  Only the visible
;; text is kept, so hidden markup such as fences is not copied along.

(defun nael-infoview-lean--hover-empty-p (contents)
  "Return non-nil if CONTENTS, those of an LSP Hover, show nothing."
  (cond ((stringp contents) (string-blank-p contents))
        ((vectorp contents)
         (seq-every-p #'nael-infoview-lean--hover-empty-p contents))
        ((and (consp contents) (keywordp (car contents)))
         (let ((value (plist-get contents :value)))
           (or (not (stringp value)) (string-blank-p value))))
        (t t)))

(defconst nael-infoview-lean--code-block-regexp
  (rx bol "```" (* blank) (group (* (not (any "`\n")))) "\n"
      (group (*? (* nonl) "\n"))
      "```" (* blank) eol)
  "Regexp matching a fenced code block: group 1 is its language, group 2
its code with the final newline.")

(defun nael-infoview-lean--fontify-lean (code)
  "Return CODE, a string of Lean, fontified by Nael if possible."
  (if (fboundp 'nael-eglot-eldoc-fontify)
      (nael-eglot-eldoc-fontify code)
    code))

(defun nael-infoview-lean--code-blocks (string &optional strip)
  "Return STRING with the code of its ```lean blocks fontified.
The faces of Nael's font-lock rules are added before those already
there, such as markdown's.  The fences may be invisible, as Eglot's
formatter leaves them.  If STRIP, remove the fences of every code
block, leaving their code."
  (let ((string (copy-sequence string))
        (start 0)
        (parts nil))
    (while (string-match nael-infoview-lean--code-block-regexp string start)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (code-beg (match-beginning 2))
             (code-end (max code-beg (1- (match-end 2))))
             (lang (downcase (string-trim (match-string 1 string)))))
        (when (and (member lang '("lean" "lean4")) (< code-beg code-end))
          (let ((fontified (nael-infoview-lean--fontify-lean
                            (substring-no-properties string code-beg
                                                     code-end)))
                (pos 0))
            (while (< pos (length fontified))
              (let ((next (next-single-property-change pos 'face fontified
                                                       (length fontified)))
                    (face (get-text-property pos 'face fontified)))
                (when face
                  (add-face-text-property (+ code-beg pos) (+ code-beg next)
                                          face nil string))
                (setq pos next)))))
        (when strip
          (push (substring string start beg) parts)
          (push (substring string code-beg code-end) parts))
        (setq start end)))
    (if strip
        (apply #'concat (nreverse (cons (substring string start) parts)))
      string)))

(defun nael-infoview-lean--format-markup-plain (markup)
  "Return MARKUP, an LSP MarkupContent or MarkedString, as plain text.
Markdown is shown as it is, but for the fences of code blocks."
  (cond
   ((stringp markup) (nael-infoview-lean--code-blocks markup t))
   ((plist-get markup :language)
    (nael-infoview-lean--code-blocks
     (format "```%s\n%s\n```" (plist-get markup :language)
             (or (plist-get markup :value) ""))
     t))
   ((equal (plist-get markup :kind) "plaintext")
    (or (plist-get markup :value) ""))
   (t (nael-infoview-lean--code-blocks (or (plist-get markup :value) "") t))))

(defun nael-infoview-lean-format-hover-plain (contents)
  "Return CONTENTS, those of an LSP Hover, as plain text.
This is the fallback of `nael-infoview-lean-format-hover' without
Eglot's formatter: the server's text, line breaks included, without
the fences of code blocks, the code of ```lean blocks fontified."
  (mapconcat #'nael-infoview-lean--format-markup-plain
             (if (vectorp contents) contents (list contents))
             "\n"))

(defun nael-infoview-lean--markdown-ts-available-p ()
  "Return non-nil if `markdown-ts-view-mode' and its grammars are available."
  (and (require 'markdown-ts-mode nil t)
       (fboundp 'markdown-ts-view-mode)
       (treesit-available-p)
       (treesit-ready-p 'markdown t)
       (treesit-ready-p 'markdown-inline t)))

(defun nael-infoview-lean--markdown-mode-available-p ()
  "Return non-nil if `gfm-view-mode' of the markdown-mode package is available."
  (and (require 'markdown-mode nil t)
       (fboundp 'gfm-view-mode)))

(defun nael-infoview-lean--hover-markdown-mode ()
  "Return the major mode to render hover markdown with, or nil for none.
See `nael-infoview-lean-hover-markdown-mode'."
  (pcase nael-infoview-lean-hover-markdown-mode
    ('auto (cond ((nael-infoview-lean--markdown-ts-available-p)
                  'markdown-ts-view-mode)
                 ((nael-infoview-lean--markdown-mode-available-p)
                  'gfm-view-mode)))
    ('markdown-ts-view-mode (and (nael-infoview-lean--markdown-ts-available-p)
                                 'markdown-ts-view-mode))
    ('gfm-view-mode (and (nael-infoview-lean--markdown-mode-available-p)
                         'gfm-view-mode))
    ((and (pred functionp) mode) mode)))

(defun nael-infoview-lean--lean-code-mode ()
  "Return the mode for fontifying ```lean blocks in markdown, or nil.
That is `nael-mode', unless the Lean grammar is not installed, in
which case the markdown mode's own choice is left alone."
  (and (fboundp 'nael-mode)
       (treesit-available-p)
       (treesit-ready-p 'lean t)
       'nael-mode))

(defvar markdown-ts-code-block-modes)
(defvar markdown-code-lang-modes)
(defvar markdown-fontify-code-blocks-natively)

(defun nael-infoview-lean--visible-string ()
  "Return the text of the current buffer that is not invisible.
Keep its faces and display properties, but none that only make sense
in the current buffer, such as keymaps."
  (let ((pos (point-min))
        (parts nil))
    (while (< pos (point-max))
      (let ((next (next-single-char-property-change pos 'invisible nil
                                                    (point-max))))
        (unless (invisible-p pos)
          (push (buffer-substring pos next) parts))
        (setq pos next)))
    (let ((string (apply #'concat (nreverse parts))))
      (remove-list-of-text-properties
       0 (length string)
       '(invisible keymap local-map mouse-face help-echo follow-link
         fontified font-lock-multiline)
       string)
      string)))

(defun nael-infoview-lean--render-markdown (markdown mode)
  "Return MARKDOWN, a string, rendered by the major mode MODE.
Fenced ```lean blocks are fontified by `nael-mode' if possible.
Return nil if MODE fails."
  (let ((lean-mode (nael-infoview-lean--lean-code-mode)))
    (condition-case nil
        (with-temp-buffer
          (insert markdown)
          (let ((inhibit-message t)
                (message-log-max nil)
                (markdown-ts-code-block-modes
                 (append (and lean-mode `((lean ,lean-mode) (lean4 ,lean-mode)))
                         (bound-and-true-p markdown-ts-code-block-modes)))
                (markdown-code-lang-modes
                 (append (and lean-mode `(("lean" . ,lean-mode)
                                          ("lean4" . ,lean-mode)))
                         (bound-and-true-p markdown-code-lang-modes)))
                (markdown-fontify-code-blocks-natively t))
            (delay-mode-hooks (funcall mode))
            (font-lock-ensure)
            (nael-infoview-lean--visible-string)))
      (error nil))))

(defun nael-infoview-lean--format-markup (markup mode)
  "Return MARKUP, an LSP MarkupContent or MarkedString, as a string.
Render markdown with MODE, a major mode, or as plain text if MODE is
nil or fails.  Plaintext is shown as it is."
  (let ((markdown (cond ((stringp markup) markup)
                        ((plist-get markup :language)
                         (format "```%s\n%s\n```"
                                 (plist-get markup :language)
                                 (or (plist-get markup :value) "")))
                        ((equal (plist-get markup :kind) "plaintext") nil)
                        (t (or (plist-get markup :value) "")))))
    (or (and markdown mode (stringp markdown)
             (nael-infoview-lean--render-markdown markdown mode))
        (nael-infoview-lean--format-markup-plain markup))))

(defun nael-infoview-lean-format-hover (contents)
  "Return CONTENTS, those of an LSP Hover, as a string, or nil if empty.
Markdown is rendered with the mode chosen by
`nael-infoview-lean-hover-markdown-mode', or else as by
`nael-infoview-lean-format-hover-plain', in full, with the server's
line breaks."
  (unless (nael-infoview-lean--hover-empty-p contents)
    (let* ((mode (nael-infoview-lean--hover-markdown-mode))
           (text (string-trim
                  (mapconcat (lambda (markup)
                               (nael-infoview-lean--format-markup markup mode))
                             (if (vectorp contents) contents (list contents))
                             "\n"))))
      (unless (string-empty-p text) text))))

(defun nael-infoview-lean--render-hover (hover)
  "Render HOVER, the result of `textDocument/hover', or return nil."
  (when (and hover (listp hover))
    (nael-infoview-lean-format-hover (plist-get hover :contents))))

;;;; Expanding and collapsing traces

(defvar nael-infoview-lean--lazy-children
  (make-hash-table :test #'eq :weakness 'key)
  "The fetched children of traces, by trace (a JSON plist).
A value is `pending' while they are fetched, then the
`nael-rpc-result' of `lazyTraceChildrenToInteractive', owned by the
result that holds the reference to the children.")

(defun nael-infoview-lean--trace-heading (&optional pos)
  "Return (TRACE BEG . END) for the heading of a trace at POS, or nil.
POS defaults to point; if there is no heading there, the first one
that starts on its line counts."
  (let* ((pos (or pos (point)))
         (pos (if (get-text-property pos 'nael-infoview-lean-trace) pos
                (save-excursion
                  (goto-char pos)
                  (text-property-not-all (line-beginning-position)
                                         (line-end-position)
                                         'nael-infoview-lean-trace nil)))))
    (when-let* ((pos pos)
                (trace (get-text-property pos 'nael-infoview-lean-trace)))
      (cons trace
            (cons (if (and (> pos (point-min))
                           (eq trace (get-text-property
                                      (1- pos) 'nael-infoview-lean-trace)))
                      (previous-single-property-change
                       pos 'nael-infoview-lean-trace nil (point-min))
                    pos)
                  (next-single-property-change
                   pos 'nael-infoview-lean-trace nil (point-max)))))))

(defun nael-infoview-lean--trace-children-end (trace pos)
  "Return the end of the children of TRACE that start at POS, or nil.
Nil means that TRACE is collapsed."
  (let ((prop 'nael-infoview-lean-trace-children)
        (end pos))
    (while (and (< end (point-max))
                (memq trace (get-text-property end prop)))
      (setq end (next-single-property-change end prop nil (point-max))))
    (and (> end pos) end)))

(defun nael-infoview-lean--set-indicator (beg end expanded)
  "Show the trace whose heading is BEG..END as EXPANDED or not."
  (when-let* ((pos (text-property-any beg end
                                      'nael-infoview-lean-trace-indicator t)))
    (let* ((next (next-single-property-change
                  pos 'nael-infoview-lean-trace-indicator nil end))
           (props (text-properties-at pos))
           (indicator (nael-infoview-lean--indicator expanded)))
      ;; Keep the properties of the heading, but not those of the view.
      (cl-loop for (prop value) on props by #'cddr
               unless (memq prop '(face nael-infoview-section))
               do (put-text-property 0 (length indicator) prop value
                                     indicator))
      (nael-infoview-replace-body-text pos next indicator))))

(defun nael-infoview-lean--children-text (trace children result outer)
  "Return CHILDREN of TRACE rendered for insertion after its heading.
RESULT is the `nael-rpc-result' holding their references.  OUTER is
the list of traces the heading of TRACE is a child of."
  (with-temp-buffer
    (nael-infoview-lean--insert-trace-children trace children)
    (dolist (outer outer)
      (nael-infoview-lean--add-to-list-property
       (point-min) (point-max) 'nael-infoview-lean-trace-children outer))
    (when result
      (put-text-property (point-min) (point-max)
                         'nael-infoview-lean-result result))
    (buffer-string)))

(defun nael-infoview-lean--trace-note (trace note face outer &optional loading)
  "Return NOTE as the provisional children of TRACE, in FACE.
OUTER is as for `nael-infoview-lean--children-text'.  If LOADING, mark
it as the placeholder of children being fetched."
  (let ((text (concat "\n"
                      (make-string (+ 2 (or (plist-get trace :indent) 0)) ?\s)
                      (propertize note 'face face))))
    (put-text-property 0 (length text) 'nael-infoview-lean-trace-children
                       (cons trace outer) text)
    (when loading
      (put-text-property 0 (length text) 'nael-infoview-lean-trace-loading
                         trace text))
    text))

(defun nael-infoview-lean--outer-traces (trace pos)
  "Return the traces that the heading of TRACE at POS is a child of."
  (remq trace (get-text-property pos 'nael-infoview-lean-trace-children)))

(defun nael-infoview-lean--fill-placeholders (trace function)
  "Replace the loading placeholders of TRACE in every view.
FUNCTION is called with the list of outer traces of a placeholder and
returns its replacement."
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (eq (buffer-local-value 'major-mode buffer)
                   'nael-infoview-view-mode))
      (with-current-buffer buffer
        (let ((pos (point-min)))
          (while (setq pos (text-property-any
                            pos (point-max)
                            'nael-infoview-lean-trace-loading trace))
            (let ((end (next-single-property-change
                        pos 'nael-infoview-lean-trace-loading nil (point-max)))
                  (outer (cdr (memq trace (get-text-property
                                           pos
                                           'nael-infoview-lean-trace-children)))))
              (unless (nael-infoview-replace-body-text
                       pos end (funcall function outer))
                (setq pos end)))))))))

(defun nael-infoview-lean--fetch-children (trace parent)
  "Fetch the lazy children of TRACE, whose reference PARENT holds.
PARENT is a `nael-rpc-result'.  The children's result is owned by
PARENT, so its references are released along with PARENT's.  The
loading placeholders of TRACE are then replaced in every view."
  (puthash trace 'pending nael-infoview-lean--lazy-children)
  (nael-rpc-call-at
   parent "Lean.Widget.lazyTraceChildrenToInteractive"
   (plist-get (plist-get trace :children) :lazy)
   (lambda (status payload)
     (if (and (eq status 'ok) (nael-rpc-adopt parent payload))
         (progn
           (puthash trace payload nael-infoview-lean--lazy-children)
           (nael-infoview-lean--fill-placeholders
            trace
            (lambda (outer)
              (nael-infoview-lean--children-text
               trace (nael-rpc-result-value payload) payload outer))))
       ;; Failed, or PARENT was disposed of: the trace's section shows
       ;; another payload, and no view should still show the trace.
       (remhash trace nael-infoview-lean--lazy-children)
       (let ((note (if (eq status 'ok) "the trace is gone; refresh (g)"
                     (nael-infoview--error-note status payload))))
         (nael-infoview-lean--fill-placeholders
          trace
          (lambda (outer)
            (nael-infoview-lean--trace-note trace note 'error outer))))))))

(defun nael-infoview-lean-toggle-trace (&optional event)
  "Expand or collapse the trace whose heading is at point or on its line.
With a mouse EVENT, the trace clicked on.  Expanding a trace whose
children the server did not send fetches them; they are shown once
they arrive.  The rest of the view stays as it is."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (posn-set-point (event-end event)))
  (pcase-let* ((`(,trace ,beg . ,end)
                (or (nael-infoview-lean--trace-heading)
                    (user-error "No trace here")))
               (children-end (nael-infoview-lean--trace-children-end
                              trace end))
               (outer (nael-infoview-lean--outer-traces trace beg)))
    (cond
     ((nael-infoview-lean--trace-leaf-p trace)
      (message "This trace has no children"))
     (children-end
      (nael-infoview-replace-body-text end children-end "")
      (nael-infoview-lean--set-indicator beg end nil))
     (t
      (let* ((parent (get-text-property beg 'nael-infoview-lean-result))
             (fetched (gethash trace nael-infoview-lean--lazy-children))
             (text
              (cond
               ((not (nael-infoview-lean--trace-lazy-p trace))
                (nael-infoview-lean--children-text
                 trace (plist-get (plist-get trace :children) :strict)
                 parent outer))
               ((and (nael-rpc-result-p fetched)
                     (nael-rpc-result-live-p fetched))
                (nael-infoview-lean--children-text
                 trace (nael-rpc-result-value fetched) fetched outer))
               ((not (and parent (nael-rpc-result-live-p parent)))
                (nael-infoview-lean--trace-note
                 trace "the RPC session is closed; refresh (g)" 'error
                 outer))
               (t
                (unless (eq fetched 'pending)
                  (setq fetched nil))
                (nael-infoview-lean--trace-note
                 trace "loading…" 'nael-infoview-note outer t)))))
        (nael-infoview-replace-body-text end end text)
        (nael-infoview-lean--set-indicator beg end t)
        ;; Fetch only once the placeholder is in place.
        (when (and (nael-infoview-lean--trace-lazy-p trace)
                   (null fetched)
                   parent (nael-rpc-result-live-p parent))
          (nael-infoview-lean--fetch-children trace parent)))))))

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
                       '(lean-goal)))
  (nael-infoview-define-source
   'lean-messages
   :title "Messages"
   :order 30
   :delay 0.1
   :request #'nael-infoview-lean--request-diagnostics
   :render #'nael-infoview-lean--render-diagnostics
   :key #'nael-infoview-lean--key
   :release #'nael-rpc-dispose
   :retain #'nael-rpc-retain
   :empty-policy 'hide)
  (nael-infoview-define-source
   'lean-hover
   :title "Hover"
   :order 40
   :delay 0.2
   :request #'nael-infoview-lean--request-hover
   :render #'nael-infoview-lean--render-hover
   ;; The same documentation, say at another occurrence of a name, is
   ;; not rendered again.
   :key (lambda (hover) (and (listp hover) (plist-get hover :contents)))
   :empty-policy 'hide))

(defun nael-infoview-lean--request-hover (done)
  "Request the hover information at point, then call DONE.
Without `nael-infoview-lean-hover', or if the server does not offer
hover (or the client ignores it, see `eglot-ignored-server-capabilities'),
answer at once with nothing, which hides the section."
  (if (and nael-infoview-lean-hover
           (nael-rpc-lsp-supports-p "textDocument/hover"))
      (nael-rpc-lsp-request "textDocument/hover" #'identity done)
    (funcall done 'ok nil)
    nil))

(defun nael-infoview-lean--line-range (position-params)
  "Return the parameters of `getInteractiveDiagnostics' for a line.
The line is that of POSITION-PARAMS, LSP TextDocumentPositionParams."
  (let ((line (plist-get (plist-get position-params :position) :line)))
    (list :lineRange (list :start line :end (1+ line)))))

(defun nael-infoview-lean--request-diagnostics (done)
  "Request the interactive diagnostics on the line of point, then call DONE.
The server answers with the diagnostics it has, without waiting for
the line to be elaborated; see `nael-infoview-lean--diagnostics-changed'
for how the section keeps up."
  (nael-rpc-call "Lean.Widget.getInteractiveDiagnostics"
                 #'nael-infoview-lean--line-range done))

(defun nael-infoview-lean--diagnostics-changed (buffer)
  "Refresh the Messages sections of the views located in BUFFER.
Called through `nael-rpc-diagnostics-functions' when the server has
published diagnostics for BUFFER or finished processing it."
  (nael-infoview-refresh-source buffer 'lean-messages))

(add-hook 'nael-rpc-diagnostics-functions
          #'nael-infoview-lean--diagnostics-changed)

(defun nael-infoview-lean--restarted (buffer)
  "Query the views located in BUFFER anew, whose file was restarted.
Meant for `nael-restart-file-functions', after the RPC sessions of
BUFFER have been dropped: the new requests open new sessions with the
server's new worker for the file."
  (with-current-buffer buffer
    (nael-infoview-refresh-buffer)))

(add-hook 'nael-restart-file-functions #'nael-infoview-lean--restarted)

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

;;;;; Hover: in the info view or in the echo area

;; The LSP clients put their hover function in the buffer-local
;; `eldoc-documentation-functions' whenever they start managing a
;; buffer.  While `nael-infoview-mode' is on, Nael replaces it there,
;; at the same place, by a wrapper that calls it only while the info
;; view does not show hover for point (`nael-infoview-lean-hover-shown-p').
;; The decision is made at each ElDoc run, and again when the answer
;; arrives, so showing or hiding the view needs no change to the hook;
;; only the echo area and ElDoc's memory of its last request are
;; brought up to date then (`nael-infoview-lean--visibility-changed').
;; The replacement is redone each time the client (re)starts managing
;; the buffer, after it has added its function again, and undone when
;; `nael-infoview-mode' is turned off.  Other buffers are not affected.

(defun nael-infoview-lean-hover-shown-p ()
  "Return non-nil if the info view shows the hover at point here.
That is, if `nael-infoview-lean-hover' is on, `nael-infoview-mode' is
on in the current buffer, whose info-view sources include `lean-hover',
and the following view is visible (see
`nael-infoview-following-visible-p') and located in this buffer.
Pinned views show other locations, and do not count."
  (and nael-infoview-lean-hover
       (bound-and-true-p nael-infoview-mode)
       (memq 'lean-hover (nael-infoview--buffer-sources))
       (nael-infoview-following-visible-p (current-buffer))
       t))

(defun nael-infoview-lean--hover-eldoc (function callback args)
  "Call FUNCTION, an ElDoc hover function, with CALLBACK and ARGS.
Unless the info view shows hover, in which case return nil: no
documentation.  If the view comes to show it before FUNCTION answers,
the answer is dropped."
  (unless (nael-infoview-lean-hover-shown-p)
    (let ((buffer (current-buffer)))
      (apply function
             (lambda (doc &rest plist)
               (if (and (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (nael-infoview-lean-hover-shown-p)))
                   (funcall callback nil)
                 (apply callback doc plist)))
             args))))

(defun nael-infoview-lean--eglot-managed-p ()
  "Return non-nil if Eglot manages the current buffer."
  (and (fboundp 'eglot-managed-p) (eglot-managed-p)))

(defun nael-infoview-lean--lsp-managed-p ()
  "Return non-nil if lsp-mode manages the current buffer."
  (bound-and-true-p lsp-managed-mode))

(defun nael-infoview-lean-eglot-hover-eldoc (callback &rest args)
  "`eglot-hover-eldoc-function', unless the info view shows hover.
CALLBACK and ARGS are passed on.  See `nael-infoview-lean-hover-shown-p'."
  (when (nael-infoview-lean--eglot-managed-p)
    (nael-infoview-lean--hover-eldoc #'eglot-hover-eldoc-function
                                     callback args)))

(defun nael-infoview-lean-lsp-hover-eldoc (callback &rest args)
  "`lsp-eldoc-function', unless the info view shows hover.
CALLBACK and ARGS are passed on.  See `nael-infoview-lean-hover-shown-p'."
  (when (nael-infoview-lean--lsp-managed-p)
    (nael-infoview-lean--hover-eldoc #'lsp-eldoc-function callback args)))

(defconst nael-infoview-lean--hover-eldoc-functions
  '((eglot-hover-eldoc-function nael-infoview-lean-eglot-hover-eldoc 90
                                nael-infoview-lean--eglot-managed-p)
    (lsp-eldoc-function nael-infoview-lean-lsp-hover-eldoc 0
                        nael-infoview-lean--lsp-managed-p))
  "The LSP clients' ElDoc hover functions and Nael's wrappers of them.
Each element is (ORIGINAL WRAPPER DEPTH MANAGED-P): DEPTH is the depth
with which the client adds ORIGINAL to `eldoc-documentation-functions',
MANAGED-P a function that tells whether the client manages the buffer.")

(defun nael-infoview-lean--replace-eldoc-function (old new depth)
  "Put NEW in place of OLD in the local `eldoc-documentation-functions'.
NEW takes OLD's position, so that the order of ElDoc's documentation
is kept, and DEPTH, the depth of OLD, for later additions.  Do nothing
if OLD is not there."
  (when (and (local-variable-p 'eldoc-documentation-functions)
             (memq old eldoc-documentation-functions))
    (remove-hook 'eldoc-documentation-functions new t)
    (let ((pos (cl-position old eldoc-documentation-functions)))
      (remove-hook 'eldoc-documentation-functions old t)
      ;; Records NEW's depth, but appends it.
      (add-hook 'eldoc-documentation-functions new depth t)
      (let ((functions (remq new eldoc-documentation-functions)))
        (setq-local eldoc-documentation-functions
                    (append (take pos functions) (list new)
                            (nthcdr pos functions)))))))

(defun nael-infoview-lean--sync-hover-eldoc ()
  "Wrap the LSP clients' ElDoc hover functions per `nael-infoview-mode'.
While the mode is on, each client's hover function in the local
`eldoc-documentation-functions' is replaced by Nael's wrapper; while
it is off, the client's function is put back.  The wrapper of a client
that no longer manages the buffer is removed, as the client removed
its own function."
  (pcase-dolist (`(,original ,wrapper ,depth ,managed-p)
                 nael-infoview-lean--hover-eldoc-functions)
    (cond ((not (funcall managed-p))
           (remove-hook 'eldoc-documentation-functions wrapper t))
          ((bound-and-true-p nael-infoview-mode)
           (nael-infoview-lean--replace-eldoc-function original wrapper
                                                       depth))
          (t
           (nael-infoview-lean--replace-eldoc-function wrapper original
                                                       depth)))))

(defvar eldoc--last-request-state)

(defun nael-infoview-lean--eldoc-forget-request ()
  "Make ElDoc's next run ask for documentation even if point stayed.
ElDoc does not ask again for the same buffer, text and point; this
uses its internal `eldoc--last-request-state', the only way to make
it."
  (when (boundp 'eldoc--last-request-state)
    (setq eldoc--last-request-state nil)))

(defun nael-infoview-lean--visibility-changed (visible)
  "Bring ElDoc up to date with the following view being VISIBLE or not.
Meant for `nael-infoview-following-visibility-functions'.  The next
ElDoc run asks for documentation again, with or without hover; the
commands that display or hide the view are ElDoc commands, so that
it runs right after them.  When the view appears in front of the
buffer it is located in, ElDoc's last message, which may hold hover,
is cleared from the echo area, and not shown again by ElDoc's
`eldoc-pre-command-refresh-echo-area'."
  (when nael-infoview-lean-hover
    (nael-infoview-lean--eldoc-forget-request)
    (when-let* ((visible)
                (message eldoc-last-message)
                ((with-current-buffer (window-buffer (selected-window))
                   (nael-infoview-lean-hover-shown-p))))
      (setq eldoc-last-message nil)
      (when (equal (current-message) message)
        (funcall eldoc-message-function nil)))))

(add-hook 'nael-infoview-following-visibility-functions
          #'nael-infoview-lean--visibility-changed)

(eldoc-add-command 'nael-infoview-display 'nael-infoview-toggle)

(defun nael-infoview-lean--toggle-eldoc ()
  "Disable Nael's ElDoc goal functions while `nael-infoview-mode' is on.
Restore them when it is turned off.  Wrap or unwrap the LSP client's
hover function; see `nael-infoview-lean--sync-hover-eldoc'."
  (if nael-infoview-mode
      (dolist (f '(nael-eglot-eldoc-goal nael-eglot-eldoc-term-goal
                   nael-lsp-eldoc-goal nael-lsp-eldoc-term-goal))
        (remove-hook 'eldoc-documentation-functions f t))
    (cond ((and (fboundp 'eglot-managed-p) (eglot-managed-p))
           (nael-eglot-configure-when-managed))
          ((bound-and-true-p lsp-managed-mode)
           (nael-lsp-configure-when-managed))))
  (nael-infoview-lean--sync-hover-eldoc))

(defun nael-infoview-lean--managed ()
  "Set up this buffer when a language server starts or stops managing it.
Wrap the client's ElDoc hover function, which it adds afresh, and
refresh the views."
  (nael-infoview-lean--sync-hover-eldoc)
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
