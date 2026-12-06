;;; elph-infoview-lean.el --- Lean proof state in ELPH's info view  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Sources for `elph-infoview' that show Lean's proof state:
;;
;; - `lean-goal': the tactic state, from Lean's RPC procedure
;;   `Lean.Widget.getInteractiveGoals';
;; - `lean-term-goal': the expected type, from
;;   `Lean.Widget.getInteractiveTermGoal';
;; - `lean-messages': the diagnostics on the line of point, from
;;   `Lean.Widget.getInteractiveDiagnostics', with expandable traces
;;   (`elph-infoview-lean-toggle-trace').  The section is refreshed
;;   whenever the server publishes diagnostics for the buffer;
;; - `lean-hover': the full hover information, from LSP's
;;   `textDocument/hover', its markdown rendered by a markdown mode,
;;   and where the name at point is defined, from
;;   `textDocument/definition'.
;;
;; - `lean-subexpr': the term hovered over, or at point, in the view
;;   itself, from `Lean.Widget.InteractiveDiagnostics.infoToInteractive';
;;   see the section "The hovered term".
;;
;; In a view, `i' describes the subexpression at point of a goal,
;; expected type or message (its type and docstring) and `M-.' visits
;; its definition, through Lean's RPC procedures for VS Code's info
;; view; see the section "Information about a subexpression".
;;
;; Calls go through `elph-rpc', whose transport is Eglot
;; (`elph-eglot').  While `elph-infoview-mode' is on, ELPH's ElDoc goal
;; functions are disabled, so that ElDoc only shows the rest (hover,
;; signatures, diagnostics).  Hover is shown by ElDoc only while the
;; info view does not show it: Eglot's hover function in `eldoc-documentation-functions' is replaced by a
;; wrapper that calls it unless the following view, with a Hover
;; section, is visible (see `elph-infoview-lean-hover-shown-p').
;;
;; The goals are rendered from the server's structure, not from text:
;; each goal is its case label, its hypotheses and its target after the
;; goal prefix (`⊢', or `|' in `conv' mode).  The terms are the server's
;; pretty-printed text, with its line breaks and indentation, and with
;; the faces of goal diffs.  Every subexpression that the server tags
;; carries its `SubexprInfo' in the text property
;; `elph-infoview-lean-subexprs'; see `elph-infoview-lean-subexpr-at'.
;; The RPC references in a rendering are released when the section's
;; body is replaced or its view killed.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'diff-mode)
(require 'eldoc)
(require 'seq)
(require 'subr-x)

(require 'xref)

(require 'elph)
(require 'elph-infoview)
(require 'elph-rpc)

(declare-function eglot-managed-p "eglot" ())
(declare-function eglot-hover-eldoc-function "eglot" (cb &rest _))
(declare-function elph-eglot-eldoc-fontify "elph-eglot" (string))
(declare-function elph-eglot-configure-when-managed "elph-eglot" ())
(declare-function elph-eglot-eldoc-goal "elph-eglot" (cb &rest _))
(declare-function elph-eglot-eldoc-term-goal "elph-eglot" (cb &rest _))

(defgroup elph-infoview-lean nil
  "Lean proof state in ELPH's info view."
  :group 'elph-infoview
  :prefix "elph-infoview-lean-")

(defcustom elph-infoview-lean-term-goal 'when-no-tactic-state
  "When to show the expected type (Lean's term goal).
`when-no-tactic-state' shows it only where there is no tactic state,
where it is not largely redundant; `always' shows it wherever Lean
reports one."
  :type '(choice (const :tag "Only where there is no tactic state"
                        when-no-tactic-state)
                 (const :tag "Always" always))
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (fboundp 'elph-infoview-lean--define-sources)
           (elph-infoview-lean--define-sources)))
  :group 'elph-infoview-lean)

(defcustom elph-infoview-lean-highlight-subexpr t
  "Whether to highlight the subexpression at point in an info view.
The innermost subexpression of a goal that the server tagged, which
is what hovering or jumping to a definition from there would be about,
is shown in the face `elph-infoview-lean-subexpr-highlight'."
  :type 'boolean
  :group 'elph-infoview-lean)

(defcustom elph-infoview-lean-hover t
  "Whether the info view shows hover information in a Hover section.
If non-nil, the following view shows the full hover information at
point, from LSP's `textDocument/hover', and while it is visible ElDoc
does not show hover in the echo area; while it is not, ElDoc shows
hover as usual.  If nil, there is no Hover section and ElDoc always
shows hover.  The section is shown where the info view's sources
include `lean-hover', see `elph-infoview-sources-alist'."
  :type 'boolean
  :group 'elph-infoview-lean)

(defcustom elph-infoview-lean-hover-definition t
  "Whether the Hover section says where the hovered name is defined.
If non-nil, the section also asks the server for the definition at
point (LSP's `textDocument/definition') and ends with a line giving
its file and line, which \\`RET' or a click visits.  This is the only
place the Hover section shows where a declaration of the current file
or a local variable comes from; for imported declarations, Lean's
hover already names the module."
  :type 'boolean
  :group 'elph-infoview-lean)

(defcustom elph-infoview-lean-hover-markdown-mode 'auto
  "Major mode that renders the markdown of the Hover section.
If `auto', use `markdown-ts-view-mode' if it and the tree-sitter
grammars `markdown' and `markdown-inline' are available, else
`gfm-view-mode' if the markdown-mode package is installed, else show
the markdown as plain text without the fences of code blocks.  If one
of those two modes, use it if available, else plain text.  If nil,
always plain text.  Any other major mode is used as it is.  Either
way, ```lean code blocks are fontified by `elph-mode' if the Lean
grammar is installed."
  :type '(choice (const :tag "Best available" auto)
                 (const :tag "markdown-ts-view-mode" markdown-ts-view-mode)
                 (const :tag "gfm-view-mode (markdown-mode)" gfm-view-mode)
                 (const :tag "Plain text" nil)
                 (function :tag "Other major mode"))
  :group 'elph-infoview-lean)

;;;; Faces

(defface elph-infoview-lean-case
  '((t :inherit font-lock-keyword-face))
  "Face of the label `case NAME' of a goal."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-goal-prefix
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face of the prefix of a goal's target, such as `⊢'."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-hyp-name
  '((t :inherit font-lock-variable-name-face))
  "Face of the names of a hypothesis."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-instance-name
  '((t :inherit font-lock-builtin-face :slant italic))
  "Face of the names of a hypothesis that is a type-class instance."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-type-name
  '((t :inherit font-lock-type-face))
  "Face of the names of a hypothesis that is a type."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-inserted
  '((t :inherit diff-added))
  "Face of a goal or hypothesis that the previous tactic state lacked.
It applies to the names of a hypothesis, and to the case label and the
prefix of a goal."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-removed
  '((t :inherit diff-removed))
  "Face of a goal or hypothesis that the next tactic state will lack.
It applies to the names of a hypothesis, and to the case label and the
prefix of a goal."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-was-changed
  '((t :inherit diff-refine-added))
  "Face of a subexpression that the last tactic changed."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-was-inserted
  '((t :inherit diff-refine-added))
  "Face of a subexpression that the last tactic inserted."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-was-deleted
  '((t :inherit diff-refine-added))
  "Face of a subexpression that the last tactic deleted."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-will-change
  '((t :inherit diff-refine-removed))
  "Face of a subexpression that the next tactic will change."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-will-insert
  '((t :inherit diff-refine-removed))
  "Face of a subexpression where the next tactic will insert something."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-will-delete
  '((t :inherit diff-refine-removed))
  "Face of a subexpression that the next tactic will delete."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-subexpr-highlight
  '((t :inherit highlight))
  "Face of the subexpression at point; see `elph-infoview-lean-highlight-subexpr'."
  :group 'elph-infoview-lean)

(defconst elph-infoview-lean-diff-faces
  '(("wasChanged" . elph-infoview-lean-was-changed)
    ("willChange" . elph-infoview-lean-will-change)
    ("wasInserted" . elph-infoview-lean-was-inserted)
    ("willInsert" . elph-infoview-lean-will-insert)
    ("wasDeleted" . elph-infoview-lean-was-deleted)
    ("willDelete" . elph-infoview-lean-will-delete))
  "Alist mapping the `diffStatus' of a subexpression to its face.")

;;;; Rendering

;; The text properties of a rendering:
;;
;; - `elph-infoview-lean-subexprs': on the text of each subexpression
;;   that the server tagged, the list of the `SubexprInfo's (JSON plists
;;   with `:info', an RPC reference, `:subexprPos' and `:diffStatus')
;;   of the subexpressions it is part of, innermost first.  Each plist
;;   is a distinct object, so the extent of a subexpression is where it
;;   is `memq' of the property.
;; - `elph-infoview-lean-hyp': on a hypothesis, its JSON plist.
;; - `elph-infoview-lean-goal': on a goal, its JSON plist (with `:ctx').
;; - `elph-infoview-lean-result': on the whole rendering, the
;;   `elph-rpc-result' that holds the references, for further calls with
;;   `elph-rpc-call-at'.

(defun elph-infoview-lean--true-p (value)
  "Return non-nil if VALUE, an optional JSON boolean, is true."
  (eq value t))

(defun elph-infoview-lean--insert-code (code)
  "Insert CODE, a Lean `TaggedText SubexprInfo' as JSON, at point.
The text is the server's, unchanged; see the commentary of this
section for the text properties."
  (cond
   ((stringp (plist-get code :text))
    (insert (plist-get code :text)))
   ((plist-member code :append)
    (mapc #'elph-infoview-lean--insert-code (plist-get code :append)))
   ((plist-member code :tag)
    (let* ((tag (plist-get code :tag))
           (info (aref tag 0))
           (beg (point)))
      (elph-infoview-lean--insert-code (aref tag 1))
      (let ((end (point))
            (pos beg))
        ;; Add INFO as the outermost subexpression of the text, whose
        ;; inner subexpressions were added by the recursive call.
        (while (< pos end)
          (let ((next (next-single-property-change
                       pos 'elph-infoview-lean-subexprs nil end)))
            (put-text-property pos next 'elph-infoview-lean-subexprs
                               (append (get-text-property
                                        pos 'elph-infoview-lean-subexprs)
                                       (list info)))
            (setq pos next)))
        ;; Called as the mouse moves over the text; see
        ;; `elph-infoview-lean--subexpr-help-echo'.
        (put-text-property beg end 'help-echo
                           #'elph-infoview-lean--subexpr-help-echo)
        (when-let* ((face (cdr (assoc (plist-get info :diffStatus)
                                      elph-infoview-lean-diff-faces))))
          ;; Append, so that the faces of inner subexpressions win.
          (add-face-text-property beg end face t)))))
   (t (error "Unknown TaggedText: %S" code))))

(defun elph-infoview-lean--diff-face (object)
  "Return the face of OBJECT, a goal or hypothesis, for its diff status."
  (cond ((elph-infoview-lean--true-p (plist-get object :isInserted))
         'elph-infoview-lean-inserted)
        ((elph-infoview-lean--true-p (plist-get object :isRemoved))
         'elph-infoview-lean-removed)))

(defun elph-infoview-lean--insert-hyp (hyp)
  "Insert HYP, a Lean `InteractiveHypothesisBundle' as JSON, at point."
  (let ((beg (point))
        (name-face (cond ((elph-infoview-lean--true-p
                           (plist-get hyp :isInstance))
                          'elph-infoview-lean-instance-name)
                         ((elph-infoview-lean--true-p (plist-get hyp :isType))
                          'elph-infoview-lean-type-name)
                         (t 'elph-infoview-lean-hyp-name)))
        (diff-face (elph-infoview-lean--diff-face hyp))
        ;; As the server's own `InteractiveGoalCore.pretty'.
        (names (cl-remove "[anonymous]" (append (plist-get hyp :names) nil)
                          :test #'equal)))
    (insert (mapconcat (lambda (name)
                         (propertize name 'face
                                     (if diff-face (list diff-face name-face)
                                       name-face)))
                       names " "))
    (insert (if names " : " ": "))
    (elph-infoview-lean--insert-code (plist-get hyp :type))
    (when-let* ((value (plist-get hyp :val)))
      (insert " := ")
      (elph-infoview-lean--insert-code value))
    (put-text-property beg (point) 'elph-infoview-lean-hyp hyp)))

(defun elph-infoview-lean--insert-goal (goal prefix)
  "Insert GOAL, a Lean interactive goal as JSON, at point.
PREFIX is the prefix of the target if GOAL has no `goalPrefix'."
  (let ((beg (point))
        (diff-face (elph-infoview-lean--diff-face goal)))
    (when-let* ((name (plist-get goal :userName)))
      (insert (propertize (concat "case " name)
                          'face (if diff-face
                                    (list diff-face 'elph-infoview-lean-case)
                                  'elph-infoview-lean-case))
              "\n"))
    (seq-doseq (hyp (plist-get goal :hyps))
      (elph-infoview-lean--insert-hyp hyp)
      (insert "\n"))
    (insert (propertize (or (plist-get goal :goalPrefix) prefix)
                        'face (if diff-face
                                  (list diff-face
                                        'elph-infoview-lean-goal-prefix)
                                'elph-infoview-lean-goal-prefix)))
    (elph-infoview-lean--insert-code (plist-get goal :type))
    (put-text-property beg (point) 'elph-infoview-lean-goal goal)))

(defun elph-infoview-lean-render-goals (goals &optional result)
  "Return GOALS, a list or vector of Lean interactive goals, as a string.
Goals are separated by a blank line.  RESULT, if non-nil, is the
`elph-rpc-result' they come from, recorded in the text."
  (with-temp-buffer
    (let ((first t))
      (seq-doseq (goal goals)
        (unless first (insert "\n\n"))
        (setq first nil)
        (elph-infoview-lean--insert-goal goal "⊢ ")))
    (when result
      (put-text-property (point-min) (point-max)
                         'elph-infoview-lean-result result))
    (buffer-string)))

(defun elph-infoview-lean--render-goals (result)
  "Render the goals of RESULT, from `getInteractiveGoals', or return nil."
  (when-let* ((goals (plist-get (elph-rpc-result-value result) :goals))
              ((not (seq-empty-p goals))))
    (elph-infoview-lean-render-goals goals result)))

(defun elph-infoview-lean--render-term-goal (result)
  "Render the goal of RESULT, from `getInteractiveTermGoal', or return nil."
  (when-let* ((goal (elph-rpc-result-value result)))
    (elph-infoview-lean-render-goals (list goal) result)))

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
;; - `elph-infoview-lean-diagnostic': on each diagnostic, its JSON plist.
;; - `elph-infoview-lean-trace': on the heading of a trace (from the
;;   beginning of its line), the trace's JSON plist.  Each trace is a
;;   distinct object, which identifies it.
;; - `elph-infoview-lean-trace-children': on the children of expanded
;;   traces, starting with the newline after the heading, the list of
;;   the traces they belong to, innermost first.  Collapsing a trace
;;   deletes the text that has it in this list.
;; - `elph-infoview-lean-trace-indicator': t on the fold indicator.
;; - `elph-infoview-lean-trace-loading': on the placeholder shown while
;;   the children of a trace are fetched, the trace.

(defcustom elph-infoview-lean-trace-indicators nil
  "Strings marking collapsed and expanded traces, or nil for the default.
The value is (COLLAPSED . EXPANDED), two strings of the same width.
The default is (\"▶\" . \"▼\"), or (\">\" . \"v\") where these cannot
be displayed."
  :type '(choice (const :tag "Default" nil)
                 (cons (string :tag "Collapsed") (string :tag "Expanded")))
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-error
  '((t :inherit compilation-error))
  "Face of the severity of an error in the Messages section."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-warning
  '((t :inherit compilation-warning))
  "Face of the severity of a warning in the Messages section."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-information
  '((t :inherit compilation-info))
  "Face of the severity of an information in the Messages section."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-hint
  '((t :inherit shadow))
  "Face of the severity of a hint in the Messages section."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-message-position
  '((t :inherit compilation-line-number))
  "Face of the position of a message in the Messages section."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-trace-class
  '((t :inherit font-lock-comment-face))
  "Face of the class of a trace, such as `[Meta.synthInstance]'."
  :group 'elph-infoview-lean)

(defface elph-infoview-lean-trace-indicator
  '((t :inherit font-lock-builtin-face))
  "Face of the fold indicator of a trace."
  :group 'elph-infoview-lean)

(defconst elph-infoview-lean--severities
  '((1 "error" elph-infoview-lean-error)
    (2 "warning" elph-infoview-lean-warning)
    (3 "information" elph-infoview-lean-information)
    (4 "hint" elph-infoview-lean-hint))
  "LSP's diagnostic severities: (NUMBER LABEL FACE).")

(defvar-keymap elph-infoview-lean-trace-map
  :doc "Keymap on the headings of traces in an info view."
  "TAB" #'elph-infoview-lean-toggle-trace
  "RET" #'elph-infoview-lean-toggle-trace
  "<mouse-1>" #'elph-infoview-lean-toggle-trace)

(defun elph-infoview-lean--indicator (expanded)
  "Return the fold indicator of a trace, EXPANDED or not, as a string."
  (let ((indicators (or elph-infoview-lean-trace-indicators
                        (if (and (char-displayable-p ?▶)
                                 (char-displayable-p ?▼))
                            '("▶" . "▼")
                          '(">" . "v")))))
    (propertize (if expanded (cdr indicators) (car indicators))
                'face 'elph-infoview-lean-trace-indicator
                'elph-infoview-lean-trace-indicator t)))

(defun elph-infoview-lean--trace-lazy-p (trace)
  "Return non-nil if the children of TRACE must be fetched."
  (plist-member (plist-get trace :children) :lazy))

(defun elph-infoview-lean--trace-leaf-p (trace)
  "Return non-nil if TRACE has no children."
  (let ((children (plist-get trace :children)))
    (and (not (plist-member children :lazy))
         (seq-empty-p (plist-get children :strict)))))

(defun elph-infoview-lean--insert-embed (embed)
  "Insert EMBED, a Lean `MsgEmbed' as JSON, at point."
  (cond
   ((plist-member embed :expr)
    (elph-infoview-lean--insert-code (plist-get embed :expr)))
   ((plist-member embed :goal)
    (elph-infoview-lean--insert-goal (plist-get embed :goal) "⊢ "))
   ((plist-member embed :widget)
    ;; The server's fallback for clients without widgets.
    (elph-infoview-lean--insert-message
     (plist-get (plist-get embed :widget) :alt)))
   ((plist-member embed :trace)
    (elph-infoview-lean--insert-trace (plist-get embed :trace)))
   (t (error "Unknown message embed: %S" embed))))

(defun elph-infoview-lean--insert-message (message)
  "Insert MESSAGE, a Lean `InteractiveMessage' as JSON, at point."
  (cond
   ((stringp (plist-get message :text))
    (insert (plist-get message :text)))
   ((plist-member message :append)
    (seq-doseq (part (plist-get message :append))
      (elph-infoview-lean--insert-message part)))
   ((plist-member message :tag)
    ;; The tag's own text is empty.
    (elph-infoview-lean--insert-embed (aref (plist-get message :tag) 0)))
   (t (error "Unknown message: %S" message))))

(defun elph-infoview-lean--add-to-list-property (beg end prop value)
  "Append VALUE to the list in property PROP of the text from BEG to END."
  (let ((pos beg))
    (while (< pos end)
      (let ((next (next-single-property-change pos prop nil end)))
        (put-text-property pos next prop
                           (append (get-text-property pos prop) (list value)))
        (setq pos next)))))

(defun elph-infoview-lean--insert-trace (trace)
  "Insert TRACE, the JSON plist of a trace embed, at point.
Its heading goes on a line of its own, at the column of its `indent';
its children follow if it is expanded, which it is unless `collapsed'
or its children must be fetched."
  (let ((indent (or (plist-get trace :indent) 0))
        (expanded (not (or (elph-infoview-lean--true-p
                            (plist-get trace :collapsed))
                           (elph-infoview-lean--trace-lazy-p trace))))
        (leaf (elph-infoview-lean--trace-leaf-p trace)))
    ;; Traces are not separated by newlines: the server leaves it to
    ;; clients to put each on a line of its own.
    (unless (save-excursion (skip-chars-backward " ") (bolp))
      (insert "\n"))
    (insert (make-string (max 0 (- indent (current-column))) ?\s))
    (let ((beg (line-beginning-position)))
      (insert (if leaf
                  (make-string (string-width (elph-infoview-lean--indicator
                                              nil))
                               ?\s)
                (elph-infoview-lean--indicator expanded))
              " "
              (propertize (format "[%s]" (plist-get trace :cls))
                          'face 'elph-infoview-lean-trace-class)
              " ")
      (elph-infoview-lean--insert-message (plist-get trace :msg))
      (put-text-property beg (point) 'elph-infoview-lean-trace trace)
      (unless leaf
        (add-text-properties beg (point)
                             (list 'keymap elph-infoview-lean-trace-map
                                   'mouse-face 'highlight
                                   'help-echo "mouse-1, RET, TAB: \
expand or collapse this trace"))))
    (when (and expanded (not leaf))
      (elph-infoview-lean--insert-trace-children
       trace (plist-get (plist-get trace :children) :strict)))))

(defun elph-infoview-lean--insert-trace-children (trace children)
  "Insert CHILDREN, a sequence of messages, as the children of TRACE.
Each goes on a new line, two columns further in than TRACE."
  (let ((beg (point))
        (indent (+ 2 (or (plist-get trace :indent) 0))))
    (seq-doseq (child children)
      (insert "\n" (make-string indent ?\s))
      (elph-infoview-lean--insert-message child))
    (elph-infoview-lean--add-to-list-property
     beg (point) 'elph-infoview-lean-trace-children trace)))

(defun elph-infoview-lean--severity (diagnostic)
  "Return (LABEL FACE) for the severity of DIAGNOSTIC."
  (or (cdr (assq (plist-get diagnostic :severity)
                 elph-infoview-lean--severities))
      (list "message" nil)))

(defun elph-infoview-lean--insert-diagnostic (diagnostic)
  "Insert DIAGNOSTIC, a Lean `InteractiveDiagnostic' as JSON, at point.
A header line with its position (1-based line and column, the column
counting UTF-16 code units as LSP does) and severity is followed by the
message."
  (let ((beg (point))
        (start (plist-get (plist-get diagnostic :range) :start))
        (code (plist-get diagnostic :code)))
    (pcase-let ((`(,label ,face) (elph-infoview-lean--severity diagnostic)))
      (insert (propertize (format "%d:%d"
                                  (1+ (plist-get start :line))
                                  (1+ (plist-get start :character)))
                          'face 'elph-infoview-lean-message-position)
              ": "
              (propertize label 'face face)))
    (when (or (stringp code) (numberp code))
      (insert " " (propertize (format "[%s]" code) 'face 'shadow)))
    (insert "\n")
    (elph-infoview-lean--insert-message (plist-get diagnostic :message))
    (put-text-property beg (point) 'elph-infoview-lean-diagnostic diagnostic)))

(defun elph-infoview-lean-diagnostic-on-line-p (diagnostic line)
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

(defun elph-infoview-lean-render-messages (diagnostics &optional result)
  "Return DIAGNOSTICS, a sequence of interactive diagnostics, as a string.
They are sorted by position and separated by blank lines.  RESULT, if
non-nil, is the `elph-rpc-result' they come from, recorded in the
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
          (elph-infoview-lean--insert-diagnostic diagnostic)))
      (when result
        (put-text-property (point-min) (point-max)
                           'elph-infoview-lean-result result))
      (buffer-string))))

(defun elph-infoview-lean--render-diagnostics (result)
  "Render the diagnostics of RESULT on its line, or return nil.
RESULT is from `getInteractiveDiagnostics', called at a position
whose line it is about."
  (let* ((line (plist-get (plist-get (elph-rpc-result-params result)
                                     :position)
                          :line))
         (diagnostics (seq-filter
                       (lambda (diagnostic)
                         (elph-infoview-lean-diagnostic-on-line-p
                          diagnostic line))
                       (elph-rpc-result-value result))))
    (when diagnostics
      (elph-infoview-lean-render-messages diagnostics result))))

;;;; Rendering hover

;; The contents of an LSP Hover are a MarkupContent ({kind, value},
;; markdown or plaintext), a MarkedString (a markdown string, or
;; {language, value}), or an array of MarkedStrings.  Lean sends
;; markdown: the signature in a ```lean code block, then the docstring.
;; Markdown is rendered by a markdown major mode, see
;; `elph-infoview-lean-hover-markdown-mode': `markdown-ts-view-mode'
;; (built into Emacs 31) if its grammars are installed, else
;; `gfm-view-mode' of the markdown-mode package, else the plain
;; fallback `elph-infoview-lean-format-hover-plain'.  The modes fontify
;; ```lean blocks with `elph-mode' if the Lean grammar is installed;
;; the fallback does so with ELPH's font-lock rules.  Only the visible
;; text is kept, so hidden markup such as fences is not copied along.

(defun elph-infoview-lean--hover-empty-p (contents)
  "Return non-nil if CONTENTS, those of an LSP Hover, show nothing."
  (cond ((stringp contents) (string-blank-p contents))
        ((vectorp contents)
         (seq-every-p #'elph-infoview-lean--hover-empty-p contents))
        ((and (consp contents) (keywordp (car contents)))
         (let ((value (plist-get contents :value)))
           (or (not (stringp value)) (string-blank-p value))))
        (t t)))

(defconst elph-infoview-lean--code-block-regexp
  (rx bol "```" (* blank) (group (* (not (any "`\n")))) "\n"
      (group (*? (* nonl) "\n"))
      "```" (* blank) eol)
  "Regexp matching a fenced code block: group 1 is its language, group 2
its code with the final newline.")

(defun elph-infoview-lean--fontify-lean (code)
  "Return CODE, a string of Lean, fontified by ELPH if possible."
  (if (fboundp 'elph-eglot-eldoc-fontify)
      (elph-eglot-eldoc-fontify code)
    code))

(defun elph-infoview-lean--code-blocks (string &optional strip)
  "Return STRING with the code of its ```lean blocks fontified.
The faces of ELPH's font-lock rules are added before those already
there, such as markdown's.  The fences may be invisible, as Eglot's
formatter leaves them.  If STRIP, remove the fences of every code
block, leaving their code."
  (let ((string (copy-sequence string))
        (start 0)
        (parts nil))
    (while (string-match elph-infoview-lean--code-block-regexp string start)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (code-beg (match-beginning 2))
             (code-end (max code-beg (1- (match-end 2))))
             (lang (downcase (string-trim (match-string 1 string)))))
        (when (and (member lang '("lean" "lean4")) (< code-beg code-end))
          (let ((fontified (elph-infoview-lean--fontify-lean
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

(defun elph-infoview-lean--format-markup-plain (markup)
  "Return MARKUP, an LSP MarkupContent or MarkedString, as plain text.
Markdown is shown as it is, but for the fences of code blocks."
  (cond
   ((stringp markup) (elph-infoview-lean--code-blocks markup t))
   ((plist-get markup :language)
    (elph-infoview-lean--code-blocks
     (format "```%s\n%s\n```" (plist-get markup :language)
             (or (plist-get markup :value) ""))
     t))
   ((equal (plist-get markup :kind) "plaintext")
    (or (plist-get markup :value) ""))
   (t (elph-infoview-lean--code-blocks (or (plist-get markup :value) "") t))))

(defun elph-infoview-lean-format-hover-plain (contents)
  "Return CONTENTS, those of an LSP Hover, as plain text.
This is the fallback of `elph-infoview-lean-format-hover' without
Eglot's formatter: the server's text, line breaks included, without
the fences of code blocks, the code of ```lean blocks fontified."
  (mapconcat #'elph-infoview-lean--format-markup-plain
             (if (vectorp contents) contents (list contents))
             "\n"))

(defun elph-infoview-lean--markdown-ts-available-p ()
  "Return non-nil if `markdown-ts-view-mode' and its grammars are available."
  (and (require 'markdown-ts-mode nil t)
       (fboundp 'markdown-ts-view-mode)
       (treesit-available-p)
       (treesit-ready-p 'markdown t)
       (treesit-ready-p 'markdown-inline t)))

(defun elph-infoview-lean--markdown-mode-available-p ()
  "Return non-nil if `gfm-view-mode' of the markdown-mode package is available."
  (and (require 'markdown-mode nil t)
       (fboundp 'gfm-view-mode)))

(defun elph-infoview-lean--hover-markdown-mode ()
  "Return the major mode to render hover markdown with, or nil for none.
See `elph-infoview-lean-hover-markdown-mode'."
  (pcase elph-infoview-lean-hover-markdown-mode
    ('auto (cond ((elph-infoview-lean--markdown-ts-available-p)
                  'markdown-ts-view-mode)
                 ((elph-infoview-lean--markdown-mode-available-p)
                  'gfm-view-mode)))
    ('markdown-ts-view-mode (and (elph-infoview-lean--markdown-ts-available-p)
                                 'markdown-ts-view-mode))
    ('gfm-view-mode (and (elph-infoview-lean--markdown-mode-available-p)
                         'gfm-view-mode))
    ((and (pred functionp) mode) mode)))

(defun elph-infoview-lean--lean-code-mode ()
  "Return the mode for fontifying ```lean blocks in markdown, or nil.
That is `elph-mode', unless the Lean grammar is not installed, in
which case the markdown mode's own choice is left alone."
  (and (fboundp 'elph-mode)
       (treesit-available-p)
       (treesit-ready-p 'lean t)
       'elph-mode))

(defvar markdown-ts-code-block-modes)
(defvar markdown-code-lang-modes)
(defvar markdown-fontify-code-blocks-natively)

(defun elph-infoview-lean--visible-string ()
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

(defun elph-infoview-lean--render-markdown (markdown mode)
  "Return MARKDOWN, a string, rendered by the major mode MODE.
Fenced ```lean blocks are fontified by `elph-mode' if possible.
Return nil if MODE fails."
  (let ((lean-mode (elph-infoview-lean--lean-code-mode)))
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
            (elph-infoview-lean--visible-string)))
      (error nil))))

(defun elph-infoview-lean--format-markup (markup mode)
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
             (elph-infoview-lean--render-markdown markdown mode))
        (elph-infoview-lean--format-markup-plain markup))))

(defun elph-infoview-lean-format-hover (contents)
  "Return CONTENTS, those of an LSP Hover, as a string, or nil if empty.
Markdown is rendered with the mode chosen by
`elph-infoview-lean-hover-markdown-mode', or else as by
`elph-infoview-lean-format-hover-plain', in full, with the server's
line breaks."
  (unless (elph-infoview-lean--hover-empty-p contents)
    (let* ((mode (elph-infoview-lean--hover-markdown-mode))
           (text (string-trim
                  (mapconcat (lambda (markup)
                               (elph-infoview-lean--format-markup markup mode))
                             (if (vectorp contents) contents (list contents))
                             "\n"))))
      (unless (string-empty-p text) text))))

(defun elph-infoview-lean--render-hover (payload)
  "Render PAYLOAD of the Hover section, or return nil.
PAYLOAD is (:hover HOVER :definition DEFINITION): the results of
`textDocument/hover' and `textDocument/definition' at the location.
The definition is shown, after the hover, only along with it."
  (let ((hover (plist-get payload :hover)))
    (when-let* (((and hover (listp hover)))
                (text (elph-infoview-lean-format-hover
                       (plist-get hover :contents))))
      (if-let* ((location (elph-infoview-lean--first-location
                           (plist-get payload :definition))))
          (concat text "\n\n" (elph-infoview-lean--location-line location))
        text))))

(defun elph-infoview-lean--hover-key (payload)
  "Return what identifies the rendering of PAYLOAD of the Hover section."
  (list (plist-get (plist-get payload :hover) :contents)
        (elph-infoview-lean--first-location (plist-get payload :definition))))

;;;; Locations

;; Where a name is defined comes from LSP's `textDocument/definition'
;; for the Hover section and from Lean's `Lean.Widget.getGoToLocation'
;; for the subexpressions of goals and messages; both answer with LSP
;; Locations or LocationLinks.  A location is kept as (FILE POSITION),
;; POSITION being an LSP Position, whose character counts UTF-16 code
;; units.

(defun elph-infoview-lean--location (location)
  "Return (FILE POSITION) for LOCATION, an LSP Location or LocationLink.
Return nil if it is not in a file."
  (when (and location (listp location))
    (let ((uri (or (plist-get location :targetUri)
                   (plist-get location :uri)))
          (range (or (plist-get location :targetSelectionRange)
                     (plist-get location :targetRange)
                     (plist-get location :range))))
      (when-let* ((file (elph-rpc-uri-to-file uri)))
        (list file (or (plist-get range :start) '(:line 0 :character 0)))))))

(defun elph-infoview-lean--first-location (locations)
  "Return the first location of LOCATIONS as (FILE POSITION), or nil.
LOCATIONS is a Location, or a sequence of Locations or LocationLinks,
as LSP's `textDocument/definition' answers."
  (cond ((vectorp locations)
         (seq-some #'elph-infoview-lean--location locations))
        ((and (consp locations) (keywordp (car locations)))
         (elph-infoview-lean--location locations))))

(defun elph-infoview-lean--describe-location (location)
  "Return LOCATION, (FILE POSITION), as FILE:LINE, LINE counting from 1."
  (format "%s:%d" (abbreviate-file-name (car location))
          (1+ (or (plist-get (cadr location) :line) 0))))

(defvar-keymap elph-infoview-lean-location-map
  :doc "Keymap on the locations shown in an info view."
  "RET" #'elph-infoview-lean-visit-location
  "<mouse-1>" #'elph-infoview-lean-visit-location
  "<mouse-2>" #'elph-infoview-lean-visit-location)

(defun elph-infoview-lean--location-line (location)
  "Return the line of the Hover section that shows LOCATION."
  (concat (propertize "Defined at " 'face 'shadow)
          (propertize (elph-infoview-lean--describe-location location)
                      'face 'link
                      'elph-infoview-lean-location location
                      'keymap elph-infoview-lean-location-map
                      'mouse-face 'highlight
                      'help-echo "mouse-1, RET: visit the definition")))

(defun elph-infoview-lean--goto-position (position)
  "Move point to POSITION, an LSP Position, in the current buffer.
Its character counts UTF-16 code units, as LSP's do by default."
  (goto-char (point-min))
  (forward-line (or (plist-get position :line) 0))
  (let ((units (or (plist-get position :character) 0)))
    (while (and (> units 0) (not (eolp)))
      (setq units (- units (if (> (char-after) #xFFFF) 2 1)))
      (forward-char 1))))

(defun elph-infoview-lean--main-window (view)
  "Return a window to visit a location in, from wherever this is called.
Side windows, such as the info view's, are not used: the selected
window is preferred, then that of the source buffer of VIEW (an info
view or nil), then any other."
  (let* ((source (and view (elph-infoview--location-buffer view)))
         (usable (lambda (window)
                   (and (window-live-p window)
                        (not (window-parameter window 'window-side))
                        (not (window-minibuffer-p window))
                        window))))
    (or (funcall usable (selected-window))
        (and source (funcall usable (get-buffer-window source)))
        (seq-find usable (window-list nil 'nomini))
        (selected-window))))

(defun elph-infoview-lean-visit (location &optional view)
  "Visit LOCATION, (FILE POSITION), outside the info view's windows.
The location that VIEW, the current buffer's info view by default,
shows (or point, outside a view) is pushed on the xref marker stack,
so that \\[xref-go-back] returns there."
  (let* ((view (or view elph-infoview--view))
         (marker (and view (elph-infoview--view-marker view)))
         (origin (if (and marker (marker-buffer marker))
                     (copy-marker marker)
                   (point-marker)))
         (buffer (find-file-noselect (car location))))
    (xref-push-marker-stack origin)
    (select-window (elph-infoview-lean--main-window view))
    (pop-to-buffer-same-window buffer)
    (elph-infoview-lean--goto-position (cadr location))))

(defun elph-infoview-lean-visit-location (&optional event)
  "Visit the location at point, or clicked on with a mouse EVENT."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (posn-set-point (event-end event)))
  (elph-infoview-lean-visit
   (or (get-text-property (point) 'elph-infoview-lean-location)
       (user-error "No location here"))))

;;;; Expanding and collapsing traces

(defvar elph-infoview-lean--lazy-children
  (make-hash-table :test #'eq :weakness 'key)
  "The fetched children of traces, by trace (a JSON plist).
A value is `pending' while they are fetched, then the
`elph-rpc-result' of `lazyTraceChildrenToInteractive', owned by the
result that holds the reference to the children.")

(defun elph-infoview-lean--trace-heading (&optional pos)
  "Return (TRACE BEG . END) for the heading of a trace at POS, or nil.
POS defaults to point; if there is no heading there, the first one
that starts on its line counts."
  (let* ((pos (or pos (point)))
         (pos (if (get-text-property pos 'elph-infoview-lean-trace) pos
                (save-excursion
                  (goto-char pos)
                  (text-property-not-all (line-beginning-position)
                                         (line-end-position)
                                         'elph-infoview-lean-trace nil)))))
    (when-let* ((pos pos)
                (trace (get-text-property pos 'elph-infoview-lean-trace)))
      (cons trace
            (cons (if (and (> pos (point-min))
                           (eq trace (get-text-property
                                      (1- pos) 'elph-infoview-lean-trace)))
                      (previous-single-property-change
                       pos 'elph-infoview-lean-trace nil (point-min))
                    pos)
                  (next-single-property-change
                   pos 'elph-infoview-lean-trace nil (point-max)))))))

(defun elph-infoview-lean--trace-children-end (trace pos)
  "Return the end of the children of TRACE that start at POS, or nil.
Nil means that TRACE is collapsed."
  (let ((prop 'elph-infoview-lean-trace-children)
        (end pos))
    (while (and (< end (point-max))
                (memq trace (get-text-property end prop)))
      (setq end (next-single-property-change end prop nil (point-max))))
    (and (> end pos) end)))

(defun elph-infoview-lean--set-indicator (beg end expanded)
  "Show the trace whose heading is BEG..END as EXPANDED or not."
  (when-let* ((pos (text-property-any beg end
                                      'elph-infoview-lean-trace-indicator t)))
    (let* ((next (next-single-property-change
                  pos 'elph-infoview-lean-trace-indicator nil end))
           (props (text-properties-at pos))
           (indicator (elph-infoview-lean--indicator expanded)))
      ;; Keep the properties of the heading, but not those of the view.
      (cl-loop for (prop value) on props by #'cddr
               unless (memq prop '(face elph-infoview-section))
               do (put-text-property 0 (length indicator) prop value
                                     indicator))
      (elph-infoview-replace-body-text pos next indicator))))

(defun elph-infoview-lean--children-text (trace children result outer)
  "Return CHILDREN of TRACE rendered for insertion after its heading.
RESULT is the `elph-rpc-result' holding their references.  OUTER is
the list of traces the heading of TRACE is a child of."
  (with-temp-buffer
    (elph-infoview-lean--insert-trace-children trace children)
    (dolist (outer outer)
      (elph-infoview-lean--add-to-list-property
       (point-min) (point-max) 'elph-infoview-lean-trace-children outer))
    (when result
      (put-text-property (point-min) (point-max)
                         'elph-infoview-lean-result result))
    (buffer-string)))

(defun elph-infoview-lean--trace-note (trace note face outer &optional loading)
  "Return NOTE as the provisional children of TRACE, in FACE.
OUTER is as for `elph-infoview-lean--children-text'.  If LOADING, mark
it as the placeholder of children being fetched."
  (let ((text (concat "\n"
                      (make-string (+ 2 (or (plist-get trace :indent) 0)) ?\s)
                      (propertize note 'face face))))
    (put-text-property 0 (length text) 'elph-infoview-lean-trace-children
                       (cons trace outer) text)
    (when loading
      (put-text-property 0 (length text) 'elph-infoview-lean-trace-loading
                         trace text))
    text))

(defun elph-infoview-lean--outer-traces (trace pos)
  "Return the traces that the heading of TRACE at POS is a child of."
  (remq trace (get-text-property pos 'elph-infoview-lean-trace-children)))

(defun elph-infoview-lean--fill-placeholders (trace function)
  "Replace the loading placeholders of TRACE in every view.
FUNCTION is called with the list of outer traces of a placeholder and
returns its replacement."
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (eq (buffer-local-value 'major-mode buffer)
                   'elph-infoview-view-mode))
      (with-current-buffer buffer
        (let ((pos (point-min)))
          (while (setq pos (text-property-any
                            pos (point-max)
                            'elph-infoview-lean-trace-loading trace))
            (let ((end (next-single-property-change
                        pos 'elph-infoview-lean-trace-loading nil (point-max)))
                  (outer (cdr (memq trace (get-text-property
                                           pos
                                           'elph-infoview-lean-trace-children)))))
              (unless (elph-infoview-replace-body-text
                       pos end (funcall function outer))
                (setq pos end)))))))))

(defun elph-infoview-lean--fetch-children (trace parent)
  "Fetch the lazy children of TRACE, whose reference PARENT holds.
PARENT is a `elph-rpc-result'.  The children's result is owned by
PARENT, so its references are released along with PARENT's.  The
loading placeholders of TRACE are then replaced in every view."
  (puthash trace 'pending elph-infoview-lean--lazy-children)
  (elph-rpc-call-at
   parent "Lean.Widget.lazyTraceChildrenToInteractive"
   (plist-get (plist-get trace :children) :lazy)
   (lambda (status payload)
     (if (and (eq status 'ok) (elph-rpc-adopt parent payload))
         (progn
           (puthash trace payload elph-infoview-lean--lazy-children)
           (elph-infoview-lean--fill-placeholders
            trace
            (lambda (outer)
              (elph-infoview-lean--children-text
               trace (elph-rpc-result-value payload) payload outer))))
       ;; Failed, or PARENT was disposed of: the trace's section shows
       ;; another payload, and no view should still show the trace.
       (remhash trace elph-infoview-lean--lazy-children)
       (let ((note (if (eq status 'ok) "the trace is gone; refresh (g)"
                     (elph-infoview--error-note status payload))))
         (elph-infoview-lean--fill-placeholders
          trace
          (lambda (outer)
            (elph-infoview-lean--trace-note trace note 'error outer))))))))

(defun elph-infoview-lean-toggle-trace (&optional event)
  "Expand or collapse the trace whose heading is at point or on its line.
With a mouse EVENT, the trace clicked on.  Expanding a trace whose
children the server did not send fetches them; they are shown once
they arrive.  The rest of the view stays as it is."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (posn-set-point (event-end event)))
  (pcase-let* ((`(,trace ,beg . ,end)
                (or (elph-infoview-lean--trace-heading)
                    (user-error "No trace here")))
               (children-end (elph-infoview-lean--trace-children-end
                              trace end))
               (outer (elph-infoview-lean--outer-traces trace beg)))
    (cond
     ((elph-infoview-lean--trace-leaf-p trace)
      (message "This trace has no children"))
     (children-end
      (elph-infoview-replace-body-text end children-end "")
      (elph-infoview-lean--set-indicator beg end nil))
     (t
      (let* ((parent (get-text-property beg 'elph-infoview-lean-result))
             (fetched (gethash trace elph-infoview-lean--lazy-children))
             (text
              (cond
               ((not (elph-infoview-lean--trace-lazy-p trace))
                (elph-infoview-lean--children-text
                 trace (plist-get (plist-get trace :children) :strict)
                 parent outer))
               ((and (elph-rpc-result-p fetched)
                     (elph-rpc-result-live-p fetched))
                (elph-infoview-lean--children-text
                 trace (elph-rpc-result-value fetched) fetched outer))
               ((not (and parent (elph-rpc-result-live-p parent)))
                (elph-infoview-lean--trace-note
                 trace "the RPC session is closed; refresh (g)" 'error
                 outer))
               (t
                (unless (eq fetched 'pending)
                  (setq fetched nil))
                (elph-infoview-lean--trace-note
                 trace "loading…" 'elph-infoview-note outer t)))))
        (elph-infoview-replace-body-text end end text)
        (elph-infoview-lean--set-indicator beg end t)
        ;; Fetch only once the placeholder is in place.
        (when (and (elph-infoview-lean--trace-lazy-p trace)
                   (null fetched)
                   parent (elph-rpc-result-live-p parent))
          (elph-infoview-lean--fetch-children trace parent)))))))

(defun elph-infoview-lean-subexpr-at (&optional pos)
  "Return the innermost tagged subexpression at POS, or nil.
The value is a `SubexprInfo' as a JSON plist; the property
`elph-infoview-lean-result' at POS is the RPC result holding its
references.  POS defaults to point."
  (car (get-text-property (or pos (point)) 'elph-infoview-lean-subexprs)))

(defun elph-infoview-lean-subexpr-bounds (info &optional pos)
  "Return (BEG . END) of the subexpression INFO around POS, or nil.
INFO is as returned by `elph-infoview-lean-subexpr-at'."
  (let ((pos (or pos (point)))
        (prop 'elph-infoview-lean-subexprs))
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

;;;; Information about a subexpression

;; Every subexpression that the server tagged in a goal, an expected
;; type or a message carries an RPC reference to its elaboration info.
;; Two of Lean's procedures take it, as VS Code's info view uses them
;; when hovering over a subterm and on "Go to Definition":
;;
;; - `Lean.Widget.InteractiveDiagnostics.infoToInteractive' answers
;;   with an `InfoPopup': the subterm with its implicit arguments, its
;;   type and the docstring of its head constant, each optional;
;; - `Lean.Widget.getGoToLocation' answers with LSP LocationLinks to
;;   the definition, declaration or type of the subterm.

(defun elph-infoview-lean--subexpr-context (&optional pos)
  "Return (INFO . RESULT) for the subexpression at POS, or signal an error.
INFO is its `SubexprInfo', RESULT the live `elph-rpc-result' holding
its reference.  POS defaults to point."
  (let* ((pos (or pos (point)))
         (info (or (elph-infoview-lean-subexpr-at pos)
                   (user-error "No expression here")))
         (result (get-text-property pos 'elph-infoview-lean-result)))
    (unless (and result (elph-rpc-result-live-p result))
      (user-error "The RPC session is closed; refresh the view (g)"))
    (cons info result)))

(defun elph-infoview-lean--present-p (value)
  "Return non-nil if VALUE, an optional JSON value, is present."
  (and value (not (eq value :null)) (not (eq value :json-false))))

(defun elph-infoview-lean-format-info-popup (popup)
  "Return POPUP, a Lean `InfoPopup' as JSON, as a string, or nil.
The text is `EXPR : TYPE' (the type alone without the expression),
then the docstring, rendered as the Hover section's markdown."
  (let* ((expr (plist-get popup :exprExplicit))
         (type (plist-get popup :type))
         (doc (plist-get popup :doc))
         (code (with-temp-buffer
                 (when (elph-infoview-lean--present-p expr)
                   (elph-infoview-lean--insert-code expr))
                 (when (elph-infoview-lean--present-p type)
                   (unless (bobp) (insert " : "))
                   (elph-infoview-lean--insert-code type))
                 ;; The references are not kept along with the text.
                 (remove-list-of-text-properties
                  (point-min) (point-max)
                  '(elph-infoview-lean-subexprs help-echo))
                 (buffer-string)))
         (doc (and (stringp doc)
                   (elph-infoview-lean-format-hover
                    (list :kind "markdown" :value doc))))
         (text (string-join (delq nil (list (and (not (string-empty-p code))
                                                 code)
                                            doc))
                            "\n\n")))
    (unless (string-empty-p text) text)))

(defvar elph-infoview-lean--subexpr-cancel nil
  "Canceller of the pending request about a subexpression, or nil.")

(defun elph-infoview-lean--subexpr-call (method params-fn done)
  "Call METHOD about the subexpression at point; DONE gets its value.
PARAMS-FN is a function of the subexpression's `SubexprInfo' that
returns the parameters.  A pending call of an earlier command is
cancelled.  DONE is called with the JSON value of the result, whose
references are released afterwards.  Failures are reported."
  (pcase-let ((`(,info . ,result) (elph-infoview-lean--subexpr-context)))
    (when elph-infoview-lean--subexpr-cancel
      (funcall elph-infoview-lean--subexpr-cancel))
    (setq elph-infoview-lean--subexpr-cancel
          (elph-rpc-call-at
           result method (funcall params-fn info)
           (lambda (status payload)
             (setq elph-infoview-lean--subexpr-cancel nil)
             (if (not (eq status 'ok))
                 (message "%s" (elph-infoview--error-note status payload))
               (unwind-protect
                   (funcall done (elph-rpc-result-value payload))
                 (elph-rpc-dispose payload))))))))

(defun elph-infoview-lean-describe-subexpr ()
  "Describe the subexpression at point in an info view.
Show it with its implicit arguments, its type and the docstring of
its head constant: in the echo area if that fits, else in the buffer
`*elph-subexpr*'.  The subexpression is the innermost one that Lean
tagged, which `elph-infoview-lean-highlight-subexpr' highlights."
  (interactive)
  (elph-infoview-lean--subexpr-call
   "Lean.Widget.InteractiveDiagnostics.infoToInteractive"
   (lambda (info) (plist-get info :info))
   (lambda (popup)
     (if-let* ((text (elph-infoview-lean-format-info-popup popup)))
         (display-message-or-buffer text "*elph-subexpr*")
       (message "No information about this expression")))))

(defun elph-infoview-lean-goto-subexpr (&optional kind)
  "Visit the definition of the subexpression at point in an info view.
KIND is \"definition\" (the default), \"declaration\" or \"type\"; with
a prefix argument, interactively, the definition of its type.  The
location the view shows is pushed on the xref marker stack, so that
\\[xref-go-back] returns there."
  (interactive (list (if current-prefix-arg "type" "definition")))
  (let ((kind (or kind "definition")))
    (elph-infoview-lean--subexpr-call
     "Lean.Widget.getGoToLocation"
     (lambda (info) (list :kind kind :info (plist-get info :info)))
     (let ((view elph-infoview--view))
       (lambda (locations)
         (if-let* ((location (elph-infoview-lean--first-location locations)))
             (elph-infoview-lean-visit location view)
           (message "No %s found" (if (equal kind "type") "type definition"
                                    kind))))))))

(keymap-set elph-infoview-view-mode-map "i"
            #'elph-infoview-lean-describe-subexpr)
(keymap-set elph-infoview-view-mode-map "M-."
            #'elph-infoview-lean-goto-subexpr)

;;;; Highlighting the subexpression at point

(defvar-local elph-infoview-lean--highlight nil
  "Overlay of the highlighted subexpression in an info view, or nil.")

(defun elph-infoview-lean--highlight-at-point ()
  "Highlight the innermost subexpression at point in an info view."
  (elph-infoview-lean--highlight-at (point)))

(defun elph-infoview-lean--highlight-at (pos)
  "Highlight the innermost subexpression at POS in an info view."
  (let ((bounds (and elph-infoview-lean-highlight-subexpr
                     (when-let* ((info (elph-infoview-lean-subexpr-at pos)))
                       (elph-infoview-lean-subexpr-bounds info pos)))))
    (cond
     ((null bounds)
      (when elph-infoview-lean--highlight
        (delete-overlay elph-infoview-lean--highlight)))
     (elph-infoview-lean--highlight
      (move-overlay elph-infoview-lean--highlight (car bounds) (cdr bounds)))
     (t
      (setq elph-infoview-lean--highlight
            (make-overlay (car bounds) (cdr bounds) nil t nil))
      (overlay-put elph-infoview-lean--highlight
                   'face 'elph-infoview-lean-subexpr-highlight)))))

(defun elph-infoview-lean--view-setup ()
  "Set up the highlighting and selection of subexpressions in a view."
  (add-hook 'post-command-hook #'elph-infoview-lean--highlight-at-point nil t)
  (add-hook 'post-command-hook #'elph-infoview-lean--select-at-point nil t))

;;;; The hovered term

;; The section `lean-subexpr' describes the subexpression *selected*
;; in its view, as `elph-infoview-lean-describe-subexpr' does: the one
;; at point after each command in the view, and the one the mouse
;; hovers over in the sections above it, such as the tactic state (see
;; `elph-infoview-lean-select-subexpr-by').  Hovering is noticed
;; through the `help-echo' of tagged text, a function that Emacs calls
;; as the mouse moves and that shows no help.  The
;; selection is kept when point or the mouse leaves the expressions,
;; so that the section can be read, and dropped when the view moves
;; to a new location; once the rendering it comes from is replaced,
;; its references are released and the section disappears at its
;; next query.

(defcustom elph-infoview-lean-select-subexpr-by '(point mouse)
  "What selects the term that the Hovered term section describes.
A list of `point', for the subexpression at point after each command
in an info view, and `mouse', for the subexpression the mouse hovers
over in the sections above the Hovered term section, that is, the
tactic state.  The section is shown where the info view's sources include
`lean-subexpr', see `elph-infoview-sources-alist'."
  :type '(set (const :tag "Point" point) (const :tag "Mouse" mouse))
  :group 'elph-infoview-lean)

(defvar-local elph-infoview-lean--selected nil
  "In a view, the selected subexpression: (INFO . RESULT), or nil.
INFO is its `SubexprInfo', RESULT the `elph-rpc-result' holding it.")

(defun elph-infoview-lean-select-subexpr (pos)
  "Select the subexpression at POS of the current view, if any.
The Hovered term section is then queried about it; selecting the
selected subexpression again does nothing."
  (when-let* ((view elph-infoview--view)
              (info (elph-infoview-lean-subexpr-at pos))
              (result (get-text-property pos 'elph-infoview-lean-result))
              ((not (eq info (car elph-infoview-lean--selected)))))
    (setq elph-infoview-lean--selected (cons info result))
    (elph-infoview-refresh-view-source view 'lean-subexpr)))

(defun elph-infoview-lean--select-at-point ()
  "Select the subexpression at point, per `elph-infoview-lean-select-subexpr-by'."
  (when (memq 'point elph-infoview-lean-select-subexpr-by)
    (elph-infoview-lean-select-subexpr (point))))

(defun elph-infoview-lean--subexpr-help-echo (window _object pos)
  "Select the subexpression the mouse hovers over in WINDOW, at POS.
This is the `help-echo' of tagged text, which Emacs calls as the mouse
moves; it shows no help.  The selection, and the highlighting of the
subexpression, are done from a timer, not from redisplay."
  (when-let* (((memq 'mouse elph-infoview-lean-select-subexpr-by))
              ((window-live-p window))
              ((integer-or-marker-p pos))
              (buffer (window-buffer window))
              ((with-current-buffer buffer
                 (and elph-infoview--view
                      (<= (point-min) pos) (< pos (point-max))
                      (elph-infoview-lean--above-subexpr-section-p pos)
                      (not (eq (elph-infoview-lean-subexpr-at pos)
                               (car elph-infoview-lean--selected)))))))
    (run-with-timer 0 nil
                    (lambda ()
                      (when (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (when (< pos (point-max))
                            (elph-infoview-lean--highlight-at pos)
                            (elph-infoview-lean-select-subexpr pos)))))))
  nil)

(defun elph-infoview-lean--above-subexpr-section-p (pos)
  "Return non-nil if POS is in a section placed above the Hovered term one.
Only those are selected by the mouse: the text of a section below moves
whenever the Hovered term section appears or changes size, and would
slide another term under the mouse, selecting it in turn."
  (when-let* ((name (get-text-property pos 'elph-infoview-section))
              (source (gethash name elph-infoview--sources)))
    (< (elph-infoview-source-order source)
       (elph-infoview-source-order (elph-infoview--source 'lean-subexpr)))))

(defun elph-infoview-lean--relocated (view)
  "Drop the selection of VIEW, which moved; meant for a hook."
  (with-current-buffer (elph-infoview--view-buffer view)
    (setq elph-infoview-lean--selected nil)))

(add-hook 'elph-infoview-relocate-functions #'elph-infoview-lean--relocated)

(defun elph-infoview-lean--request-subexpr (done)
  "Ask about the subexpression selected in the view being queried.
Call DONE with the `elph-rpc-result' of `infoToInteractive', or at
once with nil if nothing is selected or its references are gone."
  (let* ((view elph-infoview-request-view)
         (selected (and (elph-infoview--live-p view)
                        (buffer-local-value 'elph-infoview-lean--selected
                                            (elph-infoview--view-buffer
                                             view)))))
    (if (not (and selected (elph-rpc-result-live-p (cdr selected))))
        (progn (funcall done 'ok nil) nil)
      (elph-rpc-call-at (cdr selected)
                        "Lean.Widget.InteractiveDiagnostics.infoToInteractive"
                        (plist-get (car selected) :info) done))))

(defun elph-infoview-lean--render-subexpr (result)
  "Render RESULT, from `infoToInteractive', or return nil."
  (when result
    (elph-infoview-lean-format-info-popup (elph-rpc-result-value result))))

(add-hook 'elph-infoview-view-mode-hook #'elph-infoview-lean--view-setup)

;;;; Sources

(defun elph-infoview-lean-request (method)
  "Return a source `:request' function that calls Lean's RPC METHOD.
METHOD takes the TextDocumentPositionParams of point as parameters."
  (lambda (done)
    (elph-rpc-call method #'identity done)))

(defun elph-infoview-lean--key (result)
  "Return what identifies the rendering of RESULT, but its references."
  (cons (elph-rpc-result-session-id result)
        (elph-rpc-strip-refs (elph-rpc-result-value result))))

(defun elph-infoview-lean--define-sources ()
  "Register the Lean sources with `elph-infoview'."
  (elph-infoview-define-source
   'lean-goal
   :title "Tactic state"
   :order 10
   :delay 0.1
   :request (elph-infoview-lean-request "Lean.Widget.getInteractiveGoals")
   :render #'elph-infoview-lean--render-goals
   :key #'elph-infoview-lean--key
   :release #'elph-rpc-dispose
   :retain #'elph-rpc-retain
   ;; A response without goals means the proof is complete here; no
   ;; response means this is not inside a tactic block.
   :describe-empty (lambda (result)
                     (if (elph-rpc-result-value result) "no goals"
                       "none here"))
   :empty-policy 'keep-dimmed)
  (elph-infoview-define-source
   'lean-subexpr
   :title "Hovered term"
   :order 15
   :delay 0.1
   :request #'elph-infoview-lean--request-subexpr
   :render #'elph-infoview-lean--render-subexpr
   :key (lambda (result) (and result (elph-infoview-lean--key result)))
   :release (lambda (result) (when result (elph-rpc-dispose result)))
   :retain (lambda (result) (when result (elph-rpc-retain result)))
   :empty-policy 'hide)
  (elph-infoview-define-source
   'lean-term-goal
   :title "Expected type"
   :order 20
   :delay 0.1
   :request (elph-infoview-lean-request "Lean.Widget.getInteractiveTermGoal")
   :render #'elph-infoview-lean--render-term-goal
   :key #'elph-infoview-lean--key
   :release #'elph-rpc-dispose
   :retain #'elph-rpc-retain
   :empty-policy 'hide
   :suppress-when (and (eq elph-infoview-lean-term-goal
                           'when-no-tactic-state)
                       '(lean-goal)))
  (elph-infoview-define-source
   'lean-messages
   :title "Messages"
   :order 30
   :delay 0.1
   :request #'elph-infoview-lean--request-diagnostics
   :render #'elph-infoview-lean--render-diagnostics
   :key #'elph-infoview-lean--key
   :release #'elph-rpc-dispose
   :retain #'elph-rpc-retain
   :empty-policy 'hide)
  (elph-infoview-define-source
   'lean-hover
   :title "Hover"
   :order 40
   :delay 0.2
   :request #'elph-infoview-lean--request-hover
   :render #'elph-infoview-lean--render-hover
   ;; The same documentation, say at another occurrence of a name, is
   ;; not rendered again.
   :key #'elph-infoview-lean--hover-key
   :empty-policy 'hide))

(defun elph-infoview-lean--request-hover (done)
  "Request the hover information at point, then call DONE.
With `elph-infoview-lean-hover-definition', the definition at point is
requested along with it.  DONE gets (:hover HOVER :definition
DEFINITION) once both have answered; a failure of the definition
request only leaves DEFINITION nil.  Without `elph-infoview-lean-hover',
or if the server does not offer hover (or Eglot ignores it, see
`eglot-ignored-server-capabilities'), answer at once with nothing,
which hides the section."
  (if (not (and elph-infoview-lean-hover
                (elph-rpc-lsp-supports-p "textDocument/hover")))
      (progn (funcall done 'ok nil) nil)
    (let ((hover 'pending)
          (definition
           (if (and elph-infoview-lean-hover-definition
                    (elph-rpc-lsp-supports-p "textDocument/definition"))
               'pending
             nil))
          (finished nil)
          (cancel-hover nil)
          (cancel-definition nil))
      (cl-labels ((finish (status payload)
                    (unless finished
                      (setq finished t)
                      (funcall done status payload)))
                  (cancel ()
                    (setq finished t)
                    (dolist (cancel (list cancel-hover cancel-definition))
                      (when cancel (ignore-errors (funcall cancel)))))
                  (check ()
                    (unless (or (eq hover 'pending) (eq definition 'pending))
                      (finish 'ok (list :hover hover
                                        :definition definition)))))
        (setq cancel-hover
              (elph-rpc-lsp-request
               "textDocument/hover" #'identity
               (lambda (status payload)
                 (if (eq status 'ok)
                     (progn (setq hover payload) (check))
                   (when cancel-definition
                     (ignore-errors (funcall cancel-definition)))
                   (finish status payload)))))
        (when (and (eq definition 'pending) (not finished))
          (setq cancel-definition
                (elph-rpc-lsp-request
                 "textDocument/definition" #'identity
                 (lambda (status payload)
                   (setq definition (and (eq status 'ok) payload))
                   (check)))))
        #'cancel))))

(defun elph-infoview-lean--line-range (position-params)
  "Return the parameters of `getInteractiveDiagnostics' for a line.
The line is that of POSITION-PARAMS, LSP TextDocumentPositionParams."
  (let ((line (plist-get (plist-get position-params :position) :line)))
    (list :lineRange (list :start line :end (1+ line)))))

(defun elph-infoview-lean--request-diagnostics (done)
  "Request the interactive diagnostics on the line of point, then call DONE.
The server answers with the diagnostics it has, without waiting for
the line to be elaborated; see `elph-infoview-lean--diagnostics-changed'
for how the section keeps up."
  (elph-rpc-call "Lean.Widget.getInteractiveDiagnostics"
                 #'elph-infoview-lean--line-range done))

(defun elph-infoview-lean--diagnostics-changed (buffer)
  "Refresh the Messages sections of the views located in BUFFER.
Called through `elph-rpc-diagnostics-functions' when the server has
published diagnostics for BUFFER or finished processing it."
  (elph-infoview-refresh-source buffer 'lean-messages))

(add-hook 'elph-rpc-diagnostics-functions
          #'elph-infoview-lean--diagnostics-changed)

(defun elph-infoview-lean--restarted (buffer)
  "Query the views located in BUFFER anew, whose file was restarted.
Meant for `elph-restart-file-functions', after the RPC sessions of
BUFFER have been dropped: the new requests open new sessions with the
server's new worker for the file."
  (with-current-buffer buffer
    (elph-infoview-refresh-buffer)))

(add-hook 'elph-restart-file-functions #'elph-infoview-lean--restarted)

(elph-infoview-lean--define-sources)

;;;; ElDoc and language servers

;;;###autoload
(defun elph-infoview-lean-when-managed ()
  "Turn `elph-infoview-mode' on while Eglot manages the buffer.
Meant for `eglot-managed-mode-hook', which runs both when management
starts and when it stops; see `elph-prepare-infoview'."
  (let ((managed (and (fboundp 'eglot-managed-p) (eglot-managed-p))))
    (unless (eq (and managed t) (and elph-infoview-mode t))
      (elph-infoview-mode (if managed 1 -1)))))

;;;;; Hover: in the info view or in the echo area

;; Eglot puts its hover function in the buffer-local
;; `eldoc-documentation-functions' whenever it starts managing a
;; buffer.  While `elph-infoview-mode' is on, ELPH replaces it there,
;; at the same place, by a wrapper that calls it only while the info
;; view does not show hover for point (`elph-infoview-lean-hover-shown-p').
;; The decision is made at each ElDoc run, and again when the answer
;; arrives, so showing or hiding the view needs no change to the hook;
;; only the echo area and ElDoc's memory of its last request are
;; brought up to date then (`elph-infoview-lean--visibility-changed').
;; The replacement is redone each time Eglot (re)starts managing
;; the buffer, after it has added its function again, and undone when
;; `elph-infoview-mode' is turned off.  Other buffers are not affected.

(defun elph-infoview-lean-hover-shown-p ()
  "Return non-nil if the info view shows the hover at point here.
That is, if `elph-infoview-lean-hover' is on, `elph-infoview-mode' is
on in the current buffer, whose info-view sources include `lean-hover',
and the following view is visible (see
`elph-infoview-following-visible-p') and located in this buffer.
Pinned views show other locations, and do not count."
  (and elph-infoview-lean-hover
       (bound-and-true-p elph-infoview-mode)
       (memq 'lean-hover (elph-infoview--buffer-sources))
       (elph-infoview-following-visible-p (current-buffer))
       t))

(defun elph-infoview-lean--hover-eldoc (function callback args)
  "Call FUNCTION, an ElDoc hover function, with CALLBACK and ARGS.
Unless the info view shows hover, in which case return nil: no
documentation.  If the view comes to show it before FUNCTION answers,
the answer is dropped."
  (unless (elph-infoview-lean-hover-shown-p)
    (let ((buffer (current-buffer)))
      (apply function
             (lambda (doc &rest plist)
               (if (and (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (elph-infoview-lean-hover-shown-p)))
                   (funcall callback nil)
                 (apply callback doc plist)))
             args))))

(defun elph-infoview-lean--eglot-managed-p ()
  "Return non-nil if Eglot manages the current buffer."
  (and (fboundp 'eglot-managed-p) (eglot-managed-p)))

(defun elph-infoview-lean-eglot-hover-eldoc (callback &rest args)
  "`eglot-hover-eldoc-function', unless the info view shows hover.
CALLBACK and ARGS are passed on.  See `elph-infoview-lean-hover-shown-p'."
  (when (elph-infoview-lean--eglot-managed-p)
    (elph-infoview-lean--hover-eldoc #'eglot-hover-eldoc-function
                                     callback args)))

(defun elph-infoview-lean--replace-eldoc-function (old new depth)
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

(defun elph-infoview-lean--sync-hover-eldoc ()
  "Wrap Eglot's ElDoc hover function per `elph-infoview-mode'.
While the mode is on, `eglot-hover-eldoc-function' in the local
`eldoc-documentation-functions' is replaced by ELPH's wrapper; while
it is off, Eglot's function is put back.  Once Eglot no longer manages
the buffer, the wrapper is removed, as Eglot removed its own function.
90 is the depth with which Eglot adds its function."
  (let ((original #'eglot-hover-eldoc-function)
        (wrapper #'elph-infoview-lean-eglot-hover-eldoc))
    (cond ((not (elph-infoview-lean--eglot-managed-p))
           (remove-hook 'eldoc-documentation-functions wrapper t))
          ((bound-and-true-p elph-infoview-mode)
           (elph-infoview-lean--replace-eldoc-function original wrapper 90))
          (t
           (elph-infoview-lean--replace-eldoc-function wrapper original
                                                       90)))))

(defvar eldoc--last-request-state)

(defun elph-infoview-lean--eldoc-forget-request ()
  "Make ElDoc's next run ask for documentation even if point stayed.
ElDoc does not ask again for the same buffer, text and point; this
uses its internal `eldoc--last-request-state', the only way to make
it."
  (when (boundp 'eldoc--last-request-state)
    (setq eldoc--last-request-state nil)))

(defun elph-infoview-lean--visibility-changed (visible)
  "Bring ElDoc up to date with the following view being VISIBLE or not.
Meant for `elph-infoview-following-visibility-functions'.  The next
ElDoc run asks for documentation again, with or without hover; the
commands that display or hide the view are ElDoc commands, so that
it runs right after them.  When the view appears in front of the
buffer it is located in, ElDoc's last message, which may hold hover,
is cleared from the echo area, and not shown again by ElDoc's
`eldoc-pre-command-refresh-echo-area'."
  (when elph-infoview-lean-hover
    (elph-infoview-lean--eldoc-forget-request)
    (when-let* ((visible)
                (message eldoc-last-message)
                ((with-current-buffer (window-buffer (selected-window))
                   (elph-infoview-lean-hover-shown-p))))
      (setq eldoc-last-message nil)
      (when (equal (current-message) message)
        (funcall eldoc-message-function nil)))))

(add-hook 'elph-infoview-following-visibility-functions
          #'elph-infoview-lean--visibility-changed)

(eldoc-add-command 'elph-infoview-display 'elph-infoview-toggle)

(defun elph-infoview-lean--toggle-eldoc ()
  "Disable ELPH's ElDoc goal functions while `elph-infoview-mode' is on.
Restore them when it is turned off.  Wrap or unwrap Eglot's hover
function; see `elph-infoview-lean--sync-hover-eldoc'."
  (if elph-infoview-mode
      (dolist (f '(elph-eglot-eldoc-goal elph-eglot-eldoc-term-goal))
        (remove-hook 'eldoc-documentation-functions f t))
    (when (elph-infoview-lean--eglot-managed-p)
      (elph-eglot-configure-when-managed)))
  (elph-infoview-lean--sync-hover-eldoc))

(defun elph-infoview-lean--managed ()
  "Set up this buffer when Eglot starts or stops managing it.
Wrap Eglot's ElDoc hover function, which it adds afresh, and
refresh the views."
  (elph-infoview-lean--sync-hover-eldoc)
  (when elph-infoview-mode
    (elph-infoview-refresh-buffer)))

(defun elph-infoview-lean--mode-hook ()
  "Set up a ELPH buffer when `elph-infoview-mode' is toggled."
  (when (derived-mode-p 'elph-mode)
    (elph-infoview-lean--toggle-eldoc)
    (if elph-infoview-mode
        (add-hook 'eglot-managed-mode-hook #'elph-infoview-lean--managed 90 t)
      (remove-hook 'eglot-managed-mode-hook #'elph-infoview-lean--managed t))))

(add-hook 'elph-infoview-mode-hook #'elph-infoview-lean--mode-hook)

;; Load the Lean sources along with `elph-infoview'.  A form on the
;; cookie's line goes to the autoloads file only.
;;;###autoload (with-eval-after-load 'elph-infoview (require 'elph-infoview-lean))

(provide 'elph-infoview-lean)

;;; elph-infoview-lean.el ends here
