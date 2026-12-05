;;; nael-semantic.el --- Hand highlighting over from tree-sitter to Lean  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; `nael-mode' highlights Lean with tree-sitter.  The Lean language
;; server knows better, where it has elaborated the code: its semantic
;; tokens (`textDocument/semanticTokens/full') tell keywords and local
;; variables apart for sure, even in notations and commands that the
;; grammar does not know.  The LSP clients' own semantic highlighting
;; (`eglot-semantic-tokens-mode', `lsp-semantic-tokens-mode') adds the
;; server's faces on top of tree-sitter's, so that wrong tree-sitter
;; faces leak through wherever the grammar misparses.  This file hands
;; highlighting over instead:
;;
;; - Nael requests the tokens itself, through `nael-rpc''s transports,
;;   while `nael-semantic-mode' is on; the LSP glue turns the client's
;;   own semantic highlighting off meanwhile.
;;
;; - The Lean server answers with the tokens of the part of the file
;;   it has processed so far, and asks for another request with
;;   `workspace/semanticTokens/refresh' until it is done.  A response
;;   is authoritative for the text before the *frontier* that
;;   `nael-progress' knew of when the request was sent: the *covered*
;;   region, which always starts at the beginning of the buffer.  A
;;   response is only applied if the buffer has not changed since it
;;   was requested.  An edit shrinks the covered region to the start
;;   of the top-level command that it touches.
;;
;; - The tokens are stored as the text property `nael-semantic' on
;;   their text, which moves along with edits.  Only the part of a
;;   response that differs from the previous one is applied.
;;
;; - `nael-semantic-fontify-region', the function that fontifies
;;   `nael-mode' buffers, uses all of tree-sitter outside the covered
;;   region.  Inside, it leaves out the tree-sitter features that the
;;   server's tokens supersede (see `nael-semantic-treesit-policy'),
;;   and within the parse errors of tree-sitter all but the lexical
;;   ones, then adds the faces of the tokens.
;;
;; The Lean server classifies keywords that begin like an identifier
;; (`fun', `theorem', `#check'), local variables, projections, the
;; names of recursive functions where they are bound, `sorry'-like
;; tactics and the markup of Verso doc comments; see Lean's
;; Server/FileWorker/SemanticHighlighting.lean.  Everything else is
;; left to tree-sitter.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'treesit)

(require 'nael-progress)
(require 'nael-rpc)

(defgroup nael-semantic nil
  "Semantic highlighting by the Lean server, in Nael buffers."
  :group 'nael
  :link '(emacs-library-link :tag "Source Lisp File" "nael-semantic.el")
  :prefix "nael-semantic-")

(defvar nael-semantic-mode)

(defun nael-semantic--set-option (symbol value)
  "Set SYMBOL to VALUE and refontify the buffers of `nael-semantic-mode'."
  (set-default symbol value)
  (when (fboundp 'nael-semantic--option-changed)
    (nael-semantic--option-changed symbol)))

(defcustom nael-semantic-highlighting t
  "Whether Nael takes the Lean server's semantic highlighting over.

If non-nil, `nael-semantic-mode' is turned on in Nael buffers that
Eglot or lsp-mode manages: Nael requests the semantic tokens of the
server itself and hands highlighting over from tree-sitter to them
where the server has elaborated the code, as set by
`nael-semantic-treesit-policy'.  The client's own semantic highlighting
is turned off in these buffers.

If nil, tree-sitter highlights everything, and the client's semantic
highlighting, if any, adds its faces on top, as without Nael's."
  :type 'boolean
  :set #'nael-semantic--set-option
  :group 'nael-semantic)

(defcustom nael-semantic-treesit-policy 'complement
  "Which tree-sitter features stay in code that Lean has elaborated.

- `complement': all but those in `nael-semantic-superseded-features',
  the categories that the server classifies itself.
- `lexical': only those of `nael-semantic-lexical-features', so that
  apart from comments, strings, numbers and punctuation, the server
  alone decides the highlighting.
- A list of features: these, as long as they are enabled anyway (see
  `treesit-font-lock-level').

Within a parse error of tree-sitter (an ERROR node, or the parent of a
MISSING node), only the lexical features among these stay.  Outside
of elaborated code, all enabled features stay."
  :type '(choice (const :tag "All but the superseded features" complement)
                 (const :tag "Only the lexical features" lexical)
                 (repeat :tag "These features" symbol))
  :set #'nael-semantic--set-option
  :group 'nael-semantic)

(defcustom nael-semantic-superseded-features
  '(keyword preprocessor property variable)
  "Tree-sitter features that the Lean server's semantic tokens supersede.
Under the `complement' policy of `nael-semantic-treesit-policy', they
are left out where the server has elaborated the code.  The Lean
server classifies alphabetic and `#'-keywords, local variables and
projections: Nael's features `keyword', `preprocessor', `variable' and
`property' hold only these."
  :type '(repeat symbol)
  :set #'nael-semantic--set-option
  :group 'nael-semantic)

(defcustom nael-semantic-lexical-features
  '(binder-notation bracket comment delimiter escape-sequence number
                    operator string string-interpolation)
  "Tree-sitter features that are about tokens rather than structure.
They do not depend on how tree-sitter parses the code around them, so
they stay within its parse errors; see `nael-semantic-treesit-policy'."
  :type '(repeat symbol)
  :set #'nael-semantic--set-option
  :group 'nael-semantic)

(defface nael-semantic-sorry
  '((t :inherit font-lock-warning-face))
  "Face of `sorry'-like tactics, as the Lean server classifies them.
These are the tactics `sorry', `admit' and `stop', and the command
`#exit'."
  :group 'nael-semantic)

(defcustom nael-semantic-faces
  '(("keyword" . font-lock-keyword-face)
    ("variable" . font-lock-variable-use-face)
    ("property" . font-lock-property-use-face)
    ("function" . font-lock-function-name-face)
    ("leanSorryLike" . nael-semantic-sorry)
    ("namespace" . font-lock-type-face)
    ("type" . font-lock-type-face)
    ("class" . font-lock-type-face)
    ("enum" . font-lock-type-face)
    ("interface" . font-lock-type-face)
    ("struct" . font-lock-type-face)
    ("typeParameter" . font-lock-type-face)
    ("parameter" . font-lock-variable-use-face)
    ("enumMember" . font-lock-constant-face)
    ("event" . font-lock-variable-use-face)
    ("method" . font-lock-function-call-face)
    ("macro" . font-lock-preprocessor-face)
    ("modifier" . font-lock-keyword-face)
    ("comment" . font-lock-comment-face)
    ("string" . font-lock-string-face)
    ("number" . font-lock-number-face)
    ("regexp" . font-lock-regexp-face)
    ("operator" . font-lock-operator-face)
    ("decorator" . font-lock-preprocessor-face))
  "Alist mapping types of semantic tokens to faces.
The Lean server uses \"keyword\", \"variable\", \"property\",
\"function\" and \"leanSorryLike\"; Verso doc comments also use
\"string\".  The other types are those of LSP, for extensions of the
server.  Tokens of a type that is not listed get no face."
  :type '(alist :key-type (string :tag "Token type") :value-type face)
  :set #'nael-semantic--set-option
  :group 'nael-semantic)

(defcustom nael-semantic-modifier-faces
  '(("deprecated" . (:strike-through t)))
  "Alist mapping modifiers of semantic tokens to faces.
The face of each modifier of a token is added to that of its type.
The Lean server sends no modifiers so far."
  :type '(alist :key-type (string :tag "Token modifier") :value-type face)
  :set #'nael-semantic--set-option
  :group 'nael-semantic)

(defcustom nael-semantic-yield-faces
  '(font-lock-function-name-face font-lock-property-name-face
                                 font-lock-variable-name-face)
  "Faces of tree-sitter that take precedence over identifier tokens.
The face of a semantic token normally wins over the faces that
tree-sitter leaves on its text.  Where these are among them, the face
of a token of an identifier (see `nael-semantic--identifier-types') is
added below them instead.  They are the faces of the names that
declarations and binders introduce, which tree-sitter knows about and
the server does not tell: a bound variable keeps
`font-lock-variable-name-face' rather than getting the face of a
variable's use.  Keywords always win."
  :type '(repeat face)
  :set #'nael-semantic--set-option
  :group 'nael-semantic)

(defcustom nael-semantic-delay 0.3
  "Seconds to wait before requesting semantic tokens.
The wait starts anew with each edit, so that tokens are requested once
typing pauses.  Requests that the server's progress or refresh calls
for wait as long, so that they are coalesced."
  :type 'number
  :group 'nael-semantic)

(defcustom nael-semantic-request-timeout 30
  "Seconds after which a request for semantic tokens is given up.
There is at most one request in flight per buffer.  If one has not
been answered after this long when another one is due, it is
cancelled and the new one sent.  The Lean server answers within a few
seconds, as it waits at most three for the elaboration to progress."
  :type 'number
  :group 'nael-semantic)

;;;; State

(defvar-local nael-semantic--covered nil
  "Marker at the end of the covered region, or nil if nothing is.
The covered region starts at the beginning of the buffer; the
semantic tokens are authoritative for its text.")

(defvar-local nael-semantic--applied-end nil
  "Marker up to which the text properties reflect `nael-semantic--data'.
Edits move it back to where they happen.  Nil if nothing was applied.")

(defvar-local nael-semantic--data nil
  "The token data, a vector of integers, of the last applied response.")

(defvar-local nael-semantic--legend nil
  "The server's legend: (TOKEN-TYPES . TOKEN-MODIFIERS), two vectors.")

(defvar-local nael-semantic--tokens nil
  "Hash table mapping (TYPE-INDEX . MODIFIER-BITS) to a token.
A token, the value of the text property `nael-semantic', is (TYPE
. MODIFIERS): the name of its type and the list of the names of its
modifiers.  Equal tokens are `eq', so that adjacent ones merge.")

(defvar-local nael-semantic--change nil
  "Marker at the earliest edit not yet accounted for in the coverage, or nil.")

(defvar-local nael-semantic--stale-from nil
  "Marker at the earliest edit since the last progress report, or nil.
The server's progress tells nothing about the text from the top-level
command of this edit on, until it reports on the new text.")

(defvar-local nael-semantic--timer nil
  "Timer of the next request, or nil.")

(defvar-local nael-semantic--inflight nil
  "The request in flight, or nil: a list whose car is its canceller.")

(defvar-local nael-semantic--inflight-since nil
  "The `float-time' when the request in flight was sent.")

(defvar-local nael-semantic--again nil
  "Non-nil if another request is due once the one in flight is answered.")

(defvar-local nael-semantic--settings-cache nil
  "(KEY COVERED . ERROR): the settings of `nael-semantic--settings'.")

(defvar nael-semantic-request-functions nil
  "Functions called with the buffer whenever tokens are requested for it.
For tests and debugging.")

;;;; Coverage

(defun nael-semantic--covered-end ()
  "Return the end of the covered region, or `point-min' if there is none."
  (if (and nael-semantic--covered (marker-position nael-semantic--covered))
      (marker-position nael-semantic--covered)
    (save-restriction (widen) (point-min))))

(defun nael-semantic--root ()
  "Return the root node of the buffer's Lean parser, or nil."
  (and (boundp 'treesit-primary-parser)
       (treesit-parser-p treesit-primary-parser)
       (eq (treesit-parser-language treesit-primary-parser) 'lean)
       (treesit-parser-root-node treesit-primary-parser)))

(defun nael-semantic--command-start (pos)
  "Return the start of the top-level command that an edit at POS touches.
That is the earliest top-level node of the parse tree that contains
POS or ends there.  If there is none, POS lies in the whitespace
between commands: return POS.  Without a parse tree, return the
beginning of the line of POS."
  (save-excursion
    (save-restriction
      (widen)
      (if-let* ((root (nael-semantic--root)))
          (let* ((next (treesit-node-first-child-for-pos root pos))
                 (prev (if next (treesit-node-prev-sibling next)
                         (treesit-node-child root -1)))
                 (result pos))
            (when (and next (<= (treesit-node-start next) pos))
              (setq result (min result (treesit-node-start next))))
            (when (and prev (>= (treesit-node-end prev) pos))
              (setq result (min result (treesit-node-start prev))))
            result)
        (goto-char pos)
        (line-beginning-position)))))

(defun nael-semantic--sync-parse ()
  "Bring the parse tree up to date with the buffer.
This is what tree-sitter does before each redisplay; doing it here too
keeps it from missing the regions that the reparse changes, which it
marks for refontification."
  (when (fboundp 'treesit--pre-redisplay)
    (treesit--pre-redisplay)))

(defun nael-semantic--settle ()
  "Shrink the covered region according to the edits since the last call."
  (when nael-semantic--change
    (let ((pos (marker-position nael-semantic--change)))
      (set-marker nael-semantic--change nil)
      (setq nael-semantic--change nil)
      (when-let* ((pos)
                  (covered (and nael-semantic--covered
                                (marker-position nael-semantic--covered)))
                  ((<= pos covered)))
        (nael-semantic--sync-parse)
        (let ((start (nael-semantic--command-start pos)))
          (when (< start covered)
            (set-marker nael-semantic--covered start)
            (nael-semantic--flush start covered)))))))

(defun nael-semantic--frontier ()
  "Return the end of the region that a response would cover now.
That is the frontier of `nael-progress', moved back to the command of
the earliest edit since the last progress report."
  (let ((frontier (or (nael-progress-frontier)
                      (save-restriction (widen) (point-min)))))
    (when-let* ((stale nael-semantic--stale-from)
                (pos (marker-position stale)))
      (nael-semantic--sync-parse)
      (setq frontier (min frontier (nael-semantic--command-start pos))))
    frontier))

(defun nael-semantic--min-marker (marker pos)
  "Return MARKER moved to POS if that is before it; make one if nil."
  (cond ((null marker) (copy-marker pos))
        ((or (null (marker-position marker)) (< pos marker))
         (set-marker marker pos))
        (t marker)))

(defun nael-semantic--flush (beg end)
  "Have font-lock fontify BEG to END anew."
  (when (< beg end)
    (save-restriction
      (widen)
      (font-lock-flush (max beg (point-min)) (min end (point-max))))))

(defvar-local nael-semantic--tick nil
  "The `buffer-chars-modified-tick' when the last edit was accounted for.")

(defun nael-semantic--after-change (beg _end _length)
  "Account for an edit at BEG: see `nael-semantic--settle'.
Changes of text properties alone are no edits."
  (unless (eql nael-semantic--tick (buffer-chars-modified-tick))
    (setq nael-semantic--tick (buffer-chars-modified-tick))
    (nael-semantic--edited beg)))

(defun nael-semantic--edited (beg)
  "Account for an edit at BEG."
  (setq nael-semantic--change
        (nael-semantic--min-marker nael-semantic--change beg)
        nael-semantic--stale-from
        (nael-semantic--min-marker nael-semantic--stale-from beg))
  (when nael-semantic--applied-end
    (when (< beg nael-semantic--applied-end)
      (set-marker nael-semantic--applied-end beg)))
  ;; The response would not apply to the new text.
  (nael-semantic--cancel)
  (nael-semantic--schedule t))

(defun nael-semantic--pre-redisplay (&rest _)
  "Settle the coverage before redisplay fontifies anything."
  (nael-semantic--settle))

;;;; Requests

(defun nael-semantic--cancel ()
  "Cancel the request in flight, if any."
  (when-let* ((inflight nael-semantic--inflight))
    (setq nael-semantic--inflight nil)
    (when (functionp (car inflight))
      (ignore-errors (funcall (car inflight))))))

(defun nael-semantic--schedule (&optional restart)
  "Request tokens after `nael-semantic-delay' seconds.
If a request is scheduled already, keep it, unless RESTART is non-nil:
then wait anew."
  (when (and restart nael-semantic--timer)
    (cancel-timer nael-semantic--timer)
    (setq nael-semantic--timer nil))
  (unless nael-semantic--timer
    (setq nael-semantic--timer
          (run-with-timer nael-semantic-delay nil
                          #'nael-semantic--fire (current-buffer)))))

(defun nael-semantic--fire (buffer)
  "Request the tokens of BUFFER, unless a request is in flight.
If one is, request again once it is answered."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq nael-semantic--timer nil)
      (when nael-semantic-mode
        (when (and nael-semantic--inflight
                   (> (- (float-time) nael-semantic--inflight-since)
                      nael-semantic-request-timeout))
          ;; Lost, or stuck: let it not block the buffer for good.
          (nael-semantic--cancel))
        (if nael-semantic--inflight
            (setq nael-semantic--again t)
          (nael-semantic--request))))))

(defun nael-semantic--request ()
  "Request the semantic tokens of the buffer from the server."
  (nael-semantic--settle)
  (let* ((buffer (current-buffer))
         (tick (buffer-chars-modified-tick))
         (frontier (nael-semantic--frontier))
         (inflight (list nil)))
    (setq nael-semantic--inflight inflight
          nael-semantic--inflight-since (float-time)
          nael-semantic--again nil)
    (run-hook-with-args 'nael-semantic-request-functions buffer)
    (setcar
     inflight
     (nael-rpc-lsp-request
      "textDocument/semanticTokens/full"
      (lambda (params)
        (list :textDocument (plist-get params :textDocument)))
      (lambda (status result)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq nael-semantic--inflight inflight)
              (setq nael-semantic--inflight nil)
              (unwind-protect
                  (when (and (eq status 'ok)
                             nael-semantic-mode
                             (= tick (buffer-chars-modified-tick)))
                    (with-demoted-errors "nael-semantic: %S"
                      (nael-semantic--apply (plist-get result :data)
                                            frontier)))
                (when (and nael-semantic--again nael-semantic-mode)
                  (setq nael-semantic--again nil)
                  (nael-semantic--schedule)))))))))))

;;;###autoload
(defun nael-semantic-refresh (&optional buffer)
  "Request the semantic tokens of BUFFER anew, soon.
BUFFER defaults to the current buffer.  The LSP glue calls this when
the server sends `workspace/semanticTokens/refresh'.  Requests are
coalesced: there is at most one in flight per buffer."
  (with-current-buffer (or buffer (current-buffer))
    (when nael-semantic-mode
      (nael-semantic--schedule))))

(defun nael-semantic--on-progress (buffer)
  "Request tokens for BUFFER if the server's progress outgrew the coverage.
Meant for `nael-progress-functions'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when nael-semantic-mode
        ;; The report is about the current text.
        (when nael-semantic--stale-from
          (set-marker nael-semantic--stale-from nil)
          (setq nael-semantic--stale-from nil))
        (when (> (or (nael-progress-frontier) 0) (nael-semantic--covered-end))
          (nael-semantic--schedule))))))

(add-hook 'nael-progress-functions #'nael-semantic--on-progress)

;;;; Applying responses

(defun nael-semantic--token (type modifiers)
  "Return the token of the TYPE-th type with MODIFIERS, as bits, or nil.
Return nil if the legend does not know the type."
  (let ((key (cons type modifiers)))
    (or (gethash key nael-semantic--tokens)
        (let* ((types (car nael-semantic--legend))
               (names (cdr nael-semantic--legend))
               (name (and (< -1 type (length types)) (aref types type))))
          (when name
            (puthash key
                     (cons name
                           (cl-loop for i from 0 below (length names)
                                    when (/= 0 (logand modifiers (ash 1 i)))
                                    collect (aref names i)))
                     nael-semantic--tokens))))))

(defun nael-semantic--decode-legend (legend)
  "Return LEGEND, a SemanticTokensLegend, as (TYPES . MODIFIERS), or nil."
  (let ((types (plist-get legend :tokenTypes))
        (modifiers (plist-get legend :tokenModifiers)))
    (when (and (sequencep types) (> (length types) 0))
      (cons (vconcat types) (vconcat modifiers)))))

(defun nael-semantic--apply (data frontier)
  "Apply DATA, the tokens of a response, as authoritative before FRONTIER.
DATA is in LSP's relative encoding: five integers per token, the line
relative to the previous token, the column (in UTF-16 code units)
relative to the previous token if on the same line, the length, the
type and the modifiers.  Only the tokens from the first line where DATA
differs from the previous response, or that the buffer was edited at
since, are applied anew; the region whose highlighting changes is
flushed."
  (let ((data (if (vectorp data) data (vconcat data))))
    (save-excursion
      (save-restriction
        (widen)
        (let* ((frontier (max (point-min) (min frontier (point-max))))
               (old nael-semantic--data)
               (old-covered (nael-semantic--covered-end))
               ;; The tokens of earlier lines are on the text as
               ;; `nael-semantic--data' says.
               (valid-lines
                (if (and old nael-semantic--applied-end
                         (marker-position nael-semantic--applied-end))
                    (1- (line-number-at-pos nael-semantic--applied-end))
                  0))
               (restart (nael-semantic--restart-line data old valid-lines))
               (first (nael-semantic--first-token-from data restart)))
          (goto-char (point-min))
          (forward-line restart)
          (let ((start (point)))
            (with-silent-modifications
              (when (< start frontier)
                (remove-list-of-text-properties start frontier
                                                '(nael-semantic)))
              (forward-line (- (car first) restart))
              (nael-semantic--put data (cdr first) frontier))
            (setq nael-semantic--data data)
            (if nael-semantic--applied-end
                (set-marker nael-semantic--applied-end frontier)
              (setq nael-semantic--applied-end (copy-marker frontier)))
            (if nael-semantic--covered
                (set-marker nael-semantic--covered frontier)
              (setq nael-semantic--covered (copy-marker frontier)))
            (nael-semantic--flush (min start old-covered frontier)
                                  (max frontier old-covered))))))))

(defun nael-semantic--restart-line (data old valid-lines)
  "Return the first line whose tokens in DATA must be applied anew.
OLD is the data of the previous response, whose tokens are on the
text of lines before VALID-LINES.  The tokens of DATA that are as in
OLD and on such lines need not be applied again; from the first one
that is not, the lines of both that token and that of OLD have to be
applied anew, since OLD's may have left a property to remove."
  (let ((n (min (length data) (length old)))
        (i 0) (line 0))
    (while (and (< i n)
                (< (+ line (aref data i)) valid-lines)
                (= (aref data i) (aref old i))
                (= (aref data (+ i 1)) (aref old (+ i 1)))
                (= (aref data (+ i 2)) (aref old (+ i 2)))
                (= (aref data (+ i 3)) (aref old (+ i 3)))
                (= (aref data (+ i 4)) (aref old (+ i 4))))
      (setq line (+ line (aref data i))
            i (+ i 5)))
    (min valid-lines
         (cond ((< i (length data)) (+ line (aref data i)))
               ((> i 0) (1+ line))
               (t 0))
         (if (< i (length old)) (+ line (aref old i)) valid-lines))))

(defun nael-semantic--first-token-from (data target)
  "Return (LINE . INDEX) for the first token of DATA on line TARGET or later.
INDEX is the index in DATA of the token and LINE its line; if there is
no such token, INDEX is the length of DATA and LINE is TARGET."
  (let ((i 0) (line 0) (n (length data)) (result nil))
    (while (and (not result) (< i n))
      (setq line (+ line (aref data i)))
      (if (>= line target)
          (setq result (cons line i))
        (setq i (+ i 5))))
    (or result (cons target n))))

(defun nael-semantic--put (data index frontier)
  "Put the tokens of DATA from INDEX on on the text before FRONTIER.
Point is at the beginning of the line of the token at INDEX, which is
the first token of its line, so that its column is not relative."
  (let ((n (length data))
        (first t)
        (column 0)                      ; of the last token
        (eol (line-end-position)))
    (catch 'done
      (while (< index n)
        (let* ((delta-line (aref data index))
               (new-line (or first (> delta-line 0)))
               (target (if new-line
                           (aref data (+ index 1))
                         (+ column (aref data (+ index 1))))))
          (cond (first (setq first nil))
                (new-line (forward-line delta-line)
                          (setq eol (line-end-position))))
          ;; Point is at the last token, or at the beginning of the line.
          (nael-progress-forward-utf16 (- target (if new-line 0 column)) eol)
          (let ((beg (point)))
            (when (>= beg frontier)
              (throw 'done nil))
            (nael-progress-forward-utf16 (aref data (+ index 2)) eol)
            (let ((end (min (point) frontier))
                  (token (nael-semantic--token (aref data (+ index 3))
                                               (aref data (+ index 4)))))
              (when (and token (< beg end))
                (put-text-property beg end 'nael-semantic token)))
            (goto-char beg))
          (setq column target
                index (+ index 5)))))))

;;;; Fontification

(defun nael-semantic--covered-features ()
  "Return a predicate of the features that stay in covered text."
  (pcase nael-semantic-treesit-policy
    ('complement (lambda (feature)
                   (not (memq feature nael-semantic-superseded-features))))
    ('lexical (lambda (feature) (memq feature nael-semantic-lexical-features)))
    ((and (pred listp) features) (lambda (feature) (memq feature features)))
    (_ #'always)))

(defun nael-semantic--settings ()
  "Return (COVERED . ERROR): `treesit-font-lock-settings' for covered text.
COVERED enables the features of the buffer's settings that
`nael-semantic-treesit-policy' keeps, ERROR the lexical ones among
them, for the parse errors in covered text."
  (let ((key (list treesit-font-lock-settings
                   (mapcar #'treesit-font-lock-setting-enable
                           treesit-font-lock-settings)
                   nael-semantic-treesit-policy
                   nael-semantic-superseded-features
                   nael-semantic-lexical-features)))
    (if (and nael-semantic--settings-cache
             (eq (car key) (car (car nael-semantic--settings-cache)))
             (equal (cdr key) (cdr (car nael-semantic--settings-cache))))
        (cdr nael-semantic--settings-cache)
      (let* ((keep (nael-semantic--covered-features))
             (lexical (lambda (feature)
                        (and (funcall keep feature)
                             (memq feature nael-semantic-lexical-features))))
             (settings
              (cons (nael-semantic--restrict-settings keep)
                    (nael-semantic--restrict-settings lexical))))
        (setq nael-semantic--settings-cache (cons key settings))
        settings))))

(defun nael-semantic--restrict-settings (keep)
  "Return a copy of `treesit-font-lock-settings' with only KEEP enabled.
KEEP is a predicate of features.  Settings that are disabled stay so."
  (mapcar (lambda (setting)
            (let ((copy (copy-sequence setting)))
              (setf (nth 1 copy)
                    (and (eq (treesit-font-lock-setting-enable setting) t)
                         (funcall keep (treesit-font-lock-setting-feature
                                        setting))
                         t))
              copy))
          treesit-font-lock-settings))

(defvar nael-semantic--error-query nil
  "Compiled query of the parse errors, or nil until needed.")

(defun nael-semantic--error-query ()
  "Return the compiled query that captures ERROR and MISSING nodes."
  (or nael-semantic--error-query
      (setq nael-semantic--error-query
            (or (ignore-errors
                  (treesit-query-compile
                   'lean '((ERROR) @error (MISSING) @missing) t))
                (treesit-query-compile 'lean '((ERROR) @error) t)))))

(defun nael-semantic--error-node-spans (node)
  "Return the spans of the ERROR NODE, as a list of (BEG . END).
A declaration that parsed without error inside NODE is left out: an
error can make the root of the tree an ERROR node, but tree-sitter
still parses the declarations within."
  (let ((pos (treesit-node-start node))
        (spans nil))
    (dolist (child (treesit-node-children node t))
      (when (and (equal (treesit-node-type child) "declaration")
                 (not (treesit-node-check child 'has-error)))
        (when (< pos (treesit-node-start child))
          (push (cons pos (treesit-node-start child)) spans))
        (setq pos (treesit-node-end child))))
    (when (< pos (treesit-node-end node))
      (push (cons pos (treesit-node-end node)) spans))
    spans))

(defun nael-semantic-error-spans (beg end)
  "Return the spans of parse errors between BEG and END, sorted.
Each is (BEG . END), clipped to BEG and END; overlapping ones are
merged.  A parse error is an ERROR node, see
`nael-semantic--error-node-spans', or the parent of a MISSING node."
  (when-let* ((root (nael-semantic--root)))
    (let ((spans nil))
      (dolist (capture (treesit-query-capture
                        root (nael-semantic--error-query) beg end))
        (let ((node (cdr capture)))
          (pcase (car capture)
            ('error (setq spans (nconc (nael-semantic--error-node-spans node)
                                       spans)))
            ('missing
             (when-let* ((parent (treesit-node-parent node)))
               (push (cons (treesit-node-start parent)
                           (treesit-node-end parent))
                     spans))))))
      (let ((merged nil))
        (dolist (span (sort spans (lambda (a b) (< (car a) (car b)))))
          (let ((b (max beg (car span)))
                (e (min end (cdr span))))
            (when (< b e)
              (if (and merged (<= b (cdar merged)))
                  (setcdr (car merged) (max e (cdar merged)))
                (push (cons b e) merged)))))
        (nreverse merged)))))

(defun nael-semantic--fontify-treesit (settings beg end loudly)
  "Fontify BEG to END with tree-sitter and SETTINGS; LOUDLY as usual."
  (when (< beg end)
    (let ((treesit-font-lock-settings settings))
      (treesit-font-lock-fontify-region beg end loudly))))

(defvar nael-semantic--face-cache nil
  "(FACES MODIFIER-FACES . TABLE): faces of tokens, see `nael-semantic--face'.")

(defun nael-semantic--face (token)
  "Return the face of TOKEN, (TYPE . MODIFIERS), or nil."
  (unless (and nael-semantic--face-cache
               (eq (car nael-semantic--face-cache) nael-semantic-faces)
               (eq (cadr nael-semantic--face-cache)
                   nael-semantic-modifier-faces))
    (setq nael-semantic--face-cache
          (cons nael-semantic-faces
                (cons nael-semantic-modifier-faces
                      (make-hash-table :test #'equal)))))
  (let ((table (cddr nael-semantic--face-cache)))
    (pcase (gethash token table :none)
      (:none
       (let* ((type-face (cdr (assoc (car token) nael-semantic-faces)))
              (faces (and type-face
                          (cons type-face
                                (delq nil (mapcar
                                           (lambda (modifier)
                                             (cdr (assoc modifier
                                                         nael-semantic-modifier-faces)))
                                           (cdr token))))))
              (face (if (cdr faces) faces (car faces))))
         (puthash token face table)
         face))
      (face face))))

(defconst nael-semantic--identifier-types
  '("variable" "parameter" "property" "function" "method")
  "Types of tokens of identifiers; see `nael-semantic-yield-faces'.")

(defun nael-semantic--yield-p (face)
  "Return non-nil if FACE, a `face' property, holds one of the yield faces."
  (and face nael-semantic-yield-faces
       (if (and (consp face) (not (keywordp (car face))))
           (cl-some (lambda (f) (memq f nael-semantic-yield-faces)) face)
         (memq face nael-semantic-yield-faces))))

(defun nael-semantic--paint (beg end)
  "Add the faces of the semantic tokens between BEG and END."
  (with-silent-modifications
    (let ((pos beg))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'nael-semantic nil end))
              (token (get-text-property pos 'nael-semantic)))
          (when-let* ((token)
                      (face (nael-semantic--face token)))
            (let ((from pos)
                  (identifier (member (car token)
                                      nael-semantic--identifier-types)))
              (while (< from next)
                (let ((to (next-single-property-change from 'face nil next)))
                  (add-face-text-property
                   from to face
                   (and identifier
                        (nael-semantic--yield-p (get-text-property from 'face))))
                  (setq from to)))))
          (setq pos next))))))

;;;###autoload
(defun nael-semantic-fontify-region (beg end &optional loudly)
  "Fontify the text between BEG and END, as `nael-mode' does.
This is the `font-lock-fontify-syntactically-function' of `nael-mode'.
Without `nael-semantic-mode', it is `treesit-font-lock-fontify-region'.
With it, the covered region, where the Lean server's semantic tokens
are authoritative, gets the tree-sitter features that
`nael-semantic-treesit-policy' keeps, but only the lexical ones within
parse errors, and then the faces of the tokens; the rest of the text
gets all of tree-sitter.  LOUDLY is passed on to tree-sitter."
  (if (not (bound-and-true-p nael-semantic-mode))
      (treesit-font-lock-fontify-region beg end loudly)
    (nael-semantic--settle)
    (let ((covered (nael-semantic--covered-end)))
      (when (< beg covered)
        (let* ((end* (min end covered))
               (settings (nael-semantic--settings))
               (pos beg))
          (if (eq (car settings) (cdr settings))
              (nael-semantic--fontify-treesit (car settings) beg end* loudly)
            (pcase-dolist (`(,error-beg . ,error-end)
                           (nael-semantic-error-spans beg end*))
              (nael-semantic--fontify-treesit (car settings) pos error-beg
                                              loudly)
              (nael-semantic--fontify-treesit (cdr settings) error-beg
                                              error-end loudly)
              (setq pos error-end))
            (nael-semantic--fontify-treesit (car settings) pos end* loudly))
          (nael-semantic--paint beg end*)))
      (when (< covered end)
        (treesit-font-lock-fontify-region (max beg covered) end loudly))))
  `(jit-lock-bounds ,beg . ,end))

;;;; Mode

(defun nael-semantic--reset ()
  "Forget the tokens and the coverage; cancel requests."
  (nael-semantic--cancel)
  (when nael-semantic--timer
    (cancel-timer nael-semantic--timer))
  (dolist (marker (list nael-semantic--covered nael-semantic--applied-end
                        nael-semantic--change nael-semantic--stale-from))
    (when (markerp marker)
      (set-marker marker nil)))
  (setq nael-semantic--timer nil
        nael-semantic--again nil
        nael-semantic--covered nil
        nael-semantic--applied-end nil
        nael-semantic--change nil
        nael-semantic--stale-from nil
        nael-semantic--data nil
        nael-semantic--settings-cache nil)
  (save-restriction
    (widen)
    (with-silent-modifications
      (remove-list-of-text-properties (point-min) (point-max)
                                      '(nael-semantic)))))

(defun nael-semantic--before-revert ()
  "Forget everything: the client closes the document before a revert."
  (nael-semantic--reset)
  (font-lock-flush))

(defun nael-semantic--after-revert ()
  "Request the tokens of the reverted text."
  (when nael-semantic-mode
    (nael-semantic--schedule)))

(defun nael-semantic--restarted (buffer)
  "Forget the tokens of BUFFER, whose file the server processes anew.
Request new ones.  Meant for `nael-restart-file-functions'."
  (with-current-buffer buffer
    (when nael-semantic-mode
      (nael-semantic--reset)
      (font-lock-flush)
      (nael-semantic--schedule))))

(add-hook 'nael-restart-file-functions #'nael-semantic--restarted)

(defun nael-semantic-available-p ()
  "Return non-nil if `nael-semantic-mode' can work in this buffer.
That needs a Lean parse tree and a server that offers full semantic
tokens with a legend, through one of `nael-rpc''s transports."
  (and (nael-semantic--root)
       (nael-rpc-lsp-supports-p "textDocument/semanticTokens/full")
       (nael-rpc-lsp-capability :semanticTokensProvider :full)
       (nael-semantic--decode-legend
        (nael-rpc-lsp-capability :semanticTokensProvider :legend))
       t))

(define-minor-mode nael-semantic-mode
  "Hand highlighting over from tree-sitter to the Lean server's tokens.

Where the Lean server has elaborated the code, its semantic tokens
decide the highlighting of the categories that it classifies, while
tree-sitter keeps the rest; see `nael-semantic-treesit-policy'.

The LSP glue of Nael turns this on when a client starts managing the
buffer, if `nael-semantic-highlighting' is non-nil, and turns the
client's own semantic highlighting off meanwhile.  The mode turns
itself off if the server does not offer semantic tokens."
  :lighter nil
  :group 'nael-semantic
  (nael-semantic--reset)
  (if (and nael-semantic-mode (nael-semantic-available-p))
      (progn
        (setq nael-semantic--legend
              (nael-semantic--decode-legend
               (nael-rpc-lsp-capability :semanticTokensProvider :legend))
              nael-semantic--tokens (make-hash-table :test #'equal))
        (setq nael-semantic--tick (buffer-chars-modified-tick))
        (add-hook 'after-change-functions #'nael-semantic--after-change nil t)
        (add-hook 'pre-redisplay-functions #'nael-semantic--pre-redisplay 10 t)
        (add-hook 'before-revert-hook #'nael-semantic--before-revert nil t)
        (add-hook 'after-revert-hook #'nael-semantic--after-revert nil t)
        (add-hook 'kill-buffer-hook #'nael-semantic--reset nil t)
        (add-hook 'change-major-mode-hook #'nael-semantic--reset nil t)
        (nael-semantic--schedule))
    (when nael-semantic-mode
      (setq nael-semantic-mode nil))
    (setq nael-semantic--legend nil
          nael-semantic--tokens nil)
    (remove-hook 'after-change-functions #'nael-semantic--after-change t)
    (remove-hook 'pre-redisplay-functions #'nael-semantic--pre-redisplay t)
    (remove-hook 'before-revert-hook #'nael-semantic--before-revert t)
    (remove-hook 'after-revert-hook #'nael-semantic--after-revert t)
    (remove-hook 'kill-buffer-hook #'nael-semantic--reset t)
    (remove-hook 'change-major-mode-hook #'nael-semantic--reset t))
  (font-lock-flush))

;;;###autoload
(defun nael-semantic-when-managed (managed)
  "Turn `nael-semantic-mode' on or off as an LSP client manages the buffer.
MANAGED is non-nil if a client manages it.  The mode is turned on if
`nael-semantic-highlighting' is non-nil and the buffer is in
`nael-mode', off otherwise.  Return the mode's state."
  (if (and managed nael-semantic-highlighting (derived-mode-p 'nael-mode))
      (unless nael-semantic-mode (nael-semantic-mode 1))
    (when nael-semantic-mode (nael-semantic-mode -1)))
  nael-semantic-mode)

(defvar nael-semantic-managed-p-function #'nael-rpc-available-p
  "Function that tells whether an LSP client manages the current buffer.")

(defun nael-semantic--option-changed (symbol)
  "Bring the buffers of `nael-mode' up to date with the option SYMBOL."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'nael-mode)
        (cond
         ((eq symbol 'nael-semantic-highlighting)
          (nael-semantic-when-managed
           (funcall nael-semantic-managed-p-function)))
         (nael-semantic-mode
          (setq nael-semantic--settings-cache nil)
          (font-lock-flush)))))))

(provide 'nael-semantic)

;;; nael-semantic.el ends here
