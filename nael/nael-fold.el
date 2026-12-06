;;; nael-fold.el --- Fold the bodies of theorems with hideshow  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; This file teaches `hs-minor-mode' to fold the bodies of theorems
;; (the proof after `:=', or the `|' alternatives of a definition by
;; pattern matching), keeping their signatures visible.  Tree-sitter
;; alone is not good at this: the Lean grammar misparses a lot of real
;; Lean, and an error in one declaration can swallow the declarations
;; after it.  So two sources of information are combined:
;;
;; - The Lean server's document symbols (`textDocument/documentSymbol')
;;   give the extent of each declaration, from its doc comment and
;;   modifiers to its last token, as Lean itself parsed it.  The server
;;   answers once it has elaborated the whole file, so Nael asks when
;;   the server reports that it is done (see `nael-progress') and keeps
;;   the extents in markers, which move along with edits until the next
;;   answer.
;;
;; - Each declaration gets a tree-sitter parser of its own, restricted
;;   with `treesit-parser-set-included-ranges' to its extent.  A parser
;;   that sees only one declaration cannot be thrown off by the others.
;;   The tree tells which kind of declaration it is, and where its
;;   signature ends and its body starts.
;;
;; If even the isolated tree has an error, the declaration is examined
;; lexically: past its doc comment, attributes and modifiers comes its
;; keyword, and the body starts after the first `:=' (or `|' at the
;; beginning of a line) outside of brackets.  Either way, the body ends
;; where the server says that the declaration does.
;;
;; Declarations that the server has not reported, because there is no
;; server, because it has not answered yet, or because they were typed
;; since, are those of the buffer's own parse tree, where it parsed
;; them without error.
;;
;; The parsers have the tag `nael-fold', so that `treesit-parser-list'
;; does not return them, and font-lock and indentation never see them.
;; Each is stored in an overlay over its declaration, so that it moves
;; along with edits; its range is set anew from the extent whenever it
;; is used, since Emacs does not keep included ranges up to date with
;; edits.  Tree-sitter parses lazily, so only the parsers of the
;; declarations that hideshow asks about do any work.
;;
;; `nael-mode' adds `nael-fold-setup-hideshow' to `hs-minor-mode-hook'
;; locally; set `nael-fold-hideshow' to nil to fold brackets instead,
;; as other tree-sitter modes do.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'treesit)
(require 'hideshow)

(require 'nael-progress)
(require 'nael-rpc)

(defgroup nael-fold nil
  "Folding of theorem bodies in Nael buffers."
  :group 'nael
  :link '(emacs-library-link :tag "Source Lisp File" "nael-fold.el")
  :prefix "nael-fold-")

(defcustom nael-fold-hideshow t
  "Whether `hs-minor-mode' folds the bodies of declarations in Nael buffers.
If non-nil, the blocks of `hs-minor-mode' are the bodies of the
declarations of `nael-fold-node-types'.  If nil, they are brackets, as
tree-sitter sets up by default.  Takes effect when `hs-minor-mode' is
turned on."
  :type 'boolean
  :group 'nael-fold)

(defcustom nael-fold-node-types '("theorem")
  "Tree-sitter node types of the declarations whose bodies are folded.
These are the types of the children of `declaration' nodes: the
grammar parses both `theorem' and `lemma' as `theorem'.  Add \"def\"
and \"example\" here, and to `nael-fold-keywords', to fold those too."
  :type '(repeat string)
  :group 'nael-fold)

(defcustom nael-fold-keywords '("theorem" "lemma")
  "Keywords of the declarations whose bodies are folded.
They are used where tree-sitter cannot parse a declaration, to tell
its kind from its keyword.  They should match `nael-fold-node-types'."
  :type '(repeat string)
  :group 'nael-fold)

(defconst nael-fold--modifiers
  '("private" "protected" "public" "noncomputable" "partial" "unsafe"
    "nonrec" "meta")
  "Modifiers that may come between the attributes and the keyword.")

(defconst nael-fold--declaration-kind 6
  "The LSP `SymbolKind' that the Lean server gives declarations: Method.")

;;;; State

(defvar-local nael-fold--saved-settings nil
  "The values of `nael-fold--hideshow-settings' before Nael set them.
Each element is (VARIABLE LOCAL-P . VALUE); nil if Nael did not set them.")

(defvar-local nael-fold--symbols nil
  "The declarations that the server reported, sorted.
Each is (BEG . END), two markers; END advances with insertions.")

(defvar-local nael-fold--symbols-tick nil
  "The `buffer-chars-modified-tick' of the text that the symbols are of.")

(defvar-local nael-fold--inflight nil
  "The request in flight, or nil: a list whose car is its canceller.")

(defvar-local nael-fold--requested-tick nil
  "The `buffer-chars-modified-tick' when the request in flight was sent.")

(defvar-local nael-fold--overlays nil
  "Overlays that hold the parsers of declarations, see `nael-fold--parser'.")

(defvar-local nael-fold--cache nil
  "(KEY SPANS SYMBOL-BLOCKS TREE-BLOCKS), see `nael-fold--state'.")

(defvar-local nael-fold--pruned-symbols nil
  "The `nael-fold--symbols' that the parsers were last pruned for.")

;;;; Document symbols

(defun nael-fold--get (object key)
  "Return the value of KEY, a keyword, in OBJECT, a JSON object.
OBJECT is a plist (Eglot) or a hash table with string keys (lsp-mode)."
  (if (hash-table-p object)
      (gethash (substring (symbol-name key) 1) object)
    (plist-get object key)))

(defun nael-fold--declaration-ranges (symbols)
  "Return the LSP ranges of the declarations among SYMBOLS, recursively.
SYMBOLS is a sequence of DocumentSymbol objects: declarations, and
namespaces and sections with the declarations in them as children."
  (let ((ranges nil))
    (seq-doseq (symbol symbols)
      (if (eql (nael-fold--get symbol :kind) nael-fold--declaration-kind)
          (push (nael-fold--get symbol :range) ranges)
        (setq ranges
              (nconc (nreverse (nael-fold--declaration-ranges
                                (nael-fold--get symbol :children)))
                     ranges))))
    (nreverse ranges)))

(defun nael-fold--line-starts ()
  "Return a vector of the beginnings of the lines of the buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((starts (list (point))))
      (while (and (zerop (forward-line 1)) (not (eobp)))
        (push (point) starts))
      (vconcat (nreverse starts)))))

(defun nael-fold--position (starts position)
  "Return the buffer position of the LSP POSITION.
STARTS is the vector of `nael-fold--line-starts'.  Positions beyond the
end of a line or of the buffer are moved back to it."
  (let ((line (nael-fold--get position :line)))
    (if (>= line (length starts))
        (point-max)
      (save-excursion
        (goto-char (aref starts line))
        (nael-progress-forward-utf16 (nael-fold--get position :character)
                                     (line-end-position))
        (point)))))

(defun nael-fold--drop-symbols ()
  "Forget the declarations that the server reported."
  (pcase-dolist (`(,beg . ,end) nael-fold--symbols)
    (set-marker beg nil)
    (set-marker end nil))
  (setq nael-fold--symbols nil
        nael-fold--symbols-tick nil))

(defun nael-fold--apply-symbols (symbols)
  "Remember the declarations among SYMBOLS, a documentSymbol result."
  (save-restriction
    (widen)
    (let* ((starts (nael-fold--line-starts))
           (spans (delq nil
                        (mapcar
                         (lambda (range)
                           (let ((beg (nael-fold--position
                                       starts (nael-fold--get range :start)))
                                 (end (nael-fold--position
                                       starts (nael-fold--get range :end))))
                             (and (< beg end) (cons beg end))))
                         (nael-fold--declaration-ranges symbols)))))
      (nael-fold--drop-symbols)
      (setq nael-fold--symbols
            (mapcar (lambda (span)
                      (cons (copy-marker (car span))
                            (copy-marker (cdr span) t)))
                    (sort spans (lambda (a b) (< (car a) (car b)))))
            nael-fold--symbols-tick (buffer-chars-modified-tick)))))

(defun nael-fold--cancel ()
  "Cancel the request in flight, if any."
  (when-let* ((inflight nael-fold--inflight))
    (setq nael-fold--inflight nil
          nael-fold--requested-tick nil)
    (when (functionp (car inflight))
      (ignore-errors (funcall (car inflight))))))

(defun nael-fold--request ()
  "Request the document symbols of the buffer from the server.
The answer is applied only if the buffer has not changed since."
  (nael-fold--cancel)
  (when (and (nael-rpc-available-p)
             (nael-rpc-lsp-supports-p "textDocument/documentSymbol"))
    (let ((buffer (current-buffer))
          (tick (buffer-chars-modified-tick))
          (inflight (list nil)))
      (setq nael-fold--inflight inflight
            nael-fold--requested-tick tick)
      (setcar
       inflight
       (nael-rpc-lsp-request
        "textDocument/documentSymbol"
        (lambda (params)
          (list :textDocument (plist-get params :textDocument)))
        (lambda (status result)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (eq nael-fold--inflight inflight)
                (setq nael-fold--inflight nil
                      nael-fold--requested-tick nil)
                (when (and (eq status 'ok)
                           nael-fold--saved-settings
                           (= tick (buffer-chars-modified-tick)))
                  (with-demoted-errors "nael-fold: %S"
                    (nael-fold--apply-symbols result))))))))))))

(defun nael-fold--on-progress (buffer)
  "Request the symbols of BUFFER if the server is done with its text.
Meant for `nael-progress-functions'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((tick (buffer-chars-modified-tick)))
        (when (and nael-fold--saved-settings
                   (eql (nael-progress-frontier)
                        (save-restriction (widen) (point-max)))
                   (not (eql nael-fold--symbols-tick tick))
                   (not (eql nael-fold--requested-tick tick)))
          (nael-fold--request))))))

(add-hook 'nael-progress-functions #'nael-fold--on-progress)

(defun nael-fold--restarted (buffer)
  "Forget the symbols of BUFFER, whose file the server processes anew.
Meant for `nael-restart-file-functions'."
  (with-current-buffer buffer
    (nael-fold--cancel)
    (nael-fold--drop-symbols)))

(add-hook 'nael-restart-file-functions #'nael-fold--restarted)

;;;; Parsers

(defun nael-fold--delete-overlay (overlay)
  "Delete OVERLAY and its parser."
  (when-let* ((parser (overlay-get overlay 'nael-fold-parser)))
    (ignore-errors (treesit-parser-delete parser)))
  (delete-overlay overlay))

(defun nael-fold--parser (beg end)
  "Return the parser of the declaration at BEG, restricted to BEG to END.
Make one if there is none."
  (let ((overlay (cl-find-if (lambda (ov)
                               (and (overlay-get ov 'nael-fold-parser)
                                    (= (overlay-start ov) beg)))
                             (overlays-in beg (1+ beg)))))
    (unless overlay
      (setq overlay (make-overlay beg end nil nil nil))
      (overlay-put overlay 'nael-fold-parser
                   (treesit-parser-create 'lean nil t 'nael-fold))
      (push overlay nael-fold--overlays))
    (move-overlay overlay beg end)
    (let ((parser (overlay-get overlay 'nael-fold-parser))
          (ranges (list (cons beg end))))
      (unless (equal (treesit-parser-included-ranges parser) ranges)
        (treesit-parser-set-included-ranges parser ranges))
      parser)))

(defun nael-fold--prune (spans)
  "Delete the parsers of declarations that do not start a span of SPANS."
  (let ((starts (make-hash-table)))
    (seq-doseq (span spans)
      (puthash (car span) t starts))
    (setq nael-fold--overlays
          (cl-delete-if (lambda (overlay)
                          (unless (and (overlay-buffer overlay)
                                       (gethash (overlay-start overlay)
                                                starts))
                            (nael-fold--delete-overlay overlay)
                            t))
                        nael-fold--overlays))))

(defun nael-fold--reset ()
  "Forget everything: symbols, parsers and blocks; cancel the request."
  (nael-fold--cancel)
  (nael-fold--drop-symbols)
  (mapc #'nael-fold--delete-overlay nael-fold--overlays)
  (setq nael-fold--overlays nil
        nael-fold--cache nil
        nael-fold--pruned-symbols nil))

;;;; Blocks

;; A block is a list (START BEG END): START is the position of the
;; keyword of the declaration, and BEG to END is the text to hide.

(defun nael-fold--primary-parser ()
  "Return the buffer's Lean parser, or nil."
  (and (treesit-parser-p treesit-primary-parser)
       (eq (treesit-parser-language treesit-primary-parser) 'lean)
       treesit-primary-parser))

(defun nael-fold--kind-node-p (node)
  "Return non-nil if NODE is a declaration of `nael-fold-node-types'."
  (and (treesit-node-check node 'named)
       (member (treesit-node-type node) nael-fold-node-types)
       (equal (treesit-node-type (treesit-node-parent node)) "declaration")))

(defun nael-fold--clean-p (node)
  "Return NODE if it parsed without error, nil otherwise."
  (and node (not (treesit-node-check node 'has-error)) node))

(defun nael-fold--body-start (kind)
  "Return where the body of the declaration node KIND starts, or nil.
That is the first child after the type, or else the `body' field."
  (let* ((type (treesit-node-child-by-field-name kind "type"))
         (after (and type
                     (cl-find-if (lambda (child)
                                   (>= (treesit-node-start child)
                                       (treesit-node-end type)))
                                 (treesit-node-children kind t))))
         (body (or after (treesit-node-child-by-field-name kind "body"))))
    (and body (treesit-node-start body))))

(defun nael-fold--hide-beg (body)
  "Return where to start hiding a body that starts at BODY.
That is the end of the line of the code before BODY, so that the line
of `:=' stays visible as it is."
  (save-excursion
    (goto-char body)
    (skip-chars-backward " \t\n")
    (line-end-position)))

(defun nael-fold--hide-end (body end)
  "Return where to stop hiding a body from BODY to END.
That is the end of the last code before END."
  (save-excursion
    (goto-char end)
    (forward-comment (- (buffer-size)))
    (max body (point))))

(defun nael-fold--make-block (start body end)
  "Return the block of a declaration at START with a body from BODY to END.
Return nil if BODY is nil or if the body does not span lines."
  (when body
    (let ((beg (nael-fold--hide-beg body))
          (end (nael-fold--hide-end body end)))
      (when (hs-hideable-region-p beg end)
        (list start beg end)))))

(defun nael-fold--lexical-keyword (beg end)
  "Return the position of the keyword of the declaration from BEG to END.
Skip its doc comment, attributes and modifiers.  Return nil unless the
keyword is one of `nael-fold-keywords'."
  (save-excursion
    (goto-char beg)
    (let ((modifier (concat (regexp-opt nael-fold--modifiers 'symbols)))
          (continue t))
      (while (and continue (< (point) end))
        (forward-comment (buffer-size))
        (cond ((looking-at-p "@\\[")
               ;; Not `forward-sexp', which asks tree-sitter.
               (setq continue (when-let* ((after (ignore-errors
                                                    (scan-lists (1+ (point))
                                                                1 0))))
                                (goto-char after))))
              ((looking-at modifier) (goto-char (match-end 0)))
              (t (setq continue nil))))
      (and (< (point) end)
           (looking-at-p (regexp-opt nael-fold-keywords 'symbols))
           (point)))))

(defun nael-fold--lexical-body (start end)
  "Return where the body of the declaration from START to END starts.
That is after the first `:=', or at the first `|' that begins a line,
outside of brackets, comments and strings.  Return nil if there is no
such place."
  (save-excursion
    (let ((depth (car (syntax-ppss start)))
          (body nil))
      (goto-char start)
      (while (and (not body)
                  (re-search-forward ":=\\|^[ \t]*|" end t))
        (let* ((match (match-beginning 0))
               (ppss (save-excursion (syntax-ppss match))))
          (unless (or (nth 8 ppss) (> (car ppss) depth))
            (setq body (if (eq (char-after match) ?:)
                           (match-end 0)
                         (1- (match-end 0)))))))
      body)))

(defun nael-fold--symbol-block (span)
  "Return the block of the declaration of SPAN, (BEG . END), or nil.
The declaration is parsed by its own parser; if that fails, it is
examined lexically."
  (pcase-let* ((`(,beg . ,end) span)
               (root (treesit-parser-root-node (nael-fold--parser beg end)))
               (kind (treesit-search-subtree root #'nael-fold--kind-node-p
                                             nil nil 3)))
    (if-let* ((clean (nael-fold--clean-p kind)))
        (nael-fold--make-block (treesit-node-start clean)
                               (nael-fold--body-start clean) end)
      (when-let* ((start (if kind (treesit-node-start kind)
                           (nael-fold--lexical-keyword beg end))))
        (nael-fold--make-block start (nael-fold--lexical-body start end)
                               end)))))

(defun nael-fold--tree-block (kind)
  "Return the block of KIND, a node of the buffer's tree, or nil.
Only declarations that parsed without error have one."
  (when-let* ((clean (nael-fold--clean-p kind)))
    (nael-fold--make-block (treesit-node-start clean)
                           (nael-fold--body-start clean)
                           (treesit-node-end clean))))

;;;; State

(defun nael-fold--state ()
  "Return (SPANS SYMBOL-BLOCKS TREE-BLOCKS) for the buffer as it is.
SPANS is a vector of the extents (BEG . END) of the declarations that
the server reported, as positions, sorted.  SYMBOL-BLOCKS and
TREE-BLOCKS are tables from the start of a span, and from the start of
a node of the buffer's tree, to its block or nil.  They are made anew
when the text or the symbols change; the parsers are pruned when the
symbols do."
  (let ((key (list (buffer-chars-modified-tick) nael-fold--symbols
                   nael-fold-node-types nael-fold-keywords)))
    (unless (and nael-fold--cache
                 (cl-every #'eql key (car nael-fold--cache)))
      (let ((spans (vconcat (mapcar (lambda (span)
                                      (cons (marker-position (car span))
                                            (marker-position (cdr span))))
                                    nael-fold--symbols))))
        (unless (eq nael-fold--symbols nael-fold--pruned-symbols)
          (setq nael-fold--pruned-symbols nael-fold--symbols)
          (nael-fold--prune spans))
        (setq nael-fold--cache
              (list key spans (make-hash-table) (make-hash-table)))))
    (cdr nael-fold--cache)))

(defun nael-fold--span-index (spans pos)
  "Return the index of the last span of SPANS that starts at or before POS.
Return -1 if there is none."
  (let ((lo 0) (hi (length spans)))
    ;; The first span that starts after POS is in [LO, HI].
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (car (aref spans mid)) pos)
            (setq lo (1+ mid))
          (setq hi mid))))
    (1- lo)))

(defun nael-fold--span-at (spans pos)
  "Return the span of SPANS that POS is in or at the end of, or nil."
  (let ((index (nael-fold--span-index spans pos)))
    (and (>= index 0)
         (<= pos (cdr (aref spans index)))
         (aref spans index))))

(defmacro nael-fold--with-state (vars &rest body)
  "Bind VARS to the elements of `nael-fold--state' and run BODY.
The buffer is widened and the match data saved meanwhile."
  (declare (indent 1) (debug t))
  `(save-restriction
     (widen)
     (save-match-data
       (pcase-let ((,vars (nael-fold--state)))
         ,@body))))

(defun nael-fold--cached (table key compute)
  "Return the value of KEY in TABLE; if there is none, store that of COMPUTE."
  (pcase (gethash key table :none)
    (:none (puthash key (funcall compute) table))
    (value value)))

(defun nael-fold--span-block (span blocks)
  "Return the block of SPAN, cached in BLOCKS."
  (nael-fold--cached blocks (car span)
                     (lambda () (nael-fold--symbol-block span))))

(defun nael-fold--tree-kind-at (pos spans)
  "Return the declaration node of the buffer's tree around POS, or nil.
Declarations that start in a span of SPANS do not count."
  (when-let* ((parser (nael-fold--primary-parser))
              (leaf (treesit-node-at pos parser))
              (kind (treesit-parent-until leaf #'nael-fold--kind-node-p t)))
    (and (not (nael-fold--span-at spans (treesit-node-start kind)))
         kind)))

(defun nael-fold--node-block (kind blocks)
  "Return the block of KIND, a node of the buffer's tree, cached in BLOCKS."
  (nael-fold--cached blocks (treesit-node-start kind)
                     (lambda () (nael-fold--tree-block kind))))

(defun nael-fold--block-at (pos)
  "Return the block whose declaration's keyword is at POS, or nil."
  (nael-fold--with-state `(,spans ,symbol-blocks ,tree-blocks)
    (if-let* ((span (nael-fold--span-at spans pos)))
        (let ((block (nael-fold--span-block span symbol-blocks)))
          (and block (= (car block) pos) block))
      (when-let* ((kind (nael-fold--tree-kind-at pos spans))
                  ((= (treesit-node-start kind) pos)))
        (nael-fold--node-block kind tree-blocks)))))

(defun nael-fold--block-around (pos)
  "Return the block whose declaration POS is in, up to its end, or nil."
  (nael-fold--with-state `(,spans ,symbol-blocks ,tree-blocks)
    (let ((block
           (if-let* ((span (nael-fold--span-at spans pos)))
               (nael-fold--span-block span symbol-blocks)
             (when-let* ((kind (nael-fold--tree-kind-at pos spans)))
               (nael-fold--node-block kind tree-blocks)))))
      (and block (<= pos (nth 2 block)) block))))

(defun nael-fold--next-span-block (spans blocks from bound)
  "Return the first block of SPANS that starts from FROM to before BOUND."
  (let ((index (max 0 (nael-fold--span-index spans from)))
        (found nil))
    (while (and (not found)
                (< index (length spans))
                (< (car (aref spans index)) bound))
      (when-let* ((block (nael-fold--span-block (aref spans index) blocks))
                  ((<= from (car block)))
                  ((< (car block) bound)))
        (setq found block))
      (setq index (1+ index)))
    found))

(defun nael-fold--next-tree-block (spans blocks from bound)
  "Return the first block of the buffer's tree from FROM to before BOUND.
Declarations that start in a span of SPANS do not count."
  (when-let* ((parser (nael-fold--primary-parser)))
    (let ((kinds (sort (cl-remove-if-not
                        (lambda (node)
                          (let ((start (treesit-node-start node)))
                            (and (<= from start) (< start bound)
                                 (nael-fold--kind-node-p node)
                                 (not (nael-fold--span-at spans start)))))
                        (treesit-query-capture
                         parser '((declaration (_) @kind)) from bound t))
                       (lambda (a b) (< (treesit-node-start a)
                                        (treesit-node-start b))))))
      (cl-some (lambda (kind) (nael-fold--node-block kind blocks)) kinds))))

(defun nael-fold--next-block (from bound)
  "Return the first block that starts from FROM to before BOUND, or nil."
  (nael-fold--with-state `(,spans ,symbol-blocks ,tree-blocks)
    (let ((a (nael-fold--next-span-block spans symbol-blocks from bound))
          (b (nael-fold--next-tree-block spans tree-blocks from bound)))
      (if (and a b)
          (if (< (car a) (car b)) a b)
        (or a b)))))

;;;; Hideshow

(defun nael-fold--looking-at-block-start-p ()
  "Return non-nil if a block starts at point; set the match data.
The match ends where the text to hide begins.  This is the
`hs-looking-at-block-start-predicate' of Nael."
  (when-let* ((block (nael-fold--block-at (point))))
    (set-match-data (list (nth 0 block) (nth 1 block)))
    t))

(defun nael-fold--forward-block (&optional _arg)
  "Move point from the start of a block to the end of its text to hide.
This is the `hs-forward-sexp-function' of Nael."
  (if-let* ((block (nael-fold--block-at (point))))
      (goto-char (nth 2 block))
    (signal 'scan-error
            (list "No foldable declaration here" (point) (point)))))

(defun nael-fold--find-block-beginning ()
  "Move point to the start of the block that point is in, if any.
Return point if there is one, nil otherwise.  This is the
`hs-find-block-beginning-function' of Nael."
  (when-let* ((block (nael-fold--block-around (point))))
    (goto-char (car block))))

(defun nael-fold--next-comment (bound)
  "Return (BEG . END) of the next comment before BOUND, or nil.
END is where tree-sitter's hideshow leaves point."
  (save-excursion
    (save-match-data
      (let ((hs-treesit-things (lambda (_node) nil)))
        (when (treesit-hs-find-next-block nil bound t)
          (cons (match-beginning 0) (point)))))))

(defun nael-fold--find-next-block (_regexp bound comments)
  "Move point past the start of the next block before BOUND.
If COMMENTS is non-nil, comments count as blocks too.  Set the match
data to the start of the block, and return non-nil if there is one.
This is the `hs-find-next-block-function' of Nael."
  (let* ((block (nael-fold--next-block (point) bound))
         (comment (and comments (nael-fold--next-comment bound))))
    (cond
     ((and comment (or (null block) (< (car comment) (car block))))
      (goto-char (cdr comment))
      (set-match-data (list (car comment) (cdr comment) nil nil
                            (car comment) (cdr comment)))
      t)
     (block
      (goto-char (1+ (car block)))
      (set-match-data (list (car block) (1+ (car block))))
      t))))

(defconst nael-fold--hideshow-settings
  '((hs-block-start-regexp . nil)
    (hs-block-start-mdata-select . 0)
    (hs-block-end-regexp . nil)
    (hs-forward-sexp-function . nael-fold--forward-block)
    (hs-adjust-block-beginning-function . identity)
    (hs-adjust-block-end-function . nil)
    (hs-find-block-beginning-function . nael-fold--find-block-beginning)
    (hs-find-next-block-function . nael-fold--find-next-block)
    (hs-looking-at-block-start-predicate
     . nael-fold--looking-at-block-start-p))
  "The variables of hideshow that Nael sets, and their values.")

(defun nael-fold--install ()
  "Set the variables of hideshow to Nael's functions."
  (unless nael-fold--saved-settings
    (setq nael-fold--saved-settings
          (mapcar (lambda (setting)
                    (let ((var (car setting)))
                      (cons var (cons (local-variable-p var)
                                      (symbol-value var)))))
                  nael-fold--hideshow-settings)))
  (pcase-dolist (`(,var . ,value) nael-fold--hideshow-settings)
    (set (make-local-variable var) value)))

(defun nael-fold--uninstall ()
  "Give the variables of hideshow the values they had before Nael's."
  (pcase-dolist (`(,var ,local . ,value) nael-fold--saved-settings)
    (if local
        (set (make-local-variable var) value)
      (kill-local-variable var)))
  (setq nael-fold--saved-settings nil))

;;;###autoload
(defun nael-fold-setup-hideshow ()
  "Make `hs-minor-mode' fold the bodies of declarations in this buffer.
Meant for `hs-minor-mode-hook', which `nael-mode' adds it to locally.
When `hs-minor-mode' is turned on, request the document symbols from
the Lean server, if any; when it is turned off, forget them, delete
the parsers and restore the variables of hideshow.  Do nothing unless
`nael-fold-hideshow' is non-nil and the buffer has a Lean parse tree."
  (nael-fold--reset)
  (nael-fold--uninstall)
  (when (and (bound-and-true-p hs-minor-mode)
             nael-fold-hideshow
             (nael-fold--primary-parser))
    (nael-fold--install)
    (nael-fold--request)))

(provide 'nael-fold)

;;; nael-fold.el ends here
