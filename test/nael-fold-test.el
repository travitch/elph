;;; nael-fold-test.el --- Tests of folding theorem bodies  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The blocks of `nael-fold', with and without the server's document
;; symbols, and `hs-minor-mode' with them, against the fake transport
;; of `nael-test-helper'.  The tests need the Lean grammar and are
;; skipped without it.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'hideshow)
(require 'nael)
(require 'nael-fold)

(defmacro nael-fold-test-with (text &rest body)
  "Run BODY in a `nael-mode' buffer with TEXT that the fake server serves.
Point is at the beginning of the buffer."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (treesit-ready-p 'lean t))
     (nael-rpc-test-with-source
       (let ((nael-prepare-eglot nil) (nael-prepare-lsp nil)
             (nael-prepare-infoview nil) (nael-prepare-abbrev nil))
         (insert ,text)
         (nael-mode)
         (goto-char (point-min))
         ,@body))))

(defun nael-fold-test-pos (string &optional n)
  "Return the start of the Nth (default first) occurrence of STRING."
  (save-excursion
    (goto-char (point-min))
    (search-forward string nil nil (or n 1))
    (match-beginning 0)))

(defun nael-fold-test-lsp-position (pos)
  "Return POS as an LSP position; the text must be in the BMP."
  (save-excursion
    (goto-char pos)
    (list :line (1- (line-number-at-pos)) :character (- pos (pos-bol)))))

(defun nael-fold-test-symbol (from to &optional kind children)
  "Return a DocumentSymbol from the first FROM to the end of TO after it.
KIND defaults to that of declarations; CHILDREN are its children."
  (let* ((beg (nael-fold-test-pos from))
         (end (save-excursion (goto-char beg) (search-forward to) (point))))
    (list :name from
          :kind (or kind 6)
          :range (list :start (nael-fold-test-lsp-position beg)
                       :end (nael-fold-test-lsp-position end))
          :selectionRange (list :start (nael-fold-test-lsp-position beg)
                                :end (nael-fold-test-lsp-position beg))
          :children (vconcat children))))

(defun nael-fold-test-requests ()
  "Return how many document symbol requests were sent."
  (cl-count '(request "textDocument/documentSymbol") nael-rpc-test-log
            :test #'equal))

(defun nael-fold-test-answer (&rest symbols)
  "Answer the pending document symbol request with SYMBOLS."
  (nael-rpc-test-answer "textDocument/documentSymbol" (vconcat symbols)))

(defun nael-fold-test-hidden ()
  "Return the texts that hideshow hides, in order."
  (mapcar (lambda (ov)
            (buffer-substring-no-properties (overlay-start ov)
                                            (overlay-end ov)))
          (sort (cl-remove-if-not
                 (lambda (ov) (eq (overlay-get ov 'invisible) 'hs))
                 (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defun nael-fold-test-hide-all ()
  "Show everything, then hide all blocks; return the hidden texts."
  (hs-show-all)
  (hs-hide-all)
  (nael-fold-test-hidden))

(defconst nael-fold-test-broken
  (concat "namespace N\n"
          "\n"
          "theorem a (n : Nat) : n = n := by\n"
          "  simp [foo\n"
          "\n"
          "theorem b : 1 = 1 := by\n"
          "  rfl\n"
          "\n"
          "def c : Nat := by\n"
          "  exact 1\n"
          "\n"
          "end N\n")
  "A file whose first proof makes tree-sitter misparse the rest.")

(defun nael-fold-test-broken-symbols ()
  "Return the document symbols of `nael-fold-test-broken'."
  (nael-fold-test-symbol
   "namespace" "end N" 3
   (list (nael-fold-test-symbol "theorem a" "simp [foo")
         (nael-fold-test-symbol "theorem b" "rfl")
         (nael-fold-test-symbol "def c" "exact 1"))))

(ert-deftest nael-fold-test-isolation ()
  "A misparse in one theorem does not keep the next one from folding."
  (nael-fold-test-with nael-fold-test-broken
    (hs-minor-mode 1)
    (should (equal (nael-rpc-test-pending-methods)
                   '("textDocument/documentSymbol")))
    ;; The buffer's tree loses `b' in the error of `a'.
    (should (equal (nael-fold-test-hide-all) nil))
    (nael-fold-test-answer (nael-fold-test-broken-symbols))
    (should (= (length nael-fold--symbols) 3))
    ;; `a' is examined lexically, and `def' is not folded.
    (should (equal (nael-fold-test-hide-all)
                   '("\n  simp [foo" "\n  rfl")))
    ;; Each declaration has a parser of its own, which font-lock does
    ;; not see.
    (should (= (length nael-fold--overlays) 3))
    (should (equal (treesit-parser-list) (list treesit-primary-parser)))))

(ert-deftest nael-fold-test-signature ()
  "The signature stays visible however the body begins."
  (let ((text (concat "/-- Doc. -/\n"
                      "@[simp] private theorem a {n : Nat}\n"
                      "    (h : n = n) : n = n := by\n"
                      "  exact h\n"
                      "\n"
                      "lemma b : 1 = 1 :=\n"
                      "  rfl\n"
                      "\n"
                      "theorem c : ∀ n : Nat, n = n\n"
                      "  | 0 => rfl\n"
                      "  | n+1 => rfl\n"))
        (hidden '("\n  exact h" "\n  rfl" "\n  | 0 => rfl\n  | n+1 => rfl")))
    (nael-fold-test-with text
      (hs-minor-mode 1)
      ;; From the buffer's tree.
      (should (equal (nael-fold-test-hide-all) hidden))
      ;; From the declarations' own parsers.
      (nael-fold-test-answer (nael-fold-test-symbol "/-- Doc" "exact h")
                             (nael-fold-test-symbol "lemma" "rfl")
                             (nael-fold-test-symbol "theorem c" "n+1 => rfl"))
      (should (equal (nael-fold-test-hide-all) hidden))
      ;; The block starts at the keyword, after the doc and modifiers.
      (should (equal (car (nael-fold--block-at (nael-fold-test-pos "theorem a")))
                     (nael-fold-test-pos "theorem a"))))))

(ert-deftest nael-fold-test-lexical ()
  "A declaration that fails to parse even alone is examined lexically."
  (nael-fold-test-with
      (concat "/-- Doc with := in it. -/\n"
              "@[simp, grind =] protected theorem a (x : Nat := 1) :\n"
              "    x = x := by\n"
              "  simp [foo\n"
              "\n"
              "/-- Not folded. -/\n"
              "noncomputable def d : Nat := by\n"
              "  simp [foo\n")
    (hs-minor-mode 1)
    (nael-fold-test-answer (nael-fold-test-symbol "/-- Doc" "simp [foo")
                           (nael-fold-test-symbol "/-- Not" "simp [foo"))
    (let ((start (nael-fold-test-pos "theorem a")))
      (should (equal (nael-fold--block-at start)
                     (list start
                           (+ (nael-fold-test-pos ":= by") 5)
                           (+ (nael-fold-test-pos "simp [foo") 9)))))
    (should (equal (nael-fold-test-hide-all) '("\n  simp [foo")))))

(ert-deftest nael-fold-test-commands ()
  "Hideshow's commands find the block around point."
  (nael-fold-test-with nael-fold-test-broken
    (hs-minor-mode 1)
    (nael-fold-test-answer (nael-fold-test-broken-symbols))
    (goto-char (nael-fold-test-pos "rfl"))
    (hs-hide-block)
    (should (equal (nael-fold-test-hidden) '("\n  rfl")))
    (hs-show-all)
    (goto-char (nael-fold-test-pos "exact 1"))
    (hs-hide-block)
    (should (equal (nael-fold-test-hidden) nil))))

(ert-deftest nael-fold-test-requests ()
  "Symbols are requested when the server is done, and stale ones dropped."
  (nael-fold-test-with nael-fold-test-broken
    (hs-minor-mode 1)
    (should (= (nael-fold-test-requests) 1))
    ;; An answer about older text is dropped.
    (insert " ")
    (nael-fold-test-answer (nael-fold-test-broken-symbols))
    (should (null nael-fold--symbols))
    ;; The server is done with the current text: ask again, once.
    (nael-progress-update (current-buffer) nil)
    (nael-progress-update (current-buffer) nil)
    (should (= (nael-fold-test-requests) 2))
    (nael-fold-test-answer (nael-fold-test-broken-symbols))
    (should (= (length nael-fold--symbols) 3))
    ;; Not again for the same text.
    (nael-progress-update (current-buffer) nil)
    (should (= (nael-fold-test-requests) 2))
    ;; Not while the server is still at work.
    (insert " ")
    (nael-progress-update (current-buffer)
                          '(((0 . 0) (1 . 0) processing)))
    (should (= (nael-fold-test-requests) 2))
    ;; A restart forgets the symbols.
    (run-hook-with-args 'nael-restart-file-functions (current-buffer))
    (should (null nael-fold--symbols))
    ;; Turning hideshow off forgets everything.
    (nael-progress-update (current-buffer) nil)
    (should (= (nael-fold-test-requests) 3))
    (hs-minor-mode -1)
    (should (null nael-fold--inflight))
    (should (equal (nael-rpc-test-pending-methods) nil))))

(ert-deftest nael-fold-test-edits ()
  "Extents and parsers follow edits until the next answer."
  (nael-fold-test-with nael-fold-test-broken
    (hs-minor-mode 1)
    (nael-fold-test-answer (nael-fold-test-broken-symbols))
    (should (nael-fold--block-at (nael-fold-test-pos "theorem b")))
    (should (= (length nael-fold--overlays) 1))
    (goto-char (point-min))
    (insert "-- A comment.\n")
    (let ((b (nael-fold-test-pos "theorem b")))
      (should (equal (nael-fold--block-at b)
                     (list b (nael-fold-test-pos "\n  rfl")
                           (+ (nael-fold-test-pos "rfl") 3))))
      ;; The parser of `b' moved along: no new one.
      (should (= (length nael-fold--overlays) 1))
      (should (equal (treesit-parser-included-ranges
                      (overlay-get (car nael-fold--overlays)
                                   'nael-fold-parser))
                     (list (cons b (+ (nael-fold-test-pos "rfl") 3))))))
    ;; A theorem typed since comes from the buffer's tree.
    (goto-char (point-max))
    (insert "\ntheorem e : 2 = 2 := by\n  rfl\n")
    (should (equal (nael-fold-test-hide-all)
                   '("\n  simp [foo" "\n  rfl" "\n  rfl")))
    ;; New symbols prune the parsers of the declarations that are gone.
    (nael-progress-update (current-buffer) nil)
    (nael-fold-test-answer (nael-fold-test-symbol "theorem b" "rfl"))
    (nael-fold-test-hide-all)
    (should (= (length nael-fold--overlays) 1))))

(ert-deftest nael-fold-test-options ()
  "Other declarations can be folded, or brackets instead."
  (nael-fold-test-with nael-fold-test-broken
    (let ((nael-fold-keywords '("theorem" "def"))
          (nael-fold-node-types '("theorem" "def")))
      (hs-minor-mode 1)
      (nael-fold-test-answer (nael-fold-test-broken-symbols))
      (should (equal (nael-fold-test-hide-all)
                     '("\n  simp [foo" "\n  rfl" "\n  exact 1")))
      (hs-minor-mode -1))
    (let ((nael-fold-hideshow nil))
      (hs-minor-mode 1)
      (should (eq hs-looking-at-block-start-predicate
                  #'treesit-hs-looking-at-block-start-p))
      (should (null nael-fold--inflight))
      (hs-minor-mode -1))))

(provide 'nael-fold-test)

;;; nael-fold-test.el ends here
