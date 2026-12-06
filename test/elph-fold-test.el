;;; elph-fold-test.el --- Tests of folding theorem bodies  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The blocks of `elph-fold', with and without the server's document
;; symbols, and `hs-minor-mode' with them, against the fake transport
;; of `elph-test-helper'.  The tests need the Lean grammar and are
;; skipped without it.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'hideshow)
(require 'elph)
(require 'elph-fold)

(defmacro elph-fold-test-with (text &rest body)
  "Run BODY in a `elph-mode' buffer with TEXT that the fake server serves.
Point is at the beginning of the buffer."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (treesit-ready-p 'lean t))
     (elph-rpc-test-with-source
       (let ((elph-prepare-eglot nil)
             (elph-prepare-infoview nil) (elph-input-method nil))
         (insert ,text)
         (elph-mode)
         (goto-char (point-min))
         ,@body))))

(defun elph-fold-test-pos (string &optional n)
  "Return the start of the Nth (default first) occurrence of STRING."
  (save-excursion
    (goto-char (point-min))
    (search-forward string nil nil (or n 1))
    (match-beginning 0)))

(defun elph-fold-test-lsp-position (pos)
  "Return POS as an LSP position; the text must be in the BMP."
  (save-excursion
    (goto-char pos)
    (list :line (1- (line-number-at-pos)) :character (- pos (pos-bol)))))

(defun elph-fold-test-symbol (from to &optional kind children)
  "Return a DocumentSymbol from the first FROM to the end of TO after it.
KIND defaults to that of declarations; CHILDREN are its children."
  (let* ((beg (elph-fold-test-pos from))
         (end (save-excursion (goto-char beg) (search-forward to) (point))))
    (list :name from
          :kind (or kind 6)
          :range (list :start (elph-fold-test-lsp-position beg)
                       :end (elph-fold-test-lsp-position end))
          :selectionRange (list :start (elph-fold-test-lsp-position beg)
                                :end (elph-fold-test-lsp-position beg))
          :children (vconcat children))))

(defun elph-fold-test-requests ()
  "Return how many document symbol requests were sent."
  (cl-count '(request "textDocument/documentSymbol") elph-rpc-test-log
            :test #'equal))

(defun elph-fold-test-answer (&rest symbols)
  "Answer the pending document symbol request with SYMBOLS."
  (elph-rpc-test-answer "textDocument/documentSymbol" (vconcat symbols)))

(defun elph-fold-test-hidden ()
  "Return the texts that hideshow hides, in order."
  (mapcar (lambda (ov)
            (buffer-substring-no-properties (overlay-start ov)
                                            (overlay-end ov)))
          (sort (cl-remove-if-not
                 (lambda (ov) (eq (overlay-get ov 'invisible) 'hs))
                 (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defun elph-fold-test-hide-all ()
  "Show everything, then hide all blocks; return the hidden texts."
  (hs-show-all)
  (hs-hide-all)
  (elph-fold-test-hidden))

(defconst elph-fold-test-broken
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

(defun elph-fold-test-broken-symbols ()
  "Return the document symbols of `elph-fold-test-broken'."
  (elph-fold-test-symbol
   "namespace" "end N" 3
   (list (elph-fold-test-symbol "theorem a" "simp [foo")
         (elph-fold-test-symbol "theorem b" "rfl")
         (elph-fold-test-symbol "def c" "exact 1"))))

(ert-deftest elph-fold-test-isolation ()
  "A misparse in one theorem does not keep the next one from folding."
  (elph-fold-test-with elph-fold-test-broken
    (hs-minor-mode 1)
    (should (equal (elph-rpc-test-pending-methods)
                   '("textDocument/documentSymbol")))
    ;; The buffer's tree loses `b' in the error of `a'.
    (should (equal (elph-fold-test-hide-all) nil))
    (elph-fold-test-answer (elph-fold-test-broken-symbols))
    (should (= (length elph-fold--symbols) 3))
    ;; `a' is examined lexically, and `def' is not folded.
    (should (equal (elph-fold-test-hide-all)
                   '("\n  simp [foo" "\n  rfl")))
    ;; Each declaration has a parser of its own, which font-lock does
    ;; not see.
    (should (= (length elph-fold--overlays) 3))
    (should (equal (treesit-parser-list) (list treesit-primary-parser)))))

(ert-deftest elph-fold-test-signature ()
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
    (elph-fold-test-with text
      (hs-minor-mode 1)
      ;; From the buffer's tree.
      (should (equal (elph-fold-test-hide-all) hidden))
      ;; From the declarations' own parsers.
      (elph-fold-test-answer (elph-fold-test-symbol "/-- Doc" "exact h")
                             (elph-fold-test-symbol "lemma" "rfl")
                             (elph-fold-test-symbol "theorem c" "n+1 => rfl"))
      (should (equal (elph-fold-test-hide-all) hidden))
      ;; The block starts at the keyword, after the doc and modifiers.
      (should (equal (car (elph-fold--block-at (elph-fold-test-pos "theorem a")))
                     (elph-fold-test-pos "theorem a"))))))

(ert-deftest elph-fold-test-lexical ()
  "A declaration that fails to parse even alone is examined lexically."
  (elph-fold-test-with
      (concat "/-- Doc with := in it. -/\n"
              "@[simp, grind =] protected theorem a (x : Nat := 1) :\n"
              "    x = x := by\n"
              "  simp [foo\n"
              "\n"
              "/-- Not folded. -/\n"
              "noncomputable def d : Nat := by\n"
              "  simp [foo\n")
    (hs-minor-mode 1)
    (elph-fold-test-answer (elph-fold-test-symbol "/-- Doc" "simp [foo")
                           (elph-fold-test-symbol "/-- Not" "simp [foo"))
    (let ((start (elph-fold-test-pos "theorem a")))
      (should (equal (elph-fold--block-at start)
                     (list start
                           (+ (elph-fold-test-pos ":= by") 5)
                           (+ (elph-fold-test-pos "simp [foo") 9)))))
    (should (equal (elph-fold-test-hide-all) '("\n  simp [foo")))))

(ert-deftest elph-fold-test-commands ()
  "Hideshow's commands find the block around point."
  (elph-fold-test-with elph-fold-test-broken
    (hs-minor-mode 1)
    (elph-fold-test-answer (elph-fold-test-broken-symbols))
    (goto-char (elph-fold-test-pos "rfl"))
    (hs-hide-block)
    (should (equal (elph-fold-test-hidden) '("\n  rfl")))
    (hs-show-all)
    (goto-char (elph-fold-test-pos "exact 1"))
    (hs-hide-block)
    (should (equal (elph-fold-test-hidden) nil))))

(ert-deftest elph-fold-test-requests ()
  "Symbols are requested when the server is done, and stale ones dropped."
  (elph-fold-test-with elph-fold-test-broken
    (hs-minor-mode 1)
    (should (= (elph-fold-test-requests) 1))
    ;; An answer about older text is dropped.
    (insert " ")
    (elph-fold-test-answer (elph-fold-test-broken-symbols))
    (should (null elph-fold--symbols))
    ;; The server is done with the current text: ask again, once.
    (elph-progress-update (current-buffer) nil)
    (elph-progress-update (current-buffer) nil)
    (should (= (elph-fold-test-requests) 2))
    (elph-fold-test-answer (elph-fold-test-broken-symbols))
    (should (= (length elph-fold--symbols) 3))
    ;; Not again for the same text.
    (elph-progress-update (current-buffer) nil)
    (should (= (elph-fold-test-requests) 2))
    ;; Not while the server is still at work.
    (insert " ")
    (elph-progress-update (current-buffer)
                          '(((0 . 0) (1 . 0) processing)))
    (should (= (elph-fold-test-requests) 2))
    ;; A restart forgets the symbols.
    (run-hook-with-args 'elph-restart-file-functions (current-buffer))
    (should (null elph-fold--symbols))
    ;; Turning hideshow off forgets everything.
    (elph-progress-update (current-buffer) nil)
    (should (= (elph-fold-test-requests) 3))
    (hs-minor-mode -1)
    (should (null elph-fold--inflight))
    (should (equal (elph-rpc-test-pending-methods) nil))))

(ert-deftest elph-fold-test-edits ()
  "Extents and parsers follow edits until the next answer."
  (elph-fold-test-with elph-fold-test-broken
    (hs-minor-mode 1)
    (elph-fold-test-answer (elph-fold-test-broken-symbols))
    (should (elph-fold--block-at (elph-fold-test-pos "theorem b")))
    (should (= (length elph-fold--overlays) 1))
    (goto-char (point-min))
    (insert "-- A comment.\n")
    (let ((b (elph-fold-test-pos "theorem b")))
      (should (equal (elph-fold--block-at b)
                     (list b (elph-fold-test-pos "\n  rfl")
                           (+ (elph-fold-test-pos "rfl") 3))))
      ;; The parser of `b' moved along: no new one.
      (should (= (length elph-fold--overlays) 1))
      (should (equal (treesit-parser-included-ranges
                      (overlay-get (car elph-fold--overlays)
                                   'elph-fold-parser))
                     (list (cons b (+ (elph-fold-test-pos "rfl") 3))))))
    ;; A theorem typed since comes from the buffer's tree.
    (goto-char (point-max))
    (insert "\ntheorem e : 2 = 2 := by\n  rfl\n")
    (should (equal (elph-fold-test-hide-all)
                   '("\n  simp [foo" "\n  rfl" "\n  rfl")))
    ;; New symbols prune the parsers of the declarations that are gone.
    (elph-progress-update (current-buffer) nil)
    (elph-fold-test-answer (elph-fold-test-symbol "theorem b" "rfl"))
    (elph-fold-test-hide-all)
    (should (= (length elph-fold--overlays) 1))))

(ert-deftest elph-fold-test-options ()
  "Other declarations can be folded, or brackets instead."
  (elph-fold-test-with elph-fold-test-broken
    (let ((elph-fold-keywords '("theorem" "def"))
          (elph-fold-node-types '("theorem" "def")))
      (hs-minor-mode 1)
      (elph-fold-test-answer (elph-fold-test-broken-symbols))
      (should (equal (elph-fold-test-hide-all)
                     '("\n  simp [foo" "\n  rfl" "\n  exact 1")))
      (hs-minor-mode -1))
    (let ((elph-fold-hideshow nil))
      (hs-minor-mode 1)
      (should (eq hs-looking-at-block-start-predicate
                  #'treesit-hs-looking-at-block-start-p))
      (should (null elph-fold--inflight))
      (hs-minor-mode -1))))

(provide 'elph-fold-test)

;;; elph-fold-test.el ends here
