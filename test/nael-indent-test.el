;;; nael-indent-test.el --- Tests of indentation  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; `nael-indent-line': the first TAB indents as `nael-indent-rules'
;; say, and repeated ones cycle through the columns of the enclosing
;; blocks.  The rules apply to the tree of each command alone, align
;; the elements of a block, and leave alone the lines that Lean has
;; accepted, as `nael-checked' tells from progress reports and
;; diagnostics that the tests make up.  The tests need the Lean grammar
;; and are skipped without it.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nael)
(require 'nael-checked)
(require 'nael-progress)

(defmacro nael-indent-test-with (text &rest body)
  "Run BODY in a `nael-mode' buffer with TEXT.
Point is where the `@' in TEXT was; the `@' itself is deleted."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (treesit-ready-p 'lean t))
     (with-temp-buffer
       (let ((nael-prepare-eglot nil) (nael-prepare-lsp nil)
             (nael-prepare-infoview nil) (nael-input-method nil)
             (last-command nil))
         (insert ,text)
         (nael-mode)
         (goto-char (point-min))
         (search-forward "@")
         (delete-char -1)
         ,@body))))

(defun nael-indent-test-tabs (n)
  "Press TAB N times in a row; return the indentation after each press."
  (let ((columns nil))
    (dotimes (_ n)
      (let ((this-command 'indent-for-tab-command))
        (indent-for-tab-command)
        (push (current-indentation) columns)
        (setq last-command this-command)))
    (nreverse columns)))

(ert-deftest nael-indent-test-setup ()
  (nael-indent-test-with "@"
    (should (eq indent-line-function #'nael-indent-line))))

(ert-deftest nael-indent-test-cycle-after-bullet ()
  "After a focused goal: its column, the bullet's, then column 0."
  (nael-indent-test-with
      "theorem t : p ∧ q := by\n  constructor\n  · exact hp\n@\n"
    (should (equal (nael-indent-test-tabs 5) '(2 4 0 2 4)))))

(ert-deftest nael-indent-test-cycle-after-nested-block ()
  (nael-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (should (equal (nael-indent-test-tabs 4) '(4 2 0 4)))))

(ert-deftest nael-indent-test-cycle-after-opener-after-bullet ()
  "A block opened after a `·' goes deeper than the tactic after it."
  (nael-indent-test-with
      "theorem t : p := by\n  · have h : p := by\n@\n"
    (should (memql 6 (nael-indent-test-tabs 5)))))

(ert-deftest nael-indent-test-cycle-do-block ()
  (nael-indent-test-with
      "def f : IO Unit := do\n  for x in xs do\n    IO.println x\n@\n"
    (should (equal (nael-indent-test-tabs 4) '(4 2 0 4)))))

(ert-deftest nael-indent-test-cycle-existing-line ()
  "A line with text cycles too, and point stays on its text."
  (nael-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@  exact h\n"
    (should (equal (nael-indent-test-tabs 4) '(2 4 0 2)))
    (should (looking-at-p "exact h"))))

(ert-deftest nael-indent-test-cycle-skips-comments ()
  "Lines in a block comment do not open a level."
  (nael-indent-test-with
      "theorem t : p := by\n  /- foo\n        bar -/\n  exact hp\n@\n"
    (should (equal (nael-indent-test-tabs 3) '(2 0 2)))))

(ert-deftest nael-indent-test-edit-restarts ()
  "An edit between two TABs starts the cycle over."
  (nael-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (should (equal (nael-indent-test-tabs 2) '(4 2)))
    (insert "x")
    (delete-char -1)
    (should (equal (nael-indent-test-tabs 1) '(4)))))

(ert-deftest nael-indent-test-other-command-does-not-cycle ()
  "Only `nael-indent-cycle-commands' cycle; others indent afresh."
  (nael-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (let ((this-command 'newline-and-indent)
          (last-command 'newline-and-indent))
      (indent-according-to-mode)
      (indent-according-to-mode)
      (should (= (current-indentation) 4)))))

(ert-deftest nael-indent-test-cycle-off ()
  (nael-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (let ((nael-indent-cycle nil))
      (should (equal (nael-indent-test-tabs 3) '(4 4 4))))))

;;;; Commands

(ert-deftest nael-indent-test-command-bounds ()
  "A command takes its doc comment, attributes and clauses along."
  (nael-indent-test-with
      "@-- A comment.
/-- Doc. -/
@[simp]
def f : Nat → Nat
| 0 => 0
| n + 1 => n
deriving Repr
-- A trailing comment.

theorem t : True := trivial
/-! Module doc. -/
end Foo
"
    (cl-flet ((bol (string) (save-excursion
                              (goto-char (point-min))
                              (search-forward string)
                              (line-beginning-position))))
      (should (equal (nael--command-bounds (point-min))
                     (cons (point-min) (bol "/--"))))
      (dolist (line '("/--" "@[simp]" "def" "| n" "deriving" "trailing"))
        (should (equal (nael--command-bounds (bol line))
                       (cons (bol "/--") (bol "theorem")))))
      (dolist (line '("theorem" "/-!"))
        (should (equal (nael--command-bounds (bol line))
                       (cons (bol "theorem") (bol "end")))))
      (should (equal (nael--command-bounds (bol "end"))
                     (cons (bol "end") (point-max)))))))

(ert-deftest nael-indent-test-command-isolation ()
  "A misparsed command does not keep the next one from indenting."
  ;; The `@' that marks point comes first, since the text has another.
  (nael-indent-test-with
      "@def zipWithM (f : α → β → m γ) (as : List α) (bs : List β) : m (List γ) :=
  let rec @[specialize] loop
    | a::as, b::bs, acc => do loop as bs (acc.push (← f a b))
    | _, _, acc => pure acc.toList
  loop as bs #[]

def filterAuxM (f : α → m Bool) : List α → List α → m (List α)
  | [],     acc => pure acc
  | h :: t, acc => do
    let b ← f h
    filterAuxM f t (cond b (h :: acc) acc)
"
    (search-forward "let b")
    ;; The buffer's own tree gets the line wrong, by leaving it alone
    ;; or by indenting it elsewhere.
    (let* ((bol (save-excursion (back-to-indentation) (point)))
           (node (treesit--indent-largest-node-at bol))
           (parent (if node (treesit-node-parent node)
                     (treesit-node-on bol bol))))
      (pcase (treesit-simple-indent node parent bol)
        (`(,anchor . ,(and offset (pred integerp)))
         (should-not (= (+ (save-excursion (goto-char anchor)
                                           (current-column))
                           offset)
                        4)))))
    (should (= (nael--indent-computed) 4))
    ;; The parser of the command is not one that font-lock sees.
    (should (equal (treesit-parser-list) (list treesit-primary-parser)))))

;;;; Blocks

(ert-deftest nael-indent-test-block-elements-align ()
  "Later elements of a block take the column of an earlier one."
  (nael-indent-test-with
      "theorem find?_some : ∀ {l}, find? p l = some a → p a
  | b :: l, H => by
    by_cases h : p b <;> simp [find?, h] at H
    · exact H ▸ h
@    · exact find?_some H
"
    (should (= (nael--indent-computed) 4))))

(defun nael-indent-test-first-element (text)
  "Return the columns of the line after the first that ends in `by'/`do'.
That is (HAVE COMPUTED): the column it has in TEXT, which is in Lean
style already, and the one that Nael computes for it."
  (with-temp-buffer
    (let ((nael-prepare-eglot nil) (nael-prepare-lsp nil)
          (nael-prepare-infoview nil) (nael-input-method nil))
      (insert text)
      (nael-mode)
      (goto-char (point-min))
      (re-search-forward (rx (or "by" "do") (* blank) eol))
      (forward-line 1)
      (list (current-indentation) (nael--indent-computed)))))

(ert-deftest nael-indent-test-block-first-element ()
  "The first element of a block indents from the line that opens it.
Unless that line has ended before the block, as a wrapped signature
does, when it indents from the statement around it."
  (skip-unless (treesit-ready-p 'lean t))
  (dolist (text
           '(;; From a body line.
             "theorem t (h : a = b) : b = a :=
  foo h <| bar <| by
    simp at h
"
             "theorem t : @map = @mapTR :=
  funext fun α => funext fun β => by
    simp [mapTR]
"
             ;; From the `else' of an `if', not from the `if'.
             "theorem t : x = y :=
  fun n =>
    if h : n < 2 then by
      simp_all
    else by
      omega
"
             ;; From a line of a signature that contains the block.
             "theorem t {f : Fin (n + 1) → m α} :
    ofFnM f = (do
      let a ← f 0
      pure a) := by
  simp
"
             ;; From the statement, when the signature ends before it.
             "theorem t (n : Nat) :
    0 < n + 1 := by
  omega
"
             "theorem t (h : l₁.length = i) :
    l[i] = a := Option.some.inj <| by
  rw [h]
"
             ;; From the tactic after a `·'.
             "theorem t : p ∧ q := by
  constructor
  · have : p := by
      exact hp
    exact this
  · exact hq
"
             ;; From a `do' after `=>'.
             "def f : List Nat → IO Unit
  | [] => pure ()
  | x :: xs => do
    IO.println x
    f xs
"
             "def liftMetaTactic (tactic : MVarId → MetaM (List MVarId)) : TacticM Unit :=
  liftMetaTacticAux fun mvarId => do
    let gs ← tactic mvarId
    pure gs
"))
    (pcase-let ((`(,have ,computed) (nael-indent-test-first-element text)))
      (should (equal (list text computed) (list text have))))))

;;;; Protection

(defun nael-indent-test-accept (&rest errors)
  "Pretend that the Lean server has processed the buffer.
ERRORS are the zero-based numbers of the lines with an error."
  (nael-progress-update (current-buffer) nil)
  (nael-checked--on-publish
   (current-buffer)
   (mapcar (lambda (line)
             (list :severity 1 :message "error"
                   :range (list :start (list :line line :character 0)
                                :end (list :line line :character 1))))
           errors)))

(defconst nael-indent-test-odd
  "theorem t : p := by\n   exact hp\n"
  "A proof that Lean accepts in a column that Nael would not choose.")

(defun nael-indent-test-region ()
  "Indent the buffer as `indent-region' does; return its second line's column."
  (let ((this-command 'indent-region))
    (indent-region (point-min) (point-max)))
  (save-excursion (goto-char (point-min)) (forward-line 1)
                  (current-indentation)))

(ert-deftest nael-indent-test-protect-unprocessed ()
  "Without a report from the server, nothing is protected."
  (nael-indent-test-with (concat "@" nael-indent-test-odd)
    (should (= (nael-indent-test-region) 2))))

(ert-deftest nael-indent-test-protect-accepted ()
  "Code that Lean accepted keeps its columns."
  (nael-indent-test-with (concat "@" nael-indent-test-odd)
    (nael-indent-test-accept)
    (should (= (nael-indent-test-region) 3))
    ;; Electric indentation of the line leaves it alone too.
    (forward-line 1)
    (let ((this-command 'newline))
      (indent-according-to-mode))
    (should (= (current-indentation) 3))))

(ert-deftest nael-indent-test-protect-not-on-error ()
  "A command with an error is indented as usual."
  (nael-indent-test-with (concat "@" nael-indent-test-odd)
    (nael-indent-test-accept 1)
    (should (= (nael-indent-test-region) 2))))

(ert-deftest nael-indent-test-protect-not-after-edit ()
  "A line after an edit that the server has not seen is indented as usual.
Lines before the edit stay protected until then."
  (nael-indent-test-with (concat "@" nael-indent-test-odd "   foo\n")
    (nael-indent-test-accept)
    (goto-char (point-max))
    (insert "x")
    (let ((this-command 'indent-region))
      (indent-region (point-min) (point-max)))
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 3))
    (forward-line 1)
    (should (= (current-indentation) 3))
    ;; An edit before the lines lifts the protection, until the server
    ;; reports again.
    (goto-char (point-min))
    (insert " ")
    (delete-char -1)
    (should (= (nael-indent-test-region) 2))))

(ert-deftest nael-indent-test-protect-not-for-tab ()
  "An explicit TAB indents a protected line anyway."
  (nael-indent-test-with (concat nael-indent-test-odd "@")
    (nael-indent-test-accept)
    (forward-line -1)
    (should (equal (nael-indent-test-tabs 1) '(2)))))

(ert-deftest nael-indent-test-protect-off ()
  (nael-indent-test-with (concat "@" nael-indent-test-odd)
    (nael-indent-test-accept)
    (let ((nael-indent-keep-checked nil))
      (should (= (nael-indent-test-region) 2)))))

(provide 'nael-indent-test)

;;; nael-indent-test.el ends here
