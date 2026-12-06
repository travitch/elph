;;; elph-indent-test.el --- Tests of indentation  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; `elph-indent-line': the first TAB indents as `elph-indent-rules'
;; say, and repeated ones cycle through the columns of the enclosing
;; blocks.  The rules apply to the tree of each command alone, align
;; the elements of a block, and leave alone the lines that Lean has
;; accepted, as `elph-checked' tells from progress reports and
;; diagnostics that the tests make up.  The tests need the Lean grammar
;; and are skipped without it.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'elph)
(require 'elph-checked)
(require 'elph-progress)

(defmacro elph-indent-test-with (text &rest body)
  "Run BODY in a `elph-mode' buffer with TEXT.
Point is where the `@' in TEXT was; the `@' itself is deleted."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (treesit-ready-p 'lean t))
     (with-temp-buffer
       (let ((elph-prepare-eglot nil)
             (elph-prepare-infoview nil) (elph-input-method nil)
             (last-command nil))
         (insert ,text)
         (elph-mode)
         (goto-char (point-min))
         (search-forward "@")
         (delete-char -1)
         ,@body))))

(defun elph-indent-test-tabs (n)
  "Press TAB N times in a row; return the indentation after each press."
  (let ((columns nil))
    (dotimes (_ n)
      (let ((this-command 'indent-for-tab-command))
        (indent-for-tab-command)
        (push (current-indentation) columns)
        (setq last-command this-command)))
    (nreverse columns)))

(ert-deftest elph-indent-test-setup ()
  (elph-indent-test-with "@"
    (should (eq indent-line-function #'elph-indent-line))))

(ert-deftest elph-indent-test-cycle-after-bullet ()
  "After a focused goal: its column, the bullet's, then column 0."
  (elph-indent-test-with
      "theorem t : p ∧ q := by\n  constructor\n  · exact hp\n@\n"
    (should (equal (elph-indent-test-tabs 5) '(2 4 0 2 4)))))

(ert-deftest elph-indent-test-cycle-after-nested-block ()
  (elph-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (should (equal (elph-indent-test-tabs 4) '(4 2 0 4)))))

(ert-deftest elph-indent-test-cycle-after-opener-after-bullet ()
  "A block opened after a `·' goes deeper than the tactic after it."
  (elph-indent-test-with
      "theorem t : p := by\n  · have h : p := by\n@\n"
    (should (memql 6 (elph-indent-test-tabs 5)))))

(ert-deftest elph-indent-test-cycle-do-block ()
  (elph-indent-test-with
      "def f : IO Unit := do\n  for x in xs do\n    IO.println x\n@\n"
    (should (equal (elph-indent-test-tabs 4) '(4 2 0 4)))))

(ert-deftest elph-indent-test-cycle-existing-line ()
  "A line with text cycles too, and point stays on its text."
  (elph-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@  exact h\n"
    (should (equal (elph-indent-test-tabs 4) '(2 4 0 2)))
    (should (looking-at-p "exact h"))))

(ert-deftest elph-indent-test-cycle-skips-comments ()
  "Lines in a block comment do not open a level."
  (elph-indent-test-with
      "theorem t : p := by\n  /- foo\n        bar -/\n  exact hp\n@\n"
    (should (equal (elph-indent-test-tabs 3) '(2 0 2)))))

(ert-deftest elph-indent-test-edit-restarts ()
  "An edit between two TABs starts the cycle over."
  (elph-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (should (equal (elph-indent-test-tabs 2) '(4 2)))
    (insert "x")
    (delete-char -1)
    (should (equal (elph-indent-test-tabs 1) '(4)))))

(ert-deftest elph-indent-test-other-command-does-not-cycle ()
  "Only `elph-indent-cycle-commands' cycle; others indent afresh."
  (elph-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (let ((this-command 'newline-and-indent)
          (last-command 'newline-and-indent))
      (indent-according-to-mode)
      (indent-according-to-mode)
      (should (= (current-indentation) 4)))))

(ert-deftest elph-indent-test-cycle-off ()
  (elph-indent-test-with
      "theorem t : p := by\n  have h : p := by\n    exact hp\n@\n"
    (let ((elph-indent-cycle nil))
      (should (equal (elph-indent-test-tabs 3) '(4 4 4))))))

;;;; Commands

(ert-deftest elph-indent-test-command-bounds ()
  "A command takes its doc comment, attributes and clauses along."
  (elph-indent-test-with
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
      (should (equal (elph--command-bounds (point-min))
                     (cons (point-min) (bol "/--"))))
      (dolist (line '("/--" "@[simp]" "def" "| n" "deriving" "trailing"))
        (should (equal (elph--command-bounds (bol line))
                       (cons (bol "/--") (bol "theorem")))))
      (dolist (line '("theorem" "/-!"))
        (should (equal (elph--command-bounds (bol line))
                       (cons (bol "theorem") (bol "end")))))
      (should (equal (elph--command-bounds (bol "end"))
                     (cons (bol "end") (point-max)))))))

(ert-deftest elph-indent-test-command-isolation ()
  "A misparsed command does not keep the next one from indenting."
  ;; The `@' that marks point comes first, since the text has another.
  (elph-indent-test-with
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
    (should (= (elph--indent-computed) 4))
    ;; The parser of the command is not one that font-lock sees.
    (should (equal (treesit-parser-list) (list treesit-primary-parser)))))

;;;; Blocks

(ert-deftest elph-indent-test-block-elements-align ()
  "Later elements of a block take the column of an earlier one."
  (elph-indent-test-with
      "theorem find?_some : ∀ {l}, find? p l = some a → p a
  | b :: l, H => by
    by_cases h : p b <;> simp [find?, h] at H
    · exact H ▸ h
@    · exact find?_some H
"
    (should (= (elph--indent-computed) 4))))

(defun elph-indent-test-first-element (text)
  "Return the columns of the line after the first that ends in `by'/`do'.
That is (HAVE COMPUTED): the column it has in TEXT, which is in Lean
style already, and the one that ELPH computes for it."
  (with-temp-buffer
    (let ((elph-prepare-eglot nil)
          (elph-prepare-infoview nil) (elph-input-method nil))
      (insert text)
      (elph-mode)
      (goto-char (point-min))
      (re-search-forward (rx (or "by" "do") (* blank) eol))
      (forward-line 1)
      (list (current-indentation) (elph--indent-computed)))))

(ert-deftest elph-indent-test-block-first-element ()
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
    (pcase-let ((`(,have ,computed) (elph-indent-test-first-element text)))
      (should (equal (list text computed) (list text have))))))

;;;; Protection

(defun elph-indent-test-accept (&rest errors)
  "Pretend that the Lean server has processed the buffer.
ERRORS are the zero-based numbers of the lines with an error."
  (elph-progress-update (current-buffer) nil)
  (elph-checked--on-publish
   (current-buffer)
   (mapcar (lambda (line)
             (list :severity 1 :message "error"
                   :range (list :start (list :line line :character 0)
                                :end (list :line line :character 1))))
           errors)))

(defconst elph-indent-test-odd
  "theorem t : p := by\n   exact hp\n"
  "A proof that Lean accepts in a column that ELPH would not choose.")

(defun elph-indent-test-region ()
  "Indent the buffer as `indent-region' does; return its second line's column."
  (let ((this-command 'indent-region))
    (indent-region (point-min) (point-max)))
  (save-excursion (goto-char (point-min)) (forward-line 1)
                  (current-indentation)))

(ert-deftest elph-indent-test-protect-unprocessed ()
  "Without a report from the server, nothing is protected."
  (elph-indent-test-with (concat "@" elph-indent-test-odd)
    (should (= (elph-indent-test-region) 2))))

(ert-deftest elph-indent-test-protect-accepted ()
  "Code that Lean accepted keeps its columns."
  (elph-indent-test-with (concat "@" elph-indent-test-odd)
    (elph-indent-test-accept)
    (should (= (elph-indent-test-region) 3))
    ;; Electric indentation of the line leaves it alone too.
    (forward-line 1)
    (let ((this-command 'newline))
      (indent-according-to-mode))
    (should (= (current-indentation) 3))))

(ert-deftest elph-indent-test-protect-not-on-error ()
  "A command with an error is indented as usual."
  (elph-indent-test-with (concat "@" elph-indent-test-odd)
    (elph-indent-test-accept 1)
    (should (= (elph-indent-test-region) 2))))

(ert-deftest elph-indent-test-protect-not-after-edit ()
  "A line after an edit that the server has not seen is indented as usual.
Lines before the edit stay protected until then."
  (elph-indent-test-with (concat "@" elph-indent-test-odd "   foo\n")
    (elph-indent-test-accept)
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
    (should (= (elph-indent-test-region) 2))))

(ert-deftest elph-indent-test-protect-not-for-tab ()
  "An explicit TAB indents a protected line anyway."
  (elph-indent-test-with (concat elph-indent-test-odd "@")
    (elph-indent-test-accept)
    (forward-line -1)
    (should (equal (elph-indent-test-tabs 1) '(2)))))

(ert-deftest elph-indent-test-protect-off ()
  (elph-indent-test-with (concat "@" elph-indent-test-odd)
    (elph-indent-test-accept)
    (let ((elph-indent-keep-checked nil))
      (should (= (elph-indent-test-region) 2)))))

(provide 'elph-indent-test)

;;; elph-indent-test.el ends here
