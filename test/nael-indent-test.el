;;; nael-indent-test.el --- Tests of cycling the indentation  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; `nael-indent-line': the first TAB indents as `nael-indent-rules'
;; say, and repeated ones cycle through the columns of the enclosing
;; blocks.  The tests need the Lean grammar and are skipped without it.

;;; Code:

(require 'ert)
(require 'nael)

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

(provide 'nael-indent-test)

;;; nael-indent-test.el ends here
