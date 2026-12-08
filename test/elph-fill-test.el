;;; elph-fill-test.el --- Tests of paragraph filling  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; `elph-fill-paragraph': filling (and unfilling, as `unfill-toggle'
;; does with a huge `fill-column') touches the paragraph of the comment
;; at point only, never the code around it.

;;; Code:

(require 'ert)
(require 'elph)

(defun elph-fill-test (text fill-column)
  "Fill the paragraph at `@' in TEXT with FILL-COLUMN; return the text."
  (with-temp-buffer
    (let ((elph-prepare-eglot nil)
          (elph-prepare-infoview nil) (elph-input-method nil))
      (insert text)
      (elph-mode)
      (goto-char (point-min))
      (search-forward "@")
      (delete-char -1)
      (let ((fill-column fill-column))
        (fill-paragraph))
      (buffer-string))))

(ert-deftest elph-fill-test-unfill-block-comment ()
  (should (equal (elph-fill-test "/- This is a
comment@ over lines.
-/
def foo : Nat :=
  1
" most-positive-fixnum)
                 "/- This is a comment over lines.
-/
def foo : Nat :=
  1
")))

(ert-deftest elph-fill-test-unfill-doc-comment ()
  (should (equal (elph-fill-test "/-- This is a
doc comment@ over lines. -/
def foo : Nat :=
  1
" most-positive-fixnum)
                 "/-- This is a doc comment over lines. -/
def foo : Nat :=
  1
")))

(ert-deftest elph-fill-test-dashes-and-nesting ()
  (should (equal (elph-fill-test "/- outer /- inner -/ This is a
comment@ with -- dashes. -/
def foo := 1
" most-positive-fixnum)
                 "/- outer /- inner -/ This is a comment with -- dashes. -/
def foo := 1
")))

(ert-deftest elph-fill-test-one-paragraph ()
  (should (equal (elph-fill-test "/-
First paragraph
of text@ here.

Second paragraph
stays put.
-/
def foo := 1
" 20)
                 "/-
First paragraph of
text here.

Second paragraph
stays put.
-/
def foo := 1
")))

(ert-deftest elph-fill-test-on-delimiter ()
  (should (equal (elph-fill-test "/@- Start on
the delimiter. -/
def foo := 1
" most-positive-fixnum)
                 "/- Start on the delimiter. -/
def foo := 1
")))

(ert-deftest elph-fill-test-code-untouched ()
  (dolist (text '("def foo : Nat :=@\n  1\n"
                  "def s := \"a @string\n  with -- dashes\"\ndef foo := 1\n"))
    (should (equal (elph-fill-test text most-positive-fixnum)
                   (string-replace "@" "" text)))))

(ert-deftest elph-fill-test-line-comment ()
  (should (equal (elph-fill-test "-- line@ one
-- line two
def foo : Nat :=
  1
" most-positive-fixnum)
                 "-- line one line two
def foo : Nat :=
  1
")))

(provide 'elph-fill-test)
;;; elph-fill-test.el ends here
