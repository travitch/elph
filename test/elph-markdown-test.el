;;; elph-markdown-test.el --- Tests of the Markdown of doc comments  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The ranges that the Markdown parsers of doc comments see, which leave
;; out the delimiters and the indentation that Lean strips, and the
;; faces that they give.  The tests need the Lean grammar; those that
;; fontify need the Markdown grammars too, and are skipped without them.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'ert)
(require 'elph)

(defmacro elph-markdown-test-with (text &rest body)
  "Run BODY in a buffer in `elph-mode' with TEXT, fontified.
Skip unless the Lean grammar is installed."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (treesit-ready-p 'lean t))
     (with-temp-buffer
       (let ((elph-prepare-eglot nil)
             (elph-prepare-infoview nil) (elph-input-method nil)
             (treesit-font-lock-level 3))
         (insert ,text)
         (elph-mode)
         (font-lock-mode 1)
         (font-lock-ensure)
         ,@body))))

(defun elph-markdown-test-text ()
  "Return the text of the ranges of the first doc comment, concatenated."
  (let ((node (cdr (car (treesit-query-capture
                         treesit-primary-parser elph-doc-comment-query)))))
    (mapconcat (lambda (range)
                 (buffer-substring-no-properties (car range) (cdr range)))
               (elph-doc-comment-text-ranges node))))

(defun elph-markdown-test-faces (string &optional n)
  "Return the faces at the Nth (default first) occurrence of STRING, a list."
  (save-excursion
    (goto-char (point-min))
    (search-forward string nil nil (or n 1))
    (ensure-list (get-text-property (match-beginning 0) 'face))))

;;;; Ranges

(ert-deftest elph-markdown-test-ranges-delimiters ()
  "The delimiters are left out."
  (elph-markdown-test-with "/-- One line. -/\ndef a := 1\n"
    (should (equal (elph-markdown-test-text) " One line. ")))
  (elph-markdown-test-with "/-! Module.\nDoc. -/\n"
    (should (equal (elph-markdown-test-text) " Module.\nDoc. "))))

(ert-deftest elph-markdown-test-ranges-indentation ()
  "The least indentation of the lines after the first is taken off."
  (elph-markdown-test-with
      (concat "structure S where\n"
              "  /-- A field.\n"
              "\n"
              "      Not code.\n"
              "        Indented by two.\n"
              "    -/\n"
              "  x : Nat\n")
    ;; Blank lines and the line of `-/' do not count.
    ;; The first line loses its space as well.
    (should (equal (elph-markdown-test-text)
                   "A field.\n\nNot code.\n  Indented by two.\n"))))

(ert-deftest elph-markdown-test-ranges-first-line ()
  "The first line loses as much indentation as the others, at most."
  (elph-markdown-test-with
      (concat "/--   Three spaces.\n"
              "  Two. -/\n"
              "def a := 1\n")
    (should (equal (elph-markdown-test-text) " Three spaces.\nTwo. ")))
  (elph-markdown-test-with
      (concat "/--\n"
              "Flush left.\n"
              "    Code. -/\n"
              "def a := 1\n")
    (should (equal (elph-markdown-test-text) "\nFlush left.\n    Code. "))))

;;;; Fontification

(ert-deftest elph-markdown-test-fontify ()
  "Doc comments get the faces of `markdown-ts-mode' over the doc face."
  (elph-markdown-test-with
      (concat "/-- # Title\n"
              "Some *emph* and `code`.\n"
              "```lean\n"
              "def x := 1\n"
              "```\n"
              "-/\n"
              "def a := 1\n"
              "\n"
              "/- Not *doc*. -/\n")
    (skip-unless (elph--doc-comment-markdown-p))
    (should (equal (elph-markdown-test-faces "Title")
                   '(markdown-ts-heading-1 font-lock-doc-face)))
    (should (equal (elph-markdown-test-faces "emph")
                   '(markdown-ts-emphasis font-lock-doc-face)))
    (should (memq 'markdown-ts-delimiter (elph-markdown-test-faces "*")))
    (should (equal (elph-markdown-test-faces "code")
                   '(markdown-ts-code-span font-lock-doc-face)))
    (should (memq 'markdown-ts-code-block
                  (elph-markdown-test-faces "def x")))
    ;; The Lean code around is as usual.
    (should (equal (elph-markdown-test-faces "def a")
                   '(font-lock-keyword-face)))
    ;; Block comments are no doc comments.
    (should (equal (elph-markdown-test-faces "doc")
                   '(font-lock-comment-face)))
    ;; Lean everywhere, as far as anything but font-lock is concerned.
    (should (eq (treesit-language-at (point-min)) 'lean))
    (goto-char (point-min))
    (search-forward "emph")
    (should (equal (treesit-node-type (treesit-node-at (point) 'lean))
                   "doc_comment"))
    ;; Text, even to those who ask the Markdown parsers.
    (should (treesit-node-match-p (treesit-node-at (point)) 'text t))
    (forward-sentence)
    (should (looking-back (regexp-quote "`code`.") (pos-bol)))))

(ert-deftest elph-markdown-test-fontify-indented ()
  "An indented doc comment is no code block."
  (elph-markdown-test-with
      (concat "structure S where\n"
              "  /-- A field.\n"
              "\n"
              "      Some *emph*. -/\n"
              "  x : Nat\n")
    (skip-unless (elph--doc-comment-markdown-p))
    (should (equal (elph-markdown-test-faces "Some")
                   '(font-lock-doc-face)))
    (should (equal (elph-markdown-test-faces "emph")
                   '(markdown-ts-emphasis font-lock-doc-face)))))

(ert-deftest elph-markdown-test-option ()
  "Without `elph-doc-comment-markdown', doc comments get the doc face only."
  (let ((elph-doc-comment-markdown nil))
    (elph-markdown-test-with "/-- Some *emph*. -/\ndef a := 1\n"
      (should-not (treesit-parser-list nil 'markdown t))
      (should (equal (elph-markdown-test-faces "emph")
                     '(font-lock-doc-face))))))

;;; elph-markdown-test.el ends here
