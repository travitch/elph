;;; elph-loogle-results-test.el --- Tests of the buffer of Loogle results  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The buffer of Loogle results (`elph-loogle-mode'): its rendering,
;; navigation, actions on hits (copy, insert, import, documentation,
;; source), its history, and the info-view sources that show the hit
;; at point.  The backend is fake and answers synchronously; no
;; network.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-loogle)
(require 'elph-infoview-lean)

;;;; Fake backend

(defun elph-loogle-results-test-hit (name &optional type module doc)
  "Return a hit named NAME."
  (list :name name :type (or type "(n : ℕ) : ℕ")
        :module (or module "Init.Prelude") :doc doc))

(defconst elph-loogle-results-test-hits
  (list (elph-loogle-results-test-hit "Nat.succ" "(n : ℕ) : ℕ" "Init.Prelude"
                                      "The successor of `n`.")
        (elph-loogle-results-test-hit "Nat.succ_le_iff"
                                      "{m n : ℕ} : m.succ ≤ n ↔ m < n"
                                      "Init.Data.Nat.Basic")
        (elph-loogle-results-test-hit "Nat.lt_succ_self" "(n : ℕ) : n < n.succ"
                                      "Init.Prelude"))
  "Hits of the query \"Nat.succ\".")

(defun elph-loogle-results-test-result (query hits &optional count)
  "Return a successful result of QUERY with HITS, a list."
  (list :query query :hits (vconcat hits)
        :count (or count (length hits))
        :header (format "Found %d declarations mentioning %s."
                        (or count (length hits)) query)
        :error nil :suggestions nil :failure nil))

(defvar elph-loogle-results-test-answers nil
  "Alist of (QUERY . RESULT) that the fake backend answers.")

(defvar elph-loogle-results-test-log nil
  "Queries sent to the fake backend, most recent first.")

(defun elph-loogle-results-test-search (query callback)
  "Answer QUERY at once from `elph-loogle-results-test-answers'."
  (push query elph-loogle-results-test-log)
  (funcall callback
           (or (cdr (assoc query elph-loogle-results-test-answers))
               (elph-loogle-results-test-result query nil)))
  nil)

(elph-loogle-define-backend 'elph-loogle-results-test
  :search #'elph-loogle-results-test-search
  :debounce 0)

(defmacro elph-loogle-results-test-with (&rest body)
  "Run BODY with the fake backend, an empty cache, and no results buffers.
The current buffer is a fresh origin buffer, in fundamental mode."
  (declare (indent 0) (debug t))
  `(let ((elph-loogle-backend 'elph-loogle-results-test)
         (elph-loogle--cache nil)
         (elph-loogle-show-infoview nil)
         (elph-loogle-group-by-module nil)
         (elph-loogle-display-buffer-action
          '(display-buffer-same-window))
         (elph-loogle-results-test-log nil)
         (elph-loogle-results-test-answers
          (list (cons "Nat.succ"
                      (elph-loogle-results-test-result
                       "Nat.succ" elph-loogle-results-test-hits 1239))
                (cons "Nat.sucx"
                      (list :query "Nat.sucx" :hits [] :count nil :header nil
                            :error "unknown identifier 'Nat.sucx'"
                            :suggestions '("\"Nat.sucx\"")
                            :failure nil))
                (cons "\"Nat.sucx\""
                      (elph-loogle-results-test-result
                       "\"Nat.sucx\"" nil)))))
     (unwind-protect
         (save-window-excursion
           (with-temp-buffer
             (rename-buffer "origin.lean" t)
             ,@body))
       (elph-loogle-results-test-kill))))

(defun elph-loogle-results-test-kill ()
  "Kill every buffer of results."
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'major-mode buffer) 'elph-loogle-mode)
      (kill-buffer buffer))))

(defun elph-loogle-results-test-buffers ()
  "Return the buffers of results."
  (seq-filter (lambda (buffer)
                (eq (buffer-local-value 'major-mode buffer) 'elph-loogle-mode))
              (buffer-list)))

(defun elph-loogle-results-test-names ()
  "Return the names of the hits of the current buffer, in order."
  (let ((names nil) (pos (point-min)))
    (while (< pos (point-max))
      (when-let* ((hit (get-text-property pos 'elph-loogle-hit)))
        (unless (equal (car names) (elph-loogle-hit-name hit))
          (push (elph-loogle-hit-name hit) names)))
      (setq pos (1+ pos)))
    (nreverse names)))

;;;; Rendering

(ert-deftest elph-loogle-results-test-render ()
  "One line per hit, with its name, type and module, and the hit."
  (elph-loogle-results-test-with
    (let ((buffer (elph-loogle "Nat.succ")))
      (ignore buffer)
      (let ((results (car (elph-loogle-results-test-buffers))))
        (with-current-buffer results
          (should (equal (buffer-name) "*elph-loogle: Nat.succ*"))
          (should (eq major-mode 'elph-loogle-mode))
          (should truncate-lines)
          (should (= (count-lines (point-min) (point-max)) 3))
          (should (equal (elph-loogle-results-test-names)
                         '("Nat.succ" "Nat.succ_le_iff" "Nat.lt_succ_self")))
          ;; Point is on the first name.
          (should (looking-at "Nat\\.succ "))
          (should (equal (elph-loogle-hit-name (elph-loogle-hit-at))
                         "Nat.succ"))
          ;; The hit covers the whole line, newline included.
          (should (eq (elph-loogle-hit-at (line-end-position))
                      (elph-loogle-hit-at)))
          (should (eq (get-text-property (point) 'face) 'elph-loogle-name))
          ;; Types start in one column.
          (goto-char (point-min))
          (let ((columns nil))
            (dolist (type '("(n : ℕ) : ℕ" "{m n : ℕ}" "(n : ℕ) : n <"))
              (search-forward type)
              (push (- (current-column) (length type)) columns))
            (should (= 1 (length (delete-dups columns))))
            (should (= (car columns) (+ (length "Nat.lt_succ_self") 2))))
          ;; The module is right-aligned.
          (goto-char (point-min))
          (search-forward "Init.Prelude")
          (should (eq (get-text-property (match-beginning 0) 'face)
                      'elph-loogle-module))
          (should (equal (get-text-property (1- (match-beginning 0)) 'display)
                         `(space :align-to (- right ,(1+ (length "Init.Prelude"))))))
          ;; The header line.
          (should (equal (substring-no-properties (elph-loogle--header-line))
                         "Loogle: Nat.succ  —  3 of 1239 shown")))))))

(ert-deftest elph-loogle-results-test-render-truncates-types ()
  "Types longer than the room are cut, and shown whole in `help-echo'."
  (elph-loogle-results-test-with
    (let ((long (concat "(n : ℕ) : " (mapconcat #'identity
                                                 (make-list 60 "n") " + "))))
      (push (cons "long" (elph-loogle-results-test-result
                          "long" (list (elph-loogle-results-test-hit
                                        "Long.name" long))))
            elph-loogle-results-test-answers)
      (elph-loogle "long")
      (with-current-buffer (car (elph-loogle-results-test-buffers))
        (goto-char (point-min))
        (should (search-forward "…" nil t))
        (should (equal (get-text-property (1- (point)) 'help-echo) long))
        (should (< (string-width (buffer-substring (line-beginning-position)
                                                   (line-end-position)))
                   (+ (length long) 20)))))))

(ert-deftest elph-loogle-results-test-fontify-batch ()
  "Signatures are fontified in one parse, each as in its own."
  (skip-unless (and (require 'elph-eglot nil t)
                    (fboundp 'elph-eglot-eldoc-fontify)
                    (treesit-ready-p 'lean t)))
  (let* ((types '("(n : ℕ) : ℕ" "{m n : ℕ} : m.succ ≤ n ↔ m < n"
                  "{α : Type u_1} [inst : Preorder α] (h : a < b) : a ≤ b"))
         (batch (elph-loogle-fontify-signatures types)))
    (should (equal (mapcar #'substring-no-properties batch) types))
    (cl-loop for type in types for fontified in batch
             do (should (equal-including-properties
                         fontified
                         (car (elph-loogle-fontify-signatures (list type))))))
    (should (get-text-property 1 'face (car batch)))))

(ert-deftest elph-loogle-results-test-group-by-module ()
  "With `elph-loogle-group-by-module', hits are under module headings."
  (elph-loogle-results-test-with
    (let ((elph-loogle-group-by-module t))
      (elph-loogle "Nat.succ")
      (with-current-buffer (car (elph-loogle-results-test-buffers))
        (goto-char (point-min))
        (should (looking-at "Init\\.Prelude\n  Nat\\.succ +(n : ℕ) : ℕ\n"))
        (should (eq (get-text-property (point) 'face) 'elph-loogle-heading))
        (should-not (elph-loogle-hit-at))
        ;; Modules in the order of their first hit; hits grouped.
        (should (equal (elph-loogle-results-test-names)
                       '("Nat.succ" "Nat.lt_succ_self" "Nat.succ_le_iff")))
        (should (search-forward "\n\nInit.Data.Nat.Basic\n" nil t))
        ;; No module at the end of the lines.
        (goto-char (point-min))
        (should-not (search-forward "Init.Prelude" nil t 2))
        ;; Point starts on the first hit's name.
        (elph-loogle--goto-hit nil)
        (should (looking-at "Nat\\.succ "))))))

(ert-deftest elph-loogle-results-test-error ()
  "An error shows with buttons for the suggestions, which search them."
  (elph-loogle-results-test-with
    (elph-loogle "Nat.sucx")
    (with-current-buffer (car (elph-loogle-results-test-buffers))
      (should (string-match-p "\\`unknown identifier 'Nat.sucx'\n\nDid you mean:\n  \"Nat.sucx\"\n\\'"
                              (buffer-string)))
      (should (string-match-p "Loogle: Nat.sucx  —  unknown identifier"
                              (elph-loogle--header-line)))
      (goto-char (point-min))
      (search-forward "\"Nat.sucx\"")
      (push-button (match-beginning 0))
      (should (equal elph-loogle--query "\"Nat.sucx\""))
      (should (equal elph-loogle--back '("Nat.sucx")))
      (should (string-match-p "No declarations found" (buffer-string))))))

;;;; Showing, reusing and history

(ert-deftest elph-loogle-results-test-selected ()
  "`elph-loogle' with a selected hit puts point on its line."
  (elph-loogle-results-test-with
    (elph-loogle "Nat.succ" "Nat.succ_le_iff")
    (with-current-buffer (car (elph-loogle-results-test-buffers))
      (should (equal (elph-loogle-hit-name (elph-loogle-hit-at))
                     "Nat.succ_le_iff"))
      (should (looking-at "Nat\\.succ_le_iff"))
      (should (eq (window-buffer) (current-buffer)))
      (should (= (window-point) (point))))))

(ert-deftest elph-loogle-results-test-reuse ()
  "Searches reuse one buffer, but with a prefix argument; origin is kept."
  (elph-loogle-results-test-with
    (let ((origin (current-buffer)))
      (elph-loogle "Nat.succ")
      (with-current-buffer origin (elph-loogle "Nat.sucx"))
      (should (= 1 (length (elph-loogle-results-test-buffers))))
      (let ((reused (car (elph-loogle-results-test-buffers))))
        (with-current-buffer reused
          (should (equal (buffer-name) "*elph-loogle: Nat.sucx*"))
          (should (eq elph-loogle--origin origin))
          (should (equal elph-loogle--back '("Nat.succ"))))
        (with-current-buffer origin (elph-loogle "Nat.succ" nil t))
        (should (= 2 (length (elph-loogle-results-test-buffers))))
        ;; The new buffer is not reused.
        (with-current-buffer origin (elph-loogle "\"Nat.sucx\""))
        (should (= 2 (length (elph-loogle-results-test-buffers))))
        (with-current-buffer reused
          (should (equal elph-loogle--query "\"Nat.sucx\"")))
        ;; A search from a buffer of results stays there, origin too.
        (let ((kept (seq-find (lambda (buffer) (not (eq buffer reused)))
                              (elph-loogle-results-test-buffers))))
          (with-current-buffer kept
            (should (equal elph-loogle--query "Nat.succ"))
            (elph-loogle-search-again "Nat.sucx")
            (should (equal elph-loogle--query "Nat.sucx"))
            (should (eq elph-loogle--origin origin))))
        (should (= 2 (length (elph-loogle-results-test-buffers))))))))

(ert-deftest elph-loogle-results-test-history ()
  "`l' and `r' go back and forth through the queries of a buffer."
  (elph-loogle-results-test-with
    (elph-loogle "Nat.succ")
    (with-current-buffer (car (elph-loogle-results-test-buffers))
      (elph-loogle-search-again "Nat.sucx")
      (elph-loogle-search-again "\"Nat.sucx\"")
      (should (equal elph-loogle--back '("Nat.sucx" "Nat.succ")))
      (elph-loogle-back)
      (should (equal elph-loogle--query "Nat.sucx"))
      (elph-loogle-back)
      (should (equal elph-loogle--query "Nat.succ"))
      (should-error (elph-loogle-back) :type 'user-error)
      (should (equal elph-loogle--forward '("Nat.sucx" "\"Nat.sucx\"")))
      (elph-loogle-forward)
      (should (equal elph-loogle--query "Nat.sucx"))
      ;; A new query forgets the queries ahead.
      (elph-loogle-search-again "Nat.succ")
      (should-not elph-loogle--forward)
      (should (equal elph-loogle--back '("Nat.sucx" "Nat.succ")))
      (should-error (elph-loogle-forward) :type 'user-error))))

(ert-deftest elph-loogle-results-test-revert ()
  "`g' asks the backend again and keeps point on the hit."
  (elph-loogle-results-test-with
    (elph-loogle "Nat.succ")
    (should (equal elph-loogle-results-test-log '("Nat.succ")))
    (elph-loogle "Nat.succ")
    (should (equal elph-loogle-results-test-log '("Nat.succ")))
    (with-current-buffer (car (elph-loogle-results-test-buffers))
      (elph-loogle-next 2)
      (revert-buffer)
      (should (equal elph-loogle-results-test-log '("Nat.succ" "Nat.succ")))
      (should (equal (elph-loogle-hit-name (elph-loogle-hit-at))
                     "Nat.lt_succ_self"))
      (should-not elph-loogle--back))))

;;;; Navigation

(ert-deftest elph-loogle-results-test-navigation ()
  "`n' and `p' move between the names of hits."
  (elph-loogle-results-test-with
    (let ((elph-loogle-group-by-module t))
      (elph-loogle "Nat.succ")
      (with-current-buffer (car (elph-loogle-results-test-buffers))
        (should (looking-at "Nat\\.succ "))
        (elph-loogle-next)
        (should (looking-at "Nat\\.lt_succ_self"))
        ;; Over the blank line and heading.
        (elph-loogle-next)
        (should (looking-at "Nat\\.succ_le_iff"))
        (should-error (elph-loogle-next) :type 'user-error)
        (should (looking-at "Nat\\.succ_le_iff"))
        (elph-loogle-previous 2)
        (should (looking-at "Nat\\.succ "))
        (should-error (elph-loogle-previous) :type 'user-error)
        ;; From the middle of a line.
        (end-of-line)
        (elph-loogle-next)
        (should (looking-at "Nat\\.lt_succ_self"))))))

(ert-deftest elph-loogle-results-test-next-error ()
  "`next-error' steps through the hits from another buffer."
  (elph-loogle-results-test-with
    (let ((origin (current-buffer)))
      (elph-loogle "Nat.succ")
      (let ((results (car (elph-loogle-results-test-buffers))))
        (switch-to-buffer origin)
        (with-current-buffer origin
          (next-error 1 t)
          (with-current-buffer results
            (should (looking-at "Nat\\.succ ")))
          (next-error)
          (with-current-buffer results
            (should (looking-at "Nat\\.succ_le_iff"))
            (should (= (window-point (get-buffer-window results))
                       (point))))
          (next-error -1)
          (with-current-buffer results
            (should (looking-at "Nat\\.succ ")))
          (should-error (next-error -1) :type 'user-error))))))

;;;; Acting on hits

(ert-deftest elph-loogle-results-test-copy-insert ()
  "`w' copies the name; `x' inserts it at point in the origin buffer."
  (elph-loogle-results-test-with
    (let ((origin (current-buffer))
          (kill-ring nil))
      (insert "exact  h")
      (goto-char 7)
      (elph-loogle "Nat.succ" "Nat.succ_le_iff")
      (with-current-buffer (car (elph-loogle-results-test-buffers))
        (call-interactively #'elph-loogle-copy-name)
        (should (equal (car kill-ring) "Nat.succ_le_iff"))
        (call-interactively #'elph-loogle-insert-name))
      (with-current-buffer origin
        (should (equal (buffer-string) "exact Nat.succ_le_iff h")))
      (kill-buffer origin)
      (with-current-buffer (car (elph-loogle-results-test-buffers))
        (should-error (call-interactively #'elph-loogle-insert-name)
                      :type 'user-error)))))

(defun elph-loogle-results-test-import (text module)
  "Return TEXT after `elph-loogle-add-import' of MODULE, and its value."
  (with-temp-buffer
    (insert text)
    (goto-char (point-max))
    (let ((added (elph-loogle-add-import module)))
      ;; Point stays with the text it was at.
      (unless (string-empty-p text)
        (should (= (point) (point-max))))
      (list (buffer-string) added))))

(ert-deftest elph-loogle-results-test-add-import ()
  "Imports go after the header, once."
  (should (equal (elph-loogle-results-test-import
                  "/- Copyright -/\nimport A\nimport B.C\n\n/-! Doc -/\ndef x := 1\n"
                  "Mathlib.Order.Basic")
                 '("/- Copyright -/\nimport A\nimport B.C\nimport Mathlib.Order.Basic\n\n/-! Doc -/\ndef x := 1\n"
                   t)))
  ;; Module system.
  (should (equal (elph-loogle-results-test-import
                  "module\n\npublic import A\nmeta import B\n\ntheorem t : True := trivial\n"
                  "C")
                 '("module\n\npublic import A\nmeta import B\nimport C\n\ntheorem t : True := trivial\n"
                   t)))
  ;; Already imported, also among several on a line.
  (should (equal (elph-loogle-results-test-import "import A B\n\ndef x := 1\n" "B")
                 '("import A B\n\ndef x := 1\n" nil)))
  (should (equal (elph-loogle-results-test-import "public import A\n" "A")
                 '("public import A\n" nil)))
  ;; An import further down does not count, and is not the header.
  (should (equal (elph-loogle-results-test-import
                  "-- A comment\ndef x := 1\n-- import A\n" "A")
                 '("-- A comment\nimport A\ndef x := 1\n-- import A\n" t)))
  (should (equal (elph-loogle-results-test-import "" "A")
                 '("import A\n" t))))

(ert-deftest elph-loogle-results-test-import-command ()
  "`I' imports the hit's module in the origin buffer."
  (elph-loogle-results-test-with
    (let ((origin (current-buffer)))
      (insert "import Mathlib.Data.Nat.Defs\n\ndef x := 1\n")
      (elph-loogle "Nat.succ" "Nat.succ_le_iff")
      (with-current-buffer (car (elph-loogle-results-test-buffers))
        (call-interactively #'elph-loogle-import-module)
        (call-interactively #'elph-loogle-import-module))
      (with-current-buffer origin
        (should (equal (buffer-string)
                       "import Mathlib.Data.Nat.Defs\nimport Init.Data.Nat.Basic\n\ndef x := 1\n"))))))

(ert-deftest elph-loogle-results-test-docs-url ()
  "The doc-gen4 page of a hit."
  (should (equal (elph-loogle-docs-url
                  (elph-loogle-results-test-hit "Nat.succ_le_iff" nil
                                                "Init.Data.Nat.Basic"))
                 "https://leanprover-community.github.io/mathlib4_docs/Init/Data/Nat/Basic.html#Nat.succ_le_iff"))
  (let ((elph-loogle-docs-url "https://example.org/docs"))
    (should (equal (elph-loogle-docs-url
                    (elph-loogle-results-test-hit "Real.π_pos" nil
                                                  "Mathlib.Analysis.Pi"))
                   "https://example.org/docs/Mathlib/Analysis/Pi.html#Real.%CF%80_pos"))))

;;;; Sources of modules

(defmacro elph-loogle-results-test-with-sources (&rest body)
  "Run BODY in a fake project with a source path and a toolchain.
`root', `mathlib' and `prefix' are bound to their directories."
  (declare (indent 0) (debug t))
  `(let* ((root (file-name-as-directory (make-temp-file "elph-loogle-root" t)))
          (mathlib (expand-file-name ".lake/packages/mathlib/" root))
          (prefix (file-name-as-directory
                   (make-temp-file "elph-loogle-prefix" t)))
          (elph-loogle--source-paths (make-hash-table :test #'equal))
          (elph-loogle-source-path-command
           (list "printf" "%s" (concat "./." path-separator
                                       ".lake/packages/mathlib/.")))
          (elph-loogle-toolchain-prefix-command
           (list "printf" "%s" (directory-file-name prefix))))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "lean-toolchain" root)
             (insert "leanprover/lean4:v4.20.0\n"))
           (make-directory (expand-file-name "Mathlib/Order" mathlib) t)
           (with-temp-file (expand-file-name "Mathlib/Order/Basic.lean" mathlib)
             (insert "import Mathlib.Order.Defs\n\nnamespace Order\n\n"
                     "/-- Doc. -/\n@[simp]\nprotected theorem le_refl' (a : α) : a ≤ a := le_rfl\n\n"
                     "theorem foo : True := trivial\n\nend Order\n\n"
                     "theorem Order.foo_bar : True := trivial\n"
                     "inductive Thing\n  | mk\n  | other\n"))
           (make-directory (expand-file-name "src/lean/Init" prefix) t)
           (with-temp-file (expand-file-name "src/lean/Init/Prelude.lean" prefix)
             (insert "prelude\n\ninductive Nat where\n  | zero : Nat\n  | succ (n : Nat) : Nat\n"))
           (make-directory (expand-file-name "Proj" root) t)
           (let ((default-directory (expand-file-name "Proj/" root)))
             ,@body))
       (delete-directory root t)
       (delete-directory prefix t))))

(ert-deftest elph-loogle-results-test-source-path ()
  "The source path joins the project's and the toolchain's, once."
  (elph-loogle-results-test-with-sources
    (should (equal (elph-loogle-source-path)
                   (list root mathlib (expand-file-name "src/lean/" prefix))))
    (should (equal (gethash root elph-loogle--source-paths)
                   (elph-loogle-source-path)))
    (should (equal (elph-loogle-module-file "Mathlib.Order.Basic")
                   (expand-file-name "Mathlib/Order/Basic.lean" mathlib)))
    (should (equal (elph-loogle-module-file "Init.Prelude")
                   (expand-file-name "src/lean/Init/Prelude.lean" prefix)))
    (should-not (elph-loogle-module-file "Mathlib.Nope"))
    ;; A failing or hanging command gives up.
    (let ((elph-loogle--source-paths (make-hash-table :test #'equal))
          (elph-loogle-source-path-command '("false"))
          (elph-loogle-toolchain-prefix-command '("sleep" "5"))
          (elph-loogle-command-timeout 0.2))
      (should-not (elph-loogle-source-path))
      (should (zerop (hash-table-count elph-loogle--source-paths))))))

(ert-deftest elph-loogle-results-test-find-declaration ()
  "Declarations are found by full name, last component, or occurrence."
  (elph-loogle-results-test-with-sources
    (with-temp-buffer
      (insert-file-contents (elph-loogle-module-file "Mathlib.Order.Basic"))
      (cl-flet ((at (name)
                  (when-let* ((pos (elph-loogle--find-declaration name)))
                    (goto-char pos)
                    (buffer-substring (line-beginning-position)
                                      (line-end-position)))))
        (should (equal (at "Order.le_refl'")
                       "protected theorem le_refl' (a : α) : a ≤ a := le_rfl"))
        (should (looking-at "le_refl'"))
        (should (equal (at "Order.foo") "theorem foo : True := trivial"))
        (should (equal (at "Order.foo_bar")
                       "theorem Order.foo_bar : True := trivial"))
        (should (looking-at "Order\\.foo_bar"))
        (should (equal (at "Thing.other") "  | other"))
        (should (looking-at "other"))
        (should-not (at "Nope.nope"))))))

(ert-deftest elph-loogle-results-test-goto-source ()
  "`RET' visits the declaration in its module's source."
  (elph-loogle-results-test-with-sources
    (elph-loogle-results-test-with
      (setq default-directory (expand-file-name "Proj/" root))
      (push (cons "succ" (elph-loogle-results-test-result
                          "succ"
                          (list (elph-loogle-results-test-hit
                                 "Nat.succ" nil "Init.Prelude")
                                (elph-loogle-results-test-hit
                                 "Missing.thing" nil "Mathlib.Nope"))))
            elph-loogle-results-test-answers)
      (elph-loogle "succ")
      (let ((results (car (elph-loogle-results-test-buffers))))
        (with-current-buffer results
          (should (equal default-directory (expand-file-name "Proj/" root)))
          (call-interactively #'elph-loogle-goto-definition))
        (with-current-buffer (window-buffer (selected-window))
          (should (equal buffer-file-name
                         (expand-file-name "src/lean/Init/Prelude.lean"
                                           prefix)))
          (should (looking-at "succ (n : Nat)"))
          (kill-buffer (current-buffer)))
        (with-current-buffer results
          (elph-loogle-next)
          (should-error (call-interactively #'elph-loogle-goto-definition)
                        :type 'user-error))
        ;; The hook is tried first.
        (with-current-buffer results
          (let* ((seen nil)
                 (elph-loogle-goto-definition-functions
                  (cons (lambda (hit) (push (elph-loogle-hit-name hit) seen))
                        elph-loogle-goto-definition-functions)))
            (call-interactively #'elph-loogle-goto-definition)
            (should (equal seen '("Missing.thing")))))))))

;;;; Info view

(defvar elph-loogle-results-test-view nil
  "The view of the current test.")

(defun elph-loogle-results-test-section-text (name)
  "Return the text of section NAME of the test view, or nil."
  (with-current-buffer (elph-infoview--view-buffer elph-loogle-results-test-view)
    (when-let* ((region (elph-infoview--region name)))
      (buffer-substring-no-properties (car region) (cdr region)))))

(defun elph-loogle-results-test-fetch-all ()
  "Fetch every section of the test view now."
  (dolist (section (elph-infoview--view-sections elph-loogle-results-test-view))
    (elph-infoview--abort section)
    (elph-infoview--fetch elph-loogle-results-test-view section)))

(ert-deftest elph-loogle-results-test-infoview-sources ()
  "The info view shows the type, doc and module of the hit at point."
  (should (equal (cdr (assq 'elph-loogle-mode elph-infoview-sources-alist))
                 elph-loogle-infoview-sources))
  (elph-loogle-results-test-with
    (elph-loogle "Nat.succ")
    (with-current-buffer (car (elph-loogle-results-test-buffers))
      (let ((elph-loogle-results-test-view
             (elph-infoview--create-view " *elph-loogle-test-view*" nil))
            (elph-infoview-lean-hover-markdown-mode nil))
        (unwind-protect
            (progn
              (elph-infoview--relocate elph-loogle-results-test-view
                                       (current-buffer) (point))
              (elph-loogle-results-test-fetch-all)
              (should-not (elph-loogle-results-test-section-text
                           'loogle-signature))
              (should (string-match-p "\\`Type\n+Nat\\.succ (n : ℕ) : ℕ\n"
                                      (elph-loogle-results-test-section-text
                                       'loogle-type)))
              (should (string-match-p "\\`Documentation\n+The successor of `n`\\."
                                      (elph-loogle-results-test-section-text
                                       'loogle-doc)))
              (should (string-match-p "\\`Module\n+Init\\.Prelude\n.*source.*import"
                                      (elph-loogle-results-test-section-text
                                       'loogle-module)))
              ;; Order of the sections.
              (with-current-buffer (elph-infoview--view-buffer
                                    elph-loogle-results-test-view)
                (should (string-match-p "\\`Type\n\\(?:.\\|\n\\)*Documentation\n\\(?:.\\|\n\\)*Module\n"
                                        (buffer-substring-no-properties
                                         (point-min) (point-max)))))
              ;; Another hit, without doc: the section is hidden.
              (elph-loogle-next)
              (elph-infoview--relocate elph-loogle-results-test-view
                                       (current-buffer) (point))
              (elph-loogle-results-test-fetch-all)
              (should (string-match-p "Nat\\.succ_le_iff {m n : ℕ}"
                                      (elph-loogle-results-test-section-text
                                       'loogle-type)))
              (should-not (elph-loogle-results-test-section-text 'loogle-doc))
              (should (string-match-p "Init\\.Data\\.Nat\\.Basic"
                                      (elph-loogle-results-test-section-text
                                       'loogle-module))))
          (kill-buffer (elph-infoview--view-buffer
                        elph-loogle-results-test-view)))))))

(ert-deftest elph-loogle-results-test-infoview-display ()
  "A new buffer of results turns on the info view and displays it."
  (elph-loogle-results-test-with
    (let ((elph-loogle-show-infoview t))
      (unwind-protect
          (progn
            (elph-loogle "Nat.succ")
            (let ((results (car (elph-loogle-results-test-buffers))))
              (with-current-buffer results
                (should elph-infoview-mode))
              (should (elph-infoview--visible-p elph-infoview--following))
              (should (eq (elph-infoview--location-buffer
                           elph-infoview--following)
                          results))))
        (when (elph-infoview--live-p elph-infoview--following)
          (kill-buffer (elph-infoview--view-buffer
                        elph-infoview--following)))))))

(provide 'elph-loogle-results-test)
;;; elph-loogle-results-test.el ends here
