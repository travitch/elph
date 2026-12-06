;;; nael-loogle-scratch-test.el --- Tests of the scratch document of Loogle hits  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The hidden Lean document in which each Loogle hit is checked, and
;; the info-view sources and commands that ask the language server
;; about hits through it.  A fake RPC transport serves an origin buffer
;; and the scratch documents; requests are answered by hand.  No Lean.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael)
(require 'nael-progress)
(require 'nael-loogle)
(require 'nael-infoview-lean)

;;;; Fixtures

(defconst nael-loogle-scratch-test-origin-name " *nael-loogle-origin*"
  "Name of the origin buffer that the fake transport serves.")

(defvar nael-loogle-scratch-test-served t
  "Whether the fake transport serves the origin buffer.")

(nael-rpc-register-transport
 (nael-rpc-make-transport
  :name 'nael-loogle-scratch-test
  :connection (lambda ()
                (and (or (nael-loogle--scratch-p)
                         (and nael-loogle-scratch-test-served
                              (equal (buffer-name)
                                     nael-loogle-scratch-test-origin-name)))
                     nael-rpc-test-connection))
  :live-p (lambda (_) nael-rpc-test-live)
  :position-params (lambda ()
                     (list :textDocument
                           (list :uri (if (nael-loogle--scratch-p)
                                          "file:///scratch.lean"
                                        "file:///origin.lean"))
                           :position (list :line (1- (line-number-at-pos))
                                           :character (current-column))))
  :request (lambda (_connection method params success error)
             (let ((r (list method params success error)))
               (setq nael-rpc-test-pending
                     (append nael-rpc-test-pending (list r)))
               (push (list 'request method) nael-rpc-test-log)
               (lambda ()
                 (push (list 'cancel method) nael-rpc-test-log)
                 (setq nael-rpc-test-pending
                       (delq r nael-rpc-test-pending)))))
  :notify (lambda (_connection method params)
            (push (list 'notify method params) nael-rpc-test-log))))

(defconst nael-loogle-scratch-test-header
  "/- Copyright -/
-- The imports:
import Init.Data.List
public import Std.Data.HashMap"
  "The header of the origin buffer.")

(defun nael-loogle-scratch-test-hit (name &optional module doc)
  "Return a hit named NAME, from MODULE."
  (list :name name :type "(n : ℕ) : ℕ" :module (or module "Init.Prelude")
        :doc doc))

(defun nael-loogle-scratch-test-result (query &rest names)
  "Return a result of QUERY whose hits are named NAMES."
  (list :query query
        :hits (vconcat (mapcar #'nael-loogle-scratch-test-hit names))
        :count (length names) :header "Found." :error nil
        :suggestions nil :failure nil))

(defvar nael-loogle-scratch-test-root nil
  "Root directory of the fake Lean project.")

(defmacro nael-loogle-scratch-test-with (&rest body)
  "Run BODY in an origin buffer served by the fake transport.
It is in `nael-mode', in a fake Lean project, with the header
`nael-loogle-scratch-test-header'.  Buffers of results and scratch
documents are killed afterwards."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (nael-grammar-ready-p))
     (let* ((nael-rpc-test-log nil)
            (nael-rpc-test-pending nil)
            (nael-rpc-test-live t)
            (nael-rpc--sessions nil)
            (nael-loogle-scratch-test-served t)
            (nael-loogle-scratch-test-root
             (file-name-as-directory (make-temp-file "nael-loogle-root" t)))
            (nael-loogle-show-infoview nil)
            (nael-loogle-scratch-imports 'origin)
            (nael-loogle-scratch-idle-time nil)
            (nael-loogle--scratches (make-hash-table :test #'equal))
            (nael-prepare-eglot nil)
            (nael-prepare-lsp nil)
            (nael-mode-hook nil))
       (write-region "leanprover/lean4:v4.36.0\n" nil
                     (expand-file-name "lean-toolchain"
                                       nael-loogle-scratch-test-root)
                     nil 'silent)
       (unwind-protect
           (with-current-buffer (get-buffer-create
                                 nael-loogle-scratch-test-origin-name)
             (setq default-directory nael-loogle-scratch-test-root)
             (nael-mode)
             (insert nael-loogle-scratch-test-header
                     "\n\ntheorem foo : True := trivial\n")
             ,@body)
         (dolist (buffer (buffer-list))
           (when (or (equal (buffer-name buffer)
                            nael-loogle-scratch-test-origin-name)
                     (nael-loogle--scratch-p buffer)
                     (eq (buffer-local-value 'major-mode buffer)
                         'nael-loogle-mode))
             (kill-buffer buffer)))
         (delete-directory nael-loogle-scratch-test-root t)
         (when (timerp nael-rpc--keep-alive-timer)
           (cancel-timer nael-rpc--keep-alive-timer)
           (setq nael-rpc--keep-alive-timer nil))))))

(defun nael-loogle-scratch-test-show (query &rest names)
  "Show results of QUERY with hits NAMES in a new buffer; return it.
Called in the origin buffer, which stays current."
  (save-window-excursion
    (save-current-buffer
      (nael-loogle-show-results
       query (apply #'nael-loogle-scratch-test-result query names) nil t))))

(defun nael-loogle-scratch-test-scratch ()
  "Return the scratch document of the fake project."
  (gethash nael-loogle-scratch-test-root nael-loogle--scratches))

(defun nael-loogle-scratch-test-line-of (name)
  "Return the 0-based line of NAME's `#check' in the scratch document."
  (with-current-buffer (nael-loogle-scratch-test-scratch)
    (1- (line-number-at-pos (gethash name nael-loogle--scratch-markers) t))))

(defun nael-loogle-scratch-test-request (results source name)
  "Call SOURCE's request at hit NAME of RESULTS; return a cell for the answer.
The cell's car becomes (STATUS . PAYLOAD) once answered."
  (let ((cell (list nil)))
    (with-current-buffer results
      (nael-loogle--goto-hit name)
      (funcall (nael-infoview-source-request (nael-infoview--source source))
               (lambda (status payload)
                 (setcar cell (cons status payload)))))
    cell))

(defun nael-loogle-scratch-test-answer-rpc (method result)
  "Answer the RPC handshake if it is pending, then METHOD with RESULT."
  (when (member "$/lean/rpc/connect" (nael-rpc-test-pending-methods))
    (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1")))
  (should (member "$/lean/rpc/call" (nael-rpc-test-pending-methods)))
  (let ((call (cl-find "$/lean/rpc/call" nael-rpc-test-pending
                       :key #'car :test #'equal)))
    (should (equal (plist-get (nth 1 call) :method) method)))
  (nael-rpc-test-answer "$/lean/rpc/call" result))

(defun nael-loogle-scratch-test-diagnostic (line severity message)
  "Return an interactive diagnostic on LINE with SEVERITY and MESSAGE."
  (list :range (list :start (list :line line :character 0)
                     :end (list :line line :character 6))
        :fullRange (list :start (list :line line :character 0)
                         :end (list :line line :character 6))
        :severity severity
        :message (list :text message)))

(defun nael-loogle-scratch-test-plain (line severity message)
  "Return a plain LSP diagnostic on LINE with SEVERITY and MESSAGE."
  (list :range (list :start (list :line line :character 0)
                     :end (list :line line :character 6))
        :severity severity :message message))

;;;; Headers and bodies

(ert-deftest nael-loogle-scratch-test-header ()
  "The header runs from the start to the last header command."
  (with-temp-buffer
    (insert "/- Copyright\n/- nested -/ -/\n-- comment\nmodule\n\n"
            "public import Foo.Bar\nmeta import Baz Qux\n"
            "import Init  -- trailing\n\n/-! Doc -/\ndef x := 1\nimport Late\n")
    (should (equal (nael-loogle-scratch-header)
                   (concat "/- Copyright\n/- nested -/ -/\n-- comment\nmodule\n\n"
                           "public import Foo.Bar\nmeta import Baz Qux\n"
                           "import Init  -- trailing"))))
  (with-temp-buffer
    (insert "-- No imports.\ndef x := 1\n")
    (should (equal (nael-loogle-scratch-header) "")))
  (with-temp-buffer
    (insert "prelude\nimport Init.Core\n")
    (should (equal (nael-loogle-scratch-header) "prelude\nimport Init.Core"))))

(ert-deftest nael-loogle-scratch-test-header-for ()
  "The header follows `nael-loogle-scratch-imports'."
  (let ((hits (vector (nael-loogle-scratch-test-hit "A.a" "Init.Data.List")
                      (nael-loogle-scratch-test-hit "B.b" "Mathlib.B")
                      (nael-loogle-scratch-test-hit "B.c" "Mathlib.B")
                      (nael-loogle-scratch-test-hit "_private.C.0.c" "Mathlib.C")
                      (nael-loogle-scratch-test-hit "D.d" "Mathlib.D")))
        (base "-- Hi\nimport Init.Data.List"))
    (let ((nael-loogle-scratch-imports 'origin))
      (should (equal (nael-loogle--scratch-header-for base hits) base)))
    (let ((nael-loogle-scratch-imports 'origin+hits))
      (should (equal (nael-loogle--scratch-header-for base hits)
                     (concat base "\nimport Mathlib.B\nimport Mathlib.D")))
      (should (equal (nael-loogle--scratch-header-for "" hits)
                     (concat "import Init.Data.List\nimport Mathlib.B\n"
                             "import Mathlib.D"))))
    (let ((nael-loogle-scratch-imports '("Mathlib")))
      (should (equal (nael-loogle--scratch-header-for base hits)
                     "import Mathlib")))))

(ert-deftest nael-loogle-scratch-test-checkable ()
  "Private, numeric and hygienic names cannot be referenced."
  (should (nael-loogle-checkable-p "Nat.succ"))
  (should (nael-loogle-checkable-p "«term_+_»"))
  (should (nael-loogle-checkable-p "List.map₂"))
  (should-not (nael-loogle-checkable-p "_private.Init.Data.0.foo"))
  (should-not (nael-loogle-checkable-p "Foo.0.bar"))
  (should-not (nael-loogle-checkable-p "Foo._@.Mod._hyg.12"))
  (should-not (nael-loogle-checkable-p "")))

(ert-deftest nael-loogle-scratch-test-document ()
  "Showing results makes a hidden scratch document checking each hit."
  (nael-loogle-scratch-test-with
    (nael-loogle-scratch-test-show "q" "Nat.succ" "_private.X.0.y" "«term_+_»")
    (let ((scratch (nael-loogle-scratch-test-scratch)))
      (should (buffer-live-p scratch))
      (with-current-buffer scratch
        (should (string-prefix-p " *nael-loogle-scratch " (buffer-name)))
        (should (derived-mode-p 'nael-mode))
        (should (equal buffer-file-name
                       (expand-file-name ".lake/nael/Loogle.lean"
                                         nael-loogle-scratch-test-root)))
        (should-not (buffer-modified-p))
        (should-not buffer-offer-save)
        (should-not (bound-and-true-p nael-infoview-mode))
        (should (equal (buffer-string)
                       (concat nael-loogle-scratch-test-header "\n\n"
                               "#check Nat.succ\n"
                               "-- _private.X.0.y (cannot be referenced)\n"
                               "#check «term_+_»\n")))
        (dolist (name '("Nat.succ" "«term_+_»"))
          (let ((marker (gethash name nael-loogle--scratch-markers)))
            (should (equal (buffer-substring marker (+ marker (length name)))
                           name))))
        (should-not (gethash "_private.X.0.y" nael-loogle--scratch-markers))))))

(ert-deftest nael-loogle-scratch-test-no-server ()
  "Without a language server for the origin, there is no scratch document."
  (nael-loogle-scratch-test-with
    (setq nael-loogle-scratch-test-served nil)
    (let ((results (nael-loogle-scratch-test-show "q" "Nat.succ")))
      (should-not (nael-loogle-scratch-test-scratch))
      (with-current-buffer results
        (should-not nael-loogle--scratch-root)
        (should-not (nael-loogle-hit-status (nael-loogle-hit-at))))
      (let ((cell (nael-loogle-scratch-test-request results 'loogle-signature
                                                    "Nat.succ")))
        (should (equal (car cell) '(ok)))
        (should-not (nael-loogle--describe-signature nil)))
      (should-not nael-rpc-test-pending))))

(ert-deftest nael-loogle-scratch-test-body-only ()
  "A new query replaces the body; the header is not touched."
  (nael-loogle-scratch-test-with
    (let ((results (nael-loogle-scratch-test-show "q1" "A.a" "A.b"))
          (scratch (nael-loogle-scratch-test-scratch))
          (changes nil))
      (with-current-buffer scratch
        (add-hook 'after-change-functions
                  (lambda (beg _end _len) (push beg changes)) nil t))
      (with-current-buffer results
        (nael-loogle-show-results
         "q2" (nael-loogle-scratch-test-result "q2" "B.a")))
      (with-current-buffer scratch
        (should changes)
        (should (cl-every (lambda (beg) (>= beg nael-loogle--scratch-body))
                          changes))
        (should (equal (buffer-string)
                       (concat nael-loogle-scratch-test-header "\n\n"
                               "#check B.a\n")))
        (should nael-loogle--scratch-dirty)
        (should-not (buffer-modified-p))))))

(ert-deftest nael-loogle-scratch-test-sharing ()
  "Buffers of results share the document; it is rewritten on demand."
  (nael-loogle-scratch-test-with
    (let* ((a (nael-loogle-scratch-test-show "qa" "A.a" "Common"))
           (b (nael-loogle-scratch-test-show "qb" "B.b" "Common"))
           (scratch (nael-loogle-scratch-test-scratch)))
      ;; B came last: the document checks its hits, and serves only B.
      (should (equal (nael-loogle--served-buffers scratch) (list b)))
      ;; A hit both share needs no rewriting.
      (with-current-buffer a
        (nael-loogle--goto-hit "Common")
        (should (nael-loogle-scratch-marker (nael-loogle-hit-at))))
      (should (equal (nael-loogle--served-buffers scratch) (list b)))
      ;; A hit of A only does.
      (with-current-buffer a
        (nael-loogle--goto-hit "A.a")
        (should (nael-loogle-scratch-marker (nael-loogle-hit-at))))
      (should (equal (nael-loogle--served-buffers scratch) (list a)))
      (with-current-buffer scratch
        (should (string-suffix-p "#check A.a\n#check Common\n"
                                 (buffer-string)))))))

;;;; What Lean says

(ert-deftest nael-loogle-scratch-test-signature ()
  "The signature is the `#check' output on the hit's line in the document."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "A.a" "A.b"))
           (line (nael-loogle-scratch-test-line-of "A.b"))
           (cell (nael-loogle-scratch-test-request results 'loogle-signature
                                                   "A.b")))
      (should (equal (nael-rpc-test-pending-methods) '("$/lean/rpc/connect")))
      (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
      (let ((call (car nael-rpc-test-pending)))
        (should (equal (plist-get (nth 1 call) :method)
                       "Lean.Widget.getInteractiveDiagnostics"))
        (should (equal (plist-get (plist-get (nth 1 call) :textDocument) :uri)
                       "file:///scratch.lean"))
        (should (equal (plist-get (nth 1 call) :position)
                       (list :line line :character 7)))
        (should (equal (plist-get (nth 1 call) :params)
                       (list :lineRange (list :start line :end (1+ line))))))
      (nael-rpc-test-answer
       "$/lean/rpc/call"
       (vector (nael-loogle-scratch-test-diagnostic
                line 3 "A.b {n : ℕ} : n = n")
               (nael-loogle-scratch-test-diagnostic
                (1- line) 3 "A.a : the line before")))
      (pcase-let ((`(,status . ,payload) (car cell))
                  (source (nael-infoview--source 'loogle-signature)))
        (should (eq status 'ok))
        (should (eq (plist-get payload :state) 'shown))
        (should (equal (substring-no-properties
                        (funcall (nael-infoview-source-render source) payload))
                       "A.b {n : ℕ} : n = n"))
        (should (nael-loogle--signature-key payload))
        (nael-loogle--release-signature payload)))))

(ert-deftest nael-loogle-scratch-test-errors-shown ()
  "Errors other than unknown names are shown with their severity."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "A.a"))
           (line (nael-loogle-scratch-test-line-of "A.a"))
           (cell (nael-loogle-scratch-test-request results 'loogle-signature
                                                   "A.a")))
      (nael-loogle-scratch-test-answer-rpc
       "Lean.Widget.getInteractiveDiagnostics"
       (vector (nael-loogle-scratch-test-diagnostic line 1 "ambiguous, possible interpretations")))
      (let ((text (substring-no-properties
                   (nael-loogle--render-signature (cdar cell)))))
        (should (string-match-p "error" text))
        (should (string-match-p "ambiguous" text))))))

(ert-deftest nael-loogle-scratch-test-unknown ()
  "Names that Lean does not know are dimmed, and noted as not imported."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "A.a" "Far.away"))
           (scratch (nael-loogle-scratch-test-scratch))
           (line (nael-loogle-scratch-test-line-of "Far.away")))
      (nael-rpc-diagnostics-published
       scratch
       (vector (nael-loogle-scratch-test-plain
                line 1 "Unknown identifier `Far.away`")
               (nael-loogle-scratch-test-plain
                (1- line) 3 "A.a : ℕ")))
      (with-current-buffer results
        (let ((dimmed (seq-filter (lambda (o)
                                    (overlay-get o 'nael-loogle-unavailable))
                                  (overlays-in (point-min) (point-max)))))
          (should (= (length dimmed) 1))
          (should (equal (nael-loogle-hit-name
                          (nael-loogle-hit-at (overlay-start (car dimmed))))
                         "Far.away")))
        (nael-loogle--goto-hit "Far.away")
        (should (eq (nael-loogle-hit-status (nael-loogle-hit-at)) 'unknown)))
      (let ((cell (nael-loogle-scratch-test-request results 'loogle-signature
                                                    "Far.away")))
        (nael-loogle-scratch-test-answer-rpc
         "Lean.Widget.getInteractiveDiagnostics"
         (vector (nael-loogle-scratch-test-diagnostic
                  line 1 "Unknown identifier `Far.away`")))
        (should (eq (plist-get (cdar cell) :state) 'unknown))
        (should-not (nael-loogle--render-signature (cdar cell)))
        (should (equal (nael-loogle--describe-signature (cdar cell))
                       "not imported here: Init.Prelude")))
      (let ((cell (nael-loogle-scratch-test-request results 'loogle-module
                                                    "Far.away")))
        (should (eq (plist-get (cdar cell) :status) 'unknown))
        (should (string-match-p "not imported here"
                                (nael-loogle--render-module (cdar cell))))))))

(ert-deftest nael-loogle-scratch-test-elaborating ()
  "Until the server has checked a line, its hit is being elaborated."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "A.a"))
           (scratch (nael-loogle-scratch-test-scratch))
           (cell (nael-loogle-scratch-test-request results 'loogle-signature
                                                   "A.a")))
      (nael-loogle-scratch-test-answer-rpc
       "Lean.Widget.getInteractiveDiagnostics" [])
      (should (eq (plist-get (cdar cell) :state) 'elaborating))
      (should (equal (nael-loogle--describe-signature (cdar cell))
                     "elaborating…"))
      (with-current-buffer results
        (should (eq (nael-loogle-hit-status (nael-loogle-hit-at))
                    'elaborating)))
      ;; The server reports that it is done.
      (nael-progress-update scratch nil)
      (with-current-buffer scratch
        (should-not nael-loogle--scratch-dirty))
      (with-current-buffer results
        (should (eq (nael-loogle-hit-status (nael-loogle-hit-at)) 'known)))
      (with-current-buffer scratch (nael-progress-clear)))))

(ert-deftest nael-loogle-scratch-test-header-error ()
  "An error in the header is the note of every hit."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "A.a"))
           (scratch (nael-loogle-scratch-test-scratch)))
      (nael-rpc-diagnostics-published
       scratch (vector (nael-loogle-scratch-test-plain
                        2 1 "unknown module prefix 'Std'\nmore")))
      (with-current-buffer scratch
        (should (equal nael-loogle--scratch-header-error
                       "unknown module prefix 'Std'")))
      (with-current-buffer results
        (should (eq (nael-loogle-hit-status (nael-loogle-hit-at))
                    'header-error)))
      (let ((cell (nael-loogle-scratch-test-request results 'loogle-signature
                                                    "A.a")))
        (nael-loogle-scratch-test-answer-rpc
         "Lean.Widget.getInteractiveDiagnostics" [])
        (should (equal (nael-loogle--describe-signature (cdar cell))
                       "imports failed: unknown module prefix 'Std'"))))))

(ert-deftest nael-loogle-scratch-test-refresh ()
  "Changes of the document's diagnostics refresh the buffers it serves."
  (nael-loogle-scratch-test-with
    (let* ((a (nael-loogle-scratch-test-show "qa" "A.a"))
           (b (nael-loogle-scratch-test-show "qb" "B.b"))
           (scratch (nael-loogle-scratch-test-scratch))
           (refreshed nil))
      (cl-letf (((symbol-function 'nael-infoview-refresh-source)
                 (lambda (buffer source)
                   (when (memq source nael-loogle-infoview-sources)
                     (push (cons buffer source) refreshed)))))
        (nael-rpc-diagnostics-changed scratch)
        (nael-rpc-diagnostics-changed (get-buffer
                                       nael-loogle-scratch-test-origin-name)))
      (should (equal (sort (mapcar #'cdr refreshed) #'string<)
                     '(loogle-doc loogle-module loogle-signature)))
      (should (cl-every (lambda (entry) (eq (car entry) b)) refreshed))
      (should-not (assq a refreshed)))))

(ert-deftest nael-loogle-scratch-test-doc ()
  "The documentation is the hover of the name, or else Loogle's."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "A.a" "A.b"))
           (line (nael-loogle-scratch-test-line-of "A.a"))
           (cell (nael-loogle-scratch-test-request results 'loogle-doc "A.a")))
      (should (equal (nael-rpc-test-pending-methods) '("textDocument/hover")))
      (should (equal (nael-rpc-test-pending-param 0 :position)
                     (list :line line :character 7)))
      (nael-rpc-test-answer "textDocument/hover"
                            '(:contents (:kind "markdown" :value "Lean's doc")))
      (should (equal (plist-get (cdar cell) :hover)
                     '(:contents (:kind "markdown" :value "Lean's doc"))))
      (let ((nael-infoview-lean-hover-markdown-mode nil))
        (should (string-match-p "Lean's doc"
                                (nael-loogle--render-doc (cdar cell)))))
      ;; No hover: Loogle's docstring.
      (let ((cell (nael-loogle-scratch-test-request results 'loogle-doc "A.b")))
        (nael-rpc-test-answer "textDocument/hover" nil)
        (should (equal (cdar cell) (list :name "A.b" :doc nil)))))))

(ert-deftest nael-loogle-scratch-test-definition ()
  "RET asks the server for the definition, else looks for the source."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "A.a" "A.b"))
           (file (expand-file-name "Def.lean" nael-loogle-scratch-test-root))
           (fallback nil))
      (write-region "line 0\n  def A.a := 1\n" nil file nil 'silent)
      (save-window-excursion
        (with-current-buffer results
          (nael-loogle--goto-hit "A.a")
          (nael-loogle-goto-definition (nael-loogle-hit-at)))
        (should (equal (nael-rpc-test-pending-methods)
                       '("textDocument/definition")))
        (nael-rpc-test-answer
         "textDocument/definition"
         (vector (list :uri (concat "file://" file)
                       :range (list :start (list :line 1 :character 6)
                                    :end (list :line 1 :character 9)))))
        (should (equal (buffer-file-name) file))
        (should (looking-at "A\\.a := 1"))
        (kill-buffer))
      ;; No answer from the server: the source is looked for.
      (cl-letf (((symbol-function 'nael-loogle-goto-source)
                 (lambda (hit) (push (nael-loogle-hit-name hit) fallback) t)))
        (with-current-buffer results
          (nael-loogle--goto-hit "A.b")
          (nael-loogle-goto-definition (nael-loogle-hit-at)))
        (nael-rpc-test-answer "textDocument/definition" [])
        (should (equal fallback '("A.b")))
        ;; Hits that cannot be referenced go to the source at once.
        (setq nael-loogle-scratch-test-served nil)
        (let ((other (with-current-buffer nael-loogle-scratch-test-origin-name
                       (nael-loogle-scratch-test-show "q2" "C.c"))))
          (with-current-buffer other
            (nael-loogle-goto-definition (nael-loogle-hit-at))))
        (should (equal fallback '("C.c" "A.b")))))))

;;;; Lifetime and saving

(ert-deftest nael-loogle-scratch-test-lifetime ()
  "The document goes with the last buffer of results, or when unused."
  (nael-loogle-scratch-test-with
    (let ((a (nael-loogle-scratch-test-show "qa" "A.a"))
          (b (nael-loogle-scratch-test-show "qb" "B.b"))
          (scratch (nael-loogle-scratch-test-scratch)))
      (kill-buffer a)
      (should (buffer-live-p scratch))
      (kill-buffer b)
      (should-not (buffer-live-p scratch))
      (should-not (nael-loogle-scratch-test-scratch))))
  (nael-loogle-scratch-test-with
    (let* ((nael-loogle-scratch-idle-time 0.05)
           (results (nael-loogle-scratch-test-show "q" "A.a"))
           (scratch (nael-loogle-scratch-test-scratch)))
      (should (buffer-live-p scratch))
      (let ((deadline (+ (float-time) 2)))
        (while (and (buffer-live-p scratch) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (should-not (buffer-live-p scratch))
      ;; Made again when needed.
      (with-current-buffer results
        (should (nael-loogle-scratch-marker (nael-loogle-hit-at))))
      (should (buffer-live-p (nael-loogle-scratch-test-scratch))))))

(ert-deftest nael-loogle-scratch-test-never-saved ()
  "Saving the document writes nothing."
  (nael-loogle-scratch-test-with
    (nael-loogle-scratch-test-show "q" "A.a")
    (let ((scratch (nael-loogle-scratch-test-scratch)))
      (with-current-buffer scratch
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert "-- edit\n"))
        (save-buffer)
        (should-not (buffer-modified-p))
        (should-not (file-exists-p buffer-file-name))
        (should-not (file-exists-p (expand-file-name
                                    ".lake" nael-loogle-scratch-test-root)))))))

;;;; The info view

(ert-deftest nael-loogle-scratch-test-placeholder-without-note ()
  "A placeholder section without a note is hidden."
  (nael-loogle-scratch-test-with
    (setq nael-loogle-scratch-test-served nil)
    (let ((results (nael-loogle-scratch-test-show "q" "A.a"))
          (view (nael-infoview--create-view " *nael-loogle-scratch-view*" nil)))
      (unwind-protect
          (with-current-buffer results
            (nael-infoview--relocate view results (point))
            (dolist (section (nael-infoview--view-sections view))
              (nael-infoview--fetch view section))
            (with-current-buffer (nael-infoview--view-buffer view)
              (should-not (nael-infoview--region 'loogle-signature))
              (should (nael-infoview--region 'loogle-type))))
        (kill-buffer (nael-infoview--view-buffer view))))))

(ert-deftest nael-loogle-scratch-test-placeholder-with-note ()
  "A hit that Lean does not know shows the note, and Loogle's type."
  (nael-loogle-scratch-test-with
    (let* ((results (nael-loogle-scratch-test-show "q" "Far.away"))
           (line (nael-loogle-scratch-test-line-of "Far.away"))
           (view (nael-infoview--create-view " *nael-loogle-scratch-view*" nil)))
      (nael-rpc-diagnostics-published
       (nael-loogle-scratch-test-scratch)
       (vector (nael-loogle-scratch-test-plain
                line 1 "Unknown identifier `Far.away`")))
      (unwind-protect
          (with-current-buffer results
            (nael-infoview--relocate view results (point))
            (dolist (section (nael-infoview--view-sections view))
              (nael-infoview--fetch view section))
            (nael-rpc-test-answer "textDocument/hover" nil)
            (nael-loogle-scratch-test-answer-rpc
             "Lean.Widget.getInteractiveDiagnostics"
             (vector (nael-loogle-scratch-test-diagnostic
                      line 1 "Unknown identifier `Far.away`")))
            (with-current-buffer (nael-infoview--view-buffer view)
              (let ((region (nael-infoview--region 'loogle-signature)))
                (should region)
                (should (string-match-p
                         "\\`Signature  (not imported here: Init.Prelude)\n*\\'"
                         (buffer-substring-no-properties (car region)
                                                         (cdr region)))))
              (should (nael-infoview--region 'loogle-type))))
        (kill-buffer (nael-infoview--view-buffer view))))))

(ert-deftest nael-loogle-scratch-test-location-function ()
  "The following view moves only when the location of point changes."
  (with-temp-buffer
    (insert "first line\nsecond line\n")
    (setq-local nael-infoview-location-function #'line-beginning-position)
    (goto-char 5)
    (should (= (nael-infoview--location-at) 1))
    (should (= (nael-infoview--location-at 15) 12))
    (should (= (nael-infoview--source-point (current-buffer)) 1))
    (let* ((view (nael-infoview--make-view :buffer (current-buffer)
                                           :following t
                                           :marker (copy-marker 1)
                                           :tick (buffer-chars-modified-tick)))
           (nael-infoview--following view)
           (relocated nil))
      (cl-letf (((symbol-function 'nael-infoview--visible-p) #'always)
                ((symbol-function 'nael-infoview--check-visibility) #'ignore)
                ((symbol-function 'nael-infoview--relocate)
                 (lambda (_view _buffer pos) (push pos relocated))))
        (goto-char 3)
        (nael-infoview--post-command)
        (should-not relocated)
        (goto-char 14)
        (nael-infoview--post-command)
        (should (equal relocated '(12))))))
  (with-temp-buffer
    (insert "abc")
    (goto-char 2)
    (should (= (nael-infoview--location-at) 2))))

(ert-deftest nael-loogle-scratch-test-results-location ()
  "In a buffer of results, the location is the start of the hit's name."
  (nael-loogle-scratch-test-with
    (setq nael-loogle-scratch-test-served nil)
    (let ((nael-loogle-group-by-module t)
          (results (nael-loogle-scratch-test-show "q" "A.a")))
      (with-current-buffer results
        (nael-loogle--goto-hit "A.a")
        (let ((start (point)))
          (end-of-line)
          (should (= (nael-infoview--location-at) start)))
        (goto-char (point-min))
        (should (= (nael-infoview--location-at) (point-min)))))))

(provide 'nael-loogle-scratch-test)

;;; nael-loogle-scratch-test.el ends here
