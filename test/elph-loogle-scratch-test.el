;;; elph-loogle-scratch-test.el --- Tests of the scratch document of Loogle hits  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The hidden Lean document in which each Loogle hit is checked, and
;; the info-view sources and commands that ask the language server
;; about hits through it.  A fake RPC transport serves an origin buffer
;; and the scratch documents; requests are answered by hand.  No Lean.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph)
(require 'elph-progress)
(require 'elph-loogle)
(require 'elph-infoview-lean)

;;;; Fixtures

(defconst elph-loogle-scratch-test-origin-name " *elph-loogle-origin*"
  "Name of the origin buffer that the fake transport serves.")

(defvar elph-loogle-scratch-test-served t
  "Whether the fake transport serves the origin buffer.")

(elph-rpc-register-transport
 (elph-rpc-make-transport
  :name 'elph-loogle-scratch-test
  :connection (lambda ()
                (and (or (elph-loogle--scratch-p)
                         (and elph-loogle-scratch-test-served
                              (equal (buffer-name)
                                     elph-loogle-scratch-test-origin-name)))
                     elph-rpc-test-connection))
  :live-p (lambda (_) elph-rpc-test-live)
  :position-params (lambda ()
                     (list :textDocument
                           (list :uri (if (elph-loogle--scratch-p)
                                          "file:///scratch.lean"
                                        "file:///origin.lean"))
                           :position (list :line (1- (line-number-at-pos))
                                           :character (current-column))))
  :request (lambda (_connection method params success error)
             (let ((r (list method params success error)))
               (setq elph-rpc-test-pending
                     (append elph-rpc-test-pending (list r)))
               (push (list 'request method) elph-rpc-test-log)
               (lambda ()
                 (push (list 'cancel method) elph-rpc-test-log)
                 (setq elph-rpc-test-pending
                       (delq r elph-rpc-test-pending)))))
  :notify (lambda (_connection method params)
            (push (list 'notify method params) elph-rpc-test-log))))

(defconst elph-loogle-scratch-test-header
  "/- Copyright -/
-- The imports:
import Init.Data.List
public import Std.Data.HashMap"
  "The header of the origin buffer.")

(defun elph-loogle-scratch-test-hit (name &optional module doc)
  "Return a hit named NAME, from MODULE."
  (list :name name :type "(n : ℕ) : ℕ" :module (or module "Init.Prelude")
        :doc doc))

(defun elph-loogle-scratch-test-result (query &rest names)
  "Return a result of QUERY whose hits are named NAMES."
  (list :query query
        :hits (vconcat (mapcar #'elph-loogle-scratch-test-hit names))
        :count (length names) :header "Found." :error nil
        :suggestions nil :failure nil))

(defvar elph-loogle-scratch-test-root nil
  "Root directory of the fake Lean project.")

(defmacro elph-loogle-scratch-test-with (&rest body)
  "Run BODY in an origin buffer served by the fake transport.
It is in `elph-mode', in a fake Lean project, with the header
`elph-loogle-scratch-test-header'.  Buffers of results and scratch
documents are killed afterwards."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (elph-grammar-ready-p))
     (let* ((elph-rpc-test-log nil)
            (elph-rpc-test-pending nil)
            (elph-rpc-test-live t)
            (elph-rpc--sessions nil)
            (elph-loogle-scratch-test-served t)
            (elph-loogle-scratch-test-root
             (file-name-as-directory (make-temp-file "elph-loogle-root" t)))
            (elph-loogle-show-infoview nil)
            (elph-loogle-scratch-imports 'origin)
            (elph-loogle-scratch-idle-time nil)
            (elph-loogle--scratches (make-hash-table :test #'equal))
            (elph-prepare-eglot nil)
            (elph-mode-hook nil))
       (write-region "leanprover/lean4:v4.36.0\n" nil
                     (expand-file-name "lean-toolchain"
                                       elph-loogle-scratch-test-root)
                     nil 'silent)
       (unwind-protect
           (with-current-buffer (get-buffer-create
                                 elph-loogle-scratch-test-origin-name)
             (setq default-directory elph-loogle-scratch-test-root)
             (elph-mode)
             (insert elph-loogle-scratch-test-header
                     "\n\ntheorem foo : True := trivial\n")
             ,@body)
         (dolist (buffer (buffer-list))
           (when (or (equal (buffer-name buffer)
                            elph-loogle-scratch-test-origin-name)
                     (elph-loogle--scratch-p buffer)
                     (eq (buffer-local-value 'major-mode buffer)
                         'elph-loogle-mode))
             (kill-buffer buffer)))
         (delete-directory elph-loogle-scratch-test-root t)
         (when (timerp elph-rpc--keep-alive-timer)
           (cancel-timer elph-rpc--keep-alive-timer)
           (setq elph-rpc--keep-alive-timer nil))))))

(defun elph-loogle-scratch-test-show (query &rest names)
  "Show results of QUERY with hits NAMES in a new buffer; return it.
Called in the origin buffer, which stays current."
  (save-window-excursion
    (save-current-buffer
      (elph-loogle-show-results
       query (apply #'elph-loogle-scratch-test-result query names) nil t))))

(defun elph-loogle-scratch-test-scratch ()
  "Return the scratch document of the fake project."
  (gethash elph-loogle-scratch-test-root elph-loogle--scratches))

(defun elph-loogle-scratch-test-line-of (name)
  "Return the 0-based line of NAME's `#check' in the scratch document."
  (with-current-buffer (elph-loogle-scratch-test-scratch)
    (1- (line-number-at-pos (gethash name elph-loogle--scratch-markers) t))))

(defun elph-loogle-scratch-test-request (results source name)
  "Call SOURCE's request at hit NAME of RESULTS; return a cell for the answer.
The cell's car becomes (STATUS . PAYLOAD) once answered."
  (let ((cell (list nil)))
    (with-current-buffer results
      (elph-loogle--goto-hit name)
      (funcall (elph-infoview-source-request (elph-infoview--source source))
               (lambda (status payload)
                 (setcar cell (cons status payload)))))
    cell))

(defun elph-loogle-scratch-test-answer-rpc (method result)
  "Answer the RPC handshake if it is pending, then METHOD with RESULT."
  (when (member "$/lean/rpc/connect" (elph-rpc-test-pending-methods))
    (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1")))
  (should (member "$/lean/rpc/call" (elph-rpc-test-pending-methods)))
  (let ((call (cl-find "$/lean/rpc/call" elph-rpc-test-pending
                       :key #'car :test #'equal)))
    (should (equal (plist-get (nth 1 call) :method) method)))
  (elph-rpc-test-answer "$/lean/rpc/call" result))

(defun elph-loogle-scratch-test-diagnostic (line severity message)
  "Return an interactive diagnostic on LINE with SEVERITY and MESSAGE."
  (list :range (list :start (list :line line :character 0)
                     :end (list :line line :character 6))
        :fullRange (list :start (list :line line :character 0)
                         :end (list :line line :character 6))
        :severity severity
        :message (list :text message)))

(defun elph-loogle-scratch-test-plain (line severity message)
  "Return a plain LSP diagnostic on LINE with SEVERITY and MESSAGE."
  (list :range (list :start (list :line line :character 0)
                     :end (list :line line :character 6))
        :severity severity :message message))

;;;; Headers and bodies

(ert-deftest elph-loogle-scratch-test-header ()
  "The header runs from the start to the last header command."
  (with-temp-buffer
    (insert "/- Copyright\n/- nested -/ -/\n-- comment\nmodule\n\n"
            "public import Foo.Bar\nmeta import Baz Qux\n"
            "import Init  -- trailing\n\n/-! Doc -/\ndef x := 1\nimport Late\n")
    (should (equal (elph-loogle-scratch-header)
                   (concat "/- Copyright\n/- nested -/ -/\n-- comment\nmodule\n\n"
                           "public import Foo.Bar\nmeta import Baz Qux\n"
                           "import Init  -- trailing"))))
  (with-temp-buffer
    (insert "-- No imports.\ndef x := 1\n")
    (should (equal (elph-loogle-scratch-header) "")))
  (with-temp-buffer
    (insert "prelude\nimport Init.Core\n")
    (should (equal (elph-loogle-scratch-header) "prelude\nimport Init.Core"))))

(ert-deftest elph-loogle-scratch-test-header-for ()
  "The header follows `elph-loogle-scratch-imports'."
  (let ((hits (vector (elph-loogle-scratch-test-hit "A.a" "Init.Data.List")
                      (elph-loogle-scratch-test-hit "B.b" "Mathlib.B")
                      (elph-loogle-scratch-test-hit "B.c" "Mathlib.B")
                      (elph-loogle-scratch-test-hit "_private.C.0.c" "Mathlib.C")
                      (elph-loogle-scratch-test-hit "D.d" "Mathlib.D")))
        (base "-- Hi\nimport Init.Data.List"))
    (let ((elph-loogle-scratch-imports 'origin))
      (should (equal (elph-loogle--scratch-header-for base hits) base)))
    (let ((elph-loogle-scratch-imports 'origin+hits))
      (should (equal (elph-loogle--scratch-header-for base hits)
                     (concat base "\nimport Mathlib.B\nimport Mathlib.D")))
      (should (equal (elph-loogle--scratch-header-for "" hits)
                     (concat "import Init.Data.List\nimport Mathlib.B\n"
                             "import Mathlib.D"))))
    (let ((elph-loogle-scratch-imports '("Mathlib")))
      (should (equal (elph-loogle--scratch-header-for base hits)
                     "import Mathlib")))))

(ert-deftest elph-loogle-scratch-test-checkable ()
  "Private, numeric and hygienic names cannot be referenced."
  (should (elph-loogle-checkable-p "Nat.succ"))
  (should (elph-loogle-checkable-p "«term_+_»"))
  (should (elph-loogle-checkable-p "List.map₂"))
  (should-not (elph-loogle-checkable-p "_private.Init.Data.0.foo"))
  (should-not (elph-loogle-checkable-p "Foo.0.bar"))
  (should-not (elph-loogle-checkable-p "Foo._@.Mod._hyg.12"))
  (should-not (elph-loogle-checkable-p "")))

(ert-deftest elph-loogle-scratch-test-document ()
  "Showing results makes a hidden scratch document checking each hit."
  (elph-loogle-scratch-test-with
    (elph-loogle-scratch-test-show "q" "Nat.succ" "_private.X.0.y" "«term_+_»")
    (let ((scratch (elph-loogle-scratch-test-scratch)))
      (should (buffer-live-p scratch))
      (with-current-buffer scratch
        (should (string-prefix-p " *elph-loogle-scratch " (buffer-name)))
        (should (derived-mode-p 'elph-mode))
        (should (equal buffer-file-name
                       (expand-file-name ".lake/elph/Loogle.lean"
                                         elph-loogle-scratch-test-root)))
        (should-not (buffer-modified-p))
        (should-not buffer-offer-save)
        (should-not (bound-and-true-p elph-infoview-mode))
        (should (equal (buffer-string)
                       (concat elph-loogle-scratch-test-header "\n\n"
                               "#check Nat.succ\n"
                               "-- _private.X.0.y (cannot be referenced)\n"
                               "#check «term_+_»\n")))
        (dolist (name '("Nat.succ" "«term_+_»"))
          (let ((marker (gethash name elph-loogle--scratch-markers)))
            (should (equal (buffer-substring marker (+ marker (length name)))
                           name))))
        (should-not (gethash "_private.X.0.y" elph-loogle--scratch-markers))))))

(ert-deftest elph-loogle-scratch-test-no-server ()
  "Without a language server for the origin, there is no scratch document."
  (elph-loogle-scratch-test-with
    (setq elph-loogle-scratch-test-served nil)
    (let ((results (elph-loogle-scratch-test-show "q" "Nat.succ")))
      (should-not (elph-loogle-scratch-test-scratch))
      (with-current-buffer results
        (should-not elph-loogle--scratch-root)
        (should-not (elph-loogle-hit-status (elph-loogle-hit-at))))
      (let ((cell (elph-loogle-scratch-test-request results 'loogle-signature
                                                    "Nat.succ")))
        (should (equal (car cell) '(ok)))
        (should-not (elph-loogle--describe-signature nil)))
      (should-not elph-rpc-test-pending))))

(ert-deftest elph-loogle-scratch-test-body-only ()
  "A new query replaces the body; the header is not touched."
  (elph-loogle-scratch-test-with
    (let ((results (elph-loogle-scratch-test-show "q1" "A.a" "A.b"))
          (scratch (elph-loogle-scratch-test-scratch))
          (changes nil))
      (with-current-buffer scratch
        (add-hook 'after-change-functions
                  (lambda (beg _end _len) (push beg changes)) nil t))
      (with-current-buffer results
        (elph-loogle-show-results
         "q2" (elph-loogle-scratch-test-result "q2" "B.a")))
      (with-current-buffer scratch
        (should changes)
        (should (cl-every (lambda (beg) (>= beg elph-loogle--scratch-body))
                          changes))
        (should (equal (buffer-string)
                       (concat elph-loogle-scratch-test-header "\n\n"
                               "#check B.a\n")))
        (should elph-loogle--scratch-dirty)
        (should-not (buffer-modified-p))))))

(ert-deftest elph-loogle-scratch-test-sharing ()
  "Buffers of results share the document; it is rewritten on demand."
  (elph-loogle-scratch-test-with
    (let* ((a (elph-loogle-scratch-test-show "qa" "A.a" "Common"))
           (b (elph-loogle-scratch-test-show "qb" "B.b" "Common"))
           (scratch (elph-loogle-scratch-test-scratch)))
      ;; B came last: the document checks its hits, and serves only B.
      (should (equal (elph-loogle--served-buffers scratch) (list b)))
      ;; A hit both share needs no rewriting.
      (with-current-buffer a
        (elph-loogle--goto-hit "Common")
        (should (elph-loogle-scratch-marker (elph-loogle-hit-at))))
      (should (equal (elph-loogle--served-buffers scratch) (list b)))
      ;; A hit of A only does.
      (with-current-buffer a
        (elph-loogle--goto-hit "A.a")
        (should (elph-loogle-scratch-marker (elph-loogle-hit-at))))
      (should (equal (elph-loogle--served-buffers scratch) (list a)))
      (with-current-buffer scratch
        (should (string-suffix-p "#check A.a\n#check Common\n"
                                 (buffer-string)))))))

;;;; What Lean says

(ert-deftest elph-loogle-scratch-test-signature ()
  "The signature is the `#check' output on the hit's line in the document."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "A.a" "A.b"))
           (line (elph-loogle-scratch-test-line-of "A.b"))
           (cell (elph-loogle-scratch-test-request results 'loogle-signature
                                                   "A.b")))
      (should (equal (elph-rpc-test-pending-methods) '("$/lean/rpc/connect")))
      (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
      (let ((call (car elph-rpc-test-pending)))
        (should (equal (plist-get (nth 1 call) :method)
                       "Lean.Widget.getInteractiveDiagnostics"))
        (should (equal (plist-get (plist-get (nth 1 call) :textDocument) :uri)
                       "file:///scratch.lean"))
        (should (equal (plist-get (nth 1 call) :position)
                       (list :line line :character 7)))
        (should (equal (plist-get (nth 1 call) :params)
                       (list :lineRange (list :start line :end (1+ line))))))
      (elph-rpc-test-answer
       "$/lean/rpc/call"
       (vector (elph-loogle-scratch-test-diagnostic
                line 3 "A.b {n : ℕ} : n = n")
               (elph-loogle-scratch-test-diagnostic
                (1- line) 3 "A.a : the line before")))
      (pcase-let ((`(,status . ,payload) (car cell))
                  (source (elph-infoview--source 'loogle-signature)))
        (should (eq status 'ok))
        (should (eq (plist-get payload :state) 'shown))
        (should (equal (substring-no-properties
                        (funcall (elph-infoview-source-render source) payload))
                       "A.b {n : ℕ} : n = n"))
        (should (elph-loogle--signature-key payload))
        (elph-loogle--release-signature payload)))))

(ert-deftest elph-loogle-scratch-test-errors-shown ()
  "Errors other than unknown names are shown with their severity."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "A.a"))
           (line (elph-loogle-scratch-test-line-of "A.a"))
           (cell (elph-loogle-scratch-test-request results 'loogle-signature
                                                   "A.a")))
      (elph-loogle-scratch-test-answer-rpc
       "Lean.Widget.getInteractiveDiagnostics"
       (vector (elph-loogle-scratch-test-diagnostic line 1 "ambiguous, possible interpretations")))
      (let ((text (substring-no-properties
                   (elph-loogle--render-signature (cdar cell)))))
        (should (string-match-p "error" text))
        (should (string-match-p "ambiguous" text))))))

(ert-deftest elph-loogle-scratch-test-unknown ()
  "Names that Lean does not know are dimmed, and noted as not imported."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "A.a" "Far.away"))
           (scratch (elph-loogle-scratch-test-scratch))
           (line (elph-loogle-scratch-test-line-of "Far.away")))
      (elph-rpc-diagnostics-published
       scratch
       (vector (elph-loogle-scratch-test-plain
                line 1 "Unknown identifier `Far.away`")
               (elph-loogle-scratch-test-plain
                (1- line) 3 "A.a : ℕ")))
      (with-current-buffer results
        (let ((dimmed (seq-filter (lambda (o)
                                    (overlay-get o 'elph-loogle-unavailable))
                                  (overlays-in (point-min) (point-max)))))
          (should (= (length dimmed) 1))
          (should (equal (elph-loogle-hit-name
                          (elph-loogle-hit-at (overlay-start (car dimmed))))
                         "Far.away")))
        (elph-loogle--goto-hit "Far.away")
        (should (eq (elph-loogle-hit-status (elph-loogle-hit-at)) 'unknown)))
      (let ((cell (elph-loogle-scratch-test-request results 'loogle-signature
                                                    "Far.away")))
        (elph-loogle-scratch-test-answer-rpc
         "Lean.Widget.getInteractiveDiagnostics"
         (vector (elph-loogle-scratch-test-diagnostic
                  line 1 "Unknown identifier `Far.away`")))
        (should (eq (plist-get (cdar cell) :state) 'unknown))
        (should-not (elph-loogle--render-signature (cdar cell)))
        (should (equal (elph-loogle--describe-signature (cdar cell))
                       "not imported here: Init.Prelude")))
      (let ((cell (elph-loogle-scratch-test-request results 'loogle-module
                                                    "Far.away")))
        (should (eq (plist-get (cdar cell) :status) 'unknown))
        (should (string-match-p "not imported here"
                                (elph-loogle--render-module (cdar cell))))))))

(ert-deftest elph-loogle-scratch-test-elaborating ()
  "Until the server has checked a line, its hit is being elaborated."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "A.a"))
           (scratch (elph-loogle-scratch-test-scratch))
           (cell (elph-loogle-scratch-test-request results 'loogle-signature
                                                   "A.a")))
      (elph-loogle-scratch-test-answer-rpc
       "Lean.Widget.getInteractiveDiagnostics" [])
      (should (eq (plist-get (cdar cell) :state) 'elaborating))
      (should (equal (elph-loogle--describe-signature (cdar cell))
                     "elaborating…"))
      (with-current-buffer results
        (should (eq (elph-loogle-hit-status (elph-loogle-hit-at))
                    'elaborating)))
      ;; The server reports that it is done.
      (elph-progress-update scratch nil)
      (with-current-buffer scratch
        (should-not elph-loogle--scratch-dirty))
      (with-current-buffer results
        (should (eq (elph-loogle-hit-status (elph-loogle-hit-at)) 'known)))
      (with-current-buffer scratch (elph-progress-clear)))))

(ert-deftest elph-loogle-scratch-test-header-error ()
  "An error in the header is the note of every hit."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "A.a"))
           (scratch (elph-loogle-scratch-test-scratch)))
      (elph-rpc-diagnostics-published
       scratch (vector (elph-loogle-scratch-test-plain
                        2 1 "unknown module prefix 'Std'\nmore")))
      (with-current-buffer scratch
        (should (equal elph-loogle--scratch-header-error
                       "unknown module prefix 'Std'")))
      (with-current-buffer results
        (should (eq (elph-loogle-hit-status (elph-loogle-hit-at))
                    'header-error)))
      (let ((cell (elph-loogle-scratch-test-request results 'loogle-signature
                                                    "A.a")))
        (elph-loogle-scratch-test-answer-rpc
         "Lean.Widget.getInteractiveDiagnostics" [])
        (should (equal (elph-loogle--describe-signature (cdar cell))
                       "imports failed: unknown module prefix 'Std'"))))))

(ert-deftest elph-loogle-scratch-test-refresh ()
  "Changes of the document's diagnostics refresh the buffers it serves."
  (elph-loogle-scratch-test-with
    (let* ((a (elph-loogle-scratch-test-show "qa" "A.a"))
           (b (elph-loogle-scratch-test-show "qb" "B.b"))
           (scratch (elph-loogle-scratch-test-scratch))
           (refreshed nil))
      (cl-letf (((symbol-function 'elph-infoview-refresh-source)
                 (lambda (buffer source)
                   (when (memq source elph-loogle-infoview-sources)
                     (push (cons buffer source) refreshed)))))
        (elph-rpc-diagnostics-changed scratch)
        (elph-rpc-diagnostics-changed (get-buffer
                                       elph-loogle-scratch-test-origin-name)))
      (should (equal (sort (mapcar #'cdr refreshed) #'string<)
                     '(loogle-doc loogle-module loogle-signature)))
      (should (cl-every (lambda (entry) (eq (car entry) b)) refreshed))
      (should-not (assq a refreshed)))))

(ert-deftest elph-loogle-scratch-test-doc ()
  "The documentation is the hover of the name, or else Loogle's."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "A.a" "A.b"))
           (line (elph-loogle-scratch-test-line-of "A.a"))
           (cell (elph-loogle-scratch-test-request results 'loogle-doc "A.a")))
      (should (equal (elph-rpc-test-pending-methods) '("textDocument/hover")))
      (should (equal (elph-rpc-test-pending-param 0 :position)
                     (list :line line :character 7)))
      (elph-rpc-test-answer "textDocument/hover"
                            '(:contents (:kind "markdown" :value "Lean's doc")))
      (should (equal (plist-get (cdar cell) :hover)
                     '(:contents (:kind "markdown" :value "Lean's doc"))))
      (let ((elph-infoview-lean-hover-markdown-mode nil))
        (should (string-match-p "Lean's doc"
                                (elph-loogle--render-doc (cdar cell)))))
      ;; No hover: Loogle's docstring.
      (let ((cell (elph-loogle-scratch-test-request results 'loogle-doc "A.b")))
        (elph-rpc-test-answer "textDocument/hover" nil)
        (should (equal (cdar cell) (list :name "A.b" :doc nil)))))))

(ert-deftest elph-loogle-scratch-test-definition ()
  "RET asks the server for the definition, else looks for the source."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "A.a" "A.b"))
           (file (expand-file-name "Def.lean" elph-loogle-scratch-test-root))
           (fallback nil))
      (write-region "line 0\n  def A.a := 1\n" nil file nil 'silent)
      (save-window-excursion
        (with-current-buffer results
          (elph-loogle--goto-hit "A.a")
          (elph-loogle-goto-definition (elph-loogle-hit-at)))
        (should (equal (elph-rpc-test-pending-methods)
                       '("textDocument/definition")))
        (elph-rpc-test-answer
         "textDocument/definition"
         (vector (list :uri (concat "file://" file)
                       :range (list :start (list :line 1 :character 6)
                                    :end (list :line 1 :character 9)))))
        (should (equal (buffer-file-name) file))
        (should (looking-at "A\\.a := 1"))
        (kill-buffer))
      ;; No answer from the server: the source is looked for.
      (cl-letf (((symbol-function 'elph-loogle-goto-source)
                 (lambda (hit) (push (elph-loogle-hit-name hit) fallback) t)))
        (with-current-buffer results
          (elph-loogle--goto-hit "A.b")
          (elph-loogle-goto-definition (elph-loogle-hit-at)))
        (elph-rpc-test-answer "textDocument/definition" [])
        (should (equal fallback '("A.b")))
        ;; Hits that cannot be referenced go to the source at once.
        (setq elph-loogle-scratch-test-served nil)
        (let ((other (with-current-buffer elph-loogle-scratch-test-origin-name
                       (elph-loogle-scratch-test-show "q2" "C.c"))))
          (with-current-buffer other
            (elph-loogle-goto-definition (elph-loogle-hit-at))))
        (should (equal fallback '("C.c" "A.b")))))))

;;;; Lifetime and saving

(ert-deftest elph-loogle-scratch-test-lifetime ()
  "The document goes with the last buffer of results, or when unused."
  (elph-loogle-scratch-test-with
    (let ((a (elph-loogle-scratch-test-show "qa" "A.a"))
          (b (elph-loogle-scratch-test-show "qb" "B.b"))
          (scratch (elph-loogle-scratch-test-scratch)))
      (kill-buffer a)
      (should (buffer-live-p scratch))
      (kill-buffer b)
      (should-not (buffer-live-p scratch))
      (should-not (elph-loogle-scratch-test-scratch))))
  (elph-loogle-scratch-test-with
    (let* ((elph-loogle-scratch-idle-time 0.05)
           (results (elph-loogle-scratch-test-show "q" "A.a"))
           (scratch (elph-loogle-scratch-test-scratch)))
      (should (buffer-live-p scratch))
      (let ((deadline (+ (float-time) 2)))
        (while (and (buffer-live-p scratch) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (should-not (buffer-live-p scratch))
      ;; Made again when needed.
      (with-current-buffer results
        (should (elph-loogle-scratch-marker (elph-loogle-hit-at))))
      (should (buffer-live-p (elph-loogle-scratch-test-scratch))))))

(ert-deftest elph-loogle-scratch-test-never-saved ()
  "Saving the document writes nothing."
  (elph-loogle-scratch-test-with
    (elph-loogle-scratch-test-show "q" "A.a")
    (let ((scratch (elph-loogle-scratch-test-scratch)))
      (with-current-buffer scratch
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert "-- edit\n"))
        (save-buffer)
        (should-not (buffer-modified-p))
        (should-not (file-exists-p buffer-file-name))
        (should-not (file-exists-p (expand-file-name
                                    ".lake" elph-loogle-scratch-test-root)))))))

;;;; The info view

(ert-deftest elph-loogle-scratch-test-placeholder-without-note ()
  "A placeholder section without a note is hidden."
  (elph-loogle-scratch-test-with
    (setq elph-loogle-scratch-test-served nil)
    (let ((results (elph-loogle-scratch-test-show "q" "A.a"))
          (view (elph-infoview--create-view " *elph-loogle-scratch-view*" nil)))
      (unwind-protect
          (with-current-buffer results
            (elph-infoview--relocate view results (point))
            (dolist (section (elph-infoview--view-sections view))
              (elph-infoview--fetch view section))
            (with-current-buffer (elph-infoview--view-buffer view)
              (should-not (elph-infoview--region 'loogle-signature))
              (should (elph-infoview--region 'loogle-type))))
        (kill-buffer (elph-infoview--view-buffer view))))))

(ert-deftest elph-loogle-scratch-test-placeholder-with-note ()
  "A hit that Lean does not know shows the note, and Loogle's type."
  (elph-loogle-scratch-test-with
    (let* ((results (elph-loogle-scratch-test-show "q" "Far.away"))
           (line (elph-loogle-scratch-test-line-of "Far.away"))
           (view (elph-infoview--create-view " *elph-loogle-scratch-view*" nil)))
      (elph-rpc-diagnostics-published
       (elph-loogle-scratch-test-scratch)
       (vector (elph-loogle-scratch-test-plain
                line 1 "Unknown identifier `Far.away`")))
      (unwind-protect
          (with-current-buffer results
            (elph-infoview--relocate view results (point))
            (dolist (section (elph-infoview--view-sections view))
              (elph-infoview--fetch view section))
            (elph-rpc-test-answer "textDocument/hover" nil)
            (elph-loogle-scratch-test-answer-rpc
             "Lean.Widget.getInteractiveDiagnostics"
             (vector (elph-loogle-scratch-test-diagnostic
                      line 1 "Unknown identifier `Far.away`")))
            (with-current-buffer (elph-infoview--view-buffer view)
              (let ((region (elph-infoview--region 'loogle-signature)))
                (should region)
                (should (string-match-p
                         "\\`Signature  (not imported here: Init.Prelude)\n*\\'"
                         (buffer-substring-no-properties (car region)
                                                         (cdr region)))))
              (should (elph-infoview--region 'loogle-type))))
        (kill-buffer (elph-infoview--view-buffer view))))))

(ert-deftest elph-loogle-scratch-test-location-function ()
  "The following view moves only when the location of point changes."
  (with-temp-buffer
    (insert "first line\nsecond line\n")
    (setq-local elph-infoview-location-function #'line-beginning-position)
    (goto-char 5)
    (should (= (elph-infoview--location-at) 1))
    (should (= (elph-infoview--location-at 15) 12))
    (should (= (elph-infoview--source-point (current-buffer)) 1))
    (let* ((view (elph-infoview--make-view :buffer (current-buffer)
                                           :following t
                                           :marker (copy-marker 1)
                                           :tick (buffer-chars-modified-tick)))
           (elph-infoview--following view)
           (relocated nil))
      (cl-letf (((symbol-function 'elph-infoview--visible-p) #'always)
                ((symbol-function 'elph-infoview--check-visibility) #'ignore)
                ((symbol-function 'elph-infoview--relocate)
                 (lambda (_view _buffer pos) (push pos relocated))))
        (goto-char 3)
        (elph-infoview--post-command)
        (should-not relocated)
        (goto-char 14)
        (elph-infoview--post-command)
        (should (equal relocated '(12))))))
  (with-temp-buffer
    (insert "abc")
    (goto-char 2)
    (should (= (elph-infoview--location-at) 2))))

(ert-deftest elph-loogle-scratch-test-results-location ()
  "In a buffer of results, the location is the start of the hit's name."
  (elph-loogle-scratch-test-with
    (setq elph-loogle-scratch-test-served nil)
    (let ((elph-loogle-group-by-module t)
          (results (elph-loogle-scratch-test-show "q" "A.a")))
      (with-current-buffer results
        (elph-loogle--goto-hit "A.a")
        (let ((start (point)))
          (end-of-line)
          (should (= (elph-infoview--location-at) start)))
        (goto-char (point-min))
        (should (= (elph-infoview--location-at) (point-min)))))))

(provide 'elph-loogle-scratch-test)

;;; elph-loogle-scratch-test.el ends here
