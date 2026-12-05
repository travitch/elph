;;; nael-infoview-messages-test.el --- Tests of the Messages section  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Rendering of Lean's interactive diagnostics, filtering by line,
;; folding of traces, the lazy loading of their children through the
;; fake RPC transport, and the ownership of the references involved.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-infoview-lean)

;;;; Fixtures

(defun nael-test-range (l1 c1 l2 c2)
  "Return the LSP range from L1:C1 to L2:C2."
  (list :start (list :line l1 :character c1)
        :end (list :line l2 :character c2)))

(defun nael-test-embed (embed)
  "Return EMBED as a message, in a tag with empty text."
  (list :tag (vector embed (nael-test-text ""))))

(defun nael-test-trace (indent cls msg collapsed children)
  "Return a trace embed; CHILDREN is (:strict [...]) or (:lazy REF)."
  (nael-test-embed (list :trace (list :indent indent :cls cls :msg msg
                                      :collapsed collapsed
                                      :children children))))

(defun nael-test-diagnostic (severity range message &optional full-range)
  "Return a diagnostic of SEVERITY at RANGE with MESSAGE."
  (append (list :range range :fullRange (or full-range range)
                :message message :source "Lean 4")
          (and severity (list :severity severity))))

(defconst nael-test-lazy-trace
  (nael-test-trace 0 "Meta.synthInstance"
                   (nael-test-append
                    (nael-test-text "✅️ ")
                    (nael-test-embed
                     (list :expr (nael-test-tag 4 "/" (nael-test-text
                                                       "Inhabited Nat")))))
                   t (list :lazy (nael-test-ref 50)))
  "A collapsed trace whose children must be fetched.")

(defconst nael-test-diagnostics
  (vector
   ;; On line 4, after the trace below.
   (nael-test-diagnostic
    1 (nael-test-range 4 2 4 9)
    (nael-test-append
     (nael-test-embed (list :expr (nael-test-text "Type mismatch")))
     (nael-test-embed (list :expr (nael-test-text "\n  ")))
     (nael-test-embed (list :expr (nael-test-tag 1 "/" (nael-test-text
                                                         "\"hello\""))))
     (nael-test-text "\nhas type\n  ")
     (nael-test-embed (list :expr (nael-test-tag 2 "/" (nael-test-text
                                                         "String"))))))
   ;; Starts above line 4 and ends below: on line 4 too.
   (nael-test-diagnostic
    1 (nael-test-range 2 30 3 0)
    (nael-test-append
     (nael-test-embed (list :expr (nael-test-text "unsolved goals")))
     (nael-test-text "\n")
     (nael-test-embed
      (list :goal (list :userName nil :goalPrefix "⊢ " :mvarId "m"
                        :ctx (nael-test-ref 3)
                        :hyps (vector (list :names ["n"] :fvarIds ["f"]
                                            :type (nael-test-text "Nat")))
                        :type (nael-test-text "n = n")))))
    (nael-test-range 2 30 5 6))
   ;; Two top-level traces, which the server does not separate.
   (nael-test-diagnostic
    3 (nael-test-range 4 0 4 20)
    (nael-test-append
     nael-test-lazy-trace
     (nael-test-trace
      0 "Meta.isDefEq" (nael-test-text "a =?= b") :json-false
      (list :strict
            (vector
             (nael-test-trace 2 "Meta.isDefEq.delta" (nael-test-text "unfold")
                              t (list :strict
                                      (vector (nael-test-text "x\n    y"))))
             (nael-test-trace 2 "Meta.isDefEq" (nael-test-text "done")
                              :json-false (list :strict [])))))))
   ;; A widget, shown as its fallback text.
   (nael-test-diagnostic
    2 (nael-test-range 4 10 4 12)
    (nael-test-embed
     (list :widget (list :wi (list :id "w" :javascriptHash "1")
                         :alt (nael-test-append
                               (nael-test-text "see ")
                               (nael-test-embed
                                (list :expr (nael-test-tag
                                             5 "/" (nael-test-text "foo")))))))))
   ;; On other lines: ends where line 4 begins, or on line 7.
   (nael-test-diagnostic 4 (nael-test-range 3 0 4 0) (nael-test-text "hint"))
   (nael-test-diagnostic 3 (nael-test-range 7 0 7 1) (nael-test-text "later")))
  "Interactive diagnostics, as `getInteractiveDiagnostics' returns them.")

(defconst nael-test-messages-line-4
  "3:31: error
unsolved goals
n : Nat
⊢ n = n

5:1: information
> [Meta.synthInstance] ✅️ Inhabited Nat
v [Meta.isDefEq] a =?= b
  > [Meta.isDefEq.delta] unfold
    [Meta.isDefEq] done

5:3: error
Type mismatch
  \"hello\"
has type
  String

5:11: warning
see foo"
  "The rendering of `nael-test-diagnostics' on line 4.")

(defmacro nael-test-with-indicators (&rest body)
  "Run BODY with ASCII fold indicators."
  (declare (indent 0) (debug t))
  `(let ((nael-infoview-lean-trace-indicators '(">" . "v")))
     ,@body))

;;;; Rendering

(ert-deftest nael-infoview-messages-test-on-line ()
  "Diagnostics are on the lines that their full range touches."
  (cl-flet ((on (diag line) (nael-infoview-lean-diagnostic-on-line-p
                             (aref nael-test-diagnostics diag) line)))
    (should (on 0 4))
    (should-not (on 0 3))
    (should (on 1 2))
    (should (on 1 4))
    (should (on 1 5))
    (should-not (on 1 6))
    ;; The end of a range is exclusive.
    (should (on 4 3))
    (should-not (on 4 4))))

(ert-deftest nael-infoview-messages-test-render ()
  (nael-test-with-indicators
    (let* ((diagnostics (seq-filter (lambda (d)
                                      (nael-infoview-lean-diagnostic-on-line-p
                                       d 4))
                                    nael-test-diagnostics))
           (s (nael-infoview-lean-render-messages diagnostics)))
      (should (equal (substring-no-properties s) nael-test-messages-line-4))
      (with-temp-buffer
        (insert s)
        (cl-flet ((prop-at (str prop)
                    (goto-char (point-min))
                    (search-forward str)
                    (get-text-property (match-beginning 0) prop)))
          (should (eq (prop-at "error" 'face) 'nael-infoview-lean-error))
          (should (eq (prop-at "information" 'face)
                      'nael-infoview-lean-information))
          (should (eq (prop-at "warning" 'face) 'nael-infoview-lean-warning))
          (should (eq (prop-at "5:11" 'face)
                      'nael-infoview-lean-message-position))
          ;; Expressions, including those in widgets and trace headings,
          ;; carry their subexpressions; goals are rendered as goals.
          (dolist (expr '(("\"hello\"" . 1) ("String" . 2) ("foo" . 5)
                          ("Inhabited Nat" . 4)))
            (should (equal (plist-get (car (prop-at (car expr)
                                                    'nael-infoview-lean-subexprs))
                                      :info)
                           (nael-test-ref (cdr expr)))))
          (should (eq (prop-at "⊢" 'face) 'nael-infoview-lean-goal-prefix))
          (should (equal (plist-get (prop-at "n : Nat" 'nael-infoview-lean-goal)
                                    :mvarId)
                         "m"))
          (should (equal (plist-get (plist-get (prop-at "see"
                                                        'nael-infoview-lean-diagnostic)
                                               :range)
                                    :start)
                         '(:line 4 :character 10)))
          ;; Headings of traces that have children can be toggled.
          (should (eq (prop-at "> [Meta.synthInstance]" 'keymap)
                      nael-infoview-lean-trace-map))
          (should-not (prop-at "[Meta.isDefEq] done" 'keymap))
          (should (eq (prop-at "[Meta.synthInstance]" 'face)
                      'nael-infoview-lean-trace-class))
          ;; The children of an expanded trace are marked as its own.
          (let ((outer (prop-at "v [Meta.isDefEq]" 'nael-infoview-lean-trace)))
            (should (equal (plist-get outer :cls) "Meta.isDefEq"))
            (should (equal (prop-at "> [Meta.isDefEq.delta]"
                                    'nael-infoview-lean-trace-children)
                           (list outer)))))))))

(ert-deftest nael-infoview-messages-test-plain ()
  "Messages without embeds, as without `hasWidgets', are shown as text."
  (should (equal (substring-no-properties
                  (nael-infoview-lean-render-messages
                   (list (nael-test-diagnostic nil (nael-test-range 0 0 0 1)
                                               (nael-test-text "a\n  b")))))
                 "1:1: message\na\n  b")))

(ert-deftest nael-infoview-messages-test-keys ()
  (dolist (key '("TAB" "RET" "<mouse-1>"))
    (should (eq (keymap-lookup nael-infoview-lean-trace-map key)
                #'nael-infoview-lean-toggle-trace))))

;;;; Views

(defvar nael-test-view nil
  "The view of the current `nael-test-with-messages-view'.")

(defun nael-test-messages-section ()
  "Return the Messages section of `nael-test-view'."
  (nael-infoview--section-of nael-test-view 'lean-messages))

(defun nael-test-fetch-messages (value)
  "Have the Messages section of the test view fetched and answered with VALUE."
  (nael-infoview--fetch nael-test-view (nael-test-messages-section))
  (should (equal (nael-rpc-test-pending-param 0 :method)
                 "Lean.Widget.getInteractiveDiagnostics"))
  (nael-rpc-test-answer "$/lean/rpc/call" value))

(defun nael-test-view-text ()
  "Return the text of the Messages section of the test view."
  (with-current-buffer (nael-infoview--view-buffer nael-test-view)
    (let ((region (nael-infoview--region 'lean-messages)))
      (buffer-substring-no-properties (car region) (cdr region)))))

(defun nael-test-released ()
  "Flush the releases; return the references released, as a list."
  (nael-rpc-flush-releases)
  (prog1 (cl-loop for entry in (reverse (nael-rpc-test-notifications
                                         "$/lean/rpc/release"))
                  append (append (plist-get (nth 2 entry) :refs) nil))
    (setq nael-rpc-test-log nil)))

(defun nael-test-toggle (heading)
  "Toggle the trace whose heading contains HEADING in the test view."
  (with-current-buffer (nael-infoview--view-buffer nael-test-view)
    (goto-char (point-min))
    (search-forward heading)
    (nael-infoview-lean-toggle-trace)))

(defmacro nael-test-with-messages-view (&rest body)
  "Run BODY with a pinned view of the Messages on line 4 of a test buffer.
The section has been fetched and answered with `nael-test-diagnostics'."
  (declare (indent 0) (debug t))
  `(nael-rpc-test-with-source
     (nael-test-with-indicators
       (insert (make-string 10 ?\n))
       (goto-char (point-min))
       (forward-line 4)
       ;; The fixtures' traces are the same objects in every test.
       (clrhash nael-infoview-lean--lazy-children)
       (let* ((nael-infoview-sources-alist '((nael-test-mode lean-messages)))
              (nael-test-view (nael-infoview--create-view " *nael-test-view*"
                                                          nil)))
         (unwind-protect
             (progn
               (cl-letf (((symbol-function 'derived-mode-p)
                          (lambda (&rest _) t)))
                 (nael-infoview--relocate nael-test-view (current-buffer)
                                          (point)))
               (nael-infoview--abort (nael-test-messages-section))
               (nael-infoview--fetch nael-test-view (nael-test-messages-section))
               (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
               (should (equal (nael-rpc-test-pending-param 0 :params)
                              '(:lineRange (:start 4 :end 5))))
               (nael-rpc-test-answer "$/lean/rpc/call" nael-test-diagnostics)
               ,@body)
           (when (buffer-live-p (nael-infoview--view-buffer nael-test-view))
             (kill-buffer (nael-infoview--view-buffer nael-test-view))))))))

(defconst nael-test-lazy-children
  (vector (nael-test-trace 2 "Meta.synthInstance"
                           (nael-test-embed
                            (list :expr (nael-test-tag 60 "/" (nael-test-text
                                                                "new goal"))))
                           t (list :lazy (nael-test-ref 61))))
  "The children of `nael-test-lazy-trace', as the server returns them.")

(ert-deftest nael-infoview-messages-test-view ()
  "The section shows the diagnostics on the line of its location."
  (nael-test-with-messages-view
    (should (equal (nael-test-view-text)
                   (concat "Messages\n" nael-test-messages-line-4 "\n\n")))))

(ert-deftest nael-infoview-messages-test-fold-strict ()
  "Traces fold in place; the state survives redraws of the section."
  (nael-test-with-messages-view
    (let ((buffer (nael-infoview--view-buffer nael-test-view)))
      (nael-test-toggle "[Meta.isDefEq.delta]")
      (should (string-search "  v [Meta.isDefEq.delta] unfold
    x
    y
    [Meta.isDefEq] done" (nael-test-view-text)))
      ;; Point stays where it was, on the heading.
      (with-current-buffer buffer
        (should (looking-back "v \\[Meta.isDefEq.delta\\]" (line-beginning-position))))
      ;; Collapsing the outer trace removes the inner one with it.
      (nael-test-toggle "[Meta.isDefEq] a =?= b")
      (should (string-search "> [Meta.isDefEq] a =?= b\n\n5:3: error"
                             (nael-test-view-text)))
      ;; Expanding renders the children afresh, collapsed as sent.
      (nael-test-toggle "[Meta.isDefEq] a =?= b")
      (should (equal (nael-test-view-text)
                     (concat "Messages\n" nael-test-messages-line-4 "\n\n")))
      (nael-test-toggle "[Meta.isDefEq.delta]")
      (let ((expanded (nael-test-view-text)))
        ;; Dimming redraws the section from its content: still expanded.
        (setf (nael-infoview--section-pending (nael-test-messages-section))
              (- (float-time) 10))
        (nael-infoview--redraw nael-test-view)
        (should (equal (nael-test-view-text)
                       (replace-regexp-in-string
                        "\\`Messages" "Messages  (updating…)" expanded t)))
        (with-current-buffer buffer
          (goto-char (point-min))
          (search-forward "    x")
          (should (memq 'nael-infoview-outdated
                        (ensure-list (get-text-property (1- (point)) 'face)))))
        ;; An identical response keeps the expanded rendering.
        (nael-test-released)
        (nael-test-fetch-messages nael-test-diagnostics)
        (should (equal (nael-test-view-text) expanded))
        ;; The new payload is the one released; the shown one is kept.
        (should (= (length (nael-test-released)) 6))
        (should (nael-rpc-result-live-p
                 (nael-infoview--section-payload
                  (nael-test-messages-section))))))))

(ert-deftest nael-infoview-messages-test-window-point ()
  "Folding above a window's point keeps it on the same text."
  (nael-test-with-messages-view
    (let ((buffer (nael-infoview--view-buffer nael-test-view))
          (window (split-window)))
      (with-current-buffer buffer
        (set-window-buffer window buffer)
        (goto-char (point-min))
        (search-forward "Type mismatch")
        (set-window-point window (match-beginning 0))
        (goto-char (point-min))
        (search-forward "[Meta.isDefEq] a =?= b")
        (nael-infoview-lean-toggle-trace)
        (should (looking-back (regexp-quote "[Meta.isDefEq] a =?= b")
                             (line-beginning-position)))
        (goto-char (window-point window))
        (should (looking-at "Type mismatch"))))))

(ert-deftest nael-infoview-messages-test-lazy ()
  "Lazy children are fetched once, shown, and released with the payload."
  (nael-test-with-messages-view
    (nael-test-toggle "[Meta.synthInstance]")
    (should (string-search "v [Meta.synthInstance] ✅️ Inhabited Nat\n  loading…\n"
                           (nael-test-view-text)))
    ;; In the session of the payload, at its position, with the reference.
    (should (equal (nael-rpc-test-pending-param 0 :method)
                   "Lean.Widget.lazyTraceChildrenToInteractive"))
    (should (equal (nael-rpc-test-pending-param 0 :params) (nael-test-ref 50)))
    (should (equal (nael-rpc-test-pending-param 0 :sessionId) "1"))
    (should (equal (nael-rpc-test-pending-param 0 :position)
                   '(:line 4 :character 0)))
    ;; Collapsing and expanding while loading sends no second request.
    (nael-test-toggle "[Meta.synthInstance]")
    (nael-test-toggle "[Meta.synthInstance]")
    (should (= 1 (length nael-rpc-test-pending)))
    (nael-rpc-test-answer "$/lean/rpc/call" nael-test-lazy-children)
    (should (string-search "v [Meta.synthInstance] ✅️ Inhabited Nat
  > [Meta.synthInstance] new goal
v [Meta.isDefEq]" (nael-test-view-text)))
    (with-current-buffer (nael-infoview--view-buffer nael-test-view)
      (goto-char (point-min))
      (search-forward "new goal")
      ;; The children carry the result holding their references.
      (let ((child (get-text-property (1- (point)) 'nael-infoview-lean-result)))
        (should (equal (nael-rpc-result-value child) nael-test-lazy-children))
        (should (memq child (nael-rpc-result-dependents
                             (nael-infoview--section-payload
                              (nael-test-messages-section)))))))
    ;; Collapsing and expanding again uses the children fetched.
    (nael-test-toggle "Inhabited Nat")
    (should-not (string-search "new goal" (nael-test-view-text)))
    (nael-test-toggle "Inhabited Nat")
    (should (null nael-rpc-test-pending))
    (should (string-search "> [Meta.synthInstance] new goal" (nael-test-view-text)))
    ;; Nested lazy children are fetched about the children's result.
    (nael-test-toggle "[Meta.synthInstance] new goal")
    (should (equal (nael-rpc-test-pending-param 0 :params) (nael-test-ref 61)))
    (nael-rpc-test-answer "$/lean/rpc/call"
                          (vector (nael-test-text "deep")
                                  (nael-test-embed
                                   (list :expr (nael-test-tag 62 "/"
                                                              (nael-test-text "e"))))))
    (should (string-search "  v [Meta.synthInstance] new goal\n    deep\n    e\n"
                           (nael-test-view-text)))
    (should-not (nael-test-released))
    ;; A new payload replaces the shown one: all is released.
    (nael-test-fetch-messages (vector (aref nael-test-diagnostics 0)))
    (should (equal (nael-test-view-text)
                   "Messages\n5:3: error
Type mismatch
  \"hello\"
has type
  String\n\n"))
    (let ((released (nael-test-released)))
      (should (equal (sort (mapcar (lambda (ref) (string-to-number (cadr ref)))
                                   released))
                     '(1 2 3 4 5 50 60 61 62))))))

(ert-deftest nael-infoview-messages-test-lazy-stale ()
  "Children arriving after their payload was replaced are released."
  (nael-test-with-messages-view
    (nael-test-toggle "[Meta.synthInstance]")
    (let ((lazy (car nael-rpc-test-pending)))
      (setq nael-rpc-test-pending nil)
      (nael-test-fetch-messages (vector (aref nael-test-diagnostics 2)))
      (should (string-search "> [Meta.synthInstance]" (nael-test-view-text)))
      (nael-test-released)
      (funcall (nth 2 lazy) nael-test-lazy-children)
      (should (equal (nael-test-released)
                     (list (nael-test-ref 60) (nael-test-ref 61))))
      (should-not (string-search "new goal" (nael-test-view-text)))
      ;; Expanding the new payload's trace fetches again.
      (nael-test-toggle "[Meta.synthInstance]")
      (should (equal (nael-rpc-test-pending-param 0 :params) (nael-test-ref 50))))))

(ert-deftest nael-infoview-messages-test-lazy-error ()
  "A failed fetch is reported in place; expanding again retries."
  (nael-test-with-messages-view
    (nael-test-toggle "[Meta.synthInstance]")
    (nael-rpc-test-answer "$/lean/rpc/call" nil '(:code -32603 :message "boom"))
    (should (string-search "v [Meta.synthInstance] ✅️ Inhabited Nat\n  error: boom\n"
                           (nael-test-view-text)))
    (nael-test-toggle "[Meta.synthInstance]")
    (should (string-search "> [Meta.synthInstance] ✅️ Inhabited Nat\nv"
                           (nael-test-view-text)))
    (nael-test-toggle "[Meta.synthInstance]")
    (should (equal (nael-rpc-test-pending-methods) '("$/lean/rpc/call")))))

(ert-deftest nael-infoview-messages-test-kill-view ()
  "Killing the view releases the payload and the children it adopted."
  (nael-test-with-messages-view
    (nael-test-toggle "[Meta.synthInstance]")
    (nael-rpc-test-answer "$/lean/rpc/call" nael-test-lazy-children)
    (nael-test-released)
    (kill-buffer (nael-infoview--view-buffer nael-test-view))
    (let ((released (nael-test-released)))
      (should (member (nael-test-ref 50) released))
      (should (member (nael-test-ref 61) released)))))

;;;; Refreshing

(ert-deftest nael-infoview-messages-test-refresh ()
  "Changed diagnostics refresh the section, coalesced, without moving."
  (nael-test-with-messages-view
    (let ((timer (lambda ()
                   (nael-infoview--section-timer (nael-test-messages-section)))))
      ;; Several notifications in a row: one query is due.
      (run-hook-with-args 'nael-rpc-diagnostics-functions (current-buffer))
      (let ((first (funcall timer)))
        (should (timerp first))
        (nael-rpc-diagnostics-changed (current-buffer))
        (should (eq (funcall timer) first))
        ;; Other buffers are not concerned.
        (with-temp-buffer (nael-rpc-diagnostics-changed (current-buffer)))
        (cancel-timer first)
        (apply (timer--function first) (timer--args first)))
      (should (equal (nael-rpc-test-pending-param 0 :params)
                     '(:lineRange (:start 4 :end 5))))
      ;; A refresh is not a relocation: nothing is dimmed meanwhile.
      (should-not (nael-infoview--section-pending (nael-test-messages-section)))
      ;; A notification while the query is in flight queries again.
      (nael-rpc-diagnostics-changed (current-buffer))
      (should (member '(cancel "$/lean/rpc/call") nael-rpc-test-log))
      (let ((next (funcall timer)))
        (cancel-timer next)
        (apply (timer--function next) (timer--args next)))
      (nael-rpc-test-answer "$/lean/rpc/call" [])
      ;; No diagnostics on the line: the section is hidden.
      (with-current-buffer (nael-infoview--view-buffer nael-test-view)
        (should-not (nael-infoview--region 'lean-messages))))))

;;; nael-infoview-messages-test.el ends here
