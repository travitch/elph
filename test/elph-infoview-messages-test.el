;;; elph-infoview-messages-test.el --- Tests of the Messages section  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Rendering of Lean's interactive diagnostics, filtering by line,
;; folding of traces, the lazy loading of their children through the
;; fake RPC transport, and the ownership of the references involved.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-infoview-lean)

;;;; Fixtures

(defun elph-test-range (l1 c1 l2 c2)
  "Return the LSP range from L1:C1 to L2:C2."
  (list :start (list :line l1 :character c1)
        :end (list :line l2 :character c2)))

(defun elph-test-embed (embed)
  "Return EMBED as a message, in a tag with empty text."
  (list :tag (vector embed (elph-test-text ""))))

(defun elph-test-trace (indent cls msg collapsed children)
  "Return a trace embed; CHILDREN is (:strict [...]) or (:lazy REF)."
  (elph-test-embed (list :trace (list :indent indent :cls cls :msg msg
                                      :collapsed collapsed
                                      :children children))))

(defun elph-test-diagnostic (severity range message &optional full-range)
  "Return a diagnostic of SEVERITY at RANGE with MESSAGE."
  (append (list :range range :fullRange (or full-range range)
                :message message :source "Lean 4")
          (and severity (list :severity severity))))

(defconst elph-test-lazy-trace
  (elph-test-trace 0 "Meta.synthInstance"
                   (elph-test-append
                    (elph-test-text "✅️ ")
                    (elph-test-embed
                     (list :expr (elph-test-tag 4 "/" (elph-test-text
                                                       "Inhabited Nat")))))
                   t (list :lazy (elph-test-ref 50)))
  "A collapsed trace whose children must be fetched.")

(defconst elph-test-diagnostics
  (vector
   ;; On line 4, after the trace below.
   (elph-test-diagnostic
    1 (elph-test-range 4 2 4 9)
    (elph-test-append
     (elph-test-embed (list :expr (elph-test-text "Type mismatch")))
     (elph-test-embed (list :expr (elph-test-text "\n  ")))
     (elph-test-embed (list :expr (elph-test-tag 1 "/" (elph-test-text
                                                         "\"hello\""))))
     (elph-test-text "\nhas type\n  ")
     (elph-test-embed (list :expr (elph-test-tag 2 "/" (elph-test-text
                                                         "String"))))))
   ;; Starts above line 4 and ends below: on line 4 too.
   (elph-test-diagnostic
    1 (elph-test-range 2 30 3 0)
    (elph-test-append
     (elph-test-embed (list :expr (elph-test-text "unsolved goals")))
     (elph-test-text "\n")
     (elph-test-embed
      (list :goal (list :userName nil :goalPrefix "⊢ " :mvarId "m"
                        :ctx (elph-test-ref 3)
                        :hyps (vector (list :names ["n"] :fvarIds ["f"]
                                            :type (elph-test-text "Nat")))
                        :type (elph-test-text "n = n")))))
    (elph-test-range 2 30 5 6))
   ;; Two top-level traces, which the server does not separate.
   (elph-test-diagnostic
    3 (elph-test-range 4 0 4 20)
    (elph-test-append
     elph-test-lazy-trace
     (elph-test-trace
      0 "Meta.isDefEq" (elph-test-text "a =?= b") :json-false
      (list :strict
            (vector
             (elph-test-trace 2 "Meta.isDefEq.delta" (elph-test-text "unfold")
                              t (list :strict
                                      (vector (elph-test-text "x\n    y"))))
             (elph-test-trace 2 "Meta.isDefEq" (elph-test-text "done")
                              :json-false (list :strict [])))))))
   ;; A widget, shown as its fallback text.
   (elph-test-diagnostic
    2 (elph-test-range 4 10 4 12)
    (elph-test-embed
     (list :widget (list :wi (list :id "w" :javascriptHash "1")
                         :alt (elph-test-append
                               (elph-test-text "see ")
                               (elph-test-embed
                                (list :expr (elph-test-tag
                                             5 "/" (elph-test-text "foo")))))))))
   ;; On other lines: ends where line 4 begins, or on line 7.
   (elph-test-diagnostic 4 (elph-test-range 3 0 4 0) (elph-test-text "hint"))
   (elph-test-diagnostic 3 (elph-test-range 7 0 7 1) (elph-test-text "later")))
  "Interactive diagnostics, as `getInteractiveDiagnostics' returns them.")

(defconst elph-test-messages-line-4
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
  "The rendering of `elph-test-diagnostics' on line 4.")

(defmacro elph-test-with-indicators (&rest body)
  "Run BODY with ASCII fold indicators."
  (declare (indent 0) (debug t))
  `(let ((elph-infoview-lean-trace-indicators '(">" . "v")))
     ,@body))

;;;; Rendering

(ert-deftest elph-infoview-messages-test-on-line ()
  "Diagnostics are on the lines that their full range touches."
  (cl-flet ((on (diag line) (elph-infoview-lean-diagnostic-on-line-p
                             (aref elph-test-diagnostics diag) line)))
    (should (on 0 4))
    (should-not (on 0 3))
    (should (on 1 2))
    (should (on 1 4))
    (should (on 1 5))
    (should-not (on 1 6))
    ;; The end of a range is exclusive.
    (should (on 4 3))
    (should-not (on 4 4))))

(ert-deftest elph-infoview-messages-test-render ()
  (elph-test-with-indicators
    (let* ((diagnostics (seq-filter (lambda (d)
                                      (elph-infoview-lean-diagnostic-on-line-p
                                       d 4))
                                    elph-test-diagnostics))
           (s (elph-infoview-lean-render-messages diagnostics)))
      (should (equal (substring-no-properties s) elph-test-messages-line-4))
      (with-temp-buffer
        (insert s)
        (cl-flet ((prop-at (str prop)
                    (goto-char (point-min))
                    (search-forward str)
                    (get-text-property (match-beginning 0) prop)))
          (should (eq (prop-at "error" 'face) 'elph-infoview-lean-error))
          (should (eq (prop-at "information" 'face)
                      'elph-infoview-lean-information))
          (should (eq (prop-at "warning" 'face) 'elph-infoview-lean-warning))
          (should (eq (prop-at "5:11" 'face)
                      'elph-infoview-lean-message-position))
          ;; Expressions, including those in widgets and trace headings,
          ;; carry their subexpressions; goals are rendered as goals.
          (dolist (expr '(("\"hello\"" . 1) ("String" . 2) ("foo" . 5)
                          ("Inhabited Nat" . 4)))
            (should (equal (plist-get (car (prop-at (car expr)
                                                    'elph-infoview-lean-subexprs))
                                      :info)
                           (elph-test-ref (cdr expr)))))
          (should (eq (prop-at "⊢" 'face) 'elph-infoview-lean-goal-prefix))
          (should (equal (plist-get (prop-at "n : Nat" 'elph-infoview-lean-goal)
                                    :mvarId)
                         "m"))
          (should (equal (plist-get (plist-get (prop-at "see"
                                                        'elph-infoview-lean-diagnostic)
                                               :range)
                                    :start)
                         '(:line 4 :character 10)))
          ;; Headings of traces that have children can be toggled.
          (should (eq (prop-at "> [Meta.synthInstance]" 'keymap)
                      elph-infoview-lean-trace-map))
          (should-not (prop-at "[Meta.isDefEq] done" 'keymap))
          (should (eq (prop-at "[Meta.synthInstance]" 'face)
                      'elph-infoview-lean-trace-class))
          ;; The children of an expanded trace are marked as its own.
          (let ((outer (prop-at "v [Meta.isDefEq]" 'elph-infoview-lean-trace)))
            (should (equal (plist-get outer :cls) "Meta.isDefEq"))
            (should (equal (prop-at "> [Meta.isDefEq.delta]"
                                    'elph-infoview-lean-trace-children)
                           (list outer)))))))))

(ert-deftest elph-infoview-messages-test-plain ()
  "Messages without embeds, as without `hasWidgets', are shown as text."
  (should (equal (substring-no-properties
                  (elph-infoview-lean-render-messages
                   (list (elph-test-diagnostic nil (elph-test-range 0 0 0 1)
                                               (elph-test-text "a\n  b")))))
                 "1:1: message\na\n  b")))

(ert-deftest elph-infoview-messages-test-keys ()
  (dolist (key '("TAB" "RET" "<mouse-1>"))
    (should (eq (keymap-lookup elph-infoview-lean-trace-map key)
                #'elph-infoview-lean-toggle-trace))))

;;;; Views

(defvar elph-test-view nil
  "The view of the current `elph-test-with-messages-view'.")

(defun elph-test-messages-section ()
  "Return the Messages section of `elph-test-view'."
  (elph-infoview--section-of elph-test-view 'lean-messages))

(defun elph-test-fetch-messages (value)
  "Have the Messages section of the test view fetched and answered with VALUE."
  (elph-infoview--fetch elph-test-view (elph-test-messages-section))
  (should (equal (elph-rpc-test-pending-param 0 :method)
                 "Lean.Widget.getInteractiveDiagnostics"))
  (elph-rpc-test-answer "$/lean/rpc/call" value))

(defun elph-test-view-text ()
  "Return the text of the Messages section of the test view."
  (with-current-buffer (elph-infoview--view-buffer elph-test-view)
    (let ((region (elph-infoview--region 'lean-messages)))
      (buffer-substring-no-properties (car region) (cdr region)))))

(defun elph-test-released ()
  "Flush the releases; return the references released, as a list."
  (elph-rpc-flush-releases)
  (prog1 (cl-loop for entry in (reverse (elph-rpc-test-notifications
                                         "$/lean/rpc/release"))
                  append (append (plist-get (nth 2 entry) :refs) nil))
    (setq elph-rpc-test-log nil)))

(defun elph-test-toggle (heading)
  "Toggle the trace whose heading contains HEADING in the test view."
  (with-current-buffer (elph-infoview--view-buffer elph-test-view)
    (goto-char (point-min))
    (search-forward heading)
    (elph-infoview-lean-toggle-trace)))

(defmacro elph-test-with-messages-view (&rest body)
  "Run BODY with a pinned view of the Messages on line 4 of a test buffer.
The section has been fetched and answered with `elph-test-diagnostics'."
  (declare (indent 0) (debug t))
  `(elph-rpc-test-with-source
     (elph-test-with-indicators
       (insert (make-string 10 ?\n))
       (goto-char (point-min))
       (forward-line 4)
       ;; The fixtures' traces are the same objects in every test.
       (clrhash elph-infoview-lean--lazy-children)
       (let* ((elph-infoview-sources-alist '((elph-test-mode lean-messages)))
              (elph-test-view (elph-infoview--create-view " *elph-test-view*"
                                                          nil)))
         (unwind-protect
             (progn
               (cl-letf (((symbol-function 'derived-mode-p)
                          (lambda (&rest _) t)))
                 (elph-infoview--relocate elph-test-view (current-buffer)
                                          (point)))
               (elph-infoview--abort (elph-test-messages-section))
               (elph-infoview--fetch elph-test-view (elph-test-messages-section))
               (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
               (should (equal (elph-rpc-test-pending-param 0 :params)
                              '(:lineRange (:start 4 :end 5))))
               (elph-rpc-test-answer "$/lean/rpc/call" elph-test-diagnostics)
               ,@body)
           (when (buffer-live-p (elph-infoview--view-buffer elph-test-view))
             (kill-buffer (elph-infoview--view-buffer elph-test-view))))))))

(defconst elph-test-lazy-children
  (vector (elph-test-trace 2 "Meta.synthInstance"
                           (elph-test-embed
                            (list :expr (elph-test-tag 60 "/" (elph-test-text
                                                                "new goal"))))
                           t (list :lazy (elph-test-ref 61))))
  "The children of `elph-test-lazy-trace', as the server returns them.")

(ert-deftest elph-infoview-messages-test-view ()
  "The section shows the diagnostics on the line of its location."
  (elph-test-with-messages-view
    (should (equal (elph-test-view-text)
                   (concat "Messages\n" elph-test-messages-line-4 "\n\n")))))

(ert-deftest elph-infoview-messages-test-fold-strict ()
  "Traces fold in place; the state survives redraws of the section."
  (elph-test-with-messages-view
    (let ((buffer (elph-infoview--view-buffer elph-test-view)))
      (elph-test-toggle "[Meta.isDefEq.delta]")
      (should (string-search "  v [Meta.isDefEq.delta] unfold
    x
    y
    [Meta.isDefEq] done" (elph-test-view-text)))
      ;; Point stays where it was, on the heading.
      (with-current-buffer buffer
        (should (looking-back "v \\[Meta.isDefEq.delta\\]" (line-beginning-position))))
      ;; Collapsing the outer trace removes the inner one with it.
      (elph-test-toggle "[Meta.isDefEq] a =?= b")
      (should (string-search "> [Meta.isDefEq] a =?= b\n\n5:3: error"
                             (elph-test-view-text)))
      ;; Expanding renders the children afresh, collapsed as sent.
      (elph-test-toggle "[Meta.isDefEq] a =?= b")
      (should (equal (elph-test-view-text)
                     (concat "Messages\n" elph-test-messages-line-4 "\n\n")))
      (elph-test-toggle "[Meta.isDefEq.delta]")
      (let ((expanded (elph-test-view-text)))
        ;; Dimming redraws the section from its content: still expanded.
        (setf (elph-infoview--section-pending (elph-test-messages-section))
              (- (float-time) 10))
        (elph-infoview--redraw elph-test-view)
        (should (equal (elph-test-view-text)
                       (replace-regexp-in-string
                        "\\`Messages" "Messages  (updating…)" expanded t)))
        (with-current-buffer buffer
          (goto-char (point-min))
          (search-forward "    x")
          (should (memq 'elph-infoview-outdated
                        (ensure-list (get-text-property (1- (point)) 'face)))))
        ;; An identical response keeps the expanded rendering.
        (elph-test-released)
        (elph-test-fetch-messages elph-test-diagnostics)
        (should (equal (elph-test-view-text) expanded))
        ;; The new payload is the one released; the shown one is kept.
        (should (= (length (elph-test-released)) 6))
        (should (elph-rpc-result-live-p
                 (elph-infoview--section-payload
                  (elph-test-messages-section))))))))

(ert-deftest elph-infoview-messages-test-window-point ()
  "Folding above a window's point keeps it on the same text."
  (elph-test-with-messages-view
    (let ((buffer (elph-infoview--view-buffer elph-test-view))
          (window (split-window)))
      (with-current-buffer buffer
        (set-window-buffer window buffer)
        (goto-char (point-min))
        (search-forward "Type mismatch")
        (set-window-point window (match-beginning 0))
        (goto-char (point-min))
        (search-forward "[Meta.isDefEq] a =?= b")
        (elph-infoview-lean-toggle-trace)
        (should (looking-back (regexp-quote "[Meta.isDefEq] a =?= b")
                             (line-beginning-position)))
        (goto-char (window-point window))
        (should (looking-at "Type mismatch"))))))

(ert-deftest elph-infoview-messages-test-lazy ()
  "Lazy children are fetched once, shown, and released with the payload."
  (elph-test-with-messages-view
    (elph-test-toggle "[Meta.synthInstance]")
    (should (string-search "v [Meta.synthInstance] ✅️ Inhabited Nat\n  loading…\n"
                           (elph-test-view-text)))
    ;; In the session of the payload, at its position, with the reference.
    (should (equal (elph-rpc-test-pending-param 0 :method)
                   "Lean.Widget.lazyTraceChildrenToInteractive"))
    (should (equal (elph-rpc-test-pending-param 0 :params) (elph-test-ref 50)))
    (should (equal (elph-rpc-test-pending-param 0 :sessionId) "1"))
    (should (equal (elph-rpc-test-pending-param 0 :position)
                   '(:line 4 :character 0)))
    ;; Collapsing and expanding while loading sends no second request.
    (elph-test-toggle "[Meta.synthInstance]")
    (elph-test-toggle "[Meta.synthInstance]")
    (should (= 1 (length elph-rpc-test-pending)))
    (elph-rpc-test-answer "$/lean/rpc/call" elph-test-lazy-children)
    (should (string-search "v [Meta.synthInstance] ✅️ Inhabited Nat
  > [Meta.synthInstance] new goal
v [Meta.isDefEq]" (elph-test-view-text)))
    (with-current-buffer (elph-infoview--view-buffer elph-test-view)
      (goto-char (point-min))
      (search-forward "new goal")
      ;; The children carry the result holding their references.
      (let ((child (get-text-property (1- (point)) 'elph-infoview-lean-result)))
        (should (equal (elph-rpc-result-value child) elph-test-lazy-children))
        (should (memq child (elph-rpc-result-dependents
                             (elph-infoview--section-payload
                              (elph-test-messages-section)))))))
    ;; Collapsing and expanding again uses the children fetched.
    (elph-test-toggle "Inhabited Nat")
    (should-not (string-search "new goal" (elph-test-view-text)))
    (elph-test-toggle "Inhabited Nat")
    (should (null elph-rpc-test-pending))
    (should (string-search "> [Meta.synthInstance] new goal" (elph-test-view-text)))
    ;; Nested lazy children are fetched about the children's result.
    (elph-test-toggle "[Meta.synthInstance] new goal")
    (should (equal (elph-rpc-test-pending-param 0 :params) (elph-test-ref 61)))
    (elph-rpc-test-answer "$/lean/rpc/call"
                          (vector (elph-test-text "deep")
                                  (elph-test-embed
                                   (list :expr (elph-test-tag 62 "/"
                                                              (elph-test-text "e"))))))
    (should (string-search "  v [Meta.synthInstance] new goal\n    deep\n    e\n"
                           (elph-test-view-text)))
    (should-not (elph-test-released))
    ;; A new payload replaces the shown one: all is released.
    (elph-test-fetch-messages (vector (aref elph-test-diagnostics 0)))
    (should (equal (elph-test-view-text)
                   "Messages\n5:3: error
Type mismatch
  \"hello\"
has type
  String\n\n"))
    (let ((released (elph-test-released)))
      (should (equal (sort (mapcar (lambda (ref) (string-to-number (cadr ref)))
                                   released))
                     '(1 2 3 4 5 50 60 61 62))))))

(ert-deftest elph-infoview-messages-test-lazy-stale ()
  "Children arriving after their payload was replaced are released."
  (elph-test-with-messages-view
    (elph-test-toggle "[Meta.synthInstance]")
    (let ((lazy (car elph-rpc-test-pending)))
      (setq elph-rpc-test-pending nil)
      (elph-test-fetch-messages (vector (aref elph-test-diagnostics 2)))
      (should (string-search "> [Meta.synthInstance]" (elph-test-view-text)))
      (elph-test-released)
      (funcall (nth 2 lazy) elph-test-lazy-children)
      (should (equal (elph-test-released)
                     (list (elph-test-ref 60) (elph-test-ref 61))))
      (should-not (string-search "new goal" (elph-test-view-text)))
      ;; Expanding the new payload's trace fetches again.
      (elph-test-toggle "[Meta.synthInstance]")
      (should (equal (elph-rpc-test-pending-param 0 :params) (elph-test-ref 50))))))

(ert-deftest elph-infoview-messages-test-lazy-error ()
  "A failed fetch is reported in place; expanding again retries."
  (elph-test-with-messages-view
    (elph-test-toggle "[Meta.synthInstance]")
    (elph-rpc-test-answer "$/lean/rpc/call" nil '(:code -32603 :message "boom"))
    (should (string-search "v [Meta.synthInstance] ✅️ Inhabited Nat\n  error: boom\n"
                           (elph-test-view-text)))
    (elph-test-toggle "[Meta.synthInstance]")
    (should (string-search "> [Meta.synthInstance] ✅️ Inhabited Nat\nv"
                           (elph-test-view-text)))
    (elph-test-toggle "[Meta.synthInstance]")
    (should (equal (elph-rpc-test-pending-methods) '("$/lean/rpc/call")))))

(ert-deftest elph-infoview-messages-test-kill-view ()
  "Killing the view releases the payload and the children it adopted."
  (elph-test-with-messages-view
    (elph-test-toggle "[Meta.synthInstance]")
    (elph-rpc-test-answer "$/lean/rpc/call" elph-test-lazy-children)
    (elph-test-released)
    (kill-buffer (elph-infoview--view-buffer elph-test-view))
    (let ((released (elph-test-released)))
      (should (member (elph-test-ref 50) released))
      (should (member (elph-test-ref 61) released)))))

;;;; Refreshing

(ert-deftest elph-infoview-messages-test-refresh ()
  "Changed diagnostics refresh the section, coalesced, without moving."
  (elph-test-with-messages-view
    (let ((timer (lambda ()
                   (elph-infoview--section-timer (elph-test-messages-section)))))
      ;; Several notifications in a row: one query is due.
      (run-hook-with-args 'elph-rpc-diagnostics-functions (current-buffer))
      (let ((first (funcall timer)))
        (should (timerp first))
        (elph-rpc-diagnostics-changed (current-buffer))
        (should (eq (funcall timer) first))
        ;; Other buffers are not concerned.
        (with-temp-buffer (elph-rpc-diagnostics-changed (current-buffer)))
        (cancel-timer first)
        (apply (timer--function first) (timer--args first)))
      (should (equal (elph-rpc-test-pending-param 0 :params)
                     '(:lineRange (:start 4 :end 5))))
      ;; A refresh is not a relocation: nothing is dimmed meanwhile.
      (should-not (elph-infoview--section-pending (elph-test-messages-section)))
      ;; A notification while the query is in flight queries again.
      (elph-rpc-diagnostics-changed (current-buffer))
      (should (member '(cancel "$/lean/rpc/call") elph-rpc-test-log))
      (let ((next (funcall timer)))
        (cancel-timer next)
        (apply (timer--function next) (timer--args next)))
      (elph-rpc-test-answer "$/lean/rpc/call" [])
      ;; No diagnostics on the line: the section is hidden.
      (with-current-buffer (elph-infoview--view-buffer elph-test-view)
        (should-not (elph-infoview--region 'lean-messages))))))

;;; elph-infoview-messages-test.el ends here
