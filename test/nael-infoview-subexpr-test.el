;;; nael-infoview-subexpr-test.el --- Tests of locations and subexpressions  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Where names are defined (the last line of the Hover section) and
;; the commands about the subexpression at point of a view: describing
;; it and visiting its definition.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-infoview-lean)

;;;; URIs and locations

(ert-deftest nael-infoview-subexpr-test-uri-to-file ()
  (should (equal (nael-rpc-uri-to-file "file:///home/a%20b/X.lean")
                 "/home/a b/X.lean"))
  (should (equal (nael-rpc-uri-to-file "file:///p/%CE%B1.lean") "/p/α.lean"))
  (should (equal (nael-rpc-uri-to-file "file://host/p/x.lean") "/p/x.lean"))
  (should (equal (nael-rpc-uri-to-file "file:///c%3A/x.lean") "c:/x.lean"))
  (should (equal (nael-rpc-uri-to-file "file:///C:/x.lean") "C:/x.lean"))
  (should-not (nael-rpc-uri-to-file "untitled:Untitled-1"))
  (should-not (nael-rpc-uri-to-file nil)))

(defconst nael-subexpr-test-link
  '(:originSelectionRange (:start (:line 0 :character 0)
                           :end (:line 0 :character 3))
    :targetUri "file:///lib/A.lean"
    :targetRange (:start (:line 9 :character 0) :end (:line 12 :character 0))
    :targetSelectionRange (:start (:line 10 :character 4)
                           :end (:line 10 :character 7)))
  "A LocationLink, as Lean answers `textDocument/definition'.")

(ert-deftest nael-infoview-subexpr-test-first-location ()
  (should (equal (nael-infoview-lean--first-location
                  (vector nael-subexpr-test-link))
                 '("/lib/A.lean" (:line 10 :character 4))))
  ;; A Location, alone or in a vector; locations outside files skipped.
  (let ((location '(:uri "file:///b.lean"
                    :range (:start (:line 1 :character 2)
                            :end (:line 1 :character 3)))))
    (should (equal (nael-infoview-lean--first-location location)
                   '("/b.lean" (:line 1 :character 2))))
    (should (equal (nael-infoview-lean--first-location
                    (vector '(:uri "untitled:x" :range nil) location))
                   '("/b.lean" (:line 1 :character 2)))))
  (should-not (nael-infoview-lean--first-location nil))
  (should-not (nael-infoview-lean--first-location [])))

(ert-deftest nael-infoview-subexpr-test-goto-position ()
  "Characters count UTF-16 code units."
  (with-temp-buffer
    (insert "zero\na𝔸b c\nshort\n")
    (nael-infoview-lean--goto-position '(:line 1 :character 3))
    (should (looking-at "b c"))
    (nael-infoview-lean--goto-position '(:line 2 :character 99))
    (should (looking-at "$"))
    (should (= (line-number-at-pos) 3))))

(ert-deftest nael-infoview-subexpr-test-visit ()
  "Visiting a location pushes the origin on the xref marker stack."
  (let ((file (make-temp-file "nael-visit" nil ".lean" "line 1\nlet ✓ x\n"))
        (xref--history (cons nil nil)))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (insert "origin")
            (switch-to-buffer (current-buffer))
            (let ((origin (current-buffer)))
              (nael-infoview-lean-visit
               (list file '(:line 1 :character 6)))
              (should (equal (buffer-file-name) file))
              (should (looking-at "x"))
              (should (eq (window-buffer (selected-window)) (current-buffer)))
              (should (eq (marker-buffer (car (car xref--history))) origin)))))
      (when-let* ((buffer (find-buffer-visiting file)))
        (kill-buffer buffer))
      (delete-file file))))

;;;; The definition in the Hover section

(define-derived-mode nael-subexpr-test-mode fundamental-mode "Subexpr-Test"
  "Major mode of the source buffers of these tests.")

(defvar nael-subexpr-test-view nil
  "The view of the current `nael-subexpr-test-with-hover-view'.")

(defun nael-subexpr-test-hover-section ()
  "Return the Hover section of the test view."
  (nael-infoview--section-of nael-subexpr-test-view 'lean-hover))

(defun nael-subexpr-test-fetch ()
  "Fetch the Hover section of the test view now."
  (nael-infoview--abort (nael-subexpr-test-hover-section))
  (nael-infoview--fetch nael-subexpr-test-view
                        (nael-subexpr-test-hover-section)))

(defun nael-subexpr-test-hover-text ()
  "Return the Hover section of the test view as a string, or nil."
  (with-current-buffer (nael-infoview--view-buffer nael-subexpr-test-view)
    (when-let* ((region (nael-infoview--region 'lean-hover)))
      (buffer-substring (car region) (cdr region)))))

(defmacro nael-subexpr-test-with-hover-view (&rest body)
  "Run BODY with a pinned view of the Hover section in a test buffer."
  (declare (indent 0) (debug t))
  `(nael-rpc-test-with-source
     (nael-subexpr-test-mode)
     (insert "foo\n")
     (let* ((nael-infoview-sources-alist
             '((nael-subexpr-test-mode lean-hover)))
            (nael-infoview-lean-hover-markdown-mode nil)
            (nael-infoview-lean-hover-definition t)
            (nael-subexpr-test-view (nael-infoview--create-view
                                     " *nael-subexpr-test-view*" nil)))
       (unwind-protect
           (progn
             (nael-infoview--relocate nael-subexpr-test-view (current-buffer)
                                      (point-min))
             (nael-infoview--abort (nael-subexpr-test-hover-section))
             ,@body)
         (kill-buffer (nael-infoview--view-buffer nael-subexpr-test-view))))))

(ert-deftest nael-infoview-subexpr-test-hover-definition ()
  "The Hover section ends with the definition, a link, once both answered."
  (nael-subexpr-test-with-hover-view
    (nael-subexpr-test-fetch)
    (should (equal (nael-rpc-test-pending-methods)
                   '("textDocument/hover" "textDocument/definition")))
    (should (equal (nth 1 (nth 1 nael-rpc-test-pending))
                   '(:textDocument (:uri "file:///test.lean")
                     :position (:line 0 :character 0))))
    (nael-rpc-test-answer "textDocument/hover" '(:contents "foo : Nat"))
    ;; Waiting for the definition.
    (should-not (nael-subexpr-test-hover-text))
    (nael-rpc-test-answer "textDocument/definition"
                          (vector nael-subexpr-test-link))
    (let ((text (nael-subexpr-test-hover-text)))
      (should (equal (substring-no-properties text)
                     "Hover\nfoo : Nat\n\nDefined at /lib/A.lean:11\n\n"))
      (let ((pos (string-search "/lib" text)))
        (should (equal (get-text-property pos 'nael-infoview-lean-location text)
                       '("/lib/A.lean" (:line 10 :character 4))))
        (should (eq (get-text-property pos 'keymap text)
                    nael-infoview-lean-location-map))))
    ;; Without a definition, the hover alone; the same if it fails.
    (nael-subexpr-test-fetch)
    (nael-rpc-test-answer "textDocument/definition" [])
    (nael-rpc-test-answer "textDocument/hover" '(:contents "bar : Nat"))
    (should (equal (substring-no-properties (nael-subexpr-test-hover-text))
                   "Hover\nbar : Nat\n\n"))
    (nael-subexpr-test-fetch)
    (nael-rpc-test-answer "textDocument/hover" '(:contents "baz : Nat"))
    (nael-rpc-test-answer "textDocument/definition" nil
                          '(:code -32603 :message "boom"))
    (should (equal (substring-no-properties (nael-subexpr-test-hover-text))
                   "Hover\nbaz : Nat\n\n"))))

(ert-deftest nael-infoview-subexpr-test-hover-failure ()
  "A failed hover fails the section and cancels the definition request."
  (nael-subexpr-test-with-hover-view
    (nael-subexpr-test-fetch)
    (nael-rpc-test-answer "textDocument/hover" nil
                          '(:code -32603 :message "boom"))
    (should (member '(cancel "textDocument/definition") nael-rpc-test-log))
    (should-not nael-rpc-test-pending)
    (should (string-prefix-p "Hover  (error: boom)"
                             (substring-no-properties
                              (nael-subexpr-test-hover-text))))))

(ert-deftest nael-infoview-subexpr-test-hover-cancel ()
  "Cancelling the section's request cancels both requests."
  (nael-subexpr-test-with-hover-view
    (nael-subexpr-test-fetch)
    (nael-subexpr-test-fetch)
    (should (member '(cancel "textDocument/hover") nael-rpc-test-log))
    (should (member '(cancel "textDocument/definition") nael-rpc-test-log))
    (should (equal (nael-rpc-test-pending-methods)
                   '("textDocument/hover" "textDocument/definition")))))

(ert-deftest nael-infoview-subexpr-test-hover-no-definition ()
  "With the option off, only hover is requested."
  (nael-subexpr-test-with-hover-view
    (let ((nael-infoview-lean-hover-definition nil))
      (nael-subexpr-test-fetch)
      (should (equal (nael-rpc-test-pending-methods) '("textDocument/hover")))
      (nael-rpc-test-answer "textDocument/hover" '(:contents "foo : Nat"))
      (should (equal (substring-no-properties (nael-subexpr-test-hover-text))
                     "Hover\nfoo : Nat\n\n")))))

;;;; Subexpressions

(ert-deftest nael-infoview-subexpr-test-format-popup ()
  (let ((nael-infoview-lean-hover-markdown-mode nil))
    (should (equal (substring-no-properties
                    (nael-infoview-lean-format-info-popup
                     (list :exprExplicit (nael-test-tag 1 "/" (nael-test-text
                                                               "@id Nat"))
                           :type (nael-test-tag 2 "/" (nael-test-text
                                                       "Nat → Nat"))
                           :doc "The identity.")))
                   "@id Nat : Nat → Nat\n\nThe identity."))
    (let ((s (nael-infoview-lean-format-info-popup
              (list :type (nael-test-tag 2 "/" (nael-test-text "Prop"))))))
      (should (equal (substring-no-properties s) "Prop"))
      ;; The references are not kept.
      (should-not (text-property-not-all 0 (length s)
                                         'nael-infoview-lean-subexprs nil s))
      (should-not (text-property-not-all 0 (length s) 'help-echo nil s)))
    (should-not (nael-infoview-lean-format-info-popup nil))
    (should-not (nael-infoview-lean-format-info-popup
                 '(:type :null :exprExplicit :null :doc :null)))))

(defun nael-subexpr-test-goals-result ()
  "Return a live `nael-rpc-result' of `nael-test-goals'."
  (let (result)
    (nael-rpc-call "Lean.Widget.getInteractiveGoals" nil
                   (lambda (_status payload) (setq result payload)))
    (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "s1"))
    (nael-rpc-test-answer "$/lean/rpc/call" (list :goals nael-test-goals))
    result))

(defmacro nael-subexpr-test-with-goals (&rest body)
  "Run BODY in a view-like buffer showing `nael-test-goals'.
Point is on the `1' of the first goal's target."
  (declare (indent 0) (debug t))
  `(nael-rpc-test-with-source
     (let ((result (nael-subexpr-test-goals-result)))
       (with-temp-buffer
         (insert (nael-infoview-lean-render-goals
                  (plist-get (nael-rpc-result-value result) :goals) result))
         (goto-char (point-min))
         (search-forward "1 =")
         (goto-char (match-beginning 0))
         ,@body))))

(ert-deftest nael-infoview-subexpr-test-describe ()
  "`i' asks about the innermost subexpression and shows the answer."
  (let ((nael-infoview-lean-hover-markdown-mode nil)
        (shown nil))
    (cl-letf (((symbol-function 'display-message-or-buffer)
               (lambda (text &rest _) (setq shown text))))
      (nael-subexpr-test-with-goals
        (nael-infoview-lean-describe-subexpr)
        (should (equal (nael-rpc-test-pending-param 0 :method)
                       "Lean.Widget.InteractiveDiagnostics.infoToInteractive"))
        (should (equal (nael-rpc-test-pending-param 0 :params)
                       (nael-test-ref 10)))
        (should (equal (nael-rpc-test-pending-param 0 :sessionId) "s1"))
        (nael-rpc-test-answer
         "$/lean/rpc/call"
         (list :exprExplicit (nael-test-tag 50 "/" (nael-test-text "1"))
               :type (nael-test-tag 51 "/" (nael-test-text "Nat"))))
        (should (equal (substring-no-properties shown) "1 : Nat"))
        ;; The popup's references are released.
        (nael-rpc-flush-releases)
        (should (equal (plist-get (nth 2 (car (nael-rpc-test-notifications
                                                "$/lean/rpc/release")))
                                  :refs)
                       (vector (nael-test-ref 50) (nael-test-ref 51))))
        ;; A second request cancels a pending first one.
        (nael-infoview-lean-describe-subexpr)
        (nael-infoview-lean-describe-subexpr)
        (should (member '(cancel "$/lean/rpc/call") nael-rpc-test-log))
        (should (= 1 (length nael-rpc-test-pending)))
        (nael-rpc-test-answer "$/lean/rpc/call" nil)))))

(ert-deftest nael-infoview-subexpr-test-goto ()
  "`M-.' visits the location that `getGoToLocation' answers."
  (let ((visited nil))
    (cl-letf (((symbol-function 'nael-infoview-lean-visit)
               (lambda (location &rest _) (setq visited location))))
      (nael-subexpr-test-with-goals
        (nael-infoview-lean-goto-subexpr)
        (should (equal (nael-rpc-test-pending-param 0 :method)
                       "Lean.Widget.getGoToLocation"))
        (should (equal (nael-rpc-test-pending-param 0 :params)
                       (list :kind "definition" :info (nael-test-ref 10))))
        (nael-rpc-test-answer "$/lean/rpc/call" (vector nael-subexpr-test-link))
        (should (equal visited '("/lib/A.lean" (:line 10 :character 4))))
        ;; The type, and nothing found.
        (setq visited nil)
        (nael-infoview-lean-goto-subexpr "type")
        (should (equal (plist-get (nael-rpc-test-pending-param 0 :params) :kind)
                       "type"))
        (nael-rpc-test-answer "$/lean/rpc/call" [])
        (should-not visited)))))

(ert-deftest nael-infoview-subexpr-test-errors ()
  "Outside subexpressions, or once the session closed, nothing is asked."
  (nael-subexpr-test-with-goals
    (goto-char (point-min))
    (should-error (nael-infoview-lean-describe-subexpr) :type 'user-error)
    (search-forward "1 =")
    (goto-char (match-beginning 0))
    (nael-rpc-dispose (get-text-property (point) 'nael-infoview-lean-result))
    (should-error (nael-infoview-lean-goto-subexpr) :type 'user-error)
    (should-not nael-rpc-test-pending)))

(ert-deftest nael-infoview-subexpr-test-keys ()
  (should (eq (keymap-lookup nael-infoview-view-mode-map "i")
              #'nael-infoview-lean-describe-subexpr))
  (should (eq (keymap-lookup nael-infoview-view-mode-map "M-.")
              #'nael-infoview-lean-goto-subexpr))
  (dolist (key '("RET" "<mouse-1>"))
    (should (eq (keymap-lookup nael-infoview-lean-location-map key)
                #'nael-infoview-lean-visit-location))))

;;;; The Hovered term section

(defvar nael-subexpr-test-goal-view nil
  "The view of the current `nael-subexpr-test-with-goal-view'.")

(defun nael-subexpr-test-fetch-section (name)
  "Fetch the section of source NAME of the goal test view now."
  (let ((section (nael-infoview--section-of nael-subexpr-test-goal-view name)))
    (nael-infoview--abort section)
    (nael-infoview--fetch nael-subexpr-test-goal-view section)))

(defun nael-subexpr-test-section-text (name)
  "Return the text of the section of source NAME of the goal view, or nil."
  (with-current-buffer (nael-infoview--view-buffer nael-subexpr-test-goal-view)
    (when-let* ((region (nael-infoview--region name)))
      (buffer-substring-no-properties (car region) (cdr region)))))

(defun nael-subexpr-test-timer-pending-p (name)
  "Return non-nil if the section of source NAME has a query scheduled."
  (nael-infoview--section-timer
   (nael-infoview--section-of nael-subexpr-test-goal-view name)))

(defmacro nael-subexpr-test-with-goal-view (&rest body)
  "Run BODY in the buffer of a view showing `nael-test-goals'.
The view's sources are the tactic state, the hovered term and the
messages; the messages are never fetched."
  (declare (indent 0) (debug t))
  `(nael-rpc-test-with-source
     (nael-subexpr-test-mode)
     (insert "foo\nbar\n")
     (let* ((nael-infoview-sources-alist
             '((nael-subexpr-test-mode lean-goal lean-subexpr lean-messages)))
            (nael-infoview-lean-hover-markdown-mode nil)
            (nael-infoview-lean-select-subexpr-by '(point mouse))
            (source (current-buffer))
            (nael-subexpr-test-goal-view (nael-infoview--create-view
                                          " *nael-subexpr-test-goals*" nil)))
       (ignore source)
       (unwind-protect
           (progn
             (nael-infoview--relocate nael-subexpr-test-goal-view
                                      (current-buffer) (point-min))
             (mapc #'nael-infoview--abort
                   (nael-infoview--view-sections nael-subexpr-test-goal-view))
             (nael-subexpr-test-fetch-section 'lean-goal)
             (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "s1"))
             (nael-rpc-test-answer "$/lean/rpc/call"
                                   (list :goals nael-test-goals))
             ;; The hovered term's first query: nothing selected.
             (nael-subexpr-test-fetch-section 'lean-subexpr)
             (should-not nael-rpc-test-pending)
             (with-current-buffer (nael-infoview--view-buffer
                                   nael-subexpr-test-goal-view)
               (goto-char (point-min))
               (search-forward "1 =")
               (goto-char (match-beginning 0))
               ,@body))
         (kill-buffer (nael-infoview--view-buffer
                       nael-subexpr-test-goal-view))))))

(defconst nael-subexpr-test-popup
  (list :exprExplicit (nael-test-tag 50 "/" (nael-test-text "1"))
        :type (nael-test-tag 51 "/" (nael-test-text "Nat"))
        :doc "One.")
  "The answer of `infoToInteractive' about the `1' of the goal.")

(ert-deftest nael-infoview-subexpr-test-hovered-section ()
  "Point on a term shows it in the Hovered term section."
  (nael-subexpr-test-with-goal-view
    (should-not (nael-subexpr-test-section-text 'lean-subexpr))
    (nael-infoview-lean--select-at-point)
    (should (nael-subexpr-test-timer-pending-p 'lean-subexpr))
    (nael-subexpr-test-fetch-section 'lean-subexpr)
    (should (equal (nael-rpc-test-pending-param 0 :method)
                   "Lean.Widget.InteractiveDiagnostics.infoToInteractive"))
    (should (equal (nael-rpc-test-pending-param 0 :params) (nael-test-ref 10)))
    (nael-rpc-test-answer "$/lean/rpc/call" nael-subexpr-test-popup)
    (should (equal (nael-subexpr-test-section-text 'lean-subexpr)
                   "Hovered term\n1 : Nat\n\nOne.\n\n"))
    ;; Placed right after the tactic state.
    (should (< (car (nael-infoview--region 'lean-goal))
               (car (nael-infoview--region 'lean-subexpr))))
    ;; The section's own text selects nothing.
    (goto-char (car (nael-infoview--region 'lean-subexpr)))
    (search-forward "1 : Nat")
    (nael-infoview-lean--select-at-point)
    (should-not (nael-subexpr-test-timer-pending-p 'lean-subexpr))
    ;; Nor does the term that is already selected.
    (goto-char (point-min))
    (search-forward "1 =")
    (goto-char (match-beginning 0))
    (nael-infoview-lean--select-at-point)
    (should-not (nael-subexpr-test-timer-pending-p 'lean-subexpr))
    ;; Another term replaces it, and the previous popup is released.
    (goto-char (point-min))
    (search-forward "⊢ x")
    (backward-char 1)
    (nael-infoview-lean--select-at-point)
    (nael-subexpr-test-fetch-section 'lean-subexpr)
    (should (equal (nael-rpc-test-pending-param 0 :params) (nael-test-ref 9)))
    (nael-rpc-test-answer "$/lean/rpc/call"
                          (list :type (nael-test-tag 52 "/" (nael-test-text
                                                             "Nat"))))
    (should (equal (nael-subexpr-test-section-text 'lean-subexpr)
                   "Hovered term\nNat\n\n"))
    (nael-rpc-flush-releases)
    (should (equal (plist-get (nth 2 (car (nael-rpc-test-notifications
                                            "$/lean/rpc/release")))
                              :refs)
                   (vector (nael-test-ref 50) (nael-test-ref 51))))))

(ert-deftest nael-infoview-subexpr-test-hovered-relocated ()
  "Moving the view drops the selection, which hides the section."
  (nael-subexpr-test-with-goal-view
    (nael-infoview-lean--select-at-point)
    (nael-subexpr-test-fetch-section 'lean-subexpr)
    (nael-rpc-test-answer "$/lean/rpc/call" nael-subexpr-test-popup)
    (should (nael-subexpr-test-section-text 'lean-subexpr))
    (nael-infoview--relocate nael-subexpr-test-goal-view source
                             (with-current-buffer source (point-max)))
    (should-not nael-infoview-lean--selected)
    (nael-subexpr-test-fetch-section 'lean-subexpr)
    (should-not nael-rpc-test-pending)
    (should-not (nael-subexpr-test-section-text 'lean-subexpr))))

(ert-deftest nael-infoview-subexpr-test-hovered-dead ()
  "A selection whose references are gone is not asked about."
  (nael-subexpr-test-with-goal-view
    (nael-infoview-lean--select-at-point)
    (nael-rpc-dispose (cdr nael-infoview-lean--selected))
    (nael-subexpr-test-fetch-section 'lean-subexpr)
    (should-not nael-rpc-test-pending)
    (should-not (nael-subexpr-test-section-text 'lean-subexpr))))

(ert-deftest nael-infoview-subexpr-test-hovered-point-off ()
  "Without `point' in the option, point selects nothing."
  (nael-subexpr-test-with-goal-view
    (let ((nael-infoview-lean-select-subexpr-by '(mouse)))
      (nael-infoview-lean--select-at-point)
      (should-not nael-infoview-lean--selected))))

(ert-deftest nael-infoview-subexpr-test-hovered-mouse ()
  "The `help-echo' of terms selects the term under the mouse."
  (nael-subexpr-test-with-goal-view
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (let ((pos (point))
            (window (selected-window)))
        (should (eq (get-text-property pos 'help-echo)
                    #'nael-infoview-lean--subexpr-help-echo))
        (cl-letf* ((real-run-with-timer (symbol-function 'run-with-timer))
                   ;; The selection's timer runs at once; the others,
                   ;; such as the section's debounce, are real.
                   ((symbol-function 'run-with-timer)
                    (lambda (secs repeat function &rest args)
                      (if (eql secs 0)
                          (progn (apply function args) nil)
                        (apply real-run-with-timer secs repeat function
                               args)))))
          ;; Point is elsewhere: the mouse decides.
          (goto-char (point-min))
          (should-not (nael-infoview-lean--subexpr-help-echo
                       window (current-buffer) pos))
          (should (equal (plist-get (car nael-infoview-lean--selected) :info)
                         (nael-test-ref 10)))
          (should (equal (buffer-substring-no-properties
                          (overlay-start nael-infoview-lean--highlight)
                          (overlay-end nael-infoview-lean--highlight))
                         "1"))
          (should (nael-subexpr-test-timer-pending-p 'lean-subexpr))
          (nael-subexpr-test-fetch-section 'lean-subexpr)
          (nael-rpc-test-answer "$/lean/rpc/call" nael-subexpr-test-popup)
          ;; Not in sections below the Hovered term one.
          (setq nael-infoview-lean--selected nil)
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert (propertize "x" 'nael-infoview-section 'lean-messages
                                'nael-infoview-lean-subexprs
                                (list (list :info (nael-test-ref 77)))
                                'nael-infoview-lean-result
                                (get-text-property
                                 pos 'nael-infoview-lean-result))))
          (nael-infoview-lean--subexpr-help-echo
           window (current-buffer) (1- (point-max)))
          (should-not nael-infoview-lean--selected)
          ;; Nor with `mouse' off.
          (let ((nael-infoview-lean-select-subexpr-by '(point)))
            (nael-infoview-lean--subexpr-help-echo window (current-buffer) pos)
            (should-not nael-infoview-lean--selected)))))))

;;; nael-infoview-subexpr-test.el ends here
