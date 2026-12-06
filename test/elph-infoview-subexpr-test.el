;;; elph-infoview-subexpr-test.el --- Tests of locations and subexpressions  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Where names are defined (the last line of the Hover section) and
;; the commands about the subexpression at point of a view: describing
;; it and visiting its definition.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-infoview-lean)

;;;; URIs and locations

(ert-deftest elph-infoview-subexpr-test-uri-to-file ()
  (should (equal (elph-rpc-uri-to-file "file:///home/a%20b/X.lean")
                 "/home/a b/X.lean"))
  (should (equal (elph-rpc-uri-to-file "file:///p/%CE%B1.lean") "/p/α.lean"))
  (should (equal (elph-rpc-uri-to-file "file://host/p/x.lean") "/p/x.lean"))
  (should (equal (elph-rpc-uri-to-file "file:///c%3A/x.lean") "c:/x.lean"))
  (should (equal (elph-rpc-uri-to-file "file:///C:/x.lean") "C:/x.lean"))
  (should-not (elph-rpc-uri-to-file "untitled:Untitled-1"))
  (should-not (elph-rpc-uri-to-file nil)))

(defconst elph-subexpr-test-link
  '(:originSelectionRange (:start (:line 0 :character 0)
                           :end (:line 0 :character 3))
    :targetUri "file:///lib/A.lean"
    :targetRange (:start (:line 9 :character 0) :end (:line 12 :character 0))
    :targetSelectionRange (:start (:line 10 :character 4)
                           :end (:line 10 :character 7)))
  "A LocationLink, as Lean answers `textDocument/definition'.")

(ert-deftest elph-infoview-subexpr-test-first-location ()
  (should (equal (elph-infoview-lean--first-location
                  (vector elph-subexpr-test-link))
                 '("/lib/A.lean" (:line 10 :character 4))))
  ;; A Location, alone or in a vector; locations outside files skipped.
  (let ((location '(:uri "file:///b.lean"
                    :range (:start (:line 1 :character 2)
                            :end (:line 1 :character 3)))))
    (should (equal (elph-infoview-lean--first-location location)
                   '("/b.lean" (:line 1 :character 2))))
    (should (equal (elph-infoview-lean--first-location
                    (vector '(:uri "untitled:x" :range nil) location))
                   '("/b.lean" (:line 1 :character 2)))))
  (should-not (elph-infoview-lean--first-location nil))
  (should-not (elph-infoview-lean--first-location [])))

(ert-deftest elph-infoview-subexpr-test-goto-position ()
  "Characters count UTF-16 code units."
  (with-temp-buffer
    (insert "zero\na𝔸b c\nshort\n")
    (elph-infoview-lean--goto-position '(:line 1 :character 3))
    (should (looking-at "b c"))
    (elph-infoview-lean--goto-position '(:line 2 :character 99))
    (should (looking-at "$"))
    (should (= (line-number-at-pos) 3))))

(ert-deftest elph-infoview-subexpr-test-visit ()
  "Visiting a location pushes the origin on the xref marker stack."
  (let ((file (make-temp-file "elph-visit" nil ".lean" "line 1\nlet ✓ x\n"))
        (xref--history (cons nil nil)))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (insert "origin")
            (switch-to-buffer (current-buffer))
            (let ((origin (current-buffer)))
              (elph-infoview-lean-visit
               (list file '(:line 1 :character 6)))
              (should (equal (buffer-file-name) file))
              (should (looking-at "x"))
              (should (eq (window-buffer (selected-window)) (current-buffer)))
              (should (eq (marker-buffer (car (car xref--history))) origin)))))
      (when-let* ((buffer (find-buffer-visiting file)))
        (kill-buffer buffer))
      (delete-file file))))

;;;; The definition in the Hover section

(define-derived-mode elph-subexpr-test-mode fundamental-mode "Subexpr-Test"
  "Major mode of the source buffers of these tests.")

(defvar elph-subexpr-test-view nil
  "The view of the current `elph-subexpr-test-with-hover-view'.")

(defun elph-subexpr-test-hover-section ()
  "Return the Hover section of the test view."
  (elph-infoview--section-of elph-subexpr-test-view 'lean-hover))

(defun elph-subexpr-test-fetch ()
  "Fetch the Hover section of the test view now."
  (elph-infoview--abort (elph-subexpr-test-hover-section))
  (elph-infoview--fetch elph-subexpr-test-view
                        (elph-subexpr-test-hover-section)))

(defun elph-subexpr-test-hover-text ()
  "Return the Hover section of the test view as a string, or nil."
  (with-current-buffer (elph-infoview--view-buffer elph-subexpr-test-view)
    (when-let* ((region (elph-infoview--region 'lean-hover)))
      (buffer-substring (car region) (cdr region)))))

(defmacro elph-subexpr-test-with-hover-view (&rest body)
  "Run BODY with a pinned view of the Hover section in a test buffer."
  (declare (indent 0) (debug t))
  `(elph-rpc-test-with-source
     (elph-subexpr-test-mode)
     (insert "foo\n")
     (let* ((elph-infoview-sources-alist
             '((elph-subexpr-test-mode lean-hover)))
            (elph-infoview-lean-hover-markdown-mode nil)
            (elph-infoview-lean-hover-definition t)
            (elph-subexpr-test-view (elph-infoview--create-view
                                     " *elph-subexpr-test-view*" nil)))
       (unwind-protect
           (progn
             (elph-infoview--relocate elph-subexpr-test-view (current-buffer)
                                      (point-min))
             (elph-infoview--abort (elph-subexpr-test-hover-section))
             ,@body)
         (kill-buffer (elph-infoview--view-buffer elph-subexpr-test-view))))))

(ert-deftest elph-infoview-subexpr-test-hover-definition ()
  "The Hover section ends with the definition, a link, once both answered."
  (elph-subexpr-test-with-hover-view
    (elph-subexpr-test-fetch)
    (should (equal (elph-rpc-test-pending-methods)
                   '("textDocument/hover" "textDocument/definition")))
    (should (equal (nth 1 (nth 1 elph-rpc-test-pending))
                   '(:textDocument (:uri "file:///test.lean")
                     :position (:line 0 :character 0))))
    (elph-rpc-test-answer "textDocument/hover" '(:contents "foo : Nat"))
    ;; Waiting for the definition.
    (should-not (elph-subexpr-test-hover-text))
    (elph-rpc-test-answer "textDocument/definition"
                          (vector elph-subexpr-test-link))
    (let ((text (elph-subexpr-test-hover-text)))
      (should (equal (substring-no-properties text)
                     "Hover\nfoo : Nat\n\nDefined at /lib/A.lean:11\n\n"))
      (let ((pos (string-search "/lib" text)))
        (should (equal (get-text-property pos 'elph-infoview-lean-location text)
                       '("/lib/A.lean" (:line 10 :character 4))))
        (should (eq (get-text-property pos 'keymap text)
                    elph-infoview-lean-location-map))))
    ;; Without a definition, the hover alone; the same if it fails.
    (elph-subexpr-test-fetch)
    (elph-rpc-test-answer "textDocument/definition" [])
    (elph-rpc-test-answer "textDocument/hover" '(:contents "bar : Nat"))
    (should (equal (substring-no-properties (elph-subexpr-test-hover-text))
                   "Hover\nbar : Nat\n\n"))
    (elph-subexpr-test-fetch)
    (elph-rpc-test-answer "textDocument/hover" '(:contents "baz : Nat"))
    (elph-rpc-test-answer "textDocument/definition" nil
                          '(:code -32603 :message "boom"))
    (should (equal (substring-no-properties (elph-subexpr-test-hover-text))
                   "Hover\nbaz : Nat\n\n"))))

(ert-deftest elph-infoview-subexpr-test-hover-failure ()
  "A failed hover fails the section and cancels the definition request."
  (elph-subexpr-test-with-hover-view
    (elph-subexpr-test-fetch)
    (elph-rpc-test-answer "textDocument/hover" nil
                          '(:code -32603 :message "boom"))
    (should (member '(cancel "textDocument/definition") elph-rpc-test-log))
    (should-not elph-rpc-test-pending)
    (should (string-prefix-p "Hover  (error: boom)"
                             (substring-no-properties
                              (elph-subexpr-test-hover-text))))))

(ert-deftest elph-infoview-subexpr-test-hover-cancel ()
  "Cancelling the section's request cancels both requests."
  (elph-subexpr-test-with-hover-view
    (elph-subexpr-test-fetch)
    (elph-subexpr-test-fetch)
    (should (member '(cancel "textDocument/hover") elph-rpc-test-log))
    (should (member '(cancel "textDocument/definition") elph-rpc-test-log))
    (should (equal (elph-rpc-test-pending-methods)
                   '("textDocument/hover" "textDocument/definition")))))

(ert-deftest elph-infoview-subexpr-test-hover-no-definition ()
  "With the option off, only hover is requested."
  (elph-subexpr-test-with-hover-view
    (let ((elph-infoview-lean-hover-definition nil))
      (elph-subexpr-test-fetch)
      (should (equal (elph-rpc-test-pending-methods) '("textDocument/hover")))
      (elph-rpc-test-answer "textDocument/hover" '(:contents "foo : Nat"))
      (should (equal (substring-no-properties (elph-subexpr-test-hover-text))
                     "Hover\nfoo : Nat\n\n")))))

;;;; Subexpressions

(ert-deftest elph-infoview-subexpr-test-format-popup ()
  (let ((elph-infoview-lean-hover-markdown-mode nil))
    (should (equal (substring-no-properties
                    (elph-infoview-lean-format-info-popup
                     (list :exprExplicit (elph-test-tag 1 "/" (elph-test-text
                                                               "@id Nat"))
                           :type (elph-test-tag 2 "/" (elph-test-text
                                                       "Nat → Nat"))
                           :doc "The identity.")))
                   "@id Nat : Nat → Nat\n\nThe identity."))
    (let ((s (elph-infoview-lean-format-info-popup
              (list :type (elph-test-tag 2 "/" (elph-test-text "Prop"))))))
      (should (equal (substring-no-properties s) "Prop"))
      ;; The references are not kept.
      (should-not (text-property-not-all 0 (length s)
                                         'elph-infoview-lean-subexprs nil s))
      (should-not (text-property-not-all 0 (length s) 'help-echo nil s)))
    (should-not (elph-infoview-lean-format-info-popup nil))
    (should-not (elph-infoview-lean-format-info-popup
                 '(:type :null :exprExplicit :null :doc :null)))))

(defun elph-subexpr-test-goals-result ()
  "Return a live `elph-rpc-result' of `elph-test-goals'."
  (let (result)
    (elph-rpc-call "Lean.Widget.getInteractiveGoals" nil
                   (lambda (_status payload) (setq result payload)))
    (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "s1"))
    (elph-rpc-test-answer "$/lean/rpc/call" (list :goals elph-test-goals))
    result))

(defmacro elph-subexpr-test-with-goals (&rest body)
  "Run BODY in a view-like buffer showing `elph-test-goals'.
Point is on the `1' of the first goal's target."
  (declare (indent 0) (debug t))
  `(elph-rpc-test-with-source
     (let ((result (elph-subexpr-test-goals-result)))
       (with-temp-buffer
         (insert (elph-infoview-lean-render-goals
                  (plist-get (elph-rpc-result-value result) :goals) result))
         (goto-char (point-min))
         (search-forward "1 =")
         (goto-char (match-beginning 0))
         ,@body))))

(ert-deftest elph-infoview-subexpr-test-describe ()
  "`i' asks about the innermost subexpression and shows the answer."
  (let ((elph-infoview-lean-hover-markdown-mode nil)
        (shown nil))
    (cl-letf (((symbol-function 'display-message-or-buffer)
               (lambda (text &rest _) (setq shown text))))
      (elph-subexpr-test-with-goals
        (elph-infoview-lean-describe-subexpr)
        (should (equal (elph-rpc-test-pending-param 0 :method)
                       "Lean.Widget.InteractiveDiagnostics.infoToInteractive"))
        (should (equal (elph-rpc-test-pending-param 0 :params)
                       (elph-test-ref 10)))
        (should (equal (elph-rpc-test-pending-param 0 :sessionId) "s1"))
        (elph-rpc-test-answer
         "$/lean/rpc/call"
         (list :exprExplicit (elph-test-tag 50 "/" (elph-test-text "1"))
               :type (elph-test-tag 51 "/" (elph-test-text "Nat"))))
        (should (equal (substring-no-properties shown) "1 : Nat"))
        ;; The popup's references are released.
        (elph-rpc-flush-releases)
        (should (equal (plist-get (nth 2 (car (elph-rpc-test-notifications
                                                "$/lean/rpc/release")))
                                  :refs)
                       (vector (elph-test-ref 50) (elph-test-ref 51))))
        ;; A second request cancels a pending first one.
        (elph-infoview-lean-describe-subexpr)
        (elph-infoview-lean-describe-subexpr)
        (should (member '(cancel "$/lean/rpc/call") elph-rpc-test-log))
        (should (= 1 (length elph-rpc-test-pending)))
        (elph-rpc-test-answer "$/lean/rpc/call" nil)))))

(ert-deftest elph-infoview-subexpr-test-goto ()
  "`M-.' visits the location that `getGoToLocation' answers."
  (let ((visited nil))
    (cl-letf (((symbol-function 'elph-infoview-lean-visit)
               (lambda (location &rest _) (setq visited location))))
      (elph-subexpr-test-with-goals
        (elph-infoview-lean-goto-subexpr)
        (should (equal (elph-rpc-test-pending-param 0 :method)
                       "Lean.Widget.getGoToLocation"))
        (should (equal (elph-rpc-test-pending-param 0 :params)
                       (list :kind "definition" :info (elph-test-ref 10))))
        (elph-rpc-test-answer "$/lean/rpc/call" (vector elph-subexpr-test-link))
        (should (equal visited '("/lib/A.lean" (:line 10 :character 4))))
        ;; The type, and nothing found.
        (setq visited nil)
        (elph-infoview-lean-goto-subexpr "type")
        (should (equal (plist-get (elph-rpc-test-pending-param 0 :params) :kind)
                       "type"))
        (elph-rpc-test-answer "$/lean/rpc/call" [])
        (should-not visited)))))

(ert-deftest elph-infoview-subexpr-test-errors ()
  "Outside subexpressions, or once the session closed, nothing is asked."
  (elph-subexpr-test-with-goals
    (goto-char (point-min))
    (should-error (elph-infoview-lean-describe-subexpr) :type 'user-error)
    (search-forward "1 =")
    (goto-char (match-beginning 0))
    (elph-rpc-dispose (get-text-property (point) 'elph-infoview-lean-result))
    (should-error (elph-infoview-lean-goto-subexpr) :type 'user-error)
    (should-not elph-rpc-test-pending)))

(ert-deftest elph-infoview-subexpr-test-keys ()
  (should (eq (keymap-lookup elph-infoview-view-mode-map "i")
              #'elph-infoview-lean-describe-subexpr))
  (should (eq (keymap-lookup elph-infoview-view-mode-map "M-.")
              #'elph-infoview-lean-goto-subexpr))
  (dolist (key '("RET" "<mouse-1>"))
    (should (eq (keymap-lookup elph-infoview-lean-location-map key)
                #'elph-infoview-lean-visit-location))))

;;;; The Hovered term section

(defvar elph-subexpr-test-goal-view nil
  "The view of the current `elph-subexpr-test-with-goal-view'.")

(defun elph-subexpr-test-fetch-section (name)
  "Fetch the section of source NAME of the goal test view now."
  (let ((section (elph-infoview--section-of elph-subexpr-test-goal-view name)))
    (elph-infoview--abort section)
    (elph-infoview--fetch elph-subexpr-test-goal-view section)))

(defun elph-subexpr-test-section-text (name)
  "Return the text of the section of source NAME of the goal view, or nil."
  (with-current-buffer (elph-infoview--view-buffer elph-subexpr-test-goal-view)
    (when-let* ((region (elph-infoview--region name)))
      (buffer-substring-no-properties (car region) (cdr region)))))

(defun elph-subexpr-test-timer-pending-p (name)
  "Return non-nil if the section of source NAME has a query scheduled."
  (elph-infoview--section-timer
   (elph-infoview--section-of elph-subexpr-test-goal-view name)))

(defmacro elph-subexpr-test-with-goal-view (&rest body)
  "Run BODY in the buffer of a view showing `elph-test-goals'.
The view's sources are the tactic state, the hovered term and the
messages; the messages are never fetched."
  (declare (indent 0) (debug t))
  `(elph-rpc-test-with-source
     (elph-subexpr-test-mode)
     (insert "foo\nbar\n")
     (let* ((elph-infoview-sources-alist
             '((elph-subexpr-test-mode lean-goal lean-subexpr lean-messages)))
            (elph-infoview-lean-hover-markdown-mode nil)
            (elph-infoview-lean-select-subexpr-by '(point mouse))
            (source (current-buffer))
            (elph-subexpr-test-goal-view (elph-infoview--create-view
                                          " *elph-subexpr-test-goals*" nil)))
       (ignore source)
       (unwind-protect
           (progn
             (elph-infoview--relocate elph-subexpr-test-goal-view
                                      (current-buffer) (point-min))
             (mapc #'elph-infoview--abort
                   (elph-infoview--view-sections elph-subexpr-test-goal-view))
             (elph-subexpr-test-fetch-section 'lean-goal)
             (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "s1"))
             (elph-rpc-test-answer "$/lean/rpc/call"
                                   (list :goals elph-test-goals))
             ;; The hovered term's first query: nothing selected.
             (elph-subexpr-test-fetch-section 'lean-subexpr)
             (should-not elph-rpc-test-pending)
             (with-current-buffer (elph-infoview--view-buffer
                                   elph-subexpr-test-goal-view)
               (goto-char (point-min))
               (search-forward "1 =")
               (goto-char (match-beginning 0))
               ,@body))
         (kill-buffer (elph-infoview--view-buffer
                       elph-subexpr-test-goal-view))))))

(defconst elph-subexpr-test-popup
  (list :exprExplicit (elph-test-tag 50 "/" (elph-test-text "1"))
        :type (elph-test-tag 51 "/" (elph-test-text "Nat"))
        :doc "One.")
  "The answer of `infoToInteractive' about the `1' of the goal.")

(ert-deftest elph-infoview-subexpr-test-hovered-section ()
  "Point on a term shows it in the Hovered term section."
  (elph-subexpr-test-with-goal-view
    (should-not (elph-subexpr-test-section-text 'lean-subexpr))
    (elph-infoview-lean--select-at-point)
    (should (elph-subexpr-test-timer-pending-p 'lean-subexpr))
    (elph-subexpr-test-fetch-section 'lean-subexpr)
    (should (equal (elph-rpc-test-pending-param 0 :method)
                   "Lean.Widget.InteractiveDiagnostics.infoToInteractive"))
    (should (equal (elph-rpc-test-pending-param 0 :params) (elph-test-ref 10)))
    (elph-rpc-test-answer "$/lean/rpc/call" elph-subexpr-test-popup)
    (should (equal (elph-subexpr-test-section-text 'lean-subexpr)
                   "Hovered term\n1 : Nat\n\nOne.\n\n"))
    ;; Placed right after the tactic state.
    (should (< (car (elph-infoview--region 'lean-goal))
               (car (elph-infoview--region 'lean-subexpr))))
    ;; The section's own text selects nothing.
    (goto-char (car (elph-infoview--region 'lean-subexpr)))
    (search-forward "1 : Nat")
    (elph-infoview-lean--select-at-point)
    (should-not (elph-subexpr-test-timer-pending-p 'lean-subexpr))
    ;; Nor does the term that is already selected.
    (goto-char (point-min))
    (search-forward "1 =")
    (goto-char (match-beginning 0))
    (elph-infoview-lean--select-at-point)
    (should-not (elph-subexpr-test-timer-pending-p 'lean-subexpr))
    ;; Another term replaces it, and the previous popup is released.
    (goto-char (point-min))
    (search-forward "⊢ x")
    (backward-char 1)
    (elph-infoview-lean--select-at-point)
    (elph-subexpr-test-fetch-section 'lean-subexpr)
    (should (equal (elph-rpc-test-pending-param 0 :params) (elph-test-ref 9)))
    (elph-rpc-test-answer "$/lean/rpc/call"
                          (list :type (elph-test-tag 52 "/" (elph-test-text
                                                             "Nat"))))
    (should (equal (elph-subexpr-test-section-text 'lean-subexpr)
                   "Hovered term\nNat\n\n"))
    (elph-rpc-flush-releases)
    (should (equal (plist-get (nth 2 (car (elph-rpc-test-notifications
                                            "$/lean/rpc/release")))
                              :refs)
                   (vector (elph-test-ref 50) (elph-test-ref 51))))))

(ert-deftest elph-infoview-subexpr-test-hovered-relocated ()
  "Moving the view drops the selection, which hides the section."
  (elph-subexpr-test-with-goal-view
    (elph-infoview-lean--select-at-point)
    (elph-subexpr-test-fetch-section 'lean-subexpr)
    (elph-rpc-test-answer "$/lean/rpc/call" elph-subexpr-test-popup)
    (should (elph-subexpr-test-section-text 'lean-subexpr))
    (elph-infoview--relocate elph-subexpr-test-goal-view source
                             (with-current-buffer source (point-max)))
    (should-not elph-infoview-lean--selected)
    (elph-subexpr-test-fetch-section 'lean-subexpr)
    (should-not elph-rpc-test-pending)
    (should-not (elph-subexpr-test-section-text 'lean-subexpr))))

(ert-deftest elph-infoview-subexpr-test-hovered-dead ()
  "A selection whose references are gone is not asked about."
  (elph-subexpr-test-with-goal-view
    (elph-infoview-lean--select-at-point)
    (elph-rpc-dispose (cdr elph-infoview-lean--selected))
    (elph-subexpr-test-fetch-section 'lean-subexpr)
    (should-not elph-rpc-test-pending)
    (should-not (elph-subexpr-test-section-text 'lean-subexpr))))

(ert-deftest elph-infoview-subexpr-test-hovered-point-off ()
  "Without `point' in the option, point selects nothing."
  (elph-subexpr-test-with-goal-view
    (let ((elph-infoview-lean-select-subexpr-by '(mouse)))
      (elph-infoview-lean--select-at-point)
      (should-not elph-infoview-lean--selected))))

(ert-deftest elph-infoview-subexpr-test-hovered-mouse ()
  "The `help-echo' of terms selects the term under the mouse."
  (elph-subexpr-test-with-goal-view
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (let ((pos (point))
            (window (selected-window)))
        (should (eq (get-text-property pos 'help-echo)
                    #'elph-infoview-lean--subexpr-help-echo))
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
          (should-not (elph-infoview-lean--subexpr-help-echo
                       window (current-buffer) pos))
          (should (equal (plist-get (car elph-infoview-lean--selected) :info)
                         (elph-test-ref 10)))
          (should (equal (buffer-substring-no-properties
                          (overlay-start elph-infoview-lean--highlight)
                          (overlay-end elph-infoview-lean--highlight))
                         "1"))
          (should (elph-subexpr-test-timer-pending-p 'lean-subexpr))
          (elph-subexpr-test-fetch-section 'lean-subexpr)
          (elph-rpc-test-answer "$/lean/rpc/call" elph-subexpr-test-popup)
          ;; Not in sections below the Hovered term one.
          (setq elph-infoview-lean--selected nil)
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert (propertize "x" 'elph-infoview-section 'lean-messages
                                'elph-infoview-lean-subexprs
                                (list (list :info (elph-test-ref 77)))
                                'elph-infoview-lean-result
                                (get-text-property
                                 pos 'elph-infoview-lean-result))))
          (elph-infoview-lean--subexpr-help-echo
           window (current-buffer) (1- (point-max)))
          (should-not elph-infoview-lean--selected)
          ;; Nor with `mouse' off.
          (let ((elph-infoview-lean-select-subexpr-by '(point)))
            (elph-infoview-lean--subexpr-help-echo window (current-buffer) pos)
            (should-not elph-infoview-lean--selected)))))))

;;; elph-infoview-subexpr-test.el ends here
