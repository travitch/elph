;;; elph-infoview-lean-test.el --- Tests of the Lean info view  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Rendering of interactive goals, and ownership of RPC payloads by
;; info view sections.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-infoview-lean)

;;;; Rendering

(ert-deftest elph-infoview-lean-test-render ()
  (let ((s (elph-infoview-lean-render-goals elph-test-goals)))
    (should (equal (substring-no-properties s)
                   "case succ\nα : Type\ninst : Monad m\nx y : Nat\nv : Nat := 5\n⊢ x +\n    1 =\n  y\n\n| a + b"))
    (with-temp-buffer
      (insert s)
      (cl-flet ((face-at (str &optional n)
                  (goto-char (point-min))
                  (search-forward str nil nil n)
                  (get-text-property (match-beginning 0) 'face)))
        (should (equal (face-at "case succ")
                       '(elph-infoview-lean-inserted elph-infoview-lean-case)))
        (should (eq (face-at "α") 'elph-infoview-lean-type-name))
        (should (eq (face-at "inst") 'elph-infoview-lean-instance-name))
        (should (eq (face-at "x y") 'elph-infoview-lean-hyp-name))
        (should (equal (face-at "v :")
                       '(elph-infoview-lean-removed elph-infoview-lean-hyp-name)))
        (should (equal (face-at "⊢")
                       '(elph-infoview-lean-inserted elph-infoview-lean-goal-prefix)))
        (should (eq (face-at "| ") 'elph-infoview-lean-goal-prefix))
        (should (eq (face-at "x +") 'elph-infoview-lean-was-changed))
        (should (null (face-at "1 =")))
        (face-at "=\n  y")
        (should (eq (get-text-property (1- (point)) 'face)
                    'elph-infoview-lean-will-delete))))))

(ert-deftest elph-infoview-lean-test-subexpressions ()
  (with-temp-buffer
    (insert (elph-infoview-lean-render-goals elph-test-goals))
    ;; The chain at a position lists the innermost subexpression first.
    (goto-char (point-min))
    (search-forward "⊢ x")
    (let* ((pos (1- (point)))
           (chain (get-text-property pos 'elph-infoview-lean-subexprs)))
      (should (equal (mapcar (lambda (i) (plist-get i :subexprPos)) chain)
                     '("/0/1/0/1" "/0/1" "/")))
      (should (equal (plist-get (car chain) :info) (elph-test-ref 9)))
      (let ((b (elph-infoview-lean-subexpr-bounds (nth 1 chain) pos)))
        (should (equal (buffer-substring-no-properties (car b) (cdr b))
                       "x +\n    1")))
      (let ((b (elph-infoview-lean-subexpr-bounds (nth 2 chain) pos)))
        (should (equal (buffer-substring-no-properties (car b) (cdr b))
                       "x +\n    1 =\n  y")))
      ;; Text belonging only to the outermost expression.
      (search-forward " =")
      (should (equal (plist-get (elph-infoview-lean-subexpr-at (1- (point)))
                                :subexprPos)
                     "/")))
    ;; Hypotheses and goals carry their data.
    (goto-char (point-min))
    (search-forward ":= 5")
    (should (equal (plist-get (get-text-property (1- (point)) 'elph-infoview-lean-hyp)
                              :fvarIds)
                   ["f4"]))
    (should (equal (plist-get (get-text-property (1- (point)) 'elph-infoview-lean-goal)
                              :mvarId)
                   "m1"))
    (goto-char (point-max))
    (should (equal (plist-get (get-text-property (1- (point)) 'elph-infoview-lean-goal)
                              :mvarId)
                   "m2"))))

(ert-deftest elph-infoview-lean-test-highlight ()
  (with-temp-buffer
    (insert (elph-infoview-lean-render-goals elph-test-goals))
    (goto-char (point-min))
    (search-forward "1 =")
    (goto-char (match-beginning 0))
    (elph-infoview-lean--highlight-at-point)
    (should (equal (buffer-substring-no-properties
                    (overlay-start elph-infoview-lean--highlight)
                    (overlay-end elph-infoview-lean--highlight))
                   "1"))
    ;; Outside any subexpression, nothing is highlighted.
    (goto-char (point-min))
    (elph-infoview-lean--highlight-at-point)
    (should-not (overlay-buffer elph-infoview-lean--highlight))))

(ert-deftest elph-infoview-lean-test-anonymous-hypothesis ()
  (let ((s (elph-infoview-lean-render-goals
            (list (list :hyps (vector (list :names ["[anonymous]"] :fvarIds ["f"]
                                            :type (elph-test-text "P")))
                        :type (elph-test-text "Q")
                        :ctx (elph-test-ref 1))))))
    (should (equal (substring-no-properties s) ": P\n⊢ Q"))))

;;;; Ownership of payloads

(ert-deftest elph-infoview-test-payload-ownership ()
  "Sections release every payload they drop and keep the one they show."
  (let* ((released nil) (answers nil)
         (src (get-buffer-create " *elph-test-source*")))
    (unwind-protect
        (progn
          (with-current-buffer src
            (setq-local major-mode 'elph-test-mode))
          (elph-infoview-define-source
           'elph-test-source :title "Test"
           :request (lambda (done) (push done answers) nil)
           :render (lambda (p) (and (cdr p) (format "%s" (cdr p))))
           :key #'cdr
           :release (lambda (p) (push p released))
           :retain #'ignore)
          (let* ((elph-infoview-sources-alist '((elph-test-mode elph-test-source)))
                 (view (elph-infoview--create-view " *elph-test-view*" nil))
                 section)
            (cl-letf (((symbol-function 'derived-mode-p) (lambda (&rest _) t)))
              (elph-infoview--relocate view src 1))
            (setq section (car (elph-infoview--view-sections view)))
            (cl-flet ((answer (p)
                        (elph-infoview--fetch view section)
                        (funcall (pop answers) 'ok p)))
              (let ((p1 (cons 1 "a")) (p2 (cons 2 "a"))
                    (p3 (cons 3 nil)) (p4 (cons 4 "b")))
                (answer p1)
                (should (eq (elph-infoview--section-payload section) p1))
                ;; Same key: the new payload is the one released.
                (answer p2)
                (should (equal released (list p2)))
                ;; Empty: released, and the shown one is kept.
                (answer p3)
                (should (equal released (list p3 p2)))
                (should (eq (elph-infoview--section-payload section) p1))
                ;; New content replaces and releases the shown one.
                (answer p4)
                (should (equal released (list p1 p3 p2)))
                ;; A stale response is released.
                (elph-infoview--fetch view section)
                (let ((stale (pop answers)))
                  (elph-infoview--fetch view section)
                  (funcall stale 'ok (cons 5 "c"))
                  (should (equal (car released) (cons 5 "c"))))
                ;; Killing the view releases what it shows.
                (kill-buffer (elph-infoview--view-buffer view))
                (should (eq (car released) p4))))))
      (kill-buffer src))))

;;; elph-infoview-lean-test.el ends here
