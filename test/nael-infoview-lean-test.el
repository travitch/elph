;;; nael-infoview-lean-test.el --- Tests of the Lean info view  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Rendering of interactive goals, and ownership of RPC payloads by
;; info view sections.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-infoview-lean)

;;;; Rendering

(ert-deftest nael-infoview-lean-test-render ()
  (let ((s (nael-infoview-lean-render-goals nael-test-goals)))
    (should (equal (substring-no-properties s)
                   "case succ\nα : Type\ninst : Monad m\nx y : Nat\nv : Nat := 5\n⊢ x +\n    1 =\n  y\n\n| a + b"))
    (with-temp-buffer
      (insert s)
      (cl-flet ((face-at (str &optional n)
                  (goto-char (point-min))
                  (search-forward str nil nil n)
                  (get-text-property (match-beginning 0) 'face)))
        (should (equal (face-at "case succ")
                       '(nael-infoview-lean-inserted nael-infoview-lean-case)))
        (should (eq (face-at "α") 'nael-infoview-lean-type-name))
        (should (eq (face-at "inst") 'nael-infoview-lean-instance-name))
        (should (eq (face-at "x y") 'nael-infoview-lean-hyp-name))
        (should (equal (face-at "v :")
                       '(nael-infoview-lean-removed nael-infoview-lean-hyp-name)))
        (should (equal (face-at "⊢")
                       '(nael-infoview-lean-inserted nael-infoview-lean-goal-prefix)))
        (should (eq (face-at "| ") 'nael-infoview-lean-goal-prefix))
        (should (eq (face-at "x +") 'nael-infoview-lean-was-changed))
        (should (null (face-at "1 =")))
        (face-at "=\n  y")
        (should (eq (get-text-property (1- (point)) 'face)
                    'nael-infoview-lean-will-delete))))))

(ert-deftest nael-infoview-lean-test-subexpressions ()
  (with-temp-buffer
    (insert (nael-infoview-lean-render-goals nael-test-goals))
    ;; The chain at a position lists the innermost subexpression first.
    (goto-char (point-min))
    (search-forward "⊢ x")
    (let* ((pos (1- (point)))
           (chain (get-text-property pos 'nael-infoview-lean-subexprs)))
      (should (equal (mapcar (lambda (i) (plist-get i :subexprPos)) chain)
                     '("/0/1/0/1" "/0/1" "/")))
      (should (equal (plist-get (car chain) :info) (nael-test-ref 9)))
      (let ((b (nael-infoview-lean-subexpr-bounds (nth 1 chain) pos)))
        (should (equal (buffer-substring-no-properties (car b) (cdr b))
                       "x +\n    1")))
      (let ((b (nael-infoview-lean-subexpr-bounds (nth 2 chain) pos)))
        (should (equal (buffer-substring-no-properties (car b) (cdr b))
                       "x +\n    1 =\n  y")))
      ;; Text belonging only to the outermost expression.
      (search-forward " =")
      (should (equal (plist-get (nael-infoview-lean-subexpr-at (1- (point)))
                                :subexprPos)
                     "/")))
    ;; Hypotheses and goals carry their data.
    (goto-char (point-min))
    (search-forward ":= 5")
    (should (equal (plist-get (get-text-property (1- (point)) 'nael-infoview-lean-hyp)
                              :fvarIds)
                   ["f4"]))
    (should (equal (plist-get (get-text-property (1- (point)) 'nael-infoview-lean-goal)
                              :mvarId)
                   "m1"))
    (goto-char (point-max))
    (should (equal (plist-get (get-text-property (1- (point)) 'nael-infoview-lean-goal)
                              :mvarId)
                   "m2"))))

(ert-deftest nael-infoview-lean-test-highlight ()
  (with-temp-buffer
    (insert (nael-infoview-lean-render-goals nael-test-goals))
    (goto-char (point-min))
    (search-forward "1 =")
    (goto-char (match-beginning 0))
    (nael-infoview-lean--highlight-at-point)
    (should (equal (buffer-substring-no-properties
                    (overlay-start nael-infoview-lean--highlight)
                    (overlay-end nael-infoview-lean--highlight))
                   "1"))
    ;; Outside any subexpression, nothing is highlighted.
    (goto-char (point-min))
    (nael-infoview-lean--highlight-at-point)
    (should-not (overlay-buffer nael-infoview-lean--highlight))))

(ert-deftest nael-infoview-lean-test-anonymous-hypothesis ()
  (let ((s (nael-infoview-lean-render-goals
            (list (list :hyps (vector (list :names ["[anonymous]"] :fvarIds ["f"]
                                            :type (nael-test-text "P")))
                        :type (nael-test-text "Q")
                        :ctx (nael-test-ref 1))))))
    (should (equal (substring-no-properties s) ": P\n⊢ Q"))))

;;;; Ownership of payloads

(ert-deftest nael-infoview-test-payload-ownership ()
  "Sections release every payload they drop and keep the one they show."
  (let* ((released nil) (answers nil)
         (src (get-buffer-create " *nael-test-source*")))
    (unwind-protect
        (progn
          (with-current-buffer src
            (setq-local major-mode 'nael-test-mode))
          (nael-infoview-define-source
           'nael-test-source :title "Test"
           :request (lambda (done) (push done answers) nil)
           :render (lambda (p) (and (cdr p) (format "%s" (cdr p))))
           :key #'cdr
           :release (lambda (p) (push p released))
           :retain #'ignore)
          (let* ((nael-infoview-sources-alist '((nael-test-mode nael-test-source)))
                 (view (nael-infoview--create-view " *nael-test-view*" nil))
                 section)
            (cl-letf (((symbol-function 'derived-mode-p) (lambda (&rest _) t)))
              (nael-infoview--relocate view src 1))
            (setq section (car (nael-infoview--view-sections view)))
            (cl-flet ((answer (p)
                        (nael-infoview--fetch view section)
                        (funcall (pop answers) 'ok p)))
              (let ((p1 (cons 1 "a")) (p2 (cons 2 "a"))
                    (p3 (cons 3 nil)) (p4 (cons 4 "b")))
                (answer p1)
                (should (eq (nael-infoview--section-payload section) p1))
                ;; Same key: the new payload is the one released.
                (answer p2)
                (should (equal released (list p2)))
                ;; Empty: released, and the shown one is kept.
                (answer p3)
                (should (equal released (list p3 p2)))
                (should (eq (nael-infoview--section-payload section) p1))
                ;; New content replaces and releases the shown one.
                (answer p4)
                (should (equal released (list p1 p3 p2)))
                ;; A stale response is released.
                (nael-infoview--fetch view section)
                (let ((stale (pop answers)))
                  (nael-infoview--fetch view section)
                  (funcall stale 'ok (cons 5 "c"))
                  (should (equal (car released) (cons 5 "c"))))
                ;; Killing the view releases what it shows.
                (kill-buffer (nael-infoview--view-buffer view))
                (should (eq (car released) p4))))))
      (kill-buffer src))))

;;; nael-infoview-lean-test.el ends here
