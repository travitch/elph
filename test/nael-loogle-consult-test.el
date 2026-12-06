;;; nael-loogle-consult-test.el --- Tests of the Consult reader of Loogle queries  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; `nael-loogle-consult-read': the choice of it by the default reader,
;; its candidate computation (gating, caching, cancellation), and the
;; whole reader driven by keyboard macros under Vertico, with preview
;; in the info view.  Consult and Vertico are taken from the user's
;; packages when installed; otherwise the tests are skipped.  The
;; backend is fake and answers from timers; no network.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-loogle)

(dolist (package '("consult" "vertico" "compat"))
  (dolist (dir (file-expand-wildcards
                (expand-file-name (concat package "-[0-9]*")
                                  "~/.emacs.d/elpa")))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir))))

(defconst nael-loogle-consult-test-available
  (and (require 'consult nil t)
       (require 'nael-loogle-consult nil t)
       t)
  "Whether Consult, and so this reader, can be tested.")

;;;; Fake backend

(defun nael-loogle-consult-test-hit (name)
  "Return a hit named NAME."
  (list :name name :type "(n : ℕ) : ℕ" :module "Init.Prelude" :doc nil))

(defun nael-loogle-consult-test-result (query names)
  "Return a successful result of QUERY with hits NAMES."
  (list :query query
        :hits (vconcat (mapcar #'nael-loogle-consult-test-hit names))
        :count (length names)
        :header (format "Found %d declarations mentioning %s."
                        (length names) query)
        :error nil :suggestions nil :failure nil))

(defvar nael-loogle-consult-test-answers nil
  "Alist of (QUERY . RESULT) that the fake backend answers.")

(defvar nael-loogle-consult-test-log nil
  "Queries sent to the fake backend, most recent first.")

(defvar nael-loogle-consult-test-cancelled nil
  "Queries whose requests were cancelled, most recent first.")

(defvar nael-loogle-consult-test-delay 0.02
  "Seconds before the fake backend answers, or nil for never.")

(defun nael-loogle-consult-test-search (query callback)
  "Answer QUERY from `nael-loogle-consult-test-answers' after a delay."
  (push query nael-loogle-consult-test-log)
  (let ((timer (and nael-loogle-consult-test-delay
                    (run-with-timer
                     nael-loogle-consult-test-delay nil
                     (lambda ()
                       (funcall callback
                                (or (cdr (assoc query
                                                nael-loogle-consult-test-answers))
                                    (nael-loogle-consult-test-result
                                     query nil))))))))
    (lambda ()
      (push query nael-loogle-consult-test-cancelled)
      (when timer (cancel-timer timer)))))

(nael-loogle-define-backend 'nael-loogle-consult-test
  :search #'nael-loogle-consult-test-search
  :debounce 0)

(defmacro nael-loogle-consult-test-with (answers &rest body)
  "Run BODY with the fake backend answering ANSWERS and an empty cache."
  (declare (indent 1))
  `(let ((nael-loogle-backend 'nael-loogle-consult-test)
         (nael-loogle-debounce nil)
         (nael-loogle-live t)
         (nael-loogle-use-consult t)
         (nael-loogle-min-input 3)
         (nael-loogle--cache nil)
         (nael-loogle--pending (make-hash-table :test #'equal))
         (nael-loogle-consult-test-answers ,answers)
         (nael-loogle-consult-test-log nil)
         (nael-loogle-consult-test-cancelled nil)
         (nael-loogle-consult-test-delay 0.02)
         (nael-loogle-history nil)
         (nael-loogle-consult-preview nil)
         (completion-styles '(basic))
         (completion-category-overrides nil))
     ,@body))

(defun nael-loogle-consult-test-wait (&optional seconds)
  "Run timers for SECONDS (default 0.2)."
  (let ((end (+ (float-time) (or seconds 0.2))))
    (while (< (float-time) end)
      (accept-process-output nil 0.01))))

(defconst nael-loogle-consult-test-succ
  (list (cons "Nat.succ" (nael-loogle-consult-test-result
                          "Nat.succ" '("Nat.succ" "Nat.succ_ne_zero")))
        (cons "Nat.succ_le" (nael-loogle-consult-test-result
                             "Nat.succ_le" '("Nat.succ_le_iff"
                                             "Nat.succ_le_of_lt")))
        (cons "Nat.sucx" (list :query "Nat.sucx" :hits [] :count 0
                               :header nil
                               :error "unknown identifier 'Nat.sucx'"
                               :suggestions '("\"Nat.sucx\"") :failure nil)))
  "Answers of the fake backend.")

;;;; Choosing the reader

(ert-deftest nael-loogle-consult-test-dispatcher ()
  (skip-unless nael-loogle-consult-test-available)
  (cl-letf (((symbol-function 'nael-loogle-completing-read)
             (lambda (&rest _) '("plain" nil)))
            ((symbol-function 'nael-loogle-consult-read)
             (lambda (&rest _) '("consult" nil))))
    (let ((nael-loogle-use-consult t))
      (should (nael-loogle--consult-available-p))
      (should (equal (nael-loogle-read-default "Loogle: ") '("consult" nil))))
    (let ((nael-loogle-use-consult nil))
      (should (equal (nael-loogle-read-default "Loogle: ") '("plain" nil))))))

;;;; Computing candidates

(defun nael-loogle-consult-test-session ()
  "Return a new session in the current buffer."
  (nael-loogle--make-session :origin (current-buffer)
                             :backend nael-loogle-backend))

(ert-deftest nael-loogle-consult-test-compute ()
  (skip-unless nael-loogle-consult-test-available)
  (nael-loogle-consult-test-with nael-loogle-consult-test-succ
    (let* ((session (nael-loogle-consult-test-session))
           (compute (nael-loogle-consult--compute session))
           (got :none))
      ;; An incomplete query is not sent, and gives no new candidates.
      (funcall compute "Nat.succ (" (lambda (c) (setq got c)))
      (should (eq got :none))
      (should-not nael-loogle-consult-test-log)
      ;; A query is sent, and its hits are the candidates.
      (funcall compute "Nat.succ" (lambda (c) (setq got c)))
      (should (equal got '("Nat.succ" "Nat.succ_ne_zero")))
      (should (equal nael-loogle-consult-test-log '("Nat.succ")))
      ;; Asked again, it comes from the cache.
      (funcall compute "Nat.succ" (lambda (c) (setq got c)))
      (should (equal nael-loogle-consult-test-log '("Nat.succ")))
      ;; An error: its suggestions are the candidates, in their group.
      (funcall compute "Nat.sucx" (lambda (c) (setq got c)))
      (should (equal got '("\"Nat.sucx\"")))
      (should (equal (nael-loogle--group session "\"Nat.sucx\"" nil)
                     "Did you mean"))
      (should (equal (nael-loogle--interpret session "\"Nat.sucx\"")
                     '("\"Nat.sucx\"" nil))))))

(ert-deftest nael-loogle-consult-test-compute-interrupted ()
  ;; Input interrupts the wait (Consult runs the computation in
  ;; `while-no-input'): the search is cancelled.
  (skip-unless nael-loogle-consult-test-available)
  (nael-loogle-consult-test-with nael-loogle-consult-test-succ
    (let* ((nael-loogle-consult-test-delay nil)
           (session (nael-loogle-consult-test-session))
           (compute (nael-loogle-consult--compute session))
           (called nil))
      (with-timeout (0.1)
        (funcall compute "Nat.succ" (lambda (_) (setq called t))))
      (should-not called)
      (should (equal nael-loogle-consult-test-cancelled '("Nat.succ")))
      (should-not (nael-loogle--session-searching session))
      (should (= (hash-table-count nael-loogle--pending) 0)))))

;;;; Driving the minibuffer

(defvar nael-loogle-consult-test-probes nil
  "What `nael-loogle-consult-test-probe' saw, most recent first.")

(defvar nael-loogle-consult-test-probe-function nil
  "Function whose value `nael-loogle-consult-test-probe' records, or nil.")

(defun nael-loogle-consult-test-pause ()
  "Let timers run, as if the user paused typing."
  (interactive)
  (nael-loogle-consult-test-wait 0.6))

(defun nael-loogle-consult-test-probe ()
  "Record the candidates that Vertico shows, or the probe function's value."
  (interactive)
  (push (if nael-loogle-consult-test-probe-function
            (funcall nael-loogle-consult-test-probe-function)
          (mapcar #'substring-no-properties vertico--candidates))
        nael-loogle-consult-test-probes))

(defvar vertico--candidates)

(defvar-keymap nael-loogle-consult-test-map
  "<f5>" #'nael-loogle-consult-test-pause
  "<f6>" #'nael-loogle-consult-test-probe)

(defun nael-loogle-consult-test-keys ()
  "Add the test keys to the minibuffer's keymap."
  (use-local-map (make-composed-keymap nael-loogle-consult-test-map
                                       (current-local-map))))

(defun nael-loogle-consult-test-run (keys)
  "Read a query with `nael-loogle-consult-read' while executing KEYS.
Return its value, or nil after a quit.  Vertico is on meanwhile."
  (let ((value nil)
        (map (make-sparse-keymap))
        (global (current-global-map)))
    (define-key map (kbd "<f12>")
                (lambda () (interactive)
                  (setq value (nael-loogle-consult-read "Loogle: "))))
    (unwind-protect
        (progn
          (vertico-mode 1)
          (use-global-map (make-composed-keymap map global))
          (minibuffer-with-setup-hook
              (:append #'nael-loogle-consult-test-keys)
            (condition-case nil
                (execute-kbd-macro (vconcat (kbd "<f12>") (kbd keys)))
              (quit nil))))
      (use-global-map global)
      (vertico-mode -1))
    value))

(defmacro nael-loogle-consult-test-ui (&rest body)
  "Run BODY if Consult and Vertico can be tested, else skip."
  (declare (indent 0))
  `(progn
     (skip-unless (and nael-loogle-consult-test-available
                       (require 'vertico nil t)))
     (nael-loogle-consult-test-with nael-loogle-consult-test-succ
       ;; A keyboard macro types without pauses, but Consult's own
       ;; waits run timers: only a real debounce keeps keys together.
       (let ((nael-loogle-debounce 0.2)
             (nael-loogle-consult-test-probes nil)
             (nael-loogle-consult-test-probe-function nil))
         ,@body))))

(ert-deftest nael-loogle-consult-test-typing ()
  (nael-loogle-consult-test-ui
    ;; One query per pause in typing; the hits replace each other.
    (should (equal (nael-loogle-consult-test-run
                    "Nat.succ <f5> <f6> _le <f5> <f6> M-RET")
                   '("Nat.succ_le" nil)))
    (should (equal nael-loogle-consult-test-log '("Nat.succ_le" "Nat.succ")))
    (should (equal (reverse nael-loogle-consult-test-probes)
                   '(("Nat.succ" "Nat.succ_ne_zero")
                     ("Nat.succ_le_iff" "Nat.succ_le_of_lt"))))
    (should (equal (car nael-loogle-history) "Nat.succ_le"))))

(ert-deftest nael-loogle-consult-test-select-hit ()
  (nael-loogle-consult-test-ui
    (should (equal (nael-loogle-consult-test-run
                    "Nat.succ_le <f5> C-n RET")
                   '("Nat.succ_le" "Nat.succ_le_of_lt")))))

(ert-deftest nael-loogle-consult-test-select-suggestion ()
  (nael-loogle-consult-test-ui
    (should (equal (nael-loogle-consult-test-run "Nat.sucx <f5> <f6> RET")
                   '("\"Nat.sucx\"" nil)))
    (should (equal nael-loogle-consult-test-probes '(("\"Nat.sucx\""))))))

(ert-deftest nael-loogle-consult-test-whole-input ()
  ;; Commas and `#' are part of the query: no splitting.
  (nael-loogle-consult-test-ui
    (let ((consult-async-split-style 'comma))
      (should (equal (nael-loogle-consult-test-run
                      "List.map, SPC C-q \" zip C-q \" <f5> M-RET")
                     '("List.map, \"zip\"" nil))))
    (let ((consult-async-split-style 'perl))
      (should (equal (nael-loogle-consult-test-run "foo#bar <f5> M-RET")
                     '("foo#bar" nil))))
    (should (equal nael-loogle-consult-test-log
                   '("foo#bar" "List.map, \"zip\"")))))

(ert-deftest nael-loogle-consult-test-gating-and-cleanup ()
  ;; Too short or incomplete queries are not sent; a quit leaves no
  ;; timer or request behind.
  (nael-loogle-consult-test-ui
    (let ((timers (copy-sequence timer-list)))
      (should-not (nael-loogle-consult-test-run
                   "Na <f5> t.succ C-q SPC ( <f5> C-g"))
      (should-not nael-loogle-consult-test-log)
      (should (= (hash-table-count nael-loogle--pending) 0))
      (should-not (cl-remove-if-not
                   (lambda (timer)
                     (string-match-p "nael-loogle"
                                     (format "%S" (timer--function timer))))
                   (cl-set-difference timer-list timers))))))

;;;; Preview

(defvar nael-infoview--following)
(declare-function nael-infoview--location-buffer "nael-infoview")
(declare-function nael-infoview--view-marker "nael-infoview")
(declare-function nael-infoview--view-buffer "nael-infoview")
(declare-function nael-infoview--live-p "nael-infoview")
(declare-function nael-infoview--visible-p "nael-infoview")
(declare-function nael-infoview--relocate "nael-infoview")
(declare-function nael-infoview--following-view "nael-infoview")

(defun nael-loogle-consult-test-located ()
  "Return the hit, or the buffer name, where the following view is."
  (let* ((view nael-infoview--following)
         (buffer (and (nael-infoview--live-p view)
                      (nael-infoview--location-buffer view))))
    (cond ((null buffer) nil)
          ((with-current-buffer buffer (derived-mode-p 'nael-loogle-mode))
           (with-current-buffer buffer
             (nael-loogle-hit-name
              (nael-loogle-hit-at (nael-infoview--view-marker view)))))
          (t (buffer-name buffer)))))

(defun nael-loogle-consult-test-preview-buffers ()
  "Return the live hidden buffers of preview."
  (seq-filter (lambda (buffer)
                (string-prefix-p " *nael-loogle-preview*" (buffer-name buffer)))
              (buffer-list)))

(defmacro nael-loogle-consult-test-preview (&rest body)
  "Run BODY with preview on, if it can be tested; clean up the views."
  (declare (indent 0))
  `(nael-loogle-consult-test-ui
     (skip-unless (require 'nael-infoview-lean nil t))
     (let ((nael-loogle-consult-preview t)
           (nael-loogle-show-infoview t)
           (consult-preview-key 'any)
           (nael-loogle-consult-test-probe-function
            #'nael-loogle-consult-test-located))
       (unwind-protect
           (progn ,@body)
         (when (nael-infoview--live-p nael-infoview--following)
           (kill-buffer (nael-infoview--view-buffer
                         nael-infoview--following)))))))

(ert-deftest nael-loogle-consult-test-preview-abort-restores ()
  (nael-loogle-consult-test-preview
    (with-temp-buffer
      (rename-buffer "origin.lean" t)
      (insert "theorem foo : True := trivial\n")
      (let ((origin (buffer-name))
            (view (nael-infoview--following-view)))
        (display-buffer (nael-infoview--view-buffer view))
        (nael-infoview--relocate view (current-buffer) 5)
        (should-not (nael-loogle-consult-test-run
                     "Nat.succ_le <f5> <f6> C-n <f5> <f6> C-g"))
        ;; The highlighted hits were shown in the info view.
        (should (equal (reverse nael-loogle-consult-test-probes)
                       '("Nat.succ_le_iff" "Nat.succ_le_of_lt")))
        ;; After the quit, the view is back where it was, and visible.
        (should (equal (nael-loogle-consult-test-located) origin))
        (should (= (nael-infoview--view-marker view) 5))
        (should (nael-infoview--visible-p view))
        (should-not (nael-loogle-consult-test-preview-buffers))))))

(ert-deftest nael-loogle-consult-test-preview-abort-removes-view ()
  ;; Without a following view before, preview makes one and the quit
  ;; removes it.
  (nael-loogle-consult-test-preview
    (when (nael-infoview--live-p nael-infoview--following)
      (kill-buffer (nael-infoview--view-buffer nael-infoview--following)))
    (with-temp-buffer
      (should-not (nael-loogle-consult-test-run
                   "Nat.succ <f5> <f6> C-g"))
      (should (equal nael-loogle-consult-test-probes '("Nat.succ")))
      (should-not (nael-infoview--live-p nael-infoview--following))
      (should-not (nael-loogle-consult-test-preview-buffers)))))

(ert-deftest nael-loogle-consult-test-preview-accept ()
  ;; Accepting keeps the view (the results take over) and leaves no
  ;; hidden buffer.
  (nael-loogle-consult-test-preview
    (with-temp-buffer
      (should (equal (nael-loogle-consult-test-run
                      "Nat.succ <f5> C-n <f5> <f6> RET")
                     '("Nat.succ" "Nat.succ_ne_zero")))
      (should (equal nael-loogle-consult-test-probes '("Nat.succ_ne_zero")))
      (should (nael-infoview--live-p nael-infoview--following))
      (should-not (nael-loogle-consult-test-preview-buffers)))))

;;;; Embark

(ert-deftest nael-loogle-consult-test-export ()
  (skip-unless nael-loogle-consult-test-available)
  (nael-loogle-consult-test-with nael-loogle-consult-test-succ
    (let* ((session (nael-loogle-consult-test-session))
           (nael-loogle-consult--last-session session)
           (shown nil))
      (setf (nael-loogle--session-result session)
            (cdr (assoc "Nat.succ" nael-loogle-consult-test-succ)))
      (cl-letf (((symbol-function 'nael-loogle-show-results)
                 (lambda (query result selected &rest _)
                   (setq shown (list query (nael-loogle-result-query result)
                                     selected)))))
        (nael-loogle-consult-export '("Nat.succ_ne_zero" "Nat.succ"))
        (should (equal shown '("Nat.succ" "Nat.succ" "Nat.succ_ne_zero")))))))

(provide 'nael-loogle-consult-test)
;;; nael-loogle-consult-test.el ends here
