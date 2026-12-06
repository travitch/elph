;;; elph-loogle-consult-test.el --- Tests of the Consult reader of Loogle queries  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; `elph-loogle-consult-read': the choice of it by the default reader,
;; its candidate computation (gating, caching, cancellation), and the
;; whole reader driven by keyboard macros under Vertico, with preview
;; in the info view.  Consult and Vertico are taken from the user's
;; packages when installed; otherwise the tests are skipped.  The
;; backend is fake and answers from timers; no network.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-loogle)

(dolist (package '("consult" "vertico" "compat"))
  (dolist (dir (file-expand-wildcards
                (expand-file-name (concat package "-[0-9]*")
                                  "~/.emacs.d/elpa")))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir))))

(defconst elph-loogle-consult-test-available
  (and (require 'consult nil t)
       (require 'elph-loogle-consult nil t)
       t)
  "Whether Consult, and so this reader, can be tested.")

;;;; Fake backend

(defun elph-loogle-consult-test-hit (name)
  "Return a hit named NAME."
  (list :name name :type "(n : ℕ) : ℕ" :module "Init.Prelude" :doc nil))

(defun elph-loogle-consult-test-result (query names)
  "Return a successful result of QUERY with hits NAMES."
  (list :query query
        :hits (vconcat (mapcar #'elph-loogle-consult-test-hit names))
        :count (length names)
        :header (format "Found %d declarations mentioning %s."
                        (length names) query)
        :error nil :suggestions nil :failure nil))

(defvar elph-loogle-consult-test-answers nil
  "Alist of (QUERY . RESULT) that the fake backend answers.")

(defvar elph-loogle-consult-test-log nil
  "Queries sent to the fake backend, most recent first.")

(defvar elph-loogle-consult-test-cancelled nil
  "Queries whose requests were cancelled, most recent first.")

(defvar elph-loogle-consult-test-delay 0.02
  "Seconds before the fake backend answers, or nil for never.")

(defun elph-loogle-consult-test-search (query callback)
  "Answer QUERY from `elph-loogle-consult-test-answers' after a delay."
  (push query elph-loogle-consult-test-log)
  (let ((timer (and elph-loogle-consult-test-delay
                    (run-with-timer
                     elph-loogle-consult-test-delay nil
                     (lambda ()
                       (funcall callback
                                (or (cdr (assoc query
                                                elph-loogle-consult-test-answers))
                                    (elph-loogle-consult-test-result
                                     query nil))))))))
    (lambda ()
      (push query elph-loogle-consult-test-cancelled)
      (when timer (cancel-timer timer)))))

(elph-loogle-define-backend 'elph-loogle-consult-test
  :search #'elph-loogle-consult-test-search
  :debounce 0)

(defmacro elph-loogle-consult-test-with (answers &rest body)
  "Run BODY with the fake backend answering ANSWERS and an empty cache."
  (declare (indent 1))
  `(let ((elph-loogle-backend 'elph-loogle-consult-test)
         (elph-loogle-debounce nil)
         (elph-loogle-live t)
         (elph-loogle-use-consult t)
         (elph-loogle-min-input 3)
         (elph-loogle--cache nil)
         (elph-loogle--pending (make-hash-table :test #'equal))
         (elph-loogle-consult-test-answers ,answers)
         (elph-loogle-consult-test-log nil)
         (elph-loogle-consult-test-cancelled nil)
         (elph-loogle-consult-test-delay 0.02)
         (elph-loogle-history nil)
         (elph-loogle-consult-preview nil)
         (completion-styles '(basic))
         (completion-category-overrides nil))
     ,@body))

(defun elph-loogle-consult-test-wait (&optional seconds)
  "Run timers for SECONDS (default 0.2)."
  (let ((end (+ (float-time) (or seconds 0.2))))
    (while (< (float-time) end)
      (accept-process-output nil 0.01))))

(defconst elph-loogle-consult-test-succ
  (list (cons "Nat.succ" (elph-loogle-consult-test-result
                          "Nat.succ" '("Nat.succ" "Nat.succ_ne_zero")))
        (cons "Nat.succ_le" (elph-loogle-consult-test-result
                             "Nat.succ_le" '("Nat.succ_le_iff"
                                             "Nat.succ_le_of_lt")))
        (cons "Nat.sucx" (list :query "Nat.sucx" :hits [] :count 0
                               :header nil
                               :error "unknown identifier 'Nat.sucx'"
                               :suggestions '("\"Nat.sucx\"") :failure nil)))
  "Answers of the fake backend.")

;;;; Choosing the reader

(ert-deftest elph-loogle-consult-test-dispatcher ()
  (skip-unless elph-loogle-consult-test-available)
  (cl-letf (((symbol-function 'elph-loogle-completing-read)
             (lambda (&rest _) '("plain" nil)))
            ((symbol-function 'elph-loogle-consult-read)
             (lambda (&rest _) '("consult" nil))))
    (let ((elph-loogle-use-consult t))
      (should (elph-loogle--consult-available-p))
      (should (equal (elph-loogle-read-default "Loogle: ") '("consult" nil))))
    (let ((elph-loogle-use-consult nil))
      (should (equal (elph-loogle-read-default "Loogle: ") '("plain" nil))))))

;;;; Computing candidates

(defun elph-loogle-consult-test-session ()
  "Return a new session in the current buffer."
  (elph-loogle--make-session :origin (current-buffer)
                             :backend elph-loogle-backend))

(ert-deftest elph-loogle-consult-test-compute ()
  (skip-unless elph-loogle-consult-test-available)
  (elph-loogle-consult-test-with elph-loogle-consult-test-succ
    (let* ((session (elph-loogle-consult-test-session))
           (compute (elph-loogle-consult--compute session))
           (got :none))
      ;; An incomplete query is not sent, and gives no new candidates.
      (funcall compute "Nat.succ (" (lambda (c) (setq got c)))
      (should (eq got :none))
      (should-not elph-loogle-consult-test-log)
      ;; A query is sent, and its hits are the candidates.
      (funcall compute "Nat.succ" (lambda (c) (setq got c)))
      (should (equal got '("Nat.succ" "Nat.succ_ne_zero")))
      (should (equal elph-loogle-consult-test-log '("Nat.succ")))
      ;; Asked again, it comes from the cache.
      (funcall compute "Nat.succ" (lambda (c) (setq got c)))
      (should (equal elph-loogle-consult-test-log '("Nat.succ")))
      ;; An error: its suggestions are the candidates, in their group.
      (funcall compute "Nat.sucx" (lambda (c) (setq got c)))
      (should (equal got '("\"Nat.sucx\"")))
      (should (equal (elph-loogle--group session "\"Nat.sucx\"" nil)
                     "Did you mean"))
      (should (equal (elph-loogle--interpret session "\"Nat.sucx\"")
                     '("\"Nat.sucx\"" nil))))))

(ert-deftest elph-loogle-consult-test-compute-interrupted ()
  ;; Input interrupts the wait (Consult runs the computation in
  ;; `while-no-input'): the search is cancelled.
  (skip-unless elph-loogle-consult-test-available)
  (elph-loogle-consult-test-with elph-loogle-consult-test-succ
    (let* ((elph-loogle-consult-test-delay nil)
           (session (elph-loogle-consult-test-session))
           (compute (elph-loogle-consult--compute session))
           (called nil))
      (with-timeout (0.1)
        (funcall compute "Nat.succ" (lambda (_) (setq called t))))
      (should-not called)
      (should (equal elph-loogle-consult-test-cancelled '("Nat.succ")))
      (should-not (elph-loogle--session-searching session))
      (should (= (hash-table-count elph-loogle--pending) 0)))))

;;;; Driving the minibuffer

(defvar elph-loogle-consult-test-probes nil
  "What `elph-loogle-consult-test-probe' saw, most recent first.")

(defvar elph-loogle-consult-test-probe-function nil
  "Function whose value `elph-loogle-consult-test-probe' records, or nil.")

(defun elph-loogle-consult-test-pause ()
  "Let timers run, as if the user paused typing."
  (interactive)
  (elph-loogle-consult-test-wait 0.6))

(defun elph-loogle-consult-test-probe ()
  "Record the candidates that Vertico shows, or the probe function's value."
  (interactive)
  (push (if elph-loogle-consult-test-probe-function
            (funcall elph-loogle-consult-test-probe-function)
          (mapcar #'substring-no-properties vertico--candidates))
        elph-loogle-consult-test-probes))

(defvar vertico--candidates)

(defvar-keymap elph-loogle-consult-test-map
  "<f5>" #'elph-loogle-consult-test-pause
  "<f6>" #'elph-loogle-consult-test-probe)

(defun elph-loogle-consult-test-keys ()
  "Add the test keys to the minibuffer's keymap."
  (use-local-map (make-composed-keymap elph-loogle-consult-test-map
                                       (current-local-map))))

(defun elph-loogle-consult-test-run (keys)
  "Read a query with `elph-loogle-consult-read' while executing KEYS.
Return its value, or nil after a quit.  Vertico is on meanwhile."
  (let ((value nil)
        (map (make-sparse-keymap))
        (global (current-global-map)))
    (define-key map (kbd "<f12>")
                (lambda () (interactive)
                  (setq value (elph-loogle-consult-read "Loogle: "))))
    (unwind-protect
        (progn
          (vertico-mode 1)
          (use-global-map (make-composed-keymap map global))
          (minibuffer-with-setup-hook
              (:append #'elph-loogle-consult-test-keys)
            (condition-case nil
                (execute-kbd-macro (vconcat (kbd "<f12>") (kbd keys)))
              (quit nil))))
      (use-global-map global)
      (vertico-mode -1))
    value))

(defmacro elph-loogle-consult-test-ui (&rest body)
  "Run BODY if Consult and Vertico can be tested, else skip."
  (declare (indent 0))
  `(progn
     (skip-unless (and elph-loogle-consult-test-available
                       (require 'vertico nil t)))
     (elph-loogle-consult-test-with elph-loogle-consult-test-succ
       ;; A keyboard macro types without pauses, but Consult's own
       ;; waits run timers: only a real debounce keeps keys together.
       (let ((elph-loogle-debounce 0.2)
             (elph-loogle-consult-test-probes nil)
             (elph-loogle-consult-test-probe-function nil))
         ,@body))))

(ert-deftest elph-loogle-consult-test-typing ()
  (elph-loogle-consult-test-ui
    ;; One query per pause in typing; the hits replace each other.
    (should (equal (elph-loogle-consult-test-run
                    "Nat.succ <f5> <f6> _le <f5> <f6> M-RET")
                   '("Nat.succ_le" nil)))
    (should (equal elph-loogle-consult-test-log '("Nat.succ_le" "Nat.succ")))
    (should (equal (reverse elph-loogle-consult-test-probes)
                   '(("Nat.succ" "Nat.succ_ne_zero")
                     ("Nat.succ_le_iff" "Nat.succ_le_of_lt"))))
    (should (equal (car elph-loogle-history) "Nat.succ_le"))))

(ert-deftest elph-loogle-consult-test-select-hit ()
  (elph-loogle-consult-test-ui
    (should (equal (elph-loogle-consult-test-run
                    "Nat.succ_le <f5> C-n RET")
                   '("Nat.succ_le" "Nat.succ_le_of_lt")))))

(ert-deftest elph-loogle-consult-test-select-suggestion ()
  (elph-loogle-consult-test-ui
    (should (equal (elph-loogle-consult-test-run "Nat.sucx <f5> <f6> RET")
                   '("\"Nat.sucx\"" nil)))
    (should (equal elph-loogle-consult-test-probes '(("\"Nat.sucx\""))))))

(ert-deftest elph-loogle-consult-test-whole-input ()
  ;; Commas and `#' are part of the query: no splitting.
  (elph-loogle-consult-test-ui
    (let ((consult-async-split-style 'comma))
      (should (equal (elph-loogle-consult-test-run
                      "List.map, SPC C-q \" zip C-q \" <f5> M-RET")
                     '("List.map, \"zip\"" nil))))
    (let ((consult-async-split-style 'perl))
      (should (equal (elph-loogle-consult-test-run "foo#bar <f5> M-RET")
                     '("foo#bar" nil))))
    (should (equal elph-loogle-consult-test-log
                   '("foo#bar" "List.map, \"zip\"")))))

(ert-deftest elph-loogle-consult-test-gating-and-cleanup ()
  ;; Too short or incomplete queries are not sent; a quit leaves no
  ;; timer or request behind.
  (elph-loogle-consult-test-ui
    (let ((timers (copy-sequence timer-list)))
      (should-not (elph-loogle-consult-test-run
                   "Na <f5> t.succ C-q SPC ( <f5> C-g"))
      (should-not elph-loogle-consult-test-log)
      (should (= (hash-table-count elph-loogle--pending) 0))
      (should-not (cl-remove-if-not
                   (lambda (timer)
                     (string-match-p "elph-loogle"
                                     (format "%S" (timer--function timer))))
                   (cl-set-difference timer-list timers))))))

;;;; Preview

(defvar elph-infoview--following)
(declare-function elph-infoview--location-buffer "elph-infoview")
(declare-function elph-infoview--view-marker "elph-infoview")
(declare-function elph-infoview--view-buffer "elph-infoview")
(declare-function elph-infoview--live-p "elph-infoview")
(declare-function elph-infoview--visible-p "elph-infoview")
(declare-function elph-infoview--relocate "elph-infoview")
(declare-function elph-infoview--following-view "elph-infoview")

(defun elph-loogle-consult-test-located ()
  "Return the hit, or the buffer name, where the following view is."
  (let* ((view elph-infoview--following)
         (buffer (and (elph-infoview--live-p view)
                      (elph-infoview--location-buffer view))))
    (cond ((null buffer) nil)
          ((with-current-buffer buffer (derived-mode-p 'elph-loogle-mode))
           (with-current-buffer buffer
             (elph-loogle-hit-name
              (elph-loogle-hit-at (elph-infoview--view-marker view)))))
          (t (buffer-name buffer)))))

(defun elph-loogle-consult-test-preview-buffers ()
  "Return the live hidden buffers of preview."
  (seq-filter (lambda (buffer)
                (string-prefix-p " *elph-loogle-preview*" (buffer-name buffer)))
              (buffer-list)))

(defmacro elph-loogle-consult-test-preview (&rest body)
  "Run BODY with preview on, if it can be tested; clean up the views."
  (declare (indent 0))
  `(elph-loogle-consult-test-ui
     (skip-unless (require 'elph-infoview-lean nil t))
     (let ((elph-loogle-consult-preview t)
           (elph-loogle-show-infoview t)
           (consult-preview-key 'any)
           (elph-loogle-consult-test-probe-function
            #'elph-loogle-consult-test-located))
       (unwind-protect
           (progn ,@body)
         (when (elph-infoview--live-p elph-infoview--following)
           (kill-buffer (elph-infoview--view-buffer
                         elph-infoview--following)))))))

(ert-deftest elph-loogle-consult-test-preview-abort-restores ()
  (elph-loogle-consult-test-preview
    (with-temp-buffer
      (rename-buffer "origin.lean" t)
      (insert "theorem foo : True := trivial\n")
      (let ((origin (buffer-name))
            (view (elph-infoview--following-view)))
        (display-buffer (elph-infoview--view-buffer view))
        (elph-infoview--relocate view (current-buffer) 5)
        (should-not (elph-loogle-consult-test-run
                     "Nat.succ_le <f5> <f6> C-n <f5> <f6> C-g"))
        ;; The highlighted hits were shown in the info view.
        (should (equal (reverse elph-loogle-consult-test-probes)
                       '("Nat.succ_le_iff" "Nat.succ_le_of_lt")))
        ;; After the quit, the view is back where it was, and visible.
        (should (equal (elph-loogle-consult-test-located) origin))
        (should (= (elph-infoview--view-marker view) 5))
        (should (elph-infoview--visible-p view))
        (should-not (elph-loogle-consult-test-preview-buffers))))))

(ert-deftest elph-loogle-consult-test-preview-abort-removes-view ()
  ;; Without a following view before, preview makes one and the quit
  ;; removes it.
  (elph-loogle-consult-test-preview
    (when (elph-infoview--live-p elph-infoview--following)
      (kill-buffer (elph-infoview--view-buffer elph-infoview--following)))
    (with-temp-buffer
      (should-not (elph-loogle-consult-test-run
                   "Nat.succ <f5> <f6> C-g"))
      (should (equal elph-loogle-consult-test-probes '("Nat.succ")))
      (should-not (elph-infoview--live-p elph-infoview--following))
      (should-not (elph-loogle-consult-test-preview-buffers)))))

(ert-deftest elph-loogle-consult-test-preview-accept ()
  ;; Accepting keeps the view (the results take over) and leaves no
  ;; hidden buffer.
  (elph-loogle-consult-test-preview
    (with-temp-buffer
      (should (equal (elph-loogle-consult-test-run
                      "Nat.succ <f5> C-n <f5> <f6> RET")
                     '("Nat.succ" "Nat.succ_ne_zero")))
      (should (equal elph-loogle-consult-test-probes '("Nat.succ_ne_zero")))
      (should (elph-infoview--live-p elph-infoview--following))
      (should-not (elph-loogle-consult-test-preview-buffers)))))

;;;; Embark

(ert-deftest elph-loogle-consult-test-export ()
  (skip-unless elph-loogle-consult-test-available)
  (elph-loogle-consult-test-with elph-loogle-consult-test-succ
    (let* ((session (elph-loogle-consult-test-session))
           (elph-loogle-consult--last-session session)
           (shown nil))
      (setf (elph-loogle--session-result session)
            (cdr (assoc "Nat.succ" elph-loogle-consult-test-succ)))
      (cl-letf (((symbol-function 'elph-loogle-show-results)
                 (lambda (query result selected &rest _)
                   (setq shown (list query (elph-loogle-result-query result)
                                     selected)))))
        (elph-loogle-consult-export '("Nat.succ_ne_zero" "Nat.succ"))
        (should (equal shown '("Nat.succ" "Nat.succ" "Nat.succ_ne_zero")))))))

(provide 'elph-loogle-consult-test)
;;; elph-loogle-consult-test.el ends here
