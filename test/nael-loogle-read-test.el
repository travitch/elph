;;; nael-loogle-read-test.el --- Tests of the Loogle query reader  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The completion table and style of `nael-loogle-completing-read', its
;; group titles and affixes, the interpretation of what
;; `completing-read' returns, the search while typing (debounce,
;; cancellation, cleanup), the choice of the reader, and the whole
;; reader driven by keyboard macros under the default completion UI,
;; Fido, and Vertico with Orderless when they are installed.  The
;; backend is fake and answers from timers; no network.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-loogle)

;; Vertico and Orderless, if installed for the user.
(dolist (package '("vertico" "orderless"))
  (dolist (dir (file-expand-wildcards
                (expand-file-name (concat package "-[0-9]*")
                                  "~/.emacs.d/elpa")))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir))))

;;;; Fake backend

(defun nael-loogle-read-test-hit (name &optional type module)
  "Return a hit named NAME."
  (list :name name :type (or type "(n : ℕ) : ℕ")
        :module (or module "Init.Prelude") :doc nil))

(defun nael-loogle-read-test-result (query names &optional count)
  "Return a successful result of QUERY with hits NAMES."
  (list :query query
        :hits (vconcat (mapcar #'nael-loogle-read-test-hit names))
        :count (or count (length names))
        :header (format "Found %d declarations mentioning %s.\nOf these, only the first %d are shown."
                        (or count (length names)) query (length names))
        :error nil :suggestions nil :failure nil))

(defvar nael-loogle-read-test-answers nil
  "Alist of (QUERY . RESULT) that the fake backend answers.")

(defvar nael-loogle-read-test-log nil
  "Queries sent to the fake backend, most recent first.")

(defvar nael-loogle-read-test-cancelled nil
  "Queries whose requests were cancelled, most recent first.")

(defvar nael-loogle-read-test-delay 0.02
  "Seconds before the fake backend answers.")

(defun nael-loogle-read-test-search (query callback)
  "Answer QUERY from `nael-loogle-read-test-answers' after a delay."
  (push query nael-loogle-read-test-log)
  (let ((timer (run-with-timer
                nael-loogle-read-test-delay nil
                (lambda ()
                  (funcall callback
                           (or (cdr (assoc query nael-loogle-read-test-answers))
                               (nael-loogle-read-test-result query nil)))))))
    (lambda ()
      (push query nael-loogle-read-test-cancelled)
      (cancel-timer timer))))

(nael-loogle-define-backend 'nael-loogle-read-test
  :search #'nael-loogle-read-test-search
  :debounce 0)

(defmacro nael-loogle-read-test-with (answers &rest body)
  "Run BODY with the fake backend answering ANSWERS and an empty cache."
  (declare (indent 1))
  `(let ((nael-loogle-backend 'nael-loogle-read-test)
         (nael-loogle-debounce nil)
         (nael-loogle-live t)
         (nael-loogle-use-consult nil)
         (nael-loogle-min-input 3)
         (nael-loogle-sync-wait 0.8)
         (nael-loogle--cache nil)
         (nael-loogle--pending (make-hash-table :test #'equal))
         (nael-loogle-read-test-answers ,answers)
         (nael-loogle-read-test-log nil)
         (nael-loogle-read-test-cancelled nil)
         (nael-loogle-history nil)
         (completion-styles '(basic))
         (completion-category-overrides nil))
     ,@body))

(defun nael-loogle-read-test-wait (&optional seconds)
  "Run timers for SECONDS (default 0.2)."
  (let ((end (+ (float-time) (or seconds 0.2))))
    (while (< (float-time) end)
      (accept-process-output nil 0.01))))

(defun nael-loogle-read-test-session (result)
  "Return a session whose last result is RESULT."
  (nael-loogle--make-session :origin (current-buffer)
                             :backend nael-loogle-backend
                             :result result))

(defconst nael-loogle-read-test-pow
  (nael-loogle-read-test-result "_ * (_ ^ _)" '("mul_pow" "pow_mul" "mul_pow_sub_one") 1239)
  "A result whose hits do not contain the query.")

;;;; The table and the style

(defun nael-loogle-read-test-proper (list)
  "Return LIST without the base size in its last cdr."
  (cl-loop for tail on list collect (car tail)))

(ert-deftest nael-loogle-read-test-style-passes-hits-through ()
  (nael-loogle-read-test-with nil
    (let* ((session (nael-loogle-read-test-session nael-loogle-read-test-pow))
           (table (nael-loogle--table session))
           (input "_ * (_ ^ _)"))
      ;; Without the style, a style that filters, such as `flex', finds
      ;; nothing.
      (let ((completion-category-defaults nil)
            (completion-styles '(flex)))
        (should-not (completion-all-completions input table nil
                                                (length input))))
      (let ((completion-styles '(flex))
            (all (completion-all-completions input table nil (length input))))
        (should (equal (nael-loogle-read-test-proper all)
                       '("mul_pow" "pow_mul" "mul_pow_sub_one")))
        (should (equal (cdr (last all)) 0)))
      ;; TAB leaves the query alone.
      (should (equal (completion-try-completion input table nil (length input))
                     (cons input (length input))))
      (should (test-completion "pow_mul" table))
      (should-not (test-completion "nope" table)))))

(ert-deftest nael-loogle-read-test-style-with-orderless ()
  (skip-unless (require 'orderless nil t))
  (nael-loogle-read-test-with nil
    (let* ((completion-styles '(orderless basic))
           (session (nael-loogle-read-test-session nael-loogle-read-test-pow))
           (table (nael-loogle--table session))
           (input "_ * (_ ^ _)"))
      (should (equal (nael-loogle-read-test-proper
                      (completion-all-completions input table nil
                                                  (length input)))
                     '("mul_pow" "pow_mul" "mul_pow_sub_one"))))))

(ert-deftest nael-loogle-read-test-metadata ()
  (nael-loogle-read-test-with nil
    (let* ((session (nael-loogle-read-test-session nael-loogle-read-test-pow))
           (table (nael-loogle--table session))
           (metadata (completion-metadata "_ * (_ ^ _)" table nil)))
      (should (eq (completion-metadata-get metadata 'category) 'nael-loogle))
      (should (eq (completion-metadata-get metadata 'display-sort-function)
                  'identity))
      (all-completions "_ * (_ ^ _)" table)
      (let ((group (completion-metadata-get metadata 'group-function)))
        (should (equal (funcall group "mul_pow" nil)
                       "Found 1239 declarations mentioning _ * (_ ^ _) (first 3)"))
        (should (equal (funcall group "mul_pow" t) "mul_pow")))
      (let* ((affix (completion-metadata-get metadata 'affixation-function))
             (entry (car (funcall affix '("mul_pow")))))
        (should (equal (car entry) "mul_pow"))
        (should (string-match-p "(n : ℕ) : ℕ" (nth 2 entry)))
        (should (string-match-p "Init.Prelude" (nth 2 entry)))
        (should (eq (get-text-property (1- (length (nth 2 entry)))
                                       'face (nth 2 entry))
                    'nael-loogle-module))))))

(ert-deftest nael-loogle-read-test-stale-title ()
  (nael-loogle-read-test-with nil
    (let* ((session (nael-loogle-read-test-session
                     (nael-loogle-read-test-result "Nat.succ" '("Nat.succ"))))
           (table (nael-loogle--table session)))
      (setf (nael-loogle--session-searching session) "Nat.succ_le")
      (should (equal (all-completions "Nat.succ_le" table) '("Nat.succ")))
      (should (string-suffix-p "(updating: Nat.succ_le)"
                               (nael-loogle--group session "Nat.succ" nil))))))

(ert-deftest nael-loogle-read-test-suggestions ()
  (nael-loogle-read-test-with nil
    (let* ((result (list :query "Nat.sucx" :hits [] :count 0 :header nil
                         :error "unknown identifier 'Nat.sucx'"
                         :suggestions '("\"Nat.sucx\"") :failure nil))
           (session (nael-loogle-read-test-session result))
           (table (nael-loogle--table session)))
      (should (equal (all-completions "Nat.sucx" table) '("\"Nat.sucx\"")))
      (should (equal (nael-loogle--group session "\"Nat.sucx\"" nil)
                     "Did you mean"))
      (should (equal (nael-loogle--interpret session "\"Nat.sucx\"")
                     '("\"Nat.sucx\"" nil))))))

(ert-deftest nael-loogle-read-test-suggestion-equal-to-hit ()
  (nael-loogle-read-test-with nil
    (let* ((result (append (nael-loogle-read-test-result "q" '("A" "B"))
                           nil))
           (session nil))
      (setq result (plist-put (copy-sequence result) :suggestions '("A" "C")))
      (setq session (nael-loogle-read-test-session result))
      (should (equal (all-completions "q" (nael-loogle--table session))
                     '("A" "B" "C")))
      (should (equal (nael-loogle--group session "A" nil)
                     "Found 2 declarations mentioning q")))))

(ert-deftest nael-loogle-read-test-cached-input ()
  ;; The table answers from the cache for the input, and adopts it.
  (nael-loogle-read-test-with nil
    (let* ((session (nael-loogle-read-test-session
                     (nael-loogle-read-test-result "old" '("Old"))))
           (new (nael-loogle-read-test-result "new" '("New"))))
      (nael-loogle--cache-put (nael-loogle-key "new") new)
      (should (equal (all-completions "new" (nael-loogle--table session))
                     '("New")))
      (should (eq (nael-loogle--session-result session) new)))))

;;;; Interpretation

(ert-deftest nael-loogle-read-test-interpret ()
  (let ((session (nael-loogle-read-test-session
                  (nael-loogle-read-test-result "Nat.succ" '("Nat.succ" "Nat.succ_le")))))
    ;; A hit: its query, with the hit selected.
    (should (equal (nael-loogle--interpret session "Nat.succ_le")
                   '("Nat.succ" "Nat.succ_le")))
    (should (equal (nael-loogle--interpret session "Nat.succ")
                   '("Nat.succ" "Nat.succ")))
    ;; Anything else: a query.
    (should (equal (nael-loogle--interpret session "Nat.succ, _ ≤ _")
                   '("Nat.succ, _ ≤ _" nil))))
  (should (equal (nael-loogle--interpret (nael-loogle-read-test-session nil) "x")
                 '("x" nil))))

;;;; Defaults and readers

(ert-deftest nael-loogle-read-test-defaults ()
  (with-temp-buffer
    (insert "foo bar")
    (goto-char 2)
    (should (equal (nael-loogle--defaults) '("foo")))
    (transient-mark-mode 1)
    (set-mark 1)
    (goto-char 8)
    (should (equal (nael-loogle--defaults) '("foo bar" "bar")))))

(ert-deftest nael-loogle-read-test-identifier-in-nael-mode ()
  (with-temp-buffer
    (setq major-mode 'nael-mode)
    (cl-letf (((symbol-function 'derived-mode-p)
               (lambda (&rest modes) (memq 'nael-mode modes))))
      (insert "exact Nat.succ_le_of_lt' h₁.")
      (search-backward "le")
      (should (equal (nael-loogle--identifier-at-point)
                     "Nat.succ_le_of_lt'"))
      (goto-char (point-max))
      (should (equal (nael-loogle--identifier-at-point) "h₁")))))

(defmacro nael-loogle-read-test-with-features (extra &rest body)
  "Run BODY with the features EXTRA provided.
A `let' of `features' does not rebind it in this file: set it."
  (declare (indent 1))
  `(let ((saved features))
     (unwind-protect
         (progn (setq features (append ,extra features))
                ,@body)
       (setq features saved))))

(ert-deftest nael-loogle-read-test-dispatcher-falls-back ()
  ;; Consult is present but `nael-loogle-consult' cannot be loaded.
  (nael-loogle-read-test-with-features '(consult)
   ;; Other tests may have loaded it: forget it for this one.
   (setq features (remq 'nael-loogle-consult features))
   (let ((load-path (list (make-temp-file "nael-empty" t)))
        (nael-loogle-use-consult t))
    (cl-letf (((symbol-function 'nael-loogle-completing-read)
               (lambda (&rest _) '("plain" nil)))
              ((symbol-function 'nael-loogle-consult-read) nil))
      (should (equal (nael-loogle-read-default "Loogle: ") '("plain" nil)))
      (let ((nael-loogle-use-consult nil))
        (should (equal (nael-loogle-read-default "Loogle: ")
                       '("plain" nil))))))))

(ert-deftest nael-loogle-read-test-dispatcher-uses-consult ()
  (nael-loogle-read-test-with-features '(consult nael-loogle-consult)
   (let ((nael-loogle-use-consult t))
    (cl-letf (((symbol-function 'nael-loogle-completing-read)
               (lambda (&rest _) '("plain" nil)))
              ((symbol-function 'nael-loogle-consult-read)
               (lambda (&rest _) '("consult" nil))))
      (should (equal (nael-loogle-read-default "Loogle: ") '("consult" nil)))
      (let ((nael-loogle-use-consult nil))
        (should (equal (nael-loogle-read-default "Loogle: ")
                       '("plain" nil))))))))

(ert-deftest nael-loogle-read-test-not-live ()
  (nael-loogle-read-test-with nil
    (let ((nael-loogle-live nil))
      (should (equal (nael-loogle-read-test-run
                      (lambda () (nael-loogle-completing-read "Loogle: "))
                      "Nat.succ RET")
                     '("Nat.succ" nil)))
      (should (equal nael-loogle-history '("Nat.succ")))
      (should-not nael-loogle-read-test-log))))

;;;; Driving the minibuffer

(defvar nael-loogle-read-test-probes nil
  "What `nael-loogle-read-test-probe' saw, most recent first.")

(defun nael-loogle-read-test-pause ()
  "Let timers run, as if the user paused typing."
  (interactive)
  (nael-loogle-read-test-wait 0.15))

(defun nael-loogle-read-test-probe ()
  "Record the candidates that the UI shows, or that the table gives."
  (interactive)
  (push (cond ((and (boundp 'vertico--input) vertico--input
                    (boundp 'vertico--candidates))
               (cons 'vertico (mapcar #'substring-no-properties
                                      vertico--candidates)))
              (t (cons 'table
                       (all-completions (minibuffer-contents-no-properties)
                                        minibuffer-completion-table))))
        nael-loogle-read-test-probes))

(defvar-keymap nael-loogle-read-test-map
  "<f5>" #'nael-loogle-read-test-pause
  "<f6>" #'nael-loogle-read-test-probe)

(defun nael-loogle-read-test-keys ()
  "Add the test keys to the minibuffer's keymap."
  (use-local-map (make-composed-keymap nael-loogle-read-test-map
                                       (current-local-map))))

(defun nael-loogle-read-test-run (function keys)
  "Call FUNCTION while executing KEYS, a `kbd' string; return its value.
A quit while executing KEYS returns nil."
  ;; `execute-kbd-macro' cannot return a value: run FUNCTION from a key.
  (let ((value nil)
        (map (make-sparse-keymap)))
    (define-key map (kbd "<f12>")
                (lambda () (interactive) (setq value (funcall function))))
    (let ((overriding-terminal-local-map nil)
          (global (current-global-map)))
      (unwind-protect
          (progn
            (use-global-map (make-composed-keymap map global))
            (minibuffer-with-setup-hook
                (:append #'nael-loogle-read-test-keys)
              (condition-case nil
                  (execute-kbd-macro (vconcat (kbd "<f12>") (kbd keys)))
                (quit nil))))
        (use-global-map global)))
    value))

(defconst nael-loogle-read-test-answers-succ
  (list (cons "Nat.succ" (nael-loogle-read-test-result "Nat.succ" '("Nat.succ" "Nat.succ_ne_zero")))
        (cons "Nat.succ_le" (nael-loogle-read-test-result "Nat.succ_le" '("Nat.succ_le_iff" "Nat.succ_le_of_lt"))))
  "Answers of the fake backend for the end-to-end tests.")

(ert-deftest nael-loogle-read-test-default-ui ()
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (let ((nael-loogle-read-test-probes nil))
      ;; Typing "Nat.succ" sends one query (debounce), not one per key.
      (should (equal (nael-loogle-read-test-run
                      (lambda () (nael-loogle-completing-read "Loogle: "))
                      "Nat.succ <f5> <f6> _le <f5> <f6> RET")
                     '("Nat.succ_le" nil)))
      (should (equal nael-loogle-read-test-log '("Nat.succ_le" "Nat.succ")))
      (should (equal (reverse nael-loogle-read-test-probes)
                     '((table "Nat.succ" "Nat.succ_ne_zero")
                       (table "Nat.succ_le_iff" "Nat.succ_le_of_lt"))))
      (should (equal (car nael-loogle-history) "Nat.succ_le")))))

(ert-deftest nael-loogle-read-test-sync-wait ()
  ;; Without pauses and with nothing to refresh, the table waits for
  ;; the answer when asked for the candidates.
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (let ((nael-loogle-read-test-probes nil)
          (nael-loogle-debounce 10))
      (nael-loogle-read-test-run
       (lambda () (nael-loogle-completing-read "Loogle: "))
       "Nat.succ <f6> RET")
      (should (equal nael-loogle-read-test-probes
                     '((table "Nat.succ" "Nat.succ_ne_zero")))))))

(ert-deftest nael-loogle-read-test-gating-and-cancellation ()
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (let ((nael-loogle-read-test-delay 0.5)
          (nael-loogle-sync-wait 0))
      ;; "Nat.succ (" is incomplete: never sent.  "Nat.succ" is sent and
      ;; still in flight when "Nat.succ_le" replaces it.
      (nael-loogle-read-test-run
       (lambda () (nael-loogle-completing-read "Loogle: "))
       "Na <f5> t.succ <f5> C-q SPC ( <f5> DEL DEL _le <f5> C-g")
      (should (equal nael-loogle-read-test-log '("Nat.succ_le" "Nat.succ")))
      ;; The search of "Nat.succ" was cancelled by the next one, that of
      ;; "Nat.succ_le" on exit.
      (should (equal nael-loogle-read-test-cancelled
                     '("Nat.succ_le" "Nat.succ")))
      (should (= (hash-table-count nael-loogle--pending) 0)))))

(ert-deftest nael-loogle-read-test-select-hit ()
  ;; Selecting a hit's name returns the query and the hit.
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (should (equal (nael-loogle-read-test-run
                    (lambda () (nael-loogle-completing-read "Loogle: "))
                    "Nat.succ <f5> _ne_zero RET")
                   '("Nat.succ" "Nat.succ_ne_zero")))))

(ert-deftest nael-loogle-read-test-cleanup ()
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (let ((timers (copy-sequence timer-list))
          (nael-loogle-sync-wait 0)
          (nael-loogle-debounce 5))
      (should-not (nael-loogle-read-test-run
                   (lambda () (nael-loogle-completing-read "Loogle: "))
                   "Nat.succ C-g"))
      ;; Timers of others, such as Emacs's undo boundaries, may come.
      (should-not (cl-remove-if-not
                   (lambda (timer)
                     (string-match-p "nael-loogle"
                                     (format "%S" (timer--function timer))))
                   (cl-set-difference timer-list timers)))
      (should-not nael-loogle-read-test-log))))

;; Icomplete and Fido turn themselves off while a keyboard macro runs
;; (`icomplete-simple-completing-p'), so they cannot be driven like
;; the other UIs: test the pieces.

(ert-deftest nael-loogle-read-test-fido-style ()
  ;; Fido puts `flex' first in every entry of the defaults, and the
  ;; configuration that Orderless recommends clears them.
  (require 'icomplete)
  (with-temp-buffer
    (let ((completion-category-defaults
           (list '(nael-loogle (styles flex nael-loogle-literal))
                 '(buffer (styles basic)))))
      (nael-loogle--restore-style)
      (should (equal completion-category-defaults
                     '((nael-loogle (styles nael-loogle-literal))
                       (buffer (styles basic)))))))
  (with-temp-buffer
    (let ((completion-category-defaults nil))
      (nael-loogle--restore-style)
      (should (equal completion-category-defaults
                     '((nael-loogle (styles nael-loogle-literal))))))))

(ert-deftest nael-loogle-read-test-refresh-icomplete ()
  (require 'icomplete)
  (let ((exhibited 0)
        (icomplete-mode t))
    (with-temp-buffer
      (setq-local completion-all-sorted-completions '("stale" . 0))
      (cl-letf (((symbol-function 'icomplete-simple-completing-p)
                 (lambda () t))
                ((symbol-function 'icomplete-exhibit)
                 (lambda () (cl-incf exhibited))))
        (should (nael-loogle-refresh-icomplete t))
        (should (= exhibited 0))
        (should (nael-loogle-refresh-icomplete nil))
        (should (= exhibited 1))
        (should-not completion-all-sorted-completions))
      (cl-letf (((symbol-function 'icomplete-simple-completing-p)
                 (lambda () nil)))
        (should-not (nael-loogle-refresh-icomplete t))))))

(ert-deftest nael-loogle-read-test-fido-minibuffer ()
  ;; With Fido on, the reader still works under a keyboard macro (Fido
  ;; is then inactive) and does not leave its style changed.
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (let ((nael-loogle-read-test-probes nil)
          (nael-loogle-sync-wait 0))
      (unwind-protect
          (progn
            (fido-vertical-mode 1)
            (should (equal (nael-loogle-read-test-run
                            (lambda () (nael-loogle-completing-read "Loogle: "))
                            "Nat.succ <f5> <f6> RET")
                           '("Nat.succ" "Nat.succ")))
            (should (equal nael-loogle-read-test-probes
                           '((table "Nat.succ" "Nat.succ_ne_zero")))))
        (fido-vertical-mode -1)))))

(ert-deftest nael-loogle-read-test-vertico ()
  (skip-unless (require 'vertico nil t))
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (let ((nael-loogle-read-test-probes nil)
          (nael-loogle-sync-wait 0)
          (completion-styles (if (require 'orderless nil t)
                                 '(orderless basic)
                               '(basic)))
          (completion-category-defaults nil))
      (unwind-protect
          (progn
            (vertico-mode 1)
            ;; The answers arrive asynchronously, after Vertico has shown
            ;; the candidates of the previous input: the refresh updates
            ;; them.
            (should (equal (nael-loogle-read-test-run
                            (lambda () (nael-loogle-completing-read "Loogle: "))
                            "Nat.succ <f6> <f5> <f6> _le <f5> <f6> C-n RET")
                           '("Nat.succ_le" "Nat.succ_le_of_lt")))
            (should (equal (reverse nael-loogle-read-test-probes)
                           '((vertico)
                             (vertico "Nat.succ" "Nat.succ_ne_zero")
                             (vertico "Nat.succ_le_iff" "Nat.succ_le_of_lt")))))
        (vertico-mode -1)))))

;;;; The command

(ert-deftest nael-loogle-read-test-command ()
  (nael-loogle-read-test-with nael-loogle-read-test-answers-succ
    (let ((shown nil))
      (cl-letf (((symbol-function 'nael-loogle--show)
                 (lambda (query result selected &rest _)
                   (setq shown (list query (nael-loogle-result-query result)
                                     selected)))))
        (nael-loogle "Nat.succ" "Nat.succ_ne_zero")
        (nael-loogle-read-test-wait 0.1)
        (should (equal shown '("Nat.succ" "Nat.succ" "Nat.succ_ne_zero")))))))

(provide 'nael-loogle-read-test)
;;; nael-loogle-read-test.el ends here
