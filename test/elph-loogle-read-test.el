;;; elph-loogle-read-test.el --- Tests of the Loogle query reader  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The completion table and style of `elph-loogle-completing-read', its
;; group titles and affixes, the interpretation of what
;; `completing-read' returns, the search while typing (debounce,
;; cancellation, cleanup), the choice of the reader, and the whole
;; reader driven by keyboard macros under the default completion UI,
;; Fido, and Vertico with Orderless when they are installed.  The
;; backend is fake and answers from timers; no network.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-loogle)

;; Vertico and Orderless, if installed for the user.
(dolist (package '("vertico" "orderless"))
  (dolist (dir (file-expand-wildcards
                (expand-file-name (concat package "-[0-9]*")
                                  "~/.emacs.d/elpa")))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir))))

;;;; Fake backend

(defun elph-loogle-read-test-hit (name &optional type module)
  "Return a hit named NAME."
  (list :name name :type (or type "(n : ℕ) : ℕ")
        :module (or module "Init.Prelude") :doc nil))

(defun elph-loogle-read-test-result (query names &optional count)
  "Return a successful result of QUERY with hits NAMES."
  (list :query query
        :hits (vconcat (mapcar #'elph-loogle-read-test-hit names))
        :count (or count (length names))
        :header (format "Found %d declarations mentioning %s.\nOf these, only the first %d are shown."
                        (or count (length names)) query (length names))
        :error nil :suggestions nil :failure nil))

(defvar elph-loogle-read-test-answers nil
  "Alist of (QUERY . RESULT) that the fake backend answers.")

(defvar elph-loogle-read-test-log nil
  "Queries sent to the fake backend, most recent first.")

(defvar elph-loogle-read-test-cancelled nil
  "Queries whose requests were cancelled, most recent first.")

(defvar elph-loogle-read-test-delay 0.02
  "Seconds before the fake backend answers.")

(defun elph-loogle-read-test-search (query callback)
  "Answer QUERY from `elph-loogle-read-test-answers' after a delay."
  (push query elph-loogle-read-test-log)
  (let ((timer (run-with-timer
                elph-loogle-read-test-delay nil
                (lambda ()
                  (funcall callback
                           (or (cdr (assoc query elph-loogle-read-test-answers))
                               (elph-loogle-read-test-result query nil)))))))
    (lambda ()
      (push query elph-loogle-read-test-cancelled)
      (cancel-timer timer))))

(elph-loogle-define-backend 'elph-loogle-read-test
  :search #'elph-loogle-read-test-search
  :debounce 0)

(defmacro elph-loogle-read-test-with (answers &rest body)
  "Run BODY with the fake backend answering ANSWERS and an empty cache."
  (declare (indent 1))
  `(let ((elph-loogle-backend 'elph-loogle-read-test)
         (elph-loogle-debounce nil)
         (elph-loogle-live t)
         (elph-loogle-use-consult nil)
         (elph-loogle-min-input 3)
         (elph-loogle-sync-wait 0.8)
         (elph-loogle--cache nil)
         (elph-loogle--pending (make-hash-table :test #'equal))
         (elph-loogle-read-test-answers ,answers)
         (elph-loogle-read-test-log nil)
         (elph-loogle-read-test-cancelled nil)
         (elph-loogle-history nil)
         (completion-styles '(basic))
         (completion-category-overrides nil))
     ,@body))

(defun elph-loogle-read-test-wait (&optional seconds)
  "Run timers for SECONDS (default 0.2)."
  (let ((end (+ (float-time) (or seconds 0.2))))
    (while (< (float-time) end)
      (accept-process-output nil 0.01))))

(defun elph-loogle-read-test-session (result)
  "Return a session whose last result is RESULT."
  (elph-loogle--make-session :origin (current-buffer)
                             :backend elph-loogle-backend
                             :result result))

(defconst elph-loogle-read-test-pow
  (elph-loogle-read-test-result "_ * (_ ^ _)" '("mul_pow" "pow_mul" "mul_pow_sub_one") 1239)
  "A result whose hits do not contain the query.")

;;;; The table and the style

(defun elph-loogle-read-test-proper (list)
  "Return LIST without the base size in its last cdr."
  (cl-loop for tail on list collect (car tail)))

(ert-deftest elph-loogle-read-test-style-passes-hits-through ()
  (elph-loogle-read-test-with nil
    (let* ((session (elph-loogle-read-test-session elph-loogle-read-test-pow))
           (table (elph-loogle--table session))
           (input "_ * (_ ^ _)"))
      ;; Without the style, a style that filters, such as `flex', finds
      ;; nothing.
      (let ((completion-category-defaults nil)
            (completion-styles '(flex)))
        (should-not (completion-all-completions input table nil
                                                (length input))))
      (let ((completion-styles '(flex))
            (all (completion-all-completions input table nil (length input))))
        (should (equal (elph-loogle-read-test-proper all)
                       '("mul_pow" "pow_mul" "mul_pow_sub_one")))
        (should (equal (cdr (last all)) 0)))
      ;; TAB leaves the query alone.
      (should (equal (completion-try-completion input table nil (length input))
                     (cons input (length input))))
      (should (test-completion "pow_mul" table))
      (should-not (test-completion "nope" table)))))

(ert-deftest elph-loogle-read-test-style-with-orderless ()
  (skip-unless (require 'orderless nil t))
  (elph-loogle-read-test-with nil
    (let* ((completion-styles '(orderless basic))
           (session (elph-loogle-read-test-session elph-loogle-read-test-pow))
           (table (elph-loogle--table session))
           (input "_ * (_ ^ _)"))
      (should (equal (elph-loogle-read-test-proper
                      (completion-all-completions input table nil
                                                  (length input)))
                     '("mul_pow" "pow_mul" "mul_pow_sub_one"))))))

(ert-deftest elph-loogle-read-test-metadata ()
  (elph-loogle-read-test-with nil
    (let* ((session (elph-loogle-read-test-session elph-loogle-read-test-pow))
           (table (elph-loogle--table session))
           (metadata (completion-metadata "_ * (_ ^ _)" table nil)))
      (should (eq (completion-metadata-get metadata 'category) 'elph-loogle))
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
                    'elph-loogle-module))))))

(ert-deftest elph-loogle-read-test-stale-title ()
  (elph-loogle-read-test-with nil
    (let* ((session (elph-loogle-read-test-session
                     (elph-loogle-read-test-result "Nat.succ" '("Nat.succ"))))
           (table (elph-loogle--table session)))
      (setf (elph-loogle--session-searching session) "Nat.succ_le")
      (should (equal (all-completions "Nat.succ_le" table) '("Nat.succ")))
      (should (string-suffix-p "(updating: Nat.succ_le)"
                               (elph-loogle--group session "Nat.succ" nil))))))

(ert-deftest elph-loogle-read-test-suggestions ()
  (elph-loogle-read-test-with nil
    (let* ((result (list :query "Nat.sucx" :hits [] :count 0 :header nil
                         :error "unknown identifier 'Nat.sucx'"
                         :suggestions '("\"Nat.sucx\"") :failure nil))
           (session (elph-loogle-read-test-session result))
           (table (elph-loogle--table session)))
      (should (equal (all-completions "Nat.sucx" table) '("\"Nat.sucx\"")))
      (should (equal (elph-loogle--group session "\"Nat.sucx\"" nil)
                     "Did you mean"))
      (should (equal (elph-loogle--interpret session "\"Nat.sucx\"")
                     '("\"Nat.sucx\"" nil))))))

(ert-deftest elph-loogle-read-test-suggestion-equal-to-hit ()
  (elph-loogle-read-test-with nil
    (let* ((result (append (elph-loogle-read-test-result "q" '("A" "B"))
                           nil))
           (session nil))
      (setq result (plist-put (copy-sequence result) :suggestions '("A" "C")))
      (setq session (elph-loogle-read-test-session result))
      (should (equal (all-completions "q" (elph-loogle--table session))
                     '("A" "B" "C")))
      (should (equal (elph-loogle--group session "A" nil)
                     "Found 2 declarations mentioning q")))))

(ert-deftest elph-loogle-read-test-cached-input ()
  ;; The table answers from the cache for the input, and adopts it.
  (elph-loogle-read-test-with nil
    (let* ((session (elph-loogle-read-test-session
                     (elph-loogle-read-test-result "old" '("Old"))))
           (new (elph-loogle-read-test-result "new" '("New"))))
      (elph-loogle--cache-put (elph-loogle-key "new") new)
      (should (equal (all-completions "new" (elph-loogle--table session))
                     '("New")))
      (should (eq (elph-loogle--session-result session) new)))))

;;;; Interpretation

(ert-deftest elph-loogle-read-test-interpret ()
  (let ((session (elph-loogle-read-test-session
                  (elph-loogle-read-test-result "Nat.succ" '("Nat.succ" "Nat.succ_le")))))
    ;; A hit: its query, with the hit selected.
    (should (equal (elph-loogle--interpret session "Nat.succ_le")
                   '("Nat.succ" "Nat.succ_le")))
    (should (equal (elph-loogle--interpret session "Nat.succ")
                   '("Nat.succ" "Nat.succ")))
    ;; Anything else: a query.
    (should (equal (elph-loogle--interpret session "Nat.succ, _ ≤ _")
                   '("Nat.succ, _ ≤ _" nil))))
  (should (equal (elph-loogle--interpret (elph-loogle-read-test-session nil) "x")
                 '("x" nil))))

;;;; Defaults and readers

(ert-deftest elph-loogle-read-test-defaults ()
  (with-temp-buffer
    (insert "foo bar")
    (goto-char 2)
    (should (equal (elph-loogle--defaults) '("foo")))
    (transient-mark-mode 1)
    (set-mark 1)
    (goto-char 8)
    (should (equal (elph-loogle--defaults) '("foo bar" "bar")))))

(ert-deftest elph-loogle-read-test-identifier-in-elph-mode ()
  (with-temp-buffer
    (setq major-mode 'elph-mode)
    (cl-letf (((symbol-function 'derived-mode-p)
               (lambda (&rest modes) (memq 'elph-mode modes))))
      (insert "exact Nat.succ_le_of_lt' h₁.")
      (search-backward "le")
      (should (equal (elph-loogle--identifier-at-point)
                     "Nat.succ_le_of_lt'"))
      (goto-char (point-max))
      (should (equal (elph-loogle--identifier-at-point) "h₁")))))

(defmacro elph-loogle-read-test-with-features (extra &rest body)
  "Run BODY with the features EXTRA provided.
A `let' of `features' does not rebind it in this file: set it."
  (declare (indent 1))
  `(let ((saved features))
     (unwind-protect
         (progn (setq features (append ,extra features))
                ,@body)
       (setq features saved))))

(ert-deftest elph-loogle-read-test-dispatcher-falls-back ()
  ;; Consult is present but `elph-loogle-consult' cannot be loaded.
  (elph-loogle-read-test-with-features '(consult)
   ;; Other tests may have loaded it: forget it for this one.
   (setq features (remq 'elph-loogle-consult features))
   (let ((load-path (list (make-temp-file "elph-empty" t)))
        (elph-loogle-use-consult t))
    (cl-letf (((symbol-function 'elph-loogle-completing-read)
               (lambda (&rest _) '("plain" nil)))
              ((symbol-function 'elph-loogle-consult-read) nil))
      (should (equal (elph-loogle-read-default "Loogle: ") '("plain" nil)))
      (let ((elph-loogle-use-consult nil))
        (should (equal (elph-loogle-read-default "Loogle: ")
                       '("plain" nil))))))))

(ert-deftest elph-loogle-read-test-dispatcher-uses-consult ()
  (elph-loogle-read-test-with-features '(consult elph-loogle-consult)
   (let ((elph-loogle-use-consult t))
    (cl-letf (((symbol-function 'elph-loogle-completing-read)
               (lambda (&rest _) '("plain" nil)))
              ((symbol-function 'elph-loogle-consult-read)
               (lambda (&rest _) '("consult" nil))))
      (should (equal (elph-loogle-read-default "Loogle: ") '("consult" nil)))
      (let ((elph-loogle-use-consult nil))
        (should (equal (elph-loogle-read-default "Loogle: ")
                       '("plain" nil))))))))

(ert-deftest elph-loogle-read-test-not-live ()
  (elph-loogle-read-test-with nil
    (let ((elph-loogle-live nil))
      (should (equal (elph-loogle-read-test-run
                      (lambda () (elph-loogle-completing-read "Loogle: "))
                      "Nat.succ RET")
                     '("Nat.succ" nil)))
      (should (equal elph-loogle-history '("Nat.succ")))
      (should-not elph-loogle-read-test-log))))

;;;; Driving the minibuffer

(defvar elph-loogle-read-test-probes nil
  "What `elph-loogle-read-test-probe' saw, most recent first.")

(defun elph-loogle-read-test-pause ()
  "Let timers run, as if the user paused typing."
  (interactive)
  (elph-loogle-read-test-wait 0.15))

(defun elph-loogle-read-test-probe ()
  "Record the candidates that the UI shows, or that the table gives."
  (interactive)
  (push (cond ((and (boundp 'vertico--input) vertico--input
                    (boundp 'vertico--candidates))
               (cons 'vertico (mapcar #'substring-no-properties
                                      vertico--candidates)))
              (t (cons 'table
                       (all-completions (minibuffer-contents-no-properties)
                                        minibuffer-completion-table))))
        elph-loogle-read-test-probes))

(defvar-keymap elph-loogle-read-test-map
  "<f5>" #'elph-loogle-read-test-pause
  "<f6>" #'elph-loogle-read-test-probe)

(defun elph-loogle-read-test-keys ()
  "Add the test keys to the minibuffer's keymap."
  (use-local-map (make-composed-keymap elph-loogle-read-test-map
                                       (current-local-map))))

(defun elph-loogle-read-test-run (function keys)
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
                (:append #'elph-loogle-read-test-keys)
              (condition-case nil
                  (execute-kbd-macro (vconcat (kbd "<f12>") (kbd keys)))
                (quit nil))))
        (use-global-map global)))
    value))

(defconst elph-loogle-read-test-answers-succ
  (list (cons "Nat.succ" (elph-loogle-read-test-result "Nat.succ" '("Nat.succ" "Nat.succ_ne_zero")))
        (cons "Nat.succ_le" (elph-loogle-read-test-result "Nat.succ_le" '("Nat.succ_le_iff" "Nat.succ_le_of_lt"))))
  "Answers of the fake backend for the end-to-end tests.")

(ert-deftest elph-loogle-read-test-default-ui ()
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (let ((elph-loogle-read-test-probes nil))
      ;; Typing "Nat.succ" sends one query (debounce), not one per key.
      (should (equal (elph-loogle-read-test-run
                      (lambda () (elph-loogle-completing-read "Loogle: "))
                      "Nat.succ <f5> <f6> _le <f5> <f6> RET")
                     '("Nat.succ_le" nil)))
      (should (equal elph-loogle-read-test-log '("Nat.succ_le" "Nat.succ")))
      (should (equal (reverse elph-loogle-read-test-probes)
                     '((table "Nat.succ" "Nat.succ_ne_zero")
                       (table "Nat.succ_le_iff" "Nat.succ_le_of_lt"))))
      (should (equal (car elph-loogle-history) "Nat.succ_le")))))

(ert-deftest elph-loogle-read-test-sync-wait ()
  ;; Without pauses and with nothing to refresh, the table waits for
  ;; the answer when asked for the candidates.
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (let ((elph-loogle-read-test-probes nil)
          (elph-loogle-debounce 10))
      (elph-loogle-read-test-run
       (lambda () (elph-loogle-completing-read "Loogle: "))
       "Nat.succ <f6> RET")
      (should (equal elph-loogle-read-test-probes
                     '((table "Nat.succ" "Nat.succ_ne_zero")))))))

(ert-deftest elph-loogle-read-test-gating-and-cancellation ()
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (let ((elph-loogle-read-test-delay 0.5)
          (elph-loogle-sync-wait 0))
      ;; "Nat.succ (" is incomplete: never sent.  "Nat.succ" is sent and
      ;; still in flight when "Nat.succ_le" replaces it.
      (elph-loogle-read-test-run
       (lambda () (elph-loogle-completing-read "Loogle: "))
       "Na <f5> t.succ <f5> C-q SPC ( <f5> DEL DEL _le <f5> C-g")
      (should (equal elph-loogle-read-test-log '("Nat.succ_le" "Nat.succ")))
      ;; The search of "Nat.succ" was cancelled by the next one, that of
      ;; "Nat.succ_le" on exit.
      (should (equal elph-loogle-read-test-cancelled
                     '("Nat.succ_le" "Nat.succ")))
      (should (= (hash-table-count elph-loogle--pending) 0)))))

(ert-deftest elph-loogle-read-test-select-hit ()
  ;; Selecting a hit's name returns the query and the hit.
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (should (equal (elph-loogle-read-test-run
                    (lambda () (elph-loogle-completing-read "Loogle: "))
                    "Nat.succ <f5> _ne_zero RET")
                   '("Nat.succ" "Nat.succ_ne_zero")))))

(ert-deftest elph-loogle-read-test-cleanup ()
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (let ((timers (copy-sequence timer-list))
          (elph-loogle-sync-wait 0)
          (elph-loogle-debounce 5))
      (should-not (elph-loogle-read-test-run
                   (lambda () (elph-loogle-completing-read "Loogle: "))
                   "Nat.succ C-g"))
      ;; Timers of others, such as Emacs's undo boundaries, may come.
      (should-not (cl-remove-if-not
                   (lambda (timer)
                     (string-match-p "elph-loogle"
                                     (format "%S" (timer--function timer))))
                   (cl-set-difference timer-list timers)))
      (should-not elph-loogle-read-test-log))))

;; Icomplete and Fido turn themselves off while a keyboard macro runs
;; (`icomplete-simple-completing-p'), so they cannot be driven like
;; the other UIs: test the pieces.

(ert-deftest elph-loogle-read-test-fido-style ()
  ;; Fido puts `flex' first in every entry of the defaults, and the
  ;; configuration that Orderless recommends clears them.
  (require 'icomplete)
  (with-temp-buffer
    (let ((completion-category-defaults
           (list '(elph-loogle (styles flex elph-loogle-literal))
                 '(buffer (styles basic)))))
      (elph-loogle--restore-style)
      (should (equal completion-category-defaults
                     '((elph-loogle (styles elph-loogle-literal))
                       (buffer (styles basic)))))))
  (with-temp-buffer
    (let ((completion-category-defaults nil))
      (elph-loogle--restore-style)
      (should (equal completion-category-defaults
                     '((elph-loogle (styles elph-loogle-literal))))))))

(ert-deftest elph-loogle-read-test-refresh-icomplete ()
  (require 'icomplete)
  (let ((exhibited 0)
        (icomplete-mode t))
    (with-temp-buffer
      (setq-local completion-all-sorted-completions '("stale" . 0))
      (cl-letf (((symbol-function 'icomplete-simple-completing-p)
                 (lambda () t))
                ((symbol-function 'icomplete-exhibit)
                 (lambda () (cl-incf exhibited))))
        (should (elph-loogle-refresh-icomplete t))
        (should (= exhibited 0))
        (should (elph-loogle-refresh-icomplete nil))
        (should (= exhibited 1))
        (should-not completion-all-sorted-completions))
      (cl-letf (((symbol-function 'icomplete-simple-completing-p)
                 (lambda () nil)))
        (should-not (elph-loogle-refresh-icomplete t))))))

(ert-deftest elph-loogle-read-test-fido-minibuffer ()
  ;; With Fido on, the reader still works under a keyboard macro (Fido
  ;; is then inactive) and does not leave its style changed.
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (let ((elph-loogle-read-test-probes nil)
          (elph-loogle-sync-wait 0))
      (unwind-protect
          (progn
            (fido-vertical-mode 1)
            (should (equal (elph-loogle-read-test-run
                            (lambda () (elph-loogle-completing-read "Loogle: "))
                            "Nat.succ <f5> <f6> RET")
                           '("Nat.succ" "Nat.succ")))
            (should (equal elph-loogle-read-test-probes
                           '((table "Nat.succ" "Nat.succ_ne_zero")))))
        (fido-vertical-mode -1)))))

(ert-deftest elph-loogle-read-test-vertico ()
  (skip-unless (require 'vertico nil t))
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (let ((elph-loogle-read-test-probes nil)
          (elph-loogle-sync-wait 0)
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
            (should (equal (elph-loogle-read-test-run
                            (lambda () (elph-loogle-completing-read "Loogle: "))
                            "Nat.succ <f6> <f5> <f6> _le <f5> <f6> C-n RET")
                           '("Nat.succ_le" "Nat.succ_le_of_lt")))
            (should (equal (reverse elph-loogle-read-test-probes)
                           '((vertico)
                             (vertico "Nat.succ" "Nat.succ_ne_zero")
                             (vertico "Nat.succ_le_iff" "Nat.succ_le_of_lt")))))
        (vertico-mode -1)))))

;;;; The command

(ert-deftest elph-loogle-read-test-command ()
  (elph-loogle-read-test-with elph-loogle-read-test-answers-succ
    (let ((shown nil))
      (cl-letf (((symbol-function 'elph-loogle--show)
                 (lambda (query result selected &rest _)
                   (setq shown (list query (elph-loogle-result-query result)
                                     selected)))))
        (elph-loogle "Nat.succ" "Nat.succ_ne_zero")
        (elph-loogle-read-test-wait 0.1)
        (should (equal shown '("Nat.succ" "Nat.succ" "Nat.succ_ne_zero")))))))

(provide 'elph-loogle-read-test)
;;; elph-loogle-read-test.el ends here
