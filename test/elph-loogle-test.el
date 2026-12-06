;;; elph-loogle-test.el --- Tests of the Loogle search core  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Normalization of Loogle's answers, parsing of HTTP responses, the
;; cache and the sharing and cancellation of requests, against a fake
;; backend, and the check that a query is worth sending.  No network.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-loogle)

(defconst elph-loogle-test-success
  "{\"count\":1239,\"header\":\"Found 1239 declarations mentioning Nat.succ.\\nOf these, only the first 200 are shown.\\n\",\"heartbeats\":12,\"hits\":[{\"doc\":\"The successor of a natural number `n`.\",\"module\":\"Init.Prelude\",\"name\":\"Nat.succ\",\"type\":\" (n : ℕ) : ℕ\"},{\"doc\":null,\"module\":\"Mathlib.Data.Nat.Init\",\"name\":\"Nat.lt_succ_self\",\"type\":\" (n : ℕ) : n < n.succ\"}]}"
  "Loogle's answer to a successful query, abridged.")

(defconst elph-loogle-test-unknown
  "{\"error\":\"unknown identifier 'Nat.sucx'\",\"heartbeats\":0,\"suggestions\":[\"\\\"Nat.sucx\\\"\"]}"
  "Loogle's answer to a query with an unknown identifier.")

(defconst elph-loogle-test-parse-error
  "{\"error\":\"<input>:1:8: unexpected end of input\",\"heartbeats\":0}"
  "Loogle's answer to a query that does not parse.")

(defun elph-loogle-test-parse (json)
  "Parse JSON as the web backend does."
  (json-parse-string json :object-type 'plist :array-type 'array
                     :null-object nil :false-object nil))

;;;; Normalization

(ert-deftest elph-loogle-test-normalize-success ()
  (let* ((result (elph-loogle-normalize
                  "Nat.succ" (elph-loogle-test-parse elph-loogle-test-success)))
         (hits (elph-loogle-result-hits result)))
    (should (equal (elph-loogle-result-query result) "Nat.succ"))
    (should (vectorp hits))
    (should (= (length hits) 2))
    (should (= (elph-loogle-result-count result) 1239))
    (should (elph-loogle-result-truncated-p result))
    (should (equal (elph-loogle-result-header result)
                   "Found 1239 declarations mentioning Nat.succ.\nOf these, only the first 200 are shown."))
    (should-not (elph-loogle-result-error result))
    (should-not (elph-loogle-result-failure-p result))
    (should (equal (aref hits 0)
                   '(:name "Nat.succ" :type "(n : ℕ) : ℕ"
                     :module "Init.Prelude"
                     :doc "The successor of a natural number `n`.")))
    (should (equal (elph-loogle-hit-type (aref hits 1)) "(n : ℕ) : n < n.succ"))
    (should-not (elph-loogle-hit-doc (aref hits 1)))))

(ert-deftest elph-loogle-test-normalize-error ()
  (let ((result (elph-loogle-normalize
                 "Nat.sucx" (elph-loogle-test-parse elph-loogle-test-unknown))))
    (should (equal (elph-loogle-result-error result)
                   "unknown identifier 'Nat.sucx'"))
    (should (equal (elph-loogle-result-suggestions result) '("\"Nat.sucx\"")))
    (should (equal (elph-loogle-result-hits result) []))
    (should-not (elph-loogle-result-failure-p result)))
  (let ((result (elph-loogle-normalize
                 "_ * (_ ^" (elph-loogle-test-parse elph-loogle-test-parse-error))))
    (should (string-match-p "unexpected end of input"
                            (elph-loogle-result-error result)))
    (should-not (elph-loogle-result-suggestions result))))

(ert-deftest elph-loogle-test-normalize-tolerant ()
  ;; Missing fields, JSON null as :null, odd types.
  (let ((result (elph-loogle-normalize
                 "q" '(:hits [(:name "A" :doc :null) "junk"] :count :null))))
    (should (equal (elph-loogle-result-hits result)
                   [(:name "A" :type "" :module "" :doc nil)]))
    (should (= (elph-loogle-result-count result) 1))
    (should-not (elph-loogle-result-header result)))
  (should (elph-loogle-result-failure-p (elph-loogle-normalize "q" [1 2])))
  (should (elph-loogle-result-failure-p (elph-loogle-normalize "q" nil))))

;;;; HTTP responses

(defun elph-loogle-test-http (status body)
  "Return the result of parsing an HTTP response with STATUS and BODY."
  (with-temp-buffer
    (setq-local url-http-response-status status)
    (insert (format "HTTP/1.1 %d OK\r\nContent-Type: application/json\r\n\r\n"
                    status))
    (insert (encode-coding-string body 'utf-8))
    (elph-loogle--parse-http-response "Nat.succ")))

(ert-deftest elph-loogle-test-http-response ()
  (let ((result (elph-loogle-test-http 200 elph-loogle-test-success)))
    (should-not (elph-loogle-result-error result))
    ;; The body is decoded as UTF-8.
    (should (equal (elph-loogle-hit-type (aref (elph-loogle-result-hits result) 0))
                   "(n : ℕ) : ℕ")))
  (let ((result (elph-loogle-test-http 200 elph-loogle-test-unknown)))
    (should (elph-loogle-result-error result))
    (should-not (elph-loogle-result-failure-p result)))
  (let ((result (elph-loogle-test-http 502 "<html>Bad gateway</html>")))
    (should (elph-loogle-result-failure-p result))
    (should (string-match-p "502" (elph-loogle-result-error result))))
  (let ((result (elph-loogle-test-http 200 "{not json")))
    (should (elph-loogle-result-failure-p result))))

(ert-deftest elph-loogle-test-web-url ()
  (let ((elph-loogle-url "https://example.org/json"))
    (should (equal (elph-loogle--web-url "_ * (_ ^ _), \"zip\"")
                   "https://example.org/json?q=_%20%2A%20%28_%20%5E%20_%29%2C%20%22zip%22"))))

;;;; Search core

(defvar elph-loogle-test-requests nil
  "Requests sent to the fake backend: a list of (QUERY CALLBACK CANCELLED).")

(defun elph-loogle-test-search (query callback)
  "The fake backend: remember QUERY and CALLBACK, answer later."
  (let ((request (list query callback nil)))
    (push request elph-loogle-test-requests)
    (lambda () (setf (nth 2 request) t))))

(elph-loogle-define-backend 'elph-loogle-test
  :search #'elph-loogle-test-search
  :debounce 0.05)

(defmacro elph-loogle-test-with-fake (&rest body)
  "Run BODY with the fake backend, an empty cache and no request."
  (declare (indent 0) (debug t))
  `(let ((elph-loogle-backend 'elph-loogle-test)
         (elph-loogle--cache nil)
         (elph-loogle--pending (make-hash-table :test #'equal))
         (elph-loogle-test-requests nil))
     ,@body))

(defun elph-loogle-test-answer (request &optional failure)
  "Answer REQUEST of the fake backend, with a failure if FAILURE."
  (funcall (nth 1 request)
           (if failure (elph-loogle-failure (car request) "offline")
             (list :query (car request) :hits [] :count 0 :header nil
                   :error nil :suggestions nil :failure nil))))

(ert-deftest elph-loogle-test-cache ()
  (elph-loogle-test-with-fake
    (let (results)
      (elph-loogle-search "a" (lambda (r) (push r results)))
      (should (= (length elph-loogle-test-requests) 1))
      (should-not results)
      (elph-loogle-test-answer (car elph-loogle-test-requests))
      (should (= (length results) 1))
      ;; A cache hit answers at once, without a request.
      (elph-loogle-search "a" (lambda (r) (push r results)))
      (should (= (length results) 2))
      (should (= (length elph-loogle-test-requests) 1))
      (should (elph-loogle-cached "a"))
      ;; NO-CACHE sends the request again.
      (elph-loogle-search "a" (lambda (r) (push r results)) t)
      (should (= (length elph-loogle-test-requests) 2)))))

(ert-deftest elph-loogle-test-cache-errors ()
  (elph-loogle-test-with-fake
    ;; Loogle's errors are cached, transport failures are not.
    (elph-loogle-search "bad" #'ignore)
    (funcall (nth 1 (car elph-loogle-test-requests))
             (elph-loogle-normalize "bad" '(:error "unknown identifier")))
    (should (elph-loogle-cached "bad"))
    (elph-loogle-search "offline" #'ignore)
    (elph-loogle-test-answer (car elph-loogle-test-requests) t)
    (should-not (elph-loogle-cached "offline"))))

(ert-deftest elph-loogle-test-cache-eviction ()
  (elph-loogle-test-with-fake
    (let ((elph-loogle-cache-size 2))
      (dolist (query '("a" "b"))
        (elph-loogle-search query #'ignore)
        (elph-loogle-test-answer (car elph-loogle-test-requests)))
      ;; Using "a" makes "b" the least recently used.
      (should (elph-loogle-cached "a"))
      (elph-loogle-search "c" #'ignore)
      (elph-loogle-test-answer (car elph-loogle-test-requests))
      (should (= (length elph-loogle--cache) 2))
      (should (elph-loogle-cached "a"))
      (should (elph-loogle-cached "c"))
      (should-not (elph-loogle-cached "b")))))

(ert-deftest elph-loogle-test-sharing-and-cancellation ()
  (elph-loogle-test-with-fake
    (let* ((first nil) (second nil)
           (cancel-1 (elph-loogle-search "a" (lambda (r) (setq first r))))
           (_cancel-2 (elph-loogle-search "a" (lambda (r) (setq second r)))))
      ;; Identical searches share one request.
      (should (= (length elph-loogle-test-requests) 1))
      (funcall cancel-1)
      (should-not (nth 2 (car elph-loogle-test-requests)))
      (elph-loogle-test-answer (car elph-loogle-test-requests))
      (should-not first)
      (should second)))
  (elph-loogle-test-with-fake
    (let* ((called nil)
           (cancel (elph-loogle-search "a" (lambda (_) (setq called t)))))
      (funcall cancel)
      ;; The last search cancels the request; a late answer is ignored.
      (should (nth 2 (car elph-loogle-test-requests)))
      (elph-loogle-test-answer (car elph-loogle-test-requests))
      (should-not called)
      (should-not (elph-loogle-cached "a"))
      ;; A new search sends a new request.
      (elph-loogle-search "a" #'ignore)
      (should (= (length elph-loogle-test-requests) 2)))))

(ert-deftest elph-loogle-test-synchronous-backend ()
  (elph-loogle-test-with-fake
    (let ((elph-loogle-backends (copy-sequence elph-loogle-backends))
          (elph-loogle-backend 'elph-loogle-test-sync)
          result)
      ;; A backend that fails at once, as one that cannot start does.
      (elph-loogle-define-backend 'elph-loogle-test-sync
        :search (lambda (query callback)
                  (funcall callback (elph-loogle-failure query "No"))
                  nil))
      (elph-loogle-search "x" (lambda (r) (setq result r)))
      (should (elph-loogle-result-failure-p result))
      (should (= (hash-table-count elph-loogle--pending) 0)))))

(ert-deftest elph-loogle-test-debounce ()
  (let ((elph-loogle-debounce nil))
    (should (= (elph-loogle-debounce-time 'web) 0.4))
    (should (= (elph-loogle-debounce-time 'elph-loogle-test) 0.05)))
  (let ((elph-loogle-debounce 1))
    (should (= (elph-loogle-debounce-time 'web) 1))))

;;;; Queries

(ert-deftest elph-loogle-test-query-ready ()
  (let ((elph-loogle-min-input 3))
    (dolist (query '("Nat.succ" "_ * (_ ^ _)" "Real.sqrt ?a * Real.sqrt ?a"
                     "|- tsum _ = _ * tsum _" "\"differ\"" "\"(\""
                     "List.map, \"zip\"" "⊢ (_ : Prop)" "(?a -> ?b) -> List ?a"
                     "  abc  "))
      (should (elph-loogle-query-ready-p query)))
    (dolist (query '("ab" "" "   " "_ * (_ ^" "_ * (_ ^ _))" "(_ ]"
                     "\"differ" "Nat.succ," "Nat.succ, " "|-" "⊢" "_ →"
                     "_ ->" "{_" "[_"))
      (should-not (elph-loogle-query-ready-p query)))))

(provide 'elph-loogle-test)
;;; elph-loogle-test.el ends here
