;;; nael-loogle-test.el --- Tests of the Loogle search core  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Normalization of Loogle's answers, parsing of HTTP responses, the
;; cache and the sharing and cancellation of requests, against a fake
;; backend, and the check that a query is worth sending.  No network.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-loogle)

(defconst nael-loogle-test-success
  "{\"count\":1239,\"header\":\"Found 1239 declarations mentioning Nat.succ.\\nOf these, only the first 200 are shown.\\n\",\"heartbeats\":12,\"hits\":[{\"doc\":\"The successor of a natural number `n`.\",\"module\":\"Init.Prelude\",\"name\":\"Nat.succ\",\"type\":\" (n : ℕ) : ℕ\"},{\"doc\":null,\"module\":\"Mathlib.Data.Nat.Init\",\"name\":\"Nat.lt_succ_self\",\"type\":\" (n : ℕ) : n < n.succ\"}]}"
  "Loogle's answer to a successful query, abridged.")

(defconst nael-loogle-test-unknown
  "{\"error\":\"unknown identifier 'Nat.sucx'\",\"heartbeats\":0,\"suggestions\":[\"\\\"Nat.sucx\\\"\"]}"
  "Loogle's answer to a query with an unknown identifier.")

(defconst nael-loogle-test-parse-error
  "{\"error\":\"<input>:1:8: unexpected end of input\",\"heartbeats\":0}"
  "Loogle's answer to a query that does not parse.")

(defun nael-loogle-test-parse (json)
  "Parse JSON as the web backend does."
  (json-parse-string json :object-type 'plist :array-type 'array
                     :null-object nil :false-object nil))

;;;; Normalization

(ert-deftest nael-loogle-test-normalize-success ()
  (let* ((result (nael-loogle-normalize
                  "Nat.succ" (nael-loogle-test-parse nael-loogle-test-success)))
         (hits (nael-loogle-result-hits result)))
    (should (equal (nael-loogle-result-query result) "Nat.succ"))
    (should (vectorp hits))
    (should (= (length hits) 2))
    (should (= (nael-loogle-result-count result) 1239))
    (should (nael-loogle-result-truncated-p result))
    (should (equal (nael-loogle-result-header result)
                   "Found 1239 declarations mentioning Nat.succ.\nOf these, only the first 200 are shown."))
    (should-not (nael-loogle-result-error result))
    (should-not (nael-loogle-result-failure-p result))
    (should (equal (aref hits 0)
                   '(:name "Nat.succ" :type "(n : ℕ) : ℕ"
                     :module "Init.Prelude"
                     :doc "The successor of a natural number `n`.")))
    (should (equal (nael-loogle-hit-type (aref hits 1)) "(n : ℕ) : n < n.succ"))
    (should-not (nael-loogle-hit-doc (aref hits 1)))))

(ert-deftest nael-loogle-test-normalize-error ()
  (let ((result (nael-loogle-normalize
                 "Nat.sucx" (nael-loogle-test-parse nael-loogle-test-unknown))))
    (should (equal (nael-loogle-result-error result)
                   "unknown identifier 'Nat.sucx'"))
    (should (equal (nael-loogle-result-suggestions result) '("\"Nat.sucx\"")))
    (should (equal (nael-loogle-result-hits result) []))
    (should-not (nael-loogle-result-failure-p result)))
  (let ((result (nael-loogle-normalize
                 "_ * (_ ^" (nael-loogle-test-parse nael-loogle-test-parse-error))))
    (should (string-match-p "unexpected end of input"
                            (nael-loogle-result-error result)))
    (should-not (nael-loogle-result-suggestions result))))

(ert-deftest nael-loogle-test-normalize-tolerant ()
  ;; Missing fields, JSON null as :null, odd types.
  (let ((result (nael-loogle-normalize
                 "q" '(:hits [(:name "A" :doc :null) "junk"] :count :null))))
    (should (equal (nael-loogle-result-hits result)
                   [(:name "A" :type "" :module "" :doc nil)]))
    (should (= (nael-loogle-result-count result) 1))
    (should-not (nael-loogle-result-header result)))
  (should (nael-loogle-result-failure-p (nael-loogle-normalize "q" [1 2])))
  (should (nael-loogle-result-failure-p (nael-loogle-normalize "q" nil))))

;;;; HTTP responses

(defun nael-loogle-test-http (status body)
  "Return the result of parsing an HTTP response with STATUS and BODY."
  (with-temp-buffer
    (setq-local url-http-response-status status)
    (insert (format "HTTP/1.1 %d OK\r\nContent-Type: application/json\r\n\r\n"
                    status))
    (insert (encode-coding-string body 'utf-8))
    (nael-loogle--parse-http-response "Nat.succ")))

(ert-deftest nael-loogle-test-http-response ()
  (let ((result (nael-loogle-test-http 200 nael-loogle-test-success)))
    (should-not (nael-loogle-result-error result))
    ;; The body is decoded as UTF-8.
    (should (equal (nael-loogle-hit-type (aref (nael-loogle-result-hits result) 0))
                   "(n : ℕ) : ℕ")))
  (let ((result (nael-loogle-test-http 200 nael-loogle-test-unknown)))
    (should (nael-loogle-result-error result))
    (should-not (nael-loogle-result-failure-p result)))
  (let ((result (nael-loogle-test-http 502 "<html>Bad gateway</html>")))
    (should (nael-loogle-result-failure-p result))
    (should (string-match-p "502" (nael-loogle-result-error result))))
  (let ((result (nael-loogle-test-http 200 "{not json")))
    (should (nael-loogle-result-failure-p result))))

(ert-deftest nael-loogle-test-web-url ()
  (let ((nael-loogle-url "https://example.org/json"))
    (should (equal (nael-loogle--web-url "_ * (_ ^ _), \"zip\"")
                   "https://example.org/json?q=_%20%2A%20%28_%20%5E%20_%29%2C%20%22zip%22"))))

;;;; Search core

(defvar nael-loogle-test-requests nil
  "Requests sent to the fake backend: a list of (QUERY CALLBACK CANCELLED).")

(defun nael-loogle-test-search (query callback)
  "The fake backend: remember QUERY and CALLBACK, answer later."
  (let ((request (list query callback nil)))
    (push request nael-loogle-test-requests)
    (lambda () (setf (nth 2 request) t))))

(nael-loogle-define-backend 'nael-loogle-test
  :search #'nael-loogle-test-search
  :debounce 0.05)

(defmacro nael-loogle-test-with-fake (&rest body)
  "Run BODY with the fake backend, an empty cache and no request."
  (declare (indent 0) (debug t))
  `(let ((nael-loogle-backend 'nael-loogle-test)
         (nael-loogle--cache nil)
         (nael-loogle--pending (make-hash-table :test #'equal))
         (nael-loogle-test-requests nil))
     ,@body))

(defun nael-loogle-test-answer (request &optional failure)
  "Answer REQUEST of the fake backend, with a failure if FAILURE."
  (funcall (nth 1 request)
           (if failure (nael-loogle-failure (car request) "offline")
             (list :query (car request) :hits [] :count 0 :header nil
                   :error nil :suggestions nil :failure nil))))

(ert-deftest nael-loogle-test-cache ()
  (nael-loogle-test-with-fake
    (let (results)
      (nael-loogle-search "a" (lambda (r) (push r results)))
      (should (= (length nael-loogle-test-requests) 1))
      (should-not results)
      (nael-loogle-test-answer (car nael-loogle-test-requests))
      (should (= (length results) 1))
      ;; A cache hit answers at once, without a request.
      (nael-loogle-search "a" (lambda (r) (push r results)))
      (should (= (length results) 2))
      (should (= (length nael-loogle-test-requests) 1))
      (should (nael-loogle-cached "a"))
      ;; NO-CACHE sends the request again.
      (nael-loogle-search "a" (lambda (r) (push r results)) t)
      (should (= (length nael-loogle-test-requests) 2)))))

(ert-deftest nael-loogle-test-cache-errors ()
  (nael-loogle-test-with-fake
    ;; Loogle's errors are cached, transport failures are not.
    (nael-loogle-search "bad" #'ignore)
    (funcall (nth 1 (car nael-loogle-test-requests))
             (nael-loogle-normalize "bad" '(:error "unknown identifier")))
    (should (nael-loogle-cached "bad"))
    (nael-loogle-search "offline" #'ignore)
    (nael-loogle-test-answer (car nael-loogle-test-requests) t)
    (should-not (nael-loogle-cached "offline"))))

(ert-deftest nael-loogle-test-cache-eviction ()
  (nael-loogle-test-with-fake
    (let ((nael-loogle-cache-size 2))
      (dolist (query '("a" "b"))
        (nael-loogle-search query #'ignore)
        (nael-loogle-test-answer (car nael-loogle-test-requests)))
      ;; Using "a" makes "b" the least recently used.
      (should (nael-loogle-cached "a"))
      (nael-loogle-search "c" #'ignore)
      (nael-loogle-test-answer (car nael-loogle-test-requests))
      (should (= (length nael-loogle--cache) 2))
      (should (nael-loogle-cached "a"))
      (should (nael-loogle-cached "c"))
      (should-not (nael-loogle-cached "b")))))

(ert-deftest nael-loogle-test-sharing-and-cancellation ()
  (nael-loogle-test-with-fake
    (let* ((first nil) (second nil)
           (cancel-1 (nael-loogle-search "a" (lambda (r) (setq first r))))
           (_cancel-2 (nael-loogle-search "a" (lambda (r) (setq second r)))))
      ;; Identical searches share one request.
      (should (= (length nael-loogle-test-requests) 1))
      (funcall cancel-1)
      (should-not (nth 2 (car nael-loogle-test-requests)))
      (nael-loogle-test-answer (car nael-loogle-test-requests))
      (should-not first)
      (should second)))
  (nael-loogle-test-with-fake
    (let* ((called nil)
           (cancel (nael-loogle-search "a" (lambda (_) (setq called t)))))
      (funcall cancel)
      ;; The last search cancels the request; a late answer is ignored.
      (should (nth 2 (car nael-loogle-test-requests)))
      (nael-loogle-test-answer (car nael-loogle-test-requests))
      (should-not called)
      (should-not (nael-loogle-cached "a"))
      ;; A new search sends a new request.
      (nael-loogle-search "a" #'ignore)
      (should (= (length nael-loogle-test-requests) 2)))))

(ert-deftest nael-loogle-test-synchronous-backend ()
  (nael-loogle-test-with-fake
    (let ((nael-loogle-backends (copy-sequence nael-loogle-backends))
          (nael-loogle-backend 'nael-loogle-test-sync)
          result)
      ;; A backend that fails at once, as one that cannot start does.
      (nael-loogle-define-backend 'nael-loogle-test-sync
        :search (lambda (query callback)
                  (funcall callback (nael-loogle-failure query "No"))
                  nil))
      (nael-loogle-search "x" (lambda (r) (setq result r)))
      (should (nael-loogle-result-failure-p result))
      (should (= (hash-table-count nael-loogle--pending) 0)))))

(ert-deftest nael-loogle-test-debounce ()
  (let ((nael-loogle-debounce nil))
    (should (= (nael-loogle-debounce-time 'web) 0.4))
    (should (= (nael-loogle-debounce-time 'nael-loogle-test) 0.05)))
  (let ((nael-loogle-debounce 1))
    (should (= (nael-loogle-debounce-time 'web) 1))))

;;;; Queries

(ert-deftest nael-loogle-test-query-ready ()
  (let ((nael-loogle-min-input 3))
    (dolist (query '("Nat.succ" "_ * (_ ^ _)" "Real.sqrt ?a * Real.sqrt ?a"
                     "|- tsum _ = _ * tsum _" "\"differ\"" "\"(\""
                     "List.map, \"zip\"" "⊢ (_ : Prop)" "(?a -> ?b) -> List ?a"
                     "  abc  "))
      (should (nael-loogle-query-ready-p query)))
    (dolist (query '("ab" "" "   " "_ * (_ ^" "_ * (_ ^ _))" "(_ ]"
                     "\"differ" "Nat.succ," "Nat.succ, " "|-" "⊢" "_ →"
                     "_ ->" "{_" "[_"))
      (should-not (nael-loogle-query-ready-p query)))))

(provide 'nael-loogle-test)
;;; nael-loogle-test.el ends here
