;;; nael-loogle.el --- Search Lean declarations with Loogle  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Loogle (https://github.com/nomeata/loogle) searches the declarations
;; of Lean libraries by constants, name substrings, subexpression
;; patterns and conclusion patterns.  This file queries it, either
;; through the web service at `nael-loogle-url' or (see `local' in
;; `nael-loogle-backend') through a local Loogle process.
;;
;; This file is organized as:
;;
;; - Results: the normalized form of Loogle's answers, and accessors.
;; - Backends: a registry of functions that send one query.
;; - The web backend, over `url-retrieve'.
;; - The search core: a cache, and the sharing of identical requests.
;; - Queries: the check that a query is worth sending.
;; - Reading a query: the minibuffer, with hits shown while typing.
;; - The command `nael-loogle'.
;; - The buffer of results, in `nael-loogle-mode'.
;; - The scratch document: a hidden Lean document, one `#check' per
;;   hit, that the language server elaborates for the info view.
;; - Info view sources that show the hit at point there.
;;
;; Results are plists:
;;
;;   (:query QUERY :hits HITS :count COUNT :header HEADER
;;    :error ERROR :suggestions SUGGESTIONS :failure FAILURE)
;;
;; HITS is a vector of hits, each a plist (:name NAME :type TYPE
;; :module MODULE :doc DOC), all strings but DOC, which may be nil.
;; TYPE is the signature without the name, as in "(n : ℕ) : ℕ".  COUNT
;; is the total number of matches, of which HITS holds at most the
;; first 200, and HEADER is Loogle's description of the search
;; ("Found 1239 declarations mentioning Nat.succ...").  On failure,
;; ERROR is a message, HITS is empty and SUGGESTIONS is a list of
;; alternative queries, possibly empty.  FAILURE is non-nil when the
;; error comes from the transport (network, process, invalid response)
;; rather than from Loogle: such results are not cached.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'url-http)
(require 'url-util)
(require 'xref)
(require 'nael-rpc)

(defgroup nael-loogle nil
  "Search Lean declarations with Loogle."
  :group 'nael
  :prefix "nael-loogle-")

(defcustom nael-loogle-backend 'web
  "How Nael queries Loogle.

`web': the web service at `nael-loogle-url'.  Queries, and nothing
  else, are sent there; the public service is run by the Lean FRO and
  searches Mathlib.
`local': a Loogle process run in the project, which searches what
  the project's root module imports."
  :type '(choice (const :tag "Web service" web)
                 (const :tag "Local process" local)
                 (symbol :tag "Other backend"))
  :group 'nael-loogle)

(defcustom nael-loogle-url "https://loogle.lean-lang.org/json"
  "URL of the JSON endpoint of the Loogle web service.
The query is sent as the parameter `q'.  Change this to use a
self-hosted instance (Loogle's `server.py')."
  :type 'string
  :group 'nael-loogle)

(defcustom nael-loogle-min-input 3
  "Minimum length of a query that is sent while typing."
  :type 'natnum
  :group 'nael-loogle)

(defcustom nael-loogle-debounce nil
  "Seconds of rest in typing before the query is sent.
If nil, use the default of the backend: 0.4 s for the web service and
0.1 s for a local process."
  :type '(choice (const :tag "Backend's default" nil) number)
  :group 'nael-loogle)

(defcustom nael-loogle-live t
  "Whether to search while the query is typed.
If nil, the query is read as plain text, and searched once accepted."
  :type 'boolean
  :group 'nael-loogle)

(defcustom nael-loogle-cache-size 64
  "Number of query results that are remembered."
  :type 'natnum
  :group 'nael-loogle)

;;;; Results

(defun nael-loogle--value (value)
  "Return VALUE, with JSON null and false as nil."
  (unless (memq value '(:null :false)) value))

(defun nael-loogle--string (value)
  "Return VALUE if it is a string, else nil."
  (and (stringp value) value))

(defun nael-loogle--normalize-hit (hit)
  "Return the JSON object HIT, a plist, as a normalized hit."
  (let ((type (nael-loogle--string (plist-get hit :type))))
    (list :name (or (nael-loogle--string (plist-get hit :name)) "")
          :type (if type (string-trim type) "")
          :module (or (nael-loogle--string (plist-get hit :module)) "")
          :doc (nael-loogle--string
                (nael-loogle--value (plist-get hit :doc))))))

(defun nael-loogle-normalize (query json)
  "Return the result of QUERY from JSON, Loogle's answer as a plist.
Missing or ill-typed fields are tolerated: an answer that is not an
object at all becomes a failure."
  (if (not (and (listp json) (keywordp (car-safe json))))
      (nael-loogle-failure query "Invalid answer from Loogle")
    (let ((error (nael-loogle--value (plist-get json :error)))
          (hits (nael-loogle--value (plist-get json :hits)))
          (count (nael-loogle--value (plist-get json :count)))
          (header (nael-loogle--string (plist-get json :header)))
          (suggestions (nael-loogle--value (plist-get json :suggestions))))
      (setq hits (if (sequencep hits)
                     (vconcat (seq-map #'nael-loogle--normalize-hit
                                       (seq-filter #'listp hits)))
                   []))
      (list :query query
            :hits (if error [] hits)
            :count (if (natnump count) count (length hits))
            :header (and header (string-trim-right header))
            :error (and error (format "%s" error))
            :suggestions (and (sequencep suggestions)
                              (seq-filter #'stringp
                                          (append suggestions nil)))
            :failure nil))))

(defun nael-loogle-failure (query message)
  "Return a result of QUERY for a transport failure described by MESSAGE."
  (list :query query :hits [] :count 0 :header nil :error message
        :suggestions nil :failure t))

(defun nael-loogle-result-query (result)
  "Return the query of RESULT."
  (plist-get result :query))
(defun nael-loogle-result-hits (result)
  "Return the vector of hits of RESULT."
  (plist-get result :hits))
(defun nael-loogle-result-count (result)
  "Return the total number of matches of RESULT."
  (plist-get result :count))
(defun nael-loogle-result-header (result)
  "Return Loogle's description of the search of RESULT, or nil."
  (plist-get result :header))
(defun nael-loogle-result-error (result)
  "Return the error message of RESULT, or nil if it succeeded."
  (plist-get result :error))
(defun nael-loogle-result-suggestions (result)
  "Return the list of queries that Loogle suggests instead of RESULT's."
  (plist-get result :suggestions))
(defun nael-loogle-result-failure-p (result)
  "Return non-nil if RESULT is a transport failure, not Loogle's answer."
  (plist-get result :failure))
(defun nael-loogle-result-truncated-p (result)
  "Return non-nil if RESULT holds fewer hits than there are matches."
  (> (or (nael-loogle-result-count result) 0)
     (length (nael-loogle-result-hits result))))

(defun nael-loogle-hit-name (hit)
  "Return the name of HIT."
  (plist-get hit :name))
(defun nael-loogle-hit-type (hit)
  "Return the signature of HIT, without its name."
  (plist-get hit :type))
(defun nael-loogle-hit-module (hit)
  "Return the module of HIT."
  (plist-get hit :module))
(defun nael-loogle-hit-doc (hit)
  "Return the docstring of HIT (Markdown), or nil."
  (plist-get hit :doc))

;;;; Backends

(defvar nael-loogle-backends nil
  "Registered backends: an alist of (NAME . PROPS).
See `nael-loogle-define-backend'.")

(defun nael-loogle-define-backend (name &rest props)
  "Register the backend NAME, described by PROPS.

PROPS is a property list:

`:search' is a function of (QUERY CALLBACK).  It sends QUERY and
  arranges for (funcall CALLBACK RESULT) to be called once, RESULT
  being normalized (see `nael-loogle-normalize' and
  `nael-loogle-failure').  It returns a function that cancels the
  request, after which CALLBACK must not be called, or nil.  It is
  called in the buffer where the search started.
`:debounce' (seconds) is the default of `nael-loogle-debounce'.
`:root', if non-nil, is a function of no arguments, called in the
  buffer where the search started, that returns what the results
  depend on besides the query (such as the project root), or nil.
`:status', if non-nil, is a function of no arguments, called in the
  buffer where the search started, that returns a short note on the
  backend's state there, such as \"Loogle: indexing…\", or nil; see
  `nael-loogle-backend-status'.

Return NAME."
  (setf (alist-get name nael-loogle-backends) props)
  name)

(defun nael-loogle--backend-props (&optional backend)
  "Return the properties of BACKEND, by default `nael-loogle-backend'."
  (let ((backend (or backend nael-loogle-backend)))
    (or (alist-get backend nael-loogle-backends)
        (user-error "Unknown Loogle backend: %S" backend))))

(defun nael-loogle-debounce-time (&optional backend)
  "Return the debounce delay for BACKEND, by default the current one."
  (or nael-loogle-debounce
      (plist-get (nael-loogle--backend-props backend) :debounce)
      0.4))

(defun nael-loogle--root (&optional backend)
  "Return what the results of BACKEND depend on here, besides the query."
  (when-let* ((root (plist-get (nael-loogle--backend-props backend) :root)))
    (funcall root)))

;;;; The web backend

(defconst nael-loogle-user-agent "nael (Emacs)"
  "User agent of the requests to the Loogle web service.
It identifies the client, not the user.")

(defun nael-loogle--parse-http-response (query)
  "Return the result of QUERY from the HTTP response in this buffer.
The buffer holds the response, headers included, as `url-retrieve'
leaves it: undecoded bytes."
  (goto-char (point-min))
  (let ((status (and (boundp 'url-http-response-status)
                     url-http-response-status)))
    (if (not (re-search-forward "\r?\n\r?\n" nil t))
        (nael-loogle-failure query "Invalid HTTP response from Loogle")
      (let ((beg (point)))
        (decode-coding-region beg (point-max) 'utf-8)
        (goto-char beg)
        (condition-case nil
            (let ((json (json-parse-buffer :object-type 'plist
                                           :array-type 'array
                                           :null-object nil
                                           :false-object nil)))
              (if (and (integerp status) (/= status 200)
                       (not (and (listp json) (plist-get json :error))))
                  (nael-loogle-failure
                   query (format "Loogle answered with HTTP status %d"
                                 status))
                (nael-loogle-normalize query json)))
          (error
           (nael-loogle-failure
            query (if (and (integerp status) (/= status 200))
                      (format "Loogle answered with HTTP status %d" status)
                    "Invalid JSON from Loogle"))))))))

(defun nael-loogle--web-url (query)
  "Return the URL that asks the web service for QUERY."
  (concat nael-loogle-url
          (if (string-search "?" nael-loogle-url) "&" "?")
          "q=" (url-hexify-string query)))

(defun nael-loogle--web-search (query callback)
  "Send QUERY to the Loogle web service; call CALLBACK with the result.
Return a function that cancels the request."
  (let* ((done nil)
         (buffer nil)
         (finish
          (lambda (result)
            (unless done
              (setq done t)
              (funcall callback result))))
         (handler
          (lambda (status)
            (let ((response (current-buffer)))
              (unwind-protect
                  (unless done
                    (funcall finish
                             (if-let* ((err (plist-get status :error)))
                                 (nael-loogle-failure
                                  query (format "Cannot reach Loogle: %s"
                                                (error-message-string err)))
                               (nael-loogle--parse-http-response query))))
                (when (buffer-live-p response)
                  (let ((kill-buffer-query-functions nil))
                    (kill-buffer response))))))))
    (condition-case err
        (let ((url-user-agent nael-loogle-user-agent)
              (url-privacy-level '(email os lastloc cookie))
              (url-request-method "GET")
              (url-request-extra-headers '(("Accept" . "application/json")))
              (url-request-data nil))
          (setq buffer (url-retrieve (nael-loogle--web-url query) handler
                                     nil t t))
          ;; The request may only be written once the connection is
          ;; established, in the process buffer: bind the user agent
          ;; there too.
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq-local url-user-agent nael-loogle-user-agent)
              (setq-local url-privacy-level '(email os lastloc cookie)))))
      (error
       (funcall finish (nael-loogle-failure
                        query (format "Cannot reach Loogle: %s"
                                      (error-message-string err))))))
    (lambda ()
      (unless done
        (setq done t)
        (when (buffer-live-p buffer)
          (when-let* ((process (get-buffer-process buffer)))
            (set-process-sentinel process #'ignore)
            (delete-process process))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buffer)))))))

(nael-loogle-define-backend 'web
  :search #'nael-loogle--web-search
  :debounce 0.4)

;;;; The local backend

;; One `loogle --json --interactive' process per project root, started
;; at the first search there.  The process prints "Loogle is ready."
;; once its index is loaded, then answers each line of its input with
;; exactly one line of JSON.  It answers one query at a time, cannot
;; cancel one, and exits on an empty line.  So the client:
;;
;; - sends nothing before the ready line;
;; - keeps at most one query in flight and one queued; a newer query
;;   replaces the queued one, whose search is answered with a failure
;;   if it was not cancelled already (the search core waits for an
;;   answer to every search it has not cancelled);
;; - matches replies to queries in order, since they carry no
;;   identifier; the reply to a cancelled query is read and discarded;
;; - never sends an empty query, and turns newlines into spaces.
;;
;; The process is killed after `nael-loogle-process-idle-time' without
;; searches, when Emacs exits, and when the .olean file of the module
;; it searches has changed since it started (checked at each search),
;; so that a rebuilt project is searched anew.

(defcustom nael-loogle-program '("lake" "env" "loogle")
  "Command that runs Loogle in a project, as a list of strings.
It is run in the project's root directory, followed by `--module',
`nael-loogle-extra-arguments', `--json' and `--interactive'.  The
default runs the `loogle' executable found on the search path that
Lake sets up for the project."
  :type '(repeat string)
  :group 'nael-loogle)

(defcustom nael-loogle-module nil
  "Module whose imports a local Loogle searches.
If nil, use the project's root module: the library among the
`defaultTargets' of `lakefile.toml' or the `@[default_target]' of
`lakefile.lean', else the first library declared there, else
\"Mathlib\".  The module must be built."
  :type '(choice (const :tag "Project's root module" nil) string)
  :group 'nael-loogle)

(defcustom nael-loogle-extra-arguments nil
  "Further arguments of a local Loogle, such as (\"--index-file\" FILE).
Loogle caches its index next to the module's .olean file; pass
`--index-file' if that location is read-only."
  :type '(repeat string)
  :group 'nael-loogle)

(defcustom nael-loogle-process-idle-time 600
  "Seconds without searches after which a local Loogle is stopped.
Its index stays cached on disk, but loading it again takes time.  If
nil, the process runs until Emacs exits."
  :type '(choice (const :tag "Never" nil) number)
  :group 'nael-loogle)

(cl-defstruct (nael-loogle--server
               (:constructor nael-loogle--make-server)
               (:copier nil))
  root            ; project root, a directory name
  module          ; the module searched
  process
  stderr          ; buffer of the process's standard error
  ready           ; non-nil once the ready line was read
  (output "")     ; output not yet split into lines
  in-flight       ; the request sent, or nil
  queued          ; the request to send next, or nil
  olean           ; (FILE . MODIFICATION-TIME) of the module, or nil
  idle-timer)

(cl-defstruct (nael-loogle--request
               (:constructor nael-loogle--make-request (query callback))
               (:copier nil))
  query callback cancelled)

(defvar nael-loogle--locals (make-hash-table :test #'equal)
  "Local Loogle processes, by project root.")

(defconst nael-loogle--ready-line "Loogle is ready."
  "What Loogle prints once it accepts queries.")

;;;;; Finding the module

(defun nael-loogle--toml-string-list (text key)
  "Return the strings of the array KEY = [...] in the TOML TEXT."
  (when (string-match (format "^[ \t]*%s[ \t]*=[ \t]*\\[\\([^]]*\\)\\]"
                              (regexp-quote key))
                      text)
    (let ((array (match-string 1 text)) (strings nil) (start 0))
      (while (string-match "\"\\([^\"]*\\)\"\\|'\\([^']*\\)'" array start)
        (push (or (match-string 1 array) (match-string 2 array)) strings)
        (setq start (match-end 0)))
      (nreverse strings))))

(defun nael-loogle--toml-libraries (text)
  "Return the names of the `[[lean_lib]]' tables of the TOML TEXT."
  (let ((start 0) (names nil))
    (while (string-match "^[ \t]*\\[\\[lean_lib\\]\\]" text start)
      (setq start (match-end 0))
      ;; The `name' key of this table, before the next table.
      (let ((end (if (string-match "^[ \t]*\\[" text start)
                     (match-beginning 0)
                   (length text))))
        (when (string-match
               "^[ \t]*name[ \t]*=[ \t]*\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\)"
               (substring text start end))
          (push (or (match-string 1 (substring text start end))
                    (match-string 2 (substring text start end)))
                names))))
    (nreverse names)))

(defconst nael-loogle--lean-lib-regexp
  (concat "\\(@\\[[^]]*default_target[^]]*\\][ \t\n]*\\)?"
          "lean_lib[ \t]+\\(?:«\\([^»]+\\)»\\|\\([[:alnum:]_.']+\\)\\)")
  "Regexp of a `lean_lib' declaration of a `lakefile.lean'.
Group 1 matches a `default_target' attribute; group 2 or 3 the name.")

(defun nael-loogle--lean-libraries (text)
  "Return (DEFAULT . ALL), library names of the `lakefile.lean' TEXT.
DEFAULT lists those marked `@[default_target]'."
  (let ((start 0) (all nil) (default nil))
    (while (string-match nael-loogle--lean-lib-regexp text start)
      (let ((name (or (match-string 2 text) (match-string 3 text))))
        (push name all)
        (when (match-beginning 1) (push name default)))
      (setq start (match-end 0)))
    (cons (nreverse default) (nreverse all))))

(defun nael-loogle--file-text (file)
  "Return the contents of FILE, or nil if it is not readable."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun nael-loogle-root-module (root)
  "Return the root module of the Lean project at ROOT, or nil.
That is the library among the default targets, else the first library
that the project's lakefile declares.  Libraries whose `roots' differ
from their name are not recognized."
  (let ((toml (nael-loogle--file-text (expand-file-name "lakefile.toml" root)))
        (lean (nael-loogle--file-text (expand-file-name "lakefile.lean" root))))
    (cond
     (toml
      (let ((libraries (nael-loogle--toml-libraries toml)))
        (or (seq-find (lambda (target) (member target libraries))
                      (nael-loogle--toml-string-list toml "defaultTargets"))
            (car libraries))))
     (lean
      (let ((libraries (nael-loogle--lean-libraries lean)))
        (or (car (car libraries)) (car (cdr libraries))))))))

(defun nael-loogle--local-module (root)
  "Return the module that a local Loogle searches in ROOT."
  (or nael-loogle-module (nael-loogle-root-module root) "Mathlib"))

(defun nael-loogle--olean (root module)
  "Return the .olean file of MODULE in the project at ROOT, or nil.
It is looked for in the project's build directory, then in those of
its packages."
  (let ((relative (concat "lib/lean/" (string-replace "." "/" module)
                          ".olean")))
    (seq-find
     #'file-exists-p
     (cons (expand-file-name (concat ".lake/build/" relative) root)
           (mapcar (lambda (package)
                     (expand-file-name (concat ".lake/build/" relative)
                                       package))
                   (file-expand-wildcards
                    (expand-file-name ".lake/packages/*" root)))))))

(defun nael-loogle--olean-stamp (root module)
  "Return (FILE . MODIFICATION-TIME) of MODULE's .olean in ROOT, or nil."
  (when-let* ((file (nael-loogle--olean root module)))
    (cons file (file-attribute-modification-time (file-attributes file)))))

;;;;; The process

(defun nael-loogle--local-root ()
  "Return the root directory of the local Loogle for this buffer."
  (or (nael-loogle--project-root)
      (file-name-as-directory (expand-file-name default-directory))))

(defun nael-loogle--local-live-p (local)
  "Return non-nil if the process of LOCAL is running."
  (process-live-p (nael-loogle--server-process local)))

(defun nael-loogle--stderr-tail (local)
  "Return the last lines that the process of LOCAL wrote to stderr."
  (let ((buffer (nael-loogle--server-stderr local)))
    (when (buffer-live-p buffer)
      (when-let* ((process (get-buffer-process buffer)))
        (accept-process-output process 0.05))
      (with-current-buffer buffer
        (let ((lines (split-string (buffer-string) "\n" t "[ \t\r]+")))
          (when lines
            (string-join (last lines 5) "\n")))))))

(defun nael-loogle--fail-request (request message)
  "Answer REQUEST with a failure described by MESSAGE, unless cancelled."
  (when (and request (not (nael-loogle--request-cancelled request)))
    (setf (nael-loogle--request-cancelled request) t)
    (with-demoted-errors "Error in a Loogle callback: %S"
      (funcall (nael-loogle--request-callback request)
               (nael-loogle-failure (nael-loogle--request-query request)
                                    message)))))

(defun nael-loogle--local-stop (local &optional message)
  "Stop the process of LOCAL; fail its requests with MESSAGE.
MESSAGE defaults to a note that Loogle was stopped."
  (let ((message (or message "The local Loogle was stopped"))
        (in-flight (nael-loogle--server-in-flight local))
        (queued (nael-loogle--server-queued local)))
    (when (eq (gethash (nael-loogle--server-root local) nael-loogle--locals)
              local)
      (remhash (nael-loogle--server-root local) nael-loogle--locals))
    (when-let* ((timer (nael-loogle--server-idle-timer local)))
      (cancel-timer timer))
    (setf (nael-loogle--server-in-flight local) nil
          (nael-loogle--server-queued local) nil
          (nael-loogle--server-idle-timer local) nil)
    (when-let* ((process (nael-loogle--server-process local)))
      (set-process-sentinel process #'ignore)
      (set-process-filter process #'ignore)
      (when (process-live-p process)
        (delete-process process)))
    (when-let* ((buffer (nael-loogle--server-stderr local))
                ((buffer-live-p buffer)))
      (when-let* ((process (get-buffer-process buffer)))
        (delete-process process))
      (kill-buffer buffer))
    (nael-loogle--fail-request in-flight message)
    (nael-loogle--fail-request queued message)))

(defun nael-loogle--local-sentinel (local)
  "Return the sentinel of the process of LOCAL."
  (lambda (process _event)
    (unless (process-live-p process)
      (let* ((tail (nael-loogle--stderr-tail local))
             (message
              (concat (if (nael-loogle--server-ready local)
                          "The local Loogle exited"
                        "The local Loogle exited before it was ready")
                      (format " (status %d)" (process-exit-status process))
                      (if tail (concat ": " tail) ""))))
        (nael-loogle--local-stop local message)))))

(defun nael-loogle--local-send (local)
  "Send the queued request of LOCAL if it is ready and idle."
  (when (and (nael-loogle--server-ready local)
             (not (nael-loogle--server-in-flight local))
             (nael-loogle--server-queued local)
             (nael-loogle--local-live-p local))
    (let ((request (nael-loogle--server-queued local)))
      (setf (nael-loogle--server-queued local) nil
            (nael-loogle--server-in-flight local) request)
      (process-send-string (nael-loogle--server-process local)
                           (concat (nael-loogle--request-query request)
                                   "\n")))))

(defun nael-loogle--local-reply (local line)
  "Handle LINE, a reply of LOCAL to its request in flight."
  (let ((request (nael-loogle--server-in-flight local)))
    (setf (nael-loogle--server-in-flight local) nil)
    (when (and request (not (nael-loogle--request-cancelled request)))
      (setf (nael-loogle--request-cancelled request) t)
      (let* ((query (nael-loogle--request-query request))
             (result (condition-case nil
                         (nael-loogle-normalize
                          query (json-parse-string line
                                                   :object-type 'plist
                                                   :array-type 'array
                                                   :null-object nil
                                                   :false-object nil))
                       (error (nael-loogle-failure
                               query "Invalid JSON from the local Loogle")))))
        (with-demoted-errors "Error in a Loogle callback: %S"
          (funcall (nael-loogle--request-callback request) result))))
    (nael-loogle--local-send local)))

(defun nael-loogle--local-filter (local)
  "Return the process filter of LOCAL."
  (lambda (_process string)
    (let* ((output (concat (nael-loogle--server-output local) string))
           (lines (split-string output "\n")))
      ;; The last element is an incomplete line, possibly empty.
      (setf (nael-loogle--server-output local) (car (last lines)))
      (dolist (line (butlast lines))
        (setq line (string-trim-right line "\r"))
        (cond
         ((not (nael-loogle--server-ready local))
          (when (equal (string-trim line) nael-loogle--ready-line)
            (setf (nael-loogle--server-ready local) t)
            (nael-loogle--local-send local)))
         ;; Only JSON objects are replies; anything else would put
         ;; replies and queries out of step.
         ((string-prefix-p "{" (string-trim-left line))
          (nael-loogle--local-reply local line)))))))

(defun nael-loogle--local-touch (local)
  "Restart the idle timer of LOCAL."
  (when-let* ((timer (nael-loogle--server-idle-timer local)))
    (cancel-timer timer))
  (setf (nael-loogle--server-idle-timer local)
        (and nael-loogle-process-idle-time
             (run-with-timer nael-loogle-process-idle-time nil
                             #'nael-loogle--local-idle local))))

(defun nael-loogle--local-idle (local)
  "Stop LOCAL, unless it is busy; then wait again."
  (setf (nael-loogle--server-idle-timer local) nil)
  (if (or (nael-loogle--server-in-flight local)
          (nael-loogle--server-queued local))
      (nael-loogle--local-touch local)
    (nael-loogle--local-stop local)))

(defun nael-loogle--local-start (root)
  "Start a local Loogle in ROOT and return its `nael-loogle--server'."
  (let* ((module (nael-loogle--local-module root))
         (local (nael-loogle--make-server
                 :root root :module module
                 :olean (nael-loogle--olean-stamp root module)))
         (name (format "nael-loogle %s" (abbreviate-file-name root)))
         (stderr (generate-new-buffer (format " *%s stderr*" name)))
         (default-directory root))
    (setf (nael-loogle--server-stderr local) stderr)
    (condition-case err
        (setf (nael-loogle--server-process local)
              (make-process
               :name name
               :command (append nael-loogle-program
                                (list "--module" module)
                                nael-loogle-extra-arguments
                                (list "--json" "--interactive"))
               :connection-type 'pipe
               :coding 'utf-8
               :noquery t
               :stderr stderr
               :filter (nael-loogle--local-filter local)
               :sentinel (nael-loogle--local-sentinel local)))
      (error
       (kill-buffer stderr)
       (signal (car err) (cdr err))))
    (when-let* ((process (get-buffer-process stderr)))
      (set-process-query-on-exit-flag process nil))
    (puthash root local nael-loogle--locals)
    local))

(defun nael-loogle--local-get (root)
  "Return the running local Loogle of ROOT, starting it if needed.
A process whose module's .olean has changed since it started is
stopped and started anew."
  (let ((local (gethash root nael-loogle--locals)))
    (when (and local
               (or (not (nael-loogle--local-live-p local))
                   (not (equal (nael-loogle--server-olean local)
                               (nael-loogle--olean-stamp
                                root (nael-loogle--server-module local))))))
      (nael-loogle--local-stop local "The project was rebuilt")
      (setq local nil))
    (or local (nael-loogle--local-start root))))

(defun nael-loogle--local-search (query callback)
  "Send QUERY to the local Loogle of this project; then call CALLBACK.
Return a function that cancels the search."
  (let ((query (string-trim (replace-regexp-in-string "[\r\n]+" " " query))))
    (if (string-empty-p query)
        (progn (funcall callback (nael-loogle-failure query "Empty query"))
               nil)
      (condition-case err
          (let* ((local (nael-loogle--local-get (nael-loogle--local-root)))
                 (request (nael-loogle--make-request query callback)))
            (nael-loogle--fail-request (nael-loogle--server-queued local)
                                       "Superseded by a newer query")
            (setf (nael-loogle--server-queued local) request)
            (nael-loogle--local-touch local)
            (nael-loogle--local-send local)
            (lambda ()
              (setf (nael-loogle--request-cancelled request) t)
              (when (eq (nael-loogle--server-queued local) request)
                (setf (nael-loogle--server-queued local) nil))))
        (error
         (funcall callback
                  (nael-loogle-failure
                   query (format "Cannot start Loogle: %s"
                                 (error-message-string err))))
         nil)))))

(defun nael-loogle--local-status ()
  "Return the status of the local Loogle for this buffer, or nil."
  (when-let* ((local (gethash (nael-loogle--local-root) nael-loogle--locals))
              ((nael-loogle--local-live-p local))
              ((not (nael-loogle--server-ready local))))
    "Loogle: indexing…"))

(defun nael-loogle-backend-status (&optional backend)
  "Return a note on the state of BACKEND for this buffer, or nil.
Such as \"Loogle: indexing…\" while a local Loogle loads its index."
  (when-let* ((status (plist-get (nael-loogle--backend-props backend)
                                 :status)))
    (funcall status)))

(defun nael-loogle-restart-local ()
  "Stop the local Loogle of this project; the next search starts it anew."
  (interactive)
  (if-let* ((local (gethash (nael-loogle--local-root) nael-loogle--locals)))
      (progn (nael-loogle--local-stop local)
             (message "Stopped the local Loogle of %s"
                      (abbreviate-file-name (nael-loogle--server-root local))))
    (message "No local Loogle runs for this project")))

(defun nael-loogle--stop-all-locals ()
  "Stop every local Loogle."
  (dolist (local (hash-table-values nael-loogle--locals))
    (nael-loogle--local-stop local)))

(add-hook 'kill-emacs-hook #'nael-loogle--stop-all-locals)

(nael-loogle-define-backend 'local
  :search #'nael-loogle--local-search
  :root #'nael-loogle--local-root
  :status #'nael-loogle--local-status
  :debounce 0.1)

;;;; The search core

(defvar nael-loogle--cache nil
  "Cached results, most recently used first: a list of (KEY . RESULT).")

(defvar nael-loogle--pending (make-hash-table :test #'equal)
  "Requests in flight, by key: each a cons (CANCEL . CALLBACKS).")

(defun nael-loogle-clear-cache ()
  "Forget every cached result."
  (interactive)
  (setq nael-loogle--cache nil))

(defun nael-loogle--cache-get (key)
  "Return the result cached for KEY, making it the most recent, or nil."
  (when-let* ((entry (assoc key nael-loogle--cache)))
    (setq nael-loogle--cache
          (cons entry (delq entry nael-loogle--cache)))
    (cdr entry)))

(defun nael-loogle--cache-put (key result)
  "Cache RESULT for KEY, evicting the least recently used results."
  (setq nael-loogle--cache
        (cons (cons key result)
              (cl-remove key nael-loogle--cache :key #'car :test #'equal)))
  (when (> (length nael-loogle--cache) nael-loogle-cache-size)
    (setcdr (nthcdr (1- (max 1 nael-loogle-cache-size)) nael-loogle--cache)
            nil)))

(defun nael-loogle-key (query &optional backend)
  "Return the cache key of QUERY for BACKEND, by default the current one."
  (let ((backend (or backend nael-loogle-backend)))
    (list backend (nael-loogle--root backend) query)))

(defun nael-loogle-cached (query &optional backend)
  "Return the cached result of QUERY for BACKEND, or nil."
  (nael-loogle--cache-get (nael-loogle-key query backend)))

(defun nael-loogle-search (query callback &optional no-cache)
  "Search Loogle for QUERY, then call CALLBACK with the result.

The result is a plist, see the commentary of this file.  A cached
result is used unless NO-CACHE is non-nil; CALLBACK is then called
before this function returns.  Identical searches in flight share one
request.  Return a function that cancels the search: CALLBACK is not
called afterwards, and the request is cancelled once no search needs
it any more."
  (let* ((backend nael-loogle-backend)
         (key (nael-loogle-key query backend))
         (cached (and (not no-cache) (nael-loogle--cache-get key))))
    (if cached
        (progn (funcall callback cached) #'ignore)
      (let ((entry (gethash key nael-loogle--pending))
            (cell (list callback)))
        (if entry
            (setcdr entry (append (cdr entry) cell))
          (setq entry (cons nil cell))
          (puthash key entry nael-loogle--pending)
          (let ((cancel
                 (funcall
                  (plist-get (nael-loogle--backend-props backend) :search)
                  query
                  (lambda (result)
                    (when (eq (gethash key nael-loogle--pending) entry)
                      (remhash key nael-loogle--pending)
                      (unless (nael-loogle-result-failure-p result)
                        (nael-loogle--cache-put key result))
                      (dolist (function (cdr entry))
                        (with-demoted-errors "Error in a Loogle callback: %S"
                          (funcall function result))))))))
            ;; The backend may have answered at once.
            (when (eq (gethash key nael-loogle--pending) entry)
              (setcar entry cancel))))
        (lambda ()
          (when (eq (gethash key nael-loogle--pending) entry)
            (setcdr entry (delq (car cell) (cdr entry)))
            (unless (cdr entry)
              (remhash key nael-loogle--pending)
              (when (car entry)
                (ignore-errors (funcall (car entry)))))))))))

;;;; Queries

(defun nael-loogle-query-ready-p (query)
  "Return non-nil if QUERY is worth sending while it is typed.
That is, if it has at least `nael-loogle-min-input' characters, its
brackets and string quotes are balanced, and it does not end with a
separator or an arrow, after which more must come."
  (let ((query (string-trim query)))
    (and (>= (length query) nael-loogle-min-input)
         (not (string-match-p
               (rx (or "," "|-" "⊢" "→" "->" "↔" "<->") eos) query))
         (let ((stack nil) (in-string nil) (escaped nil) (ok t))
           (dolist (char (string-to-list query))
             (cond (in-string
                    (cond (escaped (setq escaped nil))
                          ((eq char ?\\) (setq escaped t))
                          ((eq char ?\") (setq in-string nil))))
                   ((eq char ?\") (setq in-string t))
                   ((memq char '(?\( ?\[ ?\{ ?⟨))
                    (push (pcase char (?\( ?\)) (?\[ ?\]) (?\{ ?\}) (_ ?⟩))
                          stack))
                   ((memq char '(?\) ?\] ?\} ?⟩))
                    (if (eq char (car stack)) (pop stack) (setq ok nil)))))
           (and ok (not in-string) (null stack))))))

;;;; Reading a query

;; A reader is a function of (PROMPT &optional INITIAL) that returns
;; (QUERY SELECTED): the query to search, and the name of a hit of it
;; to select in the results, or nil.  `nael-loogle-read-function'
;; chooses it; the default uses Consult's reader when Consult is
;; installed (see nael-loogle-consult.el), and otherwise
;; `nael-loogle-completing-read', which works with any completion UI
;; through plain `completing-read':
;;
;; - The candidates are the hits of the query typed so far, and
;;   Loogle's suggestions when the query fails.  They do not contain
;;   the query (think of `_ * (_ ^ _)'), so the completion category
;;   `nael-loogle' uses the pass-through style `nael-loogle-literal'
;;   (see `completion-category-defaults').
;; - The table never searches: it answers from the cache, or with the
;;   last result while the current query is on its way.  A
;;   `post-command-hook' in the minibuffer sends the query once typing
;;   rests (`nael-loogle-debounce-time'); when the answer arrives,
;;   `nael-loogle-refresh-functions' make the UI show it.  For UIs that
;;   no function there knows, the table waits for the answer instead,
;;   for at most `nael-loogle-sync-wait' seconds.
;; - An error, and the progress of the search, show at the end of the
;;   input, like `minibuffer-message'.

(defcustom nael-loogle-use-consult t
  "Whether `nael-loogle' reads queries with Consult when it is installed.
See `nael-loogle-read-default'."
  :type 'boolean
  :group 'nael-loogle)

(defcustom nael-loogle-read-function #'nael-loogle-read-default
  "Function that reads a Loogle query for `nael-loogle'.
It is called with a PROMPT and an optional INITIAL input, and returns
a list (QUERY SELECTED): the query, and the name of one of its hits
to select in the results, or nil."
  :type '(choice (const :tag "Consult if installed, else completing-read"
                        nael-loogle-read-default)
                 (const :tag "completing-read" nael-loogle-completing-read)
                 function)
  :group 'nael-loogle)

(defcustom nael-loogle-sync-wait 0.8
  "Seconds to wait for a search when the completion UI cannot be refreshed.
When no function of `nael-loogle-refresh-functions' can update the UI
once an answer arrives, the completion table waits for it at most this
long, or until there is input, rather than show an outdated list."
  :type 'number
  :group 'nael-loogle)

(defvar nael-loogle-refresh-functions
  (list #'nael-loogle-refresh-vertico
        #'nael-loogle-refresh-icomplete
        #'nael-loogle-refresh-completions-buffer)
  "Functions that make the completion UI show new candidates.
Each is called in the minibuffer, whose window is selected, with one
argument CHECK.  If CHECK is nil, it updates the UI that it knows,
if that UI is active, and returns non-nil if it did.  If CHECK is
non-nil, it only returns non-nil if it would.  The functions are
tried in turn until one returns non-nil.")

(defvar nael-loogle-history nil
  "History of Loogle queries.")

(defface nael-loogle-module '((t :inherit completions-annotations))
  "Face of the modules of Loogle hits."
  :group 'nael-loogle)

(defface nael-loogle-status '((t :inherit shadow))
  "Face of the progress of a Loogle search in the minibuffer."
  :group 'nael-loogle)

;;;;; Default input

(defun nael-loogle--identifier-at-point ()
  "Return the Lean identifier at point, or nil.
In `nael-mode', identifiers include dots, primes, subscripts and other
Unicode letters; elsewhere this is the symbol at point."
  (if (derived-mode-p 'nael-mode)
      (let ((chars "[:alnum:]_.'!?₀-₉ₐ-ₜᵢ-ᵪ"))
        (save-excursion
          (skip-chars-backward chars)
          (let ((beg (point)))
            (skip-chars-forward chars)
            (let ((name (string-trim (buffer-substring-no-properties
                                      beg (point))
                                     "[.]+" "[.]+")))
              (unless (or (string-empty-p name)
                          (string-match-p "\\`[0-9]" name))
                name)))))
    (thing-at-point 'symbol t)))

(defun nael-loogle--defaults ()
  "Return the default queries here: the region, the identifier at point."
  (delete-dups
   (delq nil
         (list (and (use-region-p)
                    (let ((text (string-trim
                                 (buffer-substring-no-properties
                                  (region-beginning) (region-end)))))
                      (unless (string-empty-p text) text)))
               (nael-loogle--identifier-at-point)))))

;;;;; Choosing the reader

(declare-function nael-loogle-consult-read "nael-loogle-consult")

(defun nael-loogle--consult-available-p ()
  "Return non-nil if Consult and `nael-loogle-consult-read' can be used.
Load them if needed."
  (and (or (featurep 'consult)
           (and (locate-library "consult")
                (condition-case nil (require 'consult) (error nil))))
       (condition-case err
           (require 'nael-loogle-consult nil t)
         (error
          (message "Cannot load nael-loogle-consult: %s"
                   (error-message-string err))
          nil))
       (fboundp 'nael-loogle-consult-read)))

(defun nael-loogle-read-default (prompt &optional initial)
  "Read a Loogle query with PROMPT and INITIAL input.
Use `nael-loogle-consult-read' if `nael-loogle-use-consult' is non-nil
and Consult is installed, else `nael-loogle-completing-read'.  Return
\(QUERY SELECTED), see `nael-loogle-read-function'."
  (if (and nael-loogle-use-consult (nael-loogle--consult-available-p))
      (nael-loogle-consult-read prompt initial)
    (nael-loogle-completing-read prompt initial)))

;;;;; Sessions

(cl-defstruct (nael-loogle--session
               (:constructor nael-loogle--make-session)
               (:copier nil))
  origin          ; buffer where the search started
  backend         ; `nael-loogle-backend' there
  minibuffer      ; the minibuffer reading the query
  input           ; the input when last seen by `post-command-hook'
  result          ; the result most recently obtained
  searching       ; the query in flight, or nil
  cancel          ; canceller of the search in flight
  timer           ; debounce timer
  overlay         ; status at the end of the input
  view            ; (RESULT STALE CANDIDATES) of the last answer
  (table (make-hash-table :test #'equal)) ; candidate -> (KIND . TITLE)
  (fontified (make-hash-table :test #'equal))) ; type -> fontified type

(defmacro nael-loogle--in-origin (session &rest body)
  "Run BODY in the origin buffer of SESSION, if it is live."
  (declare (indent 1))
  `(let ((origin (nael-loogle--session-origin ,session)))
     (with-current-buffer (if (buffer-live-p origin) origin (current-buffer))
       (let ((nael-loogle-backend (nael-loogle--session-backend ,session)))
         ,@body))))

(defun nael-loogle--session-cached (session query)
  "Return the cached result of QUERY for SESSION, or nil."
  (nael-loogle--in-origin session
    (nael-loogle-cached query)))

(defun nael-loogle--active-p (session)
  "Return non-nil if SESSION's minibuffer is live and the innermost one."
  (let ((minibuffer (nael-loogle--session-minibuffer session))
        (window (active-minibuffer-window)))
    (and (buffer-live-p minibuffer) window
         (eq (window-buffer window) minibuffer))))

;;;;; Candidates

(defun nael-loogle--title (result stale input)
  "Return the group title of the hits of RESULT.
If STALE, RESULT is not the result of INPUT, which is being searched."
  (let* ((header (nael-loogle-result-header result))
         (title (if header
                    (string-remove-suffix
                     "." (car (split-string header "\n")))
                  (format "%d declarations"
                          (nael-loogle-result-count result)))))
    (concat title
            (when (nael-loogle-result-truncated-p result)
              (format " (first %d)"
                      (length (nael-loogle-result-hits result))))
            (when stale (format " (updating: %s)" input)))))

(defun nael-loogle--view (session input)
  "Return the candidates of SESSION for INPUT, a list of strings.
They come from the cached result of INPUT, or else from the last
result of SESSION, which is then stale."
  (let* ((cached (nael-loogle--session-cached session input))
         (result (or cached (nael-loogle--session-result session)))
         (stale (and result (not cached)
                     (not (equal (nael-loogle-result-query result) input))
                     (equal (nael-loogle--session-searching session) input)
                     input))
         (view (nael-loogle--session-view session)))
    (when cached
      (setf (nael-loogle--session-result session) cached))
    (if (and view (eq (nth 0 view) result) (equal (nth 1 view) stale))
        (nth 2 view)
      (let ((table (nael-loogle--session-table session))
            (candidates nil))
        (clrhash table)
        (when result
          (let ((title (nael-loogle--title result stale input)))
            (seq-doseq (hit (nael-loogle-result-hits result))
              (let ((name (nael-loogle-hit-name hit)))
                (unless (gethash name table)
                  (puthash name (cons hit title) table)
                  (push name candidates))))
            ;; A suggestion that is also a hit name is left out: the
            ;; candidate would be ambiguous.
            (dolist (suggestion (nael-loogle-result-suggestions result))
              (unless (gethash suggestion table)
                (puthash suggestion (cons 'suggestion "Did you mean") table)
                (push suggestion candidates)))))
        (setq candidates (nreverse candidates))
        (setf (nael-loogle--session-view session)
              (list result stale candidates))
        candidates))))

(defun nael-loogle--fontify-type (session type)
  "Return TYPE, a signature without its name, fontified if possible.
Results are remembered in SESSION."
  (with-memoization (gethash type (nael-loogle--session-fontified session))
    (if (fboundp 'nael-infoview-lean--fontify-lean)
        ;; `example' turns the signature into a whole command, which
        ;; parses better.
        (let ((fontified (ignore-errors
                           (nael-infoview-lean--fontify-lean
                            (concat "example " type)))))
          (if (and (stringp fontified)
                   (string-prefix-p "example " fontified))
              (substring fontified (length "example "))
            type))
      type)))

(defun nael-loogle--affixation (session candidates)
  "Return CANDIDATES of SESSION with their type and module as suffixes."
  (let ((width (window-width (or (active-minibuffer-window)
                                 (selected-window)))))
    (mapcar
     (lambda (candidate)
       (let ((entry (gethash (substring-no-properties candidate)
                             (nael-loogle--session-table session))))
         (if (not (consp (car entry)))
             (list candidate "" "")
           (let* ((hit (car entry))
                  (module (propertize (nael-loogle-hit-module hit)
                                      'face 'nael-loogle-module))
                  (room (- width (string-width candidate)
                           (string-width module) 8))
                  (type (nael-loogle-hit-type hit)))
             (list candidate ""
                   (concat
                    "  "
                    (if (> room 10)
                        (nael-loogle--fontify-type
                         session (truncate-string-to-width type room nil nil
                                                           "…"))
                      "")
                    "  " module))))))
     candidates)))

(defun nael-loogle--group (session candidate transform)
  "Return the group title of CANDIDATE of SESSION, or it if TRANSFORM."
  (if transform
      candidate
    (or (cdr (gethash (substring-no-properties candidate)
                      (nael-loogle--session-table session)))
        "")))

(defun nael-loogle--wait (session input)
  "Wait for the result of INPUT if the UI cannot be refreshed later.
Return when it arrives, after `nael-loogle-sync-wait' seconds, or on
input."
  (when (and (> nael-loogle-sync-wait 0)
             (nael-loogle--active-p session)
             (nael-loogle-query-ready-p input)
             (not (nael-loogle--session-cached session input))
             (not (nael-loogle--refresh session t)))
    (unless (equal (nael-loogle--session-searching session) input)
      (nael-loogle--send session input))
    (let ((deadline (+ (float-time) nael-loogle-sync-wait)))
      (while (and (equal (nael-loogle--session-searching session) input)
                  (< (float-time) deadline)
                  (not (input-pending-p)))
        (accept-process-output nil 0.02)))))

(defun nael-loogle--table (session)
  "Return the completion table of SESSION."
  (lambda (string predicate action)
    (pcase action
      ('metadata
       `(metadata
         (category . nael-loogle)
         (affixation-function
          . ,(lambda (candidates)
               (nael-loogle--affixation session candidates)))
         (group-function
          . ,(lambda (candidate transform)
               (nael-loogle--group session candidate transform)))
         (display-sort-function . identity)
         (cycle-sort-function . identity)))
      (`(boundaries . ,_) nil)
      (_
       (when (eq action t)
         (nael-loogle--wait session string))
       (let ((candidates (nael-loogle--view session string)))
         (when predicate
           (setq candidates (seq-filter predicate candidates)))
         (pcase action
           ('t (copy-sequence candidates))
           ('nil (and candidates string))
           ('lambda (and (member string candidates) t))))))))

;;;;; The pass-through completion style

(defun nael-loogle--literal-try (string table predicate point)
  "Leave STRING at POINT as it is, if TABLE with PREDICATE has candidates."
  (and (all-completions string table predicate)
       (cons string point)))

(defun nael-loogle--literal-all (string table predicate _point)
  "Return all the candidates of TABLE with PREDICATE for STRING.
They are not filtered by STRING: the table has chosen them for it."
  (let ((candidates (all-completions string table predicate)))
    (and candidates (nconc candidates 0))))

(add-to-list 'completion-styles-alist
             '(nael-loogle-literal
               nael-loogle--literal-try nael-loogle--literal-all
               "Candidates as the table gives them, for Loogle queries."))

(defconst nael-loogle--category-default
  '(nael-loogle (styles nael-loogle-literal))
  "Entry of `completion-category-defaults' for Loogle queries.")

(add-to-list 'completion-category-defaults nael-loogle--category-default)

;;;;; Searching while typing

(defun nael-loogle--status (session)
  "Show the status of SESSION at the end of its input."
  (when (buffer-live-p (nael-loogle--session-minibuffer session))
    (with-current-buffer (nael-loogle--session-minibuffer session)
      (let* ((input (nael-loogle--session-input session))
             (result (nael-loogle--session-result session))
             (current (and result (equal (nael-loogle-result-query result)
                                         input)))
             (text (cond
                    ((nael-loogle--session-searching session)
                     (propertize
                      (format "  [%s]"
                              (or (ignore-errors
                                    (nael-loogle--in-origin session
                                      (nael-loogle-backend-status)))
                                  "searching…"))
                      'face 'nael-loogle-status))
                    ((and current (nael-loogle-result-error result))
                     (propertize (format "  [%s]"
                                         (nael-loogle-result-error result))
                                 'face 'error))
                    ((and current
                          (equal (nael-loogle-result-hits result) []))
                     (propertize "  [no hits]" 'face 'nael-loogle-status))))
             (overlay (nael-loogle--session-overlay session)))
        (if (not text)
            (when overlay (overlay-put overlay 'after-string nil))
          (unless overlay
            (setq overlay (make-overlay (point-max) (point-max) nil t t))
            (overlay-put overlay 'priority 1100)
            (setf (nael-loogle--session-overlay session) overlay))
          (move-overlay overlay (point-max) (point-max))
          (put-text-property 0 1 'cursor t text)
          (overlay-put overlay 'after-string text))))))

(defun nael-loogle--refresh (session &optional check)
  "Have the completion UI of SESSION show the current candidates.
With CHECK, only return non-nil if some UI would be refreshed; see
`nael-loogle-refresh-functions'."
  (when (nael-loogle--active-p session)
    (with-selected-window (active-minibuffer-window)
      (with-current-buffer (nael-loogle--session-minibuffer session)
        (with-demoted-errors "Error refreshing the completion UI: %S"
          (run-hook-with-args-until-success 'nael-loogle-refresh-functions
                                            check))))))

(defun nael-loogle--cancel (session)
  "Cancel the debounce timer and the search in flight of SESSION."
  (when-let* ((timer (nael-loogle--session-timer session)))
    (cancel-timer timer))
  (when-let* ((cancel (nael-loogle--session-cancel session)))
    (ignore-errors (funcall cancel)))
  (setf (nael-loogle--session-timer session) nil
        (nael-loogle--session-cancel session) nil
        (nael-loogle--session-searching session) nil))

(defun nael-loogle--send (session query)
  "Search QUERY for SESSION, cancelling its previous search."
  (nael-loogle--cancel session)
  (setf (nael-loogle--session-searching session) query)
  (let* ((answered nil)
         (cancel
          (nael-loogle--in-origin session
            (nael-loogle-search
             query
             (lambda (result)
               (setq answered t)
               (when (equal (nael-loogle--session-searching session) query)
                 (setf (nael-loogle--session-result session) result
                       (nael-loogle--session-searching session) nil
                       (nael-loogle--session-cancel session) nil)
                 (nael-loogle--status session)
                 (nael-loogle--refresh session)))))))
    (unless answered
      (setf (nael-loogle--session-cancel session) cancel)))
  (nael-loogle--status session))

(defun nael-loogle--post-command (session)
  "Schedule the search of SESSION's input if it changed."
  (let ((input (minibuffer-contents-no-properties)))
    (unless (equal input (nael-loogle--session-input session))
      (setf (nael-loogle--session-input session) input)
      (when-let* ((timer (nael-loogle--session-timer session)))
        (cancel-timer timer)
        (setf (nael-loogle--session-timer session) nil))
      (cond
       ((let ((cached (nael-loogle--session-cached session input)))
          (when cached
            (setf (nael-loogle--session-result session) cached)
            t)))
       ((equal input (nael-loogle--session-searching session)))
       ((nael-loogle-query-ready-p input)
        (setf (nael-loogle--session-timer session)
              (run-with-timer
               (nael-loogle--in-origin session (nael-loogle-debounce-time))
               nil
               (lambda ()
                 (setf (nael-loogle--session-timer session) nil)
                 (when (and (nael-loogle--active-p session)
                            (equal input (nael-loogle--session-input
                                          session)))
                   (nael-loogle--send session input)))))))
      (nael-loogle--status session))))

(defun nael-loogle--restore-style ()
  "Make `nael-loogle-literal' the style of Loogle queries in this buffer.
The configurations that Orderless recommends clear
`completion-category-defaults', and Fido mode puts `flex' first in
each of its entries, which would filter the hits by the query.  An
entry of `completion-category-overrides' still wins."
  (unless (equal (assq 'nael-loogle completion-category-defaults)
                 nael-loogle--category-default)
    (setq-local completion-category-defaults
                (cons nael-loogle--category-default
                      (assq-delete-all 'nael-loogle
                                       (copy-sequence
                                        completion-category-defaults))))))

(defun nael-loogle--setup (session)
  "Set up the current minibuffer for SESSION."
  (setf (nael-loogle--session-minibuffer session) (current-buffer))
  (nael-loogle--restore-style)
  (add-hook 'post-command-hook
            (lambda () (nael-loogle--post-command session)) nil t)
  (nael-loogle--post-command session))

(defun nael-loogle--cleanup (session)
  "Release what SESSION holds once its minibuffer is exited."
  (nael-loogle--cancel session)
  (when-let* ((overlay (nael-loogle--session-overlay session)))
    (delete-overlay overlay)))

;;;;; Refreshing completion UIs

(defvar vertico--input)
(declare-function vertico--exhibit "ext:vertico")
(declare-function icomplete-exhibit "icomplete")
(declare-function icomplete-simple-completing-p "icomplete")
(defvar icomplete-mode)

(defun nael-loogle-refresh-vertico (check)
  "Refresh Vertico if it is active in this minibuffer.
If CHECK, only tell whether it is.  This is what Consult does."
  (when (and (boundp 'vertico--input) vertico--input
             (fboundp 'vertico--exhibit))
    (unless check
      (setq vertico--input t)
      (vertico--exhibit))
    t))

(defun nael-loogle-refresh-icomplete (check)
  "Refresh Icomplete or Fido if active in this minibuffer.
If CHECK, only tell whether it is."
  (when (and (bound-and-true-p icomplete-mode)
             (fboundp 'icomplete-exhibit)
             (fboundp 'icomplete-simple-completing-p)
             (icomplete-simple-completing-p))
    (unless check
      (setq completion-all-sorted-completions nil)
      (icomplete-exhibit))
    t))

(defun nael-loogle-refresh-completions-buffer (check)
  "Update the *Completions* buffer if it is visible.
If CHECK, only tell whether it is."
  (when (get-buffer-window "*Completions*" 0)
    (unless check
      (let ((completion-auto-help t))
        (minibuffer-completion-help)))
    t))

;;;;; Readers

(defun nael-loogle--interpret (session string)
  "Return (QUERY SELECTED) for STRING, returned by `completing-read'.
STRING is a hit of the last result of SESSION, one of its suggestions,
or a query."
  (let ((result (nael-loogle--session-result session)))
    ;; A suggestion is a query, like anything but a hit.
    (if (and result
             (seq-find (lambda (hit)
                         (equal (nael-loogle-hit-name hit) string))
                       (nael-loogle-result-hits result)))
        (list (nael-loogle-result-query result) string)
      (list string nil))))

(defun nael-loogle-completing-read (prompt &optional initial)
  "Read a Loogle query with PROMPT and INITIAL input, searching as it is typed.
Return (QUERY SELECTED), see `nael-loogle-read-function'.  Without
`nael-loogle-live', read the query as plain text."
  (let ((defaults (nael-loogle--defaults)))
    (if (not nael-loogle-live)
        (let ((query (read-string prompt initial 'nael-loogle-history
                                  defaults)))
          (when (string-empty-p (string-trim query))
            (user-error "Empty Loogle query"))
          (list (string-trim query) nil))
      (let ((session (nael-loogle--make-session
                      :origin (current-buffer)
                      :backend nael-loogle-backend)))
        (unwind-protect
            (let ((string
                   (minibuffer-with-setup-hook
                       (:append (lambda () (nael-loogle--setup session)))
                     (completing-read prompt (nael-loogle--table session)
                                      nil nil initial 'nael-loogle-history
                                      defaults))))
              (when (string-empty-p (string-trim string))
                (user-error "Empty Loogle query"))
              (nael-loogle--interpret session (string-trim string)))
          (nael-loogle--cleanup session))))))

;;;; The command

;;;###autoload
(defun nael-loogle (query &optional selected new-buffer)
  "Search Loogle for QUERY and show the results.
Interactively, read the query with `nael-loogle-read-function', which
shows the hits while the query is typed.  SELECTED is the name of a
hit to select in the results, or nil.

The results are shown by `nael-loogle-show-results', in the buffer of
results that is reused from search to search, or in the current one
if this is a buffer of results.  With a prefix argument (NEW-BUFFER
non-nil), they are shown in a new buffer, which is kept."
  (interactive (append (funcall nael-loogle-read-function "Loogle: ")
                       (list current-prefix-arg)))
  (nael-loogle--search-and-show query selected new-buffer nil))

(defun nael-loogle--search-and-show (query selected new-buffer no-cache
                                           &optional navigating)
  "Search QUERY and show its results, as for `nael-loogle'.
SELECTED and NEW-BUFFER are as there.  If NO-CACHE, ask Loogle again.
NAVIGATING is passed to `nael-loogle--show'."
  (let ((buffer (current-buffer))
        (answered nil))
    (nael-loogle-search
     query
     (lambda (result)
       (setq answered t)
       (with-current-buffer (if (buffer-live-p buffer) buffer
                              (current-buffer))
         (nael-loogle--show query result selected new-buffer navigating)))
     no-cache)
    (unless answered
      (message "Searching Loogle for %s…" query))))

;;;; The buffer of results

;; `nael-loogle-show-results' shows the hits of a query in a buffer in
;; `nael-loogle-mode', one line per hit: its name, its type (cut to the
;; window's width) and its module.  Each line carries the hit in the
;; text property `nael-loogle-hit'.  The buffer remembers the buffer
;; where the search started (its "origin"), where `x' inserts a name and
;; `I' adds an import, and the queries shown in it before, for `l' and
;; `r'.  With `nael-loogle-show-infoview', the info view shows the hit
;; at point; see "Info view sources" below.

(defcustom nael-loogle-group-by-module nil
  "Whether the buffer of Loogle results groups hits under their module.
Without grouping, hits are in Loogle's order and each line ends with
the hit's module."
  :type 'boolean
  :group 'nael-loogle)

(defcustom nael-loogle-show-infoview t
  "Whether buffers of Loogle results show the hit at point in the info view.
If non-nil, `nael-infoview-mode' is turned on in a new buffer of
results, and the following info view displayed; see
`nael-infoview-display'."
  :type 'boolean
  :group 'nael-loogle)

(defcustom nael-loogle-display-buffer-action nil
  "Action of `display-buffer' for buffers of Loogle results.
See `pop-to-buffer'."
  :type 'sexp
  :group 'nael-loogle)

(defcustom nael-loogle-name-width 40
  "Maximal width of the column of names in buffers of Loogle results.
Longer names push their type to the right."
  :type 'natnum
  :group 'nael-loogle)

(defcustom nael-loogle-docs-url
  "https://leanprover-community.github.io/mathlib4_docs/"
  "Base URL of the documentation generated by doc-gen4.
The page of a declaration is the module's path below it, with the
declaration's name as anchor; see `nael-loogle-browse-docs'."
  :type 'string
  :group 'nael-loogle)

(defface nael-loogle-name '((t :inherit font-lock-function-name-face))
  "Face of the names of Loogle hits."
  :group 'nael-loogle)

(defface nael-loogle-heading '((t :inherit bold))
  "Face of the module headings in buffers of Loogle results."
  :group 'nael-loogle)

(defvar-local nael-loogle--query nil
  "In a buffer of Loogle results, the query shown.")

(defvar-local nael-loogle--result nil
  "In a buffer of Loogle results, the result shown.")

(defvar-local nael-loogle--origin nil
  "In a buffer of Loogle results, the buffer where the search started.")

(defvar-local nael-loogle--back nil
  "In a buffer of Loogle results, the queries shown before, latest first.")

(defvar-local nael-loogle--forward nil
  "In a buffer of Loogle results, the queries left by `nael-loogle-back'.")

(defvar-local nael-loogle--reusable nil
  "Non-nil in the buffer of Loogle results that searches reuse.")

;;;;; Fontifying signatures

(declare-function nael-infoview-lean--fontify-lean "nael-infoview-lean")
(declare-function nael-eglot-eldoc-fontify "nael-eglot")

(defun nael-loogle--fontifier ()
  "Return a function that fontifies a string of Lean code, or nil."
  (cond ((fboundp 'nael-infoview-lean--fontify-lean)
         #'nael-infoview-lean--fontify-lean)
        ((fboundp 'nael-eglot-eldoc-fontify) #'nael-eglot-eldoc-fontify)))

(defun nael-loogle-fontify-signatures (signatures &optional keyword)
  "Return SIGNATURES, a list of strings, fontified as Lean code.
Each signature is the part of a declaration after its keyword, such
as \"(n : ℕ) : ℕ\" or \"Nat.succ (n : ℕ) : ℕ\".  All are fontified
in one parse, each as a whole declaration `KEYWORD SIGNATURE := sorry'
\(KEYWORD defaults to \"example\"), so that no signature affects the
fontification of another.  Without Nael's fontifier, return them as
they are."
  (if-let* (((consp signatures))
            (fontify (nael-loogle--fontifier)))
      (let* ((prefix (concat (or keyword "example") " "))
             (suffix " := sorry")
             (offsets nil)
             (pos 0)
             (code (mapconcat
                    (lambda (signature)
                      (let ((start (+ pos (length prefix))))
                        (push (cons start (+ start (length signature)))
                              offsets)
                        (setq pos (+ start (length signature)
                                     (length suffix) 1)))
                      (concat prefix signature suffix))
                    signatures "\n"))
             (fontified (condition-case nil (funcall fontify code)
                          (error nil))))
        (if (and (stringp fontified) (= (length fontified) (length code)))
            (mapcar (lambda (offset)
                      (substring fontified (car offset) (cdr offset)))
                    (nreverse offsets))
          signatures))
    signatures))

;;;;; Rendering

(defun nael-loogle--one-line (string)
  "Return STRING with its line breaks and indentation as single spaces."
  (replace-regexp-in-string "[ \t]*\n[ \t]*" " " string))

(defun nael-loogle--width ()
  "Return the width available for a line of results in the current buffer."
  (let ((window (or (get-buffer-window (current-buffer))
                    (selected-window))))
    (max 40 (1- (window-max-chars-per-line window)))))

(defun nael-loogle--insert-hit (hit type name-width indent module-p width)
  "Insert the line of HIT, whose type is TYPE, fontified and on one line.
The name is padded to NAME-WIDTH, the line starts with INDENT spaces
and, if MODULE-P, ends with the module, aligned to the right.  WIDTH
is the width of the line."
  (let* ((start (point))
         (name (nael-loogle-hit-name hit))
         (module (nael-loogle-hit-module hit))
         (module-width (if module-p (1+ (string-width module)) 0))
         (column (+ indent (max name-width (string-width name)) 2))
         (room (max 10 (- width column module-width 1))))
    (insert (make-string indent ?\s)
            (propertize name 'face 'nael-loogle-name))
    (insert (make-string (- column (current-column)) ?\s))
    (insert (propertize (truncate-string-to-width type room nil nil "…")
                        'help-echo (nael-loogle-hit-type hit)))
    (when module-p
      (insert (propertize " " 'display
                          `(space :align-to (- right ,module-width)))
              (propertize module 'face 'nael-loogle-module)))
    (insert "\n")
    (put-text-property start (point) 'nael-loogle-hit hit)))

(defun nael-loogle--insert-hits (hits)
  "Insert the lines of HITS, a vector, grouped by module if asked to.
See `nael-loogle-group-by-module'."
  (let* ((hits (append hits nil))
         (types (nael-loogle-fontify-signatures
                 (mapcar (lambda (hit)
                           (nael-loogle--one-line (nael-loogle-hit-type hit)))
                         hits)))
         (width (nael-loogle--width))
         (name-width (min nael-loogle-name-width
                          (apply #'max 0 (mapcar (lambda (hit)
                                                   (string-width
                                                    (nael-loogle-hit-name hit)))
                                                 hits)))))
    (if (not nael-loogle-group-by-module)
        (cl-loop for hit in hits for type in types
                 do (nael-loogle--insert-hit hit type name-width 0 t width))
      (let ((groups nil))
        ;; Modules in the order of their first hit.
        (cl-loop for hit in hits for type in types
                 for module = (nael-loogle-hit-module hit)
                 for group = (assoc module groups)
                 do (if group (push (cons hit type) (cdr group))
                      (push (list module (cons hit type)) groups)))
        (let ((first t))
          (dolist (group (nreverse groups))
            (unless first (insert "\n"))
            (setq first nil)
            (insert (propertize (car group) 'face 'nael-loogle-heading
                                'nael-loogle-heading (car group))
                    "\n")
            (dolist (entry (reverse (cdr group)))
              (nael-loogle--insert-hit (car entry) (cdr entry)
                                       (min name-width
                                            (- width 2))
                                       2 nil width))))))))

(defun nael-loogle--insert-error (result)
  "Insert the error of RESULT and buttons for its suggestions."
  (insert (propertize (nael-loogle-result-error result) 'face 'error) "\n")
  (when-let* ((suggestions (nael-loogle-result-suggestions result)))
    (insert "\nDid you mean:\n")
    (dolist (suggestion suggestions)
      (insert "  ")
      (insert-text-button suggestion
                          'action (lambda (_button)
                                    (nael-loogle--search-and-show
                                     suggestion nil nil nil))
                          'follow-link t
                          'help-echo (format "Search %s" suggestion))
      (insert "\n"))))

(defun nael-loogle--render (&optional selected)
  "Render the result of the current buffer of results.
Put point on the hit named SELECTED, or else on the first hit."
  (let ((inhibit-read-only t)
        (result nael-loogle--result))
    (erase-buffer)
    (cond
     ((nael-loogle-result-error result)
      (nael-loogle--insert-error result))
     ((zerop (length (nael-loogle-result-hits result)))
      (insert (propertize "No declarations found.\n"
                          'face 'nael-loogle-status)))
     (t (nael-loogle--insert-hits (nael-loogle-result-hits result))))
    (goto-char (point-min))
    (or (and selected (nael-loogle--goto-hit selected))
        (nael-loogle--goto-hit nil))))

(defun nael-loogle--goto-hit (name)
  "Move point to the name of the hit NAME, or the first hit if NAME is nil.
Return non-nil if there is such a hit."
  (let ((pos (point-min))
        (found nil))
    (while (and (not found) pos (< pos (point-max)))
      (let ((hit (get-text-property pos 'nael-loogle-hit)))
        (if (and hit (or (null name)
                         (equal (nael-loogle-hit-name hit) name)))
            (setq found pos)
          (setq pos (next-single-property-change pos 'nael-loogle-hit)))))
    (when found
      (goto-char found)
      (back-to-indentation)
      t)))

(defun nael-loogle--header-line ()
  "Return the header line of the current buffer of results."
  (let ((result nael-loogle--result))
    (concat
     "Loogle: " (or nael-loogle--query "")
     (cond
      ((null result) "")
      ((nael-loogle-result-error result)
       (propertize (concat "  —  " (nael-loogle-result-error result))
                   'face 'error))
      (t
       (let ((shown (length (nael-loogle-result-hits result)))
             (count (or (nael-loogle-result-count result)
                        (length (nael-loogle-result-hits result)))))
         (propertize
          (if (> count shown)
              (format "  —  %d of %d shown" shown count)
            (format "  —  %d declaration%s" count (if (= count 1) "" "s")))
          'face 'nael-loogle-status)))))))

(defun nael-loogle--buffer-name (query)
  "Return the name of a buffer of results of QUERY."
  (format "*nael-loogle: %s*" (truncate-string-to-width
                               (nael-loogle--one-line query) 40 nil nil "…")))

(defun nael-loogle--reusable-buffer ()
  "Return the buffer of results that searches reuse, creating it if needed."
  (or (seq-find (lambda (buffer)
                  (buffer-local-value 'nael-loogle--reusable buffer))
                (buffer-list))
      (with-current-buffer (generate-new-buffer "*nael-loogle*")
        (nael-loogle-mode)
        (setq nael-loogle--reusable t)
        (current-buffer))))

(declare-function nael-infoview-display "nael-infoview")
(defvar nael-infoview-mode)

(defun nael-loogle--show-infoview ()
  "Show the hit at point of the current buffer in the info view.
Turn on `nael-infoview-mode' and display the following view, if
`nael-loogle-show-infoview' and the info view is available."
  (when (and nael-loogle-show-infoview
             (require 'nael-infoview-lean nil t)
             (fboundp 'nael-infoview-display))
    (condition-case err
        (nael-infoview-display)
      (error (message "Cannot show the info view: %s"
                      (error-message-string err))))))

(defun nael-loogle-show-results (query result &optional selected new-buffer)
  "Show RESULT, that of the Loogle QUERY, in a buffer of results.
Put point on the hit named SELECTED, if any.  Called in a buffer of
results, show them there, as a new query of that buffer; otherwise in
the buffer that searches reuse, or in a new one if NEW-BUFFER.  The
current buffer is then the origin of the search, see `nael-loogle-mode'.
Return the buffer."
  (nael-loogle--show query result selected new-buffer nil))

(defun nael-loogle--show (query result selected new-buffer navigating)
  "Do the work of `nael-loogle-show-results', which see.
If NAVIGATING is nil, QUERY is a new query: the one shown before is
recorded for `nael-loogle-back'.  Otherwise this is going back or
forth in that history, which the caller maintains."
  (let* ((from (current-buffer))
         (in-results (derived-mode-p 'nael-loogle-mode))
         (origin (if in-results nael-loogle--origin from))
         (fresh nil)
         (buffer (cond (new-buffer
                        (setq fresh t)
                        (with-current-buffer (generate-new-buffer
                                              (nael-loogle--buffer-name query))
                          (nael-loogle-mode)
                          (current-buffer)))
                       (in-results from)
                       (t (let ((buffer (nael-loogle--reusable-buffer)))
                            (setq fresh (null (buffer-local-value
                                               'nael-loogle--query buffer)))
                            buffer)))))
    (with-current-buffer buffer
      (when (buffer-live-p origin)
        (setq nael-loogle--origin origin
              default-directory (buffer-local-value 'default-directory
                                                    origin)))
      (when (and (not navigating) nael-loogle--query
                 (not (equal query nael-loogle--query)))
        (push nael-loogle--query nael-loogle--back)
        (setq nael-loogle--forward nil))
      (setq nael-loogle--query query
            nael-loogle--result result)
      (let ((name (nael-loogle--buffer-name query)))
        (unless (string-prefix-p name (buffer-name))
          (rename-buffer name t)))
      (nael-loogle--render selected)
      (unless in-results
        (nael-loogle--scratch-attach origin))
      (with-demoted-errors "Cannot prepare Lean's view of the hits: %S"
        (nael-loogle--scratch-ensure))
      (dolist (window (get-buffer-window-list buffer nil t))
        (set-window-point window (point))))
    (unless (eq buffer from)
      (pop-to-buffer buffer nael-loogle-display-buffer-action))
    (with-current-buffer buffer
      (if (and fresh (eq (window-buffer) buffer))
          (nael-loogle--show-infoview)
        (nael-loogle--follow)))
    buffer))

(declare-function nael-infoview--post-command "nael-infoview")

(defun nael-loogle--follow ()
  "Have the info view follow point in the current buffer of results.
For moves that are not commands of this buffer, such as `next-error'."
  (when (and (bound-and-true-p nael-infoview-mode)
             (fboundp 'nael-infoview--post-command))
    (nael-infoview--post-command)))

;;;;; Navigation

(defun nael-loogle-hit-at (&optional pos)
  "Return the Loogle hit at POS (default: point), or nil."
  (get-text-property (or pos (point)) 'nael-loogle-hit))

(defun nael-loogle--hit-or-error ()
  "Return the hit at point, or signal a user error."
  (or (nael-loogle-hit-at)
      (and (> (point) (point-min)) (bolp)
           (nael-loogle-hit-at (1- (point))))
      (user-error "No Loogle hit here")))

(defun nael-loogle--move (n)
  "Move point to the name of the Nth next hit (previous if N < 0).
Return non-nil if there was one, else leave point where it was."
  (let ((pos (point))
        (step (if (< n 0) -1 1))
        (count (abs n))
        (moved t))
    (forward-line 0)
    (while (and moved (> count 0))
      (setq moved nil)
      (while (and (not moved) (zerop (forward-line step))
                  (not (and (= step 1) (eobp))))
        (when (nael-loogle-hit-at)
          (setq moved t)))
      (cl-decf count))
    (if moved
        (progn (back-to-indentation) t)
      (goto-char pos)
      nil)))

(defun nael-loogle-next (&optional n)
  "Move to the Nth next hit."
  (interactive "p" nael-loogle-mode)
  (unless (nael-loogle--move (or n 1))
    (user-error "No more Loogle hits")))

(defun nael-loogle-previous (&optional n)
  "Move to the Nth previous hit."
  (interactive "p" nael-loogle-mode)
  (unless (nael-loogle--move (- (or n 1)))
    (user-error "No previous Loogle hit")))

(defun nael-loogle--next-error (n &optional reset)
  "Move N hits forward, as `next-error-function'.
If RESET, start from the first hit."
  (if reset
      (progn
        (unless (nael-loogle--goto-hit nil)
          (user-error "No Loogle hits"))
        (when (> n 1)
          (unless (nael-loogle--move (1- n))
            (user-error "No more Loogle hits"))))
    (unless (nael-loogle--move n)
      (user-error (if (< n 0) "No previous Loogle hit" "No more Loogle hits"))))
  (let ((window (or (get-buffer-window (current-buffer))
                    (display-buffer (current-buffer)
                                    nael-loogle-display-buffer-action))))
    (when (windowp window)
      (set-window-point window (point))))
  (nael-loogle--follow))

;;;;; Acting on hits

(defun nael-loogle--origin-or-error ()
  "Return the live origin buffer of the current results, or signal."
  (if (buffer-live-p nael-loogle--origin)
      nael-loogle--origin
    (user-error "The buffer where this search started is gone")))

(defun nael-loogle-copy-name (hit)
  "Copy the name of HIT, the hit at point, to the kill ring."
  (interactive (list (nael-loogle--hit-or-error)) nael-loogle-mode)
  (kill-new (nael-loogle-hit-name hit))
  (message "Copied %s" (nael-loogle-hit-name hit)))

(defun nael-loogle-insert-name (hit)
  "Insert the name of HIT, the hit at point, in the buffer of the search.
It is inserted at point there, as seen in a window showing it."
  (interactive (list (nael-loogle--hit-or-error)) nael-loogle-mode)
  (let* ((origin (nael-loogle--origin-or-error))
         (window (get-buffer-window origin t))
         (name (nael-loogle-hit-name hit)))
    (if window
        (with-selected-window window (insert name))
      (with-current-buffer origin (insert name)))
    (message "Inserted %s in %s" name (buffer-name origin))))

(defconst nael-loogle--header-command-regexp
  (rx bol (or "module" "prelude"
              (seq (? (or "public" "private") (+ blank))
                   (? "meta" (+ blank))
                   "import"))
      symbol-end)
  "Regexp of the commands of a Lean file's header.")

(defun nael-loogle--skip-comments ()
  "Move point over whitespace and Lean comments, whatever the major mode.
Block comments `/- … -/' may be nested."
  (let ((moved t))
    (while moved
      (setq moved nil)
      (skip-chars-forward " \t\n\r\f")
      (cond
       ((looking-at "--")
        (forward-line 1)
        (setq moved t))
       ((looking-at "/-")
        (let ((depth 0) (done nil))
          (while (and (not done)
                      (re-search-forward "/-\\|-/" nil 'move))
            (if (equal (match-string 0) "/-")
                (cl-incf depth)
              (cl-decf depth)
              (when (zerop depth) (setq done t)))))
        (setq moved (not (eobp))))))))

(defun nael-loogle--header-end ()
  "Return the end of the header of the current Lean buffer.
That is the end of its last `module', `prelude' or `import' line, or
nil if there is none.  Leave point after the comments that follow it."
  (goto-char (point-min))
  (let ((end nil))
    (nael-loogle--skip-comments)
    (while (and (not (eobp)) (looking-at nael-loogle--header-command-regexp))
      (setq end (line-end-position))
      (forward-line 1)
      (nael-loogle--skip-comments))
    end))

(defun nael-loogle--imported-p (module)
  "Return non-nil if the header of the current buffer imports MODULE."
  (save-excursion
    (let ((end (or (nael-loogle--header-end) (point-min)))
          (found nil))
      (goto-char (point-min))
      (while (and (not found)
                  (re-search-forward
                   (rx bol (? (or "public" "private") (+ blank))
                       (? "meta" (+ blank)) "import" (+ blank)
                       (group (* nonl)))
                   end t))
        (when (member module (split-string (match-string 1)))
          (setq found t)))
      found)))

(defun nael-loogle-add-import (module &optional buffer)
  "Add `import MODULE' to the header of BUFFER (default: current buffer).
It goes after the last line of the header (`module', `prelude' or
`import'), or before the first command if there is none.  This is a
plain `import', also in files of the module system.  Do nothing if
MODULE is already imported.  Return non-nil if the import was added."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (save-restriction
        (widen)
        (unless (nael-loogle--imported-p module)
          (let ((end (nael-loogle--header-end)))
            (if end
                (progn (goto-char end)
                       (insert "\nimport " module))
              ;; No header: before the first command, after the
              ;; comments at the top.
              (goto-char (point-min))
              (nael-loogle--skip-comments)
              (forward-line 0)
              (insert "import " module "\n")))
          t)))))

(defun nael-loogle-import-module (hit)
  "Import the module of HIT, the hit at point, in the buffer of the search."
  (interactive (list (nael-loogle--hit-or-error)) nael-loogle-mode)
  (let ((origin (nael-loogle--origin-or-error))
        (module (nael-loogle-hit-module hit)))
    (if (nael-loogle-add-import module origin)
        (message "Added import %s to %s" module (buffer-name origin))
      (message "%s already imports %s" (buffer-name origin) module))))

(defun nael-loogle-docs-url (hit)
  "Return the URL of the doc-gen4 page of HIT, under `nael-loogle-docs-url'."
  (concat (file-name-as-directory nael-loogle-docs-url)
          (mapconcat #'url-hexify-string
                     (split-string (nael-loogle-hit-module hit) "\\.")
                     "/")
          ".html#" (url-hexify-string (nael-loogle-hit-name hit))))

(defun nael-loogle-browse-docs (hit)
  "Browse the documentation page of HIT, the hit at point.
See `nael-loogle-docs-url'."
  (interactive (list (nael-loogle--hit-or-error)) nael-loogle-mode)
  (browse-url (nael-loogle-docs-url hit)))

;;;;; Going to definitions

(defvar nael-loogle-goto-definition-functions
  (list #'nael-loogle-goto-source)
  "Functions that show the definition of a Loogle hit.
Each is called with the hit, in the buffer of results, and returns
non-nil if it handles it (it may do so asynchronously).  They are
tried in turn, until one does.")

(defcustom nael-loogle-source-path-command
  '("lake" "env" "printenv" "LEAN_SRC_PATH")
  "Command that prints the source path of a Lean project.
It runs in the project's root and prints directories separated by
`path-separator', relative to the root or absolute."
  :type '(repeat string)
  :group 'nael-loogle)

(defcustom nael-loogle-toolchain-prefix-command
  '("lake" "env" "lean" "--print-prefix")
  "Command that prints the prefix of the Lean toolchain.
The sources of `Init', `Std' and `Lean' are under its `src/lean'.  It
runs in the project's root."
  :type '(repeat string)
  :group 'nael-loogle)

(defcustom nael-loogle-command-timeout 10
  "Seconds to wait for `nael-loogle-source-path-command' and the like."
  :type 'number
  :group 'nael-loogle)

(defvar nael-loogle--source-paths (make-hash-table :test #'equal)
  "Source directories of Lean projects, by root directory.")

(defun nael-loogle--project-root (&optional directory)
  "Return the root of the Lean project of DIRECTORY, or nil.
DIRECTORY defaults to `default-directory'."
  (let ((directory (or directory default-directory)))
    (when-let* ((root (or (locate-dominating-file directory "lean-toolchain")
                          (locate-dominating-file directory "lakefile.lean")
                          (locate-dominating-file directory "lakefile.toml"))))
      (file-name-as-directory (expand-file-name root)))))

(defun nael-loogle--command-output (command directory)
  "Return the output of COMMAND run in DIRECTORY, trimmed, or nil.
Give up after `nael-loogle-command-timeout' seconds, or if COMMAND
fails."
  (let* ((default-directory directory)
         (buffer (generate-new-buffer " *nael-loogle-command*" t))
         (stderr (generate-new-buffer " *nael-loogle-stderr*" t))
         (process (condition-case nil
                      (make-process :name "nael-loogle-command"
                                    :buffer buffer :stderr stderr
                                    :command command :noquery t
                                    :connection-type 'pipe
                                    :sentinel #'ignore)
                    (error nil))))
    (unwind-protect
        (when process
          (let ((deadline (+ (float-time) nael-loogle-command-timeout)))
            (while (and (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.05))
            (if (process-live-p process)
                (progn (delete-process process) nil)
              (accept-process-output process 0)
              (when (eql (process-exit-status process) 0)
                (with-current-buffer buffer
                  (string-trim (buffer-string)))))))
      (when (and process (process-live-p process))
        (delete-process process))
      (when-let* ((process (get-buffer-process stderr)))
        (delete-process process))
      (kill-buffer buffer)
      (kill-buffer stderr))))

(defun nael-loogle-source-path (&optional directory)
  "Return the directories of Lean sources for the project of DIRECTORY.
They are those of `nael-loogle-source-path-command' and the sources of
the toolchain, see `nael-loogle-toolchain-prefix-command'.  The answer
is remembered per project root, unless it is empty."
  (let* ((directory (or directory default-directory))
         (root (or (nael-loogle--project-root directory)
                   (file-name-as-directory (expand-file-name directory)))))
    (or (gethash root nael-loogle--source-paths)
        (let* ((path (nael-loogle--command-output
                      nael-loogle-source-path-command root))
               (prefix (nael-loogle--command-output
                        nael-loogle-toolchain-prefix-command root))
               (dirs (delete-dups
                      (append
                       (mapcar (lambda (dir)
                                 (file-name-as-directory
                                  (expand-file-name dir root)))
                               (and path (split-string path path-separator
                                                       t "[ \t\n]+")))
                       (and prefix (not (string-empty-p prefix))
                            (list (file-name-as-directory
                                   (expand-file-name "src/lean" prefix))))))))
          (when dirs
            (puthash root dirs nael-loogle--source-paths))
          dirs))))

(defun nael-loogle--unquote (component)
  "Return COMPONENT, a component of a Lean name, without «»."
  (if (string-match "\\`«\\(.*\\)»\\'" component)
      (match-string 1 component)
    component))

(defun nael-loogle-module-file (module &optional directory)
  "Return the source file of MODULE, a Lean module name, or nil.
It is looked for in `nael-loogle-source-path' of DIRECTORY."
  (let ((relative (concat (mapconcat #'nael-loogle--unquote
                                     (split-string module "\\.")
                                     "/")
                          ".lean")))
    (seq-some (lambda (dir)
                (let ((file (expand-file-name relative dir)))
                  (and (file-readable-p file) file)))
              (nael-loogle-source-path directory))))

(defun nael-loogle--last-component (name)
  "Return the last component of the Lean NAME, without «»."
  (nael-loogle--unquote
   (if (string-match "\\(«[^»]*»\\|[^.]+\\)\\'" name)
       (match-string 1 name)
     name)))

(defun nael-loogle--declaration-regexp (prefix last)
  "Return a regexp of a declaration named LAST after PREFIX.
PREFIX is a regexp of what may come before LAST in the declared name."
  (rx-to-string
   `(seq bol (* blank)
         (* (or (seq "@[" (* (not "]")) "]" (* space))
                (seq (or "private" "protected" "noncomputable" "nonrec"
                         "partial" "unsafe" "public" "meta" "scoped"
                         "local")
                     (+ blank))))
         (or "theorem" "lemma" "def" "instance" "structure" "class"
             "inductive" "abbrev" "axiom" "opaque")
         (+ blank)
         (group (regexp ,prefix) (? "«") ,last (? "»"))
         (or (any space ":({[⦃") eol))
   t))

(defun nael-loogle--find-declaration (name)
  "Return the position of the declaration of NAME in the current buffer.
Look for a declaration of its full name, then of its last component
in any namespace, then for any occurrence of that component.  Return
nil if there is none."
  (let* ((last (nael-loogle--last-component name))
         (case-fold-search nil))
    (save-excursion
      (cl-loop
       for regexp in
       (list (nael-loogle--declaration-regexp
              (regexp-quote (string-remove-suffix last
                                                  (string-remove-suffix
                                                   "»" name)))
              (regexp-quote last))
             (nael-loogle--declaration-regexp
              "\\(?:[^[:space:]]*\\.\\)?" (regexp-quote last))
             (concat "\\(?:^\\|[^[:alnum:]_'.!?]\\)\\("
                     (regexp-quote last)
                     "\\)\\(?:[^[:alnum:]_'!?]\\|$\\)"))
       do (goto-char (point-min))
       when (re-search-forward regexp nil t)
       return (match-beginning 1)))))

(defun nael-loogle-goto-source (hit)
  "Visit the declaration of HIT in the source of its module.
The module's file is found with `nael-loogle-module-file'.  Return
non-nil if it is found."
  (message "Looking for the source of %s…" (nael-loogle-hit-module hit))
  (when-let* ((file (nael-loogle-module-file (nael-loogle-hit-module hit))))
    (message nil)
    (let ((buffer (find-file-noselect file)))
      (xref-push-marker-stack)
      (pop-to-buffer buffer)
      (when-let* ((pos (nael-loogle--find-declaration
                        (nael-loogle-hit-name hit))))
        (unless (<= (point-min) pos (point-max))
          (widen))
        (goto-char pos))
      t)))

(defun nael-loogle-goto-definition (hit)
  "Show the definition of HIT, the hit at point.
See `nael-loogle-goto-definition-functions'."
  (interactive (list (nael-loogle--hit-or-error)) nael-loogle-mode)
  (unless (run-hook-with-args-until-success
           'nael-loogle-goto-definition-functions hit)
    (user-error "Cannot find the source of %s (module %s)"
                (nael-loogle-hit-name hit) (nael-loogle-hit-module hit))))

;;;;; Searching again

(defun nael-loogle-search-again (query &optional selected)
  "Search QUERY and show its results in this buffer.
Interactively, read it with `nael-loogle-read-function', starting from
the query shown."
  (interactive (funcall nael-loogle-read-function "Loogle: "
                        nael-loogle--query)
               nael-loogle-mode)
  (nael-loogle--search-and-show query selected nil nil))

(defun nael-loogle--revert (&rest _)
  "Search the query of this buffer again, asking Loogle, not the cache.
Point stays on the same hit, if it is still there."
  (when nael-loogle--query
    (nael-loogle--search-and-show
     nael-loogle--query
     (when-let* ((hit (nael-loogle-hit-at)))
       (nael-loogle-hit-name hit))
     nil t t)))

(defun nael-loogle-back ()
  "Show the results of the query shown before this one."
  (interactive nil nael-loogle-mode)
  (unless nael-loogle--back
    (user-error "No earlier Loogle query"))
  (let ((query (pop nael-loogle--back)))
    (push nael-loogle--query nael-loogle--forward)
    (nael-loogle--search-and-show query nil nil nil t)))

(defun nael-loogle-forward ()
  "Show the results of the query left by `nael-loogle-back'."
  (interactive nil nael-loogle-mode)
  (unless nael-loogle--forward
    (user-error "No later Loogle query"))
  (let ((query (pop nael-loogle--forward)))
    (push nael-loogle--query nael-loogle--back)
    (nael-loogle--search-and-show query nil nil nil t)))

;;;;; The mode

(defvar-keymap nael-loogle-mode-map
  :doc "Keymap of `nael-loogle-mode'."
  :parent special-mode-map
  "n" #'nael-loogle-next
  "p" #'nael-loogle-previous
  "RET" #'nael-loogle-goto-definition
  "o" #'nael-loogle-browse-docs
  "w" #'nael-loogle-copy-name
  "x" #'nael-loogle-insert-name
  "I" #'nael-loogle-import-module
  "s" #'nael-loogle-search-again
  "l" #'nael-loogle-back
  "r" #'nael-loogle-forward)

(define-derived-mode nael-loogle-mode special-mode "Loogle"
  "Major mode of the results of Loogle searches.

Each line is a hit: a declaration, its type and its module.  With
`nael-loogle-show-infoview', the info view shows what Lean knows of
the hit at point.  `next-error' (\\[next-error]) steps through hits.
The buffer where the search started, its origin, is where
\\[nael-loogle-insert-name] inserts names and \\[nael-loogle-import-module] adds imports.

\\{nael-loogle-mode-map}"
  :group 'nael-loogle
  (setq-local truncate-lines t
              header-line-format '(:eval (nael-loogle--header-line))
              revert-buffer-function #'nael-loogle--revert
              next-error-function #'nael-loogle--next-error
              nael-infoview-location-function #'nael-loogle--location)
  (add-hook 'kill-buffer-hook #'nael-loogle--results-killed nil t)
  (buffer-disable-undo))

(defun nael-loogle--location ()
  "Return where the info view locates point: the start of the hit's name.
Elsewhere, return point.  See `nael-infoview-location-function'."
  (if (nael-loogle-hit-at)
      (save-excursion (back-to-indentation) (point))
    (point)))

;;;; The scratch document

;; The Lean server cannot be asked about a constant by name, only about
;; positions in open documents.  So that the info view can show what
;; Lean knows of a hit, Nael keeps a hidden document per project, which
;; the server elaborates like any file:
;;
;;   import Mathlib.Order.Basic      -- the header of the origin buffer
;;
;;   #check Nat.succ_le_iff           -- one line per hit
;;   #check Nat.succ_le_of_lt
;;
;; It is a buffer in `nael-mode' visiting ROOT/.lake/nael/Loogle.lean
;; (`nael-loogle-scratch-file'), never saved: nothing is written to
;; disk.  Its name starts with a space, which hides it; Eglot manages
;; it all the same, since it visits a file of a project that has a
;; server.  Requests about a hit go to the position of its name there,
;; through `nael-rpc', so any LSP client works.
;;
;; One document serves every buffer of results of a project.  Its
;; contents are a function of a header and of names: the output of
;; `#check NAME' under a header does not depend on the query that
;; found NAME.  A buffer of results is *served* by the document if the
;; header is that of its origin and every hit has its line.  A request
;; about a hit whose line is missing rewrites the body (not the header,
;; so that Lean does not import again) with the hits of the buffer
;; asking; only the buffers still served are told when the document's
;; diagnostics change, so two buffers never fight over it.
;;
;; The document is killed with the last buffer of results of its
;; project, or after `nael-loogle-scratch-idle-time' without use, and
;; made again when needed.

(defcustom nael-loogle-scratch-imports 'origin
  "What the scratch document of Loogle hits imports.
The info view shows what Lean says of a hit, from a hidden document
that checks each hit under these imports (see the section \"The
scratch document\" of nael-loogle.el):

`origin': the header of the buffer where the search started, so that
  names are shown as in that file; hits from modules it does not
  import are \"not imported here\";
`origin+hits': that header, plus an import of the module of every hit,
  so that every hit is known, at the price of importing again for each
  new search;
a list of module names: these modules, whatever the origin.

Takes effect at the next search."
  :type '(choice (const :tag "Header of the origin buffer" origin)
                 (const :tag "Origin header and hits' modules" origin+hits)
                 (repeat :tag "These modules" string))
  :group 'nael-loogle)

(defcustom nael-loogle-scratch-idle-time 600
  "Seconds after which an unused scratch document of Loogle hits is closed.
The language server elaborates the document in a worker process of its
own, which holds the imports of the origin file: for Mathlib, several
hundred megabytes.  It is also closed when the last buffer of results
of its project is killed.  If nil, only then."
  :type '(choice (const :tag "Only with the last buffer of results" nil)
                 (number :tag "Seconds"))
  :group 'nael-loogle)

(defcustom nael-loogle-scratch-file ".lake/nael/Loogle.lean"
  "File name of the scratch document of Loogle hits, relative to the root.
The document is never saved: the name only tells the language server
which project and configuration the document belongs to."
  :type 'string
  :group 'nael-loogle)

(defface nael-loogle-unavailable '((t :inherit shadow))
  "Face of Loogle hits that the origin buffer's imports do not know."
  :group 'nael-loogle)

(defvar nael-loogle--scratches (make-hash-table :test #'equal)
  "The live scratch documents, by project root.")

;; In buffers of results:

(defvar-local nael-loogle--scratch-root nil
  "In a buffer of results, the project root of its scratch document.
Nil if no language server managed the origin buffer.")

(defvar-local nael-loogle--scratch-base nil
  "In a buffer of results, the header of its origin buffer, a string.")

;; In scratch documents:

(defvar-local nael-loogle--scratch-header nil
  "In a scratch document, its header, as last written.")

(defvar-local nael-loogle--scratch-markers nil
  "In a scratch document, the markers of the hits' names, by name.")

(defvar-local nael-loogle--scratch-body nil
  "In a scratch document, a marker at the start of its body.")

(defvar-local nael-loogle--scratch-dirty nil
  "Non-nil in a scratch document changed since the server finished it.")

(defvar-local nael-loogle--scratch-failed nil
  "In a scratch document, the names that Lean does not know, by name.
The values are the error messages.")

(defvar-local nael-loogle--scratch-header-error nil
  "In a scratch document, the error of its header, if the server gave one.
For example, a module it imports does not exist.")

(defvar-local nael-loogle--scratch-timer nil
  "In a scratch document, the timer that closes it when unused.")

(defvar nael-prepare-infoview)
(defvar nael-mode-hook)
(defvar nael-semantic-highlighting)
(defvar nael-infoview-location-function)
(defvar lsp-managed-mode)
(declare-function nael-mode "nael")
(declare-function lsp-deferred "ext:lsp-mode")
(declare-function nael-progress-frontier "nael-progress")

;;;;; Headers and bodies

(defun nael-loogle-scratch-header (&optional buffer)
  "Return the header of the Lean BUFFER (default: current buffer), a string.
It runs from the start of the buffer, comments included, to the end of
its last `module', `prelude' or `import' command; it is empty if there
is none."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (save-restriction
        (widen)
        (if-let* ((end (nael-loogle--header-end)))
            (buffer-substring-no-properties (point-min) end)
          "")))))

(defun nael-loogle--scratch-header-for (base hits)
  "Return the header of a scratch document checking HITS.
BASE is the header of the origin buffer; see `nael-loogle-scratch-imports'."
  (pcase nael-loogle-scratch-imports
    ('origin+hits
     (with-temp-buffer
       (insert base)
       (let ((modules nil))
         (seq-doseq (hit hits)
           (let ((module (nael-loogle-hit-module hit)))
             (unless (or (member module modules)
                         (string-empty-p module)
                         (not (nael-loogle-checkable-p
                               (nael-loogle-hit-name hit)))
                         (nael-loogle--imported-p module))
               (push module modules))))
         (dolist (module (nreverse modules))
           (goto-char (point-max))
           (unless (or (bobp) (bolp)) (insert "\n"))
           (insert "import " module))
         (buffer-string))))
    ((and (pred consp) modules)
     (mapconcat (lambda (module) (concat "import " module)) modules "\n"))
    (_ base)))

(defun nael-loogle-checkable-p (name)
  "Return non-nil if NAME, a Loogle hit's name, can be referenced in Lean.
Private names (`_private.…'), and names with numeric or hygienic
components, cannot."
  (not (or (string-empty-p name)
           (string-prefix-p "_private." name)
           (string-match-p "\\(?:\\`\\|\\.\\)[0-9]+\\(?:\\.\\|\\'\\)" name)
           (string-match-p "_@\\|_hyg\\." name))))

(defun nael-loogle--scratch-write (header hits)
  "Make the current scratch document check HITS under HEADER.
The header is rewritten only if it changed, so that the server keeps
its imports; the body is replaced."
  (let ((inhibit-read-only t))
    (save-excursion
      (save-restriction
        (widen)
        (unless (and nael-loogle--scratch-body
                     (equal header nael-loogle--scratch-header))
          (erase-buffer)
          (insert header "\n\n")
          (if nael-loogle--scratch-body
              (set-marker nael-loogle--scratch-body (point))
            (setq nael-loogle--scratch-body (point-marker)))
          (setq nael-loogle--scratch-header header))
        (delete-region nael-loogle--scratch-body (point-max))
        (goto-char nael-loogle--scratch-body)
        (maphash (lambda (_ marker) (set-marker marker nil))
                 nael-loogle--scratch-markers)
        (clrhash nael-loogle--scratch-markers)
        (clrhash nael-loogle--scratch-failed)
        (setq nael-loogle--scratch-header-error nil)
        (seq-doseq (hit hits)
          (let ((name (nael-loogle-hit-name hit)))
            (unless (gethash name nael-loogle--scratch-markers)
              (if (nael-loogle-checkable-p name)
                  (progn
                    (insert "#check ")
                    (puthash name (point-marker) nael-loogle--scratch-markers)
                    (insert name "\n"))
                (insert "-- " name " (cannot be referenced)\n")))))))
    (setq nael-loogle--scratch-dirty t)
    (set-buffer-modified-p nil)))

(defun nael-loogle--scratch-serves-p (scratch hits header)
  "Return non-nil if SCRATCH checks every hit of HITS under HEADER."
  (with-current-buffer scratch
    (and (equal header nael-loogle--scratch-header)
         (seq-every-p (lambda (hit)
                        (let ((name (nael-loogle-hit-name hit)))
                          (or (not (nael-loogle-checkable-p name))
                              (gethash name nael-loogle--scratch-markers))))
                      hits))))

;;;;; Making and closing the document

(defun nael-loogle--scratch-p (&optional buffer)
  "Return non-nil if BUFFER (default: current buffer) is a scratch document."
  (and (buffer-local-value 'nael-loogle--scratch-markers
                           (or buffer (current-buffer)))
       t))

(defun nael-loogle--scratch-no-save ()
  "Pretend to save the scratch document; a `write-contents-functions' hook."
  (set-buffer-modified-p nil)
  t)

(defun nael-loogle--scratch-killed ()
  "Forget the scratch document of the current buffer, which is killed."
  (when nael-loogle--scratch-timer
    (cancel-timer nael-loogle--scratch-timer))
  (maphash (lambda (root buffer)
             (when (eq buffer (current-buffer))
               (remhash root nael-loogle--scratches)))
           nael-loogle--scratches))

(defun nael-loogle--connection (buffer)
  "Return the connection of the language server managing BUFFER, or nil."
  (with-current-buffer buffer
    (cdr (nael-rpc--context))))

(defun nael-loogle--scratch-create (root origin)
  "Make the scratch document of the project ROOT, or return nil.
ORIGIN is a buffer managed by a language server: the document is
managed by the same client, and by the same server, or not made."
  (let* ((file (expand-file-name nael-loogle-scratch-file root))
         (buffer (generate-new-buffer
                  (format " *nael-loogle-scratch %s*"
                          (abbreviate-file-name root))))
         (lsp (and (boundp 'lsp-managed-mode)
                   (buffer-local-value 'lsp-managed-mode origin))))
    (with-current-buffer buffer
      (setq default-directory root
            buffer-file-name file
            buffer-file-truename (abbreviate-file-name file))
      ;; The mode's hooks run below, once the buffer is set up, but not
      ;; the user's: they are for files the user edits.  The info view
      ;; and semantic highlighting are of no use here.
      (let ((nael-prepare-infoview nil))
        (delay-mode-hooks (nael-mode)))
      (setq nael-loogle--scratch-markers (make-hash-table :test #'equal)
            nael-loogle--scratch-failed (make-hash-table :test #'equal)
            buffer-offer-save nil
            buffer-auto-save-file-name nil)
      (setq-local nael-semantic-highlighting nil
                  create-lockfiles nil
                  make-backup-files nil
                  backup-inhibited t)
      (add-hook 'write-contents-functions #'nael-loogle--scratch-no-save nil t)
      (add-hook 'kill-buffer-hook #'nael-loogle--scratch-killed nil t)
      (let ((nael-mode-hook nil)
            (prog-mode-hook nil))
        ;; Runs `after-change-major-mode-hook', where Eglot starts
        ;; managing the buffer if a server runs for the project.
        (run-mode-hooks))
      (when (and lsp (fboundp 'lsp-deferred))
        (lsp-deferred))
      (set-buffer-modified-p nil))
    (if (or lsp
            (let ((connection (nael-loogle--connection buffer)))
              (and connection
                   (eq connection (nael-loogle--connection origin)))))
        (puthash root buffer nael-loogle--scratches)
      (kill-buffer buffer)
      nil)))

(defun nael-loogle--scratch-touch (scratch)
  "Note that SCRATCH is used: restart its idle timer."
  (with-current-buffer scratch
    (when nael-loogle--scratch-timer
      (cancel-timer nael-loogle--scratch-timer))
    (setq nael-loogle--scratch-timer
          (and nael-loogle-scratch-idle-time
               (run-with-timer nael-loogle-scratch-idle-time nil
                               (lambda ()
                                 (when (buffer-live-p scratch)
                                   (kill-buffer scratch))))))))

(defun nael-loogle--scratch-attach (origin)
  "Let the current buffer of results use a scratch document for ORIGIN.
That is if a language server manages ORIGIN, a buffer of a Lean
project.  Otherwise, the buffer has no scratch document."
  (setq nael-loogle--scratch-root nil
        nael-loogle--scratch-base nil)
  (when-let* (((buffer-live-p origin))
              ((with-current-buffer origin (nael-rpc-available-p)))
              (root (with-current-buffer origin
                      (nael-loogle--project-root))))
    (setq nael-loogle--scratch-root root
          nael-loogle--scratch-base (nael-loogle-scratch-header origin))))

(defun nael-loogle--scratch-origin (root)
  "Return a live buffer managed by a language server in the project ROOT."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (derived-mode-p 'nael-mode)
                     (not (nael-loogle--scratch-p))
                     (equal (nael-loogle--project-root) root)
                     (nael-rpc-available-p))))
            (let ((buffers (buffer-list)))
              (if (buffer-live-p nael-loogle--origin)
                  (cons nael-loogle--origin buffers)
                buffers))))

(defun nael-loogle-scratch (&optional name)
  "Return the scratch document of the current buffer of results, or nil.
Make it if needed, and bring it up to date with the buffer's hits: if
NAME is non-nil, so that it has the line of the hit NAME; otherwise so
that it serves every hit.  Return nil if the buffer has no scratch
document, see `nael-loogle--scratch-attach'."
  (when-let* ((root nael-loogle--scratch-root)
              (result nael-loogle--result)
              (hits (nael-loogle-result-hits result))
              ((> (length hits) 0))
              (scratch (or (let ((buffer (gethash root nael-loogle--scratches)))
                             (and (buffer-live-p buffer) buffer))
                           (when-let* ((origin (nael-loogle--scratch-origin
                                                root)))
                             (nael-loogle--scratch-create root origin)))))
    (let ((header (nael-loogle--scratch-header-for nael-loogle--scratch-base
                                                   hits)))
      (unless (if name
                  (with-current-buffer scratch
                    (and (equal header nael-loogle--scratch-header)
                         (or (not (nael-loogle-checkable-p name))
                             (gethash name nael-loogle--scratch-markers))))
                (nael-loogle--scratch-serves-p scratch hits header))
        (with-current-buffer scratch
          (nael-loogle--scratch-write header hits))
        (nael-loogle--dim-unavailable))
      (nael-loogle--scratch-touch scratch)
      scratch)))

(defun nael-loogle--scratch-ensure ()
  "Bring the scratch document of the current buffer of results up to date.
Done when results are shown, so that Lean starts elaborating them."
  (nael-loogle-scratch))

(defun nael-loogle-scratch-marker (hit)
  "Return the marker of the name of HIT in its scratch document, or nil.
HIT is a hit of the current buffer of results.  Nil if the buffer has
no scratch document, or HIT cannot be referenced."
  (let ((name (nael-loogle-hit-name hit)))
    (when-let* (((nael-loogle-checkable-p name))
                (scratch (nael-loogle-scratch name)))
      (gethash name (buffer-local-value 'nael-loogle--scratch-markers
                                        scratch)))))

(defun nael-loogle--served-buffers (scratch)
  "Return the live buffers of results that SCRATCH serves."
  (let ((root (cl-loop for root being the hash-keys of nael-loogle--scratches
                       using (hash-values buffer)
                       when (eq buffer scratch) return root)))
    (seq-filter
     (lambda (buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'nael-loogle-mode)
              root
              (equal nael-loogle--scratch-root root)
              nael-loogle--result
              (nael-loogle--scratch-serves-p
               scratch (nael-loogle-result-hits nael-loogle--result)
               (nael-loogle--scratch-header-for
                nael-loogle--scratch-base
                (nael-loogle-result-hits nael-loogle--result))))))
     (buffer-list))))

(defun nael-loogle--results-killed ()
  "Close the scratch document of this buffer if no other buffer uses it.
Meant for the `kill-buffer-hook' of buffers of results."
  (when-let* ((root nael-loogle--scratch-root)
              (scratch (gethash root nael-loogle--scratches))
              ((buffer-live-p scratch))
              ((not (seq-some
                     (lambda (buffer)
                       (and (not (eq buffer (current-buffer)))
                            (equal (buffer-local-value 'nael-loogle--scratch-root
                                                       buffer)
                                   root)))
                     (buffer-list)))))
    (kill-buffer scratch)))

;;;;; What Lean says

(defconst nael-loogle--unknown-regexp
  "unknown \\(?:identifier\\|constant\\)"
  "Regexp of Lean's errors about a name it does not know (case ignored).")

(defun nael-loogle--line-name-table (scratch)
  "Return a hash table of SCRATCH's checked names, by line from 0."
  (with-current-buffer scratch
    (let ((table (make-hash-table)))
      (save-restriction
        (widen)
        (maphash (lambda (name marker)
                   (puthash (1- (line-number-at-pos marker t)) name table))
                 nael-loogle--scratch-markers))
      table)))

(defun nael-loogle--scratch-published (buffer diagnostics)
  "Record the names of the scratch document BUFFER that Lean does not know.
DIAGNOSTICS are those the server published for it; see
`nael-rpc-publish-diagnostics-functions'.  Dim these hits in the
buffers of results it serves."
  (when (nael-loogle--scratch-p buffer)
    (let ((lines (nael-loogle--line-name-table buffer))
          (case-fold-search t))
      (with-current-buffer buffer
        (clrhash nael-loogle--scratch-failed)
        (setq nael-loogle--scratch-header-error nil)
        (let ((body-line (and nael-loogle--scratch-body
                              (1- (line-number-at-pos nael-loogle--scratch-body
                                                      t)))))
          (seq-doseq (diagnostic diagnostics)
            (let* ((line (plist-get (plist-get (plist-get diagnostic :range)
                                               :start)
                                    :line))
                   (name (and line (gethash line lines)))
                   (message (plist-get diagnostic :message))
                   (error (and (eql (plist-get diagnostic :severity) 1)
                               (stringp message))))
              (cond
               ((and error body-line line (< line body-line))
                (unless nael-loogle--scratch-header-error
                  (setq nael-loogle--scratch-header-error
                        (car (split-string message "\n")))))
               ((and error name
                     (string-match-p nael-loogle--unknown-regexp message))
                (puthash name message nael-loogle--scratch-failed))))))))
    (dolist (results (nael-loogle--served-buffers buffer))
      (with-current-buffer results
        (nael-loogle--dim-unavailable)))))

(add-hook 'nael-rpc-publish-diagnostics-functions
          #'nael-loogle--scratch-published)

(defun nael-loogle--dim-unavailable ()
  "Dim the hits of the current buffer of results that Lean does not know."
  (remove-overlays (point-min) (point-max) 'nael-loogle-unavailable t)
  (when-let* ((root nael-loogle--scratch-root)
              (scratch (gethash root nael-loogle--scratches))
              ((buffer-live-p scratch))
              (failed (buffer-local-value 'nael-loogle--scratch-failed
                                          scratch))
              ((> (hash-table-count failed) 0)))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((hit (nael-loogle-hit-at))
                    ((gethash (nael-loogle-hit-name hit) failed)))
          (let ((overlay (make-overlay (line-beginning-position)
                                       (line-end-position))))
            (overlay-put overlay 'nael-loogle-unavailable t)
            (overlay-put overlay 'face 'nael-loogle-unavailable)
            (overlay-put overlay 'priority 10)))
        (forward-line 1)))))

(defun nael-loogle--scratch-progressed (buffer)
  "Note that the server finished the scratch document BUFFER, if it did.
Meant for `nael-progress-functions'."
  (when (and (nael-loogle--scratch-p buffer)
             (fboundp 'nael-progress-frontier))
    (with-current-buffer buffer
      (when (eql (nael-progress-frontier) (point-max))
        (setq nael-loogle--scratch-dirty nil)))))

(add-hook 'nael-progress-functions #'nael-loogle--scratch-progressed)

(defun nael-loogle--scratch-changed (buffer)
  "Refresh the info view of the buffers of results that BUFFER serves.
Meant for `nael-rpc-diagnostics-functions'."
  (when (and (nael-loogle--scratch-p buffer)
             (fboundp 'nael-infoview-refresh-source))
    (dolist (results (nael-loogle--served-buffers buffer))
      (dolist (source '(loogle-signature loogle-doc loogle-module))
        (nael-infoview-refresh-source results source)))))

(add-hook 'nael-rpc-diagnostics-functions #'nael-loogle--scratch-changed)

(defun nael-loogle--elaborated-p (marker)
  "Return non-nil if the server has elaborated the line of MARKER."
  (with-current-buffer (marker-buffer marker)
    (and (not nael-loogle--scratch-dirty)
         (fboundp 'nael-progress-frontier)
         (when-let* ((frontier (nael-progress-frontier)))
           (> frontier (save-excursion (goto-char marker)
                                       (line-end-position)))))))

(defun nael-loogle-hit-status (hit)
  "Return what Lean says of HIT, a hit of the current buffer of results.
The value is `known' if its `#check' succeeded, `unknown' if Lean does
not know the name (its module is not imported), `header-error' if the
imports of the document failed, `elaborating' if the
server has not checked it yet, or nil if there is no language server
or HIT cannot be referenced."
  (when-let* ((marker (nael-loogle-scratch-marker hit))
              (scratch (marker-buffer marker)))
    (cond ((buffer-local-value 'nael-loogle--scratch-header-error scratch)
           'header-error)
          ((gethash (nael-loogle-hit-name hit)
                    (buffer-local-value 'nael-loogle--scratch-failed scratch))
           'unknown)
          ((nael-loogle--elaborated-p marker) 'known)
          (t 'elaborating))))

;;;;; Going to the definition

(defun nael-loogle--first-location (locations)
  "Return the first of LOCATIONS as (FILE . POSITION), or nil.
LOCATIONS is a Location, or a sequence of Locations or LocationLinks,
as `textDocument/definition' answers."
  (let ((location (cond ((vectorp locations)
                         (and (> (length locations) 0) (aref locations 0)))
                        ((and (consp locations) (keywordp (car locations)))
                         locations))))
    (when-let* ((uri (or (plist-get location :uri)
                         (plist-get location :targetUri)))
                (range (or (plist-get location :range)
                           (plist-get location :targetSelectionRange)))
                (file (nael-rpc-uri-to-file uri)))
      (cons file (plist-get range :start)))))

(defun nael-loogle--goto-lsp-position (position)
  "Move point to POSITION, an LSP Position (UTF-16 characters)."
  (goto-char (point-min))
  (forward-line (or (plist-get position :line) 0))
  (let ((units (or (plist-get position :character) 0)))
    (while (and (> units 0) (not (eolp)))
      (setq units (- units (if (> (char-after) #xFFFF) 2 1)))
      (forward-char 1))))

(defun nael-loogle-goto-lsp-definition (hit)
  "Visit the definition of HIT that the language server gives.
Ask for the definition of its name in the scratch document.  Return
nil if HIT has no line there (other functions of
`nael-loogle-goto-definition-functions' are tried), else t: the answer
is awaited, and if the server has none, `nael-loogle-goto-source' is
tried."
  (when-let* ((marker (nael-loogle-scratch-marker hit))
              (scratch (marker-buffer marker))
              ((with-current-buffer scratch (nael-rpc-available-p))))
    (let ((results (current-buffer))
          (from (point-marker)))
      (message "Asking Lean for the definition of %s…" (nael-loogle-hit-name hit))
      (with-current-buffer scratch
        (save-excursion
          (goto-char marker)
          (nael-rpc-lsp-request
           "textDocument/definition" #'identity
           (lambda (status locations)
             (if-let* (((eq status 'ok))
                       (location (nael-loogle--first-location locations)))
                 (let ((buffer (find-file-noselect (car location))))
                   (message nil)
                   (xref-push-marker-stack from)
                   (pop-to-buffer buffer)
                   (unless (<= (point-min) (point) (point-max)) (widen))
                   (nael-loogle--goto-lsp-position (cdr location)))
               (unless (and (buffer-live-p results)
                            (with-current-buffer results
                              (nael-loogle-goto-source hit)))
                 (message "Cannot find the source of %s"
                          (nael-loogle-hit-name hit))))))))
      t)))

(add-hook 'nael-loogle-goto-definition-functions
          #'nael-loogle-goto-lsp-definition)

;;;; Info view sources

;; Buffers of results are source buffers of the info view (see
;; `nael-infoview-sources-alist'): the following view shows the hit at
;; point.  The sources:
;;
;; - `loogle-signature': what Lean says of the hit, the output of its
;;   `#check' in the scratch document, with interactive expressions; a
;;   note says when the name is not imported or not checked yet, and
;;   the section is hidden without language server;
;; - `loogle-type': the name and type that Loogle gives, shown while
;;   `loogle-signature' has nothing;
;; - `loogle-doc': the hover of the name in the scratch document, or
;;   else Loogle's docstring, as rendered markdown;
;; - `loogle-module': the module, whether Lean knows the hit, and the
;;   keys that act on it.
;;
;; The requests of `loogle-type' and `loogle-module' answer at once.
;; The sources are registered when the info view is loaded, which this
;; file does not force.

(declare-function nael-infoview-define-source "nael-infoview")
(declare-function nael-infoview-lean--format-markup "nael-infoview-lean")
(declare-function nael-infoview-lean-format-hover "nael-infoview-lean")
(declare-function nael-infoview-lean--hover-empty-p "nael-infoview-lean")
(declare-function nael-infoview-lean--line-range "nael-infoview-lean")
(declare-function nael-infoview-lean--insert-message "nael-infoview-lean")
(declare-function nael-infoview-lean--insert-diagnostic "nael-infoview-lean")
(declare-function nael-infoview-lean-diagnostic-on-line-p "nael-infoview-lean")
(declare-function nael-infoview-lean--key "nael-infoview-lean")
(declare-function nael-infoview-refresh-source "nael-infoview")
(declare-function nael-infoview-lean--hover-markdown-mode "nael-infoview-lean")
(defvar nael-infoview-sources-alist)

(defconst nael-loogle-infoview-sources
  '(loogle-signature loogle-type loogle-doc loogle-module)
  "The info-view sources of buffers of Loogle results.")

(defun nael-loogle--request-hit (done)
  "Answer DONE with the hit at point, or nil; a source's `:request'."
  (funcall done 'ok (nael-loogle-hit-at))
  nil)

(defun nael-loogle--hit-key (hit)
  "Return what identifies the rendering of HIT, a source's `:key'."
  (and hit (list (nael-loogle-hit-name hit) (nael-loogle-hit-module hit))))

(defun nael-loogle--render-type (hit)
  "Return the name and type of HIT, fontified, or nil if HIT is nil."
  (when hit
    (let ((name (nael-loogle-hit-name hit)))
      (concat (propertize name 'face 'nael-loogle-name)
              " "
              (car (nael-loogle-fontify-signatures
                    (list (nael-loogle-hit-type hit))))))))

(defun nael-loogle--doc-from-loogle (hit done)
  "Answer DONE with the docstring of HIT as Loogle gives it.
The payload is (:name NAME :doc MARKDOWN), or nil without HIT."
  (funcall done 'ok (and hit (list :name (nael-loogle-hit-name hit)
                                   :doc (nael-loogle-hit-doc hit)))))

(defun nael-loogle--in-scratch (hit function)
  "Call FUNCTION at the name of HIT in its scratch document, or return nil.
HIT is a hit of the current buffer of results.  Return FUNCTION's
value, or nil without calling it if HIT has no line there or no
language server manages the document."
  (when-let* ((marker (and hit (nael-loogle-scratch-marker hit)))
              (scratch (marker-buffer marker)))
    (with-current-buffer scratch
      (when (nael-rpc-available-p)
        (save-excursion
          (goto-char marker)
          (list (funcall function)))))))

(defun nael-loogle--request-doc (done)
  "Request the docstring of the hit at point, then call DONE.
A source's `:request'.  Ask the language server for the hover of the
hit's name in the scratch document; if it has nothing, or there is no
server, answer with Loogle's docstring.  The payload is (:name NAME
:hover HOVER) or (:name NAME :doc MARKDOWN)."
  (let ((hit (nael-loogle-hit-at)))
    (car (or (nael-loogle--in-scratch
              hit
              (lambda ()
                (if (nael-rpc-lsp-supports-p "textDocument/hover")
                    (nael-rpc-lsp-request
                     "textDocument/hover" #'identity
                     (lambda (status hover)
                       (if (and (eq status 'ok) (consp hover)
                                (fboundp 'nael-infoview-lean--hover-empty-p)
                                (not (nael-infoview-lean--hover-empty-p
                                      (plist-get hover :contents))))
                           (funcall done 'ok
                                    (list :name (nael-loogle-hit-name hit)
                                          :hover hover))
                         (nael-loogle--doc-from-loogle hit done))))
                  (nael-loogle--doc-from-loogle hit done)
                  nil)))
             (progn (nael-loogle--doc-from-loogle hit done)
                    (list nil))))))

(defun nael-loogle--signature-state (result hit marker)
  "Return the state of the signature of HIT, from RESULT.
RESULT is the `nael-rpc-result' of `getInteractiveDiagnostics' on the
line of MARKER, HIT's name in its scratch document.  The state is
`shown' if there are diagnostics to show, `unknown' if Lean does not
know the name, `header-error' if the imports failed, `elaborating' if
it has not checked it yet, or nil."
  (let* ((line (plist-get (plist-get (nael-rpc-result-params result) :position)
                          :line))
         (case-fold-search t)
         (diagnostics (seq-filter
                       (lambda (diagnostic)
                         (nael-infoview-lean-diagnostic-on-line-p
                          diagnostic line))
                       (nael-rpc-result-value result))))
    (cond ((buffer-local-value 'nael-loogle--scratch-header-error
                               (marker-buffer marker))
           'header-error)
          ((gethash (nael-loogle-hit-name hit)
                    (buffer-local-value 'nael-loogle--scratch-failed
                                        (marker-buffer marker)))
           'unknown)
          (diagnostics 'shown)
          ((not (nael-loogle--elaborated-p marker)) 'elaborating))))

(defun nael-loogle--request-signature (done)
  "Request what Lean says of the hit at point, then call DONE.
A source's `:request': the interactive diagnostics of the hit's line
in the scratch document, that is the output of its `#check'.  The
payload is (:result RESULT :state STATE :module MODULE), STATE being
as for `nael-loogle--signature-state', or nil without a language
server."
  (let ((hit (nael-loogle-hit-at)))
    (car (or (nael-loogle--in-scratch
              hit
              (lambda ()
                (let ((marker (point-marker)))
                  (nael-rpc-call
                   "Lean.Widget.getInteractiveDiagnostics"
                   #'nael-infoview-lean--line-range
                   (lambda (status result)
                     (if (not (eq status 'ok))
                         (funcall done status result)
                       (funcall done 'ok
                                (list :result result
                                      :header-error
                                      (buffer-local-value
                                       'nael-loogle--scratch-header-error
                                       (marker-buffer marker))
                                      :state (nael-loogle--signature-state
                                              result hit marker)
                                      :module (nael-loogle-hit-module
                                               hit)))))))))
             (progn (funcall done 'ok nil)
                    (list nil))))))

(defun nael-loogle--render-signature (payload)
  "Return the `#check' output of PAYLOAD, rendered, or nil.
The information that `#check' prints is shown as it is; other
messages (errors, warnings) with their position and severity."
  (when (eq (plist-get payload :state) 'shown)
    (let* ((result (plist-get payload :result))
           (line (plist-get (plist-get (nael-rpc-result-params result)
                                       :position)
                            :line))
           (diagnostics (seq-filter
                         (lambda (diagnostic)
                           (nael-infoview-lean-diagnostic-on-line-p
                            diagnostic line))
                         (nael-rpc-result-value result))))
      (with-temp-buffer
        (let ((first t))
          (seq-doseq (diagnostic diagnostics)
            (unless first (insert "\n\n"))
            (setq first nil)
            (if (eql (plist-get diagnostic :severity) 3)
                (let ((beg (point)))
                  (nael-infoview-lean--insert-message
                   (plist-get diagnostic :message))
                  (put-text-property beg (point) 'nael-infoview-lean-diagnostic
                                     diagnostic))
              (nael-infoview-lean--insert-diagnostic diagnostic))))
        (put-text-property (point-min) (point-max)
                           'nael-infoview-lean-result result)
        (string-trim-right (buffer-string))))))

(defun nael-loogle--describe-signature (payload)
  "Return the note of a Signature section without output, from PAYLOAD.
Nil, which hides the section, without a language server."
  (pcase (plist-get payload :state)
    ('unknown (format "not imported here: %s" (plist-get payload :module)))
    ('header-error (format "imports failed: %s"
                           (plist-get payload :header-error)))
    ('elaborating "elaborating…")
    (_ (and payload "no output"))))

(defun nael-loogle--signature-key (payload)
  "Return what identifies the rendering of PAYLOAD, a source's `:key'."
  (when-let* ((result (plist-get payload :result)))
    (cons (plist-get payload :state) (nael-infoview-lean--key result))))

(defun nael-loogle--release-signature (payload)
  "Release the RPC references of PAYLOAD."
  (when-let* ((result (plist-get payload :result)))
    (nael-rpc-dispose result)))

(defun nael-loogle--retain-signature (payload)
  "Add an owner to the RPC references of PAYLOAD; return PAYLOAD."
  (when-let* ((result (plist-get payload :result)))
    (nael-rpc-retain result))
  payload)

(defun nael-loogle--request-module (done)
  "Answer DONE with the hit at point and what Lean says of it.
A source's `:request'.  The payload is (:hit HIT :status STATUS), see
`nael-loogle-hit-status', or nil if there is no hit here."
  (let ((hit (nael-loogle-hit-at)))
    (funcall done 'ok (and hit (list :hit hit
                                     :status (nael-loogle-hit-status hit))))
    nil))

(defun nael-loogle--render-markdown (markdown)
  "Return MARKDOWN rendered as the info view renders hover."
  (string-trim-right
   (if (fboundp 'nael-infoview-lean--format-markup)
       (nael-infoview-lean--format-markup
        markdown (nael-infoview-lean--hover-markdown-mode))
     markdown)))

(defun nael-loogle--render-doc (payload)
  "Return the docstring of PAYLOAD, rendered, or nil if there is none.
PAYLOAD is as `nael-loogle--request-doc' answers."
  (if-let* ((hover (plist-get payload :hover)))
      (nael-infoview-lean-format-hover (plist-get hover :contents))
    (when-let* ((doc (plist-get payload :doc))
                ((not (string-blank-p doc))))
      (nael-loogle--render-markdown doc))))

(defun nael-loogle--doc-key (payload)
  "Return what identifies the rendering of PAYLOAD, a source's `:key'."
  (and payload (list (plist-get payload :name)
                     (or (plist-get (plist-get payload :hover) :contents)
                         (plist-get payload :doc)))))

(defun nael-loogle--module-key (payload)
  "Return what identifies the rendering of PAYLOAD, a source's `:key'."
  (and payload (cons (plist-get payload :status)
                     (nael-loogle--hit-key (plist-get payload :hit)))))

(defun nael-loogle--render-module (payload)
  "Return the module of PAYLOAD's hit, its status and keys, or nil.
PAYLOAD is as `nael-loogle--request-module' answers."
  (when-let* ((hit (plist-get payload :hit)))
    (concat
     (nael-loogle-hit-module hit)
     (pcase (plist-get payload :status)
       ('unknown
        (propertize
         (substitute-command-keys
          "  (not imported here: \\<nael-loogle-mode-map>\\[nael-loogle-import-module] to add)")
         'face 'warning))
       ('elaborating (propertize "  (Lean: elaborating…)"
                                 'face 'nael-infoview-note))
       ('header-error (propertize "  (Lean: the imports failed)"
                                  'face 'warning))
       (_ ""))
     "\n"
     (propertize
      (substitute-command-keys
       "\\<nael-loogle-mode-map>\\[nael-loogle-goto-definition] source  \
\\[nael-loogle-browse-docs] docs  \\[nael-loogle-copy-name] copy  \
\\[nael-loogle-insert-name] insert  \\[nael-loogle-import-module] import")
      'face 'nael-infoview-note))))

(defun nael-loogle--define-sources ()
  "Register the info-view sources of buffers of Loogle results."
  (nael-infoview-define-source
   'loogle-signature
   :title "Signature"
   :order 10
   :delay 0
   :request #'nael-loogle--request-signature
   :render #'nael-loogle--render-signature
   :key #'nael-loogle--signature-key
   :release #'nael-loogle--release-signature
   :retain #'nael-loogle--retain-signature
   :describe-empty #'nael-loogle--describe-signature
   ;; A note says why there is no signature; without language server,
   ;; there is no note and no section.
   :empty-policy 'placeholder)
  (nael-infoview-define-source
   'loogle-type
   :title "Type"
   :order 15
   :delay 0
   :request #'nael-loogle--request-hit
   :render #'nael-loogle--render-type
   :key #'nael-loogle--hit-key
   :empty-policy 'hide
   :suppress-when '(loogle-signature))
  (nael-infoview-define-source
   'loogle-doc
   :title "Documentation"
   :order 20
   :delay 0
   :request #'nael-loogle--request-doc
   :render #'nael-loogle--render-doc
   :key #'nael-loogle--doc-key
   :empty-policy 'hide)
  (nael-infoview-define-source
   'loogle-module
   :title "Module"
   :order 30
   :delay 0
   :request #'nael-loogle--request-module
   :render #'nael-loogle--render-module
   :key #'nael-loogle--module-key
   :empty-policy 'hide)
  (unless (assq 'nael-loogle-mode nael-infoview-sources-alist)
    (add-to-list 'nael-infoview-sources-alist
                 (cons 'nael-loogle-mode nael-loogle-infoview-sources)
                 t)))

(with-eval-after-load 'nael-infoview
  (nael-loogle--define-sources))

(provide 'nael-loogle)
;;; nael-loogle.el ends here
