;;; elph-loogle.el --- Search Lean declarations with Loogle  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Loogle (https://github.com/nomeata/loogle) searches the declarations
;; of Lean libraries by constants, name substrings, subexpression
;; patterns and conclusion patterns.  This file queries it, either
;; through the web service at `elph-loogle-url' or (see `local' in
;; `elph-loogle-backend') through a local Loogle process.
;;
;; This file is organized as:
;;
;; - Results: the normalized form of Loogle's answers, and accessors.
;; - Backends: a registry of functions that send one query.
;; - The web backend, over `url-retrieve'.
;; - The local backend, and `elph-loogle-setup-local', which builds a
;;   Loogle for a project's Lean version and makes the project use it.
;; - The search core: a cache, and the sharing of identical requests.
;; - Queries: the check that a query is worth sending.
;; - Reading a query: the minibuffer, with hits shown while typing.
;; - The command `elph-loogle'.
;; - The buffer of results, in `elph-loogle-mode'.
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
(require 'elph-rpc)

(defgroup elph-loogle nil
  "Search Lean declarations with Loogle."
  :group 'elph
  :prefix "elph-loogle-")

(defcustom elph-loogle-backend 'web
  "How ELPH queries Loogle.

`web': the web service at `elph-loogle-url'.  Queries, and nothing
  else, are sent there; the public service is run by the Lean FRO and
  searches Mathlib.
`local': a Loogle process run in the project, which searches what
  the project's root module imports."
  :type '(choice (const :tag "Web service" web)
                 (const :tag "Local process" local)
                 (symbol :tag "Other backend"))
  :safe #'symbolp
  :group 'elph-loogle)

(defcustom elph-loogle-url "https://loogle.lean-lang.org/json"
  "URL of the JSON endpoint of the Loogle web service.
The query is sent as the parameter `q'.  Change this to use a
self-hosted instance (Loogle's `server.py')."
  :type 'string
  :group 'elph-loogle)

(defcustom elph-loogle-min-input 3
  "Minimum length of a query that is sent while typing."
  :type 'natnum
  :group 'elph-loogle)

(defcustom elph-loogle-debounce nil
  "Seconds of rest in typing before the query is sent.
If nil, use the default of the backend: 0.4 s for the web service and
0.1 s for a local process."
  :type '(choice (const :tag "Backend's default" nil) number)
  :group 'elph-loogle)

(defcustom elph-loogle-live t
  "Whether to search while the query is typed.
If nil, the query is read as plain text, and searched once accepted."
  :type 'boolean
  :group 'elph-loogle)

(defcustom elph-loogle-cache-size 64
  "Number of query results that are remembered."
  :type 'natnum
  :group 'elph-loogle)

;;;; Results

(defun elph-loogle--value (value)
  "Return VALUE, with JSON null and false as nil."
  (unless (memq value '(:null :false)) value))

(defun elph-loogle--string (value)
  "Return VALUE if it is a string, else nil."
  (and (stringp value) value))

(defun elph-loogle--normalize-hit (hit)
  "Return the JSON object HIT, a plist, as a normalized hit."
  (let ((type (elph-loogle--string (plist-get hit :type))))
    (list :name (or (elph-loogle--string (plist-get hit :name)) "")
          :type (if type (string-trim type) "")
          :module (or (elph-loogle--string (plist-get hit :module)) "")
          :doc (elph-loogle--string
                (elph-loogle--value (plist-get hit :doc))))))

(defun elph-loogle-normalize (query json)
  "Return the result of QUERY from JSON, Loogle's answer as a plist.
Missing or ill-typed fields are tolerated: an answer that is not an
object at all becomes a failure."
  (if (not (and (listp json) (keywordp (car-safe json))))
      (elph-loogle-failure query "Invalid answer from Loogle")
    (let ((error (elph-loogle--value (plist-get json :error)))
          (hits (elph-loogle--value (plist-get json :hits)))
          (count (elph-loogle--value (plist-get json :count)))
          (header (elph-loogle--string (plist-get json :header)))
          (suggestions (elph-loogle--value (plist-get json :suggestions))))
      (setq hits (if (sequencep hits)
                     (vconcat (seq-map #'elph-loogle--normalize-hit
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

(defun elph-loogle-failure (query message)
  "Return a result of QUERY for a transport failure described by MESSAGE."
  (list :query query :hits [] :count 0 :header nil :error message
        :suggestions nil :failure t))

(defun elph-loogle-result-query (result)
  "Return the query of RESULT."
  (plist-get result :query))
(defun elph-loogle-result-hits (result)
  "Return the vector of hits of RESULT."
  (plist-get result :hits))
(defun elph-loogle-result-count (result)
  "Return the total number of matches of RESULT."
  (plist-get result :count))
(defun elph-loogle-result-header (result)
  "Return Loogle's description of the search of RESULT, or nil."
  (plist-get result :header))
(defun elph-loogle-result-error (result)
  "Return the error message of RESULT, or nil if it succeeded."
  (plist-get result :error))
(defun elph-loogle-result-suggestions (result)
  "Return the list of queries that Loogle suggests instead of RESULT's."
  (plist-get result :suggestions))
(defun elph-loogle-result-failure-p (result)
  "Return non-nil if RESULT is a transport failure, not Loogle's answer."
  (plist-get result :failure))
(defun elph-loogle-result-truncated-p (result)
  "Return non-nil if RESULT holds fewer hits than there are matches."
  (> (or (elph-loogle-result-count result) 0)
     (length (elph-loogle-result-hits result))))

(defun elph-loogle-hit-name (hit)
  "Return the name of HIT."
  (plist-get hit :name))
(defun elph-loogle-hit-type (hit)
  "Return the signature of HIT, without its name."
  (plist-get hit :type))
(defun elph-loogle-hit-module (hit)
  "Return the module of HIT."
  (plist-get hit :module))
(defun elph-loogle-hit-doc (hit)
  "Return the docstring of HIT (Markdown), or nil."
  (plist-get hit :doc))

;;;; Backends

(defvar elph-loogle-backends nil
  "Registered backends: an alist of (NAME . PROPS).
See `elph-loogle-define-backend'.")

(defun elph-loogle-define-backend (name &rest props)
  "Register the backend NAME, described by PROPS.

PROPS is a property list:

`:search' is a function of (QUERY CALLBACK).  It sends QUERY and
  arranges for (funcall CALLBACK RESULT) to be called once, RESULT
  being normalized (see `elph-loogle-normalize' and
  `elph-loogle-failure').  It returns a function that cancels the
  request, after which CALLBACK must not be called, or nil.  It is
  called in the buffer where the search started.
`:debounce' (seconds) is the default of `elph-loogle-debounce'.
`:root', if non-nil, is a function of no arguments, called in the
  buffer where the search started, that returns what the results
  depend on besides the query (such as the project root), or nil.
`:status', if non-nil, is a function of no arguments, called in the
  buffer where the search started, that returns a short note on the
  backend's state there, such as \"Loogle: indexing…\", or nil; see
  `elph-loogle-backend-status'.

Return NAME."
  (setf (alist-get name elph-loogle-backends) props)
  name)

(defun elph-loogle--backend-props (&optional backend)
  "Return the properties of BACKEND, by default `elph-loogle-backend'."
  (let ((backend (or backend elph-loogle-backend)))
    (or (alist-get backend elph-loogle-backends)
        (user-error "Unknown Loogle backend: %S" backend))))

(defun elph-loogle-debounce-time (&optional backend)
  "Return the debounce delay for BACKEND, by default the current one."
  (or elph-loogle-debounce
      (plist-get (elph-loogle--backend-props backend) :debounce)
      0.4))

(defun elph-loogle--root (&optional backend)
  "Return what the results of BACKEND depend on here, besides the query."
  (when-let* ((root (plist-get (elph-loogle--backend-props backend) :root)))
    (funcall root)))

;;;; The web backend

(defconst elph-loogle-user-agent "elph (Emacs)"
  "User agent of the requests to the Loogle web service.
It identifies the client, not the user.")

(defun elph-loogle--parse-http-response (query)
  "Return the result of QUERY from the HTTP response in this buffer.
The buffer holds the response, headers included, as `url-retrieve'
leaves it: undecoded bytes."
  (goto-char (point-min))
  (let ((status (and (boundp 'url-http-response-status)
                     url-http-response-status)))
    (if (not (re-search-forward "\r?\n\r?\n" nil t))
        (elph-loogle-failure query "Invalid HTTP response from Loogle")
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
                  (elph-loogle-failure
                   query (format "Loogle answered with HTTP status %d"
                                 status))
                (elph-loogle-normalize query json)))
          (error
           (elph-loogle-failure
            query (if (and (integerp status) (/= status 200))
                      (format "Loogle answered with HTTP status %d" status)
                    "Invalid JSON from Loogle"))))))))

(defun elph-loogle--web-url (query)
  "Return the URL that asks the web service for QUERY."
  (concat elph-loogle-url
          (if (string-search "?" elph-loogle-url) "&" "?")
          "q=" (url-hexify-string query)))

(defun elph-loogle--web-search (query callback)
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
                                 (elph-loogle-failure
                                  query (format "Cannot reach Loogle: %s"
                                                (error-message-string err)))
                               (elph-loogle--parse-http-response query))))
                (when (buffer-live-p response)
                  (let ((kill-buffer-query-functions nil))
                    (kill-buffer response))))))))
    (condition-case err
        (let ((url-user-agent elph-loogle-user-agent)
              (url-privacy-level '(email os lastloc cookie))
              (url-request-method "GET")
              (url-request-extra-headers '(("Accept" . "application/json")))
              (url-request-data nil))
          (setq buffer (url-retrieve (elph-loogle--web-url query) handler
                                     nil t t))
          ;; The request may only be written once the connection is
          ;; established, in the process buffer: bind the user agent
          ;; there too.
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq-local url-user-agent elph-loogle-user-agent)
              (setq-local url-privacy-level '(email os lastloc cookie)))))
      (error
       (funcall finish (elph-loogle-failure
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

(elph-loogle-define-backend 'web
  :search #'elph-loogle--web-search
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
;; The process is killed after `elph-loogle-process-idle-time' without
;; searches, when Emacs exits, and when the .olean file of the module
;; it searches has changed since it started (checked at each search),
;; so that a rebuilt project is searched anew.

(defcustom elph-loogle-program nil
  "Command that runs Loogle in a project, as a list of strings.
It is run in the project's root directory, followed by `--module',
`elph-loogle-extra-arguments', `--json' and `--interactive'.

If nil, run the Loogle that `elph-loogle-setup-local' built for the
Lean version of the project's `lean-toolchain', through `lake env';
if there is none, run the `loogle' executable found on the search
path that Lake sets up for the project, as (\"lake\" \"env\"
\"loogle\")."
  :type '(choice (const :tag "Built by ELPH, else the project's" nil)
                 (repeat string))
  :group 'elph-loogle)

(defcustom elph-loogle-module nil
  "Module whose imports a local Loogle searches.
If nil, use the project's root module: the library among the
`defaultTargets' of `lakefile.toml' or the `@[default_target]' of
`lakefile.lean', else the first library declared there, else
\"Mathlib\".  The module must be built."
  :type '(choice (const :tag "Project's root module" nil) string)
  :group 'elph-loogle)

(defcustom elph-loogle-extra-arguments nil
  "Further arguments of a local Loogle, such as (\"--index-file\" FILE).
Loogle caches its index next to the module's .olean file; pass
`--index-file' if that location is read-only."
  :type '(repeat string)
  :group 'elph-loogle)

(defcustom elph-loogle-process-idle-time 600
  "Seconds without searches after which a local Loogle is stopped.
Its index stays cached on disk, but loading it again takes time.  If
nil, the process runs until Emacs exits."
  :type '(choice (const :tag "Never" nil) number)
  :group 'elph-loogle)

(cl-defstruct (elph-loogle--server
               (:constructor elph-loogle--make-server)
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

(cl-defstruct (elph-loogle--request
               (:constructor elph-loogle--make-request (query callback))
               (:copier nil))
  query callback cancelled)

(defvar elph-loogle--locals (make-hash-table :test #'equal)
  "Local Loogle processes, by project root.")

(defconst elph-loogle--ready-line "Loogle is ready."
  "What Loogle prints once it accepts queries.")

;;;;; Finding the module

(defun elph-loogle--toml-string-list (text key)
  "Return the strings of the array KEY = [...] in the TOML TEXT."
  (when (string-match (format "^[ \t]*%s[ \t]*=[ \t]*\\[\\([^]]*\\)\\]"
                              (regexp-quote key))
                      text)
    (let ((array (match-string 1 text)) (strings nil) (start 0))
      (while (string-match "\"\\([^\"]*\\)\"\\|'\\([^']*\\)'" array start)
        (push (or (match-string 1 array) (match-string 2 array)) strings)
        (setq start (match-end 0)))
      (nreverse strings))))

(defun elph-loogle--toml-libraries (text)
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

(defconst elph-loogle--lean-lib-regexp
  (concat "\\(@\\[[^]]*default_target[^]]*\\][ \t\n]*\\)?"
          "lean_lib[ \t]+\\(?:«\\([^»]+\\)»\\|\\([[:alnum:]_.']+\\)\\)")
  "Regexp of a `lean_lib' declaration of a `lakefile.lean'.
Group 1 matches a `default_target' attribute; group 2 or 3 the name.")

(defun elph-loogle--lean-libraries (text)
  "Return (DEFAULT . ALL), library names of the `lakefile.lean' TEXT.
DEFAULT lists those marked `@[default_target]'."
  (let ((start 0) (all nil) (default nil))
    (while (string-match elph-loogle--lean-lib-regexp text start)
      (let ((name (or (match-string 2 text) (match-string 3 text))))
        (push name all)
        (when (match-beginning 1) (push name default)))
      (setq start (match-end 0)))
    (cons (nreverse default) (nreverse all))))

(defun elph-loogle--file-text (file)
  "Return the contents of FILE, or nil if it is not readable."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun elph-loogle-root-module (root)
  "Return the root module of the Lean project at ROOT, or nil.
That is the library among the default targets, else the first library
that the project's lakefile declares.  Libraries whose `roots' differ
from their name are not recognized."
  (let ((toml (elph-loogle--file-text (expand-file-name "lakefile.toml" root)))
        (lean (elph-loogle--file-text (expand-file-name "lakefile.lean" root))))
    (cond
     (toml
      (let ((libraries (elph-loogle--toml-libraries toml)))
        (or (seq-find (lambda (target) (member target libraries))
                      (elph-loogle--toml-string-list toml "defaultTargets"))
            (car libraries))))
     (lean
      (let ((libraries (elph-loogle--lean-libraries lean)))
        (or (car (car libraries)) (car (cdr libraries))))))))

(defun elph-loogle--local-module (root)
  "Return the module that a local Loogle searches in ROOT."
  (or elph-loogle-module (elph-loogle-root-module root) "Mathlib"))

(defun elph-loogle--olean (root module)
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

(defun elph-loogle--olean-stamp (root module)
  "Return (FILE . MODIFICATION-TIME) of MODULE's .olean in ROOT, or nil."
  (when-let* ((file (elph-loogle--olean root module)))
    (cons file (file-attribute-modification-time (file-attributes file)))))

;;;;; The process

(defun elph-loogle--local-root ()
  "Return the root directory of the local Loogle for this buffer."
  (or (elph-loogle--project-root)
      (file-name-as-directory (expand-file-name default-directory))))

(defun elph-loogle--local-live-p (local)
  "Return non-nil if the process of LOCAL is running."
  (process-live-p (elph-loogle--server-process local)))

(defun elph-loogle--stderr-tail (local)
  "Return the last lines that the process of LOCAL wrote to stderr."
  (let ((buffer (elph-loogle--server-stderr local)))
    (when (buffer-live-p buffer)
      (when-let* ((process (get-buffer-process buffer)))
        (accept-process-output process 0.05))
      (with-current-buffer buffer
        (let ((lines (split-string (buffer-string) "\n" t "[ \t\r]+")))
          (when lines
            (string-join (last lines 5) "\n")))))))

(defun elph-loogle--fail-request (request message)
  "Answer REQUEST with a failure described by MESSAGE, unless cancelled."
  (when (and request (not (elph-loogle--request-cancelled request)))
    (setf (elph-loogle--request-cancelled request) t)
    (with-demoted-errors "Error in a Loogle callback: %S"
      (funcall (elph-loogle--request-callback request)
               (elph-loogle-failure (elph-loogle--request-query request)
                                    message)))))

(defun elph-loogle--local-stop (local &optional message)
  "Stop the process of LOCAL; fail its requests with MESSAGE.
MESSAGE defaults to a note that Loogle was stopped."
  (let ((message (or message "The local Loogle was stopped"))
        (in-flight (elph-loogle--server-in-flight local))
        (queued (elph-loogle--server-queued local)))
    (when (eq (gethash (elph-loogle--server-root local) elph-loogle--locals)
              local)
      (remhash (elph-loogle--server-root local) elph-loogle--locals))
    (when-let* ((timer (elph-loogle--server-idle-timer local)))
      (cancel-timer timer))
    (setf (elph-loogle--server-in-flight local) nil
          (elph-loogle--server-queued local) nil
          (elph-loogle--server-idle-timer local) nil)
    (when-let* ((process (elph-loogle--server-process local)))
      (set-process-sentinel process #'ignore)
      (set-process-filter process #'ignore)
      (when (process-live-p process)
        (delete-process process)))
    (when-let* ((buffer (elph-loogle--server-stderr local))
                ((buffer-live-p buffer)))
      (when-let* ((process (get-buffer-process buffer)))
        (delete-process process))
      (kill-buffer buffer))
    (elph-loogle--fail-request in-flight message)
    (elph-loogle--fail-request queued message)))

(defun elph-loogle--local-sentinel (local)
  "Return the sentinel of the process of LOCAL."
  (lambda (process _event)
    (unless (process-live-p process)
      (let* ((tail (elph-loogle--stderr-tail local))
             (message
              (concat (if (elph-loogle--server-ready local)
                          "The local Loogle exited"
                        "The local Loogle exited before it was ready")
                      (format " (status %d)" (process-exit-status process))
                      (if tail (concat ": " tail) ""))))
        (elph-loogle--local-stop local message)))))

(defun elph-loogle--local-send (local)
  "Send the queued request of LOCAL if it is ready and idle."
  (when (and (elph-loogle--server-ready local)
             (not (elph-loogle--server-in-flight local))
             (elph-loogle--server-queued local)
             (elph-loogle--local-live-p local))
    (let ((request (elph-loogle--server-queued local)))
      (setf (elph-loogle--server-queued local) nil
            (elph-loogle--server-in-flight local) request)
      (process-send-string (elph-loogle--server-process local)
                           (concat (elph-loogle--request-query request)
                                   "\n")))))

(defun elph-loogle--local-reply (local line)
  "Handle LINE, a reply of LOCAL to its request in flight."
  (let ((request (elph-loogle--server-in-flight local)))
    (setf (elph-loogle--server-in-flight local) nil)
    (when (and request (not (elph-loogle--request-cancelled request)))
      (setf (elph-loogle--request-cancelled request) t)
      (let* ((query (elph-loogle--request-query request))
             (result (condition-case nil
                         (elph-loogle-normalize
                          query (json-parse-string line
                                                   :object-type 'plist
                                                   :array-type 'array
                                                   :null-object nil
                                                   :false-object nil))
                       (error (elph-loogle-failure
                               query "Invalid JSON from the local Loogle")))))
        (with-demoted-errors "Error in a Loogle callback: %S"
          (funcall (elph-loogle--request-callback request) result))))
    (elph-loogle--local-send local)))

(defun elph-loogle--local-filter (local)
  "Return the process filter of LOCAL."
  (lambda (_process string)
    (let* ((output (concat (elph-loogle--server-output local) string))
           (lines (split-string output "\n")))
      ;; The last element is an incomplete line, possibly empty.
      (setf (elph-loogle--server-output local) (car (last lines)))
      (dolist (line (butlast lines))
        (setq line (string-trim-right line "\r"))
        (cond
         ((not (elph-loogle--server-ready local))
          (when (equal (string-trim line) elph-loogle--ready-line)
            (setf (elph-loogle--server-ready local) t)
            (elph-loogle--local-send local)))
         ;; Only JSON objects are replies; anything else would put
         ;; replies and queries out of step.
         ((string-prefix-p "{" (string-trim-left line))
          (elph-loogle--local-reply local line)))))))

(defun elph-loogle--local-touch (local)
  "Restart the idle timer of LOCAL."
  (when-let* ((timer (elph-loogle--server-idle-timer local)))
    (cancel-timer timer))
  (setf (elph-loogle--server-idle-timer local)
        (and elph-loogle-process-idle-time
             (run-with-timer elph-loogle-process-idle-time nil
                             #'elph-loogle--local-idle local))))

(defun elph-loogle--local-idle (local)
  "Stop LOCAL, unless it is busy; then wait again."
  (setf (elph-loogle--server-idle-timer local) nil)
  (if (or (elph-loogle--server-in-flight local)
          (elph-loogle--server-queued local))
      (elph-loogle--local-touch local)
    (elph-loogle--local-stop local)))

(defun elph-loogle--local-start (root)
  "Start a local Loogle in ROOT and return its `elph-loogle--server'."
  (let* ((module (elph-loogle--local-module root))
         (local (elph-loogle--make-server
                 :root root :module module
                 :olean (elph-loogle--olean-stamp root module)))
         (name (format "elph-loogle %s" (abbreviate-file-name root)))
         (stderr (generate-new-buffer (format " *%s stderr*" name)))
         (default-directory root))
    (setf (elph-loogle--server-stderr local) stderr)
    (condition-case err
        (setf (elph-loogle--server-process local)
              (make-process
               :name name
               :command (append (elph-loogle--program root)
                                (list "--module" module)
                                elph-loogle-extra-arguments
                                (list "--json" "--interactive"))
               :connection-type 'pipe
               :coding 'utf-8
               :noquery t
               :stderr stderr
               :filter (elph-loogle--local-filter local)
               :sentinel (elph-loogle--local-sentinel local)))
      (error
       (kill-buffer stderr)
       (signal (car err) (cdr err))))
    (when-let* ((process (get-buffer-process stderr)))
      (set-process-query-on-exit-flag process nil))
    (puthash root local elph-loogle--locals)
    local))

(defun elph-loogle--local-get (root)
  "Return the running local Loogle of ROOT, starting it if needed.
A process whose module's .olean has changed since it started is
stopped and started anew."
  (let ((local (gethash root elph-loogle--locals)))
    (when (and local
               (or (not (elph-loogle--local-live-p local))
                   (not (equal (elph-loogle--server-olean local)
                               (elph-loogle--olean-stamp
                                root (elph-loogle--server-module local))))))
      (elph-loogle--local-stop local "The project was rebuilt")
      (setq local nil))
    (or local (elph-loogle--local-start root))))

(defun elph-loogle--local-search (query callback)
  "Send QUERY to the local Loogle of this project; then call CALLBACK.
Return a function that cancels the search."
  (let ((query (string-trim (replace-regexp-in-string "[\r\n]+" " " query))))
    (if (string-empty-p query)
        (progn (funcall callback (elph-loogle-failure query "Empty query"))
               nil)
      (condition-case err
          (let* ((local (elph-loogle--local-get (elph-loogle--local-root)))
                 (request (elph-loogle--make-request query callback)))
            (elph-loogle--fail-request (elph-loogle--server-queued local)
                                       "Superseded by a newer query")
            (setf (elph-loogle--server-queued local) request)
            (elph-loogle--local-touch local)
            (elph-loogle--local-send local)
            (lambda ()
              (setf (elph-loogle--request-cancelled request) t)
              (when (eq (elph-loogle--server-queued local) request)
                (setf (elph-loogle--server-queued local) nil))))
        (error
         (funcall callback
                  (elph-loogle-failure
                   query (format "Cannot start Loogle: %s"
                                 (error-message-string err))))
         nil)))))

(defun elph-loogle--local-status ()
  "Return the status of the local Loogle for this buffer, or nil."
  (when-let* ((local (gethash (elph-loogle--local-root) elph-loogle--locals))
              ((elph-loogle--local-live-p local))
              ((not (elph-loogle--server-ready local))))
    "Loogle: indexing…"))

(defun elph-loogle-backend-status (&optional backend)
  "Return a note on the state of BACKEND for this buffer, or nil.
Such as \"Loogle: indexing…\" while a local Loogle loads its index."
  (when-let* ((status (plist-get (elph-loogle--backend-props backend)
                                 :status)))
    (funcall status)))

(defun elph-loogle-restart-local ()
  "Stop the local Loogle of this project; the next search starts it anew."
  (interactive)
  (if-let* ((local (gethash (elph-loogle--local-root) elph-loogle--locals)))
      (progn (elph-loogle--local-stop local)
             (message "Stopped the local Loogle of %s"
                      (abbreviate-file-name (elph-loogle--server-root local))))
    (message "No local Loogle runs for this project")))

(defun elph-loogle--stop-all-locals ()
  "Stop every local Loogle."
  (dolist (local (hash-table-values elph-loogle--locals))
    (elph-loogle--local-stop local)))

(add-hook 'kill-emacs-hook #'elph-loogle--stop-all-locals)

(elph-loogle-define-backend 'local
  :search #'elph-loogle--local-search
  :root #'elph-loogle--local-root
  :status #'elph-loogle--local-status
  :debounce 0.1)

;;;; Installing a local Loogle

;; `elph-loogle-setup-local' gives a project a Loogle built for its
;; Lean version, without the project depending on Loogle:
;;
;; - The repository is cloned once, into the `src' directory of
;;   `elph-loogle-directory' (`elph-loogle-clone').
;; - Each Lean version gets a git worktree of that clone, in a
;;   directory of `elph-loogle-directory' named after the version.  It
;;   is checked out at the newest commit of Loogle's main branch whose
;;   `lean-toolchain' is not newer than the project's, given the
;;   project's `lean-toolchain', and built with `lake build loogle'.
;;   A version built before is reused.
;; - The project's `.dir-locals.el' then sets `elph-loogle-backend' to
;;   `local'.  With `elph-loogle-program' nil, the local backend runs
;;   the build that matches the project's `lean-toolchain'.
;;
;; Everything runs in subprocesses, whose output goes to the buffer
;; `elph-loogle-setup-buffer'.

(defcustom elph-loogle-repository "https://github.com/nomeata/loogle.git"
  "Git repository that `elph-loogle-clone' clones Loogle from."
  :type 'string
  :group 'elph-loogle)

(defcustom elph-loogle-directory (locate-user-emacs-file "elph/loogle/")
  "Directory of the Loogle that ELPH installs.
It holds the clone of `elph-loogle-repository', in `src', and one
build per Lean version, such as `v4.20.0'."
  :type 'directory
  :group 'elph-loogle)

(defcustom elph-loogle-revision nil
  "Commit of Loogle that `elph-loogle-setup-local' builds, or nil.
If nil, use the newest commit of Loogle's main branch whose Lean
version is not newer than the project's.  The build always uses the
project's `lean-toolchain'.  A version that was built already is not
rebuilt when this changes: delete its directory in
`elph-loogle-directory' first."
  :type '(choice (const :tag "Chosen by Lean version" nil)
                 (string :tag "Commit, tag or branch"))
  :group 'elph-loogle)

(defconst elph-loogle-setup-buffer "*elph-loogle-setup*"
  "Name of the buffer of the output of the installation of Loogle.")

(defvar elph-loogle--clone-callbacks nil
  "Functions to call when the running clone of Loogle ends.
The symbol `none' while a clone runs that no function waits for; nil
when no clone runs.")

(defvar elph-loogle--builds (make-hash-table :test #'equal)
  "Functions to call when the running build ends, by Lean toolchain.")

;;;;; Files

(defun elph-loogle--source-directory ()
  "Return the directory of the clone of Loogle."
  (file-name-as-directory (expand-file-name "src" elph-loogle-directory)))

(defun elph-loogle--read-toolchain (root)
  "Return the toolchain named in the `lean-toolchain' of ROOT, or nil."
  (when-let* ((text (elph-loogle--file-text
                     (expand-file-name "lean-toolchain" root)))
              (toolchain (string-trim text))
              ((not (string-empty-p toolchain))))
    toolchain))

(defun elph-loogle--toolchain-directory-name (toolchain)
  "Return the name of the directory of the build of Loogle for TOOLCHAIN.
That is the version of an official toolchain, such as \"v4.20.0\" for
\"leanprover/lean4:v4.20.0\", else TOOLCHAIN with the characters that
cannot be in a file name replaced."
  (let ((name (if (string-match "\\`leanprover/lean4:\\(.+\\)\\'" toolchain)
                  (match-string 1 toolchain)
                toolchain)))
    (setq name (replace-regexp-in-string "[^[:alnum:]._+-]" "-" name))
    ;; Keep clear of the clone, and of `.' and `..'.
    (if (member name '("src" "." "..")) (concat name "-") name)))

(defun elph-loogle--build-directory (toolchain)
  "Return the directory of the build of Loogle for TOOLCHAIN."
  (file-name-as-directory
   (expand-file-name (elph-loogle--toolchain-directory-name toolchain)
                     elph-loogle-directory)))

(defun elph-loogle--build-executable (toolchain)
  "Return the file of the Loogle executable built for TOOLCHAIN."
  (expand-file-name (concat ".lake/build/bin/loogle"
                            (if (memq system-type '(windows-nt ms-dos))
                                ".exe" ""))
                    (elph-loogle--build-directory toolchain)))

(defun elph-loogle-local-executable (&optional root)
  "Return the Loogle that ELPH built for the project at ROOT, or nil.
That is the build for the Lean version of the project's
`lean-toolchain'.  ROOT defaults to the project of this buffer."
  (when-let* ((root (or root (elph-loogle--project-root)))
              (toolchain (elph-loogle--read-toolchain root))
              (executable (elph-loogle--build-executable toolchain))
              ((file-executable-p executable)))
    executable))

(defun elph-loogle--program (root)
  "Return the command that runs Loogle in the project at ROOT.
See `elph-loogle-program'."
  (or elph-loogle-program
      (when-let* ((executable (elph-loogle-local-executable root)))
        (list "lake" "env" executable))
      (list "lake" "env" "loogle")))

;;;;; Subprocesses

(defun elph-loogle--setup-insert (string)
  "Append STRING to the buffer `elph-loogle-setup-buffer'."
  (with-current-buffer (get-buffer-create elph-loogle-setup-buffer)
    (unless (derived-mode-p 'special-mode)
      (special-mode))
    (let ((inhibit-read-only t)
          (moving (= (point) (point-max))))
      (save-excursion
        (goto-char (point-max))
        (insert string))
      (when moving
        (goto-char (point-max))))))

(defun elph-loogle--setup-log (format-string &rest args)
  "Append a line, (format FORMAT-STRING ARGS...), to the setup buffer."
  (elph-loogle--setup-insert (concat (apply #'format format-string args)
                                     "\n")))

(defun elph-loogle--run (command directory callback)
  "Run COMMAND in DIRECTORY; then call CALLBACK with whether it succeeded.
The output of COMMAND goes to the buffer `elph-loogle-setup-buffer'."
  (elph-loogle--setup-log "\n[%s] %s\n$ %s"
                          (format-time-string "%T")
                          (abbreviate-file-name directory)
                          (mapconcat #'shell-quote-argument command " "))
  (let ((finish (lambda (ok)
                  (with-demoted-errors "Error in the setup of Loogle: %S"
                    (funcall callback ok)))))
    (condition-case err
        (let ((default-directory directory))
          (make-process
           :name "elph-loogle-setup"
           :command command
           :connection-type 'pipe
           :coding 'utf-8
           :noquery t
           :filter (lambda (_process string)
                     (elph-loogle--setup-insert string))
           :sentinel (lambda (process event)
                       (unless (process-live-p process)
                         (let ((ok (and (eq (process-status process) 'exit)
                                        (eql (process-exit-status process)
                                             0))))
                           (unless ok
                             (elph-loogle--setup-log "%s: %s" (car command)
                                                     (string-trim event)))
                           (funcall finish ok))))))
      (error
       (elph-loogle--setup-log "Cannot run %s: %s" (car command)
                               (error-message-string err))
       (funcall finish nil)))))

;;;;; Cloning

;;;###autoload
(defun elph-loogle-clone (&optional callback)
  "Clone the Loogle repository into `elph-loogle-directory'.
The clone runs in the background, from `elph-loogle-repository'.  Do
nothing if the repository is cloned already.  Then call CALLBACK, if
non-nil, with non-nil if the clone is there."
  (interactive)
  (let ((source (elph-loogle--source-directory))
        (interactive (called-interactively-p 'interactive)))
    (cond
     ((file-exists-p (expand-file-name ".git" source))
      (when interactive
        (message "Loogle is cloned already in %s"
                 (abbreviate-file-name source)))
      (when callback (funcall callback t)))
     (elph-loogle--clone-callbacks
      (when callback
        (setq elph-loogle--clone-callbacks
              (cons callback (remq 'none elph-loogle--clone-callbacks))))
      (when interactive
        (message "Loogle is being cloned into %s"
                 (abbreviate-file-name source))))
     ((file-exists-p source)
      (elph-loogle--setup-log "%s exists but is not a git repository"
                              source)
      (message "Cannot clone Loogle: %s exists but is not a git repository"
               (abbreviate-file-name source))
      (when callback (funcall callback nil)))
     (t
      (setq elph-loogle--clone-callbacks (if callback (list callback) 'none))
      (make-directory elph-loogle-directory t)
      (message "Cloning Loogle into %s..." (abbreviate-file-name source))
      (elph-loogle--run
       (list "git" "clone" "--" elph-loogle-repository
             (directory-file-name source))
       elph-loogle-directory
       (lambda (ok)
         (let ((callbacks (unless (eq elph-loogle--clone-callbacks 'none)
                            (reverse elph-loogle--clone-callbacks))))
           (setq elph-loogle--clone-callbacks nil)
           (if ok
               (message "Cloned Loogle into %s" (abbreviate-file-name source))
             (message "Cannot clone Loogle; see the buffer %s"
                      elph-loogle-setup-buffer))
           (dolist (callback callbacks)
             (with-demoted-errors "Error in the setup of Loogle: %S"
               (funcall callback ok))))))))))

;;;;; Choosing the commit

(defun elph-loogle--toolchain-version (toolchain)
  "Return the Lean version of TOOLCHAIN, as by `version-to-list', or nil.
Only official releases have a version: \"leanprover/lean4:v4.20.0\"
or \"v4.20.0-rc5\", not nightlies or forks."
  (when (string-match (concat "\\`\\(?:leanprover/lean4:\\)?v?"
                              "\\([0-9]+\\(?:\\.[0-9]+\\)*"
                              "\\(?:-rc[0-9]+\\)?\\)\\'")
                      toolchain)
    (ignore-errors (version-to-list (match-string 1 toolchain)))))

(defun elph-loogle--toolchain-history (source)
  "Return the changes of the `lean-toolchain' of the Loogle clone SOURCE.
That is a list of (COMMIT . TOOLCHAIN), newest first, for the commits
of the main branch of `origin' that changed it."
  (let ((default-directory source)
        (history nil)
        (commit nil))
    (dolist (line (process-lines "git" "log" "--first-parent"
                                 "--format=commit %H" "-p" "origin/HEAD"
                                 "--" "lean-toolchain"))
      (cond
       ((string-match "\\`commit \\([0-9a-f]+\\)\\'" line)
        (setq commit (match-string 1 line)))
       ((and commit (string-match "\\`\\+\\([^+].*\\)\\'" line))
        (push (cons commit (string-trim (match-string 1 line))) history)
        (setq commit nil))))
    (nreverse history)))

(defun elph-loogle--choose-revision (history toolchain)
  "Return the commit of Loogle to build for TOOLCHAIN, or nil.
HISTORY is as returned by `elph-loogle--toolchain-history'.  The
commit is the newest whose toolchain is TOOLCHAIN or, if TOOLCHAIN is
an official release, an older release; for any other toolchain,
failing that, the newest commit."
  (let* ((version (elph-loogle--toolchain-version toolchain))
         (fits (lambda (change)
                 (if version
                     (when-let* ((other (elph-loogle--toolchain-version
                                         (cdr change))))
                       (version-list-<= other version))
                   (equal (cdr change) toolchain))))
         (index (cl-position-if fits history)))
    (cond
     ;; The newest commit with that toolchain is the last one before
     ;; the next change of the toolchain.
     ((eql index 0) "origin/HEAD")
     (index (concat (car (nth (1- index) history)) "^"))
     ((not version) "origin/HEAD"))))

;;;;; Building

(defun elph-loogle--build (toolchain callback)
  "Check out and build Loogle for TOOLCHAIN; then call CALLBACK.
CALLBACK is called with whether the build succeeded."
  (let* ((source (elph-loogle--source-directory))
         (build (elph-loogle--build-directory toolchain))
         (revision
          (or elph-loogle-revision
              (condition-case err
                  (or (elph-loogle--choose-revision
                       (elph-loogle--toolchain-history source) toolchain)
                      (progn
                        (elph-loogle--setup-log
                         "No commit of Loogle is for %s or older" toolchain)
                        nil))
                (error
                 (elph-loogle--setup-log "Cannot read the history of Loogle: %s"
                                         (error-message-string err))
                 nil)))))
    (if (not revision)
        (funcall callback nil)
      (elph-loogle--setup-log "Building Loogle at %s for %s in %s"
                              revision toolchain build)
      (elph-loogle--run
       (if (file-directory-p build)
           (list "git" "checkout" "--force" "--detach" revision)
         (list "git" "worktree" "add" "--force" "--detach"
               (directory-file-name build) revision))
       (if (file-directory-p build) build source)
       (lambda (ok)
         (if (not ok)
             (funcall callback nil)
           (let ((file (expand-file-name "lean-toolchain" build)))
             (unless (equal (elph-loogle--read-toolchain build) toolchain)
               (with-temp-file file
                 (insert toolchain "\n"))))
           (elph-loogle--run (list "lake" "build" "loogle") build
                             callback)))))))

(defun elph-loogle--ensure-build (toolchain callback)
  "Make sure Loogle is built for TOOLCHAIN; then call CALLBACK.
CALLBACK is called with the Loogle executable, or nil if it cannot be
built.  Clone Loogle first if needed."
  (let ((executable (elph-loogle--build-executable toolchain)))
    (cond
     ((file-executable-p executable)
      (funcall callback executable))
     ((gethash toolchain elph-loogle--builds)
      (push callback (gethash toolchain elph-loogle--builds)))
     (t
      (puthash toolchain (list callback) elph-loogle--builds)
      (let ((finish
             (lambda (ok)
               (let ((callbacks (reverse (gethash toolchain
                                                  elph-loogle--builds)))
                     (result (and ok (file-executable-p executable)
                                  executable)))
                 (remhash toolchain elph-loogle--builds)
                 (dolist (callback callbacks)
                   (with-demoted-errors "Error in the setup of Loogle: %S"
                     (funcall callback result)))))))
        (elph-loogle-clone
         (lambda (ok)
           (if (not ok)
               (funcall finish nil)
             ;; Look for newer commits, but build without them if the
             ;; network is unavailable.
             (elph-loogle--run (list "git" "fetch" "--quiet" "origin")
                               (elph-loogle--source-directory)
                               (lambda (_ok)
                                 (elph-loogle--build toolchain
                                                     finish)))))))))))

;;;;; Using it in a project

(defun elph-loogle--set-dir-local-backend (root backend)
  "Set `elph-loogle-backend' to BACKEND in the `.dir-locals.el' of ROOT.
The file is rewritten, without its comments.  Buffers in ROOT take
the new value at once."
  (let* ((file (expand-file-name ".dir-locals.el" root))
         (alist (when (file-exists-p file)
                  (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (condition-case nil
                        (read (current-buffer))
                      (end-of-file nil))))))
    (unless (and (listp alist) (seq-every-p #'consp alist))
      (error "%s is not a list of directory local variables" file))
    (setf (alist-get 'elph-loogle-backend (alist-get nil alist)) backend)
    (with-temp-file file
      (insert ";;; Directory Local Variables -*- no-byte-compile: t -*-\n"
              ";;; For more information see (info \"(emacs) Directory Variables\")\n\n")
      (let ((print-length nil) (print-level nil))
        (pp alist (current-buffer))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (stringp default-directory)
                   (string-prefix-p root (expand-file-name default-directory)))
          (setq-local elph-loogle-backend backend))))))

;;;###autoload
(defun elph-loogle-setup-local ()
  "Search this project with a Loogle that ELPH builds for it.
Build Loogle for the Lean version of the project's `lean-toolchain',
in `elph-loogle-directory', unless it is built already; clone Loogle
first if needed (see `elph-loogle-clone').  Then set
`elph-loogle-backend' to `local' in the project's `.dir-locals.el'.

This runs in the background; its output is in the buffer
`elph-loogle-setup-buffer'."
  (interactive)
  (let* ((root (or (locate-dominating-file default-directory "lean-toolchain")
                   (user-error "No lean-toolchain above %s"
                               (abbreviate-file-name default-directory))))
         (root (file-name-as-directory (expand-file-name root)))
         (toolchain (or (elph-loogle--read-toolchain root)
                        (user-error "The lean-toolchain of %s is empty"
                                    (abbreviate-file-name root))))
         (started nil))
    (elph-loogle--ensure-build
     toolchain
     (lambda (executable)
       (if (not executable)
           (message "Cannot build Loogle for %s; see the buffer %s"
                    toolchain elph-loogle-setup-buffer)
         (condition-case err
             (progn
               (elph-loogle--set-dir-local-backend root 'local)
               (message "%s searches with the Loogle for %s"
                        (abbreviate-file-name root) toolchain))
           (error
            (message "Loogle for %s is built, but: %s" toolchain
                     (error-message-string err)))))
       (setq started t)))
    (unless started
      (message "Building Loogle for %s in the background; see the buffer %s"
               toolchain elph-loogle-setup-buffer))))

;;;; The search core

(defvar elph-loogle--cache nil
  "Cached results, most recently used first: a list of (KEY . RESULT).")

(defvar elph-loogle--pending (make-hash-table :test #'equal)
  "Requests in flight, by key: each a cons (CANCEL . CALLBACKS).")

(defun elph-loogle-clear-cache ()
  "Forget every cached result."
  (interactive)
  (setq elph-loogle--cache nil))

(defun elph-loogle--cache-get (key)
  "Return the result cached for KEY, making it the most recent, or nil."
  (when-let* ((entry (assoc key elph-loogle--cache)))
    (setq elph-loogle--cache
          (cons entry (delq entry elph-loogle--cache)))
    (cdr entry)))

(defun elph-loogle--cache-put (key result)
  "Cache RESULT for KEY, evicting the least recently used results."
  (setq elph-loogle--cache
        (cons (cons key result)
              (cl-remove key elph-loogle--cache :key #'car :test #'equal)))
  (when (> (length elph-loogle--cache) elph-loogle-cache-size)
    (setcdr (nthcdr (1- (max 1 elph-loogle-cache-size)) elph-loogle--cache)
            nil)))

(defun elph-loogle-key (query &optional backend)
  "Return the cache key of QUERY for BACKEND, by default the current one."
  (let ((backend (or backend elph-loogle-backend)))
    (list backend (elph-loogle--root backend) query)))

(defun elph-loogle-cached (query &optional backend)
  "Return the cached result of QUERY for BACKEND, or nil."
  (elph-loogle--cache-get (elph-loogle-key query backend)))

(defun elph-loogle-search (query callback &optional no-cache)
  "Search Loogle for QUERY, then call CALLBACK with the result.

The result is a plist, see the commentary of this file.  A cached
result is used unless NO-CACHE is non-nil; CALLBACK is then called
before this function returns.  Identical searches in flight share one
request.  Return a function that cancels the search: CALLBACK is not
called afterwards, and the request is cancelled once no search needs
it any more."
  (let* ((backend elph-loogle-backend)
         (key (elph-loogle-key query backend))
         (cached (and (not no-cache) (elph-loogle--cache-get key))))
    (if cached
        (progn (funcall callback cached) #'ignore)
      (let ((entry (gethash key elph-loogle--pending))
            (cell (list callback)))
        (if entry
            (setcdr entry (append (cdr entry) cell))
          (setq entry (cons nil cell))
          (puthash key entry elph-loogle--pending)
          (let ((cancel
                 (funcall
                  (plist-get (elph-loogle--backend-props backend) :search)
                  query
                  (lambda (result)
                    (when (eq (gethash key elph-loogle--pending) entry)
                      (remhash key elph-loogle--pending)
                      (unless (elph-loogle-result-failure-p result)
                        (elph-loogle--cache-put key result))
                      (dolist (function (cdr entry))
                        (with-demoted-errors "Error in a Loogle callback: %S"
                          (funcall function result))))))))
            ;; The backend may have answered at once.
            (when (eq (gethash key elph-loogle--pending) entry)
              (setcar entry cancel))))
        (lambda ()
          (when (eq (gethash key elph-loogle--pending) entry)
            (setcdr entry (delq (car cell) (cdr entry)))
            (unless (cdr entry)
              (remhash key elph-loogle--pending)
              (when (car entry)
                (ignore-errors (funcall (car entry)))))))))))

;;;; Queries

(defun elph-loogle-query-ready-p (query)
  "Return non-nil if QUERY is worth sending while it is typed.
That is, if it has at least `elph-loogle-min-input' characters, its
brackets and string quotes are balanced, and it does not end with a
separator or an arrow, after which more must come."
  (let ((query (string-trim query)))
    (and (>= (length query) elph-loogle-min-input)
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
;; to select in the results, or nil.  `elph-loogle-read-function'
;; chooses it; the default uses Consult's reader when Consult is
;; installed (see elph-loogle-consult.el), and otherwise
;; `elph-loogle-completing-read', which works with any completion UI
;; through plain `completing-read':
;;
;; - The candidates are the hits of the query typed so far, and
;;   Loogle's suggestions when the query fails.  They do not contain
;;   the query (think of `_ * (_ ^ _)'), so the completion category
;;   `elph-loogle' uses the pass-through style `elph-loogle-literal'
;;   (see `completion-category-defaults').
;; - The table never searches: it answers from the cache, or with the
;;   last result while the current query is on its way.  A
;;   `post-command-hook' in the minibuffer sends the query once typing
;;   rests (`elph-loogle-debounce-time'); when the answer arrives,
;;   `elph-loogle-refresh-functions' make the UI show it.  For UIs that
;;   no function there knows, the table waits for the answer instead,
;;   for at most `elph-loogle-sync-wait' seconds.
;; - An error, and the progress of the search, show at the end of the
;;   input, like `minibuffer-message'.

(defcustom elph-loogle-use-consult t
  "Whether `elph-loogle' reads queries with Consult when it is installed.
See `elph-loogle-read-default'."
  :type 'boolean
  :group 'elph-loogle)

(defcustom elph-loogle-read-function #'elph-loogle-read-default
  "Function that reads a Loogle query for `elph-loogle'.
It is called with a PROMPT and an optional INITIAL input, and returns
a list (QUERY SELECTED): the query, and the name of one of its hits
to select in the results, or nil."
  :type '(choice (const :tag "Consult if installed, else completing-read"
                        elph-loogle-read-default)
                 (const :tag "completing-read" elph-loogle-completing-read)
                 function)
  :group 'elph-loogle)

(defcustom elph-loogle-sync-wait 0.8
  "Seconds to wait for a search when the completion UI cannot be refreshed.
When no function of `elph-loogle-refresh-functions' can update the UI
once an answer arrives, the completion table waits for it at most this
long, or until there is input, rather than show an outdated list."
  :type 'number
  :group 'elph-loogle)

(defvar elph-loogle-refresh-functions
  (list #'elph-loogle-refresh-vertico
        #'elph-loogle-refresh-icomplete
        #'elph-loogle-refresh-completions-buffer)
  "Functions that make the completion UI show new candidates.
Each is called in the minibuffer, whose window is selected, with one
argument CHECK.  If CHECK is nil, it updates the UI that it knows,
if that UI is active, and returns non-nil if it did.  If CHECK is
non-nil, it only returns non-nil if it would.  The functions are
tried in turn until one returns non-nil.")

(defvar elph-loogle-history nil
  "History of Loogle queries.")

(defface elph-loogle-module '((t :inherit completions-annotations))
  "Face of the modules of Loogle hits."
  :group 'elph-loogle)

(defface elph-loogle-status '((t :inherit shadow))
  "Face of the progress of a Loogle search in the minibuffer."
  :group 'elph-loogle)

;;;;; Default input

(defun elph-loogle--identifier-at-point ()
  "Return the Lean identifier at point, or nil.
In `elph-mode', identifiers include dots, primes, subscripts and other
Unicode letters; elsewhere this is the symbol at point."
  (if (derived-mode-p 'elph-mode)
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

(defun elph-loogle--defaults ()
  "Return the default queries here: the region, the identifier at point."
  (delete-dups
   (delq nil
         (list (and (use-region-p)
                    (let ((text (string-trim
                                 (buffer-substring-no-properties
                                  (region-beginning) (region-end)))))
                      (unless (string-empty-p text) text)))
               (elph-loogle--identifier-at-point)))))

;;;;; Choosing the reader

(declare-function elph-loogle-consult-read "elph-loogle-consult")

(defun elph-loogle--consult-available-p ()
  "Return non-nil if Consult and `elph-loogle-consult-read' can be used.
Load them if needed."
  (and (or (featurep 'consult)
           (and (locate-library "consult")
                (condition-case nil (require 'consult) (error nil))))
       (condition-case err
           (require 'elph-loogle-consult nil t)
         (error
          (message "Cannot load elph-loogle-consult: %s"
                   (error-message-string err))
          nil))
       (fboundp 'elph-loogle-consult-read)))

(defun elph-loogle-read-default (prompt &optional initial)
  "Read a Loogle query with PROMPT and INITIAL input.
Use `elph-loogle-consult-read' if `elph-loogle-use-consult' is non-nil
and Consult is installed, else `elph-loogle-completing-read'.  Return
\(QUERY SELECTED), see `elph-loogle-read-function'."
  (if (and elph-loogle-use-consult (elph-loogle--consult-available-p))
      (elph-loogle-consult-read prompt initial)
    (elph-loogle-completing-read prompt initial)))

;;;;; Sessions

(cl-defstruct (elph-loogle--session
               (:constructor elph-loogle--make-session)
               (:copier nil))
  origin          ; buffer where the search started
  backend         ; `elph-loogle-backend' there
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

(defmacro elph-loogle--in-origin (session &rest body)
  "Run BODY in the origin buffer of SESSION, if it is live."
  (declare (indent 1))
  `(let ((origin (elph-loogle--session-origin ,session)))
     (with-current-buffer (if (buffer-live-p origin) origin (current-buffer))
       (let ((elph-loogle-backend (elph-loogle--session-backend ,session)))
         ,@body))))

(defun elph-loogle--session-cached (session query)
  "Return the cached result of QUERY for SESSION, or nil."
  (elph-loogle--in-origin session
    (elph-loogle-cached query)))

(defun elph-loogle--active-p (session)
  "Return non-nil if SESSION's minibuffer is live and the innermost one."
  (let ((minibuffer (elph-loogle--session-minibuffer session))
        (window (active-minibuffer-window)))
    (and (buffer-live-p minibuffer) window
         (eq (window-buffer window) minibuffer))))

;;;;; Candidates

(defun elph-loogle--title (result stale input)
  "Return the group title of the hits of RESULT.
If STALE, RESULT is not the result of INPUT, which is being searched."
  (let* ((header (elph-loogle-result-header result))
         (title (if header
                    (string-remove-suffix
                     "." (car (split-string header "\n")))
                  (format "%d declarations"
                          (elph-loogle-result-count result)))))
    (concat title
            (when (elph-loogle-result-truncated-p result)
              (format " (first %d)"
                      (length (elph-loogle-result-hits result))))
            (when stale (format " (updating: %s)" input)))))

(defun elph-loogle--view (session input)
  "Return the candidates of SESSION for INPUT, a list of strings.
They come from the cached result of INPUT, or else from the last
result of SESSION, which is then stale."
  (let* ((cached (elph-loogle--session-cached session input))
         (result (or cached (elph-loogle--session-result session)))
         (stale (and result (not cached)
                     (not (equal (elph-loogle-result-query result) input))
                     (equal (elph-loogle--session-searching session) input)
                     input))
         (view (elph-loogle--session-view session)))
    (when cached
      (setf (elph-loogle--session-result session) cached))
    (if (and view (eq (nth 0 view) result) (equal (nth 1 view) stale))
        (nth 2 view)
      (let ((table (elph-loogle--session-table session))
            (candidates nil))
        (clrhash table)
        (when result
          (let ((title (elph-loogle--title result stale input)))
            (seq-doseq (hit (elph-loogle-result-hits result))
              (let ((name (elph-loogle-hit-name hit)))
                (unless (gethash name table)
                  (puthash name (cons hit title) table)
                  (push name candidates))))
            ;; A suggestion that is also a hit name is left out: the
            ;; candidate would be ambiguous.
            (dolist (suggestion (elph-loogle-result-suggestions result))
              (unless (gethash suggestion table)
                (puthash suggestion (cons 'suggestion "Did you mean") table)
                (push suggestion candidates)))))
        (setq candidates (nreverse candidates))
        (setf (elph-loogle--session-view session)
              (list result stale candidates))
        candidates))))

(defun elph-loogle--fontify-type (session type)
  "Return TYPE, a signature without its name, fontified if possible.
Results are remembered in SESSION."
  (with-memoization (gethash type (elph-loogle--session-fontified session))
    (if (fboundp 'elph-infoview-lean--fontify-lean)
        ;; `example' turns the signature into a whole command, which
        ;; parses better.
        (let ((fontified (ignore-errors
                           (elph-infoview-lean--fontify-lean
                            (concat "example " type)))))
          (if (and (stringp fontified)
                   (string-prefix-p "example " fontified))
              (substring fontified (length "example "))
            type))
      type)))

(defun elph-loogle--affixation (session candidates)
  "Return CANDIDATES of SESSION with their type and module as suffixes."
  (let ((width (window-width (or (active-minibuffer-window)
                                 (selected-window)))))
    (mapcar
     (lambda (candidate)
       (let ((entry (gethash (substring-no-properties candidate)
                             (elph-loogle--session-table session))))
         (if (not (consp (car entry)))
             (list candidate "" "")
           (let* ((hit (car entry))
                  (module (propertize (elph-loogle-hit-module hit)
                                      'face 'elph-loogle-module))
                  (room (- width (string-width candidate)
                           (string-width module) 8))
                  (type (elph-loogle-hit-type hit)))
             (list candidate ""
                   (concat
                    "  "
                    (if (> room 10)
                        (elph-loogle--fontify-type
                         session (truncate-string-to-width type room nil nil
                                                           "…"))
                      "")
                    "  " module))))))
     candidates)))

(defun elph-loogle--group (session candidate transform)
  "Return the group title of CANDIDATE of SESSION, or it if TRANSFORM."
  (if transform
      candidate
    (or (cdr (gethash (substring-no-properties candidate)
                      (elph-loogle--session-table session)))
        "")))

(defun elph-loogle--wait (session input)
  "Wait for the result of INPUT if the UI cannot be refreshed later.
Return when it arrives, after `elph-loogle-sync-wait' seconds, or on
input."
  (when (and (> elph-loogle-sync-wait 0)
             (elph-loogle--active-p session)
             (elph-loogle-query-ready-p input)
             (not (elph-loogle--session-cached session input))
             (not (elph-loogle--refresh session t)))
    (unless (equal (elph-loogle--session-searching session) input)
      (elph-loogle--send session input))
    (let ((deadline (+ (float-time) elph-loogle-sync-wait)))
      (while (and (equal (elph-loogle--session-searching session) input)
                  (< (float-time) deadline)
                  (not (input-pending-p)))
        (accept-process-output nil 0.02)))))

(defun elph-loogle--table (session)
  "Return the completion table of SESSION."
  (lambda (string predicate action)
    (pcase action
      ('metadata
       `(metadata
         (category . elph-loogle)
         (affixation-function
          . ,(lambda (candidates)
               (elph-loogle--affixation session candidates)))
         (group-function
          . ,(lambda (candidate transform)
               (elph-loogle--group session candidate transform)))
         (display-sort-function . identity)
         (cycle-sort-function . identity)))
      (`(boundaries . ,_) nil)
      (_
       (when (eq action t)
         (elph-loogle--wait session string))
       (let ((candidates (elph-loogle--view session string)))
         (when predicate
           (setq candidates (seq-filter predicate candidates)))
         (pcase action
           ('t (copy-sequence candidates))
           ('nil (and candidates string))
           ('lambda (and (member string candidates) t))))))))

;;;;; The pass-through completion style

(defun elph-loogle--literal-try (string table predicate point)
  "Leave STRING at POINT as it is, if TABLE with PREDICATE has candidates."
  (and (all-completions string table predicate)
       (cons string point)))

(defun elph-loogle--literal-all (string table predicate _point)
  "Return all the candidates of TABLE with PREDICATE for STRING.
They are not filtered by STRING: the table has chosen them for it."
  (let ((candidates (all-completions string table predicate)))
    (and candidates (nconc candidates 0))))

(add-to-list 'completion-styles-alist
             '(elph-loogle-literal
               elph-loogle--literal-try elph-loogle--literal-all
               "Candidates as the table gives them, for Loogle queries."))

(defconst elph-loogle--category-default
  '(elph-loogle (styles elph-loogle-literal))
  "Entry of `completion-category-defaults' for Loogle queries.")

(add-to-list 'completion-category-defaults elph-loogle--category-default)

;;;;; Searching while typing

(defun elph-loogle--status (session)
  "Show the status of SESSION at the end of its input."
  (when (buffer-live-p (elph-loogle--session-minibuffer session))
    (with-current-buffer (elph-loogle--session-minibuffer session)
      (let* ((input (elph-loogle--session-input session))
             (result (elph-loogle--session-result session))
             (current (and result (equal (elph-loogle-result-query result)
                                         input)))
             (text (cond
                    ((elph-loogle--session-searching session)
                     (propertize
                      (format "  [%s]"
                              (or (ignore-errors
                                    (elph-loogle--in-origin session
                                      (elph-loogle-backend-status)))
                                  "searching…"))
                      'face 'elph-loogle-status))
                    ((and current (elph-loogle-result-error result))
                     (propertize (format "  [%s]"
                                         (elph-loogle-result-error result))
                                 'face 'error))
                    ((and current
                          (equal (elph-loogle-result-hits result) []))
                     (propertize "  [no hits]" 'face 'elph-loogle-status))))
             (overlay (elph-loogle--session-overlay session)))
        (if (not text)
            (when overlay (overlay-put overlay 'after-string nil))
          (unless overlay
            (setq overlay (make-overlay (point-max) (point-max) nil t t))
            (overlay-put overlay 'priority 1100)
            (setf (elph-loogle--session-overlay session) overlay))
          (move-overlay overlay (point-max) (point-max))
          (put-text-property 0 1 'cursor t text)
          (overlay-put overlay 'after-string text))))))

(defun elph-loogle--refresh (session &optional check)
  "Have the completion UI of SESSION show the current candidates.
With CHECK, only return non-nil if some UI would be refreshed; see
`elph-loogle-refresh-functions'."
  (when (elph-loogle--active-p session)
    (with-selected-window (active-minibuffer-window)
      (with-current-buffer (elph-loogle--session-minibuffer session)
        (with-demoted-errors "Error refreshing the completion UI: %S"
          (run-hook-with-args-until-success 'elph-loogle-refresh-functions
                                            check))))))

(defun elph-loogle--cancel (session)
  "Cancel the debounce timer and the search in flight of SESSION."
  (when-let* ((timer (elph-loogle--session-timer session)))
    (cancel-timer timer))
  (when-let* ((cancel (elph-loogle--session-cancel session)))
    (ignore-errors (funcall cancel)))
  (setf (elph-loogle--session-timer session) nil
        (elph-loogle--session-cancel session) nil
        (elph-loogle--session-searching session) nil))

(defun elph-loogle--send (session query)
  "Search QUERY for SESSION, cancelling its previous search."
  (elph-loogle--cancel session)
  (setf (elph-loogle--session-searching session) query)
  (let* ((answered nil)
         (cancel
          (elph-loogle--in-origin session
            (elph-loogle-search
             query
             (lambda (result)
               (setq answered t)
               (when (equal (elph-loogle--session-searching session) query)
                 (setf (elph-loogle--session-result session) result
                       (elph-loogle--session-searching session) nil
                       (elph-loogle--session-cancel session) nil)
                 (elph-loogle--status session)
                 (elph-loogle--refresh session)))))))
    (unless answered
      (setf (elph-loogle--session-cancel session) cancel)))
  (elph-loogle--status session))

(defun elph-loogle--post-command (session)
  "Schedule the search of SESSION's input if it changed."
  (let ((input (minibuffer-contents-no-properties)))
    (unless (equal input (elph-loogle--session-input session))
      (setf (elph-loogle--session-input session) input)
      (when-let* ((timer (elph-loogle--session-timer session)))
        (cancel-timer timer)
        (setf (elph-loogle--session-timer session) nil))
      (cond
       ((let ((cached (elph-loogle--session-cached session input)))
          (when cached
            (setf (elph-loogle--session-result session) cached)
            t)))
       ((equal input (elph-loogle--session-searching session)))
       ((elph-loogle-query-ready-p input)
        (setf (elph-loogle--session-timer session)
              (run-with-timer
               (elph-loogle--in-origin session (elph-loogle-debounce-time))
               nil
               (lambda ()
                 (setf (elph-loogle--session-timer session) nil)
                 (when (and (elph-loogle--active-p session)
                            (equal input (elph-loogle--session-input
                                          session)))
                   (elph-loogle--send session input)))))))
      (elph-loogle--status session))))

(defun elph-loogle--restore-style ()
  "Make `elph-loogle-literal' the style of Loogle queries in this buffer.
The configurations that Orderless recommends clear
`completion-category-defaults', and Fido mode puts `flex' first in
each of its entries, which would filter the hits by the query.  An
entry of `completion-category-overrides' still wins."
  (unless (equal (assq 'elph-loogle completion-category-defaults)
                 elph-loogle--category-default)
    (setq-local completion-category-defaults
                (cons elph-loogle--category-default
                      (assq-delete-all 'elph-loogle
                                       (copy-sequence
                                        completion-category-defaults))))))

(defun elph-loogle--setup (session)
  "Set up the current minibuffer for SESSION."
  (setf (elph-loogle--session-minibuffer session) (current-buffer))
  (elph-loogle--restore-style)
  (add-hook 'post-command-hook
            (lambda () (elph-loogle--post-command session)) nil t)
  (elph-loogle--post-command session))

(defun elph-loogle--cleanup (session)
  "Release what SESSION holds once its minibuffer is exited."
  (elph-loogle--cancel session)
  (when-let* ((overlay (elph-loogle--session-overlay session)))
    (delete-overlay overlay)))

;;;;; Refreshing completion UIs

(defvar vertico--input)
(declare-function vertico--exhibit "ext:vertico")
(declare-function icomplete-exhibit "icomplete")
(declare-function icomplete-simple-completing-p "icomplete")
(defvar icomplete-mode)

(defun elph-loogle-refresh-vertico (check)
  "Refresh Vertico if it is active in this minibuffer.
If CHECK, only tell whether it is.  This is what Consult does."
  (when (and (boundp 'vertico--input) vertico--input
             (fboundp 'vertico--exhibit))
    (unless check
      (setq vertico--input t)
      (vertico--exhibit))
    t))

(defun elph-loogle-refresh-icomplete (check)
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

(defun elph-loogle-refresh-completions-buffer (check)
  "Update the *Completions* buffer if it is visible.
If CHECK, only tell whether it is."
  (when (get-buffer-window "*Completions*" 0)
    (unless check
      (let ((completion-auto-help t))
        (minibuffer-completion-help)))
    t))

;;;;; Readers

(defun elph-loogle--interpret (session string)
  "Return (QUERY SELECTED) for STRING, returned by `completing-read'.
STRING is a hit of the last result of SESSION, one of its suggestions,
or a query."
  (let ((result (elph-loogle--session-result session)))
    ;; A suggestion is a query, like anything but a hit.
    (if (and result
             (seq-find (lambda (hit)
                         (equal (elph-loogle-hit-name hit) string))
                       (elph-loogle-result-hits result)))
        (list (elph-loogle-result-query result) string)
      (list string nil))))

(defun elph-loogle-completing-read (prompt &optional initial)
  "Read a Loogle query with PROMPT and INITIAL input, searching as it is typed.
Return (QUERY SELECTED), see `elph-loogle-read-function'.  Without
`elph-loogle-live', read the query as plain text."
  (let ((defaults (elph-loogle--defaults)))
    (if (not elph-loogle-live)
        (let ((query (read-string prompt initial 'elph-loogle-history
                                  defaults)))
          (when (string-empty-p (string-trim query))
            (user-error "Empty Loogle query"))
          (list (string-trim query) nil))
      (let ((session (elph-loogle--make-session
                      :origin (current-buffer)
                      :backend elph-loogle-backend)))
        (unwind-protect
            (let ((string
                   (minibuffer-with-setup-hook
                       (:append (lambda () (elph-loogle--setup session)))
                     (completing-read prompt (elph-loogle--table session)
                                      nil nil initial 'elph-loogle-history
                                      defaults))))
              (when (string-empty-p (string-trim string))
                (user-error "Empty Loogle query"))
              (elph-loogle--interpret session (string-trim string)))
          (elph-loogle--cleanup session))))))

;;;; The command

;;;###autoload
(defun elph-loogle (query &optional selected new-buffer)
  "Search Loogle for QUERY and show the results.
Interactively, read the query with `elph-loogle-read-function', which
shows the hits while the query is typed.  SELECTED is the name of a
hit to select in the results, or nil.

The results are shown by `elph-loogle-show-results', in the buffer of
results that is reused from search to search, or in the current one
if this is a buffer of results.  With a prefix argument (NEW-BUFFER
non-nil), they are shown in a new buffer, which is kept."
  (interactive (append (funcall elph-loogle-read-function "Loogle: ")
                       (list current-prefix-arg)))
  (elph-loogle--search-and-show query selected new-buffer nil))

(defun elph-loogle--search-and-show (query selected new-buffer no-cache
                                           &optional navigating)
  "Search QUERY and show its results, as for `elph-loogle'.
SELECTED and NEW-BUFFER are as there.  If NO-CACHE, ask Loogle again.
NAVIGATING is passed to `elph-loogle--show'."
  (let ((buffer (current-buffer))
        (answered nil))
    (elph-loogle-search
     query
     (lambda (result)
       (setq answered t)
       (with-current-buffer (if (buffer-live-p buffer) buffer
                              (current-buffer))
         (elph-loogle--show query result selected new-buffer navigating)))
     no-cache)
    (unless answered
      (message "Searching Loogle for %s…" query))))

;;;; The buffer of results

;; `elph-loogle-show-results' shows the hits of a query in a buffer in
;; `elph-loogle-mode', one line per hit: its name, its type (cut to the
;; window's width) and its module.  Each line carries the hit in the
;; text property `elph-loogle-hit'.  The buffer remembers the buffer
;; where the search started (its "origin"), where `x' inserts a name and
;; `I' adds an import, and the queries shown in it before, for `l' and
;; `r'.  With `elph-loogle-show-infoview', the info view shows the hit
;; at point; see "Info view sources" below.

(defcustom elph-loogle-group-by-module nil
  "Whether the buffer of Loogle results groups hits under their module.
Without grouping, hits are in Loogle's order and each line ends with
the hit's module."
  :type 'boolean
  :group 'elph-loogle)

(defcustom elph-loogle-show-infoview t
  "Whether buffers of Loogle results show the hit at point in the info view.
If non-nil, `elph-infoview-mode' is turned on in a new buffer of
results, and the following info view displayed; see
`elph-infoview-display'."
  :type 'boolean
  :group 'elph-loogle)

(defcustom elph-loogle-display-buffer-action nil
  "Action of `display-buffer' for buffers of Loogle results.
See `pop-to-buffer'."
  :type 'sexp
  :group 'elph-loogle)

(defcustom elph-loogle-name-width 40
  "Maximal width of the column of names in buffers of Loogle results.
Longer names push their type to the right."
  :type 'natnum
  :group 'elph-loogle)

(defcustom elph-loogle-docs-url
  "https://leanprover-community.github.io/mathlib4_docs/"
  "Base URL of the documentation generated by doc-gen4.
The page of a declaration is the module's path below it, with the
declaration's name as anchor; see `elph-loogle-browse-docs'."
  :type 'string
  :group 'elph-loogle)

(defface elph-loogle-name '((t :inherit font-lock-function-name-face))
  "Face of the names of Loogle hits."
  :group 'elph-loogle)

(defface elph-loogle-heading '((t :inherit bold))
  "Face of the module headings in buffers of Loogle results."
  :group 'elph-loogle)

(defvar-local elph-loogle--query nil
  "In a buffer of Loogle results, the query shown.")

(defvar-local elph-loogle--result nil
  "In a buffer of Loogle results, the result shown.")

(defvar-local elph-loogle--origin nil
  "In a buffer of Loogle results, the buffer where the search started.")

(defvar-local elph-loogle--back nil
  "In a buffer of Loogle results, the queries shown before, latest first.")

(defvar-local elph-loogle--forward nil
  "In a buffer of Loogle results, the queries left by `elph-loogle-back'.")

(defvar-local elph-loogle--reusable nil
  "Non-nil in the buffer of Loogle results that searches reuse.")

;;;;; Fontifying signatures

(declare-function elph-infoview-lean--fontify-lean "elph-infoview-lean")
(declare-function elph-eglot-eldoc-fontify "elph-eglot")

(defun elph-loogle--fontifier ()
  "Return a function that fontifies a string of Lean code, or nil."
  (cond ((fboundp 'elph-infoview-lean--fontify-lean)
         #'elph-infoview-lean--fontify-lean)
        ((fboundp 'elph-eglot-eldoc-fontify) #'elph-eglot-eldoc-fontify)))

(defun elph-loogle-fontify-signatures (signatures &optional keyword)
  "Return SIGNATURES, a list of strings, fontified as Lean code.
Each signature is the part of a declaration after its keyword, such
as \"(n : ℕ) : ℕ\" or \"Nat.succ (n : ℕ) : ℕ\".  All are fontified
in one parse, each as a whole declaration `KEYWORD SIGNATURE := sorry'
\(KEYWORD defaults to \"example\"), so that no signature affects the
fontification of another.  Without ELPH's fontifier, return them as
they are."
  (if-let* (((consp signatures))
            (fontify (elph-loogle--fontifier)))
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

(defun elph-loogle--one-line (string)
  "Return STRING with its line breaks and indentation as single spaces."
  (replace-regexp-in-string "[ \t]*\n[ \t]*" " " string))

(defun elph-loogle--width ()
  "Return the width available for a line of results in the current buffer."
  (let ((window (or (get-buffer-window (current-buffer))
                    (selected-window))))
    (max 40 (1- (window-max-chars-per-line window)))))

(defun elph-loogle--insert-hit (hit type name-width indent module-p width)
  "Insert the line of HIT, whose type is TYPE, fontified and on one line.
The name is padded to NAME-WIDTH, the line starts with INDENT spaces
and, if MODULE-P, ends with the module, aligned to the right.  WIDTH
is the width of the line."
  (let* ((start (point))
         (name (elph-loogle-hit-name hit))
         (module (elph-loogle-hit-module hit))
         (module-width (if module-p (1+ (string-width module)) 0))
         (column (+ indent (max name-width (string-width name)) 2))
         (room (max 10 (- width column module-width 1))))
    (insert (make-string indent ?\s)
            (propertize name 'face 'elph-loogle-name))
    (insert (make-string (- column (current-column)) ?\s))
    (insert (propertize (truncate-string-to-width type room nil nil "…")
                        'help-echo (elph-loogle-hit-type hit)))
    (when module-p
      (insert (propertize " " 'display
                          `(space :align-to (- right ,module-width)))
              (propertize module 'face 'elph-loogle-module)))
    (insert "\n")
    (put-text-property start (point) 'elph-loogle-hit hit)))

(defun elph-loogle--insert-hits (hits)
  "Insert the lines of HITS, a vector, grouped by module if asked to.
See `elph-loogle-group-by-module'."
  (let* ((hits (append hits nil))
         (types (elph-loogle-fontify-signatures
                 (mapcar (lambda (hit)
                           (elph-loogle--one-line (elph-loogle-hit-type hit)))
                         hits)))
         (width (elph-loogle--width))
         (name-width (min elph-loogle-name-width
                          (apply #'max 0 (mapcar (lambda (hit)
                                                   (string-width
                                                    (elph-loogle-hit-name hit)))
                                                 hits)))))
    (if (not elph-loogle-group-by-module)
        (cl-loop for hit in hits for type in types
                 do (elph-loogle--insert-hit hit type name-width 0 t width))
      (let ((groups nil))
        ;; Modules in the order of their first hit.
        (cl-loop for hit in hits for type in types
                 for module = (elph-loogle-hit-module hit)
                 for group = (assoc module groups)
                 do (if group (push (cons hit type) (cdr group))
                      (push (list module (cons hit type)) groups)))
        (let ((first t))
          (dolist (group (nreverse groups))
            (unless first (insert "\n"))
            (setq first nil)
            (insert (propertize (car group) 'face 'elph-loogle-heading
                                'elph-loogle-heading (car group))
                    "\n")
            (dolist (entry (reverse (cdr group)))
              (elph-loogle--insert-hit (car entry) (cdr entry)
                                       (min name-width
                                            (- width 2))
                                       2 nil width))))))))

(defun elph-loogle--insert-error (result)
  "Insert the error of RESULT and buttons for its suggestions."
  (insert (propertize (elph-loogle-result-error result) 'face 'error) "\n")
  (when-let* ((suggestions (elph-loogle-result-suggestions result)))
    (insert "\nDid you mean:\n")
    (dolist (suggestion suggestions)
      (insert "  ")
      (insert-text-button suggestion
                          'action (lambda (_button)
                                    (elph-loogle--search-and-show
                                     suggestion nil nil nil))
                          'follow-link t
                          'help-echo (format "Search %s" suggestion))
      (insert "\n"))))

(defun elph-loogle--render (&optional selected)
  "Render the result of the current buffer of results.
Put point on the hit named SELECTED, or else on the first hit."
  (let ((inhibit-read-only t)
        (result elph-loogle--result))
    (erase-buffer)
    (cond
     ((elph-loogle-result-error result)
      (elph-loogle--insert-error result))
     ((zerop (length (elph-loogle-result-hits result)))
      (insert (propertize "No declarations found.\n"
                          'face 'elph-loogle-status)))
     (t (elph-loogle--insert-hits (elph-loogle-result-hits result))))
    (goto-char (point-min))
    (or (and selected (elph-loogle--goto-hit selected))
        (elph-loogle--goto-hit nil))))

(defun elph-loogle--goto-hit (name)
  "Move point to the name of the hit NAME, or the first hit if NAME is nil.
Return non-nil if there is such a hit."
  (let ((pos (point-min))
        (found nil))
    (while (and (not found) pos (< pos (point-max)))
      (let ((hit (get-text-property pos 'elph-loogle-hit)))
        (if (and hit (or (null name)
                         (equal (elph-loogle-hit-name hit) name)))
            (setq found pos)
          (setq pos (next-single-property-change pos 'elph-loogle-hit)))))
    (when found
      (goto-char found)
      (back-to-indentation)
      t)))

(defun elph-loogle--header-line ()
  "Return the header line of the current buffer of results."
  (let ((result elph-loogle--result))
    (concat
     "Loogle: " (or elph-loogle--query "")
     (cond
      ((null result) "")
      ((elph-loogle-result-error result)
       (propertize (concat "  —  " (elph-loogle-result-error result))
                   'face 'error))
      (t
       (let ((shown (length (elph-loogle-result-hits result)))
             (count (or (elph-loogle-result-count result)
                        (length (elph-loogle-result-hits result)))))
         (propertize
          (if (> count shown)
              (format "  —  %d of %d shown" shown count)
            (format "  —  %d declaration%s" count (if (= count 1) "" "s")))
          'face 'elph-loogle-status)))))))

(defun elph-loogle--buffer-name (query)
  "Return the name of a buffer of results of QUERY."
  (format "*elph-loogle: %s*" (truncate-string-to-width
                               (elph-loogle--one-line query) 40 nil nil "…")))

(defun elph-loogle--reusable-buffer ()
  "Return the buffer of results that searches reuse, creating it if needed."
  (or (seq-find (lambda (buffer)
                  (buffer-local-value 'elph-loogle--reusable buffer))
                (buffer-list))
      (with-current-buffer (generate-new-buffer "*elph-loogle*")
        (elph-loogle-mode)
        (setq elph-loogle--reusable t)
        (current-buffer))))

(declare-function elph-infoview-display "elph-infoview")
(defvar elph-infoview-mode)

(defun elph-loogle--show-infoview ()
  "Show the hit at point of the current buffer in the info view.
Turn on `elph-infoview-mode' and display the following view, if
`elph-loogle-show-infoview' and the info view is available."
  (when (and elph-loogle-show-infoview
             (require 'elph-infoview-lean nil t)
             (fboundp 'elph-infoview-display))
    (condition-case err
        (elph-infoview-display)
      (error (message "Cannot show the info view: %s"
                      (error-message-string err))))))

(defun elph-loogle-show-results (query result &optional selected new-buffer)
  "Show RESULT, that of the Loogle QUERY, in a buffer of results.
Put point on the hit named SELECTED, if any.  Called in a buffer of
results, show them there, as a new query of that buffer; otherwise in
the buffer that searches reuse, or in a new one if NEW-BUFFER.  The
current buffer is then the origin of the search, see `elph-loogle-mode'.
Return the buffer."
  (elph-loogle--show query result selected new-buffer nil))

(defun elph-loogle--show (query result selected new-buffer navigating)
  "Do the work of `elph-loogle-show-results', which see.
If NAVIGATING is nil, QUERY is a new query: the one shown before is
recorded for `elph-loogle-back'.  Otherwise this is going back or
forth in that history, which the caller maintains."
  (let* ((from (current-buffer))
         (in-results (derived-mode-p 'elph-loogle-mode))
         (origin (if in-results elph-loogle--origin from))
         (fresh nil)
         (buffer (cond (new-buffer
                        (setq fresh t)
                        (with-current-buffer (generate-new-buffer
                                              (elph-loogle--buffer-name query))
                          (elph-loogle-mode)
                          (current-buffer)))
                       (in-results from)
                       (t (let ((buffer (elph-loogle--reusable-buffer)))
                            (setq fresh (null (buffer-local-value
                                               'elph-loogle--query buffer)))
                            buffer)))))
    (with-current-buffer buffer
      (when (buffer-live-p origin)
        (setq elph-loogle--origin origin
              default-directory (buffer-local-value 'default-directory
                                                    origin)))
      (when (and (not navigating) elph-loogle--query
                 (not (equal query elph-loogle--query)))
        (push elph-loogle--query elph-loogle--back)
        (setq elph-loogle--forward nil))
      (setq elph-loogle--query query
            elph-loogle--result result)
      (let ((name (elph-loogle--buffer-name query)))
        (unless (string-prefix-p name (buffer-name))
          (rename-buffer name t)))
      (elph-loogle--render selected)
      (unless in-results
        (elph-loogle--scratch-attach origin))
      (with-demoted-errors "Cannot prepare Lean's view of the hits: %S"
        (elph-loogle--scratch-ensure))
      (dolist (window (get-buffer-window-list buffer nil t))
        (set-window-point window (point))))
    (unless (eq buffer from)
      (pop-to-buffer buffer elph-loogle-display-buffer-action))
    (with-current-buffer buffer
      (if (and fresh (eq (window-buffer) buffer))
          (elph-loogle--show-infoview)
        (elph-loogle--follow)))
    buffer))

(declare-function elph-infoview--post-command "elph-infoview")

(defun elph-loogle--follow ()
  "Have the info view follow point in the current buffer of results.
For moves that are not commands of this buffer, such as `next-error'."
  (when (and (bound-and-true-p elph-infoview-mode)
             (fboundp 'elph-infoview--post-command))
    (elph-infoview--post-command)))

;;;;; Navigation

(defun elph-loogle-hit-at (&optional pos)
  "Return the Loogle hit at POS (default: point), or nil."
  (get-text-property (or pos (point)) 'elph-loogle-hit))

(defun elph-loogle--hit-or-error ()
  "Return the hit at point, or signal a user error."
  (or (elph-loogle-hit-at)
      (and (> (point) (point-min)) (bolp)
           (elph-loogle-hit-at (1- (point))))
      (user-error "No Loogle hit here")))

(defun elph-loogle--move (n)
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
        (when (elph-loogle-hit-at)
          (setq moved t)))
      (cl-decf count))
    (if moved
        (progn (back-to-indentation) t)
      (goto-char pos)
      nil)))

(defun elph-loogle-next (&optional n)
  "Move to the Nth next hit."
  (interactive "p" elph-loogle-mode)
  (unless (elph-loogle--move (or n 1))
    (user-error "No more Loogle hits")))

(defun elph-loogle-previous (&optional n)
  "Move to the Nth previous hit."
  (interactive "p" elph-loogle-mode)
  (unless (elph-loogle--move (- (or n 1)))
    (user-error "No previous Loogle hit")))

(defun elph-loogle--next-error (n &optional reset)
  "Move N hits forward, as `next-error-function'.
If RESET, start from the first hit."
  (if reset
      (progn
        (unless (elph-loogle--goto-hit nil)
          (user-error "No Loogle hits"))
        (when (> n 1)
          (unless (elph-loogle--move (1- n))
            (user-error "No more Loogle hits"))))
    (unless (elph-loogle--move n)
      (user-error (if (< n 0) "No previous Loogle hit" "No more Loogle hits"))))
  (let ((window (or (get-buffer-window (current-buffer))
                    (display-buffer (current-buffer)
                                    elph-loogle-display-buffer-action))))
    (when (windowp window)
      (set-window-point window (point))))
  (elph-loogle--follow))

;;;;; Acting on hits

(defun elph-loogle--origin-or-error ()
  "Return the live origin buffer of the current results, or signal."
  (if (buffer-live-p elph-loogle--origin)
      elph-loogle--origin
    (user-error "The buffer where this search started is gone")))

(defun elph-loogle-copy-name (hit)
  "Copy the name of HIT, the hit at point, to the kill ring."
  (interactive (list (elph-loogle--hit-or-error)) elph-loogle-mode)
  (kill-new (elph-loogle-hit-name hit))
  (message "Copied %s" (elph-loogle-hit-name hit)))

(defun elph-loogle-insert-name (hit)
  "Insert the name of HIT, the hit at point, in the buffer of the search.
It is inserted at point there, as seen in a window showing it."
  (interactive (list (elph-loogle--hit-or-error)) elph-loogle-mode)
  (let* ((origin (elph-loogle--origin-or-error))
         (window (get-buffer-window origin t))
         (name (elph-loogle-hit-name hit)))
    (if window
        (with-selected-window window (insert name))
      (with-current-buffer origin (insert name)))
    (message "Inserted %s in %s" name (buffer-name origin))))

(defconst elph-loogle--header-command-regexp
  (rx bol (or "module" "prelude"
              (seq (? (or "public" "private") (+ blank))
                   (? "meta" (+ blank))
                   "import"))
      symbol-end)
  "Regexp of the commands of a Lean file's header.")

(defun elph-loogle--skip-comments ()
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

(defun elph-loogle--header-end ()
  "Return the end of the header of the current Lean buffer.
That is the end of its last `module', `prelude' or `import' line, or
nil if there is none.  Leave point after the comments that follow it."
  (goto-char (point-min))
  (let ((end nil))
    (elph-loogle--skip-comments)
    (while (and (not (eobp)) (looking-at elph-loogle--header-command-regexp))
      (setq end (line-end-position))
      (forward-line 1)
      (elph-loogle--skip-comments))
    end))

(defun elph-loogle--imported-p (module)
  "Return non-nil if the header of the current buffer imports MODULE."
  (save-excursion
    (let ((end (or (elph-loogle--header-end) (point-min)))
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

(defun elph-loogle-add-import (module &optional buffer)
  "Add `import MODULE' to the header of BUFFER (default: current buffer).
It goes after the last line of the header (`module', `prelude' or
`import'), or before the first command if there is none.  This is a
plain `import', also in files of the module system.  Do nothing if
MODULE is already imported.  Return non-nil if the import was added."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (save-restriction
        (widen)
        (unless (elph-loogle--imported-p module)
          (let ((end (elph-loogle--header-end)))
            (if end
                (progn (goto-char end)
                       (insert "\nimport " module))
              ;; No header: before the first command, after the
              ;; comments at the top.
              (goto-char (point-min))
              (elph-loogle--skip-comments)
              (forward-line 0)
              (insert "import " module "\n")))
          t)))))

(defun elph-loogle-import-module (hit)
  "Import the module of HIT, the hit at point, in the buffer of the search."
  (interactive (list (elph-loogle--hit-or-error)) elph-loogle-mode)
  (let ((origin (elph-loogle--origin-or-error))
        (module (elph-loogle-hit-module hit)))
    (if (elph-loogle-add-import module origin)
        (message "Added import %s to %s" module (buffer-name origin))
      (message "%s already imports %s" (buffer-name origin) module))))

(defun elph-loogle-docs-url (hit)
  "Return the URL of the doc-gen4 page of HIT, under `elph-loogle-docs-url'."
  (concat (file-name-as-directory elph-loogle-docs-url)
          (mapconcat #'url-hexify-string
                     (split-string (elph-loogle-hit-module hit) "\\.")
                     "/")
          ".html#" (url-hexify-string (elph-loogle-hit-name hit))))

(defun elph-loogle-browse-docs (hit)
  "Browse the documentation page of HIT, the hit at point.
See `elph-loogle-docs-url'."
  (interactive (list (elph-loogle--hit-or-error)) elph-loogle-mode)
  (browse-url (elph-loogle-docs-url hit)))

;;;;; Going to definitions

(defvar elph-loogle-goto-definition-functions
  (list #'elph-loogle-goto-source)
  "Functions that show the definition of a Loogle hit.
Each is called with the hit, in the buffer of results, and returns
non-nil if it handles it (it may do so asynchronously).  They are
tried in turn, until one does.")

(defcustom elph-loogle-source-path-command
  '("lake" "env" "printenv" "LEAN_SRC_PATH")
  "Command that prints the source path of a Lean project.
It runs in the project's root and prints directories separated by
`path-separator', relative to the root or absolute."
  :type '(repeat string)
  :group 'elph-loogle)

(defcustom elph-loogle-toolchain-prefix-command
  '("lake" "env" "lean" "--print-prefix")
  "Command that prints the prefix of the Lean toolchain.
The sources of `Init', `Std' and `Lean' are under its `src/lean'.  It
runs in the project's root."
  :type '(repeat string)
  :group 'elph-loogle)

(defcustom elph-loogle-command-timeout 10
  "Seconds to wait for `elph-loogle-source-path-command' and the like."
  :type 'number
  :group 'elph-loogle)

(defvar elph-loogle--source-paths (make-hash-table :test #'equal)
  "Source directories of Lean projects, by root directory.")

(defun elph-loogle--project-root (&optional directory)
  "Return the root of the Lean project of DIRECTORY, or nil.
DIRECTORY defaults to `default-directory'."
  (let ((directory (or directory default-directory)))
    (when-let* ((root (or (locate-dominating-file directory "lean-toolchain")
                          (locate-dominating-file directory "lakefile.lean")
                          (locate-dominating-file directory "lakefile.toml"))))
      (file-name-as-directory (expand-file-name root)))))

(defun elph-loogle--command-output (command directory)
  "Return the output of COMMAND run in DIRECTORY, trimmed, or nil.
Give up after `elph-loogle-command-timeout' seconds, or if COMMAND
fails."
  (let* ((default-directory directory)
         (buffer (generate-new-buffer " *elph-loogle-command*" t))
         (stderr (generate-new-buffer " *elph-loogle-stderr*" t))
         (process (condition-case nil
                      (make-process :name "elph-loogle-command"
                                    :buffer buffer :stderr stderr
                                    :command command :noquery t
                                    :connection-type 'pipe
                                    :sentinel #'ignore)
                    (error nil))))
    (unwind-protect
        (when process
          (let ((deadline (+ (float-time) elph-loogle-command-timeout)))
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

(defun elph-loogle-source-path (&optional directory)
  "Return the directories of Lean sources for the project of DIRECTORY.
They are those of `elph-loogle-source-path-command' and the sources of
the toolchain, see `elph-loogle-toolchain-prefix-command'.  The answer
is remembered per project root, unless it is empty."
  (let* ((directory (or directory default-directory))
         (root (or (elph-loogle--project-root directory)
                   (file-name-as-directory (expand-file-name directory)))))
    (or (gethash root elph-loogle--source-paths)
        (let* ((path (elph-loogle--command-output
                      elph-loogle-source-path-command root))
               (prefix (elph-loogle--command-output
                        elph-loogle-toolchain-prefix-command root))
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
            (puthash root dirs elph-loogle--source-paths))
          dirs))))

(defun elph-loogle--unquote (component)
  "Return COMPONENT, a component of a Lean name, without «»."
  (if (string-match "\\`«\\(.*\\)»\\'" component)
      (match-string 1 component)
    component))

(defun elph-loogle-module-file (module &optional directory)
  "Return the source file of MODULE, a Lean module name, or nil.
It is looked for in `elph-loogle-source-path' of DIRECTORY."
  (let ((relative (concat (mapconcat #'elph-loogle--unquote
                                     (split-string module "\\.")
                                     "/")
                          ".lean")))
    (seq-some (lambda (dir)
                (let ((file (expand-file-name relative dir)))
                  (and (file-readable-p file) file)))
              (elph-loogle-source-path directory))))

(defun elph-loogle--last-component (name)
  "Return the last component of the Lean NAME, without «»."
  (elph-loogle--unquote
   (if (string-match "\\(«[^»]*»\\|[^.]+\\)\\'" name)
       (match-string 1 name)
     name)))

(defun elph-loogle--declaration-regexp (prefix last)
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

(defun elph-loogle--find-declaration (name)
  "Return the position of the declaration of NAME in the current buffer.
Look for a declaration of its full name, then of its last component
in any namespace, then for any occurrence of that component.  Return
nil if there is none."
  (let* ((last (elph-loogle--last-component name))
         (case-fold-search nil))
    (save-excursion
      (cl-loop
       for regexp in
       (list (elph-loogle--declaration-regexp
              (regexp-quote (string-remove-suffix last
                                                  (string-remove-suffix
                                                   "»" name)))
              (regexp-quote last))
             (elph-loogle--declaration-regexp
              "\\(?:[^[:space:]]*\\.\\)?" (regexp-quote last))
             (concat "\\(?:^\\|[^[:alnum:]_'.!?]\\)\\("
                     (regexp-quote last)
                     "\\)\\(?:[^[:alnum:]_'!?]\\|$\\)"))
       do (goto-char (point-min))
       when (re-search-forward regexp nil t)
       return (match-beginning 1)))))

(defun elph-loogle-goto-source (hit)
  "Visit the declaration of HIT in the source of its module.
The module's file is found with `elph-loogle-module-file'.  Return
non-nil if it is found."
  (message "Looking for the source of %s…" (elph-loogle-hit-module hit))
  (when-let* ((file (elph-loogle-module-file (elph-loogle-hit-module hit))))
    (message nil)
    (let ((buffer (find-file-noselect file)))
      (xref-push-marker-stack)
      (pop-to-buffer buffer)
      (when-let* ((pos (elph-loogle--find-declaration
                        (elph-loogle-hit-name hit))))
        (unless (<= (point-min) pos (point-max))
          (widen))
        (goto-char pos))
      t)))

(defun elph-loogle-goto-definition (hit)
  "Show the definition of HIT, the hit at point.
See `elph-loogle-goto-definition-functions'."
  (interactive (list (elph-loogle--hit-or-error)) elph-loogle-mode)
  (unless (run-hook-with-args-until-success
           'elph-loogle-goto-definition-functions hit)
    (user-error "Cannot find the source of %s (module %s)"
                (elph-loogle-hit-name hit) (elph-loogle-hit-module hit))))

;;;;; Searching again

(defun elph-loogle-search-again (query &optional selected)
  "Search QUERY and show its results in this buffer.
Interactively, read it with `elph-loogle-read-function', starting from
the query shown."
  (interactive (funcall elph-loogle-read-function "Loogle: "
                        elph-loogle--query)
               elph-loogle-mode)
  (elph-loogle--search-and-show query selected nil nil))

(defun elph-loogle--revert (&rest _)
  "Search the query of this buffer again, asking Loogle, not the cache.
Point stays on the same hit, if it is still there."
  (when elph-loogle--query
    (elph-loogle--search-and-show
     elph-loogle--query
     (when-let* ((hit (elph-loogle-hit-at)))
       (elph-loogle-hit-name hit))
     nil t t)))

(defun elph-loogle-back ()
  "Show the results of the query shown before this one."
  (interactive nil elph-loogle-mode)
  (unless elph-loogle--back
    (user-error "No earlier Loogle query"))
  (let ((query (pop elph-loogle--back)))
    (push elph-loogle--query elph-loogle--forward)
    (elph-loogle--search-and-show query nil nil nil t)))

(defun elph-loogle-forward ()
  "Show the results of the query left by `elph-loogle-back'."
  (interactive nil elph-loogle-mode)
  (unless elph-loogle--forward
    (user-error "No later Loogle query"))
  (let ((query (pop elph-loogle--forward)))
    (push elph-loogle--query elph-loogle--back)
    (elph-loogle--search-and-show query nil nil nil t)))

;;;;; The mode

(defvar-keymap elph-loogle-mode-map
  :doc "Keymap of `elph-loogle-mode'."
  :parent special-mode-map
  "n" #'elph-loogle-next
  "p" #'elph-loogle-previous
  "RET" #'elph-loogle-goto-definition
  "o" #'elph-loogle-browse-docs
  "w" #'elph-loogle-copy-name
  "x" #'elph-loogle-insert-name
  "I" #'elph-loogle-import-module
  "s" #'elph-loogle-search-again
  "l" #'elph-loogle-back
  "r" #'elph-loogle-forward)

(define-derived-mode elph-loogle-mode special-mode "Loogle"
  "Major mode of the results of Loogle searches.

Each line is a hit: a declaration, its type and its module.  With
`elph-loogle-show-infoview', the info view shows what Lean knows of
the hit at point.  `next-error' (\\[next-error]) steps through hits.
The buffer where the search started, its origin, is where
\\[elph-loogle-insert-name] inserts names and \\[elph-loogle-import-module] adds imports.

\\{elph-loogle-mode-map}"
  :group 'elph-loogle
  (setq-local truncate-lines t
              header-line-format '(:eval (elph-loogle--header-line))
              revert-buffer-function #'elph-loogle--revert
              next-error-function #'elph-loogle--next-error
              elph-infoview-location-function #'elph-loogle--location)
  (add-hook 'kill-buffer-hook #'elph-loogle--results-killed nil t)
  (buffer-disable-undo))

(defun elph-loogle--location ()
  "Return where the info view locates point: the start of the hit's name.
Elsewhere, return point.  See `elph-infoview-location-function'."
  (if (elph-loogle-hit-at)
      (save-excursion (back-to-indentation) (point))
    (point)))

;;;; The scratch document

;; The Lean server cannot be asked about a constant by name, only about
;; positions in open documents.  So that the info view can show what
;; Lean knows of a hit, ELPH keeps a hidden document per project, which
;; the server elaborates like any file:
;;
;;   import Mathlib.Order.Basic      -- the header of the origin buffer
;;
;;   #check Nat.succ_le_iff           -- one line per hit
;;   #check Nat.succ_le_of_lt
;;
;; It is a buffer in `elph-mode' visiting ROOT/.lake/elph/Loogle.lean
;; (`elph-loogle-scratch-file'), never saved: nothing is written to
;; disk.  Its name starts with a space, which hides it; Eglot manages
;; it all the same, since it visits a file of a project that has a
;; server.  Requests about a hit go to the position of its name there,
;; through `elph-rpc', so any LSP client works.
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
;; project, or after `elph-loogle-scratch-idle-time' without use, and
;; made again when needed.

(defcustom elph-loogle-scratch-imports 'origin
  "What the scratch document of Loogle hits imports.
The info view shows what Lean says of a hit, from a hidden document
that checks each hit under these imports (see the section \"The
scratch document\" of elph-loogle.el):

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
  :group 'elph-loogle)

(defcustom elph-loogle-scratch-idle-time 600
  "Seconds after which an unused scratch document of Loogle hits is closed.
The language server elaborates the document in a worker process of its
own, which holds the imports of the origin file: for Mathlib, several
hundred megabytes.  It is also closed when the last buffer of results
of its project is killed.  If nil, only then."
  :type '(choice (const :tag "Only with the last buffer of results" nil)
                 (number :tag "Seconds"))
  :group 'elph-loogle)

(defcustom elph-loogle-scratch-file ".lake/elph/Loogle.lean"
  "File name of the scratch document of Loogle hits, relative to the root.
The document is never saved: the name only tells the language server
which project and configuration the document belongs to."
  :type 'string
  :group 'elph-loogle)

(defface elph-loogle-unavailable '((t :inherit shadow))
  "Face of Loogle hits that the origin buffer's imports do not know."
  :group 'elph-loogle)

(defvar elph-loogle--scratches (make-hash-table :test #'equal)
  "The live scratch documents, by project root.")

;; In buffers of results:

(defvar-local elph-loogle--scratch-root nil
  "In a buffer of results, the project root of its scratch document.
Nil if no language server managed the origin buffer.")

(defvar-local elph-loogle--scratch-base nil
  "In a buffer of results, the header of its origin buffer, a string.")

;; In scratch documents:

(defvar-local elph-loogle--scratch-header nil
  "In a scratch document, its header, as last written.")

(defvar-local elph-loogle--scratch-markers nil
  "In a scratch document, the markers of the hits' names, by name.")

(defvar-local elph-loogle--scratch-body nil
  "In a scratch document, a marker at the start of its body.")

(defvar-local elph-loogle--scratch-dirty nil
  "Non-nil in a scratch document changed since the server finished it.")

(defvar-local elph-loogle--scratch-failed nil
  "In a scratch document, the names that Lean does not know, by name.
The values are the error messages.")

(defvar-local elph-loogle--scratch-header-error nil
  "In a scratch document, the error of its header, if the server gave one.
For example, a module it imports does not exist.")

(defvar-local elph-loogle--scratch-timer nil
  "In a scratch document, the timer that closes it when unused.")

(defvar elph-prepare-infoview)
(defvar elph-mode-hook)
(defvar elph-semantic-highlighting)
(defvar elph-infoview-location-function)
(declare-function elph-mode "elph")
(declare-function elph-progress-frontier "elph-progress")

;;;;; Headers and bodies

(defun elph-loogle-scratch-header (&optional buffer)
  "Return the header of the Lean BUFFER (default: current buffer), a string.
It runs from the start of the buffer, comments included, to the end of
its last `module', `prelude' or `import' command; it is empty if there
is none."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (save-restriction
        (widen)
        (if-let* ((end (elph-loogle--header-end)))
            (buffer-substring-no-properties (point-min) end)
          "")))))

(defun elph-loogle--scratch-header-for (base hits)
  "Return the header of a scratch document checking HITS.
BASE is the header of the origin buffer; see `elph-loogle-scratch-imports'."
  (pcase elph-loogle-scratch-imports
    ('origin+hits
     (with-temp-buffer
       (insert base)
       (let ((modules nil))
         (seq-doseq (hit hits)
           (let ((module (elph-loogle-hit-module hit)))
             (unless (or (member module modules)
                         (string-empty-p module)
                         (not (elph-loogle-checkable-p
                               (elph-loogle-hit-name hit)))
                         (elph-loogle--imported-p module))
               (push module modules))))
         (dolist (module (nreverse modules))
           (goto-char (point-max))
           (unless (or (bobp) (bolp)) (insert "\n"))
           (insert "import " module))
         (buffer-string))))
    ((and (pred consp) modules)
     (mapconcat (lambda (module) (concat "import " module)) modules "\n"))
    (_ base)))

(defun elph-loogle-checkable-p (name)
  "Return non-nil if NAME, a Loogle hit's name, can be referenced in Lean.
Private names (`_private.…'), and names with numeric or hygienic
components, cannot."
  (not (or (string-empty-p name)
           (string-prefix-p "_private." name)
           (string-match-p "\\(?:\\`\\|\\.\\)[0-9]+\\(?:\\.\\|\\'\\)" name)
           (string-match-p "_@\\|_hyg\\." name))))

(defun elph-loogle--scratch-write (header hits)
  "Make the current scratch document check HITS under HEADER.
The header is rewritten only if it changed, so that the server keeps
its imports; the body is replaced."
  (let ((inhibit-read-only t))
    (save-excursion
      (save-restriction
        (widen)
        (unless (and elph-loogle--scratch-body
                     (equal header elph-loogle--scratch-header))
          (erase-buffer)
          (insert header "\n\n")
          (if elph-loogle--scratch-body
              (set-marker elph-loogle--scratch-body (point))
            (setq elph-loogle--scratch-body (point-marker)))
          (setq elph-loogle--scratch-header header))
        (delete-region elph-loogle--scratch-body (point-max))
        (goto-char elph-loogle--scratch-body)
        (maphash (lambda (_ marker) (set-marker marker nil))
                 elph-loogle--scratch-markers)
        (clrhash elph-loogle--scratch-markers)
        (clrhash elph-loogle--scratch-failed)
        (setq elph-loogle--scratch-header-error nil)
        (seq-doseq (hit hits)
          (let ((name (elph-loogle-hit-name hit)))
            (unless (gethash name elph-loogle--scratch-markers)
              (if (elph-loogle-checkable-p name)
                  (progn
                    (insert "#check ")
                    (puthash name (point-marker) elph-loogle--scratch-markers)
                    (insert name "\n"))
                (insert "-- " name " (cannot be referenced)\n")))))))
    (setq elph-loogle--scratch-dirty t)
    (set-buffer-modified-p nil)))

(defun elph-loogle--scratch-serves-p (scratch hits header)
  "Return non-nil if SCRATCH checks every hit of HITS under HEADER."
  (with-current-buffer scratch
    (and (equal header elph-loogle--scratch-header)
         (seq-every-p (lambda (hit)
                        (let ((name (elph-loogle-hit-name hit)))
                          (or (not (elph-loogle-checkable-p name))
                              (gethash name elph-loogle--scratch-markers))))
                      hits))))

;;;;; Making and closing the document

(defun elph-loogle--scratch-p (&optional buffer)
  "Return non-nil if BUFFER (default: current buffer) is a scratch document."
  (and (buffer-local-value 'elph-loogle--scratch-markers
                           (or buffer (current-buffer)))
       t))

(defun elph-loogle--scratch-no-save ()
  "Pretend to save the scratch document; a `write-contents-functions' hook."
  (set-buffer-modified-p nil)
  t)

(defun elph-loogle--scratch-killed ()
  "Forget the scratch document of the current buffer, which is killed."
  (when elph-loogle--scratch-timer
    (cancel-timer elph-loogle--scratch-timer))
  (maphash (lambda (root buffer)
             (when (eq buffer (current-buffer))
               (remhash root elph-loogle--scratches)))
           elph-loogle--scratches))

(defun elph-loogle--connection (buffer)
  "Return the connection of the language server managing BUFFER, or nil."
  (with-current-buffer buffer
    (cdr (elph-rpc--context))))

(defun elph-loogle--scratch-create (root origin)
  "Make the scratch document of the project ROOT, or return nil.
ORIGIN is a buffer managed by Eglot: the document is managed by the
same server, or not made."
  (let* ((file (expand-file-name elph-loogle-scratch-file root))
         (buffer (generate-new-buffer
                  (format " *elph-loogle-scratch %s*"
                          (abbreviate-file-name root)))))
    (with-current-buffer buffer
      (setq default-directory root
            buffer-file-name file
            buffer-file-truename (abbreviate-file-name file))
      ;; The mode's hooks run below, once the buffer is set up, but not
      ;; the user's: they are for files the user edits.  The info view
      ;; and semantic highlighting are of no use here.
      (let ((elph-prepare-infoview nil))
        (delay-mode-hooks (elph-mode)))
      (setq elph-loogle--scratch-markers (make-hash-table :test #'equal)
            elph-loogle--scratch-failed (make-hash-table :test #'equal)
            buffer-offer-save nil
            buffer-auto-save-file-name nil)
      (setq-local elph-semantic-highlighting nil
                  create-lockfiles nil
                  make-backup-files nil
                  backup-inhibited t)
      (add-hook 'write-contents-functions #'elph-loogle--scratch-no-save nil t)
      (add-hook 'kill-buffer-hook #'elph-loogle--scratch-killed nil t)
      (let ((elph-mode-hook nil)
            (prog-mode-hook nil))
        ;; Runs `after-change-major-mode-hook', where Eglot starts
        ;; managing the buffer if a server runs for the project.
        (run-mode-hooks))
      (set-buffer-modified-p nil))
    (if (let ((connection (elph-loogle--connection buffer)))
          (and connection
               (eq connection (elph-loogle--connection origin))))
        (puthash root buffer elph-loogle--scratches)
      (kill-buffer buffer)
      nil)))

(defun elph-loogle--scratch-touch (scratch)
  "Note that SCRATCH is used: restart its idle timer."
  (with-current-buffer scratch
    (when elph-loogle--scratch-timer
      (cancel-timer elph-loogle--scratch-timer))
    (setq elph-loogle--scratch-timer
          (and elph-loogle-scratch-idle-time
               (run-with-timer elph-loogle-scratch-idle-time nil
                               (lambda ()
                                 (when (buffer-live-p scratch)
                                   (kill-buffer scratch))))))))

(defun elph-loogle--scratch-attach (origin)
  "Let the current buffer of results use a scratch document for ORIGIN.
That is if a language server manages ORIGIN, a buffer of a Lean
project.  Otherwise, the buffer has no scratch document."
  (setq elph-loogle--scratch-root nil
        elph-loogle--scratch-base nil)
  (when-let* (((buffer-live-p origin))
              ((with-current-buffer origin (elph-rpc-available-p)))
              (root (with-current-buffer origin
                      (elph-loogle--project-root))))
    (setq elph-loogle--scratch-root root
          elph-loogle--scratch-base (elph-loogle-scratch-header origin))))

(defun elph-loogle--scratch-origin (root)
  "Return a live buffer managed by a language server in the project ROOT."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (derived-mode-p 'elph-mode)
                     (not (elph-loogle--scratch-p))
                     (equal (elph-loogle--project-root) root)
                     (elph-rpc-available-p))))
            (let ((buffers (buffer-list)))
              (if (buffer-live-p elph-loogle--origin)
                  (cons elph-loogle--origin buffers)
                buffers))))

(defun elph-loogle-scratch (&optional name)
  "Return the scratch document of the current buffer of results, or nil.
Make it if needed, and bring it up to date with the buffer's hits: if
NAME is non-nil, so that it has the line of the hit NAME; otherwise so
that it serves every hit.  Return nil if the buffer has no scratch
document, see `elph-loogle--scratch-attach'."
  (when-let* ((root elph-loogle--scratch-root)
              (result elph-loogle--result)
              (hits (elph-loogle-result-hits result))
              ((> (length hits) 0))
              (scratch (or (let ((buffer (gethash root elph-loogle--scratches)))
                             (and (buffer-live-p buffer) buffer))
                           (when-let* ((origin (elph-loogle--scratch-origin
                                                root)))
                             (elph-loogle--scratch-create root origin)))))
    (let ((header (elph-loogle--scratch-header-for elph-loogle--scratch-base
                                                   hits)))
      (unless (if name
                  (with-current-buffer scratch
                    (and (equal header elph-loogle--scratch-header)
                         (or (not (elph-loogle-checkable-p name))
                             (gethash name elph-loogle--scratch-markers))))
                (elph-loogle--scratch-serves-p scratch hits header))
        (with-current-buffer scratch
          (elph-loogle--scratch-write header hits))
        (elph-loogle--dim-unavailable))
      (elph-loogle--scratch-touch scratch)
      scratch)))

(defun elph-loogle--scratch-ensure ()
  "Bring the scratch document of the current buffer of results up to date.
Done when results are shown, so that Lean starts elaborating them."
  (elph-loogle-scratch))

(defun elph-loogle-scratch-marker (hit)
  "Return the marker of the name of HIT in its scratch document, or nil.
HIT is a hit of the current buffer of results.  Nil if the buffer has
no scratch document, or HIT cannot be referenced."
  (let ((name (elph-loogle-hit-name hit)))
    (when-let* (((elph-loogle-checkable-p name))
                (scratch (elph-loogle-scratch name)))
      (gethash name (buffer-local-value 'elph-loogle--scratch-markers
                                        scratch)))))

(defun elph-loogle--served-buffers (scratch)
  "Return the live buffers of results that SCRATCH serves."
  (let ((root (cl-loop for root being the hash-keys of elph-loogle--scratches
                       using (hash-values buffer)
                       when (eq buffer scratch) return root)))
    (seq-filter
     (lambda (buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'elph-loogle-mode)
              root
              (equal elph-loogle--scratch-root root)
              elph-loogle--result
              (elph-loogle--scratch-serves-p
               scratch (elph-loogle-result-hits elph-loogle--result)
               (elph-loogle--scratch-header-for
                elph-loogle--scratch-base
                (elph-loogle-result-hits elph-loogle--result))))))
     (buffer-list))))

(defun elph-loogle--results-killed ()
  "Close the scratch document of this buffer if no other buffer uses it.
Meant for the `kill-buffer-hook' of buffers of results."
  (when-let* ((root elph-loogle--scratch-root)
              (scratch (gethash root elph-loogle--scratches))
              ((buffer-live-p scratch))
              ((not (seq-some
                     (lambda (buffer)
                       (and (not (eq buffer (current-buffer)))
                            (equal (buffer-local-value 'elph-loogle--scratch-root
                                                       buffer)
                                   root)))
                     (buffer-list)))))
    (kill-buffer scratch)))

;;;;; What Lean says

(defconst elph-loogle--unknown-regexp
  "unknown \\(?:identifier\\|constant\\)"
  "Regexp of Lean's errors about a name it does not know (case ignored).")

(defun elph-loogle--line-name-table (scratch)
  "Return a hash table of SCRATCH's checked names, by line from 0."
  (with-current-buffer scratch
    (let ((table (make-hash-table)))
      (save-restriction
        (widen)
        (maphash (lambda (name marker)
                   (puthash (1- (line-number-at-pos marker t)) name table))
                 elph-loogle--scratch-markers))
      table)))

(defun elph-loogle--scratch-published (buffer diagnostics)
  "Record the names of the scratch document BUFFER that Lean does not know.
DIAGNOSTICS are those the server published for it; see
`elph-rpc-publish-diagnostics-functions'.  Dim these hits in the
buffers of results it serves."
  (when (elph-loogle--scratch-p buffer)
    (let ((lines (elph-loogle--line-name-table buffer))
          (case-fold-search t))
      (with-current-buffer buffer
        (clrhash elph-loogle--scratch-failed)
        (setq elph-loogle--scratch-header-error nil)
        (let ((body-line (and elph-loogle--scratch-body
                              (1- (line-number-at-pos elph-loogle--scratch-body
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
                (unless elph-loogle--scratch-header-error
                  (setq elph-loogle--scratch-header-error
                        (car (split-string message "\n")))))
               ((and error name
                     (string-match-p elph-loogle--unknown-regexp message))
                (puthash name message elph-loogle--scratch-failed))))))))
    (dolist (results (elph-loogle--served-buffers buffer))
      (with-current-buffer results
        (elph-loogle--dim-unavailable)))))

(add-hook 'elph-rpc-publish-diagnostics-functions
          #'elph-loogle--scratch-published)

(defun elph-loogle--dim-unavailable ()
  "Dim the hits of the current buffer of results that Lean does not know."
  (remove-overlays (point-min) (point-max) 'elph-loogle-unavailable t)
  (when-let* ((root elph-loogle--scratch-root)
              (scratch (gethash root elph-loogle--scratches))
              ((buffer-live-p scratch))
              (failed (buffer-local-value 'elph-loogle--scratch-failed
                                          scratch))
              ((> (hash-table-count failed) 0)))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((hit (elph-loogle-hit-at))
                    ((gethash (elph-loogle-hit-name hit) failed)))
          (let ((overlay (make-overlay (line-beginning-position)
                                       (line-end-position))))
            (overlay-put overlay 'elph-loogle-unavailable t)
            (overlay-put overlay 'face 'elph-loogle-unavailable)
            (overlay-put overlay 'priority 10)))
        (forward-line 1)))))

(defun elph-loogle--scratch-progressed (buffer)
  "Note that the server finished the scratch document BUFFER, if it did.
Meant for `elph-progress-functions'."
  (when (and (elph-loogle--scratch-p buffer)
             (fboundp 'elph-progress-frontier))
    (with-current-buffer buffer
      (when (eql (elph-progress-frontier) (point-max))
        (setq elph-loogle--scratch-dirty nil)))))

(add-hook 'elph-progress-functions #'elph-loogle--scratch-progressed)

(defun elph-loogle--scratch-changed (buffer)
  "Refresh the info view of the buffers of results that BUFFER serves.
Meant for `elph-rpc-diagnostics-functions'."
  (when (and (elph-loogle--scratch-p buffer)
             (fboundp 'elph-infoview-refresh-source))
    (dolist (results (elph-loogle--served-buffers buffer))
      (dolist (source '(loogle-signature loogle-doc loogle-module))
        (elph-infoview-refresh-source results source)))))

(add-hook 'elph-rpc-diagnostics-functions #'elph-loogle--scratch-changed)

(defun elph-loogle--elaborated-p (marker)
  "Return non-nil if the server has elaborated the line of MARKER."
  (with-current-buffer (marker-buffer marker)
    (and (not elph-loogle--scratch-dirty)
         (fboundp 'elph-progress-frontier)
         (when-let* ((frontier (elph-progress-frontier)))
           (> frontier (save-excursion (goto-char marker)
                                       (line-end-position)))))))

(defun elph-loogle-hit-status (hit)
  "Return what Lean says of HIT, a hit of the current buffer of results.
The value is `known' if its `#check' succeeded, `unknown' if Lean does
not know the name (its module is not imported), `header-error' if the
imports of the document failed, `elaborating' if the
server has not checked it yet, or nil if there is no language server
or HIT cannot be referenced."
  (when-let* ((marker (elph-loogle-scratch-marker hit))
              (scratch (marker-buffer marker)))
    (cond ((buffer-local-value 'elph-loogle--scratch-header-error scratch)
           'header-error)
          ((gethash (elph-loogle-hit-name hit)
                    (buffer-local-value 'elph-loogle--scratch-failed scratch))
           'unknown)
          ((elph-loogle--elaborated-p marker) 'known)
          (t 'elaborating))))

;;;;; Going to the definition

(defun elph-loogle--first-location (locations)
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
                (file (elph-rpc-uri-to-file uri)))
      (cons file (plist-get range :start)))))

(defun elph-loogle--goto-lsp-position (position)
  "Move point to POSITION, an LSP Position (UTF-16 characters)."
  (goto-char (point-min))
  (forward-line (or (plist-get position :line) 0))
  (let ((units (or (plist-get position :character) 0)))
    (while (and (> units 0) (not (eolp)))
      (setq units (- units (if (> (char-after) #xFFFF) 2 1)))
      (forward-char 1))))

(defun elph-loogle-goto-lsp-definition (hit)
  "Visit the definition of HIT that the language server gives.
Ask for the definition of its name in the scratch document.  Return
nil if HIT has no line there (other functions of
`elph-loogle-goto-definition-functions' are tried), else t: the answer
is awaited, and if the server has none, `elph-loogle-goto-source' is
tried."
  (when-let* ((marker (elph-loogle-scratch-marker hit))
              (scratch (marker-buffer marker))
              ((with-current-buffer scratch (elph-rpc-available-p))))
    (let ((results (current-buffer))
          (from (point-marker)))
      (message "Asking Lean for the definition of %s…" (elph-loogle-hit-name hit))
      (with-current-buffer scratch
        (save-excursion
          (goto-char marker)
          (elph-rpc-lsp-request
           "textDocument/definition" #'identity
           (lambda (status locations)
             (if-let* (((eq status 'ok))
                       (location (elph-loogle--first-location locations)))
                 (let ((buffer (find-file-noselect (car location))))
                   (message nil)
                   (xref-push-marker-stack from)
                   (pop-to-buffer buffer)
                   (unless (<= (point-min) (point) (point-max)) (widen))
                   (elph-loogle--goto-lsp-position (cdr location)))
               (unless (and (buffer-live-p results)
                            (with-current-buffer results
                              (elph-loogle-goto-source hit)))
                 (message "Cannot find the source of %s"
                          (elph-loogle-hit-name hit))))))))
      t)))

(add-hook 'elph-loogle-goto-definition-functions
          #'elph-loogle-goto-lsp-definition)

;;;; Info view sources

;; Buffers of results are source buffers of the info view (see
;; `elph-infoview-sources-alist'): the following view shows the hit at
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

(declare-function elph-infoview-define-source "elph-infoview")
(declare-function elph-infoview-lean--format-markup "elph-infoview-lean")
(declare-function elph-infoview-lean-format-hover "elph-infoview-lean")
(declare-function elph-infoview-lean--hover-empty-p "elph-infoview-lean")
(declare-function elph-infoview-lean--line-range "elph-infoview-lean")
(declare-function elph-infoview-lean--insert-message "elph-infoview-lean")
(declare-function elph-infoview-lean--insert-diagnostic "elph-infoview-lean")
(declare-function elph-infoview-lean-diagnostic-on-line-p "elph-infoview-lean")
(declare-function elph-infoview-lean--key "elph-infoview-lean")
(declare-function elph-infoview-refresh-source "elph-infoview")
(declare-function elph-infoview-lean--hover-markdown-mode "elph-infoview-lean")
(defvar elph-infoview-sources-alist)

(defconst elph-loogle-infoview-sources
  '(loogle-signature loogle-type loogle-doc loogle-module)
  "The info-view sources of buffers of Loogle results.")

(defun elph-loogle--request-hit (done)
  "Answer DONE with the hit at point, or nil; a source's `:request'."
  (funcall done 'ok (elph-loogle-hit-at))
  nil)

(defun elph-loogle--hit-key (hit)
  "Return what identifies the rendering of HIT, a source's `:key'."
  (and hit (list (elph-loogle-hit-name hit) (elph-loogle-hit-module hit))))

(defun elph-loogle--render-type (hit)
  "Return the name and type of HIT, fontified, or nil if HIT is nil."
  (when hit
    (let ((name (elph-loogle-hit-name hit)))
      (concat (propertize name 'face 'elph-loogle-name)
              " "
              (car (elph-loogle-fontify-signatures
                    (list (elph-loogle-hit-type hit))))))))

(defun elph-loogle--doc-from-loogle (hit done)
  "Answer DONE with the docstring of HIT as Loogle gives it.
The payload is (:name NAME :doc MARKDOWN), or nil without HIT."
  (funcall done 'ok (and hit (list :name (elph-loogle-hit-name hit)
                                   :doc (elph-loogle-hit-doc hit)))))

(defun elph-loogle--in-scratch (hit function)
  "Call FUNCTION at the name of HIT in its scratch document, or return nil.
HIT is a hit of the current buffer of results.  Return FUNCTION's
value, or nil without calling it if HIT has no line there or no
language server manages the document."
  (when-let* ((marker (and hit (elph-loogle-scratch-marker hit)))
              (scratch (marker-buffer marker)))
    (with-current-buffer scratch
      (when (elph-rpc-available-p)
        (save-excursion
          (goto-char marker)
          (list (funcall function)))))))

(defun elph-loogle--request-doc (done)
  "Request the docstring of the hit at point, then call DONE.
A source's `:request'.  Ask the language server for the hover of the
hit's name in the scratch document; if it has nothing, or there is no
server, answer with Loogle's docstring.  The payload is (:name NAME
:hover HOVER) or (:name NAME :doc MARKDOWN)."
  (let ((hit (elph-loogle-hit-at)))
    (car (or (elph-loogle--in-scratch
              hit
              (lambda ()
                (if (elph-rpc-lsp-supports-p "textDocument/hover")
                    (elph-rpc-lsp-request
                     "textDocument/hover" #'identity
                     (lambda (status hover)
                       (if (and (eq status 'ok) (consp hover)
                                (fboundp 'elph-infoview-lean--hover-empty-p)
                                (not (elph-infoview-lean--hover-empty-p
                                      (plist-get hover :contents))))
                           (funcall done 'ok
                                    (list :name (elph-loogle-hit-name hit)
                                          :hover hover))
                         (elph-loogle--doc-from-loogle hit done))))
                  (elph-loogle--doc-from-loogle hit done)
                  nil)))
             (progn (elph-loogle--doc-from-loogle hit done)
                    (list nil))))))

(defun elph-loogle--signature-state (result hit marker)
  "Return the state of the signature of HIT, from RESULT.
RESULT is the `elph-rpc-result' of `getInteractiveDiagnostics' on the
line of MARKER, HIT's name in its scratch document.  The state is
`shown' if there are diagnostics to show, `unknown' if Lean does not
know the name, `header-error' if the imports failed, `elaborating' if
it has not checked it yet, or nil."
  (let* ((line (plist-get (plist-get (elph-rpc-result-params result) :position)
                          :line))
         (case-fold-search t)
         (diagnostics (seq-filter
                       (lambda (diagnostic)
                         (elph-infoview-lean-diagnostic-on-line-p
                          diagnostic line))
                       (elph-rpc-result-value result))))
    (cond ((buffer-local-value 'elph-loogle--scratch-header-error
                               (marker-buffer marker))
           'header-error)
          ((gethash (elph-loogle-hit-name hit)
                    (buffer-local-value 'elph-loogle--scratch-failed
                                        (marker-buffer marker)))
           'unknown)
          (diagnostics 'shown)
          ((not (elph-loogle--elaborated-p marker)) 'elaborating))))

(defun elph-loogle--request-signature (done)
  "Request what Lean says of the hit at point, then call DONE.
A source's `:request': the interactive diagnostics of the hit's line
in the scratch document, that is the output of its `#check'.  The
payload is (:result RESULT :state STATE :module MODULE), STATE being
as for `elph-loogle--signature-state', or nil without a language
server."
  (let ((hit (elph-loogle-hit-at)))
    (car (or (elph-loogle--in-scratch
              hit
              (lambda ()
                (let ((marker (point-marker)))
                  (elph-rpc-call
                   "Lean.Widget.getInteractiveDiagnostics"
                   #'elph-infoview-lean--line-range
                   (lambda (status result)
                     (if (not (eq status 'ok))
                         (funcall done status result)
                       (funcall done 'ok
                                (list :result result
                                      :header-error
                                      (buffer-local-value
                                       'elph-loogle--scratch-header-error
                                       (marker-buffer marker))
                                      :state (elph-loogle--signature-state
                                              result hit marker)
                                      :module (elph-loogle-hit-module
                                               hit)))))))))
             (progn (funcall done 'ok nil)
                    (list nil))))))

(defun elph-loogle--render-signature (payload)
  "Return the `#check' output of PAYLOAD, rendered, or nil.
The information that `#check' prints is shown as it is; other
messages (errors, warnings) with their position and severity."
  (when (eq (plist-get payload :state) 'shown)
    (let* ((result (plist-get payload :result))
           (line (plist-get (plist-get (elph-rpc-result-params result)
                                       :position)
                            :line))
           (diagnostics (seq-filter
                         (lambda (diagnostic)
                           (elph-infoview-lean-diagnostic-on-line-p
                            diagnostic line))
                         (elph-rpc-result-value result))))
      (with-temp-buffer
        (let ((first t))
          (seq-doseq (diagnostic diagnostics)
            (unless first (insert "\n\n"))
            (setq first nil)
            (if (eql (plist-get diagnostic :severity) 3)
                (let ((beg (point)))
                  (elph-infoview-lean--insert-message
                   (plist-get diagnostic :message))
                  (put-text-property beg (point) 'elph-infoview-lean-diagnostic
                                     diagnostic))
              (elph-infoview-lean--insert-diagnostic diagnostic))))
        (put-text-property (point-min) (point-max)
                           'elph-infoview-lean-result result)
        (string-trim-right (buffer-string))))))

(defun elph-loogle--describe-signature (payload)
  "Return the note of a Signature section without output, from PAYLOAD.
Nil, which hides the section, without a language server."
  (pcase (plist-get payload :state)
    ('unknown (format "not imported here: %s" (plist-get payload :module)))
    ('header-error (format "imports failed: %s"
                           (plist-get payload :header-error)))
    ('elaborating "elaborating…")
    (_ (and payload "no output"))))

(defun elph-loogle--signature-key (payload)
  "Return what identifies the rendering of PAYLOAD, a source's `:key'."
  (when-let* ((result (plist-get payload :result)))
    (cons (plist-get payload :state) (elph-infoview-lean--key result))))

(defun elph-loogle--release-signature (payload)
  "Release the RPC references of PAYLOAD."
  (when-let* ((result (plist-get payload :result)))
    (elph-rpc-dispose result)))

(defun elph-loogle--retain-signature (payload)
  "Add an owner to the RPC references of PAYLOAD; return PAYLOAD."
  (when-let* ((result (plist-get payload :result)))
    (elph-rpc-retain result))
  payload)

(defun elph-loogle--request-module (done)
  "Answer DONE with the hit at point and what Lean says of it.
A source's `:request'.  The payload is (:hit HIT :status STATUS), see
`elph-loogle-hit-status', or nil if there is no hit here."
  (let ((hit (elph-loogle-hit-at)))
    (funcall done 'ok (and hit (list :hit hit
                                     :status (elph-loogle-hit-status hit))))
    nil))

(defun elph-loogle--render-markdown (markdown)
  "Return MARKDOWN rendered as the info view renders hover."
  (string-trim-right
   (if (fboundp 'elph-infoview-lean--format-markup)
       (elph-infoview-lean--format-markup
        markdown (elph-infoview-lean--hover-markdown-mode))
     markdown)))

(defun elph-loogle--render-doc (payload)
  "Return the docstring of PAYLOAD, rendered, or nil if there is none.
PAYLOAD is as `elph-loogle--request-doc' answers."
  (if-let* ((hover (plist-get payload :hover)))
      (elph-infoview-lean-format-hover (plist-get hover :contents))
    (when-let* ((doc (plist-get payload :doc))
                ((not (string-blank-p doc))))
      (elph-loogle--render-markdown doc))))

(defun elph-loogle--doc-key (payload)
  "Return what identifies the rendering of PAYLOAD, a source's `:key'."
  (and payload (list (plist-get payload :name)
                     (or (plist-get (plist-get payload :hover) :contents)
                         (plist-get payload :doc)))))

(defun elph-loogle--module-key (payload)
  "Return what identifies the rendering of PAYLOAD, a source's `:key'."
  (and payload (cons (plist-get payload :status)
                     (elph-loogle--hit-key (plist-get payload :hit)))))

(defun elph-loogle--render-module (payload)
  "Return the module of PAYLOAD's hit, its status and keys, or nil.
PAYLOAD is as `elph-loogle--request-module' answers."
  (when-let* ((hit (plist-get payload :hit)))
    (concat
     (elph-loogle-hit-module hit)
     (pcase (plist-get payload :status)
       ('unknown
        (propertize
         (substitute-command-keys
          "  (not imported here: \\<elph-loogle-mode-map>\\[elph-loogle-import-module] to add)")
         'face 'warning))
       ('elaborating (propertize "  (Lean: elaborating…)"
                                 'face 'elph-infoview-note))
       ('header-error (propertize "  (Lean: the imports failed)"
                                  'face 'warning))
       (_ ""))
     "\n"
     (propertize
      (substitute-command-keys
       "\\<elph-loogle-mode-map>\\[elph-loogle-goto-definition] source  \
\\[elph-loogle-browse-docs] docs  \\[elph-loogle-copy-name] copy  \
\\[elph-loogle-insert-name] insert  \\[elph-loogle-import-module] import")
      'face 'elph-infoview-note))))

(defun elph-loogle--define-sources ()
  "Register the info-view sources of buffers of Loogle results."
  (elph-infoview-define-source
   'loogle-signature
   :title "Signature"
   :order 10
   :delay 0
   :request #'elph-loogle--request-signature
   :render #'elph-loogle--render-signature
   :key #'elph-loogle--signature-key
   :release #'elph-loogle--release-signature
   :retain #'elph-loogle--retain-signature
   :describe-empty #'elph-loogle--describe-signature
   ;; A note says why there is no signature; without language server,
   ;; there is no note and no section.
   :empty-policy 'placeholder)
  (elph-infoview-define-source
   'loogle-type
   :title "Type"
   :order 15
   :delay 0
   :request #'elph-loogle--request-hit
   :render #'elph-loogle--render-type
   :key #'elph-loogle--hit-key
   :empty-policy 'hide
   :suppress-when '(loogle-signature))
  (elph-infoview-define-source
   'loogle-doc
   :title "Documentation"
   :order 20
   :delay 0
   :request #'elph-loogle--request-doc
   :render #'elph-loogle--render-doc
   :key #'elph-loogle--doc-key
   :empty-policy 'hide)
  (elph-infoview-define-source
   'loogle-module
   :title "Module"
   :order 30
   :delay 0
   :request #'elph-loogle--request-module
   :render #'elph-loogle--render-module
   :key #'elph-loogle--module-key
   :empty-policy 'hide)
  (unless (assq 'elph-loogle-mode elph-infoview-sources-alist)
    (add-to-list 'elph-infoview-sources-alist
                 (cons 'elph-loogle-mode elph-loogle-infoview-sources)
                 t)))

(with-eval-after-load 'elph-infoview
  (elph-loogle--define-sources))

(provide 'elph-loogle)
;;; elph-loogle.el ends here
