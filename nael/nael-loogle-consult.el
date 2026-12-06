;;; nael-loogle-consult.el --- Read Loogle queries with Consult  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; A reader of Loogle queries for `nael-loogle' built on Consult's
;; asynchronous completion: `nael-loogle-consult-read'.  The default
;; `nael-loogle-read-function', `nael-loogle-read-default', uses it
;; whenever Consult is installed and `nael-loogle-use-consult' is
;; non-nil; this file is then loaded on demand.
;;
;; Compared with `nael-loogle-completing-read', Consult provides the
;; debounce and throttle of the input, the refresh of the completion UI
;; when the hits arrive, and preview: while a hit is highlighted, the
;; info view shows what Lean knows of it, as in the buffer of results.
;;
;; - The whole input is the query.  Consult's splitting of the input
;;   into an asynchronous part and a filter (`consult-async-split-style')
;;   is turned off for this reader: Loogle's syntax uses commas, which
;;   the `comma' style would cut, and the `perl' style would insert a
;;   `#' that is not part of the query.  Filtering the hits locally
;;   would not help either: they are already what the query matched.
;; - Candidates, group titles, annotations, the status shown at the end
;;   of the input, and the interpretation of the string returned (a
;;   hit, a suggestion or a query) are those of
;;   `nael-loogle-completing-read'.
;; - Preview renders the current result in a hidden buffer of results
;;   and moves the following info view to the highlighted hit there.
;;   On abort, the info view goes back where it was (and is hidden
;;   again if preview showed it); the hidden buffer is killed on exit.
;;
;; With Embark, `embark-export' in the minibuffer opens the buffer of
;; results of the current query.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'consult)
(require 'nael-loogle)

(defcustom nael-loogle-consult-preview t
  "Whether `nael-loogle-consult-read' previews hits in the info view.
While a hit is highlighted in the minibuffer, the following info view
shows it as in the buffer of results.  Consult's `consult-preview-key'
applies (customize it for `nael-loogle' with `consult-customize').
Preview also needs `nael-loogle-show-infoview'."
  :type 'boolean
  :group 'nael-loogle)

(defvar nael-loogle-consult--last-session nil
  "The session of the most recent Consult read, for `embark-export'.")

;;;; Searching

(defun nael-loogle-consult--compute (session &optional arrived)
  "Return the function that computes candidates for SESSION.
It is a function of (INPUT CALLBACK) for `consult--dynamic-collection'.
It must call CALLBACK before it returns, so it waits for the answer;
Consult runs it in `while-no-input', and input interrupts the wait,
which cancels the search.  ARRIVED, if non-nil, is a function called
with no argument once new candidates have been given to CALLBACK."
  (lambda (input callback)
    (setf (nael-loogle--session-input session) input)
    (if (not (nael-loogle-query-ready-p input))
        ;; Not sent: the hits of the last query stay.
        (nael-loogle--status session)
      (let ((result (nael-loogle--session-cached session input)))
        (unless result
          (let ((cancel nil)
                (answer nil))
            (setf (nael-loogle--session-searching session) input)
            (nael-loogle--status session)
            (unwind-protect
                (progn
                  (setq cancel (nael-loogle--in-origin session
                                 (nael-loogle-search
                                  input (lambda (r) (setq answer r)))))
                  (while (not answer)
                    (accept-process-output nil 0.02))
                  (setq result answer))
              (unless answer
                (when cancel (ignore-errors (funcall cancel))))
              (setf (nael-loogle--session-searching session) nil)
              (nael-loogle--status session))))
        (setf (nael-loogle--session-result session) result)
        (let ((candidates (nael-loogle--view session input)))
          (funcall callback candidates))
        (nael-loogle--status session)
        (when arrived
          (let ((throw-on-input nil))
            (funcall arrived)))))))

(defun nael-loogle-consult--async (session &optional arrived)
  "Return the asynchronous collection of SESSION.
Like `consult--async-wrap' without splitting: the whole input is the
query.  ARRIVED is as for `nael-loogle-consult--compute'."
  (let ((delay (nael-loogle--in-origin session (nael-loogle-debounce-time))))
    (consult--async-pipeline
     (consult--async-split 'none)
     (consult--dynamic-collection (nael-loogle-consult--compute session arrived)
       :min-input nael-loogle-min-input
       :throttle delay
       :debounce delay)
     (consult--async-indicator)
     (consult--async-refresh))))

;;;; Preview

(cl-defstruct (nael-loogle-consult--preview
               (:constructor nael-loogle-consult--make-preview)
               (:copier nil))
  session
  buffer          ; hidden buffer of results, or nil
  shown           ; non-nil if preview displayed the following view
  created         ; non-nil if preview created the following view
  location        ; (BUFFER . POS) of the following view before, or nil
  last-buffer     ; `nael-infoview--last-buffer' before
  active          ; non-nil once something was previewed
  wanted          ; the candidate last asked for, maybe not a hit yet
  finished)       ; non-nil once the read is over

(defvar nael-infoview--following)
(defvar nael-infoview--last-buffer)
(defvar nael-infoview-display-buffer-action)
(defvar nael-infoview-auto-display)
(declare-function nael-infoview-mode "nael-infoview")
(declare-function nael-infoview--following-view "nael-infoview")
(declare-function nael-infoview--visible-p "nael-infoview")
(declare-function nael-infoview--live-p "nael-infoview")
(declare-function nael-infoview--relocate "nael-infoview")
(declare-function nael-infoview--location-at "nael-infoview")
(declare-function nael-infoview--location-buffer "nael-infoview")
(declare-function nael-infoview--check-visibility "nael-infoview")
(declare-function nael-infoview--view-buffer "nael-infoview")
(declare-function nael-infoview--view-marker "nael-infoview")
(declare-function nael-infoview--view-tick "nael-infoview")

(defun nael-loogle-consult--preview-possible-p ()
  "Return non-nil if hits can be previewed in the info view."
  (and nael-loogle-consult-preview
       nael-loogle-show-infoview
       (require 'nael-infoview-lean nil t)
       (fboundp 'nael-infoview--relocate)))

(defun nael-loogle-consult--setup-preview (preview)
  "Remember the state of the info view before PREVIEW changes it."
  (let ((view nael-infoview--following))
    (setf (nael-loogle-consult--preview-last-buffer preview)
          nael-infoview--last-buffer
          (nael-loogle-consult--preview-location preview)
          (when-let* (((nael-infoview--live-p view))
                      (buffer (nael-infoview--location-buffer view)))
            (cons buffer
                  (marker-position (nael-infoview--view-marker view)))))))

(defun nael-loogle-consult--hidden-buffer (preview)
  "Return the hidden buffer of results of PREVIEW, creating it if needed."
  (let ((buffer (nael-loogle-consult--preview-buffer preview)))
    (unless (buffer-live-p buffer)
      (let ((origin (nael-loogle--session-origin
                     (nael-loogle-consult--preview-session preview))))
        (setq buffer (generate-new-buffer " *nael-loogle-preview*"))
        (with-current-buffer buffer
          (nael-loogle-mode)
          (when (buffer-live-p origin)
            (setq nael-loogle--origin origin
                  default-directory (buffer-local-value 'default-directory
                                                        origin))))
        (setf (nael-loogle-consult--preview-buffer preview) buffer)))
    buffer))

(defun nael-loogle-consult--preview (preview name)
  "Show the hit NAME of the current result in the info view, for PREVIEW."
  (let* ((session (nael-loogle-consult--preview-session preview))
         (result (nael-loogle--session-result session))
         (entry (gethash name (nael-loogle--session-table session))))
    (when (and result (consp (car-safe entry)))
      (let ((buffer (nael-loogle-consult--hidden-buffer preview)))
        (with-current-buffer buffer
          (if (eq nael-loogle--result result)
              (nael-loogle--goto-hit name)
            (setq nael-loogle--query (nael-loogle-result-query result)
                  nael-loogle--result result)
            (nael-loogle--render name)
            (unless nael-loogle--scratch-root
              (nael-loogle--scratch-attach nael-loogle--origin))
            (with-demoted-errors "Cannot prepare Lean's view of the hits: %S"
              (nael-loogle--scratch-ensure)))
          (unless (bound-and-true-p nael-infoview-mode)
            (let ((nael-infoview-auto-display nil))
              (nael-infoview-mode 1)))
          (let ((created (not (nael-infoview--live-p nael-infoview--following)))
                (view (nael-infoview--following-view))
                (location (nael-infoview--location-at)))
            (unless (nael-loogle-consult--preview-active preview)
              (setf (nael-loogle-consult--preview-active preview) t
                    (nael-loogle-consult--preview-created preview) created))
            (unless (nael-infoview--visible-p view)
              (setf (nael-loogle-consult--preview-shown preview) t)
              (display-buffer (nael-infoview--view-buffer view)
                              nael-infoview-display-buffer-action))
            (unless (and (eq (nael-infoview--location-buffer view) buffer)
                         (= (nael-infoview--view-marker view) location)
                         (eql (nael-infoview--view-tick view)
                              (buffer-chars-modified-tick)))
              (nael-infoview--relocate view buffer location))
            (nael-infoview--check-visibility)))))))

(defun nael-loogle-consult--restore (preview)
  "Put the info view back as it was before PREVIEW."
  (when (nael-loogle-consult--preview-active preview)
    (let ((view nael-infoview--following)
          (location (nael-loogle-consult--preview-location preview)))
      (cond
       ((not (nael-infoview--live-p view)))
       ((nael-loogle-consult--preview-created preview)
        (kill-buffer (nael-infoview--view-buffer view)))
       (t
        (when (nael-loogle-consult--preview-shown preview)
          (dolist (window (get-buffer-window-list
                           (nael-infoview--view-buffer view) nil t))
            (quit-restore-window window)))
        (when (and location (buffer-live-p (car location)))
          (nael-infoview--relocate
           view (car location)
           (with-current-buffer (car location)
             (min (max (cdr location) (point-min)) (point-max)))))))
      (when (eq nael-infoview--last-buffer
                (nael-loogle-consult--preview-buffer preview))
        (setq nael-infoview--last-buffer
              (nael-loogle-consult--preview-last-buffer preview)))
      (nael-infoview--check-visibility))))

(defun nael-loogle-consult--finish (preview selected)
  "End PREVIEW; SELECTED is what the read returned, nil on abort.
On abort, restore the info view.  Otherwise leave it: the buffer of
results is about to show the selection.  Kill the hidden buffer;
after a selection, keep the scratch document for the results."
  (unwind-protect
      (unless selected
        (nael-loogle-consult--restore preview))
    (let ((buffer (nael-loogle-consult--preview-buffer preview)))
      (when (buffer-live-p buffer)
        (when selected
          (with-current-buffer buffer
            (setq nael-loogle--scratch-root nil)))
        (kill-buffer buffer)))
    (setf (nael-loogle-consult--preview-buffer preview) nil)))

(defun nael-loogle-consult--arrived (preview)
  "Preview the candidate that PREVIEW last asked for, if now a hit.
Called when candidates arrive.  Consult previews the current
candidate then, but not if it is the same string as before: typing
the name of a declaration, the input is the candidate until its hits
arrive, and then the first of them."
  (when-let* (((not (nael-loogle-consult--preview-finished preview)))
              (wanted (nael-loogle-consult--preview-wanted preview)))
    (with-demoted-errors "Error previewing a Loogle hit: %S"
      (nael-loogle-consult--preview preview wanted))))

(defun nael-loogle-consult--state (preview)
  "Return the Consult state function of PREVIEW, or nil for none."
  (when preview
    (lambda (action candidate)
      (pcase action
        ('setup (nael-loogle-consult--setup-preview preview))
        ('preview
         (when candidate
           (setf (nael-loogle-consult--preview-wanted preview) candidate)
           (with-demoted-errors "Error previewing a Loogle hit: %S"
             (nael-loogle-consult--preview preview candidate))))
        ('return
         (setf (nael-loogle-consult--preview-finished preview) t)
         (nael-loogle-consult--finish preview candidate))))))

;;;; The reader

;;;###autoload
(defun nael-loogle-consult-read (prompt &optional initial)
  "Read a Loogle query with PROMPT and INITIAL input, using Consult.
Hits are searched as the query is typed, and previewed in the info
view (see `nael-loogle-consult-preview').  Return (QUERY SELECTED), see
`nael-loogle-read-function'.  Without `nael-loogle-live', read the
query as plain text."
  (if (not nael-loogle-live)
      (nael-loogle-completing-read prompt initial)
    (let* ((defaults (nael-loogle--defaults))
           (session (nael-loogle--make-session
                     :origin (current-buffer)
                     :backend nael-loogle-backend))
           (preview (and (nael-loogle-consult--preview-possible-p)
                         (nael-loogle-consult--make-preview
                          :session session)))
           (async (nael-loogle-consult--async
                   session
                   (and preview
                        (lambda () (nael-loogle-consult--arrived preview))))))
      (setq nael-loogle-consult--last-session session)
      (unwind-protect
          (let ((string
                 (minibuffer-with-setup-hook
                     (lambda ()
                       (setf (nael-loogle--session-minibuffer session)
                             (current-buffer)))
                   (consult--read
                    async
                    :prompt prompt
                    :initial initial
                    :default defaults
                    :history 'nael-loogle-history
                    :category 'nael-loogle
                    :require-match nil
                    :sort nil
                    :group (lambda (candidate transform)
                             (nael-loogle--group session candidate transform))
                    :annotate (lambda (candidate)
                                (car (nael-loogle--affixation
                                      session (list candidate))))
                    :state (nael-loogle-consult--state preview)
                    ;; Splitting is done by `nael-loogle-consult--async'.
                    :async-wrap #'identity))))
            (when (or (null string) (string-empty-p (string-trim string)))
              (user-error "Empty Loogle query"))
            (nael-loogle--interpret session (string-trim string)))
        (nael-loogle--cleanup session)))))

;;;; Embark

(defun nael-loogle-consult-export (candidates)
  "Show the results of the query being read, from CANDIDATES.
An exporter of `embark-export' for the category `nael-loogle': the
buffer of results shows the whole result, with the first of
CANDIDATES that is a hit selected."
  (let* ((session nael-loogle-consult--last-session)
         (result (and session (nael-loogle--session-result session)))
         (origin (and session (nael-loogle--session-origin session))))
    (unless result
      (user-error "No Loogle result to export"))
    (let ((names (seq-map #'nael-loogle-hit-name
                          (nael-loogle-result-hits result))))
      (with-current-buffer (if (buffer-live-p origin) origin (current-buffer))
        (nael-loogle-show-results
         (nael-loogle-result-query result) result
         (seq-find (lambda (candidate) (member candidate names))
                   (mapcar #'substring-no-properties candidates)))))))

(defvar embark-exporters-alist)

(with-eval-after-load 'embark
  (setf (alist-get 'nael-loogle embark-exporters-alist)
        #'nael-loogle-consult-export))

(provide 'nael-loogle-consult)
;;; nael-loogle-consult.el ends here
