;;; elph-loogle-consult.el --- Read Loogle queries with Consult  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; A reader of Loogle queries for `elph-loogle' built on Consult's
;; asynchronous completion: `elph-loogle-consult-read'.  The default
;; `elph-loogle-read-function', `elph-loogle-read-default', uses it
;; whenever Consult is installed and `elph-loogle-use-consult' is
;; non-nil; this file is then loaded on demand.
;;
;; Compared with `elph-loogle-completing-read', Consult provides the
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
;;   `elph-loogle-completing-read'.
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
(require 'elph-loogle)

(defcustom elph-loogle-consult-preview t
  "Whether `elph-loogle-consult-read' previews hits in the info view.
While a hit is highlighted in the minibuffer, the following info view
shows it as in the buffer of results.  Consult's `consult-preview-key'
applies (customize it for `elph-loogle' with `consult-customize').
Preview also needs `elph-loogle-show-infoview'."
  :type 'boolean
  :group 'elph-loogle)

(defvar elph-loogle-consult--last-session nil
  "The session of the most recent Consult read, for `embark-export'.")

;;;; Searching

(defun elph-loogle-consult--compute (session &optional arrived)
  "Return the function that computes candidates for SESSION.
It is a function of (INPUT CALLBACK) for `consult--dynamic-collection'.
It must call CALLBACK before it returns, so it waits for the answer;
Consult runs it in `while-no-input', and input interrupts the wait,
which cancels the search.  ARRIVED, if non-nil, is a function called
with no argument once new candidates have been given to CALLBACK."
  (lambda (input callback)
    (setf (elph-loogle--session-input session) input)
    (if (not (elph-loogle-query-ready-p input))
        ;; Not sent: the hits of the last query stay.
        (elph-loogle--status session)
      (let ((result (elph-loogle--session-cached session input)))
        (unless result
          (let ((cancel nil)
                (answer nil))
            (setf (elph-loogle--session-searching session) input)
            (elph-loogle--status session)
            (unwind-protect
                (progn
                  (setq cancel (elph-loogle--in-origin session
                                 (elph-loogle-search
                                  input (lambda (r) (setq answer r)))))
                  (while (not answer)
                    (accept-process-output nil 0.02))
                  (setq result answer))
              (unless answer
                (when cancel (ignore-errors (funcall cancel))))
              (setf (elph-loogle--session-searching session) nil)
              (elph-loogle--status session))))
        (setf (elph-loogle--session-result session) result)
        (let ((candidates (elph-loogle--view session input)))
          (funcall callback candidates))
        (elph-loogle--status session)
        (when arrived
          (let ((throw-on-input nil))
            (funcall arrived)))))))

(defun elph-loogle-consult--async (session &optional arrived)
  "Return the asynchronous collection of SESSION.
Like `consult--async-wrap' without splitting: the whole input is the
query.  ARRIVED is as for `elph-loogle-consult--compute'."
  (let ((delay (elph-loogle--in-origin session (elph-loogle-debounce-time))))
    (consult--async-pipeline
     (consult--async-split 'none)
     (consult--dynamic-collection (elph-loogle-consult--compute session arrived)
       :min-input elph-loogle-min-input
       :throttle delay
       :debounce delay)
     (consult--async-indicator)
     (consult--async-refresh))))

;;;; Preview

(cl-defstruct (elph-loogle-consult--preview
               (:constructor elph-loogle-consult--make-preview)
               (:copier nil))
  session
  buffer          ; hidden buffer of results, or nil
  shown           ; non-nil if preview displayed the following view
  created         ; non-nil if preview created the following view
  location        ; (BUFFER . POS) of the following view before, or nil
  last-buffer     ; `elph-infoview--last-buffer' before
  active          ; non-nil once something was previewed
  wanted          ; the candidate last asked for, maybe not a hit yet
  finished)       ; non-nil once the read is over

(defvar elph-infoview--following)
(defvar elph-infoview--last-buffer)
(defvar elph-infoview-display-buffer-action)
(defvar elph-infoview-auto-display)
(declare-function elph-infoview-mode "elph-infoview")
(declare-function elph-infoview--following-view "elph-infoview")
(declare-function elph-infoview--visible-p "elph-infoview")
(declare-function elph-infoview--live-p "elph-infoview")
(declare-function elph-infoview--relocate "elph-infoview")
(declare-function elph-infoview--location-at "elph-infoview")
(declare-function elph-infoview--location-buffer "elph-infoview")
(declare-function elph-infoview--check-visibility "elph-infoview")
(declare-function elph-infoview--view-buffer "elph-infoview")
(declare-function elph-infoview--view-marker "elph-infoview")
(declare-function elph-infoview--view-tick "elph-infoview")

(defun elph-loogle-consult--preview-possible-p ()
  "Return non-nil if hits can be previewed in the info view."
  (and elph-loogle-consult-preview
       elph-loogle-show-infoview
       (require 'elph-infoview-lean nil t)
       (fboundp 'elph-infoview--relocate)))

(defun elph-loogle-consult--setup-preview (preview)
  "Remember the state of the info view before PREVIEW changes it."
  (let ((view elph-infoview--following))
    (setf (elph-loogle-consult--preview-last-buffer preview)
          elph-infoview--last-buffer
          (elph-loogle-consult--preview-location preview)
          (when-let* (((elph-infoview--live-p view))
                      (buffer (elph-infoview--location-buffer view)))
            (cons buffer
                  (marker-position (elph-infoview--view-marker view)))))))

(defun elph-loogle-consult--hidden-buffer (preview)
  "Return the hidden buffer of results of PREVIEW, creating it if needed."
  (let ((buffer (elph-loogle-consult--preview-buffer preview)))
    (unless (buffer-live-p buffer)
      (let ((origin (elph-loogle--session-origin
                     (elph-loogle-consult--preview-session preview))))
        (setq buffer (generate-new-buffer " *elph-loogle-preview*"))
        (with-current-buffer buffer
          (elph-loogle-mode)
          (when (buffer-live-p origin)
            (setq elph-loogle--origin origin
                  default-directory (buffer-local-value 'default-directory
                                                        origin))))
        (setf (elph-loogle-consult--preview-buffer preview) buffer)))
    buffer))

(defun elph-loogle-consult--preview (preview name)
  "Show the hit NAME of the current result in the info view, for PREVIEW."
  (let* ((session (elph-loogle-consult--preview-session preview))
         (result (elph-loogle--session-result session))
         (entry (gethash name (elph-loogle--session-table session))))
    (when (and result (consp (car-safe entry)))
      (let ((buffer (elph-loogle-consult--hidden-buffer preview)))
        (with-current-buffer buffer
          (if (eq elph-loogle--result result)
              (elph-loogle--goto-hit name)
            (setq elph-loogle--query (elph-loogle-result-query result)
                  elph-loogle--result result)
            (elph-loogle--render name)
            (unless elph-loogle--scratch-root
              (elph-loogle--scratch-attach elph-loogle--origin))
            (with-demoted-errors "Cannot prepare Lean's view of the hits: %S"
              (elph-loogle--scratch-ensure)))
          (unless (bound-and-true-p elph-infoview-mode)
            (let ((elph-infoview-auto-display nil))
              (elph-infoview-mode 1)))
          (let ((created (not (elph-infoview--live-p elph-infoview--following)))
                (view (elph-infoview--following-view))
                (location (elph-infoview--location-at)))
            (unless (elph-loogle-consult--preview-active preview)
              (setf (elph-loogle-consult--preview-active preview) t
                    (elph-loogle-consult--preview-created preview) created))
            (unless (elph-infoview--visible-p view)
              (setf (elph-loogle-consult--preview-shown preview) t)
              (display-buffer (elph-infoview--view-buffer view)
                              elph-infoview-display-buffer-action))
            (unless (and (eq (elph-infoview--location-buffer view) buffer)
                         (= (elph-infoview--view-marker view) location)
                         (eql (elph-infoview--view-tick view)
                              (buffer-chars-modified-tick)))
              (elph-infoview--relocate view buffer location))
            (elph-infoview--check-visibility)))))))

(defun elph-loogle-consult--restore (preview)
  "Put the info view back as it was before PREVIEW."
  (when (elph-loogle-consult--preview-active preview)
    (let ((view elph-infoview--following)
          (location (elph-loogle-consult--preview-location preview)))
      (cond
       ((not (elph-infoview--live-p view)))
       ((elph-loogle-consult--preview-created preview)
        (kill-buffer (elph-infoview--view-buffer view)))
       (t
        (when (elph-loogle-consult--preview-shown preview)
          (dolist (window (get-buffer-window-list
                           (elph-infoview--view-buffer view) nil t))
            (quit-restore-window window)))
        (when (and location (buffer-live-p (car location)))
          (elph-infoview--relocate
           view (car location)
           (with-current-buffer (car location)
             (min (max (cdr location) (point-min)) (point-max)))))))
      (when (eq elph-infoview--last-buffer
                (elph-loogle-consult--preview-buffer preview))
        (setq elph-infoview--last-buffer
              (elph-loogle-consult--preview-last-buffer preview)))
      (elph-infoview--check-visibility))))

(defun elph-loogle-consult--finish (preview selected)
  "End PREVIEW; SELECTED is what the read returned, nil on abort.
On abort, restore the info view.  Otherwise leave it: the buffer of
results is about to show the selection.  Kill the hidden buffer;
after a selection, keep the scratch document for the results."
  (unwind-protect
      (unless selected
        (elph-loogle-consult--restore preview))
    (let ((buffer (elph-loogle-consult--preview-buffer preview)))
      (when (buffer-live-p buffer)
        (when selected
          (with-current-buffer buffer
            (setq elph-loogle--scratch-root nil)))
        (kill-buffer buffer)))
    (setf (elph-loogle-consult--preview-buffer preview) nil)))

(defun elph-loogle-consult--arrived (preview)
  "Preview the candidate that PREVIEW last asked for, if now a hit.
Called when candidates arrive.  Consult previews the current
candidate then, but not if it is the same string as before: typing
the name of a declaration, the input is the candidate until its hits
arrive, and then the first of them."
  (when-let* (((not (elph-loogle-consult--preview-finished preview)))
              (wanted (elph-loogle-consult--preview-wanted preview)))
    (with-demoted-errors "Error previewing a Loogle hit: %S"
      (elph-loogle-consult--preview preview wanted))))

(defun elph-loogle-consult--state (preview)
  "Return the Consult state function of PREVIEW, or nil for none."
  (when preview
    (lambda (action candidate)
      (pcase action
        ('setup (elph-loogle-consult--setup-preview preview))
        ('preview
         (when candidate
           (setf (elph-loogle-consult--preview-wanted preview) candidate)
           (with-demoted-errors "Error previewing a Loogle hit: %S"
             (elph-loogle-consult--preview preview candidate))))
        ('return
         (setf (elph-loogle-consult--preview-finished preview) t)
         (elph-loogle-consult--finish preview candidate))))))

;;;; The reader

;;;###autoload
(defun elph-loogle-consult-read (prompt &optional initial)
  "Read a Loogle query with PROMPT and INITIAL input, using Consult.
Hits are searched as the query is typed, and previewed in the info
view (see `elph-loogle-consult-preview').  Return (QUERY SELECTED), see
`elph-loogle-read-function'.  Without `elph-loogle-live', read the
query as plain text."
  (if (not elph-loogle-live)
      (elph-loogle-completing-read prompt initial)
    (let* ((defaults (elph-loogle--defaults))
           (session (elph-loogle--make-session
                     :origin (current-buffer)
                     :backend elph-loogle-backend))
           (preview (and (elph-loogle-consult--preview-possible-p)
                         (elph-loogle-consult--make-preview
                          :session session)))
           (async (elph-loogle-consult--async
                   session
                   (and preview
                        (lambda () (elph-loogle-consult--arrived preview))))))
      (setq elph-loogle-consult--last-session session)
      (unwind-protect
          (let ((string
                 (minibuffer-with-setup-hook
                     (lambda ()
                       (setf (elph-loogle--session-minibuffer session)
                             (current-buffer)))
                   (consult--read
                    async
                    :prompt prompt
                    :initial initial
                    :default defaults
                    :history 'elph-loogle-history
                    :category 'elph-loogle
                    :require-match nil
                    :sort nil
                    :group (lambda (candidate transform)
                             (elph-loogle--group session candidate transform))
                    :annotate (lambda (candidate)
                                (car (elph-loogle--affixation
                                      session (list candidate))))
                    :state (elph-loogle-consult--state preview)
                    ;; Splitting is done by `elph-loogle-consult--async'.
                    :async-wrap #'identity))))
            (when (or (null string) (string-empty-p (string-trim string)))
              (user-error "Empty Loogle query"))
            (elph-loogle--interpret session (string-trim string)))
        (elph-loogle--cleanup session)))))

;;;; Embark

(defun elph-loogle-consult-export (candidates)
  "Show the results of the query being read, from CANDIDATES.
An exporter of `embark-export' for the category `elph-loogle': the
buffer of results shows the whole result, with the first of
CANDIDATES that is a hit selected."
  (let* ((session elph-loogle-consult--last-session)
         (result (and session (elph-loogle--session-result session)))
         (origin (and session (elph-loogle--session-origin session))))
    (unless result
      (user-error "No Loogle result to export"))
    (let ((names (seq-map #'elph-loogle-hit-name
                          (elph-loogle-result-hits result))))
      (with-current-buffer (if (buffer-live-p origin) origin (current-buffer))
        (elph-loogle-show-results
         (elph-loogle-result-query result) result
         (seq-find (lambda (candidate) (member candidate names))
                   (mapcar #'substring-no-properties candidates)))))))

(defvar embark-exporters-alist)

(with-eval-after-load 'embark
  (setf (alist-get 'elph-loogle embark-exporters-alist)
        #'elph-loogle-consult-export))

(provide 'elph-loogle-consult)
;;; elph-loogle-consult.el ends here
