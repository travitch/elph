;;; nael-infoview.el --- Views of language-server state at a location  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; An "info view" is a buffer that shows several kinds of state about
;; one location of a source buffer, each in its own section: for Lean,
;; the tactic state and the expected type.  It replaces ElDoc for this
;; purpose.
;;
;; This file is the generic part.  It knows nothing about Lean or about
;; any LSP client:
;;
;; - A *source* (`nael-infoview-define-source') says how to request one
;;   kind of state at point and how to render the result.
;; - A *view* shows the sections of a list of sources for one location.
;;   There is at most one *following* view, which tracks point in the
;;   most recently used buffer where `nael-infoview-mode' is on, and any
;;   number of *pinned* views, each fixed at a marker.
;; - Each section of each view has its own debounce timer, request
;;   generation and canceller, so sections update independently and a
;;   response for a location the view has left is never displayed.
;;
;; The Lean sources live in `nael-infoview-lean'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup nael-infoview nil
  "Views of language-server state, such as proof goals, at a location."
  :group 'nael
  :link '(emacs-library-link :tag "Source Lisp File" "nael-infoview.el")
  :prefix "nael-infoview-")

(defface nael-infoview-section-header
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Face for the header of each section of an info view."
  :group 'nael-infoview)

(defface nael-infoview-note
  '((t (:inherit shadow :slant italic)))
  "Face for notes in section headers, such as \"updating…\"."
  :group 'nael-infoview)

(defface nael-infoview-outdated
  '((t (:inherit shadow)))
  "Face for section content that does not describe the current location."
  :group 'nael-infoview)

(defcustom nael-infoview-sources-alist
  '((nael-mode lean-goal lean-subexpr lean-term-goal lean-messages
               lean-hover))
  "Alist mapping major modes to the sources shown for their buffers.
Each element is (MODE SOURCE...).  A buffer uses the first element
whose MODE it is derived from."
  :type '(alist :key-type symbol :value-type (repeat symbol))
  :group 'nael-infoview)

(defcustom nael-infoview-dim-delay 0.3
  "Seconds a section may be pending before it is shown as outdated.
Responses usually arrive sooner, so the common case never flickers."
  :type 'number
  :group 'nael-infoview)

(defcustom nael-infoview-pinned-refresh-delay 1.0
  "Seconds of no editing after which pinned views are re-queried."
  :type 'number
  :group 'nael-infoview)

(defcustom nael-infoview-refresh-delay 0.2
  "Seconds to collect refresh requests of a section before querying.
Sources whose state changes without point moving, such as the
diagnostics on the current line while Lean elaborates, ask for a
refresh; see `nael-infoview-refresh-source'.  The requests made in
the meantime result in one query."
  :type 'number
  :group 'nael-infoview)

(defcustom nael-infoview-auto-display nil
  "Whether enabling `nael-infoview-mode' displays the following view.
If nil, display it with `nael-infoview-toggle' or `nael-infoview-display'."
  :type 'boolean
  :group 'nael-infoview)

(defcustom nael-infoview-display-buffer-action
  '((display-buffer-reuse-window display-buffer-in-side-window)
    (side . right)
    (slot . 0)
    (window-width . 0.4)
    (preserve-size . (t . nil)))
  "Action used to display the following view.
A side window of fixed width keeps its size whatever the content.  See
`display-buffer' for the format."
  :type 'sexp
  :group 'nael-infoview)

(defcustom nael-infoview-pinned-display-buffer-action
  '((display-buffer-in-side-window)
    (side . right)
    (window-width . 0.4)
    (preserve-size . (t . nil)))
  "Action used to display a new pinned view.
See `display-buffer' for the format.  Each pinned view gets a side
window slot of its own, after those in use, so that it neither replaces
nor is replaced by another view."
  :type 'sexp
  :group 'nael-infoview)

(defcustom nael-infoview-window-resize 'grow-only
  "How a window showing a view, above or below others, follows content.
`grow-only' grows it to fit, up to `nael-infoview-window-max-height',
and never shrinks it; `fit' grows and shrinks it; nil never resizes it.
Windows that span the frame's height (such as the default side window
on the right) are never resized."
  :type '(choice (const :tag "Grow only" grow-only)
                 (const :tag "Fit to content" fit)
                 (const :tag "Never" nil))
  :group 'nael-infoview)

(defcustom nael-infoview-window-max-height 0.5
  "Largest height of a view window when resizing, as a frame fraction."
  :type 'number
  :group 'nael-infoview)

;;;; Sources

(cl-defstruct (nael-infoview-source
               (:constructor nael-infoview--make-source)
               (:copier nil))
  "One kind of state at a location; see `nael-infoview-define-source'."
  name title (order 50) (delay 0.1) request render key describe-empty
  (empty-policy 'keep-dimmed) suppress-when release retain)

(defvar nael-infoview--sources (make-hash-table :test #'eq)
  "Registered sources, by name.")

(defun nael-infoview-define-source (name &rest props)
  "Register the source NAME, described by PROPS.

PROPS is a property list:

`:title' (string) heads the source's section.
`:order' (number) sorts sections; lower comes first.
`:delay' (seconds) is how long point must rest before requesting.
`:request' is a function of one argument DONE.  It is called in the
  source buffer with point at the location, must arrange for
  (funcall DONE STATUS PAYLOAD) to be called once, STATUS being one of
  `ok', `error' or `timeout', and returns a function that cancels the
  request, or nil.  Calls of DONE after cancellation are ignored.
`:render' is a function of the payload of a successful response.  It
  returns the section body, a string, or nil if there is nothing here.
`:key', if non-nil, is a function of the payload; when two consecutive
  payloads have `equal' keys, the previous body is reused unrendered.
`:describe-empty', if non-nil, is a function of the payload of an empty
  response, returning a short note for the header (\"no goals\"), or
  nil for none.  Without it, the note is \"none here\".
`:empty-policy' is what an empty response does to the section:
  `keep-dimmed' (the default) keeps the previous body, dimmed, and adds
  the note to the header; `hide' removes the section; `placeholder'
  keeps only the header with the note, or removes the section if there
  is no note.
`:suppress-when' is a list of source names: while any of them has a
  non-empty result in the same view, this section is hidden.
`:release', if non-nil, is a function of the payload of a successful
  response, called once the payload is no longer needed: when it is
  ignored, empty or a duplicate (same key), or when the body rendered
  from it is replaced or its view killed.  Use it for payloads that
  hold resources of the server.
`:retain', if non-nil, is a function of such a payload that adds an
  owner, who will call `:release' too; it is called when a view's
  sections are copied.  Without it, sections with `:release' are not
  copied but requested again.

Return NAME."
  (puthash name
           (apply #'nael-infoview--make-source :name name props)
           nael-infoview--sources)
  name)

(defun nael-infoview--source (name)
  "Return the source named NAME, or signal an error."
  (or (gethash name nael-infoview--sources)
      (error "Unknown info-view source: %S" name)))

(defun nael-infoview--buffer-sources ()
  "Return the names of the sources for the current buffer."
  (cl-loop for (mode . sources) in nael-infoview-sources-alist
           when (derived-mode-p mode) return sources))

;;;; Views and sections

(cl-defstruct (nael-infoview--section
               (:constructor nael-infoview--make-section (source))
               (:copier nael-infoview--copy-section))
  source
  status          ; nil (never answered), `ok', `empty' or `error'
  content         ; last non-empty body
  payload         ; payload that `content' was rendered from
  key             ; key of the payload that produced `content'
  note            ; header note for `empty' and `error'
  pending         ; float-time since which it is pending, or nil
  (gen 0)         ; generation of the current request
  cancel          ; canceller of the in-flight request
  timer           ; debounce timer
  drawn)          ; what is drawn: (HEADER BODY DIMMED), or nil

(cl-defstruct (nael-infoview--view
               (:constructor nael-infoview--make-view)
               (:copier nil))
  buffer          ; the view's buffer
  following       ; non-nil for the following view
  marker          ; location
  tick            ; `buffer-chars-modified-tick' when located
  sources         ; source names
  sections        ; `nael-infoview--section's, in source order
  dim-timer
  refresh-timer)

(defvar nael-infoview--following nil
  "The following view, or nil.")

(defvar nael-infoview--pinned nil
  "The live pinned views.")

(defvar nael-infoview-request-view nil
  "The view whose section is being requested, while a `:request' runs.
Sources whose state depends on the view itself, not only on its
location, read it; see `nael-infoview-refresh-view-source'.")

(defvar nael-infoview-relocate-functions nil
  "Functions called with a view when it moves to a new location.
They run before the view's sections are scheduled, also when the view
stays in place but its buffer was edited.")

(defvar nael-infoview--last-buffer nil
  "The source buffer where a command was most recently run.")

(defvar-local nael-infoview--view nil
  "In a view buffer, its `nael-infoview--view'.")

(defun nael-infoview--live-p (view)
  "Return non-nil if VIEW's buffer is live."
  (and view (buffer-live-p (nael-infoview--view-buffer view))))

(defun nael-infoview--visible-p (view)
  "Return non-nil if VIEW is displayed in some window."
  (and (nael-infoview--live-p view)
       (get-buffer-window (nael-infoview--view-buffer view) t)))

(defun nael-infoview--location-buffer (view)
  "Return the live source buffer of VIEW's location, or nil."
  (when-let* ((marker (nael-infoview--view-marker view))
              (buffer (marker-buffer marker)))
    (and (buffer-live-p buffer) buffer)))

(defun nael-infoview-following-visible-p (&optional buffer)
  "Return non-nil if the following view is displayed in some window.
Any window on any frame counts, as for the rest of the info view.  If
BUFFER is non-nil, the view must also be located in BUFFER, that is,
show the state at point there."
  (let ((view nael-infoview--following))
    (and (nael-infoview--visible-p view)
         (or (null buffer)
             (eq (nael-infoview--location-buffer view) buffer)))))

(defvar nael-infoview-following-visibility-functions nil
  "Functions called when the following view is shown or hidden.
Each is called with one argument, non-nil if the view is now visible
in the sense of `nael-infoview-following-visible-p'.  This is noticed
when window buffers change (at the next redisplay), after the
info-view commands, after commands in source buffers, and when the
view is killed or pinned.")

(defvar nael-infoview--following-shown nil
  "Whether the following view was visible when last checked.")

(defun nael-infoview--check-visibility (&rest _)
  "Run `nael-infoview-following-visibility-functions' on a change.
Also meant for `window-buffer-change-functions', hence the ignored
arguments."
  (let ((shown (and (nael-infoview-following-visible-p) t)))
    (unless (eq shown nael-infoview--following-shown)
      (setq nael-infoview--following-shown shown)
      (with-demoted-errors
          "Error in `nael-infoview-following-visibility-functions': %S"
        (run-hook-with-args 'nael-infoview-following-visibility-functions
                            shown)))))

(add-hook 'window-buffer-change-functions #'nael-infoview--check-visibility)

(defun nael-infoview--describe-location (view)
  "Return VIEW's location as FILE:LINE:COL, or nil."
  (when-let* ((buffer (nael-infoview--location-buffer view)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (nael-infoview--view-marker view))
        (format "%s:%d:%d" (buffer-name)
                (line-number-at-pos) (current-column))))))

(defun nael-infoview--section-of (view name)
  "Return the section of VIEW for source NAME, or nil."
  (cl-find name (nael-infoview--view-sections view)
           :key #'nael-infoview--section-source))

(defun nael-infoview--set-sources (view sources)
  "Give VIEW one fresh section per member of SOURCES, sorted by order.
Does nothing if VIEW already has exactly these sources."
  (let ((sources (sort (copy-sequence sources)
                       :key (lambda (name)
                              (nael-infoview-source-order
                               (nael-infoview--source name))))))
    (unless (equal sources (nael-infoview--view-sources view))
      (mapc #'nael-infoview--abort (nael-infoview--view-sections view))
      (mapc #'nael-infoview--release-section
            (nael-infoview--view-sections view))
      (setf (nael-infoview--view-sources view) sources
            (nael-infoview--view-sections view)
            (mapcar #'nael-infoview--make-section sources))
      (with-current-buffer (nael-infoview--view-buffer view)
        (let ((inhibit-read-only t))
          (erase-buffer))))))

(defun nael-infoview--release (name payload)
  "Release PAYLOAD of a successful response of the source NAME."
  (when-let* ((release (nael-infoview-source-release
                        (nael-infoview--source name))))
    (with-demoted-errors "Error releasing an info-view payload: %S"
      (funcall release payload))))

(defun nael-infoview--release-section (section)
  "Release the payload that SECTION's content was rendered from."
  (when-let* ((payload (nael-infoview--section-payload section)))
    (setf (nael-infoview--section-payload section) nil)
    (nael-infoview--release (nael-infoview--section-source section)
                            payload)))

(defun nael-infoview--abort (section)
  "Cancel SECTION's timer and in-flight request; outdate its responses."
  (when-let* ((timer (nael-infoview--section-timer section)))
    (cancel-timer timer))
  (when-let* ((cancel (nael-infoview--section-cancel section)))
    (ignore-errors (funcall cancel)))
  (cl-incf (nael-infoview--section-gen section))
  (setf (nael-infoview--section-timer section) nil
        (nael-infoview--section-cancel section) nil))

;;;; Creating and killing views

(defun nael-infoview--create-view (name following)
  "Create a view in a new buffer named NAME; FOLLOWING as in the struct."
  (let* ((buffer (generate-new-buffer name))
         (view (nael-infoview--make-view :buffer buffer
                                         :following following)))
    (with-current-buffer buffer
      (nael-infoview-view-mode)
      (setq nael-infoview--view view)
      (add-hook 'kill-buffer-hook #'nael-infoview--view-killed nil t))
    (if following
        (setq nael-infoview--following view)
      (push view nael-infoview--pinned))
    view))

(defun nael-infoview--view-killed ()
  "Release what the view of the current buffer holds."
  (when-let* ((view nael-infoview--view))
    (mapc #'nael-infoview--abort (nael-infoview--view-sections view))
    (mapc #'nael-infoview--release-section (nael-infoview--view-sections view))
    (dolist (timer (list (nael-infoview--view-dim-timer view)
                         (nael-infoview--view-refresh-timer view)))
      (when timer (cancel-timer timer)))
    (when-let* ((marker (nael-infoview--view-marker view)))
      (set-marker marker nil))
    (if (eq view nael-infoview--following)
        (progn (setq nael-infoview--following nil)
               (nael-infoview--check-visibility))
      (setq nael-infoview--pinned (delq view nael-infoview--pinned)))))

(defun nael-infoview--following-view ()
  "Return the following view, creating it if needed."
  (if (nael-infoview--live-p nael-infoview--following)
      nael-infoview--following
    (nael-infoview--create-view "*nael-info*" t)))

;;;; Scheduling

(defun nael-infoview--relocate (view buffer pos)
  "Move VIEW to POS in BUFFER and schedule all its sections.
Each section is outdated at once and requested after its source's
delay.  Its content stays on screen until the response arrives."
  (if-let* ((marker (nael-infoview--view-marker view)))
      (set-marker marker pos buffer)
    (setf (nael-infoview--view-marker view)
          (with-current-buffer buffer (copy-marker pos))))
  (setf (nael-infoview--view-tick view)
        (with-current-buffer buffer (buffer-chars-modified-tick)))
  (nael-infoview--set-sources view (with-current-buffer buffer
                                     (nael-infoview--buffer-sources)))
  (with-demoted-errors "Error in `nael-infoview-relocate-functions': %S"
    (run-hook-with-args 'nael-infoview-relocate-functions view))
  (nael-infoview--schedule-all view nil))

(defun nael-infoview--schedule-all (view immediately)
  "Outdate every section of VIEW and schedule its request.
If IMMEDIATELY, request without waiting for the sources' delays."
  (let ((now (float-time)))
    (dolist (section (nael-infoview--view-sections view))
      (nael-infoview--abort section)
      (unless (nael-infoview--section-pending section)
        (setf (nael-infoview--section-pending section) now))
      (let ((source (nael-infoview--source
                     (nael-infoview--section-source section))))
        (setf (nael-infoview--section-timer section)
              (run-with-timer (if immediately 0
                                (nael-infoview-source-delay source))
                              nil #'nael-infoview--fetch view section)))))
  (nael-infoview--schedule-dim view))

(defun nael-infoview--schedule-dim (view)
  "Redraw VIEW once its pending sections are due to be dimmed."
  (unless (and (nael-infoview--view-dim-timer view)
               (memq (nael-infoview--view-dim-timer view) timer-list))
    (setf (nael-infoview--view-dim-timer view)
          (run-with-timer nael-infoview-dim-delay nil
                          (lambda ()
                            (setf (nael-infoview--view-dim-timer view) nil)
                            (when (nael-infoview--live-p view)
                              (nael-infoview--redraw view)))))))

(defun nael-infoview--fetch (view section)
  "Send SECTION's request for VIEW's location."
  (setf (nael-infoview--section-timer section) nil)
  (when-let* (((nael-infoview--live-p view))
              (buffer (nael-infoview--location-buffer view)))
    (let* ((source (nael-infoview--source
                    (nael-infoview--section-source section)))
           (gen (cl-incf (nael-infoview--section-gen section)))
           (answered nil)
           (done (lambda (status payload)
                   (setq answered t)
                   (nael-infoview--receive view section gen status payload)))
           (cancel
            (with-current-buffer buffer
              (save-excursion
                (goto-char (nael-infoview--view-marker view))
                (condition-case err
                    (let ((nael-infoview-request-view view))
                      (funcall (nael-infoview-source-request source) done))
                  (error (funcall done 'error
                                  (error-message-string err))
                         nil))))))
      ;; DONE may already have run, synchronously.
      (when (and (not answered)
                 (eql gen (nael-infoview--section-gen section)))
        (setf (nael-infoview--section-cancel section) cancel)))))

(defun nael-infoview-refresh-source (buffer name)
  "Query the sections of source NAME again in the views located in BUFFER.
For state that changes while point rests, such as diagnostics.  The
section stays as it is until the response arrives; requests within
`nael-infoview-refresh-delay' of each other result in one query.  The
following view is only refreshed while it is displayed."
  (dolist (view (cons nael-infoview--following nael-infoview--pinned))
    (when-let* (((nael-infoview--live-p view))
                ((or (not (nael-infoview--view-following view))
                     (nael-infoview--visible-p view)))
                ((eq (nael-infoview--location-buffer view) buffer))
                (section (nael-infoview--section-of view name))
                ;; A query is already due, and will see the change.
                ((not (nael-infoview--section-timer section))))
      ;; A request in flight may have been answered before the change.
      (nael-infoview--abort section)
      (setf (nael-infoview--section-timer section)
            (run-with-timer nael-infoview-refresh-delay nil
                            #'nael-infoview--fetch view section)))))

(defun nael-infoview-refresh-view-source (view name)
  "Query the section of source NAME of VIEW again, after the source's delay.
For state that depends on the view itself, such as what is selected
in it.  A pending query of the section is cancelled.  The section
stays as it is until the response arrives, dimmed if it is late."
  (when-let* (((nael-infoview--live-p view))
              (section (nael-infoview--section-of view name)))
    (nael-infoview--abort section)
    (unless (nael-infoview--section-pending section)
      (setf (nael-infoview--section-pending section) (float-time)))
    (setf (nael-infoview--section-timer section)
          (run-with-timer (nael-infoview-source-delay
                           (nael-infoview--source name))
                          nil #'nael-infoview--fetch view section))
    (nael-infoview--schedule-dim view)))

(defun nael-infoview--error-note (status payload)
  "Return a header note for a failed request with STATUS and PAYLOAD."
  (if (eq status 'timeout) "timed out"
    (concat "error"
            (when-let* ((message (cond ((stringp payload) payload)
                                       ((listp payload)
                                        (plist-get payload :message)))))
              (concat ": " (car (split-string message "\n")))))))

(defun nael-infoview--receive (view section gen status payload)
  "Record the response of SECTION's request number GEN for VIEW.
STATUS and PAYLOAD are as passed to a source's DONE.  Responses of
outdated requests are ignored.  A successful PAYLOAD that does not
end up as SECTION's `payload' is released."
  (let ((name (nael-infoview--section-source section)))
    (if (not (and (nael-infoview--live-p view)
                  (eql gen (nael-infoview--section-gen section))))
        (when (eq status 'ok)
          (nael-infoview--release name payload))
      (let ((source (nael-infoview--source name)))
        (setf (nael-infoview--section-cancel section) nil
              (nael-infoview--section-pending section) nil)
        (if (not (eq status 'ok))
            (setf (nael-infoview--section-status section) 'error
                  (nael-infoview--section-note section)
                  (nael-infoview--error-note status payload))
          (condition-case err
              (let* ((keyfn (nael-infoview-source-key source))
                     (key (and keyfn (funcall keyfn payload)))
                     (reuse (and key
                                 (eq (nael-infoview--section-status section)
                                     'ok)
                                 (equal key
                                        (nael-infoview--section-key section))))
                     (content
                      (if reuse
                          (nael-infoview--section-content section)
                        (funcall (nael-infoview-source-render source)
                                 payload))))
                (cond
                 ((and content (not reuse))
                  (nael-infoview--release-section section)
                  (setf (nael-infoview--section-payload section) payload))
                 ;; The previous payload stays: its body is still shown.
                 (t (nael-infoview--release name payload)))
                (if content
                    (setf (nael-infoview--section-status section) 'ok
                          (nael-infoview--section-content section) content
                          (nael-infoview--section-key section) key
                          (nael-infoview--section-note section) nil)
                  (setf (nael-infoview--section-status section) 'empty
                        (nael-infoview--section-note section)
                        (if-let* ((describe
                                   (nael-infoview-source-describe-empty
                                    source)))
                            (funcall describe payload)
                          "none here"))))
            (error
             (nael-infoview--release name payload)
             (setf (nael-infoview--section-status section) 'error
                   (nael-infoview--section-note section)
                   (nael-infoview--error-note 'error
                                              (error-message-string err))))))
        (nael-infoview--redraw view)))))

;;;; Drawing

(defun nael-infoview--suppressed-p (view section)
  "Return non-nil if another section of VIEW hides SECTION."
  (cl-some (lambda (name)
             (when-let* ((other (nael-infoview--section-of view name)))
               (eq (nael-infoview--section-status other) 'ok)))
           (nael-infoview-source-suppress-when
            (nael-infoview--source (nael-infoview--section-source section)))))

(defun nael-infoview--want (view section now)
  "Return how SECTION of VIEW should be drawn at time NOW.
The value is (HEADER BODY DIMMED), or nil to hide the section."
  (let* ((source (nael-infoview--source
                  (nael-infoview--section-source section)))
         (status (nael-infoview--section-status section))
         (content (nael-infoview--section-content section))
         (pending (nael-infoview--section-pending section))
         (late (and pending (>= (- now pending) nael-infoview-dim-delay)))
         (policy (nael-infoview-source-empty-policy source))
         (note (cond (late "updating…")
                     ((memq status '(empty error))
                      (nael-infoview--section-note section))))
         (header (concat
                  (propertize (nael-infoview-source-title source)
                              'face 'nael-infoview-section-header)
                  (when note
                    (propertize (concat "  (" note ")")
                                'face 'nael-infoview-note)))))
    (cond
     ((nael-infoview--suppressed-p view section) nil)
     ((null status) (and late (list header nil nil)))
     ((eq status 'ok) (list header content late))
     ((eq status 'error) (list header content t))
     ((eq policy 'hide) nil)
     ((eq policy 'placeholder)
      (and (nael-infoview--section-note section) (list header nil nil)))
     ;; `keep-dimmed'
     (t (list header content t)))))

(defun nael-infoview--same-drawing-p (a b)
  "Return non-nil if drawings A and B, as from `nael-infoview--want', agree."
  (or (and (null a) (null b))
      (and a b
           (string= (nth 0 a) (nth 0 b))
           (eq (nth 1 a) (nth 1 b))
           (eq (nth 2 a) (nth 2 b)))))

(defun nael-infoview--region (name)
  "Return (BEG . END) of the section of source NAME, or nil."
  (when-let* ((beg (text-property-any (point-min) (point-max)
                                      'nael-infoview-section name)))
    (cons beg (next-single-property-change beg 'nael-infoview-section
                                           nil (point-max)))))

(defun nael-infoview--insertion-point (view name)
  "Return where to insert the section of source NAME in VIEW's buffer."
  (or (cl-loop for later in (cdr (memq name (nael-infoview--view-sources view)))
               for region = (nael-infoview--region later)
               when region return (car region))
      (point-max)))

(defun nael-infoview--section-text (name drawing)
  "Return the text of the section of source NAME drawn as DRAWING."
  (pcase-let ((`(,header ,body ,dimmed) drawing))
    (when (and body dimmed)
      (setq body (copy-sequence body))
      (add-face-text-property 0 (length body) 'nael-infoview-outdated
                              nil body))
    (propertize (concat header "\n" (when body (concat body "\n")) "\n")
                'nael-infoview-section name)))

(defun nael-infoview--replace-region (beg end text)
  "Replace BEG..END of the current buffer with TEXT.
Point and the points and starts of the windows showing the buffer
stay on the same text if they are outside the region, and at the same
offset into it (at most its new end) if they are inside, so that
replacing a section neither moves the cursor away from it nor scrolls."
  (let* ((windows (get-buffer-window-list nil nil t))
         (points (mapcar #'window-point windows))
         (starts (mapcar #'window-start windows))
         (opoint (point))
         (inhibit-read-only t))
    (goto-char beg)
    (delete-region beg end)
    (insert text)
    (let ((new-end (point)))
      (cl-flet ((adjust (pos)
                  (cond ((<= pos beg) pos)
                        ((>= pos end) (+ pos (- new-end end)))
                        (t (min pos new-end)))))
        (goto-char (adjust opoint))
        (cl-mapc (lambda (window pos start)
                   (set-window-point window (adjust pos))
                   (when (> start beg)
                     (set-window-start
                      window (save-excursion
                               (goto-char (adjust start))
                               (line-beginning-position))
                      t)))
                 windows points starts)))))

(defun nael-infoview-replace-body-text (beg end string)
  "Replace BEG..END of a section's body in the current view with STRING.
BEG and END must lie within the body of one section.  The section's
content is changed the same way, so the change survives redraws of the
section, and the section is not considered changed.  This is for
changes that a source makes to its own rendering, such as expanding a
fold.  Return non-nil on success, nil if BEG..END is not in a body."
  (when-let* ((view nael-infoview--view)
              (name (get-text-property beg 'nael-infoview-section))
              (section (nael-infoview--section-of view name))
              (drawn (nael-infoview--section-drawn section))
              (body (nth 1 drawn))
              ((eq body (nael-infoview--section-content section)))
              (region (nael-infoview--region name))
              (body-beg (+ (car region) (length (nth 0 drawn)) 1))
              ((<= body-beg beg end (+ body-beg (length body)))))
    (let* ((content (concat (substring body 0 (- beg body-beg))
                            string
                            (substring body (- end body-beg))))
           (text (propertize string 'nael-infoview-section name)))
      (when (nth 2 drawn)
        (add-face-text-property 0 (length text) 'nael-infoview-outdated
                                nil text))
      (nael-infoview--replace-region beg end text)
      (setf (nael-infoview--section-content section) content
            (nael-infoview--section-drawn section)
            (list (nth 0 drawn) content (nth 2 drawn)))
      t)))

(defun nael-infoview--redraw (view)
  "Bring VIEW's buffer up to date, replacing only sections that changed."
  (with-current-buffer (nael-infoview--view-buffer view)
    (let ((inhibit-read-only t)
          (now (float-time))
          (changed nil))
      (dolist (section (nael-infoview--view-sections view))
        (let ((want (nael-infoview--want view section now))
              (name (nael-infoview--section-source section)))
          (unless (nael-infoview--same-drawing-p
                   want (nael-infoview--section-drawn section))
            (setq changed t)
            (let* ((region (nael-infoview--region name))
                   (beg (if region (car region)
                          (nael-infoview--insertion-point view name))))
              (nael-infoview--replace-region
               beg (if region (cdr region) beg)
               (if want (nael-infoview--section-text name want) "")))
            (setf (nael-infoview--section-drawn section) want))))
      (force-mode-line-update)
      (when changed
        (nael-infoview--resize view)))
    (when (cl-some #'nael-infoview--section-pending
                   (nael-infoview--view-sections view))
      (nael-infoview--schedule-dim view))))

(defun nael-infoview--resize (view)
  "Resize the windows showing VIEW per `nael-infoview-window-resize'."
  (when nael-infoview-window-resize
    (dolist (window (get-buffer-window-list (nael-infoview--view-buffer view)
                                            nil t))
      (unless (window-full-height-p window)
        (ignore-errors
          (fit-window-to-buffer
           window
           (floor (* nael-infoview-window-max-height
                     (frame-height (window-frame window))))
           (and (eq nael-infoview-window-resize 'grow-only)
                (window-total-height window))))))))

(defun nael-infoview--header-line ()
  "Return the header line of the current view buffer."
  (when-let* ((view nael-infoview--view))
    (concat
     (if (nael-infoview--view-following view) "Following " "Pinned at ")
     (or (nael-infoview--describe-location view)
         (if (nael-infoview--view-marker view) "(buffer killed)"
           "(nowhere yet)"))
     (when (cl-some (lambda (section)
                      (when-let* ((pending
                                   (nael-infoview--section-pending section)))
                        (>= (- (float-time) pending)
                            nael-infoview-dim-delay)))
                    (nael-infoview--view-sections view))
       (propertize "  ·  updating" 'face 'nael-infoview-note)))))

;;;; Source buffers

(defvar-local nael-infoview-location-function nil
  "Function that gives the location the info view shows for point, or nil.
It is called with no argument in a source buffer, and returns a
position.  Points with the same location are one for the following
view: moving between them neither relocates it nor sends requests.
For example, a buffer of search results may map every point of a
line to the start of the line's entry.  If nil, the location is point.")

(defun nael-infoview--location-at (&optional pos)
  "Return the location of POS (default: point) in the current buffer.
See `nael-infoview-location-function'."
  (let ((pos (or pos (point))))
    (or (and nael-infoview-location-function
             (save-excursion
               (goto-char pos)
               (funcall nael-infoview-location-function)))
        pos)))

(defun nael-infoview--post-command ()
  "Move the following view to point if its location or the buffer changed.
See `nael-infoview-location-function'."
  (setq nael-infoview--last-buffer (current-buffer))
  (let ((view nael-infoview--following))
    (when (nael-infoview--visible-p view)
      (let ((location (nael-infoview--location-at)))
        (unless (and (eq (nael-infoview--location-buffer view)
                         (current-buffer))
                     (= (nael-infoview--view-marker view) location)
                     (eql (nael-infoview--view-tick view)
                          (buffer-chars-modified-tick)))
          (nael-infoview--relocate view (current-buffer) location)))))
  (nael-infoview--check-visibility))

(defun nael-infoview--after-change (&rest _)
  "Schedule a refresh of the pinned views located in this buffer."
  (dolist (view nael-infoview--pinned)
    (when (eq (nael-infoview--location-buffer view) (current-buffer))
      (when-let* ((timer (nael-infoview--view-refresh-timer view)))
        (cancel-timer timer))
      (setf (nael-infoview--view-refresh-timer view)
            (run-with-timer
             nael-infoview-pinned-refresh-delay nil
             (lambda ()
               (setf (nael-infoview--view-refresh-timer view) nil)
               (when (nael-infoview--live-p view)
                 (nael-infoview--schedule-all view t))))))))

(defvar-keymap nael-infoview-mode-map
  :doc "Keymap for `nael-infoview-mode'.
Empty: by convention, the `C-c C-LETTER' keys belong to major modes,
so `nael-mode-map' binds the info-view commands.")

;;;###autoload
(define-minor-mode nael-infoview-mode
  "Show language-server state at point in an info view.

The following view, `*nael-info*', shows the state at point in the
most recently used buffer where this mode is on.  Pin it to keep the
state of one location in view while moving elsewhere.  The sections
shown are given by `nael-infoview-sources-alist'.

\\{nael-infoview-mode-map}"
  :lighter " Info"
  :group 'nael-infoview
  (if nael-infoview-mode
      (progn
        (unless (nael-infoview--buffer-sources)
          (setq nael-infoview-mode nil)
          (user-error "No info-view sources for %s; see `%s'"
                      major-mode 'nael-infoview-sources-alist))
        (add-hook 'post-command-hook #'nael-infoview--post-command nil t)
        (add-hook 'after-change-functions #'nael-infoview--after-change nil t)
        (setq nael-infoview--last-buffer (current-buffer))
        (when (and nael-infoview-auto-display
                   (not (nael-infoview--visible-p nael-infoview--following)))
          (nael-infoview-display)))
    (remove-hook 'post-command-hook #'nael-infoview--post-command t)
    (remove-hook 'after-change-functions #'nael-infoview--after-change t)))

(defun nael-infoview-refresh-buffer ()
  "Re-query the views located in the current buffer."
  (dolist (view (cons nael-infoview--following nael-infoview--pinned))
    (when (and (nael-infoview--live-p view)
               (eq (nael-infoview--location-buffer view) (current-buffer)))
      (nael-infoview--schedule-all view t))))

;;;; Windows

(defun nael-infoview--fresh-slot (side)
  "Return a side-window slot on SIDE after every slot in use."
  (1+ (apply #'max 0
             (cl-loop for window in (window-list nil 'nomini)
                      when (eq (window-parameter window 'window-side) side)
                      collect (or (window-parameter window 'window-slot) 0)))))

(defun nael-infoview--display-pinned (buffer)
  "Display the pinned view BUFFER in a side-window slot of its own."
  (let* ((action nael-infoview-pinned-display-buffer-action)
         (side (alist-get 'side (cdr action) 'bottom)))
    (display-buffer buffer
                    (cons (car action)
                          (cons (cons 'slot (nael-infoview--fresh-slot side))
                                (cdr action))))))

(defun nael-infoview--vacate-slot (buffer)
  "Move the side windows showing BUFFER to slots of their own.
The following view's slot is then free for a new following view."
  (dolist (window (get-buffer-window-list buffer nil t))
    (when-let* ((side (window-parameter window 'window-side)))
      (set-window-parameter window 'window-slot
                            (nael-infoview--fresh-slot side)))))

;;;; Commands

(defun nael-infoview--source-buffer ()
  "Return the source buffer that commands invoked here should act on."
  (cond (nael-infoview-mode (current-buffer))
        ((and nael-infoview--view
              (nael-infoview--location-buffer nael-infoview--view)))
        ((buffer-live-p nael-infoview--last-buffer) nael-infoview--last-buffer)
        (t (user-error "No buffer with `nael-infoview-mode'"))))

(defun nael-infoview--source-point (buffer)
  "Return the location of point in source BUFFER, seen from its window.
See `nael-infoview-location-function'."
  (with-current-buffer buffer
    (nael-infoview--location-at
     (if-let* ((window (get-buffer-window buffer)))
         (window-point window)
       (point)))))

;;;###autoload
(defun nael-infoview-display ()
  "Display the following view, showing the state at point.
In a buffer that has info-view sources, turn on `nael-infoview-mode'
first if needed."
  (interactive)
  (when (and (not nael-infoview-mode)
             (not nael-infoview--view)
             (nael-infoview--buffer-sources))
    (let ((nael-infoview-auto-display nil))
      (nael-infoview-mode 1)))
  (let* ((buffer (nael-infoview--source-buffer))
         (view (nael-infoview--following-view)))
    (display-buffer (nael-infoview--view-buffer view)
                    nael-infoview-display-buffer-action)
    (nael-infoview--relocate view buffer (nael-infoview--source-point buffer))
    (nael-infoview--schedule-all view t)
    (nael-infoview--check-visibility)))

(defvar nael-infoview--hidden-pinned nil
  "The pinned views that `nael-infoview-toggle' last hid.")

;;;###autoload
(defun nael-infoview-toggle ()
  "Hide every displayed view, or, if none is, display them again.
Hiding keeps the views' buffers.  Displaying shows the following view,
brought up to date with point, and the pinned views that were hidden."
  (interactive)
  (let ((shown (cl-remove-if-not
                #'nael-infoview--visible-p
                (cons nael-infoview--following nael-infoview--pinned))))
    (if shown
        (progn
          (setq nael-infoview--hidden-pinned
                (remq nael-infoview--following shown))
          (dolist (view shown)
            (dolist (window (get-buffer-window-list
                             (nael-infoview--view-buffer view) nil t))
              (quit-restore-window window)))
          (nael-infoview--check-visibility))
      (nael-infoview-display)
      (dolist (view (reverse nael-infoview--hidden-pinned))
        (when (and (nael-infoview--live-p view)
                   (memq view nael-infoview--pinned))
          (nael-infoview--display-pinned (nael-infoview--view-buffer view))))
      (setq nael-infoview--hidden-pinned nil))))

;;;###autoload
(defun nael-infoview-pin ()
  "Pin the following view, or, if there is none, follow point again.
Pinning freezes the following view at its location: moving point no
longer changes it, while edits to its buffer update it.  Use
\\[nael-infoview-pin-copy] instead to keep a following view too."
  (interactive)
  (let ((view nael-infoview--following))
    (if (not (nael-infoview--live-p view))
        (nael-infoview-display)
      (setf (nael-infoview--view-following view) nil)
      (setq nael-infoview--following nil)
      (push view nael-infoview--pinned)
      (nael-infoview--check-visibility)
      (nael-infoview--vacate-slot (nael-infoview--view-buffer view))
      (with-current-buffer (nael-infoview--view-buffer view)
        (rename-buffer (format "*nael-info: %s*"
                               (or (nael-infoview--describe-location view)
                                   "nowhere"))
                       t)
        (force-mode-line-update))
      (message "Pinned; %s follows point again"
               (substitute-command-keys "\\[nael-infoview-pin]")))))

;;;###autoload
(defun nael-infoview-pin-copy ()
  "Open a new pinned view; the following view keeps following.
From a source buffer, the new view is located at point; from a view,
at that view's location."
  (interactive)
  (let* ((from nael-infoview--view)
         (buffer (nael-infoview--source-buffer))
         (pos (if (and from (nael-infoview--view-marker from))
                  (marker-position (nael-infoview--view-marker from))
                (nael-infoview--source-point buffer)))
         (template (or from nael-infoview--following))
         (view (nael-infoview--create-view "*nael-info: pinned*" nil)))
    (setf (nael-infoview--view-marker view)
          (with-current-buffer buffer (copy-marker pos))
          (nael-infoview--view-tick view)
          (with-current-buffer buffer (buffer-chars-modified-tick)))
    (nael-infoview--set-sources view (with-current-buffer buffer
                                       (nael-infoview--buffer-sources)))
    (if (and (nael-infoview--live-p template)
             (eq (nael-infoview--location-buffer template) buffer)
             (eql (marker-position (nael-infoview--view-marker template)) pos)
             (equal (nael-infoview--view-sources template)
                    (nael-infoview--view-sources view))
             (not (cl-some #'nael-infoview--section-pending
                           (nael-infoview--view-sections template)))
             (cl-every (lambda (name)
                         (let ((source (nael-infoview--source name)))
                           (or (nael-infoview-source-retain source)
                               (not (nael-infoview-source-release source)))))
                       (nael-infoview--view-sources view)))
        ;; Already fresh for this location: copy instead of asking again.
        (setf (nael-infoview--view-sections view)
              (mapcar (lambda (section)
                        (let ((copy (nael-infoview--copy-section section)))
                          (setf (nael-infoview--section-timer copy) nil
                                (nael-infoview--section-cancel copy) nil
                                (nael-infoview--section-drawn copy) nil)
                          (when-let* ((payload
                                       (nael-infoview--section-payload copy))
                                      (retain (nael-infoview-source-retain
                                               (nael-infoview--source
                                                (nael-infoview--section-source
                                                 copy)))))
                            (funcall retain payload))
                          copy))
                      (nael-infoview--view-sections template)))
      (nael-infoview--schedule-all view t))
    (with-current-buffer (nael-infoview--view-buffer view)
      (rename-buffer (format "*nael-info: %s*"
                             (nael-infoview--describe-location view))
                     t))
    (nael-infoview--redraw view)
    (nael-infoview--display-pinned (nael-infoview--view-buffer view))))

(defun nael-infoview-follow ()
  "Make the current pinned view follow point again.
If there already is a following view, close this one and show that."
  (interactive)
  (let ((view (or nael-infoview--view (user-error "Not in an info view"))))
    (cond
     ((nael-infoview--view-following view)
      (message "Already following"))
     ((nael-infoview--live-p nael-infoview--following)
      (let ((following (nael-infoview--view-buffer nael-infoview--following)))
        (unless (get-buffer-window following t)
          (set-window-buffer (selected-window) following))
        (kill-buffer (nael-infoview--view-buffer view))))
     (t
      (let ((buffer (nael-infoview--source-buffer)))
        (setq nael-infoview--pinned (delq view nael-infoview--pinned)
              nael-infoview--following view)
        (setf (nael-infoview--view-following view) t)
        (rename-buffer "*nael-info*" t)
        (when-let* ((buffer (if (buffer-live-p nael-infoview--last-buffer)
                                nael-infoview--last-buffer
                              buffer)))
          (nael-infoview--relocate view buffer
                                   (nael-infoview--source-point buffer))
          (nael-infoview--schedule-all view t))
        (nael-infoview--check-visibility))))))

(defun nael-infoview-refresh ()
  "Re-query every section of the current view now."
  (interactive)
  (let ((view (or nael-infoview--view (user-error "Not in an info view"))))
    (nael-infoview--schedule-all view t)))

(defun nael-infoview-goto-location ()
  "Jump to the location of the current view."
  (interactive)
  (let* ((view (or nael-infoview--view (user-error "Not in an info view")))
         (buffer (or (nael-infoview--location-buffer view)
                     (user-error "The view's buffer was killed")))
         (pos (marker-position (nael-infoview--view-marker view))))
    (pop-to-buffer buffer)
    (goto-char pos)))

(defun nael-infoview-pin-dwim ()
  "In a following view, pin it; in a pinned view, follow point again."
  (interactive)
  (if (and nael-infoview--view
           (not (nael-infoview--view-following nael-infoview--view)))
      (nael-infoview-follow)
    (nael-infoview-pin)))

(defvar-keymap nael-infoview-view-mode-map
  :doc "Keymap for `nael-infoview-view-mode'."
  :parent special-mode-map
  "p" #'nael-infoview-pin-dwim
  "P" #'nael-infoview-pin-copy
  "u" #'nael-infoview-follow
  "g" #'nael-infoview-refresh
  "RET" #'nael-infoview-goto-location)

(define-derived-mode nael-infoview-view-mode special-mode "Nael-Info"
  "Major mode of info-view buffers; see `nael-infoview-mode'.

\\{nael-infoview-view-mode-map}"
  :group 'nael-infoview
  (setq-local header-line-format '(:eval (nael-infoview--header-line)))
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (nael-infoview-refresh)))
  (buffer-disable-undo))

(provide 'nael-infoview)

;;; nael-infoview.el ends here
