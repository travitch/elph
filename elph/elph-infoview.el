;;; elph-infoview.el --- Views of language-server state at a location  -*- lexical-binding: t; -*-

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
;; - A *source* (`elph-infoview-define-source') says how to request one
;;   kind of state at point and how to render the result.
;; - A *view* shows the sections of a list of sources for one location.
;;   There is at most one *following* view, which tracks point in the
;;   most recently used buffer where `elph-infoview-mode' is on, and any
;;   number of *pinned* views, each fixed at a marker.
;; - Each section of each view has its own debounce timer, request
;;   generation and canceller, so sections update independently and a
;;   response for a location the view has left is never displayed.
;;
;; The Lean sources live in `elph-infoview-lean'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup elph-infoview nil
  "Views of language-server state, such as proof goals, at a location."
  :group 'elph
  :link '(emacs-library-link :tag "Source Lisp File" "elph-infoview.el")
  :prefix "elph-infoview-")

(defface elph-infoview-section-header
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Face for the header of each section of an info view."
  :group 'elph-infoview)

(defface elph-infoview-note
  '((t (:inherit shadow :slant italic)))
  "Face for notes in section headers, such as \"updating…\"."
  :group 'elph-infoview)

(defface elph-infoview-outdated
  '((t (:inherit shadow)))
  "Face for section content that does not describe the current location."
  :group 'elph-infoview)

(defcustom elph-infoview-sources-alist
  '((elph-mode lean-goal lean-subexpr lean-term-goal lean-messages
               lean-hover))
  "Alist mapping major modes to the sources shown for their buffers.
Each element is (MODE SOURCE...).  A buffer uses the first element
whose MODE it is derived from."
  :type '(alist :key-type symbol :value-type (repeat symbol))
  :group 'elph-infoview)

(defcustom elph-infoview-dim-delay 0.3
  "Seconds a section may be pending before it is shown as outdated.
Responses usually arrive sooner, so the common case never flickers."
  :type 'number
  :group 'elph-infoview)

(defcustom elph-infoview-pinned-refresh-delay 1.0
  "Seconds of no editing after which pinned views are re-queried."
  :type 'number
  :group 'elph-infoview)

(defcustom elph-infoview-refresh-delay 0.2
  "Seconds to collect refresh requests of a section before querying.
Sources whose state changes without point moving, such as the
diagnostics on the current line while Lean elaborates, ask for a
refresh; see `elph-infoview-refresh-source'.  The requests made in
the meantime result in one query."
  :type 'number
  :group 'elph-infoview)

(defcustom elph-infoview-auto-display nil
  "Whether enabling `elph-infoview-mode' displays the following view.
If nil, display it with `elph-infoview-toggle' or `elph-infoview-display'."
  :type 'boolean
  :group 'elph-infoview)

(defcustom elph-infoview-display-buffer-action
  '((display-buffer-reuse-window display-buffer-in-side-window)
    (side . right)
    (slot . 0)
    (window-width . 0.4)
    (preserve-size . (t . nil)))
  "Action used to display the following view.
A side window of fixed width keeps its size whatever the content.  See
`display-buffer' for the format."
  :type 'sexp
  :group 'elph-infoview)

(defcustom elph-infoview-pinned-display-buffer-action
  '((display-buffer-in-side-window)
    (side . right)
    (window-width . 0.4)
    (preserve-size . (t . nil)))
  "Action used to display a new pinned view.
See `display-buffer' for the format.  Each pinned view gets a side
window slot of its own, after those in use, so that it neither replaces
nor is replaced by another view."
  :type 'sexp
  :group 'elph-infoview)

(defcustom elph-infoview-window-resize 'grow-only
  "How a window showing a view, above or below others, follows content.
`grow-only' grows it to fit, up to `elph-infoview-window-max-height',
and never shrinks it; `fit' grows and shrinks it; nil never resizes it.
Windows that span the frame's height (such as the default side window
on the right) are never resized."
  :type '(choice (const :tag "Grow only" grow-only)
                 (const :tag "Fit to content" fit)
                 (const :tag "Never" nil))
  :group 'elph-infoview)

(defcustom elph-infoview-window-max-height 0.5
  "Largest height of a view window when resizing, as a frame fraction."
  :type 'number
  :group 'elph-infoview)

;;;; Sources

(cl-defstruct (elph-infoview-source
               (:constructor elph-infoview--make-source)
               (:copier nil))
  "One kind of state at a location; see `elph-infoview-define-source'."
  name title (order 50) (delay 0.1) request render key describe-empty
  (empty-policy 'keep-dimmed) suppress-when release retain)

(defvar elph-infoview--sources (make-hash-table :test #'eq)
  "Registered sources, by name.")

(defun elph-infoview-define-source (name &rest props)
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
           (apply #'elph-infoview--make-source :name name props)
           elph-infoview--sources)
  name)

(defun elph-infoview--source (name)
  "Return the source named NAME, or signal an error."
  (or (gethash name elph-infoview--sources)
      (error "Unknown info-view source: %S" name)))

(defun elph-infoview--buffer-sources ()
  "Return the names of the sources for the current buffer."
  (cl-loop for (mode . sources) in elph-infoview-sources-alist
           when (derived-mode-p mode) return sources))

;;;; Views and sections

(cl-defstruct (elph-infoview--section
               (:constructor elph-infoview--make-section (source))
               (:copier elph-infoview--copy-section))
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

(cl-defstruct (elph-infoview--view
               (:constructor elph-infoview--make-view)
               (:copier nil))
  buffer          ; the view's buffer
  following       ; non-nil for the following view
  marker          ; location
  tick            ; `buffer-chars-modified-tick' when located
  sources         ; source names
  sections        ; `elph-infoview--section's, in source order
  dim-timer
  refresh-timer)

(defvar elph-infoview--following nil
  "The following view, or nil.")

(defvar elph-infoview--pinned nil
  "The live pinned views.")

(defvar elph-infoview-request-view nil
  "The view whose section is being requested, while a `:request' runs.
Sources whose state depends on the view itself, not only on its
location, read it; see `elph-infoview-refresh-view-source'.")

(defvar elph-infoview-relocate-functions nil
  "Functions called with a view when it moves to a new location.
They run before the view's sections are scheduled, also when the view
stays in place but its buffer was edited.")

(defvar elph-infoview--last-buffer nil
  "The source buffer where a command was most recently run.")

(defvar-local elph-infoview--view nil
  "In a view buffer, its `elph-infoview--view'.")

(defun elph-infoview--live-p (view)
  "Return non-nil if VIEW's buffer is live."
  (and view (buffer-live-p (elph-infoview--view-buffer view))))

(defun elph-infoview--visible-p (view)
  "Return non-nil if VIEW is displayed in some window."
  (and (elph-infoview--live-p view)
       (get-buffer-window (elph-infoview--view-buffer view) t)))

(defun elph-infoview--location-buffer (view)
  "Return the live source buffer of VIEW's location, or nil."
  (when-let* ((marker (elph-infoview--view-marker view))
              (buffer (marker-buffer marker)))
    (and (buffer-live-p buffer) buffer)))

(defun elph-infoview-following-visible-p (&optional buffer)
  "Return non-nil if the following view is displayed in some window.
Any window on any frame counts, as for the rest of the info view.  If
BUFFER is non-nil, the view must also be located in BUFFER, that is,
show the state at point there."
  (let ((view elph-infoview--following))
    (and (elph-infoview--visible-p view)
         (or (null buffer)
             (eq (elph-infoview--location-buffer view) buffer)))))

(defvar elph-infoview-following-visibility-functions nil
  "Functions called when the following view is shown or hidden.
Each is called with one argument, non-nil if the view is now visible
in the sense of `elph-infoview-following-visible-p'.  This is noticed
when window buffers change (at the next redisplay), after the
info-view commands, after commands in source buffers, and when the
view is killed or pinned.")

(defvar elph-infoview--following-shown nil
  "Whether the following view was visible when last checked.")

(defun elph-infoview--check-visibility (&rest _)
  "Run `elph-infoview-following-visibility-functions' on a change.
Also meant for `window-buffer-change-functions', hence the ignored
arguments."
  (let ((shown (and (elph-infoview-following-visible-p) t)))
    (unless (eq shown elph-infoview--following-shown)
      (setq elph-infoview--following-shown shown)
      (with-demoted-errors
          "Error in `elph-infoview-following-visibility-functions': %S"
        (run-hook-with-args 'elph-infoview-following-visibility-functions
                            shown)))))

(add-hook 'window-buffer-change-functions #'elph-infoview--check-visibility)

(defun elph-infoview--describe-location (view)
  "Return VIEW's location as FILE:LINE:COL, or nil."
  (when-let* ((buffer (elph-infoview--location-buffer view)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (elph-infoview--view-marker view))
        (format "%s:%d:%d" (buffer-name)
                (line-number-at-pos) (current-column))))))

(defun elph-infoview--section-of (view name)
  "Return the section of VIEW for source NAME, or nil."
  (cl-find name (elph-infoview--view-sections view)
           :key #'elph-infoview--section-source))

(defun elph-infoview--set-sources (view sources)
  "Give VIEW one fresh section per member of SOURCES, sorted by order.
Does nothing if VIEW already has exactly these sources."
  (let ((sources (sort (copy-sequence sources)
                       :key (lambda (name)
                              (elph-infoview-source-order
                               (elph-infoview--source name))))))
    (unless (equal sources (elph-infoview--view-sources view))
      (mapc #'elph-infoview--abort (elph-infoview--view-sections view))
      (mapc #'elph-infoview--release-section
            (elph-infoview--view-sections view))
      (setf (elph-infoview--view-sources view) sources
            (elph-infoview--view-sections view)
            (mapcar #'elph-infoview--make-section sources))
      (with-current-buffer (elph-infoview--view-buffer view)
        (let ((inhibit-read-only t))
          (erase-buffer))))))

(defun elph-infoview--release (name payload)
  "Release PAYLOAD of a successful response of the source NAME."
  (when-let* ((release (elph-infoview-source-release
                        (elph-infoview--source name))))
    (with-demoted-errors "Error releasing an info-view payload: %S"
      (funcall release payload))))

(defun elph-infoview--release-section (section)
  "Release the payload that SECTION's content was rendered from."
  (when-let* ((payload (elph-infoview--section-payload section)))
    (setf (elph-infoview--section-payload section) nil)
    (elph-infoview--release (elph-infoview--section-source section)
                            payload)))

(defun elph-infoview--abort (section)
  "Cancel SECTION's timer and in-flight request; outdate its responses."
  (when-let* ((timer (elph-infoview--section-timer section)))
    (cancel-timer timer))
  (when-let* ((cancel (elph-infoview--section-cancel section)))
    (ignore-errors (funcall cancel)))
  (cl-incf (elph-infoview--section-gen section))
  (setf (elph-infoview--section-timer section) nil
        (elph-infoview--section-cancel section) nil))

;;;; Creating and killing views

(defun elph-infoview--create-view (name following)
  "Create a view in a new buffer named NAME; FOLLOWING as in the struct."
  (let* ((buffer (generate-new-buffer name))
         (view (elph-infoview--make-view :buffer buffer
                                         :following following)))
    (with-current-buffer buffer
      (elph-infoview-view-mode)
      (setq elph-infoview--view view)
      (add-hook 'kill-buffer-hook #'elph-infoview--view-killed nil t))
    (if following
        (setq elph-infoview--following view)
      (push view elph-infoview--pinned))
    view))

(defun elph-infoview--view-killed ()
  "Release what the view of the current buffer holds."
  (when-let* ((view elph-infoview--view))
    (mapc #'elph-infoview--abort (elph-infoview--view-sections view))
    (mapc #'elph-infoview--release-section (elph-infoview--view-sections view))
    (dolist (timer (list (elph-infoview--view-dim-timer view)
                         (elph-infoview--view-refresh-timer view)))
      (when timer (cancel-timer timer)))
    (when-let* ((marker (elph-infoview--view-marker view)))
      (set-marker marker nil))
    (if (eq view elph-infoview--following)
        (progn (setq elph-infoview--following nil)
               (elph-infoview--check-visibility))
      (setq elph-infoview--pinned (delq view elph-infoview--pinned)))))

(defun elph-infoview--following-view ()
  "Return the following view, creating it if needed."
  (if (elph-infoview--live-p elph-infoview--following)
      elph-infoview--following
    (elph-infoview--create-view "*elph-info*" t)))

;;;; Scheduling

(defun elph-infoview--relocate (view buffer pos)
  "Move VIEW to POS in BUFFER and schedule all its sections.
Each section is outdated at once and requested after its source's
delay.  Its content stays on screen until the response arrives."
  (if-let* ((marker (elph-infoview--view-marker view)))
      (set-marker marker pos buffer)
    (setf (elph-infoview--view-marker view)
          (with-current-buffer buffer (copy-marker pos))))
  (setf (elph-infoview--view-tick view)
        (with-current-buffer buffer (buffer-chars-modified-tick)))
  (elph-infoview--set-sources view (with-current-buffer buffer
                                     (elph-infoview--buffer-sources)))
  (with-demoted-errors "Error in `elph-infoview-relocate-functions': %S"
    (run-hook-with-args 'elph-infoview-relocate-functions view))
  (elph-infoview--schedule-all view nil))

(defun elph-infoview--schedule-all (view immediately)
  "Outdate every section of VIEW and schedule its request.
If IMMEDIATELY, request without waiting for the sources' delays."
  (let ((now (float-time)))
    (dolist (section (elph-infoview--view-sections view))
      (elph-infoview--abort section)
      (unless (elph-infoview--section-pending section)
        (setf (elph-infoview--section-pending section) now))
      (let ((source (elph-infoview--source
                     (elph-infoview--section-source section))))
        (setf (elph-infoview--section-timer section)
              (run-with-timer (if immediately 0
                                (elph-infoview-source-delay source))
                              nil #'elph-infoview--fetch view section)))))
  (elph-infoview--schedule-dim view))

(defun elph-infoview--schedule-dim (view)
  "Redraw VIEW once its pending sections are due to be dimmed."
  (unless (and (elph-infoview--view-dim-timer view)
               (memq (elph-infoview--view-dim-timer view) timer-list))
    (setf (elph-infoview--view-dim-timer view)
          (run-with-timer elph-infoview-dim-delay nil
                          (lambda ()
                            (setf (elph-infoview--view-dim-timer view) nil)
                            (when (elph-infoview--live-p view)
                              (elph-infoview--redraw view)))))))

(defun elph-infoview--fetch (view section)
  "Send SECTION's request for VIEW's location."
  (setf (elph-infoview--section-timer section) nil)
  (when-let* (((elph-infoview--live-p view))
              (buffer (elph-infoview--location-buffer view)))
    (let* ((source (elph-infoview--source
                    (elph-infoview--section-source section)))
           (gen (cl-incf (elph-infoview--section-gen section)))
           (answered nil)
           (done (lambda (status payload)
                   (setq answered t)
                   (elph-infoview--receive view section gen status payload)))
           (cancel
            (with-current-buffer buffer
              (save-excursion
                (goto-char (elph-infoview--view-marker view))
                (condition-case err
                    (let ((elph-infoview-request-view view))
                      (funcall (elph-infoview-source-request source) done))
                  (error (funcall done 'error
                                  (error-message-string err))
                         nil))))))
      ;; DONE may already have run, synchronously.
      (when (and (not answered)
                 (eql gen (elph-infoview--section-gen section)))
        (setf (elph-infoview--section-cancel section) cancel)))))

(defun elph-infoview-refresh-source (buffer name)
  "Query the sections of source NAME again in the views located in BUFFER.
For state that changes while point rests, such as diagnostics.  The
section stays as it is until the response arrives; requests within
`elph-infoview-refresh-delay' of each other result in one query.  The
following view is only refreshed while it is displayed."
  (dolist (view (cons elph-infoview--following elph-infoview--pinned))
    (when-let* (((elph-infoview--live-p view))
                ((or (not (elph-infoview--view-following view))
                     (elph-infoview--visible-p view)))
                ((eq (elph-infoview--location-buffer view) buffer))
                (section (elph-infoview--section-of view name))
                ;; A query is already due, and will see the change.
                ((not (elph-infoview--section-timer section))))
      ;; A request in flight may have been answered before the change.
      (elph-infoview--abort section)
      (setf (elph-infoview--section-timer section)
            (run-with-timer elph-infoview-refresh-delay nil
                            #'elph-infoview--fetch view section)))))

(defun elph-infoview-refresh-view-source (view name)
  "Query the section of source NAME of VIEW again, after the source's delay.
For state that depends on the view itself, such as what is selected
in it.  A pending query of the section is cancelled.  The section
stays as it is until the response arrives, dimmed if it is late."
  (when-let* (((elph-infoview--live-p view))
              (section (elph-infoview--section-of view name)))
    (elph-infoview--abort section)
    (unless (elph-infoview--section-pending section)
      (setf (elph-infoview--section-pending section) (float-time)))
    (setf (elph-infoview--section-timer section)
          (run-with-timer (elph-infoview-source-delay
                           (elph-infoview--source name))
                          nil #'elph-infoview--fetch view section))
    (elph-infoview--schedule-dim view)))

(defun elph-infoview--error-note (status payload)
  "Return a header note for a failed request with STATUS and PAYLOAD."
  (if (eq status 'timeout) "timed out"
    (concat "error"
            (when-let* ((message (cond ((stringp payload) payload)
                                       ((listp payload)
                                        (plist-get payload :message)))))
              (concat ": " (car (split-string message "\n")))))))

(defun elph-infoview--receive (view section gen status payload)
  "Record the response of SECTION's request number GEN for VIEW.
STATUS and PAYLOAD are as passed to a source's DONE.  Responses of
outdated requests are ignored.  A successful PAYLOAD that does not
end up as SECTION's `payload' is released."
  (let ((name (elph-infoview--section-source section)))
    (if (not (and (elph-infoview--live-p view)
                  (eql gen (elph-infoview--section-gen section))))
        (when (eq status 'ok)
          (elph-infoview--release name payload))
      (let ((source (elph-infoview--source name)))
        (setf (elph-infoview--section-cancel section) nil
              (elph-infoview--section-pending section) nil)
        (if (not (eq status 'ok))
            (setf (elph-infoview--section-status section) 'error
                  (elph-infoview--section-note section)
                  (elph-infoview--error-note status payload))
          (condition-case err
              (let* ((keyfn (elph-infoview-source-key source))
                     (key (and keyfn (funcall keyfn payload)))
                     (reuse (and key
                                 (eq (elph-infoview--section-status section)
                                     'ok)
                                 (equal key
                                        (elph-infoview--section-key section))))
                     (content
                      (if reuse
                          (elph-infoview--section-content section)
                        (funcall (elph-infoview-source-render source)
                                 payload))))
                (cond
                 ((and content (not reuse))
                  (elph-infoview--release-section section)
                  (setf (elph-infoview--section-payload section) payload))
                 ;; The previous payload stays: its body is still shown.
                 (t (elph-infoview--release name payload)))
                (if content
                    (setf (elph-infoview--section-status section) 'ok
                          (elph-infoview--section-content section) content
                          (elph-infoview--section-key section) key
                          (elph-infoview--section-note section) nil)
                  (setf (elph-infoview--section-status section) 'empty
                        (elph-infoview--section-note section)
                        (if-let* ((describe
                                   (elph-infoview-source-describe-empty
                                    source)))
                            (funcall describe payload)
                          "none here"))))
            (error
             (elph-infoview--release name payload)
             (setf (elph-infoview--section-status section) 'error
                   (elph-infoview--section-note section)
                   (elph-infoview--error-note 'error
                                              (error-message-string err))))))
        (elph-infoview--redraw view)))))

;;;; Drawing

(defun elph-infoview--suppressed-p (view section)
  "Return non-nil if another section of VIEW hides SECTION."
  (cl-some (lambda (name)
             (when-let* ((other (elph-infoview--section-of view name)))
               (eq (elph-infoview--section-status other) 'ok)))
           (elph-infoview-source-suppress-when
            (elph-infoview--source (elph-infoview--section-source section)))))

(defun elph-infoview--want (view section now)
  "Return how SECTION of VIEW should be drawn at time NOW.
The value is (HEADER BODY DIMMED), or nil to hide the section."
  (let* ((source (elph-infoview--source
                  (elph-infoview--section-source section)))
         (status (elph-infoview--section-status section))
         (content (elph-infoview--section-content section))
         (pending (elph-infoview--section-pending section))
         (late (and pending (>= (- now pending) elph-infoview-dim-delay)))
         (policy (elph-infoview-source-empty-policy source))
         (note (cond (late "updating…")
                     ((memq status '(empty error))
                      (elph-infoview--section-note section))))
         (header (concat
                  (propertize (elph-infoview-source-title source)
                              'face 'elph-infoview-section-header)
                  (when note
                    (propertize (concat "  (" note ")")
                                'face 'elph-infoview-note)))))
    (cond
     ((elph-infoview--suppressed-p view section) nil)
     ((null status) (and late (list header nil nil)))
     ((eq status 'ok) (list header content late))
     ((eq status 'error) (list header content t))
     ((eq policy 'hide) nil)
     ((eq policy 'placeholder)
      (and (elph-infoview--section-note section) (list header nil nil)))
     ;; `keep-dimmed'
     (t (list header content t)))))

(defun elph-infoview--same-drawing-p (a b)
  "Return non-nil if drawings A and B, as from `elph-infoview--want', agree."
  (or (and (null a) (null b))
      (and a b
           (string= (nth 0 a) (nth 0 b))
           (eq (nth 1 a) (nth 1 b))
           (eq (nth 2 a) (nth 2 b)))))

(defun elph-infoview--region (name)
  "Return (BEG . END) of the section of source NAME, or nil."
  (when-let* ((beg (text-property-any (point-min) (point-max)
                                      'elph-infoview-section name)))
    (cons beg (next-single-property-change beg 'elph-infoview-section
                                           nil (point-max)))))

(defun elph-infoview--insertion-point (view name)
  "Return where to insert the section of source NAME in VIEW's buffer."
  (or (cl-loop for later in (cdr (memq name (elph-infoview--view-sources view)))
               for region = (elph-infoview--region later)
               when region return (car region))
      (point-max)))

(defun elph-infoview--section-text (name drawing)
  "Return the text of the section of source NAME drawn as DRAWING."
  (pcase-let ((`(,header ,body ,dimmed) drawing))
    (when (and body dimmed)
      (setq body (copy-sequence body))
      (add-face-text-property 0 (length body) 'elph-infoview-outdated
                              nil body))
    (propertize (concat header "\n" (when body (concat body "\n")) "\n")
                'elph-infoview-section name)))

(defun elph-infoview--replace-region (beg end text)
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

(defun elph-infoview-replace-body-text (beg end string)
  "Replace BEG..END of a section's body in the current view with STRING.
BEG and END must lie within the body of one section.  The section's
content is changed the same way, so the change survives redraws of the
section, and the section is not considered changed.  This is for
changes that a source makes to its own rendering, such as expanding a
fold.  Return non-nil on success, nil if BEG..END is not in a body."
  (when-let* ((view elph-infoview--view)
              (name (get-text-property beg 'elph-infoview-section))
              (section (elph-infoview--section-of view name))
              (drawn (elph-infoview--section-drawn section))
              (body (nth 1 drawn))
              ((eq body (elph-infoview--section-content section)))
              (region (elph-infoview--region name))
              (body-beg (+ (car region) (length (nth 0 drawn)) 1))
              ((<= body-beg beg end (+ body-beg (length body)))))
    (let* ((content (concat (substring body 0 (- beg body-beg))
                            string
                            (substring body (- end body-beg))))
           (text (propertize string 'elph-infoview-section name)))
      (when (nth 2 drawn)
        (add-face-text-property 0 (length text) 'elph-infoview-outdated
                                nil text))
      (elph-infoview--replace-region beg end text)
      (setf (elph-infoview--section-content section) content
            (elph-infoview--section-drawn section)
            (list (nth 0 drawn) content (nth 2 drawn)))
      t)))

(defun elph-infoview--redraw (view)
  "Bring VIEW's buffer up to date, replacing only sections that changed."
  (with-current-buffer (elph-infoview--view-buffer view)
    (let ((inhibit-read-only t)
          (now (float-time))
          (changed nil))
      (dolist (section (elph-infoview--view-sections view))
        (let ((want (elph-infoview--want view section now))
              (name (elph-infoview--section-source section)))
          (unless (elph-infoview--same-drawing-p
                   want (elph-infoview--section-drawn section))
            (setq changed t)
            (let* ((region (elph-infoview--region name))
                   (beg (if region (car region)
                          (elph-infoview--insertion-point view name))))
              (elph-infoview--replace-region
               beg (if region (cdr region) beg)
               (if want (elph-infoview--section-text name want) "")))
            (setf (elph-infoview--section-drawn section) want))))
      (force-mode-line-update)
      (when changed
        (elph-infoview--resize view)))
    (when (cl-some #'elph-infoview--section-pending
                   (elph-infoview--view-sections view))
      (elph-infoview--schedule-dim view))))

(defun elph-infoview--resize (view)
  "Resize the windows showing VIEW per `elph-infoview-window-resize'."
  (when elph-infoview-window-resize
    (dolist (window (get-buffer-window-list (elph-infoview--view-buffer view)
                                            nil t))
      (unless (window-full-height-p window)
        (ignore-errors
          (fit-window-to-buffer
           window
           (floor (* elph-infoview-window-max-height
                     (frame-height (window-frame window))))
           (and (eq elph-infoview-window-resize 'grow-only)
                (window-total-height window))))))))

(defun elph-infoview--header-line ()
  "Return the header line of the current view buffer."
  (when-let* ((view elph-infoview--view))
    (concat
     (if (elph-infoview--view-following view) "Following " "Pinned at ")
     (or (elph-infoview--describe-location view)
         (if (elph-infoview--view-marker view) "(buffer killed)"
           "(nowhere yet)"))
     (when (cl-some (lambda (section)
                      (when-let* ((pending
                                   (elph-infoview--section-pending section)))
                        (>= (- (float-time) pending)
                            elph-infoview-dim-delay)))
                    (elph-infoview--view-sections view))
       (propertize "  ·  updating" 'face 'elph-infoview-note)))))

;;;; Source buffers

(defvar-local elph-infoview-location-function nil
  "Function that gives the location the info view shows for point, or nil.
It is called with no argument in a source buffer, and returns a
position.  Points with the same location are one for the following
view: moving between them neither relocates it nor sends requests.
For example, a buffer of search results may map every point of a
line to the start of the line's entry.  If nil, the location is point.")

(defun elph-infoview--location-at (&optional pos)
  "Return the location of POS (default: point) in the current buffer.
See `elph-infoview-location-function'."
  (let ((pos (or pos (point))))
    (or (and elph-infoview-location-function
             (save-excursion
               (goto-char pos)
               (funcall elph-infoview-location-function)))
        pos)))

(defun elph-infoview--post-command ()
  "Move the following view to point if its location or the buffer changed.
See `elph-infoview-location-function'."
  (setq elph-infoview--last-buffer (current-buffer))
  (let ((view elph-infoview--following))
    (when (elph-infoview--visible-p view)
      (let ((location (elph-infoview--location-at)))
        (unless (and (eq (elph-infoview--location-buffer view)
                         (current-buffer))
                     (= (elph-infoview--view-marker view) location)
                     (eql (elph-infoview--view-tick view)
                          (buffer-chars-modified-tick)))
          (elph-infoview--relocate view (current-buffer) location)))))
  (elph-infoview--check-visibility))

(defun elph-infoview--after-change (&rest _)
  "Schedule a refresh of the pinned views located in this buffer."
  (dolist (view elph-infoview--pinned)
    (when (eq (elph-infoview--location-buffer view) (current-buffer))
      (when-let* ((timer (elph-infoview--view-refresh-timer view)))
        (cancel-timer timer))
      (setf (elph-infoview--view-refresh-timer view)
            (run-with-timer
             elph-infoview-pinned-refresh-delay nil
             (lambda ()
               (setf (elph-infoview--view-refresh-timer view) nil)
               (when (elph-infoview--live-p view)
                 (elph-infoview--schedule-all view t))))))))

(defvar-keymap elph-infoview-mode-map
  :doc "Keymap for `elph-infoview-mode'.
Empty: by convention, the `C-c C-LETTER' keys belong to major modes,
so `elph-mode-map' binds the info-view commands.")

;;;###autoload
(define-minor-mode elph-infoview-mode
  "Show language-server state at point in an info view.

The following view, `*elph-info*', shows the state at point in the
most recently used buffer where this mode is on.  Pin it to keep the
state of one location in view while moving elsewhere.  The sections
shown are given by `elph-infoview-sources-alist'.

\\{elph-infoview-mode-map}"
  :lighter " Info"
  :group 'elph-infoview
  (if elph-infoview-mode
      (progn
        (unless (elph-infoview--buffer-sources)
          (setq elph-infoview-mode nil)
          (user-error "No info-view sources for %s; see `%s'"
                      major-mode 'elph-infoview-sources-alist))
        (add-hook 'post-command-hook #'elph-infoview--post-command nil t)
        (add-hook 'after-change-functions #'elph-infoview--after-change nil t)
        (setq elph-infoview--last-buffer (current-buffer))
        (when (and elph-infoview-auto-display
                   (not (elph-infoview--visible-p elph-infoview--following)))
          (elph-infoview-display)))
    (remove-hook 'post-command-hook #'elph-infoview--post-command t)
    (remove-hook 'after-change-functions #'elph-infoview--after-change t)))

(defun elph-infoview-refresh-buffer ()
  "Re-query the views located in the current buffer."
  (dolist (view (cons elph-infoview--following elph-infoview--pinned))
    (when (and (elph-infoview--live-p view)
               (eq (elph-infoview--location-buffer view) (current-buffer)))
      (elph-infoview--schedule-all view t))))

;;;; Windows

(defun elph-infoview--fresh-slot (side)
  "Return a side-window slot on SIDE after every slot in use."
  (1+ (apply #'max 0
             (cl-loop for window in (window-list nil 'nomini)
                      when (eq (window-parameter window 'window-side) side)
                      collect (or (window-parameter window 'window-slot) 0)))))

(defun elph-infoview--display-pinned (buffer)
  "Display the pinned view BUFFER in a side-window slot of its own."
  (let* ((action elph-infoview-pinned-display-buffer-action)
         (side (alist-get 'side (cdr action) 'bottom)))
    (display-buffer buffer
                    (cons (car action)
                          (cons (cons 'slot (elph-infoview--fresh-slot side))
                                (cdr action))))))

(defun elph-infoview--vacate-slot (buffer)
  "Move the side windows showing BUFFER to slots of their own.
The following view's slot is then free for a new following view."
  (dolist (window (get-buffer-window-list buffer nil t))
    (when-let* ((side (window-parameter window 'window-side)))
      (set-window-parameter window 'window-slot
                            (elph-infoview--fresh-slot side)))))

;;;; Commands

(defun elph-infoview--source-buffer ()
  "Return the source buffer that commands invoked here should act on."
  (cond (elph-infoview-mode (current-buffer))
        ((and elph-infoview--view
              (elph-infoview--location-buffer elph-infoview--view)))
        ((buffer-live-p elph-infoview--last-buffer) elph-infoview--last-buffer)
        (t (user-error "No buffer with `elph-infoview-mode'"))))

(defun elph-infoview--source-point (buffer)
  "Return the location of point in source BUFFER, seen from its window.
See `elph-infoview-location-function'."
  (with-current-buffer buffer
    (elph-infoview--location-at
     (if-let* ((window (get-buffer-window buffer)))
         (window-point window)
       (point)))))

;;;###autoload
(defun elph-infoview-display ()
  "Display the following view, showing the state at point.
In a buffer that has info-view sources, turn on `elph-infoview-mode'
first if needed."
  (interactive)
  (when (and (not elph-infoview-mode)
             (not elph-infoview--view)
             (elph-infoview--buffer-sources))
    (let ((elph-infoview-auto-display nil))
      (elph-infoview-mode 1)))
  (let* ((buffer (elph-infoview--source-buffer))
         (view (elph-infoview--following-view)))
    (display-buffer (elph-infoview--view-buffer view)
                    elph-infoview-display-buffer-action)
    (elph-infoview--relocate view buffer (elph-infoview--source-point buffer))
    (elph-infoview--schedule-all view t)
    (elph-infoview--check-visibility)))

(defvar elph-infoview--hidden-pinned nil
  "The pinned views that `elph-infoview-toggle' last hid.")

;;;###autoload
(defun elph-infoview-toggle ()
  "Hide every displayed view, or, if none is, display them again.
Hiding keeps the views' buffers.  Displaying shows the following view,
brought up to date with point, and the pinned views that were hidden."
  (interactive)
  (let ((shown (cl-remove-if-not
                #'elph-infoview--visible-p
                (cons elph-infoview--following elph-infoview--pinned))))
    (if shown
        (progn
          (setq elph-infoview--hidden-pinned
                (remq elph-infoview--following shown))
          (dolist (view shown)
            (dolist (window (get-buffer-window-list
                             (elph-infoview--view-buffer view) nil t))
              (quit-restore-window window)))
          (elph-infoview--check-visibility))
      (elph-infoview-display)
      (dolist (view (reverse elph-infoview--hidden-pinned))
        (when (and (elph-infoview--live-p view)
                   (memq view elph-infoview--pinned))
          (elph-infoview--display-pinned (elph-infoview--view-buffer view))))
      (setq elph-infoview--hidden-pinned nil))))

;;;###autoload
(defun elph-infoview-pin ()
  "Pin the following view, or, if there is none, follow point again.
Pinning freezes the following view at its location: moving point no
longer changes it, while edits to its buffer update it.  Use
\\[elph-infoview-pin-copy] instead to keep a following view too."
  (interactive)
  (let ((view elph-infoview--following))
    (if (not (elph-infoview--live-p view))
        (elph-infoview-display)
      (setf (elph-infoview--view-following view) nil)
      (setq elph-infoview--following nil)
      (push view elph-infoview--pinned)
      (elph-infoview--check-visibility)
      (elph-infoview--vacate-slot (elph-infoview--view-buffer view))
      (with-current-buffer (elph-infoview--view-buffer view)
        (rename-buffer (format "*elph-info: %s*"
                               (or (elph-infoview--describe-location view)
                                   "nowhere"))
                       t)
        (force-mode-line-update))
      (message "Pinned; %s follows point again"
               (substitute-command-keys "\\[elph-infoview-pin]")))))

;;;###autoload
(defun elph-infoview-pin-copy ()
  "Open a new pinned view; the following view keeps following.
From a source buffer, the new view is located at point; from a view,
at that view's location."
  (interactive)
  (let* ((from elph-infoview--view)
         (buffer (elph-infoview--source-buffer))
         (pos (if (and from (elph-infoview--view-marker from))
                  (marker-position (elph-infoview--view-marker from))
                (elph-infoview--source-point buffer)))
         (template (or from elph-infoview--following))
         (view (elph-infoview--create-view "*elph-info: pinned*" nil)))
    (setf (elph-infoview--view-marker view)
          (with-current-buffer buffer (copy-marker pos))
          (elph-infoview--view-tick view)
          (with-current-buffer buffer (buffer-chars-modified-tick)))
    (elph-infoview--set-sources view (with-current-buffer buffer
                                       (elph-infoview--buffer-sources)))
    (if (and (elph-infoview--live-p template)
             (eq (elph-infoview--location-buffer template) buffer)
             (eql (marker-position (elph-infoview--view-marker template)) pos)
             (equal (elph-infoview--view-sources template)
                    (elph-infoview--view-sources view))
             (not (cl-some #'elph-infoview--section-pending
                           (elph-infoview--view-sections template)))
             (cl-every (lambda (name)
                         (let ((source (elph-infoview--source name)))
                           (or (elph-infoview-source-retain source)
                               (not (elph-infoview-source-release source)))))
                       (elph-infoview--view-sources view)))
        ;; Already fresh for this location: copy instead of asking again.
        (setf (elph-infoview--view-sections view)
              (mapcar (lambda (section)
                        (let ((copy (elph-infoview--copy-section section)))
                          (setf (elph-infoview--section-timer copy) nil
                                (elph-infoview--section-cancel copy) nil
                                (elph-infoview--section-drawn copy) nil)
                          (when-let* ((payload
                                       (elph-infoview--section-payload copy))
                                      (retain (elph-infoview-source-retain
                                               (elph-infoview--source
                                                (elph-infoview--section-source
                                                 copy)))))
                            (funcall retain payload))
                          copy))
                      (elph-infoview--view-sections template)))
      (elph-infoview--schedule-all view t))
    (with-current-buffer (elph-infoview--view-buffer view)
      (rename-buffer (format "*elph-info: %s*"
                             (elph-infoview--describe-location view))
                     t))
    (elph-infoview--redraw view)
    (elph-infoview--display-pinned (elph-infoview--view-buffer view))))

(defun elph-infoview-follow ()
  "Make the current pinned view follow point again.
If there already is a following view, close this one and show that."
  (interactive)
  (let ((view (or elph-infoview--view (user-error "Not in an info view"))))
    (cond
     ((elph-infoview--view-following view)
      (message "Already following"))
     ((elph-infoview--live-p elph-infoview--following)
      (let ((following (elph-infoview--view-buffer elph-infoview--following)))
        (unless (get-buffer-window following t)
          (set-window-buffer (selected-window) following))
        (kill-buffer (elph-infoview--view-buffer view))))
     (t
      (let ((buffer (elph-infoview--source-buffer)))
        (setq elph-infoview--pinned (delq view elph-infoview--pinned)
              elph-infoview--following view)
        (setf (elph-infoview--view-following view) t)
        (rename-buffer "*elph-info*" t)
        (when-let* ((buffer (if (buffer-live-p elph-infoview--last-buffer)
                                elph-infoview--last-buffer
                              buffer)))
          (elph-infoview--relocate view buffer
                                   (elph-infoview--source-point buffer))
          (elph-infoview--schedule-all view t))
        (elph-infoview--check-visibility))))))

(defun elph-infoview-refresh ()
  "Re-query every section of the current view now."
  (interactive)
  (let ((view (or elph-infoview--view (user-error "Not in an info view"))))
    (elph-infoview--schedule-all view t)))

(defun elph-infoview-goto-location ()
  "Jump to the location of the current view."
  (interactive)
  (let* ((view (or elph-infoview--view (user-error "Not in an info view")))
         (buffer (or (elph-infoview--location-buffer view)
                     (user-error "The view's buffer was killed")))
         (pos (marker-position (elph-infoview--view-marker view))))
    (pop-to-buffer buffer)
    (goto-char pos)))

(defun elph-infoview-pin-dwim ()
  "In a following view, pin it; in a pinned view, follow point again."
  (interactive)
  (if (and elph-infoview--view
           (not (elph-infoview--view-following elph-infoview--view)))
      (elph-infoview-follow)
    (elph-infoview-pin)))

(defvar-keymap elph-infoview-view-mode-map
  :doc "Keymap for `elph-infoview-view-mode'."
  :parent special-mode-map
  "p" #'elph-infoview-pin-dwim
  "P" #'elph-infoview-pin-copy
  "u" #'elph-infoview-follow
  "g" #'elph-infoview-refresh
  "RET" #'elph-infoview-goto-location)

(define-derived-mode elph-infoview-view-mode special-mode "ELPH-Info"
  "Major mode of info-view buffers; see `elph-infoview-mode'.

\\{elph-infoview-view-mode-map}"
  :group 'elph-infoview
  (setq-local header-line-format '(:eval (elph-infoview--header-line)))
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (elph-infoview-refresh)))
  (buffer-disable-undo))

(provide 'elph-infoview)

;;; elph-infoview.el ends here
