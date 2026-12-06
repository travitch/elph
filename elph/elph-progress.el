;;; elph-progress.el --- Show how far Lean has elaborated a buffer  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; The Lean language server reports which parts of a file it is still
;; elaborating with the `$/lean/fileProgress' notification.  This file
;; shows that state in three ways, each of which can be turned off:
;;
;; - the mode line shows how much of the buffer has been processed,
;;   e.g. "Lean:42%", or "Lean:fatal error" (`elph-progress-show-mode-line');
;; - the lines still being processed are shaded
;;   (`elph-progress-show-shading');
;; - on graphical frames, a bar in the left fringe marks the lines still
;;   being processed (`elph-progress-show-fringe').
;;
;; Everything disappears once the server reports that it has processed
;; the whole buffer.
;;
;; This file knows nothing about any LSP client.  A client calls
;; `elph-progress-update' with the ranges of a notification, converted
;; with `elph-progress-ranges-from-lsp', and `elph-progress-clear' when
;; it stops managing a buffer.  The Eglot side lives in `elph-eglot'.
;;
;; Notifications are not rendered right away: the latest one is kept
;; and rendered after `elph-progress-delay', so a burst costs one
;; redisplay.  Rendering reuses the existing overlays, which usually
;; means moving the start of a single overlay.
;;
;; The fringe bar is the `line-prefix' of the same overlays that shade
;; the lines: a `line-prefix' is displayed at the start of every line
;; that the overlay covers, so one overlay marks any number of lines.
;; A fringe display spec on a `before-string', by contrast, marks only
;; the line where it is placed, and would need one overlay per line, or
;; bookkeeping of the visible lines on every scroll.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup elph-progress nil
  "Display of how far the Lean server has processed a buffer."
  :group 'elph
  :link '(emacs-library-link :tag "Source Lisp File" "elph-progress.el")
  :prefix "elph-progress-")

(defun elph-progress--set-option (symbol value)
  "Set SYMBOL to VALUE and redisplay the progress of all buffers."
  (set-default symbol value)
  (when (fboundp 'elph-progress--refresh-all)
    (elph-progress--refresh-all)))

(defcustom elph-progress-show-mode-line t
  "Whether the mode line shows the progress of the Lean server.
While the server is processing the buffer, the mode line shows the
share of the buffer processed so far, e.g. \"Lean:42%\", or \"Lean:fatal
error\" when processing has stopped due to a fatal error.  The share is
the part of the buffer before the first line still being processed,
by number of characters; it stays below 100% until the server reports
that it is done.  The indicator is the value of
`elph-progress-mode-line-string', which is part of `mode-line-misc-info'."
  :type 'boolean
  :set #'elph-progress--set-option
  :group 'elph-progress)

(defcustom elph-progress-show-shading t
  "Whether the lines that the Lean server is still processing are shaded.
They are shaded with the face `elph-progress-processing', or
`elph-progress-fatal-error' where processing has stopped due to a fatal
error."
  :type 'boolean
  :set #'elph-progress--set-option
  :group 'elph-progress)

(defcustom elph-progress-show-fringe t
  "Whether a bar in the left fringe marks lines still being processed.
The bar uses the face `elph-progress-fringe', or
`elph-progress-fringe-fatal-error' where processing has stopped due to a
fatal error.  The bar is shown only on graphical frames; it replaces any
`line-prefix' on those lines while they are being processed."
  :type 'boolean
  :set #'elph-progress--set-option
  :group 'elph-progress)

(defcustom elph-progress-delay 0.1
  "Seconds to wait before showing a progress report of the Lean server.
Reports arriving in the meantime replace the waiting one, so that a
burst of reports is displayed once."
  :type 'number
  :group 'elph-progress)

(defface elph-progress-processing
  '((((class color) (min-colors 88) (background light))
     :background "#fff4b0" :extend t)
    (((class color) (min-colors 88) (background dark))
     :background "#423a12" :extend t)
    (t nil))
  "Face of lines that the Lean server is still processing.
Only its background is meant to be set, so that the highlighting of
the code stays visible."
  :group 'elph-progress)

(defface elph-progress-fatal-error
  '((((class color) (min-colors 88) (background light))
     :background "#fbe6e4" :extend t)
    (((class color) (min-colors 88) (background dark))
     :background "#3b2424" :extend t)
    (t nil))
  "Face of lines where Lean stopped processing due to a fatal error.
Only its background is meant to be set, so that the highlighting of
the code stays visible."
  :group 'elph-progress)

(defface elph-progress-fringe
  '((((class color) (background light)) :foreground "#d08b00")
    (((class color) (background dark)) :foreground "#e5a83a")
    (t nil))
  "Face of the fringe bar of lines that Lean is still processing."
  :group 'elph-progress)

(defface elph-progress-fringe-fatal-error
  '((t :inherit error))
  "Face of the fringe bar of lines where Lean hit a fatal error."
  :group 'elph-progress)

(defface elph-progress-mode-line
  '((t :inherit mode-line-emphasis))
  "Face of the mode-line indicator while Lean is processing."
  :group 'elph-progress)

(defface elph-progress-mode-line-fatal-error
  '((t :inherit error))
  "Face of the mode-line indicator when Lean hit a fatal error."
  :group 'elph-progress)

(when (fboundp 'define-fringe-bitmap)
  ;; A single row repeated over the full height of the line.
  (define-fringe-bitmap 'elph-progress-bar [#b00111100] nil 8 '(top t)))

(defvar-local elph-progress-mode-line-string nil
  "Mode-line indicator of the progress of the Lean server, or nil.
It is part of `mode-line-misc-info'; include it in your own mode line
otherwise.  See `elph-progress-show-mode-line'.")

(put 'elph-progress-mode-line-string 'risky-local-variable t)

;; Not the bare symbol: a list starting with a symbol is a conditional.
(add-to-list 'mode-line-misc-info '("" elph-progress-mode-line-string))

;;;; State

(defvar-local elph-progress--pending nil
  "Ranges waiting for `elph-progress--timer', wrapped in a list, or nil.")

(defvar-local elph-progress--timer nil
  "Timer that renders `elph-progress--pending', or nil.")

(defvar-local elph-progress--overlays nil
  "Overlays of the ranges still being processed, in buffer order.")

(defvar-local elph-progress--status nil
  "Progress last rendered: nil when done, else (PERCENT . FATAL).
PERCENT is the processed share of the buffer, FATAL is non-nil if a
range has the kind `fatal-error'.")

(defvar-local elph-progress--frontier nil
  "Marker at the start of the first range of the last report, or nil.
Set as soon as a report arrives, unlike the display; at the end of the
buffer once the server reports that it is done.  See
`elph-progress-frontier'.")

(defvar elph-progress-functions nil
  "Functions called when the Lean server reports its progress.
Each is called with the buffer, from `elph-progress-update', once
`elph-progress-frontier' reflects the report.")

;;;; Conversion from LSP

;;;###autoload
(defun elph-progress-ranges-from-lsp (processing)
  "Convert PROCESSING to a list of ranges for `elph-progress-update'.
PROCESSING is the `processing' array of the parameters of a
`$/lean/fileProgress' notification, as a vector or list of JSON
objects, each a plist."
  (mapcar
   (lambda (info)
     (let* ((range (plist-get info :range))
            (start (plist-get range :start))
            (end (plist-get range :end)))
       (list (cons (plist-get start :line)
                   (plist-get start :character))
             (cons (plist-get end :line)
                   (plist-get end :character))
             ;; The kind is optional and defaults to 1, processing.
             (if (eql (plist-get info :kind) 2)
                 'fatal-error
               'processing))))
   (append processing nil)))

(defun elph-progress-forward-utf16 (units limit)
  "Move point forward over UTF-16 code UNITS, but not beyond LIMIT.
LSP counts characters in UTF-16 code units, as the Lean server always
does: characters outside the basic multilingual plane take two.  A
count that ends in the middle of such a character moves past it."
  ;; A loop over the characters is much faster than `skip-chars-forward'
  ;; with a range of characters beyond the BMP, which it compiles anew
  ;; on each call.
  (let ((pos (point)))
    (while (and (> units 0) (< pos limit))
      (setq units (- units (if (>= (char-after pos) #x10000) 2 1))
            pos (1+ pos)))
    (goto-char pos)))

(defun elph-progress--position (position)
  "Return the buffer position of POSITION, an LSP position.
POSITION is (LINE . CHARACTER), both zero-based; CHARACTER counts
UTF-16 code units, as the Lean server always does.  Positions beyond
the end of a line or of the buffer are moved back to it."
  (goto-char (point-min))
  (if (/= 0 (forward-line (max 0 (car position))))
      (point-max)
    (elph-progress-forward-utf16 (max 0 (cdr position)) (line-end-position))
    (point)))

(defun elph-progress--regions (ranges)
  "Return the regions of the buffer covered by RANGES.
RANGES are as for `elph-progress-update'.  Each region is a list (BEG
END KIND), extended to whole lines.  Overlapping or adjacent regions
of the same kind are merged.  The regions are sorted by BEG."
  (save-excursion
    (save-restriction
      (widen)
      (let ((regions nil))
        (pcase-dolist (`(,start ,end ,kind) ranges)
          (let* ((beg (progn (goto-char (elph-progress--position start))
                             (line-beginning-position)))
                 (end (progn (goto-char (max beg (elph-progress--position end)))
                             (if (and (bolp) (> (point) beg))
                                 (point)
                               (min (point-max) (line-beginning-position 2))))))
            (push (list beg end kind) regions)))
        (setq regions (sort regions (lambda (a b) (< (car a) (car b)))))
        ;; Merge regions of the same kind.
        (let ((merged nil))
          (dolist (region regions)
            (if-let* ((same (cl-find-if
                             (lambda (m) (and (eq (nth 2 m) (nth 2 region))
                                              (<= (car region) (nth 1 m))))
                             merged)))
                (setf (nth 1 same) (max (nth 1 same) (nth 1 region)))
              (push (copy-sequence region) merged)))
          (nreverse merged))))))

;;;; Rendering

(defun elph-progress--fringe-p ()
  "Return non-nil if the fringe bar is to be shown."
  (and elph-progress-show-fringe
       (fboundp 'define-fringe-bitmap)
       (cl-some #'display-graphic-p (frame-list))))

(defconst elph-progress--fringe-strings
  (list (cons 'processing
              (propertize " " 'display
                          '(left-fringe elph-progress-bar
                                        elph-progress-fringe)))
        (cons 'fatal-error
              (propertize " " 'display
                          '(left-fringe elph-progress-bar
                                        elph-progress-fringe-fatal-error))))
  "Alist mapping kinds of ranges to the `line-prefix' of their overlays.")

(defun elph-progress--decorate (overlay)
  "Set the display properties of OVERLAY according to its kind."
  (let ((fatal (eq (overlay-get overlay 'elph-progress-kind) 'fatal-error)))
    (overlay-put overlay 'face
                 (and elph-progress-show-shading
                      (if fatal 'elph-progress-fatal-error
                        'elph-progress-processing)))
    (overlay-put overlay 'line-prefix
                 (and (elph-progress--fringe-p)
                      (alist-get (if fatal 'fatal-error 'processing)
                                 elph-progress--fringe-strings)))
    ;; Below `hl-line-mode' (-50) and the region, so that both stay
    ;; visible; fatal errors above processing.
    (overlay-put overlay 'priority (if fatal -55 -60))))

(defun elph-progress--place-overlays (regions)
  "Make `elph-progress--overlays' cover REGIONS, reusing overlays."
  (let ((overlays elph-progress--overlays)
        (result nil))
    (pcase-dolist (`(,beg ,end ,kind) regions)
      (let ((overlay (pop overlays)))
        (if overlay
            (unless (and (eq (overlay-buffer overlay) (current-buffer))
                         (= (overlay-start overlay) beg)
                         (= (overlay-end overlay) end))
              (move-overlay overlay beg end))
          ;; Rear-advance, so that text typed at the end of the buffer
          ;; is covered too.
          (setq overlay (make-overlay beg end nil nil t))
          (overlay-put overlay 'elph-progress t))
        (unless (eq (overlay-get overlay 'elph-progress-kind) kind)
          (overlay-put overlay 'elph-progress-kind kind)
          (elph-progress--decorate overlay))
        (push overlay result)))
    (mapc #'delete-overlay overlays)
    (setq elph-progress--overlays (nreverse result))))

(defun elph-progress--update-mode-line ()
  "Set `elph-progress-mode-line-string' from `elph-progress--status'."
  (setq elph-progress-mode-line-string
        (when-let* ((elph-progress-show-mode-line)
                    (status elph-progress--status))
          (if (cdr status)
              (propertize "Lean:fatal error "
                          'face 'elph-progress-mode-line-fatal-error
                          'help-echo "Lean stopped processing this buffer \
due to a fatal error")
            (propertize (format "Lean:%d%% " (car status))
                        'face 'elph-progress-mode-line
                        'help-echo (format "Lean has processed %d%% \
of this buffer" (car status))))))
  (force-mode-line-update))

(defun elph-progress--render (ranges)
  "Display RANGES, as for `elph-progress-update', in the current buffer."
  (let ((regions (and ranges (elph-progress--regions ranges))))
    (elph-progress--place-overlays
     (cl-remove-if (lambda (region) (>= (car region) (nth 1 region)))
                   regions))
    (setq elph-progress--status
          (and ranges
               ;; The regions are sorted and start at the beginning of
               ;; a line, so the first one starts at the first line
               ;; still being processed.
               (cons (if (> (buffer-size) 0)
                         (min 99 (/ (* 100 (1- (car (car regions))))
                                    (buffer-size)))
                       0)
                     (cl-some (lambda (range)
                                (eq (nth 2 range) 'fatal-error))
                              ranges))))
    (elph-progress--update-mode-line)))

(defun elph-progress--flush (buffer)
  "Render the ranges waiting in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq elph-progress--timer nil)
      (when-let* ((pending elph-progress--pending))
        (setq elph-progress--pending nil)
        (elph-progress--render (car pending))))))

(defun elph-progress--refresh-all ()
  "Redisplay the progress of all buffers after a change of options."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or elph-progress--overlays elph-progress--status)
        (mapc #'elph-progress--decorate elph-progress--overlays)
        (elph-progress--update-mode-line)))))

;;;; Entry points

;;;###autoload
(defun elph-progress-update (buffer ranges)
  "Display that the Lean server is processing RANGES of BUFFER.
RANGES is a list of elements (START END KIND), where START and END are
LSP positions (LINE . CHARACTER), zero-based with CHARACTER counting
UTF-16 code units, and KIND is `processing' or `fatal-error'.  Use
`elph-progress-ranges-from-lsp' to convert the parameter `processing'
of a `$/lean/fileProgress' notification.  An empty RANGES means that
the server has processed the whole buffer, which removes the display.

The display is updated after `elph-progress-delay' seconds, with the
RANGES of the last call by then.  `elph-progress-frontier' is updated
at once, and `elph-progress-functions' run.

RANGES must refer to the current text of BUFFER: clients ignore
reports about older versions of the document."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (elph-progress--set-frontier ranges)
      (setq elph-progress--pending (list ranges))
      (unless elph-progress--timer
        (add-hook 'kill-buffer-hook #'elph-progress-clear nil t)
        (add-hook 'change-major-mode-hook #'elph-progress-clear nil t)
        (add-hook 'before-revert-hook #'elph-progress-clear nil t)
        (setq elph-progress--timer
              (run-with-timer elph-progress-delay nil
                              #'elph-progress--flush buffer)))
      (with-demoted-errors "Error in `elph-progress-functions': %S"
        (run-hook-with-args 'elph-progress-functions buffer)))))

(defun elph-progress--set-frontier (ranges)
  "Set `elph-progress--frontier' from RANGES, as for `elph-progress-update'."
  (let ((first nil))
    (pcase-dolist (`(,start . ,_) ranges)
      (when (or (null first)
                (< (car start) (car first))
                (and (= (car start) (car first)) (< (cdr start) (cdr first))))
        (setq first start)))
    (save-excursion
      (save-restriction
        (widen)
        (let ((position (if first (elph-progress--position first) (point-max))))
          (if (markerp elph-progress--frontier)
              (set-marker elph-progress--frontier position)
            (setq elph-progress--frontier (copy-marker position))))))))

(defun elph-progress-frontier (&optional buffer)
  "Return how far the Lean server has elaborated BUFFER, or nil if unknown.
BUFFER defaults to the current buffer.  The text before the returned
position has been elaborated, as of the last report of the server; the
position is the end of the buffer once the server reports that it is
done.  Edits since that report are not accounted for."
  (with-current-buffer (or buffer (current-buffer))
    (and (markerp elph-progress--frontier)
         (marker-position elph-progress--frontier))))

;;;###autoload
(defun elph-progress-clear (&optional buffer)
  "Remove the display of the Lean server's progress from BUFFER.
BUFFER defaults to the current buffer.  LSP clients call this when
they stop managing a buffer, so that no outdated display remains."
  (interactive)
  (with-current-buffer (or buffer (current-buffer))
    (when elph-progress--timer
      (cancel-timer elph-progress--timer))
    (setq elph-progress--timer nil
          elph-progress--pending nil
          elph-progress--status nil)
    (when (markerp elph-progress--frontier)
      (set-marker elph-progress--frontier nil))
    (setq elph-progress--frontier nil)
    (mapc #'delete-overlay elph-progress--overlays)
    (setq elph-progress--overlays nil)
    ;; Also overlays orphaned by losing the variable above.
    (save-restriction
      (widen)
      (remove-overlays (point-min) (point-max) 'elph-progress t))
    (when elph-progress-mode-line-string
      (setq elph-progress-mode-line-string nil)
      (force-mode-line-update))
    (remove-hook 'kill-buffer-hook #'elph-progress-clear t)
    (remove-hook 'change-major-mode-hook #'elph-progress-clear t)
    (remove-hook 'before-revert-hook #'elph-progress-clear t)))

;; A restarted file is processed anew by a new worker, which reports
;; its own progress.
(add-hook 'elph-restart-file-functions #'elph-progress-clear)

(provide 'elph-progress)

;;; elph-progress.el ends here
