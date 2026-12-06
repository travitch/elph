;;; nael-checked.el --- Track the code that Lean has accepted  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Lean's layout is significant, so in code that Lean has accepted,
;; every line is in a column that works, and Nael's indentation leaves
;; such lines alone (see `nael-indent-keep-checked').  This file tells
;; which code that is, with `nael-checked-p', from three sources:
;;
;; - The frontier of `nael-progress': the Lean server has processed the
;;   text before it.
;;
;; - The earliest edit since the server last reported its progress.
;;   The text before it is as the server saw it; the text after it may
;;   not be.  The clients of `nael-progress' ignore reports about older
;;   versions of the document, so a report means that the server has
;;   seen every edit before it.
;;
;; - The extents of the errors among the diagnostics that the server
;;   published last, kept in markers, which move along with edits.
;;   Each publication replaces the previous one, as in LSP.
;;
;; Tracking starts with the first progress report or diagnostics that
;; a buffer gets.  Nael's LSP glue loads this file, so without a Lean
;; server nothing counts as accepted.

;;; Code:

(require 'seq)

(require 'nael-progress)
(require 'nael-rpc)

(defvar-local nael-checked--stale nil
  "Marker at the earliest edit since the last progress report, or nil.")

(defvar-local nael-checked--errors nil
  "The extents of the errors that the server published last.
Each is (BEG . END), two markers.")

(defvar-local nael-checked--tick nil
  "The `buffer-chars-modified-tick' when the last edit was accounted for.")

(defun nael-checked--track ()
  "Start following the edits of the current buffer, unless done already."
  (unless (memq #'nael-checked--after-change after-change-functions)
    (setq nael-checked--tick (buffer-chars-modified-tick))
    (add-hook 'after-change-functions #'nael-checked--after-change nil t)))

(defun nael-checked--after-change (beg _end _length)
  "Account for an edit at BEG.
Changes of text properties alone are no edits."
  (unless (eql nael-checked--tick (buffer-chars-modified-tick))
    (setq nael-checked--tick (buffer-chars-modified-tick))
    (cond ((not (and nael-checked--stale
                     (marker-position nael-checked--stale)))
           (setq nael-checked--stale (copy-marker beg)))
          ((< beg nael-checked--stale)
           (set-marker nael-checked--stale beg)))))

(defun nael-checked--on-progress (buffer)
  "Note that the server has seen the edits of BUFFER so far.
Meant for `nael-progress-functions'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (nael-checked--track)
      (when nael-checked--stale
        (set-marker nael-checked--stale nil)
        (setq nael-checked--stale nil)))))

(add-hook 'nael-progress-functions #'nael-checked--on-progress)

(defun nael-checked--position (position)
  "Return the buffer position of POSITION, an LSP position plist.
Positions beyond the end of a line or of the buffer are moved back to
it."
  (goto-char (point-min))
  (if (/= 0 (forward-line (max 0 (plist-get position :line))))
      (point-max)
    (nael-progress-forward-utf16 (max 0 (plist-get position :character))
                                 (line-end-position))
    (point)))

(defun nael-checked--drop-errors ()
  "Forget the errors that the server published."
  (pcase-dolist (`(,beg . ,end) nael-checked--errors)
    (set-marker beg nil)
    (set-marker end nil))
  (setq nael-checked--errors nil))

(defun nael-checked--on-publish (buffer diagnostics)
  "Remember the extents of the errors among DIAGNOSTICS of BUFFER.
DIAGNOSTICS is a sequence of LSP diagnostics, as plists; Lean's
`fullRange' is preferred to the `range'.  Meant for
`nael-rpc-publish-diagnostics-functions'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (nael-checked--track)
      (nael-checked--drop-errors)
      (save-excursion
        (save-restriction
          (widen)
          (seq-doseq (diagnostic diagnostics)
            (when (eql (plist-get diagnostic :severity) 1)
              (let ((range (or (plist-get diagnostic :fullRange)
                               (plist-get diagnostic :range))))
                (push (cons (copy-marker (nael-checked--position
                                          (plist-get range :start)))
                            (copy-marker (nael-checked--position
                                          (plist-get range :end))
                                         t))
                      nael-checked--errors)))))))))

(add-hook 'nael-rpc-publish-diagnostics-functions #'nael-checked--on-publish)

(defun nael-checked-p (pos beg end)
  "Return non-nil if Lean has accepted the command from BEG to END.
That is, if the Lean server has processed all of it, has published no
error within it, and the text before POS has not changed since."
  (when-let* ((frontier (nael-progress-frontier)))
    (and (<= end frontier)
         (not (and nael-checked--stale
                   (marker-position nael-checked--stale)
                   (< nael-checked--stale pos)))
         (not (seq-some (lambda (error)
                          (and (< (car error) end)
                               (>= (cdr error) beg)))
                        nael-checked--errors)))))

(provide 'nael-checked)

;;; nael-checked.el ends here
