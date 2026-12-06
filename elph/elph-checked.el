;;; elph-checked.el --- Track the code that Lean has accepted  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Lean's layout is significant, so in code that Lean has accepted,
;; every line is in a column that works, and ELPH's indentation leaves
;; such lines alone (see `elph-indent-keep-checked').  This file tells
;; which code that is, with `elph-checked-p', from three sources:
;;
;; - The frontier of `elph-progress': the Lean server has processed the
;;   text before it.
;;
;; - The earliest edit since the server last reported its progress.
;;   The text before it is as the server saw it; the text after it may
;;   not be.  The clients of `elph-progress' ignore reports about older
;;   versions of the document, so a report means that the server has
;;   seen every edit before it.
;;
;; - The extents of the errors among the diagnostics that the server
;;   published last, kept in markers, which move along with edits.
;;   Each publication replaces the previous one, as in LSP.
;;
;; Tracking starts with the first progress report or diagnostics that
;; a buffer gets.  ELPH's LSP glue loads this file, so without a Lean
;; server nothing counts as accepted.

;;; Code:

(require 'seq)

(require 'elph-progress)
(require 'elph-rpc)

(defvar-local elph-checked--stale nil
  "Marker at the earliest edit since the last progress report, or nil.")

(defvar-local elph-checked--errors nil
  "The extents of the errors that the server published last.
Each is (BEG . END), two markers.")

(defvar-local elph-checked--tick nil
  "The `buffer-chars-modified-tick' when the last edit was accounted for.")

(defun elph-checked--track ()
  "Start following the edits of the current buffer, unless done already."
  (unless (memq #'elph-checked--after-change after-change-functions)
    (setq elph-checked--tick (buffer-chars-modified-tick))
    (add-hook 'after-change-functions #'elph-checked--after-change nil t)))

(defun elph-checked--after-change (beg _end _length)
  "Account for an edit at BEG.
Changes of text properties alone are no edits."
  (unless (eql elph-checked--tick (buffer-chars-modified-tick))
    (setq elph-checked--tick (buffer-chars-modified-tick))
    (cond ((not (and elph-checked--stale
                     (marker-position elph-checked--stale)))
           (setq elph-checked--stale (copy-marker beg)))
          ((< beg elph-checked--stale)
           (set-marker elph-checked--stale beg)))))

(defun elph-checked--on-progress (buffer)
  "Note that the server has seen the edits of BUFFER so far.
Meant for `elph-progress-functions'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (elph-checked--track)
      (when elph-checked--stale
        (set-marker elph-checked--stale nil)
        (setq elph-checked--stale nil)))))

(add-hook 'elph-progress-functions #'elph-checked--on-progress)

(defun elph-checked--position (position)
  "Return the buffer position of POSITION, an LSP position plist.
Positions beyond the end of a line or of the buffer are moved back to
it."
  (goto-char (point-min))
  (if (/= 0 (forward-line (max 0 (plist-get position :line))))
      (point-max)
    (elph-progress-forward-utf16 (max 0 (plist-get position :character))
                                 (line-end-position))
    (point)))

(defun elph-checked--drop-errors ()
  "Forget the errors that the server published."
  (pcase-dolist (`(,beg . ,end) elph-checked--errors)
    (set-marker beg nil)
    (set-marker end nil))
  (setq elph-checked--errors nil))

(defun elph-checked--on-publish (buffer diagnostics)
  "Remember the extents of the errors among DIAGNOSTICS of BUFFER.
DIAGNOSTICS is a sequence of LSP diagnostics, as plists; Lean's
`fullRange' is preferred to the `range'.  Meant for
`elph-rpc-publish-diagnostics-functions'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (elph-checked--track)
      (elph-checked--drop-errors)
      (save-excursion
        (save-restriction
          (widen)
          (seq-doseq (diagnostic diagnostics)
            (when (eql (plist-get diagnostic :severity) 1)
              (let ((range (or (plist-get diagnostic :fullRange)
                               (plist-get diagnostic :range))))
                (push (cons (copy-marker (elph-checked--position
                                          (plist-get range :start)))
                            (copy-marker (elph-checked--position
                                          (plist-get range :end))
                                         t))
                      elph-checked--errors)))))))))

(add-hook 'elph-rpc-publish-diagnostics-functions #'elph-checked--on-publish)

(defun elph-checked-p (pos beg end)
  "Return non-nil if Lean has accepted the command from BEG to END.
That is, if the Lean server has processed all of it, has published no
error within it, and the text before POS has not changed since."
  (when-let* ((frontier (elph-progress-frontier)))
    (and (<= end frontier)
         (not (and elph-checked--stale
                   (marker-position elph-checked--stale)
                   (< elph-checked--stale pos)))
         (not (seq-some (lambda (error)
                          (and (< (car error) end)
                               (>= (cdr error) beg)))
                        elph-checked--errors)))))

(provide 'elph-checked)

;;; elph-checked.el ends here
