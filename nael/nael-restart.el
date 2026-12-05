;;; nael-restart.el --- Restart Lean's processing of files whose imports changed  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; When a file that an open document imports changes on disk (it is
;; saved from Emacs, or written by another program), the Lean server
;; does not process the document again by itself: the worker of the
;; document keeps the imports it loaded, and publishes a diagnostic at
;; the top of the file, "Imports are out of date and should be rebuilt;
;; use the \"Restart File\" command in your editor."  (Lean's
;; Server/Watchdog.lean, `handleDidSave' and `handleDidChangeWatched
;; Files', and Server/FileWorker.lean, `handleStaleDependency'.)  A
;; worker that starts with out-of-date imports which it may not build
;; reports "Imports are out of date and must be rebuilt" instead.
;;
;; The diagnostic is the only sign of the change; it has no code, so
;; it is recognized by its message, see `nael-stale-imports-regexp'.
;; It is "sticky": once published, the worker includes it in every set
;; of diagnostics it publishes, until the document is closed.  So a
;; buffer is stale exactly as long as the last diagnostics published
;; for it contain it.
;;
;; `nael-restart-file' restarts the document: the LSP client closes it
;; and opens it again, asking Lean to rebuild the imports once (see the
;; `restart-file' function of `nael-rpc-transport').  Each module of
;; Nael that keeps state about the server's processing of a buffer
;; resets it through `nael-restart-file-functions'.
;;
;; With `nael-auto-restart' set to `focused', the default, Nael restarts
;; a stale buffer by itself, but only the buffer the user is looking
;; at: a buffer in the background is only marked, in the mode line,
;; and restarted once it is focused, so that saving a file does not
;; have Lean rebuild and re-elaborate every open file that depends on
;; it at once.  The focus is watched only while some buffer is stale.
;;
;; Guards against restarting in a loop:
;;
;; - After a restart, diagnostics with the stale message are ignored
;;   until the server has published diagnostics without it: those are
;;   left over from the old worker.  (The server clears the diagnostics
;;   of a document when it closes it, after it has stopped forwarding
;;   those of its worker, and a new worker publishes diagnostics without
;;   the message when its imports are set up.)  Such leftovers are only
;;   expected right after the restart: after
;;   `nael-auto-restart-min-interval', the message counts again.
;; - From then on until the new worker reports that it has processed
;;   the whole file, the stale message means that the restart did not
;;   help, or that an import changed again while the worker was
;;   starting, which a restart may not settle either.  After an
;;   automatic restart, Nael then gives up: the buffer
;;   stays marked, a message says so once, and only `nael-restart-file'
;;   restarts it.
;; - Once the new worker has processed the file without the message, a
;;   new stale message means that an import changed again: the buffer is
;;   restarted again, but at most once per
;;   `nael-auto-restart-min-interval'; further changes in the meantime
;;   are covered by the same restart.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(require 'nael-progress)
(require 'nael-rpc)

(defgroup nael-restart nil
  "Restarting Lean's processing of files whose imports changed."
  :group 'nael
  :link '(emacs-library-link :tag "Source Lisp File" "nael-restart.el")
  :prefix "nael-restart-")

(defcustom nael-auto-restart 'focused
  "Whether Nael restarts files whose imports are out of date by itself.
The Lean server tells when a file that a buffer imports has changed;
the buffer is then marked \"Lean:stale\" in the mode line.

If `focused', Nael restarts the buffer at once if it is displayed in
the selected window of a frame that has the input focus, and otherwise
as soon as it is: half a second after it has become focused, if it
still is then.  If nil, the buffer is only marked; restart it with
`nael-restart-file'."
  :type '(choice (const :tag "Restart the focused buffer" focused)
                 (const :tag "Only mark the buffer" nil))
  :group 'nael-restart)

(defcustom nael-auto-restart-min-interval 5
  "Least number of seconds between two automatic restarts of a buffer.
When the imports of a buffer change again soon after an automatic
restart, the next restart waits until this many seconds have passed
since the previous one, so that it covers all changes in the meantime."
  :type 'number
  :group 'nael-restart)

(defcustom nael-stale-imports-regexp
  "Imports are out of date and \\(?:should\\|must\\) be rebuilt"
  "Regexp matching the message of Lean's diagnostic about stale imports.
Only diagnostics that start on the first line are considered."
  :type 'regexp
  :group 'nael-restart)

(defface nael-restart-mode-line
  '((t :inherit warning))
  "Face of the mode-line indicator of a buffer with out-of-date imports."
  :group 'nael-restart)

(defvar nael-restart-file-functions nil
  "Functions called after a restart of a buffer's file was requested.
Each is called in the buffer, with the buffer as argument, once the
LSP client has sent `textDocument/didClose' and `textDocument/didOpen'.
The server processes the file anew in a new worker: what was learned
from the previous one, such as RPC sessions, progress and semantic
tokens, no longer holds.")

(defvar nael-restart-focused-p-function #'nael-restart-focused-p
  "Function of a buffer that returns non-nil if the buffer is focused.
See `nael-restart-focused-p'.")

(defvar nael-restart-delay 0.5
  "Seconds between Lean's report of stale imports and an automatic restart.
One change may reach the server several times, as a saved document and
as a changed file on disk, or as a quick succession of saves, and each
notification has the dependent workers report stale imports; the delay
lets these reach the old worker rather than the new one.")

(defvar nael-restart-focus-delay 0.5
  "Seconds a stale buffer must stay focused before it is restarted.
Each change of the selected window, of a window's buffer or of the
input focus starts the wait anew, so that flipping through buffers
does not restart each of them.")

;;;; State

(defvar-local nael-restart--stale nil
  "Non-nil if the server reported that the buffer's imports are stale.")

(defvar-local nael-restart--phase nil
  "Where the buffer is in a restart.
`restarting': the restart was requested; diagnostics with the stale
message are leftovers of the old worker.  `verifying': the server has
published diagnostics without it, but the new worker has not processed
the whole file yet.  nil: otherwise.")

(defvar-local nael-restart--last nil
  "(TIME . AUTOMATIC) of the last restart of the buffer, or nil.")

(defvar-local nael-restart--gave-up nil
  "Non-nil if an automatic restart did not help.
No automatic restart is attempted until the next restart by hand.")

(defvar-local nael-restart--timer nil
  "Timer of the pending automatic restart, or nil.")

(defvar-local nael-restart-mode-line-string nil
  "Mode-line indicator that the buffer's imports are out of date, or nil.
It is part of `mode-line-misc-info'; include it in your own mode line
otherwise.")

(put 'nael-restart-mode-line-string 'risky-local-variable t)

;; Next to the progress indicator, as `nael-progress' is loaded first.
(add-to-list 'mode-line-misc-info '("" nael-restart-mode-line-string))

(defvar nael-restart--stale-buffers nil
  "The buffers marked stale.")

(defvar nael-restart--watching nil
  "Non-nil while the focus is watched.")

(defvar nael-restart--focus-timer nil
  "Timer that looks for a focused stale buffer, or nil.")

;;;; Recognition

(defun nael-restart-stale-diagnostic-p (diagnostic)
  "Return non-nil if DIAGNOSTIC reports that the imports are out of date.
DIAGNOSTIC is an LSP Diagnostic as a plist.  It must start on the
first line and its message must match `nael-stale-imports-regexp'."
  (let ((message (plist-get diagnostic :message)))
    (and (stringp message)
         (eql (plist-get (plist-get (plist-get diagnostic :range) :start)
                         :line)
              0)
         (string-match-p nael-stale-imports-regexp message))))

;;;; Mark and mode line

(defun nael-restart--update-mode-line ()
  "Set `nael-restart-mode-line-string' from the buffer's state."
  (setq nael-restart-mode-line-string
        (and nael-restart--stale
             (propertize
              "Lean:stale "
              'face 'nael-restart-mode-line
              'help-echo
              (concat
               "The imports of this buffer changed; Lean has not \
processed it again.\n"
               (cond
                (nael-restart--gave-up
                 "Restarting did not bring the imports up to date.\n")
                ((eq nael-auto-restart 'focused)
                 "It is restarted when it is focused.\n"))
               (substitute-command-keys
                "\\<nael-mode-map>\\[nael-restart-file] restarts it now.")))))
  (force-mode-line-update))

(defun nael-restart--set-stale (stale)
  "Mark the current buffer as stale if STALE is non-nil, else unmark it."
  (setq stale (and stale t))
  (unless (eq stale nael-restart--stale)
    (setq nael-restart--stale stale)
    (if stale
        (progn
          (cl-pushnew (current-buffer) nael-restart--stale-buffers)
          (add-hook 'kill-buffer-hook #'nael-restart-clear nil t))
      (setq nael-restart--stale-buffers
            (delq (current-buffer) nael-restart--stale-buffers))
      (nael-restart--cancel))
    (nael-restart--watch (and nael-restart--stale-buffers t))
    (nael-restart--update-mode-line)))

(defun nael-restart-clear (&optional buffer)
  "Forget what is known about the imports of BUFFER, the current one.
LSP clients call this when they stop managing a buffer."
  (with-current-buffer (or buffer (current-buffer))
    (nael-restart--set-stale nil)
    (nael-restart--cancel)
    (setq nael-restart--phase nil
          nael-restart--gave-up nil)
    (remove-hook 'kill-buffer-hook #'nael-restart-clear t)))

;;;; Focus

(defun nael-restart-focused-p (buffer)
  "Return non-nil if BUFFER is displayed in the selected window of a focused frame.
While the minibuffer is selected, the window selected before is meant.
A frame whose focus state is unknown, such as on a terminal, counts as
focused."
  (let* ((frame (selected-frame))
         (window (frame-selected-window frame)))
    (when (window-minibuffer-p window)
      (setq window (minibuffer-selected-window)))
    (and (window-live-p window)
         (eq (window-buffer window) buffer)
         (frame-focus-state frame)
         t)))

(defun nael-restart--focus-changed (&rest _)
  "Look for a focused stale buffer after `nael-restart-focus-delay'.
Meant for `window-selection-change-functions',
`window-buffer-change-functions' and `after-focus-change-function'."
  (when nael-restart--stale-buffers
    (when (timerp nael-restart--focus-timer)
      (cancel-timer nael-restart--focus-timer))
    (setq nael-restart--focus-timer
          (run-with-timer nael-restart-focus-delay nil
                          #'nael-restart--check-focus))))

(defun nael-restart--check-focus ()
  "Restart the stale buffers that are focused."
  (setq nael-restart--focus-timer nil)
  (dolist (buffer (copy-sequence nael-restart--stale-buffers))
    (if (not (buffer-live-p buffer))
        (setq nael-restart--stale-buffers
              (delq buffer nael-restart--stale-buffers))
      (with-current-buffer buffer
        (nael-restart--maybe-restart 0))))
  (nael-restart--watch (and nael-restart--stale-buffers t)))

(defun nael-restart--watch (on)
  "Watch the focus if ON is non-nil, else stop watching it."
  (cond
   ((and on (not nael-restart--watching))
    (setq nael-restart--watching t)
    (add-hook 'window-selection-change-functions #'nael-restart--focus-changed)
    (add-hook 'window-buffer-change-functions #'nael-restart--focus-changed)
    (add-function :after after-focus-change-function
                  #'nael-restart--focus-changed))
   ((and (not on) nael-restart--watching)
    (setq nael-restart--watching nil)
    (remove-hook 'window-selection-change-functions
                 #'nael-restart--focus-changed)
    (remove-hook 'window-buffer-change-functions #'nael-restart--focus-changed)
    (remove-function after-focus-change-function
                     #'nael-restart--focus-changed)
    (when (timerp nael-restart--focus-timer)
      (cancel-timer nael-restart--focus-timer))
    (setq nael-restart--focus-timer nil))))

;;;; Automatic restarts

(defun nael-restart--auto-p ()
  "Return non-nil if the current buffer is to be restarted by itself."
  (and (eq nael-auto-restart 'focused)
       nael-restart--stale
       (not nael-restart--gave-up)
       (null nael-restart--phase)))

(defun nael-restart--cancel ()
  "Cancel the pending automatic restart of the current buffer."
  (when (timerp nael-restart--timer)
    (cancel-timer nael-restart--timer))
  (setq nael-restart--timer nil))

(defun nael-restart--maybe-restart (delay)
  "Restart the current buffer after DELAY seconds if it is due and focused.
Not before `nael-auto-restart-min-interval' has passed since the last
automatic restart.  A restart already pending is kept."
  (when (and (nael-restart--auto-p)
             (not nael-restart--timer)
             (funcall nael-restart-focused-p-function (current-buffer)))
    (when (cdr nael-restart--last)
      (setq delay (max delay (- (+ (car nael-restart--last)
                                   nael-auto-restart-min-interval)
                                (float-time)))))
    (setq nael-restart--timer
          (run-with-timer delay nil #'nael-restart--fire (current-buffer)))))

(defun nael-restart--fire (buffer)
  "Restart BUFFER if that is still due and it is still focused."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq nael-restart--timer nil)
      (when (and (nael-restart--auto-p)
                 (funcall nael-restart-focused-p-function buffer))
        (when (nael-restart--restart t)
          (message "Restarted Lean's processing of %s, whose imports changed"
                   (buffer-name)))))))

(defun nael-restart--give-up ()
  "Stop restarting the current buffer by itself, and say so."
  (unless nael-restart--gave-up
    (setq nael-restart--gave-up t)
    (nael-restart--cancel)
    (nael-restart--update-mode-line)
    (message "%s"
             (substitute-command-keys
              (format "Restarting %s did not bring its imports up to date; \
restart it with \\<nael-mode-map>\\[nael-restart-file] once they build"
                      (buffer-name))))))

;;;; Diagnostics and progress

(defun nael-restart--on-publish (buffer diagnostics)
  "Follow the staleness of BUFFER's imports in DIAGNOSTICS.
Meant for `nael-rpc-publish-diagnostics-functions'."
  (with-current-buffer buffer
    (let ((stale (seq-some #'nael-restart-stale-diagnostic-p diagnostics)))
      (when (eq nael-restart--phase 'restarting)
        (if (and stale
                 (< (- (float-time) (car nael-restart--last))
                    nael-auto-restart-min-interval))
            ;; From the old worker, sent before it was stopped.
            (setq stale 'old)
          (setq nael-restart--phase 'verifying)))
      (cond
       ((eq stale 'old))
       ((not stale)
        (nael-restart--set-stale nil))
       ((eq nael-restart--phase 'verifying)
        ;; The new worker has not processed the file yet, and finds
        ;; its imports out of date already.
        (setq nael-restart--phase nil)
        (nael-restart--set-stale t)
        (if (cdr nael-restart--last)
            (nael-restart--give-up)
          (nael-restart--maybe-restart nael-restart-delay)))
       (t
        (nael-restart--set-stale t)
        (nael-restart--maybe-restart nael-restart-delay))))))

(add-hook 'nael-rpc-publish-diagnostics-functions #'nael-restart--on-publish)

(defun nael-restart--on-progress (buffer)
  "End the verification of a restart once BUFFER is processed.
Meant for `nael-progress-functions'."
  (with-current-buffer buffer
    (when (and (eq nael-restart--phase 'verifying)
               (not nael-restart--stale)
               (eql (nael-progress-frontier)
                    (save-restriction (widen) (point-max))))
      (setq nael-restart--phase nil))))

(add-hook 'nael-progress-functions #'nael-restart--on-progress)

;;;; Restarting

(defun nael-restart--restart (automatic)
  "Restart the current buffer's file; AUTOMATIC if not asked for by hand.
Return non-nil if a language server was asked to."
  (when (nael-rpc-restart-file)
    (nael-restart--cancel)
    (setq nael-restart--phase 'restarting
          nael-restart--last (cons (float-time) automatic)
          nael-restart--gave-up nil)
    (nael-restart--set-stale nil)
    (add-hook 'kill-buffer-hook #'nael-restart-clear nil t)
    (with-demoted-errors "Error in `nael-restart-file-functions': %S"
      (run-hook-with-args 'nael-restart-file-functions (current-buffer)))
    t))

;;;###autoload
(defun nael-restart-file ()
  "Have the Lean server process the current buffer's file anew.
The language server rebuilds the file's imports that are out of date,
once, and elaborates the current text of the buffer from scratch.
This is the \"Restart File\" command of Lean's VS Code extension.  Nael
does it by itself when the imports change, see `nael-auto-restart'."
  (interactive)
  (if (nael-restart--restart nil)
      (message "Restarting Lean's processing of %s" (buffer-name))
    (user-error "No Lean language server manages this buffer")))

(provide 'nael-restart)

;;; nael-restart.el ends here
