;;; elph-restart.el --- Restart Lean's processing of files whose imports changed  -*- lexical-binding: t; -*-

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
;; it is recognized by its message, see `elph-stale-imports-regexp'.
;; It is "sticky": once published, the worker includes it in every set
;; of diagnostics it publishes, until the document is closed.  So a
;; buffer is stale exactly as long as the last diagnostics published
;; for it contain it.
;;
;; `elph-restart-file' restarts the document: the LSP client closes it
;; and opens it again, asking Lean to rebuild the imports once (see the
;; `restart-file' function of `elph-rpc-transport').  Each module of
;; ELPH that keeps state about the server's processing of a buffer
;; resets it through `elph-restart-file-functions'.
;;
;; With `elph-auto-restart' set to `focused', the default, ELPH restarts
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
;;   `elph-auto-restart-min-interval', the message counts again.
;; - From then on until the new worker reports that it has processed
;;   the whole file, the stale message means that the restart did not
;;   help, or that an import changed again while the worker was
;;   starting, which a restart may not settle either.  After an
;;   automatic restart, ELPH then gives up: the buffer
;;   stays marked, a message says so once, and only `elph-restart-file'
;;   restarts it.
;; - Once the new worker has processed the file without the message, a
;;   new stale message means that an import changed again: the buffer is
;;   restarted again, but at most once per
;;   `elph-auto-restart-min-interval'; further changes in the meantime
;;   are covered by the same restart.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(require 'elph-progress)
(require 'elph-rpc)

(defgroup elph-restart nil
  "Restarting Lean's processing of files whose imports changed."
  :group 'elph
  :link '(emacs-library-link :tag "Source Lisp File" "elph-restart.el")
  :prefix "elph-restart-")

(defcustom elph-auto-restart 'focused
  "Whether ELPH restarts files whose imports are out of date by itself.
The Lean server tells when a file that a buffer imports has changed;
the buffer is then marked \"Lean:stale\" in the mode line.

If `focused', ELPH restarts the buffer at once if it is displayed in
the selected window of a frame that has the input focus, and otherwise
as soon as it is: half a second after it has become focused, if it
still is then.  If nil, the buffer is only marked; restart it with
`elph-restart-file'."
  :type '(choice (const :tag "Restart the focused buffer" focused)
                 (const :tag "Only mark the buffer" nil))
  :group 'elph-restart)

(defcustom elph-auto-restart-min-interval 5
  "Least number of seconds between two automatic restarts of a buffer.
When the imports of a buffer change again soon after an automatic
restart, the next restart waits until this many seconds have passed
since the previous one, so that it covers all changes in the meantime."
  :type 'number
  :group 'elph-restart)

(defcustom elph-stale-imports-regexp
  "Imports are out of date and \\(?:should\\|must\\) be rebuilt"
  "Regexp matching the message of Lean's diagnostic about stale imports.
Only diagnostics that start on the first line are considered."
  :type 'regexp
  :group 'elph-restart)

(defface elph-restart-mode-line
  '((t :inherit warning))
  "Face of the mode-line indicator of a buffer with out-of-date imports."
  :group 'elph-restart)

(defvar elph-restart-file-functions nil
  "Functions called after a restart of a buffer's file was requested.
Each is called in the buffer, with the buffer as argument, once the
LSP client has sent `textDocument/didClose' and `textDocument/didOpen'.
The server processes the file anew in a new worker: what was learned
from the previous one, such as RPC sessions, progress and semantic
tokens, no longer holds.")

(defvar elph-restart-focused-p-function #'elph-restart-focused-p
  "Function of a buffer that returns non-nil if the buffer is focused.
See `elph-restart-focused-p'.")

(defvar elph-restart-delay 0.5
  "Seconds between Lean's report of stale imports and an automatic restart.
One change may reach the server several times, as a saved document and
as a changed file on disk, or as a quick succession of saves, and each
notification has the dependent workers report stale imports; the delay
lets these reach the old worker rather than the new one.")

(defvar elph-restart-focus-delay 0.5
  "Seconds a stale buffer must stay focused before it is restarted.
Each change of the selected window, of a window's buffer or of the
input focus starts the wait anew, so that flipping through buffers
does not restart each of them.")

;;;; State

(defvar-local elph-restart--stale nil
  "Non-nil if the server reported that the buffer's imports are stale.")

(defvar-local elph-restart--phase nil
  "Where the buffer is in a restart.
`restarting': the restart was requested; diagnostics with the stale
message are leftovers of the old worker.  `verifying': the server has
published diagnostics without it, but the new worker has not processed
the whole file yet.  nil: otherwise.")

(defvar-local elph-restart--last nil
  "(TIME . AUTOMATIC) of the last restart of the buffer, or nil.")

(defvar-local elph-restart--gave-up nil
  "Non-nil if an automatic restart did not help.
No automatic restart is attempted until the next restart by hand.")

(defvar-local elph-restart--timer nil
  "Timer of the pending automatic restart, or nil.")

(defvar-local elph-restart-mode-line-string nil
  "Mode-line indicator that the buffer's imports are out of date, or nil.
It is part of `mode-line-misc-info'; include it in your own mode line
otherwise.")

(put 'elph-restart-mode-line-string 'risky-local-variable t)

;; Next to the progress indicator, as `elph-progress' is loaded first.
(add-to-list 'mode-line-misc-info '("" elph-restart-mode-line-string))

(defvar elph-restart--stale-buffers nil
  "The buffers marked stale.")

(defvar elph-restart--watching nil
  "Non-nil while the focus is watched.")

(defvar elph-restart--focus-timer nil
  "Timer that looks for a focused stale buffer, or nil.")

;;;; Recognition

(defun elph-restart-stale-diagnostic-p (diagnostic)
  "Return non-nil if DIAGNOSTIC reports that the imports are out of date.
DIAGNOSTIC is an LSP Diagnostic as a plist.  It must start on the
first line and its message must match `elph-stale-imports-regexp'."
  (let ((message (plist-get diagnostic :message)))
    (and (stringp message)
         (eql (plist-get (plist-get (plist-get diagnostic :range) :start)
                         :line)
              0)
         (string-match-p elph-stale-imports-regexp message))))

;;;; Mark and mode line

(defun elph-restart--update-mode-line ()
  "Set `elph-restart-mode-line-string' from the buffer's state."
  (setq elph-restart-mode-line-string
        (and elph-restart--stale
             (propertize
              "Lean:stale "
              'face 'elph-restart-mode-line
              'help-echo
              (concat
               "The imports of this buffer changed; Lean has not \
processed it again.\n"
               (cond
                (elph-restart--gave-up
                 "Restarting did not bring the imports up to date.\n")
                ((eq elph-auto-restart 'focused)
                 "It is restarted when it is focused.\n"))
               (substitute-command-keys
                "\\<elph-mode-map>\\[elph-restart-file] restarts it now.")))))
  (force-mode-line-update))

(defun elph-restart--set-stale (stale)
  "Mark the current buffer as stale if STALE is non-nil, else unmark it."
  (setq stale (and stale t))
  (unless (eq stale elph-restart--stale)
    (setq elph-restart--stale stale)
    (if stale
        (progn
          (cl-pushnew (current-buffer) elph-restart--stale-buffers)
          (add-hook 'kill-buffer-hook #'elph-restart-clear nil t))
      (setq elph-restart--stale-buffers
            (delq (current-buffer) elph-restart--stale-buffers))
      (elph-restart--cancel))
    (elph-restart--watch (and elph-restart--stale-buffers t))
    (elph-restart--update-mode-line)))

(defun elph-restart-clear (&optional buffer)
  "Forget what is known about the imports of BUFFER, the current one.
LSP clients call this when they stop managing a buffer."
  (with-current-buffer (or buffer (current-buffer))
    (elph-restart--set-stale nil)
    (elph-restart--cancel)
    (setq elph-restart--phase nil
          elph-restart--gave-up nil)
    (remove-hook 'kill-buffer-hook #'elph-restart-clear t)))

;;;; Focus

(defun elph-restart-focused-p (buffer)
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

(defun elph-restart--focus-changed (&rest _)
  "Look for a focused stale buffer after `elph-restart-focus-delay'.
Meant for `window-selection-change-functions',
`window-buffer-change-functions' and `after-focus-change-function'."
  (when elph-restart--stale-buffers
    (when (timerp elph-restart--focus-timer)
      (cancel-timer elph-restart--focus-timer))
    (setq elph-restart--focus-timer
          (run-with-timer elph-restart-focus-delay nil
                          #'elph-restart--check-focus))))

(defun elph-restart--check-focus ()
  "Restart the stale buffers that are focused."
  (setq elph-restart--focus-timer nil)
  (dolist (buffer (copy-sequence elph-restart--stale-buffers))
    (if (not (buffer-live-p buffer))
        (setq elph-restart--stale-buffers
              (delq buffer elph-restart--stale-buffers))
      (with-current-buffer buffer
        (elph-restart--maybe-restart 0))))
  (elph-restart--watch (and elph-restart--stale-buffers t)))

(defun elph-restart--watch (on)
  "Watch the focus if ON is non-nil, else stop watching it."
  (cond
   ((and on (not elph-restart--watching))
    (setq elph-restart--watching t)
    (add-hook 'window-selection-change-functions #'elph-restart--focus-changed)
    (add-hook 'window-buffer-change-functions #'elph-restart--focus-changed)
    (add-function :after after-focus-change-function
                  #'elph-restart--focus-changed))
   ((and (not on) elph-restart--watching)
    (setq elph-restart--watching nil)
    (remove-hook 'window-selection-change-functions
                 #'elph-restart--focus-changed)
    (remove-hook 'window-buffer-change-functions #'elph-restart--focus-changed)
    (remove-function after-focus-change-function
                     #'elph-restart--focus-changed)
    (when (timerp elph-restart--focus-timer)
      (cancel-timer elph-restart--focus-timer))
    (setq elph-restart--focus-timer nil))))

;;;; Automatic restarts

(defun elph-restart--auto-p ()
  "Return non-nil if the current buffer is to be restarted by itself."
  (and (eq elph-auto-restart 'focused)
       elph-restart--stale
       (not elph-restart--gave-up)
       (null elph-restart--phase)))

(defun elph-restart--cancel ()
  "Cancel the pending automatic restart of the current buffer."
  (when (timerp elph-restart--timer)
    (cancel-timer elph-restart--timer))
  (setq elph-restart--timer nil))

(defun elph-restart--maybe-restart (delay)
  "Restart the current buffer after DELAY seconds if it is due and focused.
Not before `elph-auto-restart-min-interval' has passed since the last
automatic restart.  A restart already pending is kept."
  (when (and (elph-restart--auto-p)
             (not elph-restart--timer)
             (funcall elph-restart-focused-p-function (current-buffer)))
    (when (cdr elph-restart--last)
      (setq delay (max delay (- (+ (car elph-restart--last)
                                   elph-auto-restart-min-interval)
                                (float-time)))))
    (setq elph-restart--timer
          (run-with-timer delay nil #'elph-restart--fire (current-buffer)))))

(defun elph-restart--fire (buffer)
  "Restart BUFFER if that is still due and it is still focused."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq elph-restart--timer nil)
      (when (and (elph-restart--auto-p)
                 (funcall elph-restart-focused-p-function buffer))
        (when (elph-restart--restart t)
          (message "Restarted Lean's processing of %s, whose imports changed"
                   (buffer-name)))))))

(defun elph-restart--give-up ()
  "Stop restarting the current buffer by itself, and say so."
  (unless elph-restart--gave-up
    (setq elph-restart--gave-up t)
    (elph-restart--cancel)
    (elph-restart--update-mode-line)
    (message "%s"
             (substitute-command-keys
              (format "Restarting %s did not bring its imports up to date; \
restart it with \\<elph-mode-map>\\[elph-restart-file] once they build"
                      (buffer-name))))))

;;;; Diagnostics and progress

(defun elph-restart--on-publish (buffer diagnostics)
  "Follow the staleness of BUFFER's imports in DIAGNOSTICS.
Meant for `elph-rpc-publish-diagnostics-functions'."
  (with-current-buffer buffer
    (let ((stale (seq-some #'elph-restart-stale-diagnostic-p diagnostics)))
      (when (eq elph-restart--phase 'restarting)
        (if (and stale
                 (< (- (float-time) (car elph-restart--last))
                    elph-auto-restart-min-interval))
            ;; From the old worker, sent before it was stopped.
            (setq stale 'old)
          (setq elph-restart--phase 'verifying)))
      (cond
       ((eq stale 'old))
       ((not stale)
        (elph-restart--set-stale nil))
       ((eq elph-restart--phase 'verifying)
        ;; The new worker has not processed the file yet, and finds
        ;; its imports out of date already.
        (setq elph-restart--phase nil)
        (elph-restart--set-stale t)
        (if (cdr elph-restart--last)
            (elph-restart--give-up)
          (elph-restart--maybe-restart elph-restart-delay)))
       (t
        (elph-restart--set-stale t)
        (elph-restart--maybe-restart elph-restart-delay))))))

(add-hook 'elph-rpc-publish-diagnostics-functions #'elph-restart--on-publish)

(defun elph-restart--on-progress (buffer)
  "End the verification of a restart once BUFFER is processed.
Meant for `elph-progress-functions'."
  (with-current-buffer buffer
    (when (and (eq elph-restart--phase 'verifying)
               (not elph-restart--stale)
               (eql (elph-progress-frontier)
                    (save-restriction (widen) (point-max))))
      (setq elph-restart--phase nil))))

(add-hook 'elph-progress-functions #'elph-restart--on-progress)

;;;; Restarting

(defun elph-restart--restart (automatic)
  "Restart the current buffer's file; AUTOMATIC if not asked for by hand.
Return non-nil if a language server was asked to."
  (when (elph-rpc-restart-file)
    (elph-restart--cancel)
    (setq elph-restart--phase 'restarting
          elph-restart--last (cons (float-time) automatic)
          elph-restart--gave-up nil)
    (elph-restart--set-stale nil)
    (add-hook 'kill-buffer-hook #'elph-restart-clear nil t)
    (with-demoted-errors "Error in `elph-restart-file-functions': %S"
      (run-hook-with-args 'elph-restart-file-functions (current-buffer)))
    t))

;;;###autoload
(defun elph-restart-file ()
  "Have the Lean server process the current buffer's file anew.
The language server rebuilds the file's imports that are out of date,
once, and elaborates the current text of the buffer from scratch.
This is the \"Restart File\" command of Lean's VS Code extension.  ELPH
does it by itself when the imports change, see `elph-auto-restart'."
  (interactive)
  (if (elph-restart--restart nil)
      (message "Restarting Lean's processing of %s" (buffer-name))
    (user-error "No Lean language server manages this buffer")))

(provide 'elph-restart)

;;; elph-restart.el ends here
