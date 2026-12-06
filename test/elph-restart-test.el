;;; elph-restart-test.el --- Tests of restarting files with stale imports  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The recognition of Lean's diagnostic about stale imports, automatic
;; restarts of the focused buffer, the guards against restarting in a
;; loop and the resets of the other modules, against the fake
;; transport; and the notifications of Eglot's transport.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph-restart)
(require 'elph-progress)
(require 'elph-semantic)
(require 'elph-eglot)

(defconst elph-restart-test-should
  "Imports are out of date and should be rebuilt; use the \"Restart File\" \
command in your editor."
  "The message of Lean's diagnostic about imports that changed.")

(defconst elph-restart-test-must
  "Imports are out of date and must be rebuilt; use the \"Restart File\" \
command in your editor."
  "The message of Lean's header error about stale imports.")

(defun elph-restart-test-diagnostic (message &optional line)
  "Return a diagnostic with MESSAGE starting on LINE, 0 by default."
  (list :range (list :start (list :line (or line 0) :character 0)
                     :end (list :line (1+ (or line 0)) :character 0))
        :severity 3 :message message))

(defvar elph-restart-test-focused t
  "Whether the fake transport's buffer counts as focused.")

(defmacro elph-restart-test-with-buffer (&rest body)
  "Run BODY in the fake transport's buffer, with short delays."
  (declare (indent 0) (debug t))
  `(elph-rpc-test-with-source
     (let ((elph-restart-test-focused t)
           (elph-restart-focused-p-function
            (lambda (buffer)
              (and elph-restart-test-focused
                   (equal (buffer-name buffer) elph-rpc-test-buffer))))
           (elph-auto-restart 'focused)
           (elph-auto-restart-min-interval 0.3)
           (elph-restart-delay 0)
           (elph-restart-focus-delay 0.05)
           (inhibit-message t))
       (unwind-protect (progn (insert "import A\n\ndef b := 1\n") ,@body)
         (elph-restart-clear)
         (setq elph-restart--stale-buffers nil)
         (elph-restart--watch nil)))))

(defun elph-restart-test-publish (&rest messages)
  "Publish diagnostics with MESSAGES for the current buffer."
  (elph-rpc-diagnostics-published
   (current-buffer)
   (vconcat (mapcar #'elph-restart-test-diagnostic messages))))

(defun elph-restart-test-done ()
  "Report that the server has processed the whole current buffer."
  (elph-progress-update (current-buffer) nil))

(defun elph-restart-test-wait (&optional seconds)
  "Let timers run for SECONDS, 0.1 by default."
  (let ((end (+ (float-time) (or seconds 0.1))))
    (while (< (float-time) end)
      (accept-process-output nil 0.02))))

;;;; Recognition

(ert-deftest elph-restart-test-recognition ()
  (should (elph-restart-stale-diagnostic-p
           (elph-restart-test-diagnostic elph-restart-test-should)))
  (should (elph-restart-stale-diagnostic-p
           (elph-restart-test-diagnostic elph-restart-test-must)))
  ;; Only at the top of the file.
  (should-not (elph-restart-stale-diagnostic-p
               (elph-restart-test-diagnostic elph-restart-test-should 3)))
  (should-not (elph-restart-stale-diagnostic-p
               (elph-restart-test-diagnostic "unknown identifier 'x'")))
  (should-not (elph-restart-stale-diagnostic-p (list :message 42))))

;;;; Automatic restarts

(ert-deftest elph-restart-test-focused ()
  "A focused buffer is restarted as soon as its imports are stale."
  (elph-restart-test-with-buffer
    (elph-restart-test-publish "unused variable")
    (should-not elph-restart--stale)
    (elph-restart-test-publish "unused variable" elph-restart-test-should)
    (should elph-restart--stale)
    (should (string-match-p "Lean:stale" elph-restart-mode-line-string))
    (elph-restart-test-wait)
    (should (equal (car elph-rpc-test-log)
                   (list 'restart-file elph-rpc-test-buffer)))
    (should (= (elph-rpc-test-restarts) 1))
    (should-not elph-restart--stale)
    (should-not elph-restart-mode-line-string)
    (should-not elph-restart--stale-buffers)
    (should-not elph-restart--watching)))

(ert-deftest elph-restart-test-unfocused ()
  "A buffer in the background is marked, and restarted once focused."
  (elph-restart-test-with-buffer
    (setq elph-restart-test-focused nil)
    (elph-restart-test-publish elph-restart-test-should)
    (elph-restart-test-wait)
    (should (= (elph-rpc-test-restarts) 0))
    (should elph-restart--stale)
    (should (string-match-p "Lean:stale" elph-restart-mode-line-string))
    (should (memq (current-buffer) elph-restart--stale-buffers))
    (should elph-restart--watching)
    (should (memq #'elph-restart--focus-changed
                  (default-value 'window-selection-change-functions)))
    ;; More diagnostics of the stale worker change nothing.
    (elph-restart-test-publish elph-restart-test-should "unused variable")
    (elph-restart-test-wait)
    (should (= (elph-rpc-test-restarts) 0))
    ;; The user selects the buffer.
    (setq elph-restart-test-focused t)
    (elph-restart--focus-changed (selected-frame))
    (should (= (elph-rpc-test-restarts) 0))
    (elph-restart-test-wait)
    (should (= (elph-rpc-test-restarts) 1))
    (should-not elph-restart--stale)
    (should-not elph-restart--watching)
    (should-not (memq #'elph-restart--focus-changed
                      (default-value 'window-selection-change-functions)))))

(ert-deftest elph-restart-test-flip-through ()
  "A buffer focused only briefly is not restarted."
  (elph-restart-test-with-buffer
    (setq elph-restart-test-focused nil)
    (elph-restart-test-publish elph-restart-test-should)
    (setq elph-restart-test-focused t)
    (elph-restart--focus-changed)
    (elph-restart-test-wait 0.02)
    (setq elph-restart-test-focused nil)
    (elph-restart--focus-changed)
    (elph-restart-test-wait)
    (should (= (elph-rpc-test-restarts) 0))
    (should elph-restart--stale)))

(ert-deftest elph-restart-test-disabled ()
  "With `elph-auto-restart' nil, a stale buffer is only marked."
  (elph-restart-test-with-buffer
    (let ((elph-auto-restart nil))
      (elph-restart-test-publish elph-restart-test-should)
      (elph-restart--focus-changed)
      (elph-restart-test-wait)
      (should (= (elph-rpc-test-restarts) 0))
      (should (string-match-p "Lean:stale" elph-restart-mode-line-string))
      ;; By hand.
      (elph-restart-file)
      (should (= (elph-rpc-test-restarts) 1))
      (should-not elph-restart-mode-line-string))))

(ert-deftest elph-restart-test-coalescing ()
  "Changes soon after an automatic restart lead to one more restart, later."
  (elph-restart-test-with-buffer
    (elph-restart-test-publish elph-restart-test-should)
    (elph-restart-test-publish elph-restart-test-should)
    (elph-restart-test-wait)
    (should (= (elph-rpc-test-restarts) 1))
    ;; Left over from the old worker: ignored.
    (elph-restart-test-publish elph-restart-test-should)
    (should-not elph-restart--stale)
    ;; The new worker sets up its imports and processes the file.
    (elph-restart-test-publish)
    (elph-restart-test-publish "unused variable")
    (elph-restart-test-done)
    (should-not elph-restart--phase)
    ;; An import changes again, twice, within the interval.
    (elph-restart-test-publish elph-restart-test-should)
    (elph-restart-test-publish elph-restart-test-should)
    (should elph-restart--stale)
    (elph-restart-test-wait 0.05)
    (should (= (elph-rpc-test-restarts) 1))
    (elph-restart-test-wait 0.4)
    (should (= (elph-rpc-test-restarts) 2))
    (should-not elph-restart--stale)))

(ert-deftest elph-restart-test-loop-guard ()
  "If a new worker finds its imports stale, there is no automatic retry."
  (elph-restart-test-with-buffer
    (elph-restart-test-publish elph-restart-test-should)
    (elph-restart-test-wait)
    (should (= (elph-rpc-test-restarts) 1))
    ;; The new worker clears the diagnostics after setting up the
    ;; imports, then reports them stale still.
    (elph-restart-test-publish)
    (should (eq elph-restart--phase 'verifying))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages))))
        (elph-restart-test-publish elph-restart-test-must)
        (elph-restart-test-publish elph-restart-test-must)
        (elph-restart-test-wait 0.5)
        (elph-restart--focus-changed)
        (elph-restart-test-wait 0.2))
      (should (= (length messages) 1))
      (should (string-match-p "did not bring its imports up to date"
                              (car messages)))
      (should (string-match-p "C-c C-r" (car messages))))
    (should (= (elph-rpc-test-restarts) 1))
    (should elph-restart--stale)
    (should elph-restart--gave-up)
    (should (string-match-p "did not"
                            (get-text-property 0 'help-echo
                                               elph-restart-mode-line-string)))
    ;; A restart by hand starts over.
    (elph-restart-file)
    (should (= (elph-rpc-test-restarts) 2))
    (should-not elph-restart--gave-up)
    (should-not elph-restart--stale)))

(ert-deftest elph-restart-test-old-worker-timeout ()
  "Stale diagnostics long after a restart are not taken for leftovers."
  (elph-restart-test-with-buffer
    (elph-restart-file)
    (setcar elph-restart--last (- (float-time) 10))
    (elph-restart-test-publish elph-restart-test-should)
    (should elph-restart--stale)))

(ert-deftest elph-restart-test-no-server ()
  (with-temp-buffer
    (should-error (elph-restart-file) :type 'user-error)))

;;;; Resets

(ert-deftest elph-restart-test-resets ()
  "A restart resets the state that other modules keep about the buffer."
  (elph-restart-test-with-buffer
    ;; An RPC session.
    (elph-rpc-call "M" #'identity #'ignore)
    (elph-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
    (should elph-rpc--sessions)
    ;; Progress.
    (elph-progress-update (current-buffer)
                          (list (list '(1 . 0) '(3 . 0) 'processing)))
    (elph-restart-test-wait 0.2)
    (should elph-progress-mode-line-string)
    ;; Semantic tokens, as if `elph-semantic-mode' were on.
    (setq-local elph-semantic-mode t)
    (setq elph-semantic--covered (copy-marker (point-max)))
    (unwind-protect
        (progn
          (elph-restart-test-publish elph-restart-test-should)
          (elph-restart-file)
          (should-not elph-rpc--sessions)
          (should-not elph-progress-mode-line-string)
          (should-not (elph-progress-frontier))
          (should (= (elph-semantic--covered-end) (point-min)))
          (should elph-semantic--timer)
          (should-not elph-restart--stale)
          (should-not elph-restart-mode-line-string))
      (elph-semantic--reset)
      (setq elph-semantic-mode nil))))

;;;; Eglot

(ert-deftest elph-restart-test-eglot ()
  "Eglot's transport closes the document and opens it to rebuild once."
  (let ((sent nil)
        (server (list 'server)))
    (with-temp-buffer
      (setq buffer-file-name (expand-file-name "B.lean" temporary-file-directory))
      (insert "import A\n")
      (setq eglot--docver 7
            eglot--recent-changes (list 'change)
            eglot--TextDocumentIdentifier-cache (cons "/old" '(:uri "file:///old")))
      (cl-letf (((symbol-function 'jsonrpc-notify)
                 (lambda (_server method params)
                   (push (list method params) sent)))
                ((symbol-function 'eglot--current-server-or-lose)
                 (lambda () server))
                ((symbol-function 'eglot--languageId)
                 (lambda (&rest _) "lean")))
        (elph-eglot--restart-file server))
      (setq sent (nreverse sent))
      (should (equal (mapcar #'car sent)
                     '(:textDocument/didClose :textDocument/didOpen)))
      ;; Closed under the old identifier, opened under the new one.
      (should (equal (cadr (nth 0 sent)) '(:textDocument (:uri "file:///old"))))
      (let* ((params (cadr (nth 1 sent)))
             (item (plist-get params :textDocument)))
        (should (equal (plist-get params :dependencyBuildMode) "once"))
        (should (equal (plist-get item :version) 0))
        (should (equal (plist-get item :text) "import A\n"))
        (should (equal (plist-get item :languageId) "lean"))
        (should (string-suffix-p "/B.lean" (plist-get item :uri))))
      (should (= eglot--docver 0))
      (should-not eglot--recent-changes)
      (setq buffer-file-name nil))))

(ert-deftest elph-restart-test-eglot-diagnostics ()
  "Eglot's handler passes the published diagnostics on."
  (let* ((process (make-pipe-process :name "elph-restart-test" :noquery t))
         (server (make-instance 'elph-eglot-server :process process
                                :name "elph-restart-test"))
         (buffer (get-buffer-create " *elph-restart-test*"))
         (received nil)
         (elph-rpc-publish-diagnostics-functions
          (list (lambda (b diagnostics) (push (cons b diagnostics) received))))
         (diagnostics (vector (elph-restart-test-diagnostic
                               elph-restart-test-should))))
    (unwind-protect
        (cl-letf (((symbol-function 'eglot--flymake-handle-push) #'ignore)
                  ((symbol-function 'eglot--find-buffer-visiting)
                   (lambda (_server _path) buffer)))
          (eglot-handle-notification server 'textDocument/publishDiagnostics
                                     :uri "file:///B.lean"
                                     :diagnostics diagnostics :version 0)
          (should (equal received (list (cons buffer diagnostics)))))
      (kill-buffer buffer)
      (delete-process process))))

;;; elph-restart-test.el ends here
