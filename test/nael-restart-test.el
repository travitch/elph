;;; nael-restart-test.el --- Tests of restarting files with stale imports  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The recognition of Lean's diagnostic about stale imports, automatic
;; restarts of the focused buffer, the guards against restarting in a
;; loop and the resets of the other modules, against the fake
;; transport; and the notifications of Eglot's transport.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael-restart)
(require 'nael-progress)
(require 'nael-semantic)
(require 'nael-eglot)

(defconst nael-restart-test-should
  "Imports are out of date and should be rebuilt; use the \"Restart File\" \
command in your editor."
  "The message of Lean's diagnostic about imports that changed.")

(defconst nael-restart-test-must
  "Imports are out of date and must be rebuilt; use the \"Restart File\" \
command in your editor."
  "The message of Lean's header error about stale imports.")

(defun nael-restart-test-diagnostic (message &optional line)
  "Return a diagnostic with MESSAGE starting on LINE, 0 by default."
  (list :range (list :start (list :line (or line 0) :character 0)
                     :end (list :line (1+ (or line 0)) :character 0))
        :severity 3 :message message))

(defvar nael-restart-test-focused t
  "Whether the fake transport's buffer counts as focused.")

(defmacro nael-restart-test-with-buffer (&rest body)
  "Run BODY in the fake transport's buffer, with short delays."
  (declare (indent 0) (debug t))
  `(nael-rpc-test-with-source
     (let ((nael-restart-test-focused t)
           (nael-restart-focused-p-function
            (lambda (buffer)
              (and nael-restart-test-focused
                   (equal (buffer-name buffer) nael-rpc-test-buffer))))
           (nael-auto-restart 'focused)
           (nael-auto-restart-min-interval 0.3)
           (nael-restart-delay 0)
           (nael-restart-focus-delay 0.05)
           (inhibit-message t))
       (unwind-protect (progn (insert "import A\n\ndef b := 1\n") ,@body)
         (nael-restart-clear)
         (setq nael-restart--stale-buffers nil)
         (nael-restart--watch nil)))))

(defun nael-restart-test-publish (&rest messages)
  "Publish diagnostics with MESSAGES for the current buffer."
  (nael-rpc-diagnostics-published
   (current-buffer)
   (vconcat (mapcar #'nael-restart-test-diagnostic messages))))

(defun nael-restart-test-done ()
  "Report that the server has processed the whole current buffer."
  (nael-progress-update (current-buffer) nil))

(defun nael-restart-test-wait (&optional seconds)
  "Let timers run for SECONDS, 0.1 by default."
  (let ((end (+ (float-time) (or seconds 0.1))))
    (while (< (float-time) end)
      (accept-process-output nil 0.02))))

;;;; Recognition

(ert-deftest nael-restart-test-recognition ()
  (should (nael-restart-stale-diagnostic-p
           (nael-restart-test-diagnostic nael-restart-test-should)))
  (should (nael-restart-stale-diagnostic-p
           (nael-restart-test-diagnostic nael-restart-test-must)))
  ;; Only at the top of the file.
  (should-not (nael-restart-stale-diagnostic-p
               (nael-restart-test-diagnostic nael-restart-test-should 3)))
  (should-not (nael-restart-stale-diagnostic-p
               (nael-restart-test-diagnostic "unknown identifier 'x'")))
  (should-not (nael-restart-stale-diagnostic-p (list :message 42))))

;;;; Automatic restarts

(ert-deftest nael-restart-test-focused ()
  "A focused buffer is restarted as soon as its imports are stale."
  (nael-restart-test-with-buffer
    (nael-restart-test-publish "unused variable")
    (should-not nael-restart--stale)
    (nael-restart-test-publish "unused variable" nael-restart-test-should)
    (should nael-restart--stale)
    (should (string-match-p "Lean:stale" nael-restart-mode-line-string))
    (nael-restart-test-wait)
    (should (equal (car nael-rpc-test-log)
                   (list 'restart-file nael-rpc-test-buffer)))
    (should (= (nael-rpc-test-restarts) 1))
    (should-not nael-restart--stale)
    (should-not nael-restart-mode-line-string)
    (should-not nael-restart--stale-buffers)
    (should-not nael-restart--watching)))

(ert-deftest nael-restart-test-unfocused ()
  "A buffer in the background is marked, and restarted once focused."
  (nael-restart-test-with-buffer
    (setq nael-restart-test-focused nil)
    (nael-restart-test-publish nael-restart-test-should)
    (nael-restart-test-wait)
    (should (= (nael-rpc-test-restarts) 0))
    (should nael-restart--stale)
    (should (string-match-p "Lean:stale" nael-restart-mode-line-string))
    (should (memq (current-buffer) nael-restart--stale-buffers))
    (should nael-restart--watching)
    (should (memq #'nael-restart--focus-changed
                  (default-value 'window-selection-change-functions)))
    ;; More diagnostics of the stale worker change nothing.
    (nael-restart-test-publish nael-restart-test-should "unused variable")
    (nael-restart-test-wait)
    (should (= (nael-rpc-test-restarts) 0))
    ;; The user selects the buffer.
    (setq nael-restart-test-focused t)
    (nael-restart--focus-changed (selected-frame))
    (should (= (nael-rpc-test-restarts) 0))
    (nael-restart-test-wait)
    (should (= (nael-rpc-test-restarts) 1))
    (should-not nael-restart--stale)
    (should-not nael-restart--watching)
    (should-not (memq #'nael-restart--focus-changed
                      (default-value 'window-selection-change-functions)))))

(ert-deftest nael-restart-test-flip-through ()
  "A buffer focused only briefly is not restarted."
  (nael-restart-test-with-buffer
    (setq nael-restart-test-focused nil)
    (nael-restart-test-publish nael-restart-test-should)
    (setq nael-restart-test-focused t)
    (nael-restart--focus-changed)
    (nael-restart-test-wait 0.02)
    (setq nael-restart-test-focused nil)
    (nael-restart--focus-changed)
    (nael-restart-test-wait)
    (should (= (nael-rpc-test-restarts) 0))
    (should nael-restart--stale)))

(ert-deftest nael-restart-test-disabled ()
  "With `nael-auto-restart' nil, a stale buffer is only marked."
  (nael-restart-test-with-buffer
    (let ((nael-auto-restart nil))
      (nael-restart-test-publish nael-restart-test-should)
      (nael-restart--focus-changed)
      (nael-restart-test-wait)
      (should (= (nael-rpc-test-restarts) 0))
      (should (string-match-p "Lean:stale" nael-restart-mode-line-string))
      ;; By hand.
      (nael-restart-file)
      (should (= (nael-rpc-test-restarts) 1))
      (should-not nael-restart-mode-line-string))))

(ert-deftest nael-restart-test-coalescing ()
  "Changes soon after an automatic restart lead to one more restart, later."
  (nael-restart-test-with-buffer
    (nael-restart-test-publish nael-restart-test-should)
    (nael-restart-test-publish nael-restart-test-should)
    (nael-restart-test-wait)
    (should (= (nael-rpc-test-restarts) 1))
    ;; Left over from the old worker: ignored.
    (nael-restart-test-publish nael-restart-test-should)
    (should-not nael-restart--stale)
    ;; The new worker sets up its imports and processes the file.
    (nael-restart-test-publish)
    (nael-restart-test-publish "unused variable")
    (nael-restart-test-done)
    (should-not nael-restart--phase)
    ;; An import changes again, twice, within the interval.
    (nael-restart-test-publish nael-restart-test-should)
    (nael-restart-test-publish nael-restart-test-should)
    (should nael-restart--stale)
    (nael-restart-test-wait 0.05)
    (should (= (nael-rpc-test-restarts) 1))
    (nael-restart-test-wait 0.4)
    (should (= (nael-rpc-test-restarts) 2))
    (should-not nael-restart--stale)))

(ert-deftest nael-restart-test-loop-guard ()
  "If a new worker finds its imports stale, there is no automatic retry."
  (nael-restart-test-with-buffer
    (nael-restart-test-publish nael-restart-test-should)
    (nael-restart-test-wait)
    (should (= (nael-rpc-test-restarts) 1))
    ;; The new worker clears the diagnostics after setting up the
    ;; imports, then reports them stale still.
    (nael-restart-test-publish)
    (should (eq nael-restart--phase 'verifying))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages))))
        (nael-restart-test-publish nael-restart-test-must)
        (nael-restart-test-publish nael-restart-test-must)
        (nael-restart-test-wait 0.5)
        (nael-restart--focus-changed)
        (nael-restart-test-wait 0.2))
      (should (= (length messages) 1))
      (should (string-match-p "did not bring its imports up to date"
                              (car messages)))
      (should (string-match-p "C-c C-r" (car messages))))
    (should (= (nael-rpc-test-restarts) 1))
    (should nael-restart--stale)
    (should nael-restart--gave-up)
    (should (string-match-p "did not"
                            (get-text-property 0 'help-echo
                                               nael-restart-mode-line-string)))
    ;; A restart by hand starts over.
    (nael-restart-file)
    (should (= (nael-rpc-test-restarts) 2))
    (should-not nael-restart--gave-up)
    (should-not nael-restart--stale)))

(ert-deftest nael-restart-test-old-worker-timeout ()
  "Stale diagnostics long after a restart are not taken for leftovers."
  (nael-restart-test-with-buffer
    (nael-restart-file)
    (setcar nael-restart--last (- (float-time) 10))
    (nael-restart-test-publish nael-restart-test-should)
    (should nael-restart--stale)))

(ert-deftest nael-restart-test-no-server ()
  (with-temp-buffer
    (should-error (nael-restart-file) :type 'user-error)))

;;;; Resets

(ert-deftest nael-restart-test-resets ()
  "A restart resets the state that other modules keep about the buffer."
  (nael-restart-test-with-buffer
    ;; An RPC session.
    (nael-rpc-call "M" #'identity #'ignore)
    (nael-rpc-test-answer "$/lean/rpc/connect" '(:sessionId "1"))
    (should nael-rpc--sessions)
    ;; Progress.
    (nael-progress-update (current-buffer)
                          (list (list '(1 . 0) '(3 . 0) 'processing)))
    (nael-restart-test-wait 0.2)
    (should nael-progress-mode-line-string)
    ;; Semantic tokens, as if `nael-semantic-mode' were on.
    (setq-local nael-semantic-mode t)
    (setq nael-semantic--covered (copy-marker (point-max)))
    (unwind-protect
        (progn
          (nael-restart-test-publish nael-restart-test-should)
          (nael-restart-file)
          (should-not nael-rpc--sessions)
          (should-not nael-progress-mode-line-string)
          (should-not (nael-progress-frontier))
          (should (= (nael-semantic--covered-end) (point-min)))
          (should nael-semantic--timer)
          (should-not nael-restart--stale)
          (should-not nael-restart-mode-line-string))
      (nael-semantic--reset)
      (setq nael-semantic-mode nil))))

;;;; Eglot

(ert-deftest nael-restart-test-eglot ()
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
        (nael-eglot--restart-file server))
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

(ert-deftest nael-restart-test-eglot-diagnostics ()
  "Eglot's handler passes the published diagnostics on."
  (let* ((process (make-pipe-process :name "nael-restart-test" :noquery t))
         (server (make-instance 'nael-eglot-server :process process
                                :name "nael-restart-test"))
         (buffer (get-buffer-create " *nael-restart-test*"))
         (received nil)
         (nael-rpc-publish-diagnostics-functions
          (list (lambda (b diagnostics) (push (cons b diagnostics) received))))
         (diagnostics (vector (nael-restart-test-diagnostic
                               nael-restart-test-should))))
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

;;; nael-restart-test.el ends here
