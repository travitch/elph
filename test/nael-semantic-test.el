;;; nael-semantic-test.el --- Tests of the handoff to Lean's semantic tokens  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Decoding of semantic tokens, coverage, the reduced tree-sitter
;; settings and the fontification of `nael-semantic', against the fake
;; transport of `nael-test-helper'.  The tests that fontify need the
;; Lean grammar and are skipped without it.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'nael)
(require 'nael-semantic)
(require 'nael-eglot)

(defconst nael-semantic-test-legend
  (list :tokenTypes
        ["keyword" "variable" "property" "function" "namespace" "type"
         "class" "enum" "interface" "struct" "typeParameter" "parameter"
         "enumMember" "event" "method" "macro" "modifier" "comment"
         "string" "number" "regexp" "operator" "decorator" "leanSorryLike"]
        :tokenModifiers
        ["declaration" "definition" "readonly" "static" "deprecated"
         "abstract" "async" "modification" "documentation"
         "defaultLibrary"])
  "The legend of the Lean server.")

(defconst nael-semantic-test-types
  '((keyword . 0) (variable . 1) (property . 2) (function . 3)
    (string . 18) (sorry . 23) (unknown . 99))
  "Indices of token types in `nael-semantic-test-legend'.")

(defun nael-semantic-test-data (tokens)
  "Return the relative encoding of TOKENS.
Each is (LINE COLUMN LENGTH TYPE [MODIFIERS]), zero-based, with TYPE a
key of `nael-semantic-test-types'; they are sorted."
  (let ((line 0) (column 0) (data nil))
    (pcase-dolist (`(,l ,c ,len ,type ,mods) tokens)
      (push (- l line) data)
      (push (if (= l line) (- c column) c) data)
      (push len data)
      (push (alist-get type nael-semantic-test-types) data)
      (push (or mods 0) data)
      (setq line l column c))
    (vconcat (nreverse data))))

(defun nael-semantic-test-tokens ()
  "Return the tokens in the buffer as (TEXT TYPE . MODIFIERS)."
  (let ((pos (point-min)) (result nil))
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'nael-semantic nil
                                               (point-max))))
        (when-let* ((token (get-text-property pos 'nael-semantic)))
          (push (cons (buffer-substring-no-properties pos next) token)
                result))
        (setq pos next)))
    (nreverse result)))

(defun nael-semantic-test-setup-legend ()
  "Make the current buffer use `nael-semantic-test-legend'."
  (setq nael-semantic--legend
        (nael-semantic--decode-legend nael-semantic-test-legend)
        nael-semantic--tokens (make-hash-table :test #'equal)))

(defun nael-semantic-test-face-at (string &optional n)
  "Return the face at the Nth (default first) occurrence of STRING."
  (save-excursion
    (goto-char (point-min))
    (search-forward string nil nil (or n 1))
    (get-text-property (match-beginning 0) 'face)))

(defun nael-semantic-test-has-face-p (face string &optional n)
  "Return non-nil if the Nth occurrence of STRING has FACE among its faces."
  (let ((faces (nael-semantic-test-face-at string n)))
    (if (and (consp faces) (not (keywordp (car faces))))
        (memq face faces)
      (eq faces face))))

;;;; Decoding

(ert-deftest nael-semantic-test-utf16 ()
  "Columns count UTF-16 code units: non-BMP characters take two."
  (with-temp-buffer
    (insert "a𝔸b𝔹c\n")
    (goto-char (point-min))
    (nael-progress-forward-utf16 3 (line-end-position))
    (should (= (point) 3))                ; after "a𝔸"
    (goto-char (point-min))
    (nael-progress-forward-utf16 2 (line-end-position))
    ;; In the middle of 𝔸: past it.
    (should (= (point) 3))
    (goto-char (point-min))
    (nael-progress-forward-utf16 100 (line-end-position))
    (should (= (point) (line-end-position)))
    (should (= (nael-progress--position '(0 . 6)) 5))))

(ert-deftest nael-semantic-test-decode ()
  "Relative encoding, UTF-16 columns, legend and unknown types."
  (with-temp-buffer
    (insert "def 𝔸x := fun y => y\n"
            "  theorem 𝔹 z\n")
    (nael-semantic-test-setup-legend)
    (nael-semantic--apply
     (nael-semantic-test-data
      '((0 0 3 keyword)
        ;; "𝔸x" is three code units long.
        (0 4 3 variable 16)             ; deprecated
        (0 11 3 keyword)
        (0 15 1 variable)
        (0 20 1 unknown)
        (1 2 7 sorry)
        (1 13 1 function)))
     (point-max))
    (should (equal (nael-semantic-test-tokens)
                   '(("def" "keyword")
                     ("𝔸x" "variable" "deprecated")
                     ("fun" "keyword")
                     ("y" "variable")
                     ("theorem" "leanSorryLike")
                     ("z" "function"))))
    (should (= (nael-semantic--covered-end) (point-max)))
    ;; Equal tokens are shared.
    (should (eq (get-text-property 1 'nael-semantic)
                (get-text-property (save-excursion
                                     (goto-char 1) (search-forward "fun")
                                     (match-beginning 0))
                                   'nael-semantic)))))

(ert-deftest nael-semantic-test-faces ()
  "Token types and modifiers map to faces; unknown types to none."
  (let ((nael-semantic-modifier-faces '(("deprecated" . (:strike-through t)))))
    (should (eq (nael-semantic--face '("keyword")) 'font-lock-keyword-face))
    (should (eq (nael-semantic--face '("leanSorryLike")) 'nael-semantic-sorry))
    (should (equal (nael-semantic--face '("variable" "deprecated"))
                   '(font-lock-variable-use-face (:strike-through t))))
    (should-not (nael-semantic--face '("noSuchType")))))

(ert-deftest nael-semantic-test-frontier-clips ()
  "Only the tokens before the frontier are applied."
  (with-temp-buffer
    (insert "def a := 1\ndef b := 2\n")
    (nael-semantic-test-setup-legend)
    (nael-semantic--apply
     (nael-semantic-test-data '((0 0 3 keyword) (1 0 3 keyword)))
     12)
    (should (equal (mapcar #'car (nael-semantic-test-tokens)) '("def")))
    (should (= (nael-semantic--covered-end) 12))))

(ert-deftest nael-semantic-test-incremental ()
  "A response is applied from the first line that changed."
  (with-temp-buffer
    (insert "def a := x\ndef b := y\ndef c := z\n")
    (nael-semantic-test-setup-legend)
    (let ((one (nael-semantic-test-data
                '((0 0 3 keyword) (1 0 3 keyword) (2 0 3 keyword))))
          (two (nael-semantic-test-data
                '((0 0 3 keyword) (1 0 3 keyword) (1 9 1 variable)
                  (2 0 3 keyword)))))
      (nael-semantic--apply one (point-max))
      ;; Tokens before the second line are as before: the restart is
      ;; there.
      (should (= (nael-semantic--restart-line two one 3) 1))
      ;; Unchanged data restarts after the last token.
      (should (= (nael-semantic--restart-line one one 3) 3))
      ;; A token of the old data that is gone counts too.
      (should (= (nael-semantic--restart-line one two 3) 1))
      ;; But not after the earliest edit.
      (should (= (nael-semantic--restart-line one one 1) 1))
      (nael-semantic--apply two (point-max))
      (should (equal (mapcar #'car (nael-semantic-test-tokens))
                     '("def" "def" "y" "def")))
      ;; Tokens that vanish lose their property.
      (nael-semantic--apply one (point-max))
      (should (equal (mapcar #'car (nael-semantic-test-tokens))
                     '("def" "def" "def")))
      ;; An edit invalidates the properties after it.
      (goto-char (point-min))
      (forward-line 1)
      (setq nael-semantic--applied-end
            (copy-marker (point)))
      (with-silent-modifications
        (remove-list-of-text-properties (point) (point-max)
                                        '(nael-semantic)))
      (nael-semantic--apply one (point-max))
      (should (equal (mapcar #'car (nael-semantic-test-tokens))
                     '("def" "def" "def"))))))

;;;; Reduced settings

(defmacro nael-semantic-test-with-nael (text &rest body)
  "Run BODY in the buffer of the fake transport, in `nael-mode' with TEXT.
Skip unless the Lean grammar is installed."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (treesit-ready-p 'lean t))
     (nael-rpc-test-with-source
       (let ((nael-rpc-test-capabilities
              (list :semanticTokensProvider
                    (list :legend nael-semantic-test-legend :full t)))
             (nael-semantic-delay 0.01)
             (nael-prepare-eglot nil) (nael-prepare-lsp nil)
             (nael-prepare-infoview nil) (nael-prepare-abbrev nil)
             (treesit-font-lock-level 3))
         (insert ,text)
         (nael-mode)
         (font-lock-mode 1)
         (unwind-protect (progn ,@body)
           (nael-semantic-mode -1))))))

(defun nael-semantic-test-enabled (settings)
  "Return the features enabled in SETTINGS, sorted and unique."
  (sort (delete-dups
         (cl-loop for setting in settings
                  when (eq (treesit-font-lock-setting-enable setting) t)
                  collect (treesit-font-lock-setting-feature setting)))
        #'string<))

(ert-deftest nael-semantic-test-settings ()
  "The settings for covered text follow `nael-semantic-treesit-policy'."
  (nael-semantic-test-with-nael "def a := 1\n"
    (let ((all (nael-semantic-test-enabled treesit-font-lock-settings)))
      ;; Level 3 leaves `variable' out to begin with.
      (should (memq 'keyword all))
      (should-not (memq 'variable all))
      (let* ((nael-semantic-treesit-policy 'complement)
             (settings (nael-semantic--settings)))
        (should (equal (nael-semantic-test-enabled (car settings))
                       (cl-set-difference all '(keyword preprocessor
                                                        property variable))))
        (should (equal (nael-semantic-test-enabled (cdr settings))
                       '(binder-notation comment escape-sequence number
                                         string string-interpolation)))
        ;; Cached until something changes.
        (should (eq settings (nael-semantic--settings)))
        ;; The buffer's settings are left alone.
        (should (equal (nael-semantic-test-enabled treesit-font-lock-settings)
                       all))
        (treesit-font-lock-recompute-features '(variable) nil)
        (let ((again (nael-semantic--settings)))
          (should-not (eq settings again))
          ;; `variable' is superseded anyway.
          (should (equal (nael-semantic-test-enabled (car again))
                         (nael-semantic-test-enabled (car settings)))))
        (treesit-font-lock-recompute-features nil '(definition))
        (should-not (memq 'definition
                          (nael-semantic-test-enabled
                           (car (nael-semantic--settings))))))
      (treesit-font-lock-recompute-features)
      (let* ((nael-semantic-treesit-policy 'lexical)
             (settings (nael-semantic--settings)))
        (should (equal (nael-semantic-test-enabled (car settings))
                       '(binder-notation comment escape-sequence number
                                         string string-interpolation)))
        (should (equal (car settings) (cdr settings))))
      (let* ((nael-semantic-treesit-policy '(comment definition operator))
             (settings (nael-semantic--settings)))
        ;; `operator' is not enabled at level 3.
        (should (equal (nael-semantic-test-enabled (car settings))
                       '(comment definition)))
        (should (equal (nael-semantic-test-enabled (cdr settings))
                       '(comment)))))))

;;;; Requests and coverage

(defun nael-semantic-test-wait ()
  "Let the timers of `nael-semantic' run."
  (accept-process-output nil 0.05))

(defun nael-semantic-test-requests ()
  "Return how many semantic token requests were sent."
  (cl-count '(request "textDocument/semanticTokens/full") nael-rpc-test-log
            :test #'equal))

(defun nael-semantic-test-answer (tokens)
  "Answer the pending semantic token request with TOKENS."
  (nael-rpc-test-answer "textDocument/semanticTokens/full"
                        (list :data (nael-semantic-test-data tokens))))

(defun nael-semantic-test-progress (line)
  "Report that the server is processing from LINE on, or done if nil."
  (nael-progress-update
   (current-buffer)
   (and line (list (list (cons line 0) (cons (+ line 10) 0) 'processing)))))

(defconst nael-semantic-test-text
  (concat "-- comment\n"
          "def foo (x : Nat) : Nat := x + 1\n"
          "\n"
          "theorem bar : True := trivial\n")
  "A small Lean file.")

(ert-deftest nael-semantic-test-activation ()
  "The mode needs a server that offers semantic tokens."
  (nael-semantic-test-with-nael "def a := 1\n"
    (nael-semantic-mode 1)
    (should nael-semantic-mode)
    (should (equal (aref (car nael-semantic--legend) 23) "leanSorryLike"))
    (nael-semantic-mode -1)
    (let ((nael-rpc-test-capabilities nil))
      (nael-semantic-mode 1)
      (should-not nael-semantic-mode))
    (let ((nael-semantic-highlighting nil))
      (should-not (nael-semantic-when-managed t)))
    (should (nael-semantic-when-managed t))
    (should-not (nael-semantic-when-managed nil))))

(ert-deftest nael-semantic-test-coverage ()
  "A response covers what was elaborated when it was requested."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    ;; Before any progress report, nothing is known to be elaborated.
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 1))
    (nael-semantic-test-progress 3)
    ;; The progress outgrew the coverage: one more request is due.
    (nael-semantic-test-answer '((1 0 3 keyword)))
    (should (= (nael-semantic--covered-end) (point-min)))
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 2))
    (nael-semantic-test-progress nil)
    (nael-semantic-test-answer '((1 0 3 keyword) (3 0 7 keyword)))
    ;; Covered up to line 3, as known when requested.
    (should (= (nael-semantic--covered-end)
               (save-excursion (goto-char (point-min)) (forward-line 3)
                               (point))))
    (should (equal (mapcar #'car (nael-semantic-test-tokens)) '("def")))
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 3))
    (nael-semantic-test-answer '((1 0 3 keyword) (3 0 7 keyword)))
    (should (= (nael-semantic--covered-end) (point-max)))
    (should (equal (mapcar #'car (nael-semantic-test-tokens))
                   '("def" "theorem")))))

(ert-deftest nael-semantic-test-stale-response ()
  "A response is ignored if the buffer changed since the request."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (nael-semantic-test-progress nil)
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 1))
    ;; Without the edit being noticed, as if after-change did not run.
    (let ((inhibit-modification-hooks t))
      (goto-char (point-max))
      (insert "-- more\n"))
    (nael-semantic-test-answer '((1 0 3 keyword)))
    (should-not (nael-semantic-test-tokens))
    (should (= (nael-semantic--covered-end) (point-min)))))

(ert-deftest nael-semantic-test-edit-cancels ()
  "An edit cancels the request in flight and requests again later."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (nael-semantic-test-progress nil)
    (nael-semantic-test-wait)
    (should (equal (nael-rpc-test-pending-methods)
                   '("textDocument/semanticTokens/full")))
    (goto-char (point-max))
    (insert "-- more\n")
    (should (member '(cancel "textDocument/semanticTokens/full")
                    nael-rpc-test-log))
    (should-not (nael-rpc-test-pending-methods))
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 2))))

(ert-deftest nael-semantic-test-clamp ()
  "An edit shrinks the coverage to the start of its top-level command."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (nael-semantic-test-progress nil)
    (nael-semantic-test-wait)
    (nael-semantic-test-answer '((1 0 3 keyword) (1 9 1 variable)
                                 (3 0 7 keyword)))
    (should (= (nael-semantic--covered-end) (point-max)))
    (let ((def (save-excursion (goto-char (point-min))
                               (search-forward "def") (match-beginning 0)))
          (theorem (save-excursion (goto-char (point-min))
                                   (search-forward "theorem")
                                   (match-beginning 0))))
      ;; An edit in the theorem.
      (goto-char (point-max))
      (search-backward "trivial")
      (insert "id ")
      (nael-semantic--settle)
      (should (= (nael-semantic--covered-end) theorem))
      ;; The tokens before it are still there.
      (should (equal (mapcar #'car (nael-semantic-test-tokens))
                     '("def" "x" "theorem")))
      ;; The server's progress says nothing about the edited command
      ;; until it reports again.
      (should (= (nael-semantic--frontier) theorem))
      (nael-semantic-test-progress nil)
      (should (= (nael-semantic--frontier) (point-max)))
      ;; An edit in the blank line between commands.
      (goto-char theorem)
      (forward-line -1)
      (insert " ")
      (nael-semantic--settle)
      (should (= (nael-semantic--covered-end) (1- theorem)))
      ;; An edit at the end of a command touches it.
      (goto-char def)
      (end-of-line)
      (insert "0")
      (nael-semantic--settle)
      (should (= (nael-semantic--covered-end) def)))))

(ert-deftest nael-semantic-test-property-change ()
  "Changes of text properties alone leave the coverage alone."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (nael-semantic-test-progress nil)
    (nael-semantic-test-wait)
    (nael-semantic-test-answer '((1 0 3 keyword)))
    (nael-semantic-test-wait)
    (put-text-property (point-min) (point-max) 'nael-test t)
    (nael-semantic--settle)
    (should (= (nael-semantic--covered-end) (point-max)))
    (should-not (member '(cancel "textDocument/semanticTokens/full")
                        nael-rpc-test-log))))

(ert-deftest nael-semantic-test-coalesce ()
  "Refreshes and progress reports lead to one request at a time."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 1))
    ;; While one is in flight, nothing more is sent.
    (nael-semantic-refresh)
    (nael-semantic-test-progress 1)
    (nael-semantic-refresh)
    (nael-semantic-test-wait)
    (nael-semantic-refresh)
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 1))
    ;; Once it is answered, one more.
    (nael-semantic-test-answer nil)
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 2))
    (nael-semantic-test-answer nil)
    ;; A burst of refreshes leads to one request.
    (dotimes (_ 5) (nael-semantic-refresh))
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 3))))

(ert-deftest nael-semantic-test-request-timeout ()
  "A request that is never answered does not block the buffer."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (nael-semantic-test-wait)
    (should (= (nael-semantic-test-requests) 1))
    (let ((nael-semantic-request-timeout 0))
      (nael-semantic-refresh)
      (nael-semantic-test-wait))
    (should (member '(cancel "textDocument/semanticTokens/full")
                    nael-rpc-test-log))
    (should (= (nael-semantic-test-requests) 2))
    (should (= (length (nael-rpc-test-pending-methods)) 1))))

(ert-deftest nael-semantic-test-eglot-refresh ()
  "Eglot's `workspace/semanticTokens/refresh' requests tokens anew."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (nael-semantic-test-wait)
    (nael-semantic-test-answer nil)
    (let* ((process (make-pipe-process :name "nael-semantic-test" :noquery t))
           (server (make-instance 'nael-eglot-server :process process
                                  :name "nael-semantic-test")))
      (unwind-protect
          (progn
            (setf (eglot--managed-buffers server) (list (current-buffer)))
            (should-not (eglot-handle-request
                         server 'workspace/semanticTokens/refresh))
            (eglot-handle-request server 'workspace/semanticTokens/refresh)
            (nael-semantic-test-wait)
            (should (= (nael-semantic-test-requests) 2)))
        (delete-process process)))))

(ert-deftest nael-semantic-test-eglot-tokens-off ()
  "Eglot's semantic tokens are kept off while `nael-semantic-mode' is on."
  (with-temp-buffer
    (let ((calls nil))
      (cl-letf (((symbol-function 'eglot-semantic-tokens-mode)
                 (lambda (arg)
                   (push arg calls)
                   (setq-local eglot-semantic-tokens-mode (> arg 0))))
                ((symbol-function 'eglot-managed-p) #'always))
        (setq-local eglot-semantic-tokens-mode t)
        (setq-local nael-semantic-mode t)
        (nael-eglot--semantic-mode-changed)
        (should (equal calls '(-1)))
        ;; Eglot turns them on again, for example after a revert.
        (setq-local eglot-semantic-tokens-mode t)
        (nael-eglot--keep-semantic-tokens-off)
        (should (equal calls '(-1 -1)))
        (should-not eglot-semantic-tokens-mode)
        ;; They come back when Nael's are turned off.
        (setq-local nael-semantic-mode nil)
        (nael-eglot--semantic-mode-changed)
        (should (equal calls '(1 -1 -1)))
        (nael-eglot--keep-semantic-tokens-off)
        (should (equal calls '(1 -1 -1)))))))

;;;; Fontification

(defun nael-semantic-test-faces-string ()
  "Return the buffer's text with its faces, fontified anew."
  (font-lock-flush)
  (font-lock-ensure)
  (let ((pos (point-min)) (runs nil))
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'face nil (point-max))))
        (push (cons (buffer-substring-no-properties pos next)
                    (get-text-property pos 'face))
              runs)
        (setq pos next)))
    (nreverse runs)))

(ert-deftest nael-semantic-test-fontify ()
  "Superseded tree-sitter faces give way to tokens in covered text only."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (let ((before (nael-semantic-test-faces-string))
          (theorem (save-excursion (goto-char (point-min))
                                   (search-forward "theorem")
                                   (match-beginning 0))))
      (should (nael-semantic-test-has-face-p 'font-lock-keyword-face "def"))
      (nael-semantic-mode 1)
      (nael-semantic-test-wait)
      ;; Covered up to the theorem; no token for `def'.
      (nael-semantic--apply
       (nael-semantic-test-data '((1 9 1 variable) (1 27 1 variable)
                                  (3 0 7 keyword)))
       theorem)
      (font-lock-ensure)
      ;; Superseded: gone where covered, there where not.
      (should-not (nael-semantic-test-face-at "def"))
      (should (nael-semantic-test-has-face-p 'font-lock-keyword-face
                                             "theorem"))
      ;; Retained features.
      (should (nael-semantic-test-has-face-p 'font-lock-comment-face
                                             "comment"))
      (should (nael-semantic-test-has-face-p 'font-lock-function-name-face
                                             "foo"))
      (should (nael-semantic-test-has-face-p 'font-lock-number-face "1"))
      (should (nael-semantic-test-has-face-p 'font-lock-type-face "Nat"))
      ;; Tokens: the binder keeps the face of a binder first.
      (should (equal (nael-semantic-test-face-at "x")
                     '(font-lock-variable-name-face
                       font-lock-variable-use-face)))
      (should (eq (nael-semantic-test-face-at "x" 2)
                  'font-lock-variable-use-face))
      ;; The token of the theorem is not in covered text.
      (should (eq (nael-semantic-test-face-at "theorem")
                  'font-lock-keyword-face))
      ;; The policy `lexical' leaves only lexical features.
      (let ((nael-semantic-treesit-policy 'lexical))
        (font-lock-flush)
        (font-lock-ensure)
        (should-not (nael-semantic-test-face-at "foo"))
        (should (nael-semantic-test-has-face-p 'font-lock-comment-face
                                               "comment"))
        (should (eq (nael-semantic-test-face-at "x")
                    'font-lock-variable-use-face)))
      ;; Off, everything is as before.
      (nael-semantic-mode -1)
      (should (equal (nael-semantic-test-faces-string) before)))))

(ert-deftest nael-semantic-test-fontify-errors ()
  "Within a parse error, only lexical tree-sitter features stay."
  (nael-semantic-test-with-nael
      (concat "def c (o : Option Nat) : IO Unit := do\n"
              "  if let some x := o then\n"
              "    IO.println s!\"{x}\"\n"
              "  try\n"
              "    throw (IO.userError \"e\")\n"
              "  catch e =>\n"
              "    IO.println s!\"{e}\"\n"
              "\n"
              "def d := if let some y := none then 1 else 2\n")
    (let ((d (save-excursion (goto-char (point-min))
                             (search-forward "def d") (match-beginning 0))))
      (should (nael-semantic-error-spans (point-min) d))
      (font-lock-ensure)
      ;; Tree-sitter takes the constructor for a binder.
      (should (nael-semantic-test-has-face-p 'font-lock-variable-name-face
                                             "some"))
      (nael-semantic-mode 1)
      (nael-semantic-test-wait)
      (nael-semantic--apply
       (nael-semantic-test-data '((0 0 3 keyword) (1 2 2 keyword)
                                  (1 5 3 keyword) (1 14 1 variable)))
       d)
      (font-lock-ensure)
      ;; Within the error, the definitions of tree-sitter are gone,
      ;; lexical faces stay.
      (should-not (nael-semantic-test-face-at "some"))
      (should-not (nael-semantic-test-has-face-p 'font-lock-variable-name-face
                                                 "o"))
      (should (nael-semantic-test-has-face-p 'font-lock-string-face "\"e\""))
      (should (eq (nael-semantic-test-face-at "if") 'font-lock-keyword-face))
      (should (eq (nael-semantic-test-face-at "x") 'font-lock-variable-use-face))
      ;; After the frontier, tree-sitter as usual.
      (should (nael-semantic-test-has-face-p 'font-lock-variable-name-face
                                             "some" 2)))))

(ert-deftest nael-semantic-test-fontify-without-mode ()
  "Without the mode, `nael-mode' fontifies as tree-sitter does."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (should (eq (alist-get 'font-lock-fontify-syntactically-function
                           (nthcdr 4 font-lock-defaults))
                'nael-semantic-fontify-region))
    (let ((ours (nael-semantic-test-faces-string)))
      (setq-local font-lock-fontify-syntactically-function
                  #'treesit-font-lock-fontify-region)
      (should (equal (nael-semantic-test-faces-string) ours)))))

(ert-deftest nael-semantic-test-option ()
  "Turning `nael-semantic-highlighting' off turns the mode off."
  (nael-semantic-test-with-nael nael-semantic-test-text
    (nael-semantic-mode 1)
    (unwind-protect
        (progn
          (customize-set-variable 'nael-semantic-highlighting nil)
          (should-not nael-semantic-mode)
          (customize-set-variable 'nael-semantic-highlighting t)
          (should nael-semantic-mode))
      (set-default 'nael-semantic-highlighting t))))

;;; nael-semantic-test.el ends here
