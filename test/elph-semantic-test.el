;;; elph-semantic-test.el --- Tests of the handoff to Lean's semantic tokens  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Decoding of semantic tokens, coverage, the reduced tree-sitter
;; settings and the fontification of `elph-semantic', against the fake
;; transport of `elph-test-helper'.  The tests that fontify need the
;; Lean grammar and are skipped without it.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'elph)
(require 'elph-semantic)
(require 'elph-eglot)

(defconst elph-semantic-test-legend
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

(defconst elph-semantic-test-types
  '((keyword . 0) (variable . 1) (property . 2) (function . 3)
    (string . 18) (sorry . 23) (unknown . 99))
  "Indices of token types in `elph-semantic-test-legend'.")

(defun elph-semantic-test-data (tokens)
  "Return the relative encoding of TOKENS.
Each is (LINE COLUMN LENGTH TYPE [MODIFIERS]), zero-based, with TYPE a
key of `elph-semantic-test-types'; they are sorted."
  (let ((line 0) (column 0) (data nil))
    (pcase-dolist (`(,l ,c ,len ,type ,mods) tokens)
      (push (- l line) data)
      (push (if (= l line) (- c column) c) data)
      (push len data)
      (push (alist-get type elph-semantic-test-types) data)
      (push (or mods 0) data)
      (setq line l column c))
    (vconcat (nreverse data))))

(defun elph-semantic-test-tokens ()
  "Return the tokens in the buffer as (TEXT TYPE . MODIFIERS)."
  (let ((pos (point-min)) (result nil))
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'elph-semantic nil
                                               (point-max))))
        (when-let* ((token (get-text-property pos 'elph-semantic)))
          (push (cons (buffer-substring-no-properties pos next) token)
                result))
        (setq pos next)))
    (nreverse result)))

(defun elph-semantic-test-setup-legend ()
  "Make the current buffer use `elph-semantic-test-legend'."
  (setq elph-semantic--legend
        (elph-semantic--decode-legend elph-semantic-test-legend)
        elph-semantic--tokens (make-hash-table :test #'equal)))

(defun elph-semantic-test-face-at (string &optional n)
  "Return the face at the Nth (default first) occurrence of STRING."
  (save-excursion
    (goto-char (point-min))
    (search-forward string nil nil (or n 1))
    (get-text-property (match-beginning 0) 'face)))

(defun elph-semantic-test-has-face-p (face string &optional n)
  "Return non-nil if the Nth occurrence of STRING has FACE among its faces."
  (let ((faces (elph-semantic-test-face-at string n)))
    (if (and (consp faces) (not (keywordp (car faces))))
        (memq face faces)
      (eq faces face))))

;;;; Decoding

(ert-deftest elph-semantic-test-utf16 ()
  "Columns count UTF-16 code units: non-BMP characters take two."
  (with-temp-buffer
    (insert "a𝔸b𝔹c\n")
    (goto-char (point-min))
    (elph-progress-forward-utf16 3 (line-end-position))
    (should (= (point) 3))                ; after "a𝔸"
    (goto-char (point-min))
    (elph-progress-forward-utf16 2 (line-end-position))
    ;; In the middle of 𝔸: past it.
    (should (= (point) 3))
    (goto-char (point-min))
    (elph-progress-forward-utf16 100 (line-end-position))
    (should (= (point) (line-end-position)))
    (should (= (elph-progress--position '(0 . 6)) 5))))

(ert-deftest elph-semantic-test-decode ()
  "Relative encoding, UTF-16 columns, legend and unknown types."
  (with-temp-buffer
    (insert "def 𝔸x := fun y => y\n"
            "  theorem 𝔹 z\n")
    (elph-semantic-test-setup-legend)
    (elph-semantic--apply
     (elph-semantic-test-data
      '((0 0 3 keyword)
        ;; "𝔸x" is three code units long.
        (0 4 3 variable 16)             ; deprecated
        (0 11 3 keyword)
        (0 15 1 variable)
        (0 20 1 unknown)
        (1 2 7 sorry)
        (1 13 1 function)))
     (point-max))
    (should (equal (elph-semantic-test-tokens)
                   '(("def" "keyword")
                     ("𝔸x" "variable" "deprecated")
                     ("fun" "keyword")
                     ("y" "variable")
                     ("theorem" "leanSorryLike")
                     ("z" "function"))))
    (should (= (elph-semantic--covered-end) (point-max)))
    ;; Equal tokens are shared.
    (should (eq (get-text-property 1 'elph-semantic)
                (get-text-property (save-excursion
                                     (goto-char 1) (search-forward "fun")
                                     (match-beginning 0))
                                   'elph-semantic)))))

(ert-deftest elph-semantic-test-faces ()
  "Token types and modifiers map to faces; unknown types to none."
  (let ((elph-semantic-modifier-faces '(("deprecated" . (:strike-through t)))))
    (should (eq (elph-semantic--face '("keyword")) 'font-lock-keyword-face))
    (should (eq (elph-semantic--face '("leanSorryLike")) 'elph-semantic-sorry))
    (should (equal (elph-semantic--face '("variable" "deprecated"))
                   '(font-lock-variable-use-face (:strike-through t))))
    (should-not (elph-semantic--face '("noSuchType")))))

(ert-deftest elph-semantic-test-frontier-clips ()
  "Only the tokens before the frontier are applied."
  (with-temp-buffer
    (insert "def a := 1\ndef b := 2\n")
    (elph-semantic-test-setup-legend)
    (elph-semantic--apply
     (elph-semantic-test-data '((0 0 3 keyword) (1 0 3 keyword)))
     12)
    (should (equal (mapcar #'car (elph-semantic-test-tokens)) '("def")))
    (should (= (elph-semantic--covered-end) 12))))

(ert-deftest elph-semantic-test-incremental ()
  "A response is applied from the first line that changed."
  (with-temp-buffer
    (insert "def a := x\ndef b := y\ndef c := z\n")
    (elph-semantic-test-setup-legend)
    (let ((one (elph-semantic-test-data
                '((0 0 3 keyword) (1 0 3 keyword) (2 0 3 keyword))))
          (two (elph-semantic-test-data
                '((0 0 3 keyword) (1 0 3 keyword) (1 9 1 variable)
                  (2 0 3 keyword)))))
      (elph-semantic--apply one (point-max))
      ;; Tokens before the second line are as before: the restart is
      ;; there.
      (should (= (elph-semantic--restart-line two one 3) 1))
      ;; Unchanged data restarts after the last token.
      (should (= (elph-semantic--restart-line one one 3) 3))
      ;; A token of the old data that is gone counts too.
      (should (= (elph-semantic--restart-line one two 3) 1))
      ;; But not after the earliest edit.
      (should (= (elph-semantic--restart-line one one 1) 1))
      (elph-semantic--apply two (point-max))
      (should (equal (mapcar #'car (elph-semantic-test-tokens))
                     '("def" "def" "y" "def")))
      ;; Tokens that vanish lose their property.
      (elph-semantic--apply one (point-max))
      (should (equal (mapcar #'car (elph-semantic-test-tokens))
                     '("def" "def" "def")))
      ;; An edit invalidates the properties after it.
      (goto-char (point-min))
      (forward-line 1)
      (setq elph-semantic--applied-end
            (copy-marker (point)))
      (with-silent-modifications
        (remove-list-of-text-properties (point) (point-max)
                                        '(elph-semantic)))
      (elph-semantic--apply one (point-max))
      (should (equal (mapcar #'car (elph-semantic-test-tokens))
                     '("def" "def" "def"))))))

;;;; Reduced settings

(defmacro elph-semantic-test-with-elph (text &rest body)
  "Run BODY in the buffer of the fake transport, in `elph-mode' with TEXT.
Skip unless the Lean grammar is installed."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (treesit-ready-p 'lean t))
     (elph-rpc-test-with-source
       (let ((elph-rpc-test-capabilities
              (list :semanticTokensProvider
                    (list :legend elph-semantic-test-legend :full t)))
             (elph-semantic-delay 0.01)
             (elph-prepare-eglot nil)
             (elph-prepare-infoview nil) (elph-input-method nil)
             (treesit-font-lock-level 3))
         (insert ,text)
         (elph-mode)
         (font-lock-mode 1)
         (unwind-protect (progn ,@body)
           (elph-semantic-mode -1))))))

(defun elph-semantic-test-enabled (settings)
  "Return the features enabled in SETTINGS, sorted and unique."
  (sort (delete-dups
         (cl-loop for setting in settings
                  when (eq (treesit-font-lock-setting-enable setting) t)
                  collect (treesit-font-lock-setting-feature setting)))
        #'string<))

(defun elph-semantic-test-lexical ()
  "Return the lexical features enabled at level 3, sorted."
  (append '(binder-notation comment escape-sequence)
          (and (elph--doc-comment-markdown-p) '(markdown))
          '(number string string-interpolation)))

(ert-deftest elph-semantic-test-settings ()
  "The settings for covered text follow `elph-semantic-treesit-policy'."
  (elph-semantic-test-with-elph "def a := 1\n"
    (let ((all (elph-semantic-test-enabled treesit-font-lock-settings)))
      ;; Level 3 leaves `variable' out to begin with.
      (should (memq 'keyword all))
      (should-not (memq 'variable all))
      (let* ((elph-semantic-treesit-policy 'complement)
             (settings (elph-semantic--settings)))
        (should (equal (elph-semantic-test-enabled (car settings))
                       (cl-set-difference all '(keyword preprocessor
                                                        property variable))))
        (should (equal (elph-semantic-test-enabled (cdr settings))
                       (elph-semantic-test-lexical)))
        ;; Cached until something changes.
        (should (eq settings (elph-semantic--settings)))
        ;; The buffer's settings are left alone.
        (should (equal (elph-semantic-test-enabled treesit-font-lock-settings)
                       all))
        (treesit-font-lock-recompute-features '(variable) nil)
        (let ((again (elph-semantic--settings)))
          (should-not (eq settings again))
          ;; `variable' is superseded anyway.
          (should (equal (elph-semantic-test-enabled (car again))
                         (elph-semantic-test-enabled (car settings)))))
        (treesit-font-lock-recompute-features nil '(definition))
        (should-not (memq 'definition
                          (elph-semantic-test-enabled
                           (car (elph-semantic--settings))))))
      (treesit-font-lock-recompute-features)
      (let* ((elph-semantic-treesit-policy 'lexical)
             (settings (elph-semantic--settings)))
        (should (equal (elph-semantic-test-enabled (car settings))
                       (elph-semantic-test-lexical)))
        (should (equal (car settings) (cdr settings))))
      (let* ((elph-semantic-treesit-policy '(comment definition operator))
             (settings (elph-semantic--settings)))
        ;; `operator' is not enabled at level 3.
        (should (equal (elph-semantic-test-enabled (car settings))
                       '(comment definition)))
        (should (equal (elph-semantic-test-enabled (cdr settings))
                       '(comment)))))))

;;;; Requests and coverage

(defun elph-semantic-test-wait ()
  "Let the timers of `elph-semantic' run."
  (accept-process-output nil 0.05))

(defun elph-semantic-test-requests ()
  "Return how many semantic token requests were sent."
  (cl-count '(request "textDocument/semanticTokens/full") elph-rpc-test-log
            :test #'equal))

(defun elph-semantic-test-answer (tokens)
  "Answer the pending semantic token request with TOKENS."
  (elph-rpc-test-answer "textDocument/semanticTokens/full"
                        (list :data (elph-semantic-test-data tokens))))

(defun elph-semantic-test-progress (line)
  "Report that the server is processing from LINE on, or done if nil."
  (elph-progress-update
   (current-buffer)
   (and line (list (list (cons line 0) (cons (+ line 10) 0) 'processing)))))

(defconst elph-semantic-test-text
  (concat "-- comment\n"
          "def foo (x : Nat) : Nat := x + 1\n"
          "\n"
          "theorem bar : True := trivial\n")
  "A small Lean file.")

(ert-deftest elph-semantic-test-activation ()
  "The mode needs a server that offers semantic tokens."
  (elph-semantic-test-with-elph "def a := 1\n"
    (elph-semantic-mode 1)
    (should elph-semantic-mode)
    (should (equal (aref (car elph-semantic--legend) 23) "leanSorryLike"))
    (elph-semantic-mode -1)
    (let ((elph-rpc-test-capabilities nil))
      (elph-semantic-mode 1)
      (should-not elph-semantic-mode))
    (let ((elph-semantic-highlighting nil))
      (should-not (elph-semantic-when-managed t)))
    (should (elph-semantic-when-managed t))
    (should-not (elph-semantic-when-managed nil))))

(ert-deftest elph-semantic-test-coverage ()
  "A response covers what was elaborated when it was requested."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    ;; Before any progress report, nothing is known to be elaborated.
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 1))
    (elph-semantic-test-progress 3)
    ;; The progress outgrew the coverage: one more request is due.
    (elph-semantic-test-answer '((1 0 3 keyword)))
    (should (= (elph-semantic--covered-end) (point-min)))
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 2))
    (elph-semantic-test-progress nil)
    (elph-semantic-test-answer '((1 0 3 keyword) (3 0 7 keyword)))
    ;; Covered up to line 3, as known when requested.
    (should (= (elph-semantic--covered-end)
               (save-excursion (goto-char (point-min)) (forward-line 3)
                               (point))))
    (should (equal (mapcar #'car (elph-semantic-test-tokens)) '("def")))
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 3))
    (elph-semantic-test-answer '((1 0 3 keyword) (3 0 7 keyword)))
    (should (= (elph-semantic--covered-end) (point-max)))
    (should (equal (mapcar #'car (elph-semantic-test-tokens))
                   '("def" "theorem")))))

(ert-deftest elph-semantic-test-stale-response ()
  "A response is ignored if the buffer changed since the request."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (elph-semantic-test-progress nil)
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 1))
    ;; Without the edit being noticed, as if after-change did not run.
    (let ((inhibit-modification-hooks t))
      (goto-char (point-max))
      (insert "-- more\n"))
    (elph-semantic-test-answer '((1 0 3 keyword)))
    (should-not (elph-semantic-test-tokens))
    (should (= (elph-semantic--covered-end) (point-min)))))

(ert-deftest elph-semantic-test-edit-cancels ()
  "An edit cancels the request in flight and requests again later."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (elph-semantic-test-progress nil)
    (elph-semantic-test-wait)
    (should (equal (elph-rpc-test-pending-methods)
                   '("textDocument/semanticTokens/full")))
    (goto-char (point-max))
    (insert "-- more\n")
    (should (member '(cancel "textDocument/semanticTokens/full")
                    elph-rpc-test-log))
    (should-not (elph-rpc-test-pending-methods))
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 2))))

(ert-deftest elph-semantic-test-clamp ()
  "An edit shrinks the coverage to the start of its top-level command."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (elph-semantic-test-progress nil)
    (elph-semantic-test-wait)
    (elph-semantic-test-answer '((1 0 3 keyword) (1 9 1 variable)
                                 (3 0 7 keyword)))
    (should (= (elph-semantic--covered-end) (point-max)))
    (let ((def (save-excursion (goto-char (point-min))
                               (search-forward "def") (match-beginning 0)))
          (theorem (save-excursion (goto-char (point-min))
                                   (search-forward "theorem")
                                   (match-beginning 0))))
      ;; An edit in the theorem.
      (goto-char (point-max))
      (search-backward "trivial")
      (insert "id ")
      (elph-semantic--settle)
      (should (= (elph-semantic--covered-end) theorem))
      ;; The tokens before it are still there.
      (should (equal (mapcar #'car (elph-semantic-test-tokens))
                     '("def" "x" "theorem")))
      ;; The server's progress says nothing about the edited command
      ;; until it reports again.
      (should (= (elph-semantic--frontier) theorem))
      (elph-semantic-test-progress nil)
      (should (= (elph-semantic--frontier) (point-max)))
      ;; An edit in the blank line between commands.
      (goto-char theorem)
      (forward-line -1)
      (insert " ")
      (elph-semantic--settle)
      (should (= (elph-semantic--covered-end) (1- theorem)))
      ;; An edit at the end of a command touches it.
      (goto-char def)
      (end-of-line)
      (insert "0")
      (elph-semantic--settle)
      (should (= (elph-semantic--covered-end) def)))))

(ert-deftest elph-semantic-test-property-change ()
  "Changes of text properties alone leave the coverage alone."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (elph-semantic-test-progress nil)
    (elph-semantic-test-wait)
    (elph-semantic-test-answer '((1 0 3 keyword)))
    (elph-semantic-test-wait)
    (put-text-property (point-min) (point-max) 'elph-test t)
    (elph-semantic--settle)
    (should (= (elph-semantic--covered-end) (point-max)))
    (should-not (member '(cancel "textDocument/semanticTokens/full")
                        elph-rpc-test-log))))

(ert-deftest elph-semantic-test-coalesce ()
  "Refreshes and progress reports lead to one request at a time."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 1))
    ;; While one is in flight, nothing more is sent.
    (elph-semantic-refresh)
    (elph-semantic-test-progress 1)
    (elph-semantic-refresh)
    (elph-semantic-test-wait)
    (elph-semantic-refresh)
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 1))
    ;; Once it is answered, one more.
    (elph-semantic-test-answer nil)
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 2))
    (elph-semantic-test-answer nil)
    ;; A burst of refreshes leads to one request.
    (dotimes (_ 5) (elph-semantic-refresh))
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 3))))

(ert-deftest elph-semantic-test-request-timeout ()
  "A request that is never answered does not block the buffer."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (elph-semantic-test-wait)
    (should (= (elph-semantic-test-requests) 1))
    (let ((elph-semantic-request-timeout 0))
      (elph-semantic-refresh)
      (elph-semantic-test-wait))
    (should (member '(cancel "textDocument/semanticTokens/full")
                    elph-rpc-test-log))
    (should (= (elph-semantic-test-requests) 2))
    (should (= (length (elph-rpc-test-pending-methods)) 1))))

(ert-deftest elph-semantic-test-eglot-refresh ()
  "Eglot's `workspace/semanticTokens/refresh' requests tokens anew."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (elph-semantic-test-wait)
    (elph-semantic-test-answer nil)
    (let* ((process (make-pipe-process :name "elph-semantic-test" :noquery t))
           (server (make-instance 'elph-eglot-server :process process
                                  :name "elph-semantic-test")))
      (unwind-protect
          (progn
            (setf (eglot--managed-buffers server) (list (current-buffer)))
            (should-not (eglot-handle-request
                         server 'workspace/semanticTokens/refresh))
            (eglot-handle-request server 'workspace/semanticTokens/refresh)
            (elph-semantic-test-wait)
            (should (= (elph-semantic-test-requests) 2)))
        (delete-process process)))))

(ert-deftest elph-semantic-test-eglot-tokens-off ()
  "Eglot's semantic tokens are kept off while `elph-semantic-mode' is on."
  (with-temp-buffer
    (let ((calls nil))
      (cl-letf (((symbol-function 'eglot-semantic-tokens-mode)
                 (lambda (arg)
                   (push arg calls)
                   (setq-local eglot-semantic-tokens-mode (> arg 0))))
                ((symbol-function 'eglot-managed-p) #'always))
        (setq-local eglot-semantic-tokens-mode t)
        (setq-local elph-semantic-mode t)
        (elph-eglot--semantic-mode-changed)
        (should (equal calls '(-1)))
        ;; Eglot turns them on again, for example after a revert.
        (setq-local eglot-semantic-tokens-mode t)
        (elph-eglot--keep-semantic-tokens-off)
        (should (equal calls '(-1 -1)))
        (should-not eglot-semantic-tokens-mode)
        ;; They come back when ELPH's are turned off.
        (setq-local elph-semantic-mode nil)
        (elph-eglot--semantic-mode-changed)
        (should (equal calls '(1 -1 -1)))
        (elph-eglot--keep-semantic-tokens-off)
        (should (equal calls '(1 -1 -1)))))))

;;;; Fontification

(defun elph-semantic-test-faces-string ()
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

(ert-deftest elph-semantic-test-fontify ()
  "Superseded tree-sitter faces give way to tokens in covered text only."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (let ((before (elph-semantic-test-faces-string))
          (theorem (save-excursion (goto-char (point-min))
                                   (search-forward "theorem")
                                   (match-beginning 0))))
      (should (elph-semantic-test-has-face-p 'font-lock-keyword-face "def"))
      (elph-semantic-mode 1)
      (elph-semantic-test-wait)
      ;; Covered up to the theorem; no token for `def'.
      (elph-semantic--apply
       (elph-semantic-test-data '((1 9 1 variable) (1 27 1 variable)
                                  (3 0 7 keyword)))
       theorem)
      (font-lock-ensure)
      ;; Superseded: gone where covered, there where not.
      (should-not (elph-semantic-test-face-at "def"))
      (should (elph-semantic-test-has-face-p 'font-lock-keyword-face
                                             "theorem"))
      ;; Retained features.
      (should (elph-semantic-test-has-face-p 'font-lock-comment-face
                                             "comment"))
      (should (elph-semantic-test-has-face-p 'font-lock-function-name-face
                                             "foo"))
      (should (elph-semantic-test-has-face-p 'font-lock-number-face "1"))
      (should (elph-semantic-test-has-face-p 'font-lock-type-face "Nat"))
      ;; Tokens: the binder keeps the face of a binder first.
      (should (equal (elph-semantic-test-face-at "x")
                     '(font-lock-variable-name-face
                       font-lock-variable-use-face)))
      (should (eq (elph-semantic-test-face-at "x" 2)
                  'font-lock-variable-use-face))
      ;; The token of the theorem is not in covered text.
      (should (eq (elph-semantic-test-face-at "theorem")
                  'font-lock-keyword-face))
      ;; The policy `lexical' leaves only lexical features.
      (let ((elph-semantic-treesit-policy 'lexical))
        (font-lock-flush)
        (font-lock-ensure)
        (should-not (elph-semantic-test-face-at "foo"))
        (should (elph-semantic-test-has-face-p 'font-lock-comment-face
                                               "comment"))
        (should (eq (elph-semantic-test-face-at "x")
                    'font-lock-variable-use-face)))
      ;; Off, everything is as before.
      (elph-semantic-mode -1)
      (should (equal (elph-semantic-test-faces-string) before)))))

(ert-deftest elph-semantic-test-fontify-errors ()
  "Within a parse error, only lexical tree-sitter features stay."
  (elph-semantic-test-with-elph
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
      (should (elph-semantic-error-spans (point-min) d))
      (font-lock-ensure)
      ;; Tree-sitter takes the constructor for a binder.
      (should (elph-semantic-test-has-face-p 'font-lock-variable-name-face
                                             "some"))
      (elph-semantic-mode 1)
      (elph-semantic-test-wait)
      (elph-semantic--apply
       (elph-semantic-test-data '((0 0 3 keyword) (1 2 2 keyword)
                                  (1 5 3 keyword) (1 14 1 variable)))
       d)
      (font-lock-ensure)
      ;; Within the error, the definitions of tree-sitter are gone,
      ;; lexical faces stay.
      (should-not (elph-semantic-test-face-at "some"))
      (should-not (elph-semantic-test-has-face-p 'font-lock-variable-name-face
                                                 "o"))
      (should (elph-semantic-test-has-face-p 'font-lock-string-face "\"e\""))
      (should (eq (elph-semantic-test-face-at "if") 'font-lock-keyword-face))
      (should (eq (elph-semantic-test-face-at "x") 'font-lock-variable-use-face))
      ;; After the frontier, tree-sitter as usual.
      (should (elph-semantic-test-has-face-p 'font-lock-variable-name-face
                                             "some" 2)))))

(ert-deftest elph-semantic-test-fontify-without-mode ()
  "Without the mode, `elph-mode' fontifies as tree-sitter does."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (should (eq (alist-get 'font-lock-fontify-syntactically-function
                           (nthcdr 4 font-lock-defaults))
                'elph-semantic-fontify-region))
    (let ((ours (elph-semantic-test-faces-string)))
      (setq-local font-lock-fontify-syntactically-function
                  #'treesit-font-lock-fontify-region)
      (should (equal (elph-semantic-test-faces-string) ours)))))

(ert-deftest elph-semantic-test-fontify-verso ()
  "Doc comments with tokens, in the Verso format, do without Markdown."
  (elph-semantic-test-with-elph
      (concat "/-- Plain *emph*. -/\n"
              "def a := 1\n"
              "\n"
              "/-- Verso *emph*\n"
              "with `code`. -/\n"
              "def b := 2\n")
    (skip-unless (elph--doc-comment-markdown-p))
    (font-lock-ensure)
    (should (elph-semantic-test-has-face-p 'markdown-ts-emphasis "emph"))
    (should (elph-semantic-test-has-face-p 'markdown-ts-emphasis "emph" 2))
    (elph-semantic-mode 1)
    (elph-semantic-test-wait)
    ;; Covered, but no tokens: Markdown it is.
    (elph-semantic--apply (elph-semantic-test-data nil) (point-max))
    (font-lock-ensure)
    (should (elph-semantic-test-has-face-p 'markdown-ts-emphasis "emph" 2))
    (should (elph-semantic-test-has-face-p 'markdown-ts-code-span "code"))
    ;; A token on the last line of the second comment.  Only the
    ;; tokens from that line on are new, yet the whole comment is
    ;; fontified anew, without Markdown.
    (elph-semantic--apply (elph-semantic-test-data '((4 5 6 string)))
                          (point-max))
    (font-lock-ensure)
    (should (elph-semantic-test-has-face-p 'markdown-ts-emphasis "emph"))
    (should-not (elph-semantic-test-has-face-p 'markdown-ts-emphasis
                                               "emph" 2))
    (should (elph-semantic-test-has-face-p 'font-lock-doc-face "emph" 2))
    (should-not (elph-semantic-test-has-face-p 'markdown-ts-code-span "code"))
    (should (elph-semantic-test-has-face-p 'font-lock-string-face "code"))
    ;; The token gone, Markdown is back.
    (elph-semantic--apply (elph-semantic-test-data nil) (point-max))
    (font-lock-ensure)
    (should (elph-semantic-test-has-face-p 'markdown-ts-emphasis "emph" 2))))

(ert-deftest elph-semantic-test-option ()
  "Turning `elph-semantic-highlighting' off turns the mode off."
  (elph-semantic-test-with-elph elph-semantic-test-text
    (elph-semantic-mode 1)
    (unwind-protect
        (progn
          (customize-set-variable 'elph-semantic-highlighting nil)
          (should-not elph-semantic-mode)
          (customize-set-variable 'elph-semantic-highlighting t)
          (should elph-semantic-mode))
      (set-default 'elph-semantic-highlighting t))))

;;; elph-semantic-test.el ends here
