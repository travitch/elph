;;; nael-infoview-hover-test.el --- Tests of the Hover section  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Rendering of LSP hover contents, the Hover section through the fake
;; transport (request, cancellation, empty answers), and the ElDoc
;; wrapper that keeps hover out of the echo area while the info view
;; shows it.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'eldoc)
(require 'nael-infoview-lean)

(define-derived-mode nael-hover-test-mode fundamental-mode "Hover-Test"
  "Major mode of the source buffers of these tests.")

(defconst nael-hover-test-markdown
  (list :kind "markdown"
        :value "```lean
List.map.{u_1, u_2} {α : Type u_1} {β : Type u_2} (f : α → β)
  (l : List α) : List β
```
***
Applies a function to each element of the list.

Examples:
* `[a, b].map f = [f a, f b]`
***
*import Init.Prelude*")
  "Hover contents as Lean sends them: a signature and a docstring.")

(defun nael-hover-test-visible-text (string)
  "Return the text of STRING that is not invisible."
  (let ((pos 0) (out ""))
    (while (< pos (length string))
      (let ((next (next-single-property-change pos 'invisible string
                                               (length string))))
        (unless (get-text-property pos 'invisible string)
          (setq out (concat out (substring-no-properties string pos next))))
        (setq pos next)))
    out))

(defmacro nael-hover-test-plain (&rest body)
  "Run BODY with the plain fallback instead of a markdown mode."
  (declare (indent 0) (debug t))
  `(let ((nael-infoview-lean-hover-markdown-mode nil))
     ,@body))

;;;; Rendering

(ert-deftest nael-infoview-hover-test-plain-markdown ()
  "Markdown is shown in full, with its line breaks, without fences."
  (nael-hover-test-plain
    (should (equal (substring-no-properties
                    (nael-infoview-lean-format-hover
                     (plist-get (list :contents nael-hover-test-markdown)
                                :contents)))
                   "List.map.{u_1, u_2} {α : Type u_1} {β : Type u_2} (f : α → β)
  (l : List α) : List β
***
Applies a function to each element of the list.

Examples:
* `[a, b].map f = [f a, f b]`
***
*import Init.Prelude*"))))

(ert-deftest nael-infoview-hover-test-plain-forms ()
  "Plaintext, MarkedStrings and arrays of them."
  (nael-hover-test-plain
    (cl-flet ((fmt (contents)
                (substring-no-properties
                 (nael-infoview-lean-format-hover contents))))
      ;; Plaintext is shown as it is, fences included.
      (should (equal (fmt '(:kind "plaintext" :value "a\n```\nb\n```"))
                     "a\n```\nb\n```"))
      ;; A MarkedString is markdown.
      (should (equal (fmt "```lean\nfoo : Nat\n```\nDoc.") "foo : Nat\nDoc."))
      (should (equal (fmt '(:language "lean" :value "foo : Nat")) "foo : Nat"))
      (should (equal (fmt (vector '(:language "lean" :value "foo : Nat")
                                  "Line 1\nLine 2"))
                     "foo : Nat\nLine 1\nLine 2"))
      ;; Code blocks of other languages lose their fences too.
      (should (equal (fmt "```\nx\ny\n```") "x\ny")))))

(ert-deftest nael-infoview-hover-test-empty ()
  "Empty hover contents render as nothing."
  (dolist (contents (list nil "" "  \n" [] (vector "" '(:language "lean" :value ""))
                          '(:kind "markdown" :value "")
                          '(:kind "markdown" :value :null)))
    (should-not (nael-infoview-lean-format-hover contents))
    (nael-hover-test-plain
      (should-not (nael-infoview-lean-format-hover contents))))
  (should-not (nael-infoview-lean--render-hover nil))
  (should-not (nael-infoview-lean--render-hover '(:hover (:contents []))))
  ;; A definition alone shows nothing.
  (should-not (nael-infoview-lean--render-hover
               '(:hover nil :definition (:uri "file:///a.lean"
                                         :range (:start (:line 0 :character 0)
                                                 :end (:line 0 :character 1)))))))

(ert-deftest nael-infoview-hover-test-lean-code-fontified ()
  "The code of ```lean blocks gets the faces of Nael's fontifier."
  (cl-letf (((symbol-function 'nael-infoview-lean--fontify-lean)
             (lambda (code)
               (should (equal code "foo : Nat"))
               (propertize code 'face 'font-lock-type-face))))
    (let ((s (nael-infoview-lean--code-blocks
              (concat "```lean\n"
                      (propertize "foo : Nat" 'face 'markdown-code-face)
                      "\n```\nfoo"))))
      ;; Unchanged text; Nael's face before markdown's.
      (should (equal (substring-no-properties s) "```lean\nfoo : Nat\n```\nfoo"))
      (should (equal (get-text-property 8 'face s)
                     '(font-lock-type-face markdown-code-face)))
      (should-not (get-text-property (1- (length s)) 'face s)))))

(defun nael-hover-test-check-rendered (mode)
  "Check the rendering of `nael-hover-test-markdown' by MODE."
  (let* ((nael-infoview-lean-hover-markdown-mode mode)
         (s (nael-infoview-lean-format-hover nael-hover-test-markdown))
         (pos 0))
    ;; The whole text is there, in order, with its line breaks.
    (dolist (line '("List.map.{u_1, u_2}" "(l : List α) : List β"
                    "Applies a function to each element of the list."
                    "Examples:" "[a, b].map f = [f a, f b]" "Init.Prelude"))
      (setq pos (string-search line s pos))
      (should pos))
    (should (string-search "(f : α → β)\n  (l : List α)" s))
    ;; Markup that the mode hides is gone, not merely invisible.
    (should-not (string-search "```" s))
    (should-not (text-property-not-all 0 (length s) 'invisible nil s))
    (should-not (text-property-not-all 0 (length s) 'keymap nil s))
    ;; The markdown mode added faces.
    (should (text-property-not-all 0 (length s) 'face nil s))
    s))

(ert-deftest nael-infoview-hover-test-markdown-ts ()
  "`markdown-ts-view-mode' renders the markdown when available."
  (skip-unless (nael-infoview-lean--markdown-ts-available-p))
  (let ((s (nael-hover-test-check-rendered 'markdown-ts-view-mode)))
    ;; Emphasis markers are hidden.
    (should (string-search "\nimport Init.Prelude" (concat "\n" s)))))

(ert-deftest nael-infoview-hover-test-markdown-ts-lean-code ()
  "`markdown-ts-view-mode' fontifies ```lean blocks with `nael-mode'."
  (skip-unless (and (nael-infoview-lean--markdown-ts-available-p)
                    (nael-infoview-lean--lean-code-mode)))
  (let* ((nael-infoview-lean-hover-markdown-mode 'markdown-ts-view-mode)
         (s (nael-infoview-lean-format-hover
             "```lean\ndef foo : Nat := 1\n```\nText.")))
    (should (equal (substring-no-properties s) "def foo : Nat := 1\nText."))
    (should (eq (get-text-property 0 'face s) 'font-lock-keyword-face))
    (should (eq (get-text-property (string-search "Nat" s) 'face s)
                'font-lock-type-face))))

(ert-deftest nael-infoview-hover-test-gfm ()
  "`gfm-view-mode' renders the markdown when available."
  (skip-unless (nael-infoview-lean--markdown-mode-available-p))
  (nael-hover-test-check-rendered 'gfm-view-mode))

(ert-deftest nael-infoview-hover-test-mode-choice ()
  "`markdown-ts-view-mode' is preferred, then `gfm-view-mode', then none."
  (cl-flet ((choice (ts md setting)
              (cl-letf (((symbol-function
                          'nael-infoview-lean--markdown-ts-available-p)
                         (lambda () ts))
                        ((symbol-function
                          'nael-infoview-lean--markdown-mode-available-p)
                         (lambda () md)))
                (let ((nael-infoview-lean-hover-markdown-mode setting))
                  (nael-infoview-lean--hover-markdown-mode)))))
    (should (eq (choice t t 'auto) 'markdown-ts-view-mode))
    (should (eq (choice nil t 'auto) 'gfm-view-mode))
    (should (null (choice nil nil 'auto)))
    (should (eq (choice t t 'gfm-view-mode) 'gfm-view-mode))
    (should (null (choice t nil 'gfm-view-mode)))
    (should (null (choice nil t 'markdown-ts-view-mode)))
    (should (null (choice t t nil)))
    (should (eq (choice nil nil 'text-mode) 'text-mode))))

(ert-deftest nael-infoview-hover-test-mode-failure ()
  "If the markdown mode fails, the plain rendering is shown."
  (let ((nael-infoview-lean-hover-markdown-mode
         (lambda () (error "Broken mode"))))
    (should (equal (substring-no-properties
                    (nael-infoview-lean-format-hover "```lean\nfoo : Nat\n```\nDoc."))
                   "foo : Nat\nDoc."))))

;;;; The Hover section

(defvar nael-hover-test-view nil
  "The view of the current `nael-hover-test-with-view'.")

(defun nael-hover-test-section ()
  "Return the Hover section of `nael-hover-test-view'."
  (nael-infoview--section-of nael-hover-test-view 'lean-hover))

(defun nael-hover-test-view-text ()
  "Return the visible text of the Hover section of the test view, or nil."
  (with-current-buffer (nael-infoview--view-buffer nael-hover-test-view)
    (when-let* ((region (nael-infoview--region 'lean-hover)))
      (nael-hover-test-visible-text
       (buffer-substring (car region) (cdr region))))))

(defun nael-hover-test-fetch ()
  "Fetch the Hover section of the test view now."
  (nael-infoview--abort (nael-hover-test-section))
  (nael-infoview--fetch nael-hover-test-view (nael-hover-test-section)))

(defmacro nael-hover-test-with-view (&rest body)
  "Run BODY with a pinned view of the Hover section in a test buffer.
Point is on line 3, column 2."
  (declare (indent 0) (debug t))
  `(nael-rpc-test-with-source
     (nael-hover-test-mode)
     (insert "a\nb\ncdef\n")
     (goto-char (point-min))
     (forward-line 2)
     (forward-char 2)
     (let* ((nael-infoview-sources-alist '((nael-hover-test-mode lean-hover)))
            ;; Only hover is requested, unless a test asks for more.
            (nael-infoview-lean-hover-definition nil)
            (nael-hover-test-view (nael-infoview--create-view
                                   " *nael-hover-test-view*" nil)))
       (unwind-protect
           (progn
             (nael-infoview--relocate nael-hover-test-view (current-buffer)
                                      (point))
             (nael-infoview--abort (nael-hover-test-section))
             ,@body)
         (when (buffer-live-p (nael-infoview--view-buffer nael-hover-test-view))
           (kill-buffer (nael-infoview--view-buffer nael-hover-test-view)))))))

(ert-deftest nael-infoview-hover-test-section ()
  "The section requests hover at its location and shows the answer."
  (nael-hover-test-plain
    (nael-hover-test-with-view
      (nael-hover-test-fetch)
      (should (equal (nael-rpc-test-pending-methods) '("textDocument/hover")))
      (should (equal (nth 1 (car nael-rpc-test-pending))
                     '(:textDocument (:uri "file:///test.lean")
                       :position (:line 2 :character 2))))
      (nael-rpc-test-answer "textDocument/hover"
                            (list :contents nael-hover-test-markdown
                                  :range '(:start (:line 2 :character 0)
                                           :end (:line 2 :character 4))))
      (should (equal (nael-hover-test-view-text)
                     (concat "Hover\n"
                             (nael-infoview-lean-format-hover
                              nael-hover-test-markdown)
                             "\n\n")))
      (should (string-search "Applies a function" (nael-hover-test-view-text)))
      ;; Nothing here: the section is hidden.
      (nael-hover-test-fetch)
      (nael-rpc-test-answer "textDocument/hover" nil)
      (should-not (nael-hover-test-view-text))
      (nael-hover-test-fetch)
      (nael-rpc-test-answer "textDocument/hover" '(:contents []))
      (should-not (nael-hover-test-view-text)))))

(ert-deftest nael-infoview-hover-test-error ()
  "A failed request is noted in the header."
  (nael-hover-test-with-view
    (nael-hover-test-fetch)
    (nael-rpc-test-answer "textDocument/hover" nil
                          '(:code -32603 :message "boom"))
    (should (string-prefix-p "Hover  (error: boom)"
                             (nael-hover-test-view-text)))))

(ert-deftest nael-infoview-hover-test-cancel ()
  "A newer request cancels the pending one, whose answer is not shown."
  (nael-hover-test-plain
    (nael-hover-test-with-view
      (nael-hover-test-fetch)
      (let ((stale (car nael-rpc-test-pending)))
        (nael-hover-test-fetch)
        (should (member '(cancel "textDocument/hover") nael-rpc-test-log))
        (should (= 1 (length nael-rpc-test-pending)))
        ;; The stale answer arrives anyway: ignored.
        (funcall (nth 2 stale) '(:contents "stale"))
        (should-not (nael-hover-test-view-text))
        (nael-rpc-test-answer "textDocument/hover" '(:contents "fresh"))
        (should (equal (nael-hover-test-view-text) "Hover\nfresh\n\n"))
        ;; Moving away cancels too, and outdates the answer.
        (nael-hover-test-fetch)
        (let ((left (car nael-rpc-test-pending)))
          (nael-infoview--relocate nael-hover-test-view (current-buffer)
                                   (point-min))
          (funcall (nth 2 left) '(:contents "for the old location"))
          (should-not (string-search "old location"
                                     (nael-hover-test-view-text))))))))

(ert-deftest nael-infoview-hover-test-lsp-request ()
  "DONE is not called after cancellation; the server is told."
  (nael-rpc-test-with-source
    (let* ((answers nil)
           (cancel (nael-rpc-lsp-request "textDocument/hover" #'identity
                                         (lambda (&rest a) (push a answers))))
           (request (car nael-rpc-test-pending)))
      (funcall cancel)
      (should (equal (car nael-rpc-test-log) '(cancel "textDocument/hover")))
      (funcall (nth 2 request) '(:contents "late"))
      (should-not answers)
      ;; Cancelling again, or after the answer, sends nothing.
      (funcall cancel)
      (should (= 1 (cl-count 'cancel nael-rpc-test-log :key #'car)))
      (let ((cancel (nael-rpc-lsp-request "x" '(:a 1)
                                          (lambda (&rest a) (push a answers)))))
        (should (equal (nth 1 (car nael-rpc-test-pending)) '(:a 1)))
        (nael-rpc-test-answer "x" 42)
        (should (equal answers '((ok 42))))
        (funcall cancel)
        (should (= 1 (cl-count 'cancel nael-rpc-test-log :key #'car))))))
  ;; Without a server.
  (with-temp-buffer
    (let ((answers nil))
      (should-not (nael-rpc-lsp-request "x" nil
                                        (lambda (&rest a) (push a answers))))
      (should (equal answers '((error "no language server")))))))

(ert-deftest nael-infoview-hover-test-unsupported ()
  "Without hover support or with the option off, nothing is requested."
  (let* ((fake (cl-find 'nael-rpc-test nael-rpc-transports
                        :key #'nael-rpc-transport-name))
         (nael-rpc-transports
          (list (nael-rpc-make-transport
                 :name 'nael-rpc-test
                 :connection (nael-rpc-transport-connection fake)
                 :live-p (nael-rpc-transport-live-p fake)
                 :position-params (nael-rpc-transport-position-params fake)
                 :request (nael-rpc-transport-request fake)
                 :notify (nael-rpc-transport-notify fake)
                 :supports-p (lambda (_ method)
                               (not (equal method "textDocument/hover")))))))
    (nael-hover-test-with-view
      (should (nael-rpc-lsp-supports-p "textDocument/definition"))
      (should-not (nael-rpc-lsp-supports-p "textDocument/hover"))
      (nael-hover-test-fetch)
      (should-not nael-rpc-test-pending)
      (should-not (nael-hover-test-view-text))))
  (nael-hover-test-with-view
    (let ((nael-infoview-lean-hover nil))
      (nael-hover-test-fetch)
      (should-not nael-rpc-test-pending)
      (should-not (nael-hover-test-view-text)))))

;;;; ElDoc

(defmacro nael-hover-test-with-following (&rest body)
  "Run BODY in a source buffer with a following view, not displayed.
The source buffer is in the selected window, with `nael-infoview-mode'
on (as a variable only).  `view' is bound to the view, `show' and
`hide' to functions that display it in a window and delete that
window."
  (declare (indent 0) (debug t))
  `(let* ((nael-infoview--following nil)
          (nael-infoview--following-shown nil)
          (eldoc-last-message nil)
          (eldoc--last-request-state nil)
          (nael-infoview-sources-alist '((nael-hover-test-mode lean-hover)))
          (source (generate-new-buffer " *nael-hover-test-source*"))
          (view nil)
          (window nil)
          (show (lambda ()
                  (setq window (split-window))
                  (set-window-buffer window (nael-infoview--view-buffer view))
                  (nael-infoview--check-visibility)))
          (hide (lambda ()
                  (delete-window window)
                  (nael-infoview--check-visibility))))
     (ignore show hide)
     (save-window-excursion
       (unwind-protect
           (progn
             (switch-to-buffer source)
             (nael-hover-test-mode)
             (setq-local nael-infoview-mode t)
             (insert "foo bar")
             (setq view (nael-infoview--create-view " *nael-hover-test-following*" t))
             (setf (nael-infoview--view-marker view) (copy-marker 1))
             ,@body)
         (delete-other-windows)
         (when (and view (buffer-live-p (nael-infoview--view-buffer view)))
           (kill-buffer (nael-infoview--view-buffer view)))
         (kill-buffer source)))))

(ert-deftest nael-infoview-hover-test-shown-p ()
  "Hover is shown by the info view while the following view is visible."
  (nael-hover-test-with-following
    (should-not (nael-infoview-lean-hover-shown-p))
    (funcall show)
    (should (nael-infoview-lean-hover-shown-p))
    ;; Not where the mode is off, the view located elsewhere, the
    ;; source not among the buffer's, or the option off.
    (let ((nael-infoview-mode nil))
      (should-not (nael-infoview-lean-hover-shown-p)))
    (let ((nael-infoview-lean-hover nil))
      (should-not (nael-infoview-lean-hover-shown-p)))
    (let ((nael-infoview-sources-alist '((nael-hover-test-mode lean-goal))))
      (should-not (nael-infoview-lean-hover-shown-p)))
    (with-temp-buffer
      (nael-hover-test-mode)
      (setq-local nael-infoview-mode t)
      (should-not (nael-infoview-lean-hover-shown-p)))
    (funcall hide)
    (should-not (nael-infoview-lean-hover-shown-p))
    ;; A pinned view does not count.
    (funcall show)
    (let ((nael-infoview--pinned nil))
      (cl-letf (((symbol-function 'nael-infoview--vacate-slot) #'ignore)
                ((symbol-function 'message) #'ignore))
        (nael-infoview-pin))
      (should (nael-infoview--visible-p view))
      (should-not (nael-infoview-lean-hover-shown-p)))))

(ert-deftest nael-infoview-hover-test-wrapper ()
  "The wrapper calls the client's function only while the view is hidden."
  (nael-hover-test-with-following
    (let ((calls 0) (answers nil) (pending nil))
      (cl-letf (((symbol-function 'nael-infoview-lean--eglot-managed-p)
                 (lambda () t))
                ((symbol-function 'eglot-hover-eldoc-function)
                 (lambda (cb &rest _)
                   (cl-incf calls)
                   (setq pending cb)
                   t)))
        (let ((cb (lambda (&rest a) (push a answers))))
          ;; Hidden: through, with the client's options.
          (should (eq (nael-infoview-lean-eglot-hover-eldoc cb) t))
          (funcall pending "sig\ndoc" :echo 3)
          (should (equal answers '(("sig\ndoc" :echo 3))))
          ;; Visible: nothing asked, no documentation.
          (funcall show)
          (should-not (nael-infoview-lean-eglot-hover-eldoc cb))
          (should (= calls 1))
          ;; Shown while the answer was on its way: dropped.
          (funcall hide)
          (setq answers nil)
          (nael-infoview-lean-eglot-hover-eldoc cb)
          (funcall show)
          (funcall pending "sig\ndoc" :echo 3)
          (should (equal answers '((nil))))
          ;; Hidden again: through again.
          (funcall hide)
          (setq answers nil)
          (nael-infoview-lean-eglot-hover-eldoc cb)
          (funcall pending "sig" :echo 3)
          (should (equal answers '(("sig" :echo 3))))
          (should (= calls 3)))))))

(ert-deftest nael-infoview-hover-test-eldoc-run ()
  "Through ElDoc: hover is among the documentation only while hidden."
  (nael-hover-test-with-following
    (let ((displayed nil))
      (cl-letf (((symbol-function 'nael-infoview-lean--eglot-managed-p)
                 (lambda () t))
                ((symbol-function 'eglot-hover-eldoc-function)
                 (lambda (cb &rest _) (funcall cb "hover") t)))
        (setq-local eldoc-documentation-strategy #'eldoc-documentation-compose)
        (setq-local eldoc-documentation-functions
                    (list (lambda (cb &rest _) (funcall cb "signature") t)
                          #'nael-infoview-lean-eglot-hover-eldoc))
        (setq-local eldoc-display-functions
                    (list (lambda (docs _) (push (mapcar #'car docs) displayed))))
        (cl-flet ((run ()
                    (setq displayed nil)
                    (nael-infoview-lean--eldoc-forget-request)
                    (eldoc-print-current-symbol-info)
                    (car displayed)))
          (should (equal (run) '("signature" "hover")))
          (funcall show)
          (should (equal (run) '("signature")))
          (funcall hide)
          (should (equal (run) '("signature" "hover"))))))))

(ert-deftest nael-infoview-hover-test-sync ()
  "The client's hover function is replaced in place, and put back."
  (with-temp-buffer
    (let ((managed t))
      (cl-letf (((symbol-function 'nael-infoview-lean--eglot-managed-p)
                 (lambda () managed))
                ((symbol-function 'nael-infoview-lean--lsp-managed-p) #'ignore))
        ;; As Eglot does.
        (dolist (f '(sig eglot-hover-eldoc-function highlight))
          (add-hook 'eldoc-documentation-functions f t t))
        (add-hook 'eldoc-documentation-functions 'flymake -10 t)
        (setq-local nael-infoview-mode t)
        (nael-infoview-lean--sync-hover-eldoc)
        (should (equal eldoc-documentation-functions
                       '(flymake t sig nael-infoview-lean-eglot-hover-eldoc
                                 highlight)))
        ;; Idempotent.
        (nael-infoview-lean--sync-hover-eldoc)
        (should (equal eldoc-documentation-functions
                       '(flymake t sig nael-infoview-lean-eglot-hover-eldoc
                                 highlight)))
        ;; The wrapper keeps Eglot's depth for later additions.
        (add-hook 'eldoc-documentation-functions 'late 50 t)
        (should (equal eldoc-documentation-functions
                       '(flymake t late sig nael-infoview-lean-eglot-hover-eldoc
                                 highlight)))
        (remove-hook 'eldoc-documentation-functions 'late t)
        ;; Eglot adds its function again (say, on reconnection).
        (add-hook 'eldoc-documentation-functions 'eglot-hover-eldoc-function t t)
        (nael-infoview-lean--sync-hover-eldoc)
        (should (equal (cl-count-if (lambda (f)
                                      (memq f '(eglot-hover-eldoc-function
                                                nael-infoview-lean-eglot-hover-eldoc)))
                                    eldoc-documentation-functions)
                       1))
        (should (memq 'nael-infoview-lean-eglot-hover-eldoc
                      eldoc-documentation-functions))
        ;; The mode off: Eglot's function is back.
        (setq-local nael-infoview-mode nil)
        (nael-infoview-lean--sync-hover-eldoc)
        (should (memq 'eglot-hover-eldoc-function eldoc-documentation-functions))
        (should-not (memq 'nael-infoview-lean-eglot-hover-eldoc
                          eldoc-documentation-functions))
        ;; Eglot stops managing: it removes its function, Nael its wrapper.
        (setq-local nael-infoview-mode t)
        (nael-infoview-lean--sync-hover-eldoc)
        (setq managed nil)
        (remove-hook 'eldoc-documentation-functions 'eglot-hover-eldoc-function t)
        (nael-infoview-lean--sync-hover-eldoc)
        (should (equal eldoc-documentation-functions '(flymake t sig highlight)))))))

(ert-deftest nael-infoview-hover-test-visibility-hook ()
  "Showing, hiding and killing the view run the visibility functions."
  (nael-hover-test-with-following
    (let* ((seen nil)
           (nael-infoview-following-visibility-functions
            (list (lambda (visible) (push visible seen)))))
      (nael-infoview--check-visibility)
      (should-not seen)
      (funcall show)
      (should (equal seen '(t)))
      (nael-infoview--check-visibility)
      (should (equal seen '(t)))
      (funcall hide)
      (should (equal seen '(nil t)))
      (funcall show)
      (kill-buffer (nael-infoview--view-buffer view))
      (should (equal seen '(nil t nil t)))
      (should-not (nael-infoview-following-visible-p)))))

(ert-deftest nael-infoview-hover-test-visibility-eldoc ()
  "When the view appears, ElDoc's message goes; either way it asks again."
  (nael-hover-test-with-following
    (let* ((cleared 0)
           (eldoc-message-function
            (lambda (format &rest _) (unless format (cl-incf cleared)))))
      (cl-letf (((symbol-function 'current-message) (lambda () "old hover")))
        (setq eldoc-last-message "old hover"
              eldoc--last-request-state (list (current-buffer) 1 1))
        (funcall show)
        (should-not eldoc-last-message)
        (should-not eldoc--last-request-state)
        (should (= cleared 1))
        ;; Hidden: ElDoc asks again, the echo area is left alone.
        (setq eldoc-last-message "signature"
              eldoc--last-request-state (list (current-buffer) 1 1))
        (funcall hide)
        (should-not eldoc--last-request-state)
        (should (equal eldoc-last-message "signature"))
        (should (= cleared 1))
        ;; Another message in the echo area is left alone too.
        (setq eldoc-last-message "other")
        (funcall show)
        (should-not eldoc-last-message)
        (should (= cleared 1))))))

;;; nael-infoview-hover-test.el ends here
