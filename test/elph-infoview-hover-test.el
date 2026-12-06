;;; elph-infoview-hover-test.el --- Tests of the Hover section  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Rendering of LSP hover contents, the Hover section through the fake
;; transport (request, cancellation, empty answers), and the ElDoc
;; wrapper that keeps hover out of the echo area while the info view
;; shows it.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'eldoc)
(require 'elph-infoview-lean)

(define-derived-mode elph-hover-test-mode fundamental-mode "Hover-Test"
  "Major mode of the source buffers of these tests.")

(defconst elph-hover-test-markdown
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

(defun elph-hover-test-visible-text (string)
  "Return the text of STRING that is not invisible."
  (let ((pos 0) (out ""))
    (while (< pos (length string))
      (let ((next (next-single-property-change pos 'invisible string
                                               (length string))))
        (unless (get-text-property pos 'invisible string)
          (setq out (concat out (substring-no-properties string pos next))))
        (setq pos next)))
    out))

(defmacro elph-hover-test-plain (&rest body)
  "Run BODY with the plain fallback instead of a markdown mode."
  (declare (indent 0) (debug t))
  `(let ((elph-infoview-lean-hover-markdown-mode nil))
     ,@body))

;;;; Rendering

(ert-deftest elph-infoview-hover-test-plain-markdown ()
  "Markdown is shown in full, with its line breaks, without fences."
  (elph-hover-test-plain
    (should (equal (substring-no-properties
                    (elph-infoview-lean-format-hover
                     (plist-get (list :contents elph-hover-test-markdown)
                                :contents)))
                   "List.map.{u_1, u_2} {α : Type u_1} {β : Type u_2} (f : α → β)
  (l : List α) : List β
***
Applies a function to each element of the list.

Examples:
* `[a, b].map f = [f a, f b]`
***
*import Init.Prelude*"))))

(ert-deftest elph-infoview-hover-test-plain-forms ()
  "Plaintext, MarkedStrings and arrays of them."
  (elph-hover-test-plain
    (cl-flet ((fmt (contents)
                (substring-no-properties
                 (elph-infoview-lean-format-hover contents))))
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

(ert-deftest elph-infoview-hover-test-empty ()
  "Empty hover contents render as nothing."
  (dolist (contents (list nil "" "  \n" [] (vector "" '(:language "lean" :value ""))
                          '(:kind "markdown" :value "")
                          '(:kind "markdown" :value :null)))
    (should-not (elph-infoview-lean-format-hover contents))
    (elph-hover-test-plain
      (should-not (elph-infoview-lean-format-hover contents))))
  (should-not (elph-infoview-lean--render-hover nil))
  (should-not (elph-infoview-lean--render-hover '(:hover (:contents []))))
  ;; A definition alone shows nothing.
  (should-not (elph-infoview-lean--render-hover
               '(:hover nil :definition (:uri "file:///a.lean"
                                         :range (:start (:line 0 :character 0)
                                                 :end (:line 0 :character 1)))))))

(ert-deftest elph-infoview-hover-test-lean-code-fontified ()
  "The code of ```lean blocks gets the faces of ELPH's fontifier."
  (cl-letf (((symbol-function 'elph-infoview-lean--fontify-lean)
             (lambda (code)
               (should (equal code "foo : Nat"))
               (propertize code 'face 'font-lock-type-face))))
    (let ((s (elph-infoview-lean--code-blocks
              (concat "```lean\n"
                      (propertize "foo : Nat" 'face 'markdown-code-face)
                      "\n```\nfoo"))))
      ;; Unchanged text; ELPH's face before markdown's.
      (should (equal (substring-no-properties s) "```lean\nfoo : Nat\n```\nfoo"))
      (should (equal (get-text-property 8 'face s)
                     '(font-lock-type-face markdown-code-face)))
      (should-not (get-text-property (1- (length s)) 'face s)))))

(defun elph-hover-test-check-rendered (mode)
  "Check the rendering of `elph-hover-test-markdown' by MODE."
  (let* ((elph-infoview-lean-hover-markdown-mode mode)
         (s (elph-infoview-lean-format-hover elph-hover-test-markdown))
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

(ert-deftest elph-infoview-hover-test-markdown-ts ()
  "`markdown-ts-view-mode' renders the markdown when available."
  (skip-unless (elph-infoview-lean--markdown-ts-available-p))
  (let ((s (elph-hover-test-check-rendered 'markdown-ts-view-mode)))
    ;; Emphasis markers are hidden.
    (should (string-search "\nimport Init.Prelude" (concat "\n" s)))))

(ert-deftest elph-infoview-hover-test-markdown-ts-lean-code ()
  "`markdown-ts-view-mode' fontifies ```lean blocks with `elph-mode'."
  (skip-unless (and (elph-infoview-lean--markdown-ts-available-p)
                    (elph-infoview-lean--lean-code-mode)))
  (let* ((elph-infoview-lean-hover-markdown-mode 'markdown-ts-view-mode)
         (s (elph-infoview-lean-format-hover
             "```lean\ndef foo : Nat := 1\n```\nText.")))
    (should (equal (substring-no-properties s) "def foo : Nat := 1\nText."))
    (should (eq (get-text-property 0 'face s) 'font-lock-keyword-face))
    (should (eq (get-text-property (string-search "Nat" s) 'face s)
                'font-lock-type-face))))

(ert-deftest elph-infoview-hover-test-gfm ()
  "`gfm-view-mode' renders the markdown when available."
  (skip-unless (elph-infoview-lean--markdown-mode-available-p))
  (elph-hover-test-check-rendered 'gfm-view-mode))

(ert-deftest elph-infoview-hover-test-mode-choice ()
  "`markdown-ts-view-mode' is preferred, then `gfm-view-mode', then none."
  (cl-flet ((choice (ts md setting)
              (cl-letf (((symbol-function
                          'elph-infoview-lean--markdown-ts-available-p)
                         (lambda () ts))
                        ((symbol-function
                          'elph-infoview-lean--markdown-mode-available-p)
                         (lambda () md)))
                (let ((elph-infoview-lean-hover-markdown-mode setting))
                  (elph-infoview-lean--hover-markdown-mode)))))
    (should (eq (choice t t 'auto) 'markdown-ts-view-mode))
    (should (eq (choice nil t 'auto) 'gfm-view-mode))
    (should (null (choice nil nil 'auto)))
    (should (eq (choice t t 'gfm-view-mode) 'gfm-view-mode))
    (should (null (choice t nil 'gfm-view-mode)))
    (should (null (choice nil t 'markdown-ts-view-mode)))
    (should (null (choice t t nil)))
    (should (eq (choice nil nil 'text-mode) 'text-mode))))

(ert-deftest elph-infoview-hover-test-mode-failure ()
  "If the markdown mode fails, the plain rendering is shown."
  (let ((elph-infoview-lean-hover-markdown-mode
         (lambda () (error "Broken mode"))))
    (should (equal (substring-no-properties
                    (elph-infoview-lean-format-hover "```lean\nfoo : Nat\n```\nDoc."))
                   "foo : Nat\nDoc."))))

;;;; The Hover section

(defvar elph-hover-test-view nil
  "The view of the current `elph-hover-test-with-view'.")

(defun elph-hover-test-section ()
  "Return the Hover section of `elph-hover-test-view'."
  (elph-infoview--section-of elph-hover-test-view 'lean-hover))

(defun elph-hover-test-view-text ()
  "Return the visible text of the Hover section of the test view, or nil."
  (with-current-buffer (elph-infoview--view-buffer elph-hover-test-view)
    (when-let* ((region (elph-infoview--region 'lean-hover)))
      (elph-hover-test-visible-text
       (buffer-substring (car region) (cdr region))))))

(defun elph-hover-test-fetch ()
  "Fetch the Hover section of the test view now."
  (elph-infoview--abort (elph-hover-test-section))
  (elph-infoview--fetch elph-hover-test-view (elph-hover-test-section)))

(defmacro elph-hover-test-with-view (&rest body)
  "Run BODY with a pinned view of the Hover section in a test buffer.
Point is on line 3, column 2."
  (declare (indent 0) (debug t))
  `(elph-rpc-test-with-source
     (elph-hover-test-mode)
     (insert "a\nb\ncdef\n")
     (goto-char (point-min))
     (forward-line 2)
     (forward-char 2)
     (let* ((elph-infoview-sources-alist '((elph-hover-test-mode lean-hover)))
            ;; Only hover is requested, unless a test asks for more.
            (elph-infoview-lean-hover-definition nil)
            (elph-hover-test-view (elph-infoview--create-view
                                   " *elph-hover-test-view*" nil)))
       (unwind-protect
           (progn
             (elph-infoview--relocate elph-hover-test-view (current-buffer)
                                      (point))
             (elph-infoview--abort (elph-hover-test-section))
             ,@body)
         (when (buffer-live-p (elph-infoview--view-buffer elph-hover-test-view))
           (kill-buffer (elph-infoview--view-buffer elph-hover-test-view)))))))

(ert-deftest elph-infoview-hover-test-section ()
  "The section requests hover at its location and shows the answer."
  (elph-hover-test-plain
    (elph-hover-test-with-view
      (elph-hover-test-fetch)
      (should (equal (elph-rpc-test-pending-methods) '("textDocument/hover")))
      (should (equal (nth 1 (car elph-rpc-test-pending))
                     '(:textDocument (:uri "file:///test.lean")
                       :position (:line 2 :character 2))))
      (elph-rpc-test-answer "textDocument/hover"
                            (list :contents elph-hover-test-markdown
                                  :range '(:start (:line 2 :character 0)
                                           :end (:line 2 :character 4))))
      (should (equal (elph-hover-test-view-text)
                     (concat "Hover\n"
                             (elph-infoview-lean-format-hover
                              elph-hover-test-markdown)
                             "\n\n")))
      (should (string-search "Applies a function" (elph-hover-test-view-text)))
      ;; Nothing here: the section is hidden.
      (elph-hover-test-fetch)
      (elph-rpc-test-answer "textDocument/hover" nil)
      (should-not (elph-hover-test-view-text))
      (elph-hover-test-fetch)
      (elph-rpc-test-answer "textDocument/hover" '(:contents []))
      (should-not (elph-hover-test-view-text)))))

(ert-deftest elph-infoview-hover-test-error ()
  "A failed request is noted in the header."
  (elph-hover-test-with-view
    (elph-hover-test-fetch)
    (elph-rpc-test-answer "textDocument/hover" nil
                          '(:code -32603 :message "boom"))
    (should (string-prefix-p "Hover  (error: boom)"
                             (elph-hover-test-view-text)))))

(ert-deftest elph-infoview-hover-test-cancel ()
  "A newer request cancels the pending one, whose answer is not shown."
  (elph-hover-test-plain
    (elph-hover-test-with-view
      (elph-hover-test-fetch)
      (let ((stale (car elph-rpc-test-pending)))
        (elph-hover-test-fetch)
        (should (member '(cancel "textDocument/hover") elph-rpc-test-log))
        (should (= 1 (length elph-rpc-test-pending)))
        ;; The stale answer arrives anyway: ignored.
        (funcall (nth 2 stale) '(:contents "stale"))
        (should-not (elph-hover-test-view-text))
        (elph-rpc-test-answer "textDocument/hover" '(:contents "fresh"))
        (should (equal (elph-hover-test-view-text) "Hover\nfresh\n\n"))
        ;; Moving away cancels too, and outdates the answer.
        (elph-hover-test-fetch)
        (let ((left (car elph-rpc-test-pending)))
          (elph-infoview--relocate elph-hover-test-view (current-buffer)
                                   (point-min))
          (funcall (nth 2 left) '(:contents "for the old location"))
          (should-not (string-search "old location"
                                     (elph-hover-test-view-text))))))))

(ert-deftest elph-infoview-hover-test-lsp-request ()
  "DONE is not called after cancellation; the server is told."
  (elph-rpc-test-with-source
    (let* ((answers nil)
           (cancel (elph-rpc-lsp-request "textDocument/hover" #'identity
                                         (lambda (&rest a) (push a answers))))
           (request (car elph-rpc-test-pending)))
      (funcall cancel)
      (should (equal (car elph-rpc-test-log) '(cancel "textDocument/hover")))
      (funcall (nth 2 request) '(:contents "late"))
      (should-not answers)
      ;; Cancelling again, or after the answer, sends nothing.
      (funcall cancel)
      (should (= 1 (cl-count 'cancel elph-rpc-test-log :key #'car)))
      (let ((cancel (elph-rpc-lsp-request "x" '(:a 1)
                                          (lambda (&rest a) (push a answers)))))
        (should (equal (nth 1 (car elph-rpc-test-pending)) '(:a 1)))
        (elph-rpc-test-answer "x" 42)
        (should (equal answers '((ok 42))))
        (funcall cancel)
        (should (= 1 (cl-count 'cancel elph-rpc-test-log :key #'car))))))
  ;; Without a server.
  (with-temp-buffer
    (let ((answers nil))
      (should-not (elph-rpc-lsp-request "x" nil
                                        (lambda (&rest a) (push a answers))))
      (should (equal answers '((error "no language server")))))))

(ert-deftest elph-infoview-hover-test-unsupported ()
  "Without hover support or with the option off, nothing is requested."
  (let* ((fake (cl-find 'elph-rpc-test elph-rpc-transports
                        :key #'elph-rpc-transport-name))
         (elph-rpc-transports
          (list (elph-rpc-make-transport
                 :name 'elph-rpc-test
                 :connection (elph-rpc-transport-connection fake)
                 :live-p (elph-rpc-transport-live-p fake)
                 :position-params (elph-rpc-transport-position-params fake)
                 :request (elph-rpc-transport-request fake)
                 :notify (elph-rpc-transport-notify fake)
                 :supports-p (lambda (_ method)
                               (not (equal method "textDocument/hover")))))))
    (elph-hover-test-with-view
      (should (elph-rpc-lsp-supports-p "textDocument/definition"))
      (should-not (elph-rpc-lsp-supports-p "textDocument/hover"))
      (elph-hover-test-fetch)
      (should-not elph-rpc-test-pending)
      (should-not (elph-hover-test-view-text))))
  (elph-hover-test-with-view
    (let ((elph-infoview-lean-hover nil))
      (elph-hover-test-fetch)
      (should-not elph-rpc-test-pending)
      (should-not (elph-hover-test-view-text)))))

;;;; ElDoc

(defmacro elph-hover-test-with-following (&rest body)
  "Run BODY in a source buffer with a following view, not displayed.
The source buffer is in the selected window, with `elph-infoview-mode'
on (as a variable only).  `view' is bound to the view, `show' and
`hide' to functions that display it in a window and delete that
window."
  (declare (indent 0) (debug t))
  `(let* ((elph-infoview--following nil)
          (elph-infoview--following-shown nil)
          (eldoc-last-message nil)
          (eldoc--last-request-state nil)
          (elph-infoview-sources-alist '((elph-hover-test-mode lean-hover)))
          (source (generate-new-buffer " *elph-hover-test-source*"))
          (view nil)
          (window nil)
          (show (lambda ()
                  (setq window (split-window))
                  (set-window-buffer window (elph-infoview--view-buffer view))
                  (elph-infoview--check-visibility)))
          (hide (lambda ()
                  (delete-window window)
                  (elph-infoview--check-visibility))))
     (ignore show hide)
     (save-window-excursion
       (unwind-protect
           (progn
             (switch-to-buffer source)
             (elph-hover-test-mode)
             (setq-local elph-infoview-mode t)
             (insert "foo bar")
             (setq view (elph-infoview--create-view " *elph-hover-test-following*" t))
             (setf (elph-infoview--view-marker view) (copy-marker 1))
             ,@body)
         (delete-other-windows)
         (when (and view (buffer-live-p (elph-infoview--view-buffer view)))
           (kill-buffer (elph-infoview--view-buffer view)))
         (kill-buffer source)))))

(ert-deftest elph-infoview-hover-test-shown-p ()
  "Hover is shown by the info view while the following view is visible."
  (elph-hover-test-with-following
    (should-not (elph-infoview-lean-hover-shown-p))
    (funcall show)
    (should (elph-infoview-lean-hover-shown-p))
    ;; Not where the mode is off, the view located elsewhere, the
    ;; source not among the buffer's, or the option off.
    (let ((elph-infoview-mode nil))
      (should-not (elph-infoview-lean-hover-shown-p)))
    (let ((elph-infoview-lean-hover nil))
      (should-not (elph-infoview-lean-hover-shown-p)))
    (let ((elph-infoview-sources-alist '((elph-hover-test-mode lean-goal))))
      (should-not (elph-infoview-lean-hover-shown-p)))
    (with-temp-buffer
      (elph-hover-test-mode)
      (setq-local elph-infoview-mode t)
      (should-not (elph-infoview-lean-hover-shown-p)))
    (funcall hide)
    (should-not (elph-infoview-lean-hover-shown-p))
    ;; A pinned view does not count.
    (funcall show)
    (let ((elph-infoview--pinned nil))
      (cl-letf (((symbol-function 'elph-infoview--vacate-slot) #'ignore)
                ((symbol-function 'message) #'ignore))
        (elph-infoview-pin))
      (should (elph-infoview--visible-p view))
      (should-not (elph-infoview-lean-hover-shown-p)))))

(ert-deftest elph-infoview-hover-test-wrapper ()
  "The wrapper calls the client's function only while the view is hidden."
  (elph-hover-test-with-following
    (let ((calls 0) (answers nil) (pending nil))
      (cl-letf (((symbol-function 'elph-infoview-lean--eglot-managed-p)
                 (lambda () t))
                ((symbol-function 'eglot-hover-eldoc-function)
                 (lambda (cb &rest _)
                   (cl-incf calls)
                   (setq pending cb)
                   t)))
        (let ((cb (lambda (&rest a) (push a answers))))
          ;; Hidden: through, with the client's options.
          (should (eq (elph-infoview-lean-eglot-hover-eldoc cb) t))
          (funcall pending "sig\ndoc" :echo 3)
          (should (equal answers '(("sig\ndoc" :echo 3))))
          ;; Visible: nothing asked, no documentation.
          (funcall show)
          (should-not (elph-infoview-lean-eglot-hover-eldoc cb))
          (should (= calls 1))
          ;; Shown while the answer was on its way: dropped.
          (funcall hide)
          (setq answers nil)
          (elph-infoview-lean-eglot-hover-eldoc cb)
          (funcall show)
          (funcall pending "sig\ndoc" :echo 3)
          (should (equal answers '((nil))))
          ;; Hidden again: through again.
          (funcall hide)
          (setq answers nil)
          (elph-infoview-lean-eglot-hover-eldoc cb)
          (funcall pending "sig" :echo 3)
          (should (equal answers '(("sig" :echo 3))))
          (should (= calls 3)))))))

(ert-deftest elph-infoview-hover-test-eldoc-run ()
  "Through ElDoc: hover is among the documentation only while hidden."
  (elph-hover-test-with-following
    (let ((displayed nil))
      (cl-letf (((symbol-function 'elph-infoview-lean--eglot-managed-p)
                 (lambda () t))
                ((symbol-function 'eglot-hover-eldoc-function)
                 (lambda (cb &rest _) (funcall cb "hover") t)))
        (setq-local eldoc-documentation-strategy #'eldoc-documentation-compose)
        (setq-local eldoc-documentation-functions
                    (list (lambda (cb &rest _) (funcall cb "signature") t)
                          #'elph-infoview-lean-eglot-hover-eldoc))
        (setq-local eldoc-display-functions
                    (list (lambda (docs _) (push (mapcar #'car docs) displayed))))
        (cl-flet ((run ()
                    (setq displayed nil)
                    (elph-infoview-lean--eldoc-forget-request)
                    (eldoc-print-current-symbol-info)
                    (car displayed)))
          (should (equal (run) '("signature" "hover")))
          (funcall show)
          (should (equal (run) '("signature")))
          (funcall hide)
          (should (equal (run) '("signature" "hover"))))))))

(ert-deftest elph-infoview-hover-test-sync ()
  "The client's hover function is replaced in place, and put back."
  (with-temp-buffer
    (let ((managed t))
      (cl-letf (((symbol-function 'elph-infoview-lean--eglot-managed-p)
                 (lambda () managed)))
        ;; As Eglot does.
        (dolist (f '(sig eglot-hover-eldoc-function highlight))
          (add-hook 'eldoc-documentation-functions f t t))
        (add-hook 'eldoc-documentation-functions 'flymake -10 t)
        (setq-local elph-infoview-mode t)
        (elph-infoview-lean--sync-hover-eldoc)
        (should (equal eldoc-documentation-functions
                       '(flymake t sig elph-infoview-lean-eglot-hover-eldoc
                                 highlight)))
        ;; Idempotent.
        (elph-infoview-lean--sync-hover-eldoc)
        (should (equal eldoc-documentation-functions
                       '(flymake t sig elph-infoview-lean-eglot-hover-eldoc
                                 highlight)))
        ;; The wrapper keeps Eglot's depth for later additions.
        (add-hook 'eldoc-documentation-functions 'late 50 t)
        (should (equal eldoc-documentation-functions
                       '(flymake t late sig elph-infoview-lean-eglot-hover-eldoc
                                 highlight)))
        (remove-hook 'eldoc-documentation-functions 'late t)
        ;; Eglot adds its function again (say, on reconnection).
        (add-hook 'eldoc-documentation-functions 'eglot-hover-eldoc-function t t)
        (elph-infoview-lean--sync-hover-eldoc)
        (should (equal (cl-count-if (lambda (f)
                                      (memq f '(eglot-hover-eldoc-function
                                                elph-infoview-lean-eglot-hover-eldoc)))
                                    eldoc-documentation-functions)
                       1))
        (should (memq 'elph-infoview-lean-eglot-hover-eldoc
                      eldoc-documentation-functions))
        ;; The mode off: Eglot's function is back.
        (setq-local elph-infoview-mode nil)
        (elph-infoview-lean--sync-hover-eldoc)
        (should (memq 'eglot-hover-eldoc-function eldoc-documentation-functions))
        (should-not (memq 'elph-infoview-lean-eglot-hover-eldoc
                          eldoc-documentation-functions))
        ;; Eglot stops managing: it removes its function, ELPH its wrapper.
        (setq-local elph-infoview-mode t)
        (elph-infoview-lean--sync-hover-eldoc)
        (setq managed nil)
        (remove-hook 'eldoc-documentation-functions 'eglot-hover-eldoc-function t)
        (elph-infoview-lean--sync-hover-eldoc)
        (should (equal eldoc-documentation-functions '(flymake t sig highlight)))))))

(ert-deftest elph-infoview-hover-test-visibility-hook ()
  "Showing, hiding and killing the view run the visibility functions."
  (elph-hover-test-with-following
    (let* ((seen nil)
           (elph-infoview-following-visibility-functions
            (list (lambda (visible) (push visible seen)))))
      (elph-infoview--check-visibility)
      (should-not seen)
      (funcall show)
      (should (equal seen '(t)))
      (elph-infoview--check-visibility)
      (should (equal seen '(t)))
      (funcall hide)
      (should (equal seen '(nil t)))
      (funcall show)
      (kill-buffer (elph-infoview--view-buffer view))
      (should (equal seen '(nil t nil t)))
      (should-not (elph-infoview-following-visible-p)))))

(ert-deftest elph-infoview-hover-test-visibility-eldoc ()
  "When the view appears, ElDoc's message goes; either way it asks again."
  (elph-hover-test-with-following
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

;;; elph-infoview-hover-test.el ends here
