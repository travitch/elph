;;; nael-input-test.el --- Tests of the Quail input method  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The input method "Nael" of `nael-input', driven by keystrokes as
;; the command loop would read them, its agreement with the upstream
;; abbreviations that its rules are generated from, and its help.

;;; Code:

(require 'nael-test-helper
         (expand-file-name "nael-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'quail)
(require 'nael-input)

(defun nael-input-test-type (keys)
  "Type KEYS through the input method \"Nael\" in a fresh buffer.
Return the buffer text with a `|' inserted at point.

The command loop does not apply input methods in batch mode, so this
does its part: each key goes through `input-method-function', and the
events it returns are executed in order, before the keys that the input
method put back in `unread-command-events'."
  (with-temp-buffer
    (let ((window (selected-window))
          (old (window-buffer)))
      (unwind-protect
          (progn
            (set-window-buffer window (current-buffer))
            (set-input-method "Nael")
            (setq unread-command-events (listify-key-sequence keys))
            (while unread-command-events
              (let ((key (pop unread-command-events)))
                (when (eq (car-safe key) 'no-record)
                  (setq key (cdr key)))
                (dolist (event (funcall input-method-function key))
                  (if (characterp event)
                      (let ((last-command-event event))
                        (self-insert-command 1))
                    (quail-advice event)))))
            (insert "|")
            (buffer-substring-no-properties (point-min) (point-max)))
        (set-window-buffer window old)))))

(ert-deftest nael-input-test-singleton ()
  "An abbreviation is translated once the next key cannot continue it."
  (should (equal (nael-input-test-type "\\alpha ") "α |"))
  (should (equal (nael-input-test-type "\\to x") "→ x|"))
  (should (equal (nael-input-test-type "\\a+") "α+|")))

(ert-deftest nael-input-test-multiple-characters ()
  "A translation of several characters is inserted whole."
  (should (equal (nael-input-test-type "\\-1 ") "⁻¹ |"))
  (should (equal (nael-input-test-type "\\- ") "⁻¹ |")))

(ert-deftest nael-input-test-adjacent ()
  "An abbreviation ending at a backslash leaves the next one intact."
  (should (equal (nael-input-test-type "\\.\\. ") "·· |")))

(ert-deftest nael-input-test-backslash ()
  "Two backslashes insert one, which is not translated further."
  (should (equal (nael-input-test-type "\\\\alpha") "\\alpha|")))

(ert-deftest nael-input-test-unknown ()
  "Keys that no abbreviation starts with are inserted as typed."
  (should (equal (nael-input-test-type "\\zzz ") "\\zzz |")))

(ert-deftest nael-input-test-skeleton ()
  "A two-sided abbreviation leaves point between its sides."
  (should (equal (nael-input-test-type "\\<>x") "⟨x|⟩"))
  (should (equal (nael-input-test-type "\\nnnorm") "‖|‖₊"))
  (should (equal (nael-input-test-type "\\f<<>>a") "«a|»")))

(ert-deftest nael-input-test-find-key ()
  "The keys that type a character can be looked up, as by `describe-char'."
  (with-temp-buffer
    (set-input-method "Nael")
    (let ((keys (quail-find-key ?α)))
      (should (consp keys))
      (should (member "\\a" keys))
      (should (member "\\alpha" keys)))))

(defun nael-input-test-expansion (key)
  "Return the translation of KEY by \"Nael\" as inserted, with a `|' for point."
  (let ((def (car (quail-lookup-key key))))
    (cond
     ((integerp def) (concat (char-to-string def) "|"))
     ((and (consp def) (vectorp (cdr def)))
      (pcase-let ((`(,before . ,after)
                   (nael-input--split (aref (cdr def) (caar def)))))
        (concat before "|" after)))
     (t def))))

(defconst nael-input-test-json
  (expand-file-name
   "../vendor/vscode-lean4/lean4-unicode-input/src/abbreviations.json"
   nael-test-directory)
  "Abbreviations that `nael-input-rules.el' is generated from.")

(ert-deftest nael-input-test-agrees-with-upstream ()
  "Every upstream abbreviation is a key of \"Nael\", with its expansion.
This fails when `nael-input-rules.el' is out of date with the
submodule `vendor/vscode-lean4': run `build.el input-method'."
  (skip-unless (file-exists-p nael-input-test-json))
  (with-temp-buffer
    (set-input-method "Nael")
    (let ((json (with-temp-buffer
                  (insert-file-contents nael-input-test-json)
                  (goto-char (point-min))
                  (let ((json-key-type 'string))
                    (json-read))))
          mismatches)
      (pcase-dolist (`(,abbrev . ,expansion) json)
        (unless (string-search " " abbrev)
          (let ((want (if (string-search "$CURSOR" expansion)
                          (string-replace "$CURSOR" "|" expansion)
                        (concat expansion "|")))
                (got (nael-input-test-expansion (concat "\\" abbrev))))
            (unless (equal want got)
              (push (list abbrev want got) mismatches)))))
      (should-not mismatches)
      (should (= (length (nael-input-translations))
                 (seq-count (lambda (pair)
                              (not (string-search " " (car pair))))
                            json))))))

(ert-deftest nael-input-test-keys ()
  "Keys are found for a translation, either of its sides, or none."
  (let ((keys (mapcar #'car (nael-input-keys "α"))))
    (should (equal (car keys) "\\a"))
    (should (member "\\alpha" keys)))
  (should (assoc "\\-" (nael-input-keys "⁻¹")))
  (dolist (query '("⟨⟩" "⟨" "⟩"))
    (let ((pair (assoc "\\<>" (nael-input-keys query))))
      (should pair)
      (should (equal (cdr pair) "⟨⟩"))
      (should (eq (get-text-property 1 'face (cdr pair))
                  'nael-input-help-point))))
  (should-not (nael-input-keys "q")))

(ert-deftest nael-input-test-help ()
  "The help echoes the keys of the character at point or the region."
  (with-temp-buffer
    (insert "xα⁻¹")
    (goto-char 2)
    (should (string-match-p "^\\\\a +types α$" (nael-input-help)))
    (goto-char 1)
    (should (string-match-p "No key" (nael-input-help)))
    (let ((transient-mark-mode t))
      (set-mark 3)
      (goto-char 5)
      (should (string-match-p "^\\\\- +types ⁻¹$" (nael-input-help))))))

(ert-deftest nael-input-test-prepare ()
  "`nael-mode' activates its input method, unless told otherwise."
  (require 'nael)
  (with-temp-buffer
    (nael-prepare-input)
    (should (equal current-input-method "Nael"))
    (should (equal default-input-method "Nael")))
  (with-temp-buffer
    (let ((nael-input-method-activate nil))
      (nael-prepare-input))
    (should-not current-input-method)
    (should (equal default-input-method "Nael")))
  (with-temp-buffer
    (let ((nael-input-method nil))
      (nael-prepare-input))
    (should-not current-input-method)
    (should-not (local-variable-p 'default-input-method))))

;;;; Completion via Cape:

(defmacro nael-input-test-with-cape (&rest body)
  "Run BODY in a fresh buffer set up by `nael-input-cape-setup'.
Skip unless Cape is installed."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (locate-library "cape-char"))
     (with-temp-buffer
       (add-hook 'completion-at-point-functions #'ignore nil t)
       (nael-input-cape-setup)
       ,@body)))

(defun nael-input-test-complete (text name)
  "Insert TEXT, then complete it to NAME as a CAPF's caller would.
Return the buffer text with a `|' inserted at point."
  (insert text)
  (pcase-let* ((`(,beg ,end ,table . ,props) (cape-nael)))
    (should (equal (buffer-substring beg end)
                   (substring text (- (length text) (- end beg)))))
    (should (test-completion name table))
    (delete-region beg end)
    (insert name)
    (funcall (plist-get props :exit-function) name 'finished))
  (insert "|")
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest nael-input-test-cape-setup ()
  "`cape-nael' completes ahead of the buffer's other CAPFs."
  (nael-input-test-with-cape
    (should (eq (car completion-at-point-functions) 'cape-nael))
    (should (memq #'ignore completion-at-point-functions))
    (should-not current-input-method)))

(ert-deftest nael-input-test-cape-complete ()
  "Completing an abbreviation inserts its translation."
  (nael-input-test-with-cape
    (should (equal (nael-input-test-complete "x \\alp" "\\alpha")
                   "x α|"))))

(ert-deftest nael-input-test-cape-skeleton ()
  "Completing a two-sided abbreviation leaves point between its sides."
  (nael-input-test-with-cape
    (should (equal (nael-input-test-complete "\\<" "\\<>") "⟨|⟩"))
    (should-not (text-properties-at (point-min)))))

(ert-deftest nael-input-test-cape-elsewhere ()
  "Without a backslash before point, `cape-nael' leaves completion be."
  (nael-input-test-with-cape
    (insert "alpha")
    (should-not (cape-nael))))

;;; nael-input-test.el ends here
