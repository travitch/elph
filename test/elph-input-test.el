;;; elph-input-test.el --- Tests of the Quail input method  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; The input method "ELPH" of `elph-input', driven by keystrokes as
;; the command loop would read them, its agreement with the upstream
;; abbreviations that its rules are generated from, and its help.

;;; Code:

(require 'elph-test-helper
         (expand-file-name "elph-test-helper"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'cl-lib)
(require 'quail)
(require 'elph-input)

(defun elph-input-test-type (keys)
  "Type KEYS through the input method \"ELPH\" in a fresh buffer.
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
            (set-input-method "ELPH")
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

(ert-deftest elph-input-test-singleton ()
  "An abbreviation is translated once the next key cannot continue it."
  (should (equal (elph-input-test-type "\\alpha ") "α |"))
  (should (equal (elph-input-test-type "\\to x") "→ x|"))
  (should (equal (elph-input-test-type "\\a+") "α+|")))

(ert-deftest elph-input-test-multiple-characters ()
  "A translation of several characters is inserted whole."
  (should (equal (elph-input-test-type "\\-1 ") "⁻¹ |"))
  (should (equal (elph-input-test-type "\\- ") "⁻¹ |")))

(ert-deftest elph-input-test-adjacent ()
  "An abbreviation ending at a backslash leaves the next one intact."
  (should (equal (elph-input-test-type "\\.\\. ") "·· |")))

(ert-deftest elph-input-test-backslash ()
  "Two backslashes insert one, which is not translated further."
  (should (equal (elph-input-test-type "\\\\alpha") "\\alpha|")))

(ert-deftest elph-input-test-unknown ()
  "Keys that no abbreviation starts with are inserted as typed."
  (should (equal (elph-input-test-type "\\zzz ") "\\zzz |")))

(ert-deftest elph-input-test-skeleton ()
  "A two-sided abbreviation leaves point between its sides."
  (should (equal (elph-input-test-type "\\<>x") "⟨x|⟩"))
  (should (equal (elph-input-test-type "\\nnnorm") "‖|‖₊"))
  (should (equal (elph-input-test-type "\\f<<>>a") "«a|»")))

(ert-deftest elph-input-test-find-key ()
  "The keys that type a character can be looked up, as by `describe-char'."
  (with-temp-buffer
    (set-input-method "ELPH")
    (let ((keys (quail-find-key ?α)))
      (should (consp keys))
      (should (member "\\a" keys))
      (should (member "\\alpha" keys)))))

(defun elph-input-test-expansion (key)
  "Return the translation of KEY by \"ELPH\" as inserted, with a `|' for point."
  (let ((def (car (quail-lookup-key key))))
    (cond
     ((integerp def) (concat (char-to-string def) "|"))
     ((and (consp def) (vectorp (cdr def)))
      (pcase-let ((`(,before . ,after)
                   (elph-input--split (aref (cdr def) (caar def)))))
        (concat before "|" after)))
     (t def))))

(defconst elph-input-test-json
  (expand-file-name
   "../vendor/vscode-lean4/lean4-unicode-input/src/abbreviations.json"
   elph-test-directory)
  "Abbreviations that `elph-input-rules.el' is generated from.")

(ert-deftest elph-input-test-agrees-with-upstream ()
  "Every upstream abbreviation is a key of \"ELPH\", with its expansion.
This fails when `elph-input-rules.el' is out of date with the
submodule `vendor/vscode-lean4': run `build.el input-method'."
  (skip-unless (file-exists-p elph-input-test-json))
  (with-temp-buffer
    (set-input-method "ELPH")
    (let ((json (with-temp-buffer
                  (insert-file-contents elph-input-test-json)
                  (goto-char (point-min))
                  (let ((json-key-type 'string))
                    (json-read))))
          mismatches)
      (pcase-dolist (`(,abbrev . ,expansion) json)
        (unless (string-search " " abbrev)
          (let ((want (if (string-search "$CURSOR" expansion)
                          (string-replace "$CURSOR" "|" expansion)
                        (concat expansion "|")))
                (got (elph-input-test-expansion (concat "\\" abbrev))))
            (unless (equal want got)
              (push (list abbrev want got) mismatches)))))
      (should-not mismatches)
      (should (= (length (elph-input-translations))
                 (seq-count (lambda (pair)
                              (not (string-search " " (car pair))))
                            json))))))

(ert-deftest elph-input-test-keys ()
  "Keys are found for a translation, either of its sides, or none."
  (let ((keys (mapcar #'car (elph-input-keys "α"))))
    (should (equal (car keys) "\\a"))
    (should (member "\\alpha" keys)))
  (should (assoc "\\-" (elph-input-keys "⁻¹")))
  (dolist (query '("⟨⟩" "⟨" "⟩"))
    (let ((pair (assoc "\\<>" (elph-input-keys query))))
      (should pair)
      (should (equal (cdr pair) "⟨⟩"))
      (should (eq (get-text-property 1 'face (cdr pair))
                  'elph-input-help-point))))
  (should-not (elph-input-keys "q")))

(ert-deftest elph-input-test-help ()
  "The help echoes the keys of the character at point or the region."
  (with-temp-buffer
    (insert "xα⁻¹")
    (goto-char 2)
    (should (string-match-p "^\\\\a +types α$" (elph-input-help)))
    (goto-char 1)
    (should (string-match-p "No key" (elph-input-help)))
    (let ((transient-mark-mode t))
      (set-mark 3)
      (goto-char 5)
      (should (string-match-p "^\\\\- +types ⁻¹$" (elph-input-help))))))

(ert-deftest elph-input-test-prepare ()
  "`elph-mode' activates its input method, unless told otherwise."
  (require 'elph)
  (with-temp-buffer
    (elph-prepare-input)
    (should (equal current-input-method "ELPH"))
    (should (equal default-input-method "ELPH")))
  (with-temp-buffer
    (let ((elph-input-method-activate nil))
      (elph-prepare-input))
    (should-not current-input-method)
    (should (equal default-input-method "ELPH")))
  (with-temp-buffer
    (let ((elph-input-method nil))
      (elph-prepare-input))
    (should-not current-input-method)
    (should-not (local-variable-p 'default-input-method))))

;;;; Completion via Cape:

(defmacro elph-input-test-with-cape (&rest body)
  "Run BODY in a fresh buffer set up by `elph-input-cape-setup'.
Skip unless Cape is installed."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (locate-library "cape-char"))
     (with-temp-buffer
       (add-hook 'completion-at-point-functions #'ignore nil t)
       (elph-input-cape-setup)
       ,@body)))

(defun elph-input-test-complete (text name)
  "Insert TEXT, then complete it to NAME as a CAPF's caller would.
Return the buffer text with a `|' inserted at point."
  (insert text)
  (pcase-let* ((`(,beg ,end ,table . ,props) (cape-elph)))
    (should (equal (buffer-substring beg end)
                   (substring text (- (length text) (- end beg)))))
    (should (test-completion name table))
    (delete-region beg end)
    (insert name)
    (funcall (plist-get props :exit-function) name 'finished))
  (insert "|")
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest elph-input-test-cape-setup ()
  "`cape-elph' completes ahead of the buffer's other CAPFs."
  (elph-input-test-with-cape
    (should (eq (car completion-at-point-functions) 'cape-elph))
    (should (memq #'ignore completion-at-point-functions))
    (should-not current-input-method)))

(ert-deftest elph-input-test-cape-complete ()
  "Completing an abbreviation inserts its translation."
  (elph-input-test-with-cape
    (should (equal (elph-input-test-complete "x \\alp" "\\alpha")
                   "x α|"))))

(ert-deftest elph-input-test-cape-skeleton ()
  "Completing a two-sided abbreviation leaves point between its sides."
  (elph-input-test-with-cape
    (should (equal (elph-input-test-complete "\\<" "\\<>") "⟨|⟩"))
    (should-not (text-properties-at (point-min)))))

(ert-deftest elph-input-test-cape-elsewhere ()
  "Without a backslash before point, `cape-elph' leaves completion be."
  (elph-input-test-with-cape
    (insert "alpha")
    (should-not (cape-elph))))

;;; elph-input-test.el ends here
