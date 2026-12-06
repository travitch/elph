;; -*- mode: eask; lexical-binding: t -*-

;; Development setup for the `nael' package.  `nael-lsp' is not
;; covered: it depends on `lsp-mode', which the tests do not need.
;;
;;   eask test ert test/*-test.el    run the tests
;;   eask run script test            the same

(package "nael"
         "0.9.0"
         "Major mode for Lean")

(website-url "https://codeberg.org/mekeor/nael")
(keywords "languages")

(package-file "nael/nael.el")

(files "nael/*.el")

(script "test" "eask test ert test/*-test.el")

(depends-on "emacs" "31.1")
