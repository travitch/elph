EASK ?= eask
EMACS ?= emacs

TESTS := $(wildcard test/*-test.el)

# Run build.el as an Emacs script; arguments name the build targets.
BUILD := $(EMACS) -x build.el

.PHONY: test autoloads compile info

test:
	$(EASK) test ert $(TESTS)

autoloads:
	$(BUILD) autoloads

compile:
	$(EASK) install-deps --dev
	$(EASK) compile

info:
	$(BUILD) info
