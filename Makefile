EASK ?= eask

TESTS := $(wildcard test/*-test.el)

.PHONY: test

test:
	$(EASK) test ert $(TESTS)
