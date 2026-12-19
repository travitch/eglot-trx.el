EASK ?= eask

UNIT_TESTS = $(wildcard test/*-test.el)

.PHONY: all deps compile test test-integration lint checkdoc package-lint clean

all: compile lint test

# Installs package-lint (a development dependency) into .eask/.
deps:
	$(EASK) install-deps --dev

compile:
	$(EASK) compile --strict

test: compile
	$(EASK) test ert $(UNIT_TESTS)

# Runs against a real ty language server; skipped if ty is missing.
test-integration: compile
	$(EASK) test ert test/eglot-trx-integration.el

lint: checkdoc package-lint

checkdoc:
	$(EASK) lint checkdoc --strict

package-lint:
	$(EASK) lint package

clean:
	$(EASK) clean elc
	rm -f test/*.elc
