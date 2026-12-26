EASK ?= eask

UNIT_TESTS = $(wildcard test/*-test.el)
INTEGRATION_TESTS = $(wildcard test/*-integration.el)

.PHONY: all deps quicksand compile test test-integration test-integration-sandbox lint checkdoc package-lint clean

all: compile lint test

# Installs quicksand (from GitHub) and package-lint (a
# development dependency) into .eask/.
deps:
	$(EASK) install-deps --dev

# Installs quicksand again, to pick up new commits on GitHub.
quicksand:
	rm -rf .eask/*/elpa/quicksand-*
	$(EASK) install-deps

compile:
	$(EASK) compile --strict

test: compile
	$(EASK) test ert $(UNIT_TESTS)

# Runs against real language servers (ty, zuban, rust-analyzer, jdtls,
# TypeScript 7's tsc --lsp, clangd, gopls and stratalsp); tests for a server that is
# not installed are skipped.  Servers are found on PATH, or in
# $EGLOT_TRX_TY, $EGLOT_TRX_ZUBAN, $EGLOT_TRX_RUST_ANALYZER, $EGLOT_TRX_JDTLS,
# $EGLOT_TRX_TSC, $EGLOT_TRX_CLANGD, $EGLOT_TRX_GOPLS and
# $EGLOT_TRX_STRATALSP.
test-integration: compile
	$(EASK) test ert $(INTEGRATION_TESTS)

# The same, with the servers in the sandbox.
test-integration-sandbox: compile
	$(EASK) test ert test/eglot-trx-sandbox-on.el $(INTEGRATION_TESTS)

lint: checkdoc package-lint

checkdoc:
	$(EASK) lint checkdoc --strict

package-lint:
	$(EASK) lint package

clean:
	$(EASK) clean elc
	rm -f test/*.elc
