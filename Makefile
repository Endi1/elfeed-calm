# Run "make test" to run the end-to-end suite, "make compile" to
# byte-compile the package with warnings treated as errors.  The tests
# also need evil; the package is compiled without it.
# Override EMACS, ELFEED_DIR, COMPAT_DIR and EVIL_DIR to test another setup:
#   make test ELFEED_DIR=/path/to/elfeed COMPAT_DIR=/path/to/compat EVIL_DIR=/path/to/evil

EMACS      ?= emacs
ELPA       ?= $(HOME)/.emacs.d/elpa
ELFEED_DIR ?= $(ELPA)/elfeed
COMPAT_DIR ?= $(firstword $(wildcard $(ELPA)/compat-*[0-9]))
EVIL_DIR   ?= $(or $(firstword $(wildcard $(ELPA)/evil-[0-9]*[0-9])),$(ELPA)/evil)

BATCH = $(EMACS) -Q --batch -L . -L $(ELFEED_DIR) -L $(COMPAT_DIR) \
	--eval '(setq load-prefer-newer t)'

.PHONY: check test compile secrets clean

check: compile test

test:
	$(BATCH) -L $(EVIL_DIR) -l test/elfeed-calm-test.el -f ert-run-tests-batch-and-exit

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile elfeed-calm.el

secrets:
	gitleaks git . -v --redact

clean:
	rm -f *.elc test/*.elc
