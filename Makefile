# Run "make test" to run the end-to-end suite, "make compile" to
# byte-compile the package with warnings treated as errors.
# Override EMACS, ELFEED_DIR and COMPAT_DIR to test another setup:
#   make test ELFEED_DIR=/path/to/elfeed COMPAT_DIR=/path/to/compat

EMACS      ?= emacs
ELPA       ?= $(HOME)/.emacs.d/elpa
ELFEED_DIR ?= $(ELPA)/elfeed
COMPAT_DIR ?= $(firstword $(wildcard $(ELPA)/compat-*[0-9]))

BATCH = $(EMACS) -Q --batch -L . -L $(ELFEED_DIR) -L $(COMPAT_DIR) \
	--eval '(setq load-prefer-newer t)'

.PHONY: check test compile clean

check: compile test

test:
	$(BATCH) -l test/elfeed-calm-test.el -f ert-run-tests-batch-and-exit

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile elfeed-calm.el

clean:
	rm -f *.elc test/*.elc
