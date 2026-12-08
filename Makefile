EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L . -L test

.PHONY: all compile test clean

all: compile test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile diff-gutter.el

test:
	$(BATCH) -l diff-gutter-test -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
