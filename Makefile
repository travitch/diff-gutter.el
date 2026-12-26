EMACS ?= emacs
GIT ?= git

QUICKSAND_URL ?= https://github.com/travitch/quicksand.el
QUICKSAND_CLONE = .deps/quicksand.el
# Where the quicksand package is; by default, a clone made when needed.
QUICKSAND ?= $(QUICKSAND_CLONE)

BATCH = $(EMACS) -Q --batch -L . -L test -L $(QUICKSAND)

.PHONY: all deps update-deps compile test clean distclean

all: compile test

deps: | $(QUICKSAND)

$(QUICKSAND_CLONE):
	$(GIT) clone --quiet --depth 1 $(QUICKSAND_URL) $@

update-deps: | $(QUICKSAND_CLONE)
	$(GIT) -C $(QUICKSAND_CLONE) pull --quiet --ff-only

compile: | $(QUICKSAND)
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile diff-gutter.el

test: | $(QUICKSAND)
	$(BATCH) -l diff-gutter-test -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc

distclean: clean
	rm -rf .deps
