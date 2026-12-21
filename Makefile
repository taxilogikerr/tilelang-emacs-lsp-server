EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .
ELS = tilelang-mode.el tilelang-lsp.el tilelang-debug.el

.PHONY: all compile test checkdoc clean

all: compile test

compile:
	$(BATCH) --eval '(setq load-prefer-newer t byte-compile-error-on-warn t)' -f batch-byte-compile $(ELS)

test:
	$(BATCH) -L test -l tilelang-test -f ert-run-tests-batch-and-exit

checkdoc:
	$(BATCH) --eval '(dolist (f (quote ($(patsubst %,"%",$(ELS))))) (checkdoc-file f))'

clean:
	rm -f *.elc test/*.elc
