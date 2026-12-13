EMACS ?= emacs

.PHONY: test compile check clean

test:
	$(EMACS) -Q --batch -L . -l test/wlf-ng-test.el -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile wlf-ng.el
	rm -f wlf-ng.elc

check: compile test

clean:
	rm -f *.elc test/*.elc
