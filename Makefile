EMACS ?= emacs
ELS = eprof-flamegraph.el eprof.el eprof-emacs.el eprof-demo.el eprof-emacs-demo.el \
	eprof-folded.el eprof-perf.el eprof-import.el eprof-firefox.el \
	eprof-speedscope.el eprof-chrome.el
ELCS = $(ELS:.el=.elc)

all: compile

compile: $(ELCS)

%.elc: %.el
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $<

eprof.elc: eprof-flamegraph.elc

check: compile
	$(EMACS) -Q --batch -L . -L test -l eprof-tests -l eprof-emacs-tests \
		-l eprof-folded-tests -l eprof-perf-tests -l eprof-firefox-tests \
		-l eprof-speedscope-tests -l eprof-chrome-tests \
		-f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc

.PHONY: all compile check clean

eprof-emacs.elc: eprof.elc

eprof-emacs-demo.elc: eprof-emacs.elc

eprof-demo.elc eprof-folded.elc eprof-perf.elc eprof-import.elc: eprof.elc

eprof-firefox.elc eprof-speedscope.elc eprof-chrome.elc: eprof-import.elc
