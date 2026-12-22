EMACS ?= emacs
# Before Emacs 30, this needs to have -L and the directory of compat.
LOAD_PATH ?=
ELS = eprof-flamegraph.el eprof-profile.el eprof.el eprof-export.el eprof-emacs.el \
	eprof-demo.el eprof-emacs-demo.el \
	eprof-folded.el eprof-perf.el eprof-import.el eprof-firefox.el \
	eprof-speedscope.el eprof-chrome.el eprof-file.el
ELCS = $(ELS:.el=.elc)

all: compile

compile: $(ELCS)

%.elc: %.el
	$(EMACS) -Q --batch -L . $(LOAD_PATH) --eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $<

eprof.elc: eprof-flamegraph.elc eprof-profile.elc

check: compile
	$(EMACS) -Q --batch -L . $(LOAD_PATH) -L test -l eprof-tests -l eprof-emacs-tests \
		-l eprof-folded-tests -l eprof-perf-tests -l eprof-firefox-tests \
		-l eprof-speedscope-tests -l eprof-chrome-tests \
		-l eprof-file-tests \
		-f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
	rm -rf _site _shots

# The web page, in _site.  It needs xvfb, ffmpeg and makeinfo.
XVFB = xvfb-run -a -s "-screen 0 2400x1600x24 -dpi 96"

site: compile
	rm -rf _site _shots
	mkdir -p _site/images _shots
	cp site/index.html site/style.css _site
	SHOTS=$(CURDIR)/_shots $(XVFB) $(EMACS) -Q -L . $(LOAD_PATH) -l site/shots.el
	cp _shots/*.png _site/images
	ffmpeg -v error -y -f concat -i _shots/timeline/frames.txt \
		-vf "fps=20,scale=trunc(iw/2)*2:trunc(ih/2)*2" -c:v libx264 \
		-crf 20 -preset slow -pix_fmt yuv420p -movflags +faststart \
		_site/images/timeline.mp4
	makeinfo --html --no-split -o _site/manual.html eprof.texi

# Record demo/eprof-demo.eprof again.  It needs an SBCL whose sb-sprof
# records markers and the heap in use, and SLIME's directory.
SBCL ?= sbcl
SLIME ?= ../slime
demo: compile
	SLIME=$(abspath $(SLIME)) OUT=$(CURDIR)/demo/eprof-demo.sexp \
		$(SBCL) --noinform --disable-debugger --no-sysinit --no-userinit \
		--load demo/record-demo.lisp --quit </dev/null
	PROFILE=demo/eprof-demo.sexp OUT=demo/eprof-demo.eprof \
		$(EMACS) -Q --batch -L . $(LOAD_PATH) -l demo/record-demo.el
	rm demo/eprof-demo.sexp

.PHONY: all compile check clean site demo

eprof-emacs-demo.elc: eprof-emacs.elc

eprof-demo.elc eprof-export.elc eprof-import.elc: eprof.elc

eprof-firefox.elc eprof-file.elc: eprof-export.elc

eprof-emacs.elc eprof-folded.elc eprof-perf.elc eprof-firefox.elc \
eprof-speedscope.elc eprof-chrome.elc eprof-file.elc: eprof-import.elc

eprof-demo.elc: eprof-file.elc
