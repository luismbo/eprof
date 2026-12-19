# eprof

Views of statistical profiles in Emacs, modeled on the
[Firefox Profiler](https://profiler.firefox.com) and
[speedscope](https://www.speedscope.app).  See
[its page](https://luismbo.github.io/eprof/) for more pictures and the
manual.

![A stack chart of one thread, under a timeline of three](https://luismbo.github.io/eprof/images/stack-chart.png)

It has:

- a call tree, top-down or inverted;
- a flame graph;
- a function list, with the callers and callees of a function;
- a stack chart, a timeline of one thread's calls;
- a timeline of each thread's CPU usage, to select time ranges;
- a chart and a table of markers, such as garbage collections.

Transforms (focus, merge, drop, collapse), filters, searches and time
ranges apply to every view at once.  Profiles can be saved, with what the
views show, and opened in the Firefox Profiler or speedscope.

eprof does not profile programs: it shows the profiles that profilers
make.  For now, they come from:

- Emacs's native profiler;
- Firefox, samply and others, from files saved by the Firefox Profiler;
- Chrome and Node.js, from `.cpuprofile` and `.heapprofile` files, and
  traces in the Trace Event Format, which other programs write too;
- py-spy, rbspy and others, from files in speedscope's format;
- Linux's `perf`, from the output of `perf script`;
- files of folded stacks, which `flamegraph.pl` and similar tools read,
  and many profilers write;
- Common Lisp, through SLIME's `slime-sprof` contrib, which fetches the
  profiles of SBCL's `sb-sprof`.

It needs Emacs 27.1 or later and, before Emacs 30.1, the `compat` package
from GNU ELPA.  Flame graphs and stack charts are drawn by an adapted copy of
[emacs-flamegraph](https://github.com/dgutov/emacs-flamegraph), in
`eprof-flamegraph.el`.

## Using it

`M-x eprof-demo` is a quick way to try it: it shows a recorded profile of a
Common Lisp program with several threads, which has something for every
view.  `M-x eprof-emacs-demo` profiles an Emacs Lisp program that does the
same work with slow idioms and with fast ones.

After `M-x profiler-start` and `M-x profiler-stop`, `M-x
eprof-profiler-report` shows a profile of Emacs.  `M-x eprof-find-file`
opens a profile saved with `eprof-export` or by Emacs's profiler or the
Firefox Profiler, the output of `perf script`, or any of the others above.
In the views, `?` shows a menu of the commands, `1` to `6`
switch views, and `0` shows or hides the timeline.
The manual, `eprof.texi`, describes them all.

## For programs that make profiles

Any program can write profiles as `.eprof` files, which are lists that are
easy to write from Lisp, with a summary that can be read as text.  See "File
format" in the manual, and `demo/write-eprof.lisp` for an example.

To show profiles from Emacs directly, a profile is a plist, described by `eprof-parse-profile`, shown by
`eprof-show`.  Its backend, an object with methods for the
`eprof-backend-` generic functions, shows the sources of functions,
fetches the profile again, and so on.  See "Writing a backend" in the
manual.

## Development

`make check` runs the tests, and `make` compiles.  Before Emacs 30, say
where `compat` is: `make check LOAD_PATH="-L ~/src/compat"`.  GitHub Actions
runs the tests on several versions, from Emacs 27.1 to its development
version.

`make site` builds the web page in `_site`, with its screenshots, which are
not kept in git.  It needs Emacs with graphics, `xvfb-run`, `ffmpeg` and
`makeinfo`.

eprof is free software, under the GNU General Public License, version 3
or later: see `LICENSE`.
