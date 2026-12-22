;;; eprof.el --- Views of statistical profiles -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Luís Oliveira

;; Author: Luís Oliveira
;; Version: 0.1
;; Package-Requires: ((emacs "27.1") (compat "30.1"))
;; Keywords: tools, lisp
;; URL: https://github.com/luismbo/eprof

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Views of statistical profiles, modeled on the Firefox Profiler and
;; speedscope: a call tree, a flame graph, a function list with the
;; callers and callees of a function, a stack chart, a timeline of each
;; thread's CPU usage, and charts and tables of markers, such as garbage
;; collections.  Transforms (focus, merge, drop, collapse), filters,
;; searches and time ranges apply to every view at once.
;;
;; Profiles come from elsewhere: from a Lisp, through SLIME's
;; slime-sprof contrib, from Emacs's native profiler (see
;; `eprof-profiler-report'), or from files.  A program that makes
;; profiles calls `eprof-show' with one, made by `eprof-parse-profile'
;; from a plist, and a backend (see `eprof-backend') that knows how to
;; show the sources of its functions, fetch it again, and so on.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'compat)
(require 'hl-line)
(require 'subr-x)
(require 'url-util)

;;;; Overview
;;;
;;; These views are modeled on the Firefox Profiler (call tree, flame
;;; graph, call tree transforms and the stack filter) and on
;;; speedscope's sandwich view (function list).  They work from every
;;; sampled stack, which the profile holds (see `eprof-parse-profile').
;;; Trees, transforms and filters are computed here, as needed.
;;;
;;; The data flow is:
;;;
;;;   samples --(thread, hidden frames, transforms, filter)--> stacks
;;;     --> call tree (top-down or inverted), flame graph, or
;;;         function table plus callers and callees of one function
;;;
;;; Each profile is shown in one buffer, whose view changes in place,
;;; plus the callers and callees of a function, on demand.  Those buffers
;;; share the profile's state (`eprof--state'): a transform pushed
;;; in one is reflected in the others, as in the Firefox Profiler.
;;; Profiles loaded from files have buffers of their own.
;;;
;;; Flame graphs and stack charts are drawn by eprof-flamegraph.el,
;;; a copy of emacs-flamegraph's flamegraph.el with its definitions
;;; renamed.
;;;
;;; TODO: Use the flamegraph package from NonGNU ELPA instead of the
;;; copy, once it has the extension API this file needs (proposed to
;;; emacs-flamegraph): `flamegraph-show', with its :orientation,
;;; :sort, :color-function, :describe-function and :find-source-function
;;; arguments, and `flamegraph-node-at-point'.  That means renaming
;;; `eprof-flamegraph-' back to `flamegraph-' here, and changing
;;; the `require' of it.

(require 'eprof-flamegraph)

(defgroup eprof nil
  "Views of statistical profiles."
  :prefix "eprof-"
  :group 'tools)

(defcustom eprof-breadcrumb-name-width 30
  "Longest function name in a breadcrumb.
Longer names are shortened by eliding their middle."
  :type 'integer
  :group 'eprof)

(defun eprof--set-and-refresh (symbol value)
  "Set SYMBOL to VALUE and redisplay the profile views.
This is the :set function of the options that change how they look."
  (set-default symbol value)
  (when (fboundp 'eprof--refresh-all)
    (eprof--refresh-all t)))

(defcustom eprof-downcase-names nil
  "Whether to show the names of Lisp functions in lower case.
This is for profiles of Common Lisp, whose names are in upper case: see
`eprof-profile-case-folded'.  Symbols between bars and strings in names
keep their case, unless the string is all in upper case, as do the names
of foreign functions."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-flame-graph-orientation 'bottom-up
  "How the flame graph is drawn.
`bottom-up' puts the outermost frame on the bottom row, as classic flame
graphs do; `top-down' puts it on the top row, as the Firefox Profiler
does (an icicle graph).  In the function list, callers always grow
upward and callees downward from the selected function."
  :type '(choice (const :tag "Bottom-up (flames)" bottom-up)
                 (const :tag "Top-down (icicle)" top-down))
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-highlight-line t
  "Whether to highlight the line at point in call trees and the function
table, to make it easier to read the numbers of a deeply nested node."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-stripes t
  "Whether to draw every other line of call trees and the function table
with a different background, from face `eprof-stripe-face'.
If that face has no background, and the terminal does not tell Emacs
its colors, there are stripes only if `frame-background-mode' is set
or the terminal says whether its background is dark."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-search-reveal-limit 500
  "How many matching call tree nodes a search expands the tree to reveal."
  :type 'integer
  :group 'eprof)

(defcustom eprof-show-timeline nil
  "Whether to show a timeline of each thread's CPU usage above the views.
\\<eprof-view-common-map>\\[eprof-timeline] in a view toggles it.
It needs a profile whose samples' times were recorded: see
`eprof-stack-chart'."
  :type 'boolean
  :group 'eprof)

(defcustom eprof-full-frame nil
  "Whether a profile takes up the whole frame when it is opened.
\\<eprof-view-common-map>\\[eprof-toggle-full-frame] in a view turns this on or off for that profile.
\\[eprof-quit] brings the other windows back."
  :type 'boolean
  :group 'eprof)

(defcustom eprof-timeline-max-threads 6
  "The most threads that the timeline shows at once.
It scrolls if there are more."
  :type 'integer
  :group 'eprof)

(defface eprof-timeline-face
  '((((background dark)) :foreground "#d7af00")
    (t :foreground "#b58900"))
  "Face for CPU usage in the timeline."
  :group 'eprof)

(defface eprof-gc-face
  '((((background dark)) :background "#7a3b1e")
    (t :background "#ffc9a3"))
  "Face for garbage collections, in the timeline and the marker views."
  :group 'eprof)

(defface eprof-counter-face
  '((((background dark)) :foreground "#6c9ef8")
    (t :foreground "#268bd2"))
  "Face for counters in the timeline, such as memory, without a color."
  :group 'eprof)

(defface eprof-timeline-absent
  '((((background dark)) :background "#333333")
    (t :background "#e4e4e4"))
  "Face for the time when a thread did not exist, in the timeline."
  :group 'eprof)

(defface eprof-timeline-selection
  '((((background dark)) :background "#2f4f7f")
    (t :background "#b4d5fe"))
  "Face for the time range selected in the timeline.
The header lines of the views have it too, when they show only a range."
  :group 'eprof)

(defface eprof-selection-face
  '((t :background "black" :foreground "white" :weight bold))
  "Face for the selected frame of a flame graph.
The views share the selected call node: see `eprof--select'."
  :group 'eprof)

(defface eprof-spot-face
  '((t :background "#1a56c4" :foreground "white" :weight bold))
  "Face for the frames of a flame graph that were running at the time at
point in the timeline."
  :group 'eprof)

(defface eprof-number-face
  '((t :inherit shadow))
  "Face for sample counts and percentages."
  :group 'eprof)

(defface eprof-foreign-face
  '((t :inherit font-lock-constant-face))
  "Face for foreign and assembly functions."
  :group 'eprof)

(defface eprof-group-face
  '((t :inherit font-lock-type-face))
  "Face for collapsed packages and other groups."
  :group 'eprof)

(defface eprof-match-face
  '((t :inherit match))
  "Face for functions that match the current search."
  :group 'eprof)

(defface eprof-selected-face
  '((t :inherit highlight))
  "Face for the function whose callers and callees are shown."
  :group 'eprof)

(defface eprof-stripe-face
  '((t))
  "Face for every other line, when `eprof-stripes' is on.
If it has no background, which is the default, the background is the
default face's, a little closer to its foreground, which suits light and
dark themes alike."
  :group 'eprof)

(defface eprof-column-title-face
  '((t :inherit bold))
  "Face for column titles."
  :group 'eprof)

(eval-when-compile (require 'profiler))
(declare-function profiler-make-calltree "profiler")
(defvar eprof-flamegraph-mode-map)
(defvar eprof-flamegraph-orientation)

;;;;; Profile data

(cl-defstruct (eprof-profile
               (:constructor eprof--make-profile)
               (:copier nil))
  "Every sample of one profiling run.
FUNCTIONS is a vector of (NAME GROUP KIND), indexed by function id.
GROUP is the package, library, module or file the function belongs to,
or nil, and GROUP-LABEL says which of those groups are, in lower case.
KIND is `:foreign' or `:assembly' for native code, `:unknown' if
unknown, `:group' for the pseudo-functions that stand for collapsed
groups, and any other keyword, such as `:lisp', for the program's own
code.  SAMPLES is a vector of [STACK THREAD COUNT], where STACK is a
vector of function ids, outermost frame first, and THREAD indexes
THREADS, a vector of thread names.  TIMELINE holds the same samples in
the order they were taken, with runs of identical samples merged, or nil
if unknown.  WALL-TIMES and CPU-TIMES are vectors with the times of the
timeline's samples, one by one, in microseconds, and START-TIME is when
profiling started, in milliseconds since the epoch; they are nil if
unknown.  NAMES maps names to function ids, and GROUPS group names to
the ids of the pseudo-functions that stand for collapsed groups.
LOCATIONS, if known, is a vector of the functions' source locations,
indexed by function id: see `eprof-backend-show-source'.  MARKERS
is a vector of (KIND THREAD NAME START END DATA), in the order they
began: see `eprof-parse-profile'.  RECORDS-MARKERS is nil if the
profiler can't record them.

THREAD-INFO is nil, or a vector of what is known of each of THREADS,
in the same order: see `eprof-parse-profile'.  COUNTERS is a vector of
`eprof-counter's, values of processes over time, such as their memory.

SOURCE is a keyword naming where the profile came from, such as `:slime':
it finds a backend for profiles loaded from files (see
`eprof-source-backends').  PRODUCT names the program profiled,
for exports.  INTERNAL-GROUPS lists the groups of the program's
runtime, rather than of the code being profiled.  HIDEABLE is nil, or
(LABEL . REGEXP): the frames of the groups that match REGEXP, such as
those of the profiler itself, can be hidden, and LABEL names them.  CASE-FOLDED is non-nil if the names of
functions of the program's own kinds can be shown in lower case: see
`eprof-downcase-names'.  UNIT is what the samples' counts are:
`samples', or `bytes' for memory profiles whose counts are the bytes
allocated."
  mode interval threads functions samples timeline names groups locations
  wall-times cpu-times start-time product internal-groups
  markers records-markers thread-info (counters [])
  source (group-label "group") hideable case-folded (unit 'samples)
  profiling-start profiling-end)

(cl-defstruct (eprof-counter
               (:constructor eprof--make-counter)
               (:copier nil))
  "A value of a process sampled over time, such as its memory.
NAME is what its row in the timeline says, and DESCRIPTION, a string or
nil, says more.  KIND is `:accumulated' if its counts add up to a level,
as of memory in use, or `:rate' if each is of the time since the one
before, as of CPU used.  UNIT is `:bytes', `:percent' (of the most there
was, as CPU) or `:number'.  COLOR is the name of a color, or nil.  THREAD
is the main thread of its process, or any thread of that process, or nil
if none is in the profile.  TIMES is a vector of the times of its
samples, in order, in microseconds by the clock of the profile's
`wall-times', and COUNTS a vector of what changed at each.  NUMBERS is
nil, or a vector of how many things changed, as allocations.
MOST-RATE caches what `eprof--counter-most-rate' returns."
  name description (kind :accumulated) (unit :number) color thread
  times counts numbers most-rate)

(cl-defstruct (eprof-marker
               (:type list)
               (:constructor nil)
               (:copier nil))
  "What happened in a thread from one time to another.
It is a list, as in the plists of `eprof-parse-profile', which describes
its elements.  END is nil if the marker was unfinished: see
`eprof--marker-end-time'."
  kind thread name start end data)

(defun eprof--marker-gc-p (marker)
  "Whether MARKER is a garbage collection."
  (eq (eprof-marker-kind marker) :gc))

(defun eprof--parse-counter (data)
  "Return the `eprof-counter' that DATA, a plist, describes, or nil.
See `eprof-parse-profile'."
  (let ((times (vconcat (plist-get data :times)))
        (counts (vconcat (plist-get data :counts)))
        (numbers (plist-get data :numbers)))
    (and (> (length times) 0)
         (= (length times) (length counts))
         (eprof--make-counter
          :name (or (plist-get data :name) "Counter")
          :description (plist-get data :description)
          :kind (if (eq (plist-get data :kind) :rate) :rate :accumulated)
          :unit (or (car (memq (plist-get data :unit) '(:bytes :percent)))
                    :number)
          :color (plist-get data :color)
          :thread (plist-get data :thread)
          :times times
          :counts counts
          :numbers (and numbers (= (length numbers) (length times))
                        (vconcat numbers))))))

(defun eprof-parse-profile (data)
  "Make a `eprof-profile' from DATA, a plist.
Its keys are :mode, :interval, :threads, :functions, :stacks, :samples,
:timeline, :wall-times, :cpu-times, :start-time, :profiling-start,
:profiling-end, :markers, :records-markers, :locations, :thread-info,
:counters, :source,
:product, :group-label, :internal-groups, :hideable, :case-folded and
:unit.  All but :functions, :stacks and :samples are optional.

:mode is `:cpu', `:time' or `:alloc', or `:samples' if unknown, and
:interval the sampling interval, in seconds.  :functions is a list of
(NAME GROUP KIND).
:stacks is a list of (FUNCTION-ID PREFIX), indexed by stack id, where
PREFIX is the id of the stack without its innermost frame, or nil.
:samples and :timeline are lists of (STACK-ID THREAD COUNT).  :markers
is a list of (KIND THREAD NAME START END DATA): KIND is `:gc', `:trace'
or `:user', THREAD indexes :threads, or is nil for a GC in a thread
without samples, START and END are times in microseconds, by the same
clock as :wall-times, with END nil if the marker was unfinished, and
DATA is a plist: for `:user' markers, its :details is a text that
describes them.

:thread-info is a list with a plist for each of :threads, or nil for one
of which nothing more is known.  Its keys, all optional, are :pid and
:process, the id and name of the thread's process, :tid, the thread's
own id, :main, non-nil if it is the main thread of its process, and
:name, the thread's own name, if the one in :threads has more, such as
its process.  Ids are numbers or strings.  The Firefox Profiler shows
threads by process, with each process's main thread as the process.

:counters is a list of plists, each with the slots of an `eprof-counter'
as keys, :times, :counts and :numbers being lists or vectors.  Only
:times and :counts are needed.

:profiling-start and :profiling-end are when profiling started and
stopped, by that clock too.  The views count time from the former, which
is usually 0; without it, from the earliest sample or marker.
:start-time is when that clock was at 0, in milliseconds since 1970.

The other keys are as in `eprof-profile'."
  (let* ((functions (vconcat (plist-get data :functions)))
         (stacks (vconcat (plist-get data :stacks)))
         (cache (make-vector (length stacks) nil))
         (names (make-hash-table :test 'equal))
         (groups (make-hash-table :test 'equal)))
    (dotimes (i (length functions))
      (puthash (car (aref functions i)) i names)
      (when (eq (nth 2 (aref functions i)) :group)
        (puthash (nth 1 (aref functions i)) i groups)))
    (cl-labels ((stack (id)
                (or (aref cache id)
                    (let ((frames '()) (j id))
                      (while j
                        (let ((entry (aref stacks j)))
                          (push (car entry) frames)
                          (setq j (cadr entry))))
                      (aset cache id (vconcat frames)))))
               (samples (list)
                 (vconcat
                  (mapcar (lambda (sample)
                            (vector (stack (nth 0 sample))
                                    (nth 1 sample)
                                    (nth 2 sample)))
                          list))))
      (eprof--make-profile
       :mode (plist-get data :mode)
       :interval (plist-get data :interval)
       :threads (vconcat (plist-get data :threads))
       :functions functions
       :samples (samples (plist-get data :samples))
       :timeline (and (plist-get data :timeline)
                      (samples (plist-get data :timeline)))
       :names names
       :groups groups
       :locations (and (plist-get data :locations)
                       (vconcat (plist-get data :locations)))
       :wall-times (and (plist-get data :wall-times)
                        (vconcat (plist-get data :wall-times)))
       :cpu-times (and (plist-get data :cpu-times)
                       (vconcat (plist-get data :cpu-times)))
       :start-time (plist-get data :start-time)
       :profiling-start (plist-get data :profiling-start)
       :profiling-end (plist-get data :profiling-end)
       :markers (vconcat (plist-get data :markers))
       :records-markers (plist-get data :records-markers)
       :counters (vconcat (delq nil (mapcar #'eprof--parse-counter
                                            (plist-get data :counters))))
       :thread-info (and (cl-some #'identity (plist-get data :thread-info))
                         (vconcat (plist-get data :thread-info)))
       :source (plist-get data :source)
       :product (plist-get data :product)
       :group-label (or (plist-get data :group-label) "group")
       :internal-groups (plist-get data :internal-groups)
       :hideable (plist-get data :hideable)
       :case-folded (plist-get data :case-folded)
       :unit (or (plist-get data :unit) 'samples)))))

(defun eprof--thread-info (profile thread key)
  "Return what is known as KEY of THREAD of PROFILE, or nil.
KEY is one of those of the plists of `eprof-parse-profile''s :thread-info."
  (let ((info (eprof-profile-thread-info profile)))
    (and info (< thread (length info))
         (plist-get (aref info thread) key))))

(defun eprof--thread-description (profile thread)
  "Return the name of THREAD of PROFILE, with what is known of its process."
  (let ((name (aref (eprof-profile-threads profile) thread))
        (pid (eprof--thread-info profile thread :pid))
        (tid (eprof--thread-info profile thread :tid))
        (process (eprof--thread-info profile thread :process)))
    (concat name
            (if tid (format "\nThread %s" tid) "")
            (if (eprof--thread-info profile thread :main)
                (if tid ", the main one" "\nThe main thread")
              "")
            (if (or pid process)
                (format "\nProcess %s"
                        (string-join (delq nil (list process
                                                     (and pid (format "%s" pid))))
                                     " "))
              ""))))

(defun eprof--function-name (profile id)
  (car (aref (eprof-profile-functions profile) id)))

(defun eprof--downcase-name (name)
  "Return NAME, a Lisp function name, in lower case.
Symbols between bars keep their case, and so do strings, such as file
names, unless they are all in upper case, as those that SBCL makes from
symbols are."
  (let ((parts '()) (start 0))
    (while (string-match "\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"\\||[^|]*|"
                         name start)
      (push (downcase (substring name start (match-beginning 0))) parts)
      (let ((quoted (match-string 0 name)))
        (setq start (match-end 0))
        (push (if (and (eq (aref quoted 0) ?\")
                       (equal quoted (upcase quoted)))
                  (downcase quoted)
                quoted)
              parts)))
    (push (downcase (substring name start)) parts)
    (apply #'concat (nreverse parts))))

(defun eprof--display-name (profile id)
  "Return the name of function ID of PROFILE, as the views show it.
See `eprof-downcase-names'."
  (let ((name (eprof--function-name profile id)))
    (if (and eprof-downcase-names
             (eprof-profile-case-folded profile)
             (not (eq (eprof--function-kind profile id) :foreign)))
        (eprof--downcase-name name)
      name)))

(defun eprof--function-group (profile id)
  (nth 1 (aref (eprof-profile-functions profile) id)))

(defun eprof--function-kind (profile id)
  (nth 2 (aref (eprof-profile-functions profile) id)))

(defun eprof--own-kind-p (kind)
  "Return non-nil if functions of KIND are the program's own code.
That is, they are not native code, garbage collection, unknown, or
collapsed groups."
  (not (memq kind '(:foreign :assembly :gc :unknown :group))))

(defun eprof--count-text (profile count)
  "Return COUNT, a count of PROFILE's samples, as text with its unit."
  (if (eq (eprof-profile-unit profile) 'bytes)
      (eprof--format-bytes count)
    (format "%d samples" count)))

(defun eprof--format-count (profile count)
  "Return COUNT, a count of PROFILE's samples, as text for a column."
  (if (eq (eprof-profile-unit profile) 'bytes)
      (eprof--format-bytes count)
    (number-to-string count)))

(defun eprof--group-function (profile group)
  "Return the id of the pseudo-function standing for GROUP.
It is made the first time it is needed."
  (or (gethash group (eprof-profile-groups profile))
      (let* ((functions (eprof-profile-functions profile))
             (id (length functions))
             (name (format "%s (%s)" group
                           (eprof-profile-group-label profile))))
        (setf (eprof-profile-functions profile)
              (vconcat functions (vector (list name group :group))))
        (puthash name id (eprof-profile-names profile))
        (puthash group id (eprof-profile-groups profile)))))

(defun eprof--function-flags (profile predicate)
  "Return a bool vector telling which functions of PROFILE satisfy PREDICATE.
PREDICATE is called with each function's (NAME GROUP KIND)."
  (let* ((functions (eprof-profile-functions profile))
         (flags (make-bool-vector (length functions) nil)))
    (dotimes (i (length functions))
      (when (funcall predicate (aref functions i))
        (aset flags i t)))
    flags))

(defun eprof--flag (flags id)
  (and (< id (length flags)) (aref flags id)))

(defun eprof--name-matcher (profile string)
  "Return the flags of the functions whose names match STRING.
STRING holds comma-separated terms; a name matches if it contains any of
them, ignoring case."
  (let ((terms (mapcar #'regexp-quote (split-string string "," t "[ \t]+")))
        (case-fold-search t))
    (eprof--function-flags
     profile
     (lambda (function)
       (cl-some (lambda (term) (string-match-p term (car function))) terms)))))

(defun eprof--hideable-group-p (profile group)
  "Return non-nil if the frames of GROUP can be hidden.
See `eprof-profile-hideable'."
  (let ((hideable (eprof-profile-hideable profile))
        (case-fold-search t))
    (and hideable group (string-match-p (cdr hideable) group))))

(defun eprof--hideable-flags (profile)
  "Return the flags of the functions whose frames can be hidden."
  (eprof--function-flags
   profile
   (lambda (function)
     (eprof--hideable-group-p profile (nth 1 function)))))

(defun eprof--hideable-label (profile)
  "Return the name of the frames that can be hidden, or nil if none."
  (car (eprof-profile-hideable profile)))

;;;;; Shared view state

(cl-defstruct (eprof-state
               (:constructor eprof--make-state (profile backend))
               (:copier nil))
  "What the profile views show.
THREAD is the index of the thread shown, or nil for all of them.
TRANSFORMS is the list of applied call tree transforms, most recent
first.  FILTER and SEARCH are strings or nil.  HIDE is non-nil if the
frames that the profile can hide are hidden: see
`eprof-toggle-hidden-frames'.  SELECTED is the function
whose callers and callees are shown.  SAMPLES and CHART cache the
transformed samples and the stack chart's.  NAME names the profile's buffers:
see `eprof--buffer-name'.  TREE is the call tree's expanded nodes
and point, kept while other views are shown: see
`eprof--set-view'.  RANGES are the time ranges zoomed into in the
timeline, each inside the next, and PREVIEW is the one selected there,
or nil: see `eprof--range'.  BACKEND is the
`eprof-backend' that the profile came from, or nil to make one from
the profile's source: see `eprof--backend'.  SELECTION is the key of the
selected call node, which the call tree and flame graph share, and
SELECTION-HISTORY what it was before each transform: see
`eprof--select'."
  profile backend (name "profile") (tree nil)
  (thread nil) (transforms nil) (filter nil) (search nil)
  (hide nil) (inverted nil) (selected nil)
  (selection nil) (selection-history nil)
  (ranges nil) (preview nil)
  (samples :none) (chart :none))

(defvar-local eprof--state nil
  "The `eprof-state' of the profile shown in the current buffer.
Its default value is used where no buffer has one, as in tests.")
;; Keep it when a buffer changes views, and so major modes.
(put 'eprof--state 'permanent-local t)

(defvar-local eprof--view nil
  "The kind of profile view in the current buffer, or nil.
One of `tree', `table', `callers', `callees', `flamegraph',
`stack-chart', `marker-chart' or `marker-table', or `timeline' for the
strip above the others.")

(defun eprof--state ()
  (or eprof--state
      (error "No profile loaded")))

(defun eprof--profile ()
  (eprof-state-profile (eprof--state)))

;;;;; Transforms
;;;
;;; As in the Firefox Profiler, a transform rewrites every sampled
;;; stack (a vector of function ids, outermost first), or drops the
;;; sample by returning nil.  PATH is a vector of function ids from the
;;; root of the (possibly inverted) call tree to a node.

(defun eprof--prefix-p (path stack)
  "Whether STACK starts with PATH."
  (let ((n (length path)) (i 0))
    (and (<= n (length stack))
         (progn
           (while (and (< i n) (eql (aref path i) (aref stack i)))
             (setq i (1+ i)))
           (= i n)))))

(defun eprof--inverted-prefix-p (path stack)
  "Whether STACK ends with PATH reversed."
  (let ((n (length path)) (m (length stack)) (i 0))
    (and (<= n m)
         (progn
           (while (and (< i n) (eql (aref path i) (aref stack (- m 1 i))))
             (setq i (1+ i)))
           (= i n)))))

(defun eprof--collapse-group (stack group id profile)
  "Replace each run of frames from GROUP in STACK with function ID."
  (let ((frames '()))
    (cl-loop for f across stack
             do (if (equal (eprof--function-group profile f) group)
                    (unless (eql (car frames) id)
                      (push id frames))
                  (push f frames)))
    (vconcat (nreverse frames))))

(defun eprof--apply-transform (transform stack profile)
  "Apply TRANSFORM to STACK, returning a new stack or nil to drop it."
  (pcase transform
    (`(focus-subtree ,path nil)
     (when (eprof--prefix-p path stack)
       (cl-subseq stack (1- (length path)))))
    (`(focus-subtree ,path t)
     (when (eprof--inverted-prefix-p path stack)
       (cl-subseq stack 0 (- (length stack) (length path) -1))))
    (`(focus-function ,f)
     (let ((i (cl-position f stack)))
       (when i (cl-subseq stack i))))
    (`(merge-call-node ,path)
     (if (eprof--prefix-p path stack)
         (let ((i (1- (length path))))
           (vconcat (cl-subseq stack 0 i) (cl-subseq stack (1+ i))))
       stack))
    (`(merge-function ,f)
     (if (cl-position f stack) (cl-remove f stack) stack))
    (`(drop-function ,f)
     (unless (cl-position f stack) stack))
    (`(collapse-function-subtree ,f)
     (let ((i (cl-position f stack)))
       (if i (cl-subseq stack 0 (1+ i)) stack)))
    (`(collapse-recursion ,f)
     (let ((i (cl-position f stack))
           (j (cl-position f stack :from-end t)))
       (if (and i (< i j))
           (vconcat (cl-subseq stack 0 (1+ i)) (cl-subseq stack (1+ j)))
         stack)))
    (`(collapse-direct-recursion ,f)
     (let ((frames '()))
       (cl-loop for g across stack
                do (unless (and (eql g f) (eql (car frames) f))
                     (push g frames)))
       (vconcat (nreverse frames))))
    (`(collapse-group ,group ,id)
     (eprof--collapse-group stack group id profile))
    ;; This is about when the sample was taken: see `eprof--kept-times'.
    (`(inside-markers . ,_) stack)
    (_ (error "Unknown transform: %S" transform))))

(defun eprof--abbreviate (string width)
  "Shorten STRING to WIDTH characters by eliding its middle.
Both ends of a function name tell the most: what it is, and what it
is in."
  (if (<= (length string) width)
      string
    (let ((head (/ (1- width) 2)))
      (concat (substring string 0 head)
              "…"
              (substring string (- (length string) (- width head 1)))))))

(defun eprof--transform-label (transform profile)
  "Return a short description of TRANSFORM, for breadcrumbs.
Function names are shortened to `eprof-breadcrumb-name-width'."
  (cl-flet* ((name (f)
               (eprof--abbreviate (eprof--display-name profile f)
                                        eprof-breadcrumb-name-width))
             (last-name (path)
               (name (aref path (1- (length path))))))
    (pcase transform
      (`(focus-subtree ,path ,inverted)
       (format "Focus Node%s: %s" (if inverted " (inverted)" "")
               (last-name path)))
      (`(focus-function ,f) (format "Focus: %s" (name f)))
      (`(merge-call-node ,path) (format "Merge Node: %s" (last-name path)))
      (`(merge-function ,f) (format "Merge: %s" (name f)))
      (`(drop-function ,f) (format "Drop: %s" (name f)))
      (`(collapse-function-subtree ,f) (format "Collapse: %s" (name f)))
      (`(collapse-recursion ,f) (format "Collapse recursion: %s" (name f)))
      (`(collapse-direct-recursion ,f)
       (format "Collapse direct recursion only: %s" (name f)))
      (`(collapse-group ,group ,_) (format "Collapse: %s" group))
      (`(inside-markers ,text ,_)
       (format "Inside markers: %s"
               (eprof--abbreviate text eprof-breadcrumb-name-width))))))

(defun eprof--transform-samples (profile &rest args)
  "Return the samples of PROFILE that the view shows, as a list of
\(STACK . COUNT).
ARGS is a plist with :thread, :hide, :transforms (oldest first)
and :filter, which `eprof-state' documents, and :samples, a vector
of samples to use instead of PROFILE's.  The result keeps the order of
the samples, and their COUNTs, whatever they are."
  (let* ((thread (plist-get args :thread))
         (transforms (plist-get args :transforms))
         (hidden (and (plist-get args :hide)
                      (eprof--hideable-flags profile)))
         (filter (and (plist-get args :filter)
                      (eprof--name-matcher profile
                                                 (plist-get args :filter))))
         (result '()))
    (cl-loop
     for sample across (or (plist-get args :samples)
                           (eprof-profile-samples profile))
     do (when (or (null thread) (eql thread (aref sample 1)))
          (let ((stack (aref sample 0)))
            (when hidden
              (setq stack (cl-remove-if (lambda (f) (eprof--flag hidden f))
                                        stack)))
            (dolist (transform transforms)
              (when stack
                (setq stack (eprof--apply-transform transform stack
                                                          profile))))
            (when (and stack
                       (> (length stack) 0)
                       (or (null filter)
                           (cl-some (lambda (f) (eprof--flag filter f))
                                    stack)))
              (push (cons stack (aref sample 2)) result)))))
    (nreverse result)))

(defvar eprof--full-ranges (make-hash-table :test 'eq :weakness 'key)
  "Cache of `eprof--full-range', by profile.")

(defun eprof--full-range (profile)
  "Return the time range of PROFILE, which must have the times of samples.
A time range is (START . END), in microseconds, START included and END
not.  As in the Firefox Profiler, it starts when profiling did, if that
is known.  Otherwise, it starts with the first sample or marker."
  (or (gethash profile eprof--full-ranges)
      (puthash
       profile
       (let* ((times (eprof-profile-wall-times profile))
              (first (cl-reduce #'min times))
              (end (1+ (cl-reduce #'max times))))
         (cons (min first
                    (or (eprof-profile-profiling-start profile)
                        (cl-loop for marker across (eprof-profile-markers
                                                    profile)
                                 minimize (eprof-marker-start marker))
                        first))
               (max end (or (eprof-profile-profiling-end profile) end))))
       eprof--full-ranges)))

(defun eprof--range (state)
  "Return the time range whose samples STATE's views show, or nil for all."
  (or (eprof-state-preview state)
      (car (eprof-state-ranges state))))

(defun eprof--format-time (time &optional step)
  "Return TIME, in microseconds, as text.
It has the digits needed to tell apart times STEP microseconds apart."
  (let* ((seconds (>= time 1e6))
         (unit (if seconds 1e6 1e3))
         (step (or step (/ (max time 1) 100.0)))
         (digits (max 0 (min 6 (ceiling (- (- (log (/ step unit) 10))
                                           1e-9))))))
    (format (format "%%.%df %%s" digits) (/ time unit) (if seconds "s" "ms"))))

(defun eprof--range-label (profile range)
  "Return RANGE as text, counting from the start of PROFILE."
  (let* ((origin (car (eprof--full-range profile)))
         (start (- (car range) origin))
         (end (- (cdr range) origin))
         (unit (if (>= end 1e6) 1e6 1e3))
         (step (/ (- end start) 20.0))
         (text (eprof--format-time end step))
         (digits (if (string-match "\\.\\([0-9]+\\)" text)
                     (length (match-string 1 text))
                   0)))
    (format (format "%%.%df–%%s" digits) (/ start unit) text)))

;;; No samples are taken during GC, which stops every thread.

(defvar eprof--pauses (make-hash-table :test 'eq :weakness 'key)
  "Cache of `eprof--pauses', by profile.")

(defun eprof--pauses (profile)
  "Return when PROFILE's program was stopped for GC, if that was recorded.
The result is a vector of time ranges, in order, that do not overlap."
  (or (gethash profile eprof--pauses)
      (puthash profile
               (eprof--merge-ranges
                (cl-loop
                 for (kind _ _ start end) across (eprof-profile-markers
                                                  profile)
                 when (and (eq kind :gc) end (> end start))
                 collect (cons start end)))
               eprof--pauses)))

(defun eprof--merge-ranges (ranges)
  "Return RANGES, a list of time ranges sorted by start, as a vector.
Merge those that overlap."
  (let ((merged '()))
    (cl-loop for (start . end) in ranges
             do (if (and merged (<= start (cdr (car merged))))
                    (setcdr (car merged) (max end (cdr (car merged))))
                  (push (cons start end) merged)))
    (vconcat (nreverse merged))))

(defun eprof--range-index (ranges time)
  "Return the index of the first of RANGES that ends after TIME.
RANGES is as returned by `eprof--merge-ranges'.  If there is none, return
its length."
  (let ((low 0) (high (length ranges)))
    (while (< low high)
      (let ((middle (/ (+ low high) 2)))
        (if (<= (cdr (aref ranges middle)) time)
            (setq low (1+ middle))
          (setq high middle))))
    low))

(defun eprof--pauses-between (profile start end)
  "Return the parts of PROFILE's GC pauses from START to END, as a list."
  (let ((pauses (eprof--pauses profile)))
    (cl-loop for i from (eprof--range-index pauses start)
             below (length pauses)
             for (from . to) = (aref pauses i)
             while (< from end)
             collect (cons (max from start) (min to end)))))

(defun eprof--paused-time (profile start end)
  "Return how long PROFILE's program was stopped for GC from START to END."
  (cl-loop for (from . to) in (eprof--pauses-between profile start end)
           sum (- to from)))

(defun eprof--running-ranges (profile start end)
  "Return the time from START to END when PROFILE wasn't stopped for GC.
It is a list of time ranges, none of them empty."
  (let ((ranges '()))
    (dolist (pause (eprof--pauses-between profile start end))
      (when (< start (car pause))
        (push (cons start (car pause)) ranges))
      (setq start (cdr pause)))
    (when (< start end)
      (push (cons start end) ranges))
    (nreverse ranges)))

(defun eprof--thread-samples-between (profile thread range)
  "Return the samples of THREAD of PROFILE for the time RANGE, in order.
They are lists (STACK START END TIME), where TIME is when the sample was
taken.  It stands for the time since `eprof--sample-start', cut to
RANGE.  So there is one even if RANGE falls between two samples, unless
the thread was idle and not sampled.  There may be time left between a
sample's END and the next one's START.

GC pauses are not part of it: a sample that stands for time both before
and after one is there twice in a row, with the same TIME."
  (let ((last nil) (last-cpu nil))
    (cl-loop for (stack time cpu) across (aref (eprof--thread-samples
                                                profile)
                                               thread)
             for start = (max (eprof--sample-start profile time cpu
                                                         last last-cpu)
                              (car range))
             for end = (min time (cdr range))
             do (setq last time last-cpu cpu)
             nconc (cl-loop for (from . to) in (eprof--running-ranges
                                                profile start end)
                            collect (list stack from to time)))))

;;; The `inside-markers' transform keeps the samples taken during some
;;; markers.  Unlike the others, it looks at their times, not stacks.

(defun eprof--marker-matcher (text &optional exact)
  "Return a predicate for the markers whose name matches TEXT.
TEXT holds comma-separated terms, as in `eprof-search', but if EXACT is
non-nil it is the whole name."
  (if exact
      (lambda (marker) (equal (eprof-marker-name marker) text))
    (let ((terms (mapcar #'regexp-quote
                         (split-string text "," t "[ \t]+"))))
      (lambda (marker)
        (let ((case-fold-search t))
          (cl-some (lambda (term)
                     (string-match-p term (eprof-marker-name marker)))
                   terms))))))

(defun eprof--marker-in-thread-p (marker thread)
  "Whether MARKER is of THREAD.  GCs are in every one, as they stop them all."
  (or (eprof--marker-gc-p marker) (eql (eprof-marker-thread marker) thread)))

(defun eprof--marker-times (profile text exact)
  "Return when there were markers matching TEXT in each thread of PROFILE.
The result is a vector with an element for each thread, as returned by
`eprof--merge-ranges'.  See `eprof--marker-matcher' for EXACT."
  (let ((markers (cl-remove-if-not (eprof--marker-matcher text exact)
                                   (eprof-profile-markers profile)))
        (times (make-vector (length (eprof-profile-threads profile)) nil)))
    (dotimes (thread (length times))
      (aset times thread
            (eprof--merge-ranges
             (cl-loop for marker across markers
                      for start = (eprof-marker-start marker)
                      for end = (eprof--marker-end-time profile marker)
                      ;; Nothing can be inside an instant.
                      when (and (> end start)
                                (eprof--marker-in-thread-p marker thread))
                      collect (cons start end)))))
    times))

(defun eprof--kept-times (state)
  "Return the times whose samples STATE's transforms keep.
The result is a list, empty if they keep them all, of vectors as returned
by `eprof--marker-times'.  Samples must be in the times of each."
  (cl-loop for transform in (eprof-state-transforms state)
           when (eq (car transform) 'inside-markers)
           collect (eprof--marker-times (eprof-state-profile state)
                                        (nth 1 transform)
                                        (nth 2 transform))))

(defun eprof--kept-range (kept thread time)
  "Return the time range around TIME that KEPT has for THREAD, or nil.
KEPT, as returned by `eprof--kept-times', must not be empty.  As samples
stand for the time before them, one taken just when a marker starts is
not inside, and one taken when it ends is."
  (let ((from nil) (to nil))
    (and (cl-loop for times in kept
                  for ranges = (aref times thread)
                  for i = (eprof--range-index ranges (- time 1))
                  for range = (and (< i (length ranges)) (aref ranges i))
                  always (and range (< (car range) time))
                  do (setq from (max (car range) (or from (car range)))
                           to (min (cdr range) (or to (cdr range)))))
         (cons from to))))

(defun eprof--samples-between (profile range &optional kept)
  "Return the samples of PROFILE for the time RANGE, as a vector.
If RANGE is nil, that is all of them.  They are like
`eprof-profile-samples', with those of the same thread and stack merged.
See `eprof--thread-samples-between'.  KEPT, if not empty, tells which
to keep: see `eprof--kept-times'."
  (let ((result '()))
    (dotimes (thread (length (eprof-profile-threads profile)))
      (let ((table (make-hash-table :test 'eq)))
        (cl-loop for previous = nil then time
                 for (stack time)
                 in (if range
                        (mapcar (lambda (sample)
                                  (list (nth 0 sample) (nth 3 sample)))
                                (eprof--thread-samples-between
                                 profile thread range))
                      (append (aref (eprof--thread-samples profile) thread)
                              nil))
                 ;; Don't count twice those split by a GC.
                 unless (or (eql time previous)
                            (and kept
                                 (not (eprof--kept-range kept thread time))))
                 do (let ((same (gethash stack table)))
                      ;; Equal stacks are the same object: see
                      ;; `eprof-parse-profile'.
                      (if same
                          (cl-incf (aref same 2))
                        (let ((new (vector stack thread 1)))
                          (puthash stack new table)
                          (push new result)))))))
    (vconcat (nreverse result))))

(defun eprof--samples (&optional state)
  "Return the samples shown in STATE's views, as (STACK . COUNT) pairs."
  (let ((state (or state (eprof--state))))
    (if (not (eq (eprof-state-samples state) :none))
        (eprof-state-samples state)
      (setf (eprof-state-samples state)
            (eprof--transform-samples
             (eprof-state-profile state)
             :samples (let ((range (eprof--range state))
                            (kept (eprof--kept-times state)))
                        (and (or range kept)
                             (eprof--samples-between
                              (eprof-state-profile state) range kept)))
             :thread (eprof-state-thread state)
             :hide (eprof-state-hide state)
             :transforms (reverse (eprof-state-transforms state))
             :filter (eprof-state-filter state))))))

(defun eprof--thread-counts (profile &optional samples)
  "Return the number of samples of each thread of PROFILE, as a vector.
Count those in SAMPLES, if given, rather than all."
  (let ((counts (make-vector (length (eprof-profile-threads profile))
                             0)))
    (cl-loop for sample across (or samples
                                   (eprof-profile-samples profile))
             do (cl-incf (aref counts (aref sample 1)) (aref sample 2)))
    counts))

(defvar eprof--thread-samples (make-hash-table :test 'eq :weakness 'key)
  "Cache of `eprof--thread-samples', by profile.")

(defun eprof--thread-samples (profile)
  "Return the samples of each thread of PROFILE, a vector of vectors.
Their elements are (STACK TIME CPU-TIME), as in
`eprof--firefox-samples'."
  (or (gethash profile eprof--thread-samples)
      (puthash profile
               (vconcat (mapcar #'vconcat
                                (eprof--firefox-samples profile)))
               eprof--thread-samples)))

(defun eprof--thread-loads (profile)
  "Return how busy each thread of PROFILE was.
The result is a vector of CPU times, in microseconds, or of sample
counts if they are unknown.  When sampling by wall-clock time, idle
threads have as many samples as busy ones."
  (if (not (and (eprof-profile-timeline profile)
                (cl-some #'identity (eprof-profile-cpu-times profile))))
      (eprof--thread-counts profile)
    (vconcat
     (mapcar (lambda (samples)
               (let ((load 0) (last nil))
                 (cl-loop for (nil nil cpu) across samples
                          do (cl-incf load (if (and cpu last)
                                               (max 0 (- cpu last))
                                             1))
                             (setq last cpu))
                 load))
             (eprof--thread-samples profile)))))

(defun eprof--timeline-thread (state)
  "Return the thread whose timeline STATE's stack chart shows.
That is the thread selected, or else the busiest one."
  (or (eprof-state-thread state)
      (let* ((profile (eprof-state-profile state))
             (counts (eprof--thread-loads profile)))
        (cl-loop with best = 0
                 for i from 0 below (length counts)
                 when (> (aref counts i) (aref counts best)) do (setq best i)
                 finally return best))))

(defvar eprof--usual-gaps (make-hash-table :test 'eq :weakness 'key)
  "Cache of `eprof--usual-gap', by profile.")

(defun eprof--usual-gap (profile)
  "Return the usual time between a running thread's samples in PROFILE.
It can be longer than the interval asked for, as timers are coarse.
This is the lower quartile over all threads, as those that seldom run
may have no samples for long."
  (or (gethash profile eprof--usual-gaps)
      (puthash profile
               (let ((gaps '()))
                 (cl-loop for samples across (eprof--thread-samples
                                              profile)
                          do (cl-loop for last = nil then time
                                      for (nil time) across samples
                                      when last do (push (- time last) gaps)))
                 (if gaps
                     (nth (/ (length gaps) 4) (sort gaps #'<))
                   (* 1e6 (or (eprof-profile-interval profile) 0.01))))
               eprof--usual-gaps)))

(defun eprof--times-known-p (profile)
  "Whether the profiler recorded when PROFILE's samples were taken."
  (and (eprof-profile-timeline profile)
       (> (length (eprof-profile-wall-times profile)) 0)))

(defun eprof--sample-start (profile time cpu last last-cpu)
  "Return the start of the time that a sample of a thread stands for.
TIME and CPU are the sample's times and LAST and LAST-CPU those of the
thread's previous sample, or nil.

That is the time since the previous sample.  But unless PROFILE was
sampled by wall-clock time, a thread that waits has no samples, so after
too long without them, it is only the CPU time used since."
  (let ((usual (eprof--usual-gap profile)))
    (cond ((null last) (- time usual))
          ((or (eq (eprof-profile-mode profile) :time)
               (<= (- time last) (* 3 usual)))
           last)
          (t (max last
                  (- time (max usual
                               ;; Samples of allocation say nothing of
                               ;; what ran before.
                               (if (and cpu last-cpu
                                        (not (eq (eprof-profile-mode
                                                  profile)
                                                 :alloc)))
                                   (- cpu last-cpu)
                                 0))))))))

(defun eprof--thread-lifetime (profile thread)
  "Return the time range when THREAD of PROFILE existed, or nil if unknown.
Only sampling by wall-clock time tells, as it samples idle threads too."
  (let* ((samples (aref (eprof--thread-samples profile) thread))
         (n (length samples)))
    (when (and (eq (eprof-profile-mode profile) :time) (> n 0))
      (let* ((full (eprof--full-range profile))
             (first (nth 1 (aref samples 0)))
             (last (nth 1 (aref samples (1- n))))
             ;; Samples may come a little late.
             (slack (* 5 (eprof--usual-gap profile))))
        (cons (if (<= (- first (car full)) slack) (car full) first)
              (if (<= (- (cdr full) last) slack) (cdr full) last))))))

(defun eprof--chart-range (state)
  "Return the time range that STATE's stack chart shows."
  (or (eprof--range state)
      (eprof--full-range (eprof-state-profile state))))

(defun eprof--chart-samples (state)
  "Return the samples shown in STATE's stack chart, in order.
They are those of `eprof--timeline-thread', as a list of
\(STACK START END TIME): see `eprof--thread-samples-between'."
  (if (not (eq (eprof-state-chart state) :none))
      (eprof-state-chart state)
    (setf (eprof-state-chart state)
          (let* ((profile (eprof-state-profile state))
                 (thread (eprof--timeline-thread state))
                 (kept (eprof--kept-times state))
                 (samples (eprof--thread-samples-between
                           profile thread (eprof--chart-range state))))
            (when kept
              (setq samples
                    (cl-loop
                     for (stack start end time) in samples
                     for range = (eprof--kept-range kept thread time)
                     for from = (and range (max start (car range)))
                     for to = (and range (min end (cdr range)))
                     when (and range (< from to))
                     collect (list stack from to time))))
            (eprof--transform-samples
             profile
             :samples (vconcat (mapcar (lambda (sample)
                                         (vector (car sample) thread
                                                 (cdr sample)))
                                       samples))
             :hide (eprof-state-hide state)
             :transforms (reverse (eprof-state-transforms state))
             :filter (eprof-state-filter state))))))

(defun eprof--samples-total (samples)
  (let ((total 0))
    (dolist (sample samples) (setq total (+ total (cdr sample))))
    total))

;;;;; Call trees

(cl-defstruct (eprof-node
               (:constructor eprof--make-node (func parent))
               (:copier nil))
  "A call tree node.  FUNC is a function id (nil at the root), TOTAL
the samples with the node on the stack, SELF those where it is the
innermost frame, and CHILDREN a list sorted by decreasing TOTAL.

In a stack chart, a node is a call from time START to END, TOTAL is the
time between them, and CHILDREN are in order.  Those with no FUNC are
gaps between the calls, and those whose FUNC is `:gc' are GC pauses."
  func parent (total 0) (self 0) children start end)

(defun eprof--node-child (node f)
  "Return the child of NODE for function F, making it if needed.
While a tree is built, children are kept in an alist, or a hash table
for nodes with many children."
  (let ((children (eprof-node-children node)))
    (if (hash-table-p children)
        (or (gethash f children)
            (puthash f (eprof--make-node f node) children))
      (let ((cell (assq f children)))
        (if cell
            (cdr cell)
          (let ((child (eprof--make-node f node)))
            (if (< (length children) 16)
                (setf (eprof-node-children node)
                      (cons (cons f child) children))
              (let ((table (make-hash-table :test 'eql)))
                (dolist (cell children)
                  (puthash (car cell) (cdr cell) table))
                (puthash f child table)
                (setf (eprof-node-children node) table)))
            child))))))

(defun eprof--node> (a b)
  (let ((ta (eprof-node-total a)) (tb (eprof-node-total b)))
    (or (> ta tb)
        (and (= ta tb)
             (< (eprof-node-func a) (eprof-node-func b))))))

(defun eprof--finish-tree (root)
  "Turn the children of every node under ROOT into sorted lists."
  (let ((todo (list root)))
    (while todo
      (let* ((node (pop todo))
             (children (eprof-node-children node))
             (list '()))
        (if (hash-table-p children)
            (maphash (lambda (_f child) (push child list)) children)
          (setq list (mapcar #'cdr children)))
        (setq list (sort list #'eprof--node>))
        (setf (eprof-node-children node) list)
        (dolist (child list) (push child todo))))
    root))

(defun eprof--build-tree (samples &optional inverted)
  "Build a call tree from SAMPLES, a list of (STACK . COUNT).
Return its root, a node with no function.  If INVERTED, the tree is
built from the innermost frames out, so its top-level nodes are the
functions that were running, and only they have self samples."
  (let ((root (eprof--make-node nil nil)))
    (dolist (sample samples)
      (let* ((stack (car sample))
             (count (cdr sample))
             (n (length stack))
             (node root)
             (first nil))
        (setf (eprof-node-total root) (+ (eprof-node-total root)
                                               count))
        (dotimes (k n)
          (setq node (eprof--node-child
                      node (aref stack (if inverted (- n 1 k) k))))
          (unless first (setq first node))
          (setf (eprof-node-total node) (+ (eprof-node-total node)
                                                 count)))
        (let ((self (if inverted first node)))
          (setf (eprof-node-self self) (+ (eprof-node-self self)
                                                count)))))
    (eprof--finish-tree root)))

(defun eprof--callees-tree (samples f)
  "Return a tree of what function F calls, merging all its calls.
Each sample with F on its stack is counted from F's outermost frame."
  (eprof--build-tree
   (cl-loop for (stack . count) in samples
            for i = (cl-position f stack)
            when i collect (cons (cl-subseq stack i) count))))

(defun eprof--callers-tree (samples f)
  "Return an inverted tree of what calls function F, merging all its calls.
Each sample with F on its stack is counted from F's outermost frame."
  (eprof--build-tree
   (cl-loop for (stack . count) in samples
            for i = (cl-position f stack)
            when i collect (cons (cl-subseq stack 0 (1+ i)) count))
   t))

(defun eprof--stack-chart-tree (samples range &optional pauses)
  "Build the call tree of a stack chart of the time RANGE.
PAUSES are the GC pauses in it, a list of time ranges.
SAMPLES are as returned by `eprof--chart-samples'.  Samples with
no time between them share the nodes of the frames their stacks have in
common, so each node is one call.  Return (ROOT . LEAVES), where LEAVES
is a list of (TIME . NODE) with the innermost node of each sample."
  (let ((root (eprof--make-node nil nil))
        (nodes '())
        (leaves '())
        (path [])
        (last nil))
    (setf (eprof-node-start root) (car range)
          (eprof-node-end root) (cdr range))
    (cl-flet ((add (f parent start)
                ;; Children are reversed for now.
                (let* ((previous (car (eprof-node-children parent)))
                       (free (if previous
                                 (eprof-node-end previous)
                               (eprof-node-start parent))))
                  (cl-flet ((fill (f start end)
                              (when (< start end)
                                (let ((gap (eprof--make-node f parent)))
                                  (setf (eprof-node-start gap) start
                                        (eprof-node-end gap) end)
                                  (push gap (eprof-node-children parent))
                                  (push gap nodes)))))
                    ;; No call goes on through a GC in the chart, so they
                    ;; are all at the top.
                    (when (eq parent root)
                      (while (and pauses (<= (cdr (car pauses)) start))
                        (let ((pause (pop pauses)))
                          (fill nil free (car pause))
                          (fill :gc (max free (car pause)) (cdr pause))
                          (setq free (max free (cdr pause))))))
                    (fill nil free start)))
                (when f
                  (let ((node (eprof--make-node f parent)))
                    (setf (eprof-node-start node) start)
                    (push node (eprof-node-children parent))
                    (push node nodes)
                    node))))
      (cl-loop
       for (stack start end time) in samples
       do (let ((n (length stack))
                (common 0))
            (when (eql start last)
              (while (and (< common n) (< common (length path))
                          (eql (aref stack common)
                               (eprof-node-func (aref path common))))
                (setq common (1+ common))))
            (unless (= common n (length path))
              (let ((new (make-vector n nil)))
                (dotimes (k n)
                  (aset new k
                        (if (< k common)
                            (aref path k)
                          (add (aref stack k)
                               (if (zerop k) root (aref new (1- k)))
                               start))))
                (setq path new)))
            (cl-loop for node across path
                     do (setf (eprof-node-end node) end))
            (push (cons time (aref path (1- n))) leaves)
            (setq last end)))
      ;; What is left after the last sample.
      (add nil root (cdr range)))
    (dolist (node (cons root nodes))
      (setf (eprof-node-total node) (- (eprof-node-end node)
                                             (eprof-node-start node))
            (eprof-node-children node)
            (nreverse (eprof-node-children node))))
    (cons root (nreverse leaves))))

(defun eprof--function-table (samples nfunctions)
  "Return (SELF . TOTAL), two vectors of sample counts by function id.
TOTAL counts each sample once per function on its stack, however many
times it recurses."
  (let ((self (make-vector nfunctions 0))
        (total (make-vector nfunctions 0))
        (seen (make-vector nfunctions -1))
        (k 0))
    (dolist (sample samples)
      (let ((stack (car sample)) (count (cdr sample)))
        (let ((leaf (aref stack (1- (length stack)))))
          (aset self leaf (+ (aref self leaf) count)))
        (cl-loop for f across stack
                 do (unless (eql (aref seen f) k)
                      (aset seen f k)
                      (aset total f (+ (aref total f) count))))
        (setq k (1+ k))))
    (cons self total)))

(defun eprof--node-key (node)
  "Return the path from the root to NODE, as a list, innermost first."
  (let ((key '()))
    (while (and node (eprof-node-func node))
      (push (eprof-node-func node) key)
      (setq node (eprof-node-parent node)))
    (nreverse key)))

;;;;; Backends
;;;
;;; A backend knows where a profile came from: it can fetch the profile
;;; again, show the sources of its functions and disassemble them.  The
;;; generic functions below have methods for each kind of backend, and
;;; default ones that do what they can without one.  Profiles loaded from
;;; files get the backend that `eprof-source-backends' makes for
;;; their source, if any, or a plain `eprof-backend'.

(cl-defstruct (eprof-backend
               (:constructor eprof-make-backend)
               (:copier nil))
  "Where a profile came from.
This type can only show source locations of the form (:file FILE :line
LINE :column COLUMN) saved with the profile.  Programs that make profiles
define types of their own, which may include it, with methods for some
of the generic functions `eprof-backend-fetch',
`eprof-backend-show-source', `eprof-backend-disassemble',
`eprof-backend-setup-buffer', `eprof-backend-locations',
`eprof-backend-file-lines' and `eprof-backend-help'.  The default
methods work for any type.")

(autoload 'eprof-chrome-read-file "eprof-chrome")
(autoload 'eprof-demo "eprof-demo" nil t)
(autoload 'eprof-emacs-demo "eprof-emacs-demo" nil t)
(autoload 'eprof-emacs-file-backend "eprof-emacs")
(autoload 'eprof-emacs-read-file "eprof-emacs")
(autoload 'eprof-file-insert "eprof-file")
(autoload 'eprof-file-read-file "eprof-file")
(autoload 'eprof-firefox-read-file "eprof-firefox")
(autoload 'eprof-folded-read-file "eprof-folded")
(autoload 'eprof-perf-read-file "eprof-perf")
(autoload 'eprof-speedscope-read-file "eprof-speedscope")
(autoload 'eprof-profiler-report "eprof-emacs" nil t)

(defvar eprof-source-backends '((:emacs . eprof-emacs-file-backend))
  "Alist of (SOURCE . FUNCTION), to find the backends of saved profiles.
SOURCE is the keyword in a profile's source slot, and FUNCTION is called
with a profile loaded from a file to return its backend.")

(defun eprof--backend (state)
  "Return the backend of STATE's profile, making it if needed."
  (or (eprof-state-backend state)
      (setf (eprof-state-backend state)
            (let* ((profile (eprof-state-profile state))
                   (entry (assq (eprof-profile-source profile)
                                eprof-source-backends)))
              (if entry
                  (funcall (cdr entry) profile)
                (eprof-make-backend))))))

(cl-defgeneric eprof-backend-fetch (backend continuation)
  "Fetch BACKEND's profile again, and call CONTINUATION with the new one.
CONTINUATION takes a profile, made by `eprof-parse-profile'.
The default method signals that it can't be done."
  (ignore backend continuation)
  (user-error "This profile can't be fetched again"))

(cl-defgeneric eprof-backend-show-source (backend profile id)
  "Show the source of function ID of PROFILE, which came from BACKEND.
The default method shows the location saved with PROFILE, if it is of
the form (:file FILE :line LINE :column COLUMN), with LINE and COLUMN
optional."
  (ignore backend)
  (let* ((locations (eprof-profile-locations profile))
         (location (and locations (< id (length locations))
                        (aref locations id)))
         (file (and (eq (car-safe location) :file) (cadr location))))
    (cond ((null file)
           (user-error "No source location is known for this function"))
          ((not (file-exists-p file))
           (user-error "Source file not found: %s" file))
          (t
           (let ((line (plist-get location :line))
                 (column (plist-get location :column)))
             (pop-to-buffer (find-file-noselect file))
             (when line
               (goto-char (point-min))
               (forward-line (1- line))
               (when column (move-to-column column))))))))

(cl-defgeneric eprof-backend-disassemble (backend profile id)
  "Show the disassembly of function ID of PROFILE, from BACKEND.
The default method signals that it can't be done."
  (ignore backend profile id)
  (user-error "Disassembly is not available for this profile"))

(cl-defgeneric eprof-backend-setup-buffer (backend)
  "Prepare the current buffer, a view of a profile from BACKEND.
The default method does nothing."
  (ignore backend)
  nil)

(cl-defgeneric eprof-backend-locations (backend profile)
  "Return the source locations of PROFILE's functions, or nil.
They are fetched from BACKEND, to be saved with exports of PROFILE, if
it has none: see `eprof-profile-locations'.  The default method
returns nil."
  (ignore backend profile)
  nil)

(cl-defgeneric eprof-backend-file-lines (backend profile)
  "Return the (FILE . LINE) of the source of each of PROFILE's functions.
The result is a vector indexed by function id, or nil.  FILE and LINE
are nil if unknown, and LINE is only known for files on this machine.
The default method uses the locations saved with PROFILE of the form
\(:file FILE :line LINE)."
  (ignore backend)
  (let ((locations (eprof-profile-locations profile)))
    (and locations
         (vconcat (mapcar (lambda (location)
                            (and (eq (car-safe location) :file)
                                 (cons (cadr location)
                                       (plist-get location :line))))
                          locations)))))

(cl-defgeneric eprof-backend-help (backend topic)
  "Return text that explains TOPIC for profiles from BACKEND, or nil.
TOPIC is `no-times', when the profile has no sample times, `no-markers',
when its profiler can't record markers, or `markers', when it recorded
none.  The text says how to get them.  The default method returns nil,
for a generic explanation."
  (ignore backend topic)
  nil)

(defun eprof--no-times-text (state view)
  "Say why VIEW, a string, can't show STATE's profile, as it has no times."
  (let ((help (eprof-backend-help (eprof--backend state) 'no-times)))
    (concat view " needs to know when samples were taken, which this \
profiler did not record"
            (if help (concat ".  " help) ""))))

(defun eprof--setup-buffer (state)
  "Prepare the current buffer to show STATE's profile."
  (eprof-backend-setup-buffer (eprof--backend state)))

(defun eprof--fetch-locations (state)
  "Fetch the source locations of STATE's profile, unless they are known,
so that exports keep them."
  (let ((profile (eprof-state-profile state)))
    (unless (eprof-profile-locations profile)
      (condition-case err
          (let ((locations (eprof-backend-locations
                            (eprof--backend state) profile)))
            (when locations
              (setf (eprof-profile-locations profile)
                    (vconcat locations))))
        (error
         (message "Saving the profile without source locations: %s"
                  (error-message-string err)))))))

(defvar eprof--last-state nil
  "The state of the profile shown last.
The view commands show it when called from outside the profile views.")

(defun eprof--current-state ()
  "Return the state of the current buffer's profile, or else the last one's."
  (or (and eprof--view eprof--state)
      eprof--last-state
      (user-error "No profile: open one with \\[eprof-find-file]")))

(defun eprof--refetch (state continuation)
  "Fetch STATE's profile again, and call CONTINUATION with a new state.
The new state has STATE's name and backend, so its buffers are STATE's,
and nothing else of it."
  (let ((backend (eprof--backend state)))
    (eprof-backend-fetch
     backend
     (lambda (profile)
       (let ((new (eprof--make-state profile backend)))
         (setf (eprof-state-name new) (eprof-state-name state))
         (funcall continuation new))))))

(defun eprof--call-with-profile (reload continuation)
  "Call CONTINUATION with the state of a profile.
Use the current buffer's, or from outside a profile view, the profile
shown last; fetch it again first if RELOAD."
  (let ((state (eprof--current-state)))
    (if reload
        (eprof--refetch state continuation)
      (funcall continuation state))))

;;;;; Profile buffers
;;;
;;; A profile is shown in one buffer, whose view (call tree, function
;;; table, flame graph or stack chart) changes in place, as tabs would.
;;; Beside the function table, two more buffers show the callers and
;;; callees of a function when asked to; showing a view again kills them.
;;; One more buffer, above the others, shows the timeline.

(defun eprof--buffer-name (state &optional part)
  "Return the name of STATE's main buffer, or of its PART buffer.
PART is `callers', `callees' or `timeline'."
  (if part
      (format "*eprof: %s · %s*" (eprof-state-name state) part)
    (format "*eprof: %s*" (eprof-state-name state))))

(defun eprof--part-buffer (state &optional part)
  "Return STATE's main buffer, or its PART buffer, or nil if it has none.
PART is as for `eprof--buffer-name'."
  (get-buffer (eprof--buffer-name state part)))

(defun eprof--part-window (state &optional part all-frames)
  "Return a window that shows STATE's main buffer, or its PART buffer, or nil.
PART is as for `eprof--buffer-name', and ALL-FRAMES as for
`get-buffer-window'."
  (get-buffer-window (eprof--buffer-name state part) all-frames))

(defun eprof--unique-name (name)
  "Return NAME, or NAME<N>, so that no profile buffer has that name."
  (let ((unique name) (n 1))
    (while (get-buffer (format "*eprof: %s*" unique))
      (setq n (1+ n)
            unique (format "%s<%d>" name n)))
    unique))

(defun eprof--buffers (&optional state)
  "Return the live profile view buffers, only STATE's if given."
  (cl-loop for buffer in (buffer-list)
           when (and (buffer-local-value 'eprof--view buffer)
                     (or (null state)
                         (eq (buffer-local-value 'eprof--state buffer)
                             state)))
           collect buffer))

(defun eprof--state-buffer (state &optional part)
  "Return STATE's main buffer, or its PART buffer, creating it if needed.
A buffer of the same name that showed another profile, such as the one
fetched last time from the same program, now shows STATE, from scratch."
  (let* ((buffer (get-buffer-create (eprof--buffer-name state part)))
         (old (buffer-local-value 'eprof--state buffer)))
    (with-current-buffer buffer
      (unless (eq old state)
        (when (and old (null part))
          (eprof--strip-delete old)
          (eprof--kill-sides old))
        ;; Forget the old profile's tree, zoom and so on.
        (unless (eq major-mode 'fundamental-mode)
          (let ((inhibit-read-only t))
            (fundamental-mode)
            (erase-buffer)))
        (setq eprof--state state))
      (eprof--setup-buffer state))
    buffer))

(defun eprof--kill-side (buffer)
  "Kill BUFFER, a function's callers or callees, and its windows."
  (dolist (window (get-buffer-window-list buffer nil t))
    (unless (one-window-p nil (window-frame window))
      (delete-window window)))
  (kill-buffer buffer))

(defun eprof--kill-sides (state)
  "Kill STATE's buffers of callers and callees, if any, and their windows."
  (dolist (part '(callers callees))
    (let ((side (eprof--part-buffer state part)))
      (when side (eprof--kill-side side)))))

(defvar eprof--expanded)
(defvar eprof--tree-target)
(defvar eprof--chart-layout)
(defvar eprof--strip-columns)
(defvar eprof--strip-label-width)

(defun eprof--set-view (view)
  "Make the current buffer show VIEW, changing its major mode if needed.
VIEW is one of `tree', `table', `flamegraph', `stack-chart',
`marker-chart' or `marker-table', or for the buffers beside the table,
`callers' or `callees'.  The call tree's expanded nodes and point are
kept in the state while other views are shown, and restored unless
transforms changed in between."
  (let ((state (eprof--state)))
    (when (and (eq eprof--view 'tree) (not (eq view 'tree))
               eprof--expanded)
      (setf (eprof-state-tree state)
            (list (eprof-state-transforms state)
                  (eprof-state-inverted state)
                  (copy-hash-table eprof--expanded)
                  (eprof--tree-key-at-point))))
    (when (and (not (eq view 'stack-chart)) eprof--chart-layout)
      (eprof--chart-set-layout nil))
    (eprof--chart-delete-markers)
    (pcase view
      ((or `tree `callers `callees)
       (unless (and (derived-mode-p 'eprof-tree-mode)
                    (eq eprof--view view))
         (eprof-tree-mode)
         (when (eq view 'tree)
           (let ((saved (eprof-state-tree state)))
             (when (and saved
                        (eq (nth 0 saved) (eprof-state-transforms state))
                        (eq (nth 1 saved) (eprof-state-inverted state)))
               (setq eprof--expanded (nth 2 saved)
                     eprof--tree-target (nth 3 saved))))
           ;; Show the node selected in the other views.
           (when (and (eprof-state-selection state)
                      (not (eprof-state-inverted state)))
             (setq eprof--tree-target (eprof-state-selection state))))))
      (`table
       (unless (derived-mode-p 'eprof-table-mode)
         (eprof-table-mode)))
      (`marker-chart
       (unless (derived-mode-p 'eprof-marker-chart-mode)
         (eprof-marker-chart-mode)))
      (`marker-table
       (unless (derived-mode-p 'eprof-marker-table-mode)
         (eprof-marker-table-mode)))
      ;; `eprof--flamegraph-refresh' sets the mode of graphs.
      (_ (when (derived-mode-p 'eprof-view-mode)
           (let ((inhibit-read-only t))
             (fundamental-mode)
             (erase-buffer)))))
    (setq eprof--view view)
    (eprof--setup-buffer state)))

(defun eprof--show (view state)
  "Show STATE's profile in VIEW, in its main buffer, and return the buffer.
From one of STATE's buffers, use the window of the main buffer, after
removing the buffers of callers and callees; from elsewhere, pop to
the main buffer.  The first time, tell how to fill the frame with it."
  (let* ((old (eprof--part-buffer state))
         (new (not (and old (eq (buffer-local-value 'eprof--state old)
                                state))))
         (buffer (eprof--state-buffer state))
         (here (and eprof--view (eq eprof--state state)))
         (window (get-buffer-window buffer))
         (layout (eprof--window-layout state)))
    (dolist (part '(callers callees))
      (let ((side (eprof--part-buffer state part)))
        (when side
          (when (and here (eq (window-buffer) side) window)
            (select-window window))
          (when (and here (eq (window-buffer) side))
            (switch-to-buffer buffer))
          (eprof--kill-side side))))
    (if here
        (switch-to-buffer buffer)
      (pop-to-buffer buffer)
      (when (and eprof-full-frame
                 (not (eprof--full-frame-p state)))
        (eprof--fill-frame state layout)))
    (with-current-buffer buffer
      (eprof--set-view view)
      (eprof--refresh))
    (eprof--strip-show state)
    (setq eprof--last-state state)
    (when (and new (eprof--other-windows state))
      (message "%s" (substitute-command-keys "\
\\<eprof-view-common-map>\\[eprof-toggle-full-frame] gives the profile the \
whole frame, \\[eprof-menu] shows the other commands")))
    buffer))

(cl-defun eprof-add-profile (profile &key name backend)
  "Make PROFILE the one that the view commands show from elsewhere.
PROFILE is made by `eprof-parse-profile'.  NAME names its buffers: if a
profile already has them, PROFILE replaces it there; if nil, a new name
is made.  BACKEND is where PROFILE came from, an object for which the
`eprof-backend-' generic functions have methods, or nil to make one
from PROFILE's source.  Call a view command, such as `eprof-call-tree',
from outside the profile views to show PROFILE."
  (let ((state (eprof--make-state profile backend)))
    (setf (eprof-state-name state) (or name (eprof--unique-name "profile")))
    (setq eprof--last-state state)
    nil))

(cl-defun eprof-show (profile &key name backend)
  "Show PROFILE in the call tree, and return its buffer.
NAME and BACKEND are as for `eprof-add-profile'."
  (eprof-add-profile profile :name name :backend backend)
  (eprof--show 'tree eprof--last-state))

;;;;; Common view commands

(defun eprof--escape (string)
  ;; Keep the text properties.
  (replace-regexp-in-string "%" (lambda (match) (concat match match))
                            string t t))

(defvar eprof-breadcrumb-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] 'eprof-breadcrumb-click)
    (define-key map [header-line mouse-2] 'eprof-breadcrumb-click)
    map)
  "Keymap of the breadcrumbs in header lines.")

(defun eprof--header-menu (label menu)
  "Return LABEL, for the header line, as a button for MENU when clicked.
MENU is `view', `thread' or `range'."
  (propertize label
              'eprof-crumb menu
              'mouse-face 'highlight
              'help-echo (pcase menu
                           (`view "mouse-1: switch views")
                           (`thread "mouse-1: choose a thread")
                           (`range "mouse-1: choose a time range"))
              'local-map eprof-breadcrumb-map))

(defun eprof--view-menu ()
  "Return the menu of views, for the header line.
The current one is marked."
  (let* ((state (eprof--state))
         (inverted (eprof-state-inverted state))
         (timed (eprof--times-known-p
                 (eprof-state-profile state))))
    (cl-labels ((item (label command current &optional (active t))
                  (vector label command
                          :style 'radio
                          :selected (and current t)
                          :active (and active t)))
                (tree (label inverted-p)
                  ;; Emacs finds no keys for these, as they aren't
                  ;; commands.  `eprof-call-tree' shows the tree in
                  ;; its last direction.
                  (let* ((last (eq inverted-p (and inverted t)))
                         (shown (eq eprof--view 'tree))
                         (command
                          (cond (last 'eprof-call-tree)
                                (shown 'eprof-tree-toggle-inverted)))
                         (key (and command (where-is-internal command nil t))))
                    (vconcat (item label `(eprof--show-tree ,inverted-p)
                                   (and shown last))
                             (and key (list :keys (key-description key)))))))
      (list "Views"
            (tree "Call tree" nil)
            (tree "Inverted call tree" t)
            (item "Flame graph" 'eprof-flame-graph
                  (eq eprof--view 'flamegraph))
            (item "Function list" 'eprof-function-list
                  (memq eprof--view '(table callers callees)))
            (item "Stack chart" 'eprof-stack-chart
                  (eq eprof--view 'stack-chart) timed)
            (item "Marker chart" 'eprof-marker-chart
                  (eq eprof--view 'marker-chart))
            (item "Marker table" 'eprof-marker-table
                  (eq eprof--view 'marker-table))
            "--"
            (vector "Timeline" 'eprof-timeline
                    :style 'toggle
                    :selected (and (eprof--part-window state 'timeline) t)
                    :active (and timed t))
            (vector "Full frame" 'eprof-toggle-full-frame
                    :style 'toggle
                    :selected (and (eprof--full-frame-p state) t))))))

(defun eprof--show-tree (inverted)
  "Show the call tree, INVERTED or not."
  (let ((state (eprof--state)))
    (if (and (eq eprof--view 'tree)
             (not (eq inverted (eprof-state-inverted state))))
        (eprof-tree-toggle-inverted)
      (unless (eq inverted (eprof-state-inverted state))
        (setf (eprof-state-inverted state) inverted))
      (eprof--show 'tree state))))

(defun eprof--thread-choices ()
  "Return the choices of threads, as (LABEL . THREAD) pairs.
THREAD is nil for all of them."
  (let* ((profile (eprof--profile))
         (threads (eprof-profile-threads profile))
         (counts (eprof--thread-counts profile)))
    (cons (cons "All threads" nil)
          (cl-loop for i below (length threads)
                   collect (cons (format "%d: %s (%s)" i
                                         (aref threads i)
                                         (eprof--count-text
                                          profile (aref counts i)))
                                 i)))))

(defun eprof--set-thread (thread)
  "Show THREAD's samples, or all threads' if THREAD is nil."
  (setf (eprof-state-thread (eprof--state)) thread)
  (eprof--invalidate))

(defun eprof--thread-menu ()
  "Return the menu of threads, for the header line.
The one shown is marked; a stack chart always shows a single thread."
  (let* ((state (eprof--state))
         (current (if (eq eprof--view 'stack-chart)
                      (eprof--timeline-thread state)
                    (eprof-state-thread state))))
    (cons "Threads"
          (mapcar (lambda (choice)
                    (vector (car choice)
                            `(eprof--set-thread ,(cdr choice))
                            :style 'radio
                            :selected (eql (cdr choice) current)))
                  (eprof--thread-choices)))))

(defun eprof--range-menu ()
  "Return the menu of time ranges to go back to, for the header line."
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (ranges (eprof-state-ranges state)))
    `("Time range"
      ["Whole profile" (eprof--set-ranges nil)]
      ,@(reverse
         (cl-loop for tail on ranges
                  collect (vector (eprof--range-label profile (car tail))
                                  `(eprof--set-ranges ',tail))))
      ,@(and (eprof-state-preview state)
             (list (vector (concat "Zoom into "
                                   (eprof--range-label
                                    profile (eprof-state-preview state)))
                           `(eprof--set-ranges
                             ',(cons (eprof-state-preview state)
                                     ranges))))))))

(defun eprof--set-ranges (ranges)
  "Show only the samples in the first of RANGES, or all if it is nil.
See `eprof-state-ranges'."
  (let ((state (eprof--state)))
    (setf (eprof-state-preview state) nil
          (eprof-state-ranges state) ranges)
    (eprof--invalidate)))

(defun eprof--pop-range ()
  "Undo the timeline's selection, or else its last zoom.
Return nil if there was neither."
  (let ((state (eprof--state)))
    (cond ((eprof-state-preview state)
           (eprof--set-ranges (eprof-state-ranges state))
           t)
          ((eprof-state-ranges state)
           (eprof--set-ranges (cdr (eprof-state-ranges state)))
           t))))

(defun eprof--header-setting (label change clear verb)
  "Return LABEL, a setting, for the header line, followed by a button.
Clicking LABEL does CHANGE, if not nil, and the button, which says VERB,
does CLEAR.  These are actions of `eprof-breadcrumb-click'."
  (cl-flet ((button (text action help &optional face)
              (propertize text
                          'eprof-crumb action
                          'face face
                          'mouse-face 'highlight
                          'help-echo (concat "mouse-1: " help)
                          'local-map eprof-breadcrumb-map)))
    (concat (if change (button label change "change it") label)
            " "
            (button (format "[%s]" verb) clear (concat verb " it") 'link))))

(defun eprof--crumb (label keep)
  "Return LABEL as a breadcrumb that goes back to its step when clicked.
KEEP is the number of transforms to keep, or `menu' to choose one."
  (propertize label
              'eprof-crumb keep
              'mouse-face 'highlight
              'help-echo (if (eq keep 'menu)
                             "mouse-1: choose a step to go back to"
                           "mouse-1: go back to this step")
              'local-map eprof-breadcrumb-map))

(defun eprof--breadcrumbs (state &optional width thread)
  "Return the description of STATE's thread, time range, transforms and filters.
Each transform is a breadcrumb that can be clicked to go back to it.
If WIDTH is given and the breadcrumbs are longer, the middle ones are
replaced by an ellipsis that offers them in a menu, as in the Firefox
Profiler.  THREAD, if given, is the thread to name instead of STATE's."
  (let* ((profile (eprof-state-profile state))
         (thread (or thread (eprof-state-thread state)))
         (root (concat
                (eprof--crumb
                 (upcase (substring
                          (symbol-name
                           (or (eprof-profile-mode profile) :cpu))
                          1))
                 0)
                " · "
                (eprof--header-menu
                 (if thread
                     (aref (eprof-profile-threads profile) thread)
                   "all threads")
                 'thread)
                (let ((range (eprof--range state)))
                  (if range
                      (concat " · "
                              (propertize
                               (eprof--header-menu
                                (concat "only "
                                        (eprof--range-label profile
                                                                  range))
                                'range)
                               'face 'eprof-timeline-selection))
                    ""))
                (eprof--gc-label state)))
         (crumbs (cl-loop for transform
                          in (reverse (eprof-state-transforms state))
                          for keep from 1
                          collect (eprof--crumb
                                   (eprof--transform-label transform
                                                                 profile)
                                   keep)))
         (separator " › ")
         (settings
          (delq nil
                (list (and (eprof-state-hide state)
                           (eprof--header-setting
                            (format "%s hidden"
                                    (eprof--hideable-label profile))
                            nil 'hidden "show"))
                      (and (eprof-state-filter state)
                           (eprof--header-setting
                            (format "filter: %S"
                                    (eprof--abbreviate
                                     (eprof-state-filter state) 24))
                            'filter 'clear-filter "clear"))
                      (and (eprof-state-search state)
                           (eprof--header-setting
                            (format "search: %S"
                                    (eprof--abbreviate
                                     (eprof-state-search state) 24))
                            'search 'clear-search "clear")))))
         (suffix (mapconcat (lambda (setting) (concat "  " setting))
                            settings ""))
         (all (mapconcat #'identity (cons root crumbs) separator)))
    (when (and width (> (+ (length all) (length suffix)) width) crumbs)
      ;; Keep the root and as many of the last crumbs as fit, and always
      ;; the last one.
      (let* ((tail (list (car (last crumbs))))
             (hidden (butlast crumbs))
             (ellipsis (lambda (n)
                         (eprof--crumb (format "… %d more" n) 'menu)))
             (length-of
              (lambda (tail hidden)
                (+ (length root) (length suffix)
                   (cl-loop for crumb in tail
                            sum (+ (length separator) (length crumb)))
                   (if hidden
                       (+ (length separator)
                          (length (funcall ellipsis (length hidden))))
                     0)))))
        (while (and hidden
                    (<= (funcall length-of (cons (car (last hidden))
                                                 tail)
                                 (butlast hidden))
                        width))
          (push (car (last hidden)) tail)
          (setq hidden (butlast hidden)))
        (setq all (mapconcat #'identity
                             (append (list root)
                                     (and hidden
                                          (list (funcall ellipsis
                                                         (length hidden))))
                                     tail)
                             separator))))
    (concat all suffix)))

(defvar eprof--table-sort)
(defvar eprof--marker-sort)
(defvar eprof--marker-table-columns)
(defvar eprof--tree-shift)

(defvar eprof-column-title-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] 'eprof-table-header-click)
    (define-key map [header-line mouse-2] 'eprof-table-header-click)
    map)
  "Keymap of the function table's column titles, which sort it.")

(defun eprof--column-titles ()
  "Return the column titles of the call tree or function table.
They are in the header line, so that they stay in view when scrolling."
  (cl-flet ((title (label) (propertize label 'face
                                       'eprof-column-title-face))
            (sort-title (label sort)
              (propertize label
                          'face (if (eq (if (eq eprof--view 'marker-table)
                                            eprof--marker-sort
                                          eprof--table-sort)
                                        sort)
                                    '(eprof-column-title-face underline)
                                  'eprof-column-title-face)
                          'eprof-sort sort
                          'mouse-face 'highlight
                          'help-echo "mouse-1: sort by this column"
                          'local-map eprof-column-title-map)))
    (pcase eprof--view
      (`table
       (format (eprof--table-columns)
               (sort-title "Self" 'self) (title "%")
               (sort-title "Total" 'total) (title "%")))
      (`marker-chart "")
      (`marker-table
       (format eprof--marker-table-columns
               (sort-title "Start" 'start) (sort-title "Duration" 'duration)))
      (_
       (format (eprof--tree-columns)
               (title "Total") (title "%")
               (if (eq eprof--view 'callers) "" (title "Self")))))))

(defun eprof--header-line ()
  "Return the header line of a call tree or function table.
It holds the column titles, then over the names, the view and the
breadcrumbs.  In the function table, it scrolls horizontally with the
text, as `tabulated-list-mode''s does."
  (if eprof--state
      (let* ((label
              (pcase eprof--view
                (`tree (concat
                        (eprof--header-menu
                         (if (eprof-state-inverted eprof--state)
                             "Inverted call tree"
                           "Call tree")
                         'view)
                        (if (> eprof--tree-shift 0)
                            (propertize (format " (shifted %d levels)"
                                                eprof--tree-shift)
                                        'face 'shadow)
                          "")
                        " · "))
                (`table (concat (eprof--header-menu "Function list" 'view)
                                " · "))
                (`marker-chart
                 (concat (eprof--header-menu "Marker chart" 'view) " · "))
                (`marker-table
                 (concat (eprof--header-menu "Marker table" 'view) " · "))
                (`callers (eprof--selected-label "Callers"))
                (`callees (eprof--selected-label "Callees"))
                (_ "")))
             (titles (eprof--column-titles))
             (header (concat titles label
                             (eprof--breadcrumbs
                              eprof--state
                              (- (window-body-width) (length titles)
                                 (length label) 1))))
             (hscroll (window-hscroll)))
        (concat (propertize " " 'display '(space :align-to 0))
                (eprof--escape
                 (substring header (min hscroll (length header))))))
    ""))

(defun eprof-table-header-click (event)
  "Sort the function table by the column whose title was clicked."
  (interactive "e")
  (let* ((posn (event-start event))
         (string (posn-string posn))
         (sort (and string (get-text-property (cdr string) 'eprof-sort
                                              (car string)))))
    (when sort
      (with-selected-window (posn-window posn)
        (if (eq eprof--view 'marker-table)
            (setq eprof--marker-sort sort)
          (setq eprof--table-sort sort))
        (eprof--refresh)))))

(defun eprof--select (state key)
  "Select the call node with KEY in STATE's views.
KEY is that of a node of the top-down call tree: the functions of the
stacks through it, innermost first.  As in the Firefox Profiler, the
call tree and flame graph share the selected call node: moving point
to a node in one selects it, and the other shows it."
  (setf (eprof-state-selection state) key))

(defun eprof--selection-remap (state transform)
  "Make STATE's selection follow TRANSFORM, about to be applied.
It goes where its node goes, or if TRANSFORM drops it, to the nearest
caller it keeps.  Remember it, for undoing TRANSFORM."
  (let ((key (eprof-state-selection state))
        (target nil))
    (push (cons (length (eprof-state-transforms state)) key)
          (eprof-state-selection-history state))
    (while (and key (not target))
      (setq target (eprof--tree-remap-key transform key nil)
            key (cdr key)))
    (eprof--select state target)))

(defun eprof--selection-restore (state step)
  "Restore STATE's selection from before transform STEP + 1."
  (let ((entry nil))
    (while (and (eprof-state-selection-history state)
                (>= (car (car (eprof-state-selection-history state))) step))
      (setq entry (pop (eprof-state-selection-history state))))
    (when (and entry (= (car entry) step))
      (eprof--select state (cdr entry)))))

(defvar-local eprof--selection-point nil
  "Where the current view last put point to show the selection, or
where point was when it last selected.  Until point moves from there,
the view does not select what is at point: that may be just the
nearest caller of the selected node that it shows.")

(defun eprof--pop-to (keep)
  "Go back to the step of the transforms where only KEEP were applied."
  (let* ((state (eprof--state))
         (transforms (eprof-state-transforms state)))
    (when (< keep (length transforms))
      (setf (eprof-state-transforms state)
            (nthcdr (- (length transforms) keep) transforms))
      (eprof--selection-restore state keep)
      (dolist (buffer (eprof--buffers state))
        (when (eq (buffer-local-value 'eprof--view buffer) 'tree)
          (with-current-buffer buffer
            (eprof--tree-restore keep))))
      (eprof--invalidate))))

(defun eprof-pop-to-transform (keep)
  "Go back to a step of the transforms, chosen in the minibuffer.
The steps are the breadcrumbs of the header line, which can be clicked
too."
  (interactive
   (let* ((state (eprof--state))
          (profile (eprof-state-profile state))
          (choices (cons (cons "0: no transforms" 0)
                         (cl-loop for transform
                                  in (reverse (eprof-state-transforms
                                               state))
                                  for keep from 1
                                  collect (cons (format "%d: %s" keep
                                                        (eprof--transform-label
                                                         transform profile))
                                                keep)))))
     (when (null (cdr choices))
       (user-error "No transforms"))
     (list (cdr (assoc (completing-read "Go back to: " (reverse choices) nil t
                                        nil nil (car (car (last choices 2))))
                       choices)))))
  (eprof--pop-to keep))

(defun eprof-breadcrumb-click (event)
  "Do what was clicked on in the header line.
Go back to the step of a breadcrumb, open a menu, or change or clear the
filter or the search."
  (interactive "e")
  (let* ((posn (event-start event))
         (string (posn-string posn))
         (keep (and string
                    (get-text-property (cdr string) 'eprof-crumb
                                       (car string)))))
    (with-selected-window (posn-window posn)
      (pcase keep
        (`menu (call-interactively 'eprof-pop-to-transform))
        (`view (popup-menu (eprof--view-menu) event))
        (`thread (popup-menu (eprof--thread-menu) event))
        (`range (popup-menu (eprof--range-menu) event))
        (`filter (call-interactively 'eprof-filter))
        (`clear-filter (eprof-filter ""))
        (`search (call-interactively 'eprof-search))
        (`clear-search (eprof-search ""))
        (`hidden (eprof-toggle-hidden-frames))
        ((pred integerp) (eprof--pop-to keep))))))

(defun eprof--no-samples-text (state &optional thread)
  "Return text that says why STATE's views show no samples.
It lists what is left out, and the keys that change that.  THREAD, if
given, is the thread shown instead of STATE's."
  (let* ((profile (eprof-state-profile state))
         (thread (or thread (eprof-state-thread state)))
         (range (eprof--range state))
         (transforms (eprof-state-transforms state))
         (filter (eprof-state-filter state))
         (reasons
          (delq
           nil
           (list
            (and thread (> (length (eprof-profile-threads profile)) 1)
                 (format "only thread %s: \\[eprof-select-thread] chooses another"
                         (aref (eprof-profile-threads profile) thread)))
            (and range
                 (format "only %s: \\[eprof-timeline-zoom-out] goes back"
                         (eprof--range-label profile range)))
            (and transforms
                 (format "%s%s: \\[eprof-pop-transform] undoes it"
                         (eprof--transform-label (car transforms) profile)
                         (if (cdr transforms)
                             (format ", after %d more" (length (cdr transforms)))
                           "")))
            (and filter
                 (format "filter %S: \\[eprof-filter] changes it" filter))
            (and (eprof-state-hide state)
                 (eprof--hideable-label profile)
                 (format "%s frames hidden: \\[eprof-toggle-hidden-frames] \
shows them"
                         (eprof--hideable-label profile)))))))
    (concat "  No samples" (if reasons " with:" "") "\n"
            (mapconcat (lambda (reason)
                         (concat "    "
                                 (substitute-command-keys
                                  (concat "\\<eprof-view-common-map>" reason))
                                 "\n"))
                       reasons ""))))

(defun eprof--selected-label (label)
  (let ((selected (eprof-state-selected eprof--state)))
    (if selected
        (format "%s of %s · " label
                (eprof--display-name
                 (eprof-state-profile eprof--state) selected))
      (format "%s · " label))))

(defun eprof--invalidate ()
  "Forget the cached samples and update every profile view."
  (let ((state (eprof--state)))
    (setf (eprof-state-samples state) :none
          (eprof-state-chart state) :none))
  (eprof--refresh-all))

(defun eprof--refresh-all (&optional all)
  "Redisplay the buffers of the current profile, or with ALL, of every one."
  (dolist (buffer (eprof--buffers (unless all (eprof--state))))
    (with-current-buffer buffer
      (eprof--refresh))))

(defun eprof--refresh ()
  "Redisplay the profile view in the current buffer."
  (pcase eprof--view
    (`tree (eprof--tree-refresh))
    ((or `callers `callees) (eprof--side-refresh))
    (`table (eprof--table-refresh))
    (`timeline (eprof--strip-refresh))
    (`marker-chart (eprof--marker-chart-refresh))
    (`marker-table (eprof--marker-table-refresh))
    ((or `flamegraph `stack-chart) (eprof--flamegraph-refresh))))

(defun eprof--context ()
  "Return what is at point in a profile view, as a plist.
:function is the function id, and :path the vector of function ids from
the root of the main call tree to the node at point, when there is one;
:inverted tells if that tree is inverted."
  (cond
   ((derived-mode-p 'eprof-tree-mode)
    (let ((node (get-text-property (point) 'eprof-node)))
      (when node
        (list :function (eprof-node-func node)
              :path (and (eq eprof--view 'tree)
                         (vconcat (reverse (eprof--node-key node))))
              :inverted (and (eq eprof--view 'tree)
                             (eprof-state-inverted (eprof--state)))))))
   ((derived-mode-p 'eprof-table-mode)
    (let ((f (get-text-property (point) 'eprof-function)))
      (when f (list :function f))))
   ((memq eprof--view '(flamegraph stack-chart))
    (let ((node (eprof-flamegraph-node-at-point)))
      (when node
        (let ((path '()))
          (while (and node (profiler-calltree-entry node))
            (push (eprof--calltree-function node) path)
            (setq node (profiler-calltree-parent node)))
          ;; There is nothing to do with a GC.
          (unless (memq nil path)
            (list :function (car (last path)) :path (vconcat path)))))))
   (t
    (let ((node (eprof-flamegraph-node-at-point)))
      (when node
        (list :function (eprof--calltree-function node)))))))

(defun eprof--function-at-point ()
  (or (plist-get (eprof--context) :function)
      (user-error "No function at point")))

(defun eprof--path-at-point ()
  (let ((context (eprof--context)))
    (unless (plist-get context :path)
      (user-error "No call node at point; use the call tree or a graph"))
    context))

(defun eprof--push-transform (transform)
  (let ((state (eprof--state)))
    (eprof--selection-remap state transform)
    (push transform (eprof-state-transforms state))
    ;; Keep the call trees' point and expanded nodes where they went.
    (dolist (buffer (eprof--buffers state))
      (when (eq (buffer-local-value 'eprof--view buffer) 'tree)
        (with-current-buffer buffer
          (eprof--tree-remap transform))))
    (eprof--invalidate)
    (let ((label (eprof--transform-label transform
                                               (eprof--profile))))
      (if (eprof--samples state)
          (message "%s" label)
        (message "%s left no samples; %s goes back"
                 label
                 (substitute-command-keys
                  "\\<eprof-view-common-map>\\[eprof-pop-transform]"))))))

(defun eprof-focus-subtree ()
  "Show only the call node at point and what it calls (\"Focus on subtree\").
In the inverted tree, show only the samples whose stacks end with the
node's path, from that node's function out."
  (interactive)
  (let ((context (eprof--path-at-point)))
    (eprof--push-transform
     (list 'focus-subtree (plist-get context :path)
           (and (plist-get context :inverted) t)))))

(defun eprof-focus-function ()
  "Show only the function at point and its callees, merging all its calls."
  (interactive)
  (eprof--push-transform
   (list 'focus-function (eprof--function-at-point))))

(defun eprof-merge-function ()
  "Remove the function at point from every stack, charging its self
time to its callers."
  (interactive)
  (eprof--push-transform
   (list 'merge-function (eprof--function-at-point))))

(defun eprof-merge-call-node ()
  "Remove the call node at point, charging its self time to its caller.
Other calls of the same function are kept."
  (interactive)
  (let ((context (eprof--path-at-point)))
    (when (plist-get context :inverted)
      (user-error "Cannot merge a call node of the inverted tree"))
    (eprof--push-transform
     (list 'merge-call-node (plist-get context :path)))))

(defun eprof-drop-function ()
  "Drop every sample with the function at point on its stack."
  (interactive)
  (eprof--push-transform
   (list 'drop-function (eprof--function-at-point))))

(defun eprof-collapse-function-subtree ()
  "Charge everything the function at point calls to the function itself."
  (interactive)
  (eprof--push-transform
   (list 'collapse-function-subtree (eprof--function-at-point))))

(defun eprof-collapse-recursion ()
  "Collapse recursive calls of the function at point into one, even
through other functions."
  (interactive)
  (eprof--push-transform
   (list 'collapse-recursion (eprof--function-at-point))))

(defun eprof-collapse-direct-recursion ()
  "Collapse direct recursive calls of the function at point into one."
  (interactive)
  (eprof--push-transform
   (list 'collapse-direct-recursion (eprof--function-at-point))))

(defun eprof-collapse-group ()
  "Collapse consecutive frames from the group of the function at point.
Groups are packages, libraries, modules or files, depending on where
the profile came from."
  (interactive)
  (let* ((profile (eprof--profile))
         (group (eprof--function-group
                 profile (eprof--function-at-point))))
    (unless group
      (user-error "This function belongs to no %s"
                  (eprof-profile-group-label profile)))
    (eprof--push-transform
     (list 'collapse-group group
           (eprof--group-function profile group)))))

(defun eprof-pop-transform (&optional all)
  "Undo the last call tree transform.
With prefix argument ALL, undo all of them.  Time ranges are undone by
\\<eprof-view-common-map>\\[eprof-timeline-zoom-out] instead."
  (interactive "P")
  (let* ((state (eprof--state))
         (n (length (eprof-state-transforms state))))
    (cond ((> n 0) (eprof--pop-to (if all 0 (1- n))))
          ((eprof--range state)
           (message "No transforms; %s undoes the time range"
                    (substitute-command-keys
                     "\\<eprof-view-common-map>\\[eprof-timeline-zoom-out]")))
          (t (message "No transforms")))))

(defun eprof-filter (string)
  "Show only the samples whose stack has a function matching STRING.
STRING holds comma-separated terms, matched ignoring case against the
function names.  An empty STRING removes the filter."
  (interactive
   (list (read-string "Filter stacks (empty to clear): "
                      (eprof-state-filter (eprof--state)))))
  (setf (eprof-state-filter (eprof--state))
        (if (equal string "") nil string))
  (eprof--invalidate))

(defun eprof-search (string)
  "Highlight the functions matching STRING in every profile view.
The call tree expands to reveal them, the flame graph dims other frames,
and the function table lists only matching functions.  STRING holds
comma-separated terms, matched ignoring case.  An empty STRING ends the
search."
  (interactive
   (list (read-string "Search functions (empty to clear): "
                      (eprof-state-search (eprof--state)))))
  (setf (eprof-state-search (eprof--state))
        (if (equal string "") nil string))
  (eprof--refresh-all)
  (when (and (derived-mode-p 'eprof-tree-mode)
             (eprof-state-search (eprof--state))
             (not (get-text-property (point) 'eprof-match)))
    (eprof-next-match)))

(defun eprof--search-flags ()
  (let ((search (eprof-state-search (eprof--state))))
    (and search (eprof--name-matcher (eprof--profile) search))))

(defun eprof-toggle-hidden-frames ()
  "Toggle whether stacks include the frames that the profile can hide.
These are those of the profiler itself, for example: for profiles
fetched from a Lisp through SLIME, those of Swank."
  (interactive)
  (let* ((state (eprof--state))
         (label (or (eprof--hideable-label
                     (eprof-state-profile state))
                    (user-error "This profile has no frames to hide"))))
    (setf (eprof-state-hide state)
          (not (eprof-state-hide state)))
    (message "%s frames %s" label
             (if (eprof-state-hide state) "hidden" "shown"))
    (eprof--invalidate)))

(defun eprof-select-thread ()
  "Choose the thread whose samples the views show.
Clicking the thread in the header line does too."
  (interactive)
  (let* ((choices (eprof--thread-choices))
         (choice (completing-read "Thread: " choices nil t)))
    (eprof--set-thread (cdr (assoc choice choices)))))

(defun eprof-reload ()
  "Fetch the profile again, dropping transforms and filters.
Show it in the current view, or from the callers and callees, the
function list.  This works for profiles whose backend can fetch them
again, such as those from a Lisp, which fetch its latest profile."
  (interactive)
  (let ((view (pcase eprof--view
                ((or `callers `callees `nil) 'table)
                (view view))))
    (eprof--refetch
     (eprof--current-state)
     (lambda (state)
       (eprof--show
        (if (and (eq view 'stack-chart)
                 (not (eprof--times-known-p
                       (eprof-state-profile state))))
            'tree
          view)
        state)))))

;;; A profile can take up the whole frame, and give it back.

(defvar eprof--window-layouts (make-hash-table :test 'eq :weakness 'key)
  "The window layouts from before a profile filled a frame, by frame.
They are (BUFFER CONFIGURATION . SIDE-WINDOWS), with the profile's main
buffer and the rest from `eprof--window-layout'.")

(defun eprof--side-windows (state)
  "Return the windows beside STATE's main one in the selected frame.
They are those of the timeline, the callers and the callees."
  (delq nil (mapcar (lambda (part) (eprof--part-window state part))
                    '(timeline callers callees))))

(defun eprof--window-layout (state)
  "Return the selected frame's windows, for `eprof--restore-layout'.
The result is (FRAME CONFIGURATION . SIDE-WINDOWS), with STATE's side
windows, whose buffers may be gone by the time it is restored."
  (cons (selected-frame)
        (cons (current-window-configuration)
              (eprof--side-windows state))))

(defun eprof--help-buffer (state)
  "Return the help buffer if it describes a function of STATE's profile.
It may be of the profile fetched before it from the same program."
  (let* ((help (get-buffer "*Help*"))
         (other (and help (buffer-local-value 'eprof--state help))))
    (and other
         (equal (eprof-state-name other) (eprof-state-name state))
         help)))

(defun eprof--other-windows (state)
  "Return the selected frame's windows that aren't of STATE's profile.
Leave out those that \\[delete-other-windows] would keep too."
  (let* ((buffer (eprof--part-buffer state))
         (help (eprof--help-buffer state))
         (main (if (eq (window-buffer) buffer)
                   (selected-window)
                 (get-buffer-window buffer)))
         (ours (cons main (eprof--side-windows state))))
    (when help
      (push (get-buffer-window help) ours))
    (cl-remove-if (lambda (window)
                    (or (memq window ours)
                        (equal (buffer-name (window-buffer window))
                               " *transient*")
                        (window-parameter window 'no-delete-other-windows)))
                  (window-list nil 'no-minibuffer))))

(defun eprof--full-frame-p (state)
  "Return true if STATE's profile was made to fill the selected frame.
It is not if other windows were opened since."
  (let ((buffer (eprof--part-buffer state)))
    (and buffer
         (eq buffer (car (gethash (selected-frame)
                                  eprof--window-layouts)))
         (get-buffer-window buffer)
         (null (eprof--other-windows state)))))

(defun eprof--fill-frame (state layout)
  "Delete the selected frame's windows that aren't of STATE's profile.
Keep LAYOUT, a `eprof--window-layout', to go back to."
  (puthash (selected-frame)
           ;; The profile may have been shown in another frame.
           (cons (eprof--part-buffer state)
                 (cdr (if (eq (car layout) (selected-frame))
                          layout
                        (eprof--window-layout state))))
           eprof--window-layouts)
  (dolist (window (eprof--other-windows state))
    (ignore-errors (delete-window window))))

(defun eprof--restore-layout ()
  "Bring back the windows from before a profile filled the selected frame.
Leave out the profile's side windows, as they may have changed."
  (let ((layout (cdr (gethash (selected-frame) eprof--window-layouts))))
    (remhash (selected-frame) eprof--window-layouts)
    (when layout
      (set-window-configuration (car layout))
      (dolist (window (cdr layout))
        (when (window-live-p window)
          (set-window-dedicated-p window nil)
          (ignore-errors (delete-window window)))))))

(defun eprof-toggle-full-frame ()
  "Make the profile take up the whole frame, or bring the other windows back.
The timeline and a function's callers and callees stay.  See
`eprof-full-frame' to always open profiles that way."
  (interactive)
  (let* ((state (eprof--state))
         (buffer (eprof--part-buffer state))
         (window (eprof--part-window state))
         (full (eprof--full-frame-p state)))
    (unless window
      (user-error "The profile's view is not shown"))
    (if (not (or full (eprof--other-windows state)))
        (message "The profile already takes up the whole frame")
      (let ((point (window-point window))
            (layout (eprof--window-layout state))
            (selected (and (eprof--part-buffer state 'callers)
                           (eprof-state-selected state))))
        (if full
            (progn
              (eprof--restore-layout)
              ;; It wasn't shown there if it opened in the whole frame.
              (pop-to-buffer buffer))
          (select-window window)
          ;; Lay them out again, to share the new space evenly.
          (dolist (part '(callers callees))
            (let ((side (eprof--part-window state part)))
              (when side (delete-window side))))
          (eprof--fill-frame state layout))
        (if selected
            (eprof--show-callers-callees selected)
          (eprof--strip-show state))
        (with-current-buffer buffer
          (goto-char point)
          (set-window-point (get-buffer-window buffer) point))
        (unless full
          (message "%s" (substitute-command-keys "\
\\<eprof-view-common-map>\\[eprof-toggle-full-frame] \
brings the other windows back")))))))

(defun eprof-quit (&optional kill)
  "Quit the profile view, and the windows that came with it.
Those are its timeline, a function's callers and callees, and the last
function description; their buffers are killed.  With prefix argument
KILL, kill the view's buffer too.  If the profile took up the whole
frame, bring back the windows from before.

From the callers or callees, quit just those, for the function list."
  (interactive "P")
  (let* ((state (eprof--state))
         (help (eprof--help-buffer state))
         (buffer (current-buffer))
         (full (eprof--full-frame-p state)))
    (if (memq eprof--view '(callers callees))
        (progn
          (setf (eprof-state-selected state) nil)
          (eprof--show 'table state))
      ;; First, as it may have taken the window of the callers or callees.
      (when help
        (dolist (window (get-buffer-window-list help nil t))
          (quit-window nil window))
        (kill-buffer help))
      (eprof--kill-sides state)
      (when (eprof-state-selected state)
        (setf (eprof-state-selected state) nil)
        (eprof--refresh))
      (eprof--strip-delete state)
      (if (not full)
          (progn
            ;; Other windows were opened since, if it ever was.
            (remhash (selected-frame) eprof--window-layouts)
            (quit-window kill))
        (eprof--restore-layout)
        (let ((window (get-buffer-window buffer)))
          (cond (window (quit-window kill window))
                (kill (kill-buffer buffer))
                (t (bury-buffer buffer))))))))

(defun eprof-copy-function-name ()
  "Copy the name of the function at point to the kill ring."
  (interactive)
  (let ((name (eprof--function-name (eprof--profile)
                                          (eprof--function-at-point))))
    (kill-new name)
    (message "Copied %s" name)))

(defun eprof-view-source ()
  "Show the source of the function at point.
How depends on where the profile came from: for one fetched from a
Lisp, ask the Lisp where the function is defined.  For a profile loaded
from a file, use the location saved with it, if its file is on this
machine."
  (interactive)
  (eprof--show-source (eprof--function-at-point)))

(defun eprof--show-source (id)
  (let ((state (eprof--state)))
    (eprof-backend-show-source (eprof--backend state)
                                     (eprof-state-profile state)
                                     id)))

(defun eprof-disassemble ()
  "Disassemble the function at point.
Only profiles fetched from a program that is still running, such as a
Lisp, can do this."
  (interactive)
  (let ((state (eprof--state)))
    (eprof-backend-disassemble (eprof--backend state)
                                     (eprof-state-profile state)
                                     (eprof--function-at-point))))

;;;;; Menus
;;;
;;; With transient (built into Emacs 28 and later), `?' opens a menu of
;;; the profile views' commands, and `x', `E' and `,' others that it leads
;;; to.  The menus are defined the
;;; first time they are used, so that this file compiles and loads
;;; without transient.

(defvar eprof-chart-markers)
(defvar eprof-display-map)
(defvar eprof-export-map)
(defvar eprof-transform-map)
(defvar eprof-marker-transform-map)

(defun eprof--menu-buffer ()
  "Return the buffer a menu was opened from."
  (or (bound-and-true-p transient--original-buffer) (current-buffer)))

(defun eprof--menu-tree-p ()
  (with-current-buffer (eprof--menu-buffer)
    (derived-mode-p 'eprof-tree-mode)))

(defun eprof--menu-table-p ()
  (with-current-buffer (eprof--menu-buffer)
    (derived-mode-p 'eprof-table-mode)))

(defun eprof--menu-flamegraph-p ()
  (with-current-buffer (eprof--menu-buffer)
    (bound-and-true-p eprof-graph-mode)))

(defun eprof--menu-marker-p ()
  (with-current-buffer (eprof--menu-buffer)
    (derived-mode-p 'eprof-marker-mode)))

(defun eprof--menu-graph-zooms-p ()
  "Whether the menu was opened from a graph of callers or callees."
  (with-current-buffer (eprof--menu-buffer)
    (memq eprof--view '(callers callees))))

(defun eprof--menu-view-p (view)
  "Whether the menu was opened from VIEW."
  (with-current-buffer (eprof--menu-buffer)
    (eq eprof--view view)))

(defun eprof--menu-inverted-text ()
  (if (with-current-buffer (eprof--menu-buffer)
        (eprof-state-inverted (eprof--state)))
      "top-down tree"
    "inverted tree"))

(defun eprof--menu-hideable ()
  "Return what the profile can hide, or nil."
  (with-current-buffer (eprof--menu-buffer)
    (and eprof--state
         (eprof--hideable-label (eprof--profile)))))

(defun eprof--menu-hide-text ()
  (format "%s %s frames"
          (if (with-current-buffer (eprof--menu-buffer)
                (eprof-state-hide (eprof--state)))
              "show"
            "hide")
          (eprof--menu-hideable)))

(defun eprof--menu-option (text predicate)
  "Return a function that describes an option as TEXT and its value.
PREDICATE is called in the buffer of the view to find the value."
  (lambda ()
    (let ((on (with-current-buffer (eprof--menu-buffer)
                (funcall predicate))))
      (concat (format "%-38s" text)
              (propertize (if on "[on]" "[off]")
                          'face (if on 'transient-value
                                  'transient-inactive-value))))))

(defun eprof--define-menus ()
  "Define the transient menus, unless they are."
  (unless (fboundp 'eprof--menu)
    (require 'transient)
    (eval
     `(progn
        (transient-define-prefix eprof--transform-menu ()
          "Transform the stacks shown by the profile views."
          [["Focus and merge"
            :if-not eprof--menu-marker-p
            ("f" "focus function" eprof-focus-function)
            ("F" "focus call node" eprof-focus-subtree)
            ("m" "merge function" eprof-merge-function)
            ("M" "merge call node" eprof-merge-call-node)]
           ["Drop and collapse"
            :if-not eprof--menu-marker-p
            ("d" "drop samples with function" eprof-drop-function)
            ("c" "collapse subtree" eprof-collapse-function-subtree)
            ("r" "collapse recursion" eprof-collapse-recursion)
            ("R" "collapse direct recursion" eprof-collapse-direct-recursion)
            ("C" "collapse group" eprof-collapse-group)]
           ["Markers"
            :if eprof--menu-marker-p
            ("k" eprof-marker-keep-samples
             :description eprof--marker-keep-text)]])
        (transient-define-prefix eprof--export-menu ()
          "Save the profile, or open it in other programs."
          ["Export"
           ("e" "to a file..." eprof-export)
           ("f" "open in Firefox Profiler" eprof-firefox-profiler)
           ("s" "open in speedscope" eprof-speedscope)])
        (transient-define-prefix eprof--display-menu ()
          "Change how profiles are displayed."
          ["Display"
           ,@(cl-loop
              for (key command text predicate)
              in `(("z" eprof-toggle-full-frame "full frame"
                    ,(lambda () (eprof--full-frame-p (eprof--state))))
                   ("|" eprof-toggle-callers-callees-graphs
                    "callers and callees as flame graphs"
                    eprof--side-graphs-p)
                   ("e" eprof-toggle-chart-markers
                    "markers above the stack chart"
                    ,(lambda () eprof-chart-markers))
                   ("i" eprof-flame-graph-toggle-orientation
                    "flame graph bottom-up"
                    ,(lambda () (eq eprof-flame-graph-orientation
                                    'bottom-up)))
                   ("l" eprof-toggle-downcase-names "lower-case names"
                    ,(lambda () eprof-downcase-names))
                   ("h" eprof-toggle-highlight-line "highlight line"
                    ,(lambda () eprof-highlight-line))
                   ("s" eprof-toggle-stripes "stripes"
                    ,(lambda () eprof-stripes)))
              collect (list key command
                            :description (eprof--menu-option text predicate)
                            :transient t))
           ("C" "customize..." eprof-customize)])
        (transient-define-prefix eprof--timeline-menu ()
          "Commands of the timeline."
          [["Time"
            ("C-SPC" "start selecting" eprof-timeline-mark)
            ("S-<left>" "select back" eprof-timeline-extend-backward)
            ("S-<right>" "select forward" eprof-timeline-extend-forward)
            ("RET" "zoom in" eprof-timeline-zoom)
            ("l" "undo selection or zoom" eprof-timeline-zoom-out)
            ("c" "clear" eprof-timeline-cancel)]
           ["Threads"
            ("SPC" "this one or all" eprof-timeline-select-thread)
            ("t" "choose..." eprof-select-thread)]]
          [["Views"
            ("1" "call tree" eprof-timeline-run-in-view)
            ("2" "flame graph" eprof-timeline-run-in-view)
            ("3" "function list" eprof-timeline-run-in-view)
            ("4" "stack chart" eprof-timeline-run-in-view)
            ("5" "marker chart" eprof-timeline-run-in-view)
            ("6" "marker table" eprof-timeline-run-in-view)
            ("o" "go to view" eprof-other-view)
            ("0" "hide timeline" eprof-timeline)]
           ["Samples"
            ("/" "filter..." eprof-filter)
            ("s" "search..." eprof-search)
            ("H" eprof-toggle-hidden-frames
             :if eprof--menu-hideable
             :description eprof--menu-hide-text)
            ("DEL" "undo transform" eprof-pop-transform)]
           ["Profile"
            ("G" "fetch again" eprof-timeline-run-in-view)
            ("L" "load..." eprof-timeline-run-in-view)
            ("E" "export..." eprof-timeline-run-in-view)
            ("," "display..." eprof-timeline-run-in-view)
            ("h" "all keys" describe-mode)
            ("q" "quit" eprof-timeline-run-in-view)]])
        (transient-define-prefix eprof--menu ()
          "Commands of the profile views."
          [["Views"
            ("1" "call tree" eprof-call-tree)
            ("2" "flame graph" eprof-flame-graph)
            ("3" "function list" eprof-function-list)
            ("4" "stack chart" eprof-stack-chart)
            ("5" "marker chart" eprof-marker-chart)
            ("6" "marker table" eprof-marker-table)
            ("0" "timeline" eprof-timeline)]
           ["Samples"
            ("/" "filter..." eprof-filter)
            ("s" "search..." eprof-search)
            ("t" "thread..." eprof-select-thread)
            ("H" eprof-toggle-hidden-frames
             :if eprof--menu-hideable
             :description eprof--menu-hide-text)
            ("l" "undo time range" eprof-timeline-zoom-out)
            ("DEL" "undo transform" eprof-pop-transform)
            ("B" "undo several..." eprof-pop-to-transform)]
           ["Function at point"
            :if-not eprof--menu-marker-p
            ("x" "transform..." eprof--transform-menu)
            ("=" "describe" eprof-describe-function)
            ("S" "callers and callees" eprof-callers-and-callees)
            ("v" "source" eprof-view-source)
            ("D" "disassemble" eprof-disassemble)
            ("w" "copy name" eprof-copy-function-name)]]
          [["Call tree"
            :if eprof--menu-tree-p
            ("TAB" "expand or collapse" eprof-tree-toggle)
            ("<backtab>" "cycle whole tree" eprof-tree-cycle-global)
            ("*" "expand all below" eprof-tree-expand-all)
            ("i" eprof-tree-toggle-inverted
             :if ,(lambda () (eprof--menu-view-p 'tree))
             :description eprof--menu-inverted-text)]
           ["Function list"
            :if eprof--menu-table-p
            ("RET" "callers and callees" eprof-table-select)
            ("O" "sort by next column" eprof-table-cycle-sort)]
           ["Graph"
            :if eprof--menu-flamegraph-p
            ("RET" eprof-graph-return
             :description
             ,(lambda ()
                (if (eprof--menu-graph-zooms-p)
                    "zoom in"
                  "focus on call node")))
            ("u" "zoom out" eprof-flamegraph-zoom-out
             :if eprof--menu-graph-zooms-p)
            ("U" "reset zoom" eprof-flamegraph-zoom-reset
             :if eprof--menu-graph-zooms-p)
            ("i" "flip" eprof-flame-graph-toggle-orientation
             :if ,(lambda () (eprof--menu-view-p 'flamegraph)))]
           ["Marker at point"
            :if eprof--menu-marker-p
            ("RET" "zoom into its time" eprof-marker-zoom)
            ("SPC" "select its time" eprof-marker-select)
            ("[" "select from its start" eprof-marker-select-from-start)
            ("}" "select from its end" eprof-marker-select-from-end)
            ("{" "select up to its start" eprof-marker-select-to-start)
            ("]" "select up to its end" eprof-marker-select-to-end)
            ("x" "transform..." eprof--transform-menu)
            ("w" "copy description" eprof-marker-copy-description)
            ("O" "sort by next column" eprof-marker-cycle-sort
             :if ,(lambda () (eprof--menu-view-p 'marker-table)))]
           ["Profile"
            ("G" "fetch again" eprof-reload)
            ("L" "load..." eprof-find-file)
            ("E" "export..." eprof--export-menu)
            ("," "display..." eprof--display-menu)
            ("h" "all keys" describe-mode)]]))
     t)))

(defun eprof--open-menu (menu map text)
  "Open MENU, a transient one.
Without transient, show TEXT and read one key of MAP instead."
  (if (require 'transient nil t)
      (progn (eprof--define-menus)
             (call-interactively menu))
    (message "%s" text)
    (set-transient-map map)))

(defun eprof-menu ()
  "Show a menu of the commands of the profile views.
Without transient, which Emacs 27 lacks, describe the mode instead."
  (interactive)
  (if (require 'transient nil t)
      (progn (eprof--define-menus)
             (call-interactively 'eprof--menu))
    (describe-mode)))

(defun eprof-timeline-menu ()
  "Show a menu of the timeline's commands.
Without transient, which Emacs 27 lacks, describe the mode instead."
  (interactive)
  (if (require 'transient nil t)
      (progn (eprof--define-menus)
             (call-interactively 'eprof--timeline-menu))
    (describe-mode)))

(defun eprof-transform-menu ()
  "Choose a transform to apply to the function or call node at point.
In the marker views, offer the one about markers instead.
Use a transient menu if available, otherwise read one key of
`eprof-transform-map', or `eprof-marker-transform-map'."
  (interactive)
  (if (derived-mode-p 'eprof-marker-mode)
      (eprof--open-menu
       'eprof--transform-menu eprof-marker-transform-map
       "Transform: k keep samples inside markers, DEL undo, b back")
    (eprof--open-menu
     'eprof--transform-menu eprof-transform-map
     "Transform: f/F focus, m/M merge, d drop, c/r/R/C collapse, \
DEL undo, b back")))

(defun eprof-export-menu ()
  "Choose how to export the profile: to a file, or to another program.
Use a transient menu if available, otherwise read one key of
`eprof-export-map'."
  (interactive)
  (eprof--open-menu
   'eprof--export-menu eprof-export-map
   "Export: e to a file, f Firefox Profiler, s speedscope"))

(defun eprof-display-menu ()
  "Choose how profiles are displayed.
Use a transient menu if available, otherwise read one key of
`eprof-display-map'."
  (interactive)
  (eprof--open-menu
   'eprof--display-menu eprof-display-map
   "Toggle: z full frame, | side graphs, e markers, i orientation, \
l lower case, h highlight, s stripes; C customize"))

(defun eprof-customize ()
  "Customize the options of the profile views."
  (interactive)
  (customize-group 'eprof))

(defvar eprof-export-map
  (let ((map (make-sparse-keymap)))
    (define-key map "e" 'eprof-export)
    (define-key map "f" 'eprof-firefox-profiler)
    (define-key map "s" 'eprof-speedscope)
    map)
  "Keymap of the ways to export a profile.")

(defvar eprof-display-map
  (let ((map (make-sparse-keymap)))
    (define-key map "z" 'eprof-toggle-full-frame)
    (define-key map "|" 'eprof-toggle-callers-callees-graphs)
    (define-key map "e" 'eprof-toggle-chart-markers)
    (define-key map "i" 'eprof-flame-graph-toggle-orientation)
    (define-key map "l" 'eprof-toggle-downcase-names)
    (define-key map "h" 'eprof-toggle-highlight-line)
    (define-key map "s" 'eprof-toggle-stripes)
    (define-key map "C" 'eprof-customize)
    map)
  "Keymap of the display options.")

(defvar eprof-transform-map
  (let ((map (make-sparse-keymap)))
    (define-key map "f" 'eprof-focus-function)
    (define-key map "F" 'eprof-focus-subtree)
    (define-key map "m" 'eprof-merge-function)
    (define-key map "M" 'eprof-merge-call-node)
    (define-key map "d" 'eprof-drop-function)
    (define-key map "c" 'eprof-collapse-function-subtree)
    (define-key map "r" 'eprof-collapse-recursion)
    (define-key map "R" 'eprof-collapse-direct-recursion)
    (define-key map "C" 'eprof-collapse-group)
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map "b" 'eprof-pop-to-transform)
    map)
  "Keymap of the call tree transforms, with the Firefox Profiler's keys.")

(defvar eprof-marker-transform-map
  (let ((map (make-sparse-keymap)))
    (define-key map "k" 'eprof-marker-keep-samples)
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map "b" 'eprof-pop-to-transform)
    map)
  "Keymap of the transforms of the marker views.")

(defvar eprof-view-common-map
  (let ((map (make-sparse-keymap)))
    (define-key map "x" 'eprof-transform-menu)
    (define-key map "?" 'eprof-menu)
    ;; Backspace undoes a transform, as in the Firefox Profiler.  Bind
    ;; the Delete key too, lest it try to delete text.
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map [backspace] 'eprof-pop-transform)
    (define-key map [delete] 'eprof-pop-transform)
    (define-key map [deletechar] 'eprof-pop-transform)
    (define-key map "l" 'eprof-timeline-zoom-out)
    (define-key map "B" 'eprof-pop-to-transform)
    (define-key map "1" 'eprof-call-tree)
    (define-key map "2" 'eprof-flame-graph)
    (define-key map "3" 'eprof-function-list)
    (define-key map "4" 'eprof-stack-chart)
    (define-key map "5" 'eprof-marker-chart)
    (define-key map "6" 'eprof-marker-table)
    (define-key map "0" 'eprof-timeline)
    (define-key map "e" 'eprof-toggle-chart-markers)
    (define-key map "o" 'eprof-other-view)
    (define-key map "z" 'eprof-toggle-full-frame)
    (define-key map "|" 'eprof-toggle-callers-callees-graphs)
    (define-key map "E" 'eprof-export-menu)
    (define-key map "," 'eprof-display-menu)
    (define-key map "L" 'eprof-find-file)
    (define-key map "=" 'eprof-describe-function)
    (define-key map "/" 'eprof-filter)
    (define-key map "s" 'eprof-search)
    (define-key map "t" 'eprof-select-thread)
    (define-key map "H" 'eprof-toggle-hidden-frames)
    (define-key map "S" 'eprof-callers-and-callees)
    (define-key map "w" 'eprof-copy-function-name)
    (define-key map "v" 'eprof-view-source)
    (define-key map (kbd "M-.") 'eprof-view-source)
    (define-key map "D" 'eprof-disassemble)
    (define-key map "G" 'eprof-reload)
    (define-key map "q" 'eprof-quit)
    (define-key map "h" 'describe-mode)
    ;; The transforms, on the Firefox Profiler's keys.
    (cl-loop for key in '("f" "F" "m" "M" "d" "c" "r" "R" "C")
             do (define-key map key (lookup-key eprof-transform-map key)))
    map)
  "Keys shared by every profile view, flame graphs and stack charts included.
In flame graphs, they take precedence over `eprof-flamegraph-mode''s:
source is on \\`v' and \\`M-.', and descriptions on \\`=', as in the
other views, while zooming forward moves to \\`]'.")

(defvar eprof-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap eprof-view-common-map
                                                 special-mode-map))
    (define-key map "n" 'next-line)
    (define-key map "p" 'previous-line)
    map))

(define-derived-mode eprof-view-mode special-mode "eprof"
  "Parent mode of the profile views."
  (setq truncate-lines t
        buffer-undo-list t
        header-line-format '(:eval (eprof--header-line)))
  ;; A flame graph that the buffer showed took its windows' left fringe.
  (dolist (window (get-buffer-window-list nil nil t))
    (when (eql (car (window-fringes window)) 0)
      (set-window-fringes window nil nil))))

(defun eprof--stripe-face ()
  "Return the face of every other line, or nil if there are no stripes.
See `eprof-stripes' and `eprof-stripe-face'."
  (when eprof-stripes
    (let ((extend '(:extend t)))
      (if (face-background 'eprof-stripe-face nil t)
          (append '(:inherit eprof-stripe-face) extend)
        ;; Move the default background 6% of the way to the foreground.
        (let* ((bg (color-name-to-rgb (face-background 'default nil t)))
               (fg (color-name-to-rgb (face-foreground 'default nil t)))
               (mode (frame-terminal-default-bg-mode (selected-frame)))
               (background
                (cond ((and bg fg)
                       (apply #'color-rgb-to-hex
                              (append (cl-mapcar (lambda (b f)
                                                   (+ b (* 0.06 (- f b))))
                                                 bg fg)
                                      '(2))))
                      ;; The colors are unknown, as in some terminals.
                      ;; Unless the user or the terminal said whether
                      ;; the background is dark, Emacs guesses that it
                      ;; is light, and a light stripe on a dark
                      ;; terminal would hide the text.
                      ((eq mode 'dark) "gray15")
                      ((eq mode 'light) "gray93"))))
          (and background
               (append (list :background background) extend)))))))

(defun eprof--setup-lines ()
  "Turn line highlighting on or off, as `eprof-highlight-line' says."
  (hl-line-mode (if eprof-highlight-line 1 -1)))

(defun eprof--name-face (profile id)
  (pcase (eprof--function-kind profile id)
    ((or `:foreign `:assembly) 'eprof-foreign-face)
    (`:unknown 'shadow)
    (`:group 'eprof-group-face)
    (_ nil)))

(defun eprof--percent (count total)
  (if (zerop total) 0.0 (/ (* 100.0 count) total)))

;;;;; Call tree view

(defvar-local eprof--root nil
  "Root of the call tree shown in the buffer.")

(defvar-local eprof--expanded nil
  "Hash table whose keys are the keys of the expanded nodes.
See `eprof--node-key'.")

(defvar-local eprof--positions nil
  "Hash table mapping node keys to the positions of their lines.")

(defvar eprof--count-widths (make-hash-table :test 'eq :weakness 'key)
  "Cache of `eprof--count-width', by profile.")

(defun eprof--count-width (&optional profile)
  "Return the width of the sample count columns for PROFILE.
It fits its total sample count, and the column titles."
  (let ((profile (or profile (eprof--profile))))
    (or (gethash profile eprof--count-widths)
        (puthash profile
                 (if (eq (eprof-profile-unit profile) 'bytes)
                     (length "999.9 MB")
                   (max 5 (length (number-to-string
                                   (cl-loop for sample
                                            across (eprof-profile-samples
                                                    profile)
                                            sum (aref sample 2))))))
                 eprof--count-widths))))

(defun eprof--tree-columns ()
  "Return the format of the call tree's columns: total, %, self."
  (let ((w (eprof--count-width)))
    (format "%%%ds %%6s %%%ds  " w w)))

(defvar-local eprof--tree-target nil
  "Key of the node to put point on at the next refresh, if any.")

(defvar-local eprof--tree-history nil
  "The tree's state before each transform, for undoing them.
A list of (STEP INVERTED KEY EXPANDED), most recent first: before the
transform that made STEP transforms STEP + 1, the tree was inverted or
not, point was on the node with KEY, and EXPANDED was the table of
expanded nodes.")

(defvar-local eprof--tree-shift 0
  "Number of tree levels whose indentation is not shown.
Rather than scrolling deep trees horizontally, which would hide the
numbers, the tree is shifted left to keep the node at point in view.
Lines of nodes shallower than the shift begin with `‹'.")

(defvar eprof-tree-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") 'eprof-tree-toggle)
    (define-key map (kbd "RET") 'eprof-tree-toggle)
    (define-key map [mouse-2] 'eprof-tree-mouse-toggle)
    (define-key map "*" 'eprof-tree-expand-all)
    (define-key map [backtab] 'eprof-tree-cycle-global)
    (define-key map (kbd "S-TAB") 'eprof-tree-cycle-global)
    (define-key map "+" 'eprof-tree-expand)
    (define-key map "-" 'eprof-tree-collapse)
    (define-key map [right] 'eprof-tree-expand-or-next)
    (define-key map [left] 'eprof-tree-collapse-or-parent)
    (define-key map "u" 'eprof-tree-parent)
    (define-key map "^" 'eprof-tree-parent)
    (define-key map "i" 'eprof-tree-toggle-inverted)
    (define-key map (kbd "M-n") 'eprof-next-match)
    (define-key map (kbd "M-p") 'eprof-previous-match)
    (define-key map "g" 'eprof-tree-redisplay)
    map))

(define-derived-mode eprof-tree-mode eprof-view-mode
  "eprof-tree"
  "Mode for a profile's call tree, as in the Firefox Profiler.

Each line shows the samples with a function on the stack (Total, also
as a percentage of every sample shown), the samples where it was the
innermost frame (Self), and the function, indented under its caller.
The column titles are in the header line, followed by the view and the
transforms.  \\[eprof-tree-toggle-inverted] inverts the tree, showing first the functions that
were running, then their callers.

Transforms (Firefox Profiler keys) rewrite the stacks shown by all
views, and stack up; \\[eprof-pop-transform] undoes the last one:
  \\[eprof-focus-subtree]  focus on the call node at point
  \\[eprof-focus-function]  focus on the function at point
  \\[eprof-merge-function]  merge the function at point into its callers
  \\[eprof-merge-call-node]  merge just the call node at point
  \\[eprof-drop-function]  drop samples with the function at point
  \\[eprof-collapse-function-subtree]  collapse the function's subtree into it
  \\[eprof-collapse-recursion]  collapse recursion
  \\[eprof-collapse-direct-recursion]  collapse direct recursion only
  \\[eprof-collapse-group]  collapse the function's package or other group

\\{eprof-tree-mode-map}"
  (setq eprof--expanded (make-hash-table :test 'equal)
        eprof--positions (make-hash-table :test 'equal))
  (add-hook 'post-command-hook #'eprof--tree-follow-point nil t)
  (add-hook 'post-command-hook #'eprof--tree-select-at-point nil t))

(defun eprof--tree-select-at-point ()
  "Select the node at point, if point moved since the tree showed the
selection.  This is for `post-command-hook', in the top-down tree."
  (when (and (eq eprof--view 'tree)
             (not (eprof-state-inverted (eprof--state)))
             (not (eql (point) eprof--selection-point)))
    (setq eprof--selection-point (point))
    (let ((key (eprof--tree-key-at-point)))
      (when key
        (eprof--select (eprof--state) key)))))

(defun eprof--tree-node-at-point ()
  (get-text-property (point) 'eprof-node))

(defun eprof--tree-key-at-point ()
  (get-text-property (point) 'eprof-key))

(defun eprof--tree-build ()
  "Build the tree for the buffer's view."
  (let* ((state (eprof--state))
         (samples (eprof--samples state))
         (selected (eprof-state-selected state)))
    (pcase eprof--view
      (`tree (eprof--build-tree samples (eprof-state-inverted state)))
      (`callers (if selected
                    (eprof--callers-tree samples selected)
                  (eprof--make-node nil nil)))
      (`callees (if selected
                    (eprof--callees-tree samples selected)
                  (eprof--make-node nil nil))))))

(defun eprof--tree-refresh ()
  "Rebuild and redisplay the call tree."
  ;; `eprof--tree-follow-point' shifts the new tree if needed.
  (setq eprof--root (eprof--tree-build)
        eprof--tree-shift 0)
  ;; Show the target, expanding its callers.
  (cl-loop for caller on (cdr eprof--tree-target)
           do (puthash caller t eprof--expanded))
  (let* ((matches (eprof--tree-reveal-matches))
         (heaviest (unless (eprof--tree-any-expanded-p)
                     (eprof--tree-expand-heaviest)))
         (target eprof--tree-target))
    (setq eprof--tree-target nil)
    (eprof--tree-render)
    ;; Go to the target, or if it is gone, its nearest caller shown.
    (while (and target (not (gethash target eprof--positions)))
      (setq target (cdr target)))
    (let ((pos (gethash (or target heaviest (car matches))
                        eprof--positions)))
      (when pos
        (goto-char pos)
        (eprof--tree-goto-name))
      (setq eprof--selection-point (point))
      (let ((windows (get-buffer-window-list nil nil t)))
        (when windows
          (eprof--tree-follow-point (car windows)))
        (dolist (window windows)
          ;; The tree shifts rather than scroll horizontally.
          (set-window-hscroll window 0)
          (set-window-point window (point)))))))

(defun eprof--tree-remap-key (transform key inverted)
  "Return KEY, a node key of the tree, after TRANSFORM, or nil.
The key of a node of the top-down tree is the beginning of the stacks
through it, reversed; that of the inverted tree, their end.  Either
way, TRANSFORM applies to the stack fragment as to whole stacks.  In
the inverted tree, a fragment without a function that TRANSFORM looks
for may still be part of a stack with it, and is kept."
  (let* ((fragment (vconcat (if inverted key (reverse key))))
         (result (if (and inverted
                          (memq (car transform)
                                '(focus-function drop-function))
                          (not (cl-position (cadr transform) fragment)))
                     fragment
                   (eprof--apply-transform transform fragment
                                                 (eprof--profile)))))
    (when (and result (> (length result) 0))
      (if inverted
          (append result nil)
        (nreverse (append result nil))))))

(defun eprof--tree-remap (transform)
  "Make the tree's expanded nodes and point follow TRANSFORM.
Map each through it, as the Firefox Profiler does with its selected
call node.  Point goes to where its node went, or if TRANSFORM drops
it, to the nearest caller it keeps."
  (when (and eprof--expanded eprof--root)
    (let* ((inverted (and (eq eprof--view 'tree)
                          (eprof-state-inverted (eprof--state))))
           (key (eprof--tree-key-at-point))
           (target nil)
           (expanded (make-hash-table :test 'equal)))
      (maphash (lambda (k _)
                 (let ((new (eprof--tree-remap-key transform k inverted)))
                   (when new (puthash new t expanded))))
               eprof--expanded)
      (while (and key (not target))
        (setq target (eprof--tree-remap-key transform key inverted)
              key (cdr key)))
      (when target
        (let ((ancestor (cdr target)))
          (while ancestor
            (puthash ancestor t expanded)
            (setq ancestor (cdr ancestor)))))
      (push (list (1- (length (eprof-state-transforms
                               (eprof--state))))
                  inverted
                  (eprof--tree-key-at-point)
                  eprof--expanded)
            eprof--tree-history)
      (setq eprof--expanded expanded
            eprof--tree-target target))))

(defun eprof--tree-restore (step)
  "Restore point and the expanded nodes from before transform STEP + 1.
See `eprof--tree-history'."
  (let ((inverted (eprof-state-inverted (eprof--state)))
        (entry nil))
    (while (and eprof--tree-history
                (>= (car (car eprof--tree-history)) step))
      (setq entry (pop eprof--tree-history)))
    (when (and entry
               (= (nth 0 entry) step)
               (eq (nth 1 entry) inverted))
      (setq eprof--expanded (nth 3 entry)
            eprof--tree-target (nth 2 entry)))))

(defun eprof--tree-any-expanded-p ()
  "Whether any top-level node of the tree is expanded."
  (cl-some (lambda (child)
             (gethash (list (eprof-node-func child)) eprof--expanded))
           (eprof-node-children eprof--root)))

(defun eprof--tree-expand-heaviest ()
  "Expand the heaviest path of the tree, as the Firefox Profiler does.
Stop at nodes with less than 1% of the samples.  Return the key of the
last node of the path."
  (let* ((root eprof--root)
         (limit (* 0.01 (eprof-node-total root)))
         (node (car (eprof-node-children root)))
         (key nil))
    (while node
      (setq key (cons (eprof-node-func node) key))
      (let ((child (car (eprof-node-children node))))
        (if (and child (>= (eprof-node-total child) limit))
            (progn (puthash key t eprof--expanded)
                   (setq node child))
          (setq node nil))))
    key))

(defun eprof--tree-reveal-matches ()
  "Expand the tree to show the nodes of functions matching the search.
Return their keys, in tree order."
  (let ((flags (eprof--search-flags))
        (matches '())
        (count 0))
    (when flags
      (let ((todo (mapcar (lambda (child)
                            (cons child (list (eprof-node-func child))))
                          (eprof-node-children eprof--root))))
        (while (and todo (< count eprof-search-reveal-limit))
          (let* ((item (pop todo)) (node (car item)) (key (cdr item)))
            (when (eprof--flag flags (eprof-node-func node))
              (setq count (1+ count))
              (push key matches)
              (let ((ancestor (cdr key)))
                (while ancestor
                  (puthash ancestor t eprof--expanded)
                  (setq ancestor (cdr ancestor)))))
            (dolist (child (reverse (eprof-node-children node)))
              (push (cons child (cons (eprof-node-func child) key))
                    todo))))))
    (nreverse matches)))


(defun eprof--tree-render ()
  "Redisplay the tree, keeping point on the same node if possible."
  (let* ((inhibit-read-only t)
         (old-key (eprof--tree-key-at-point))
         (old-line (line-number-at-pos))
         (old-column (current-column))
         (profile (eprof--profile))
         (root eprof--root)
         (total (eprof-node-total root))
         (show-self (not (eq eprof--view 'callers)))
         (flags (eprof--search-flags))
         (stripe (eprof--stripe-face))
         (columns (eprof--tree-columns))
         (line 0)
         (todo (mapcar (lambda (child)
                         (list child 0 (list (eprof-node-func child))))
                       (eprof-node-children root)))
         ;; Erasing the buffer would scroll its windows to the top.
         (starts (mapcar (lambda (window)
                           (cons window (line-number-at-pos
                                         (window-start window))))
                         (get-buffer-window-list nil nil t))))
    (eprof--setup-lines)
    (clrhash eprof--positions)
    (erase-buffer)
    ;; The column titles are in the header line.
    (when (null todo)
      (insert (if (eprof--samples (eprof--state))
                  "  No samples\n"
                (eprof--no-samples-text (eprof--state)))))
    (while todo
      (let* ((item (pop todo))
             (node (nth 0 item))
             (depth (nth 1 item))
             (key (nth 2 item))
             (children (eprof-node-children node))
             (expanded (and children (gethash key eprof--expanded))))
        (puthash key (point) eprof--positions)
        (eprof--tree-insert-line profile node depth key expanded total
                                       show-self flags columns)
        (setq line (1+ line))
        (when (and stripe (cl-evenp line))
          (add-face-text-property (gethash key eprof--positions) (point)
                                  stripe t))
        (when expanded
          (dolist (child (reverse children))
            (push (list child (1+ depth)
                        (cons (eprof-node-func child) key))
                  todo)))))
    (let ((pos (and old-key (gethash old-key eprof--positions))))
      (if pos
          (progn (goto-char pos) (move-to-column old-column))
        (goto-char (point-min))
        (forward-line (1- old-line))
        (eprof--tree-goto-name)))
    (pcase-dolist (`(,window . ,start-line) starts)
      (set-window-start window
                        (save-excursion
                          (goto-char (point-min))
                          (forward-line (1- start-line))
                          (point))
                        t))))

(defun eprof--tree-insert-line (profile node depth key expanded total
                                              show-self flags columns)
  (let* ((start (point))
         (f (eprof-node-func node))
         (count (eprof-node-total node))
         (match (and flags (eprof--flag flags f)))
         (face (eprof--name-face profile f)))
    (insert (propertize
             (format columns
                     (eprof--format-count profile count)
                     (format "%5.1f%%" (eprof--percent count total))
                     (if show-self
                         (eprof--format-count profile (eprof-node-self node))
                       ""))
             'face 'eprof-number-face)
            (if (< depth eprof--tree-shift)
                (propertize "‹" 'face 'shadow)
              (make-string (* 2 (- depth eprof--tree-shift)) ?\s))
            (cond ((null (eprof-node-children node)) "  ")
                  (expanded "▾ ")
                  (t "▸ "))
            (propertize (eprof--display-name profile f)
                        'face (if match
                                  (if face
                                      (list 'eprof-match-face face)
                                    'eprof-match-face)
                                face)
                        'mouse-face 'highlight
                        'help-echo "mouse-2: expand or collapse"
                        'eprof-name t)
            "\n")
    (add-text-properties start (point)
                         (list 'eprof-node node
                               'eprof-key key
                               'eprof-match match))))

(defun eprof--tree-follow-point (&optional window)
  "Shift the tree so that the name of the node at point is in view.
Use the width of WINDOW, by default the selected one if it shows the
buffer.  See `eprof--tree-shift'."
  (let ((key (eprof--tree-key-at-point))
        (window (or window
                    (and (eq (window-buffer) (current-buffer))
                         (selected-window)))))
    (when (and key window)
      (let* ((depth (1- (length key)))
             (name (eprof--display-name (eprof--profile) (car key)))
             (width (- (window-body-width window)
                       (length (format (eprof--tree-columns) "" "" ""))
                       4))
             (end (+ (* 2 (- depth eprof--tree-shift)) (length name))))
        (when (or (< depth eprof--tree-shift)
                  (> end width))
          ;; Put the node a third of the way into the tree's width.
          (let ((shift (max 0 (- depth (/ (max 0 (min (/ width 3)
                                                      (- width (length name))))
                                          2)))))
            (unless (= shift eprof--tree-shift)
              (setq eprof--tree-shift shift)
              (eprof--tree-render)
              (eprof--tree-goto-name))))))))

(defun eprof--tree-goto-name ()
  "Move point to the function name on the current line."
  (let ((pos (next-single-property-change (line-beginning-position)
                                          'eprof-name nil
                                          (line-end-position))))
    (goto-char pos)))

(defun eprof--tree-goto-key (key)
  (let ((pos (gethash key eprof--positions)))
    (when pos
      (goto-char pos)
      (eprof--tree-goto-name))))

(defun eprof-tree-redisplay ()
  "Redisplay the call tree."
  (interactive)
  (eprof--tree-render))

(defun eprof--tree-set-expanded (expanded)
  (let ((node (eprof--tree-node-at-point))
        (key (eprof--tree-key-at-point)))
    (when (and node (eprof-node-children node))
      (if expanded
          (puthash key t eprof--expanded)
        (remhash key eprof--expanded))
      (eprof--tree-render))))

(defun eprof-tree-toggle ()
  "Expand or collapse the node at point."
  (interactive)
  (let ((key (eprof--tree-key-at-point)))
    (when key
      (eprof--tree-set-expanded
       (not (gethash key eprof--expanded))))))

(defun eprof-tree-mouse-toggle (event)
  "Expand or collapse the node clicked on."
  (interactive "e")
  (mouse-set-point event)
  (eprof-tree-toggle))

(defun eprof-tree-expand ()
  "Expand the node at point."
  (interactive)
  (eprof--tree-set-expanded t))

(defun eprof-tree-collapse ()
  "Collapse the node at point."
  (interactive)
  (eprof--tree-set-expanded nil))

(defconst eprof--expand-limit 10000
  "Most nodes that expanding a whole tree or subtree expands.")

(defun eprof--tree-expand-below (items &optional limit)
  "Expand the nodes of ITEMS, (NODE . KEY) pairs, and their descendants.
With LIMIT, a sample count, expand only nodes with a child that has at
least LIMIT samples.  Expand at most `eprof--expand-limit' nodes,
saying so if there were more."
  (let ((todo items) (count 0))
    (while (and todo (< count eprof--expand-limit))
      (let* ((item (pop todo)) (node (car item)) (key (cdr item))
             (children (eprof-node-children node)))
        (when (and children
                   (or (null limit)
                       (cl-some (lambda (child)
                                  (>= (eprof-node-total child) limit))
                                children)))
          (setq count (1+ count))
          (puthash key t eprof--expanded)
          (dolist (child children)
            (push (cons child (cons (eprof-node-func child) key))
                  todo)))))
    (when todo
      (message "Expanded the first %d nodes" count))))

(defun eprof-tree-expand-all ()
  "Expand the node at point and all its descendants."
  (interactive)
  (let ((node (eprof--tree-node-at-point)))
    (when node
      (eprof--tree-expand-below
       (list (cons node (eprof--tree-key-at-point))))
      (eprof--tree-render))))

(defvar-local eprof--tree-cycle nil
  "The tree's state after the last \\[eprof-tree-cycle-global].
One of `collapsed', `hot' or `all'.")

(defun eprof-tree-cycle-global ()
  "Cycle the whole tree's visibility, as \\`S-TAB' does in Org mode.
Collapse it to the top-level nodes; then show its hot paths, expanding
every node with a child that has at least 1% of the samples; then
expand all of it.  Point stays on its node, or else moves to the
nearest of its callers still shown."
  (interactive)
  (let* ((key (eprof--tree-key-at-point))
         (state (if (eq last-command this-command)
                    (pcase eprof--tree-cycle
                      (`collapsed 'hot)
                      (`hot 'all)
                      (_ 'collapsed))
                  'collapsed))
         (root eprof--root)
         (top (mapcar (lambda (child)
                        (cons child (list (eprof-node-func child))))
                      (eprof-node-children root))))
    (clrhash eprof--expanded)
    (pcase state
      (`hot (eprof--tree-expand-below
             top (* 0.01 (eprof-node-total root))))
      (`all (eprof--tree-expand-below top)))
    (setq eprof--tree-cycle state)
    ;; Move to the node at point or its nearest shown caller.
    (when key
      (let ((shown key))
        (let ((ancestor (cdr key)))
          (while ancestor
            (unless (gethash ancestor eprof--expanded)
              (setq shown ancestor))
            (setq ancestor (cdr ancestor))))
        (eprof--tree-render)
        (eprof--tree-goto-key shown)))
    (unless key
      (eprof--tree-render))
    (message "%s" (pcase state
                    (`collapsed "Collapsed")
                    (`hot "Hot paths (callees with 1% or more)")
                    (`all "Expanded all")))))

(defun eprof-tree-parent ()
  "Move to the caller of the node at point."
  (interactive)
  (let ((key (eprof--tree-key-at-point)))
    (when (cdr key)
      (eprof--tree-goto-key (cdr key)))))

(defun eprof-tree-expand-or-next ()
  "Expand the node at point, or if it is expanded, move to its first child."
  (interactive)
  (let ((node (eprof--tree-node-at-point))
        (key (eprof--tree-key-at-point)))
    (cond ((null node) (forward-line 1) (eprof--tree-goto-name))
          ((null (eprof-node-children node)))
          ((gethash key eprof--expanded)
           (forward-line 1)
           (eprof--tree-goto-name))
          (t (eprof-tree-expand)))))

(defun eprof-tree-collapse-or-parent ()
  "Collapse the node at point, or if it is collapsed, move to its caller."
  (interactive)
  (let ((node (eprof--tree-node-at-point))
        (key (eprof--tree-key-at-point)))
    (if (and node (eprof-node-children node)
             (gethash key eprof--expanded))
        (eprof-tree-collapse)
      (eprof-tree-parent))))

(defun eprof-tree-toggle-inverted ()
  "Invert the call tree, or turn it back to top-down."
  (interactive)
  (unless (eq eprof--view 'tree)
    (user-error "Only the main call tree can be inverted"))
  (let ((state (eprof--state)))
    (setf (eprof-state-inverted state)
          (not (eprof-state-inverted state)))
    (clrhash eprof--expanded)
    ;; The top-down tree shows the selected node.
    (unless (eprof-state-inverted state)
      (setq eprof--tree-target (eprof-state-selection state)))
    (eprof--tree-refresh)))

(defun eprof-next-match ()
  "Move to the next function that matches the search."
  (interactive)
  (let ((pos (point)))
    (when (get-text-property pos 'eprof-match)
      (setq pos (or (next-single-property-change pos 'eprof-match)
                    (point-max))))
    (setq pos (text-property-any pos (point-max) 'eprof-match t))
    (if pos
        (progn (goto-char pos) (eprof--tree-goto-name))
      (message "No more matches"))))

(defun eprof-previous-match ()
  "Move to the previous function that matches the search."
  (interactive)
  (let ((pos (line-beginning-position))
        (found nil))
    (while (and (not found) (> pos (point-min)))
      (setq pos (previous-single-property-change pos 'eprof-match nil
                                                 (point-min)))
      (when (get-text-property pos 'eprof-match)
        (setq found pos)))
    (if found
        (progn (goto-char found) (eprof--tree-goto-name))
      (message "No previous match"))))

(defun eprof-call-tree (&optional reload)
  "Show the call tree of the last profile.
Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'tree state))))

;;;;; Flame graph view

(defvar eprof-graph-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map eprof-view-common-map)
    ;; `eprof-flamegraph-mode' has `r' for this, which is a transform
    ;; here.
    (define-key map (kbd "RET") 'eprof-graph-return)
    (define-key map [mouse-1] 'eprof-graph-click)
    ;; Only the graphs of callers and callees zoom: the others have
    ;; transforms instead.
    (pcase-dolist (`(,key . ,command)
                   '(("[" . eprof-flamegraph-back)
                     ("]" . eprof-flamegraph-forward)
                     ("^" . eprof-flamegraph-zoom-out)
                     ("u" . eprof-flamegraph-zoom-out)
                     ("U" . eprof-flamegraph-zoom-reset)))
      (define-key map key `(menu-item "" ,command
                                      :filter eprof--graph-zoom-filter)))
    (define-key map "i" 'eprof-flame-graph-toggle-orientation)
    map)
  "Keymap of `eprof-graph-mode'.
It adds the keys shared by the profile views to flame graphs and stack
charts, overriding some of `eprof-flamegraph-mode''s.")

(define-minor-mode eprof-graph-mode
  "Minor mode for the flame graphs and stack charts of the profile views.
The keys of the other views apply, transforms included.

In the flame graph and stack chart, the frame at point is selected, and
the other views show it too: click a frame, or move to it.  The stack
chart marks every frame of the selected call node.  \\`RET' focuses on
it, a transform that \\[eprof-pop-transform] undoes.  \\`n' and \\`p' move
between frames.

In the graphs of callers and callees, \\`RET' or \\`mouse-1' zooms into a
frame, \\`u' or \\`^' zooms out, \\`U' resets the zoom, and \\`['
and \\`]' go back and forward through zooms.

\\{eprof-graph-mode-map}"
  :lighter " eprof"
  :keymap eprof-graph-mode-map
  (if eprof-graph-mode
      (progn
        (add-hook 'eprof-flamegraph-draw-hook #'eprof--chart-draw-markers
                  nil t)
        (add-hook 'eprof-flamegraph-draw-hook #'eprof--graph-mark-selection
                  nil t)
        (add-hook 'eprof-flamegraph-draw-hook #'eprof--graph-explain-empty
                  nil t)
        (add-hook 'post-command-hook #'eprof--graph-select-at-point nil t))
    (remove-hook 'eprof-flamegraph-draw-hook #'eprof--chart-draw-markers t)
    (remove-hook 'eprof-flamegraph-draw-hook #'eprof--graph-mark-selection t)
    (remove-hook 'eprof-flamegraph-draw-hook #'eprof--graph-explain-empty t)
    (remove-hook 'post-command-hook #'eprof--graph-select-at-point t))
  (dolist (hook '(window-size-change-functions window-buffer-change-functions))
    (if eprof-graph-mode
        (add-hook hook #'eprof--graph-resized nil t)
      (remove-hook hook #'eprof--graph-resized t))))

(defvar eprof-flamegraph--frame-positions)
(defvar eprof--chart-layout)
(defvar eprof--spot-nodes)

(defun eprof--graph-explain-empty ()
  "If the flame graph or stack chart has no frames, say why."
  (when (and (memq eprof--view '(flamegraph stack-chart))
             (length= eprof-flamegraph--frame-positions 0))
    (let ((state (eprof--state))
          (inhibit-read-only t))
      (erase-buffer)
      (insert (eprof--no-samples-text
               state (and (eq eprof--view 'stack-chart)
                          (eprof--timeline-thread state))))
      (goto-char (point-min)))))

(defun eprof--graph-zoom-filter (command)
  "Return COMMAND in the graphs of callers and callees, which zoom.
Elsewhere, the key is undefined: the flame graph and stack chart focus
with transforms instead."
  (if (memq eprof--view '(callers callees)) command 'undefined))

(defun eprof-graph-return ()
  "In the flame graph or stack chart, focus on the call node at point.
In the graphs of callers and callees, zoom into the frame at point."
  (interactive)
  (if (memq eprof--view '(flamegraph stack-chart))
      (call-interactively #'eprof-focus-subtree)
    (call-interactively #'eprof-flamegraph-zoom)))

(defun eprof-graph-click (event)
  "In the flame graph or stack chart, select the frame clicked.
In the graphs of callers and callees, zoom into it."
  (interactive "e")
  (if (memq eprof--view '(flamegraph stack-chart))
      (mouse-set-point event)
    (eprof-flamegraph-zoom event)))
(declare-function eprof-flamegraph--draw "eprof-flamegraph"
                  (&optional point))

(defvar-local eprof--graph-width nil
  "The width, in pixels, of the window that the graph was drawn for.")

(defun eprof--graph-window-width ()
  "Return the width of the window that graphs are drawn for, or nil."
  (let ((window (get-buffer-window nil t)))
    (and window (window-body-width window t))))

(defun eprof--graph-redraw ()
  "Draw the current buffer's graph again, to fit its window.
Keep its zoom, point, scrolling and highlighted frames."
  (let ((node (eprof-flamegraph-node-at-point))
        (starts (mapcar (lambda (window)
                          (cons window (line-number-at-pos
                                        (window-start window))))
                        (get-buffer-window-list nil nil t))))
    (eprof-flamegraph--draw (point))
    (setq eprof--graph-width (eprof--graph-window-width))
    (when eprof--spot-nodes
      (eprof--graph-show-node eprof--spot-nodes))
    ;; Narrow frames are not drawn, so positions change.  If the one at
    ;; point is gone, go to its nearest caller.
    (let ((pos nil))
      (while (and node (not pos))
        (setq pos (cl-find node eprof-flamegraph--frame-positions
                           :key (lambda (pos)
                                  (save-excursion
                                    (goto-char pos)
                                    (eprof-flamegraph-node-at-point))))
              node (profiler-calltree-parent node)))
      (when pos (goto-char pos)))
    (setq eprof--selection-point (point))
    (cl-loop for (window . line) in starts
             do (set-window-point window (point))
                (set-window-start window
                                  (save-excursion
                                    (goto-char (point-min))
                                    (forward-line (1- line))
                                    (point))
                                  t)
                (eprof-flamegraph--align-bottom window))))

(defun eprof--graph-resized (window)
  "Redraw the graph in WINDOW if the window's width changed."
  (when (windowp window)
    (with-current-buffer (window-buffer window)
      (when (and eprof-graph-mode
                 (eq window (get-buffer-window nil t)))
        ;; Under the timeline, a chart is as wide as it.
        (when (eq eprof--view 'stack-chart)
          (eprof--chart-align eprof--state))
        (unless (or eprof--chart-layout
                    (eql eprof--graph-width
                         (eprof--graph-window-width)))
          (eprof--graph-redraw))))))

(defun eprof--calltree-function (node)
  "Return the function id of NODE, a `profiler-calltree' node."
  (eprof--entry-function (profiler-calltree-entry node)))

(defun eprof--entry-function (entry)
  "Return the function id of ENTRY, the name of a `profiler-calltree' node.
`eprof--calltree' records it in a text property, as the names
shown may not be the functions' own.  Return nil for a GC pause."
  (or (get-text-property 0 'eprof-function entry)
      (unless (get-text-property 0 'eprof-gc entry)
        (gethash entry (eprof-profile-names (eprof--profile))))))

(defun eprof--calltree (root &optional table)
  "Convert the call tree ROOT into a `profiler-calltree', for flame graphs.
Nodes with no function become entries of nil: gaps.  If TABLE, a hash
table, is given, add each node to it, with what it became."
  (require 'profiler)
  (let* ((profile (eprof--profile))
         (top (profiler-make-calltree))
         (todo (list (cons root top))))
    (while todo
      (let* ((item (pop todo)) (node (car item)) (calltree (cdr item))
             (children '()))
        (dolist (child (eprof-node-children node))
          (let ((c (profiler-make-calltree
                    :entry (let ((f (eprof-node-func child)))
                             (cond ((null f) nil)
                                   ((eq f :gc)
                                    (propertize "GC" 'eprof-gc t))
                                   (t (propertize
                                       (eprof--display-name profile f)
                                       'eprof-function f))))
                    :count (eprof-node-total child)
                    :parent calltree)))
            (when table (puthash child c table))
            (push c children)
            (push (cons child c) todo)))
        (setf (profiler-calltree-children calltree) (nreverse children))))
    top))

(defun eprof--hash-color (name low high)
  "Return a color for NAME, with each channel between LOW and HIGH.
LOW and HIGH are lists of red, green and blue values."
  (let ((h (abs (sxhash name))))
    (apply #'format "#%02x%02x%02x"
           (cl-mapcar (lambda (lo hi)
                        (prog1 (+ lo (% h (1+ (- hi lo))))
                          (setq h (/ h 7))))
                      low high))))

(defun eprof--flamegraph-color-function ()
  "Return a `eprof-flamegraph-color-function' for the profile views.
Foreign and assembly frames are purple, as in the Firefox Profiler, and
frames that do not match the search, if any, are grey."
  (let ((profile (eprof--profile))
        (flags (eprof--search-flags)))
    (lambda (_node name)
      (let ((f (eprof--entry-function name)))
        (cond ((get-text-property 0 'eprof-gc name) "#ff9f66")
              ((null f) nil)
              ((and flags (not (eprof--flag flags f)))
               "#d0d0d0")
              ((memq (eprof--function-kind profile f)
                     '(:foreign :assembly))
               (eprof--hash-color name '(170 140 225) '(200 175 255)))
              ((eq (eprof--function-kind profile f) :group)
               (eprof--hash-color name '(120 190 230) '(160 220 255)))
              ((eq (eprof--function-kind profile f) :unknown)
               "#b8b8b8"))))))

(defvar eprof--chart-leaves)

(defun eprof--flamegraph-refresh ()
  "Rebuild and redraw the flame graph or stack chart in the current buffer."
  (let* ((state (eprof--state))
         (selected (eprof-state-selected state))
         (view eprof--view)
         (profile (eprof--profile))
         (chart (and (eq view 'stack-chart)
                     (eprof--stack-chart-tree
                      (eprof--chart-samples state)
                      (eprof--chart-range state)
                      (let ((range (eprof--chart-range state)))
                        (eprof--pauses-between profile (car range)
                                                     (cdr range))))))
         (chart-nodes (and chart (make-hash-table :test 'eq)))
         (root (pcase view
                 (`flamegraph (eprof--build-tree
                               (eprof--samples state)))
                 (`stack-chart (car chart))
                 (`callers (if selected
                               (eprof--callers-tree
                                (eprof--samples state) selected)
                             (eprof--make-node nil nil)))
                 (`callees (if selected
                               (eprof--callees-tree
                                (eprof--samples state) selected)
                             (eprof--make-node nil nil)))))
         (selected-name (and selected
                             (eprof--display-name profile selected)))
         (window (get-buffer-window (current-buffer)))
         ;; Leave room for what eprof-flamegraph adds to the title.
         (width (and window (- (window-total-width window) 36))))
    (eprof-flamegraph-show
     (eprof--calltree root chart-nodes)
     :buffer (current-buffer)
     :display nil
     :sort (not chart)
     :unit (cond (chart #'eprof--format-time)
                 ((eq (eprof-profile-unit (eprof--profile)) 'bytes)
                  #'eprof--format-bytes)
                 (t "samples"))
     :title (pcase view
              (`flamegraph
               (concat (eprof--header-menu "Flame graph" 'view) " · "
                       (eprof--breadcrumbs
                        state (and width (- width 14)))))
              (`stack-chart
               (concat (eprof--header-menu "Stack chart" 'view) " · "
                       (eprof--breadcrumbs
                        state (and width (- width 34))
                        (eprof--timeline-thread state))
                       (if (eprof--chart-gaps-p root)
                           (propertize " · gaps: no samples" 'face 'shadow)
                         "")))
              (`callers (format "Callers of %s" selected-name))
              (`callees (format "Callees of %s" selected-name)))
     :orientation (pcase view
                    (`callers 'bottom-up)
                    (`flamegraph eprof-flame-graph-orientation)
                    (_ 'top-down))
     :color-function (eprof--flamegraph-color-function)
     :describe-function
     (lambda (node)
       (eprof-describe-function
        (or (eprof--calltree-function node)
            (user-error "This is a garbage collection"))))
     :find-source-function
     (lambda (node)
       (eprof--show-source
        (or (eprof--calltree-function node)
            (user-error "This is a garbage collection")))))
    ;; The first `eprof-flamegraph-show' in a buffer sets its major mode,
    ;; killing local variables.
    (setq eprof--view view)
    (eprof--setup-buffer state)
    (eprof-graph-mode 1)
    (setq eprof--spot-nodes nil
          eprof--graph-width (eprof--graph-window-width))
    (when chart
      (setq eprof--chart-leaves
            (mapcar (lambda (leaf)
                      (cons (car leaf) (gethash (cdr leaf) chart-nodes)))
                    (cdr chart)))
      (eprof--chart-align state))
    ;; The hook ran too early for this.
    (eprof--chart-draw-markers)
    (eprof--graph-explain-empty)
    (when (memq view '(flamegraph stack-chart))
      (eprof--graph-show-node (eprof--graph-spot-nodes state) t))
    (let ((selected (and (memq view '(flamegraph stack-chart))
                         (eprof--graph-mark-selection))))
      (when selected
        (goto-char selected))
      (setq eprof--selection-point (point))
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-point window (point))
        (eprof-flamegraph--align-bottom window)
        ;; Rather the selection than the root row in view.
        (unless (pos-visible-in-window-p (point) window)
          (with-selected-window window
            (recenter)))))))

(defun eprof-flame-graph-toggle-orientation ()
  "Draw the flame graph top-down or bottom-up.
See `eprof-flame-graph-orientation'."
  (interactive)
  (setq eprof-flame-graph-orientation
        (if (eq eprof-flame-graph-orientation 'bottom-up)
            'top-down
          'bottom-up))
  (message "Flame graph drawn %s" eprof-flame-graph-orientation)
  (dolist (buffer (eprof--buffers))
    (when (eq (buffer-local-value 'eprof--view buffer) 'flamegraph)
      (with-current-buffer buffer
        (eprof--flamegraph-refresh)))))

(defun eprof-flame-graph (&optional reload)
  "Show the flame graph of the last profile.
Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'flamegraph state))))

;;;;; Stack chart view

(defvar-local eprof--chart-leaves nil
  "The innermost node of each sample in the stack chart drawn.
A list of (TIME . NODE) in order, where NODE is a `profiler-calltree'.")

(defvar-local eprof--chart-layout nil
  "The (MARGIN . COLUMNS) that the stack chart is drawn with, or nil.
See `eprof--chart-align'.")

(defvar eprof-flamegraph-width)

(defun eprof--chart-gaps-p (root)
  "Whether the stack chart ROOT has gaps worth mentioning."
  (> (cl-loop for child in (eprof-node-children root)
              unless (eprof-node-func child)
              sum (eprof-node-total child))
     (* 0.01 (eprof-node-total root))))

(defun eprof--chart-set-layout (layout)
  "Give the current buffer's stack chart the LAYOUT (MARGIN . COLUMNS).
MARGIN is the width of its left margin.  If LAYOUT is nil, the chart has
no margin and is as wide as its window."
  (setq eprof--chart-layout layout)
  (setq-local left-margin-width (or (car layout) 0))
  (dolist (window (get-buffer-window-list nil nil t))
    (set-window-margins window (car layout) (cdr (window-margins window))))
  (if layout
      (setq-local eprof-flamegraph-width (cdr layout))
    (kill-local-variable 'eprof-flamegraph-width)))

(defun eprof--strip-layout (state)
  "Return the (LABEL-WIDTH . COLUMNS) of the timeline above STATE's main window.
Charts there use them, to line up with it.  Return nil if it isn't
shown, or is not as wide as that window."
  (let ((window (eprof--part-window state nil t))
        (above (eprof--part-window state 'timeline t)))
    (when (and window above
               (= (window-total-width window) (window-total-width above)))
      (with-current-buffer (window-buffer above)
        (and (> eprof--strip-columns 0)
             (cons eprof--strip-label-width eprof--strip-columns))))))

(defun eprof--chart-align (state)
  "Line up STATE's stack chart, if it is shown, with the timeline above."
  (let ((chart (eprof--part-buffer state)))
    (when (and (eprof--part-window state nil t)
               (eq (buffer-local-value 'eprof--view chart) 'stack-chart)
               (with-current-buffer chart
                 (derived-mode-p 'eprof-flamegraph-mode)))
      (let ((layout (eprof--strip-layout state)))
        (with-current-buffer chart
          (unless (equal layout eprof--chart-layout)
            (eprof--chart-set-layout layout)
            (eprof--graph-redraw)))))))

(defun eprof-stack-chart (&optional reload)
  "Show the stack chart of the last profile, as in the Firefox Profiler.
The stack chart is a timeline of one thread: each box is a call, as wide
as the time it lasted, under its caller.  It shows the selected thread
(see `eprof-select-thread'), or else the busiest one.  Under the
timeline (\\<eprof-view-common-map>\\[eprof-timeline]), it lines up with it.

A sample stands for the time since the one before.  But when profiling
CPU time, a thread has no samples while it waits, and there the chart is
blank.  Profile wall-clock time to see what it was waiting for.  It is
also blank where samples were filtered out.

The stack chart needs to know when each sample was taken, which not
every profiler records.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload
   (lambda (state)
     (unless (eprof--times-known-p (eprof-state-profile state))
       (user-error "%s" (eprof--no-times-text state "The stack chart")))
     (eprof--show 'stack-chart state))))

;;;;; Function descriptions

(defvar eprof--describe-origin nil
  "The window of the profile view from which a function was last described.")

(defun eprof--describe-callers-callees (f)
  "Leave the description of F for its callers and callees.
Quit the help window, and show them from the profile view
that the description came from, as \\[eprof-callers-and-callees] would there."
  (let* ((state (eprof--state))
         (help (get-buffer-window (help-buffer)))
         (ours (lambda (window)
                 (and (window-live-p window)
                      (buffer-local-value 'eprof--view
                                          (window-buffer window))
                      (eq (buffer-local-value 'eprof--state
                                              (window-buffer window))
                          state)))))
    (when help
      (quit-window nil help))
    (let ((window (if (funcall ours eprof--describe-origin)
                      eprof--describe-origin
                    (cl-find-if ours (window-list)))))
      (if window
          (select-window window)
        (pop-to-buffer (eprof--state-buffer state)))
      (with-current-buffer (window-buffer)
        (eprof--show-callers-callees f)))))

(defun eprof-describe-function (f)
  "Describe function F of the profile: where it is and what it costs.
Interactively, describe the function at point."
  (interactive (list (eprof--function-at-point)))
  ;; Links in the description describe other functions from the help
  ;; window: remember the profile view they all came from.
  (when eprof--view
    (setq eprof--describe-origin (selected-window)))
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (samples (eprof--samples state))
         (grand-total (eprof--samples-total samples))
         (table (eprof--function-table
                 samples (length (eprof-profile-functions profile))))
         (self (aref (car table) f))
         (total (aref (cdr table) f)))
    (cl-flet ((top (tree)
                ;; The top-level node of TREE is F itself.
                (cl-loop for child in (let ((node (car (eprof-node-children
                                                        tree))))
                                        (and node
                                             (eprof-node-children node)))
                         repeat 10
                         do (insert (format "  %9s %6.1f%%  "
                                            (eprof--format-count
                                             profile (eprof-node-total child))
                                            (eprof--percent
                                             (eprof-node-total child)
                                             (max 1 total))))
                            (insert-text-button
                             (eprof--display-name
                              profile (eprof-node-func child))
                             'action (let ((g (eprof-node-func child)))
                                       (lambda (_)
                                         (eprof-describe-function g)))
                             'follow-link t)
                            (insert "\n"))))
      (with-help-window (help-buffer)
        (with-current-buffer standard-output
          (insert (propertize (eprof--display-name profile f)
                              'face 'bold)
                  "\n\n")
          (insert (format "%-8s %s\nKind:    %s\n\n"
                          (concat (capitalize
                                   (eprof-profile-group-label profile))
                                  ":")
                          (or (eprof--function-group profile f) "none")
                          (substring (symbol-name
                                      (eprof--function-kind profile f))
                                     1)))
          (insert (format "Total: %s (%.1f%%)\nSelf:  %s (%.1f%%)\n"
                          (eprof--count-text profile total)
                          (eprof--percent total grand-total)
                          (eprof--count-text profile self)
                          (eprof--percent self grand-total)))
          (when (or (eprof-state-transforms state)
                    (eprof--range state))
            (insert (if (eprof-state-transforms state)
                        "\nThese counts are after the transforms: "
                      "\nThese counts are for a time range: ")
                    (eprof--breadcrumbs state) "\n"))
          (insert "\nCallers, as a share of its total samples:\n")
          (top (eprof--callers-tree samples f))
          (insert "\nCallees:\n")
          (top (eprof--callees-tree samples f))
          (insert "\n")
          (insert-text-button "Callers and callees"
                              'action (lambda (_) (eprof--describe-callers-callees f))
                              'follow-link t)
          (insert "   ")
          (insert-text-button "Source"
                              'action (lambda (_) (eprof--show-source f))
                              'follow-link t)
          (insert "\n")))
      ;; Its buttons need the profile.
      (with-current-buffer (help-buffer)
        (setq eprof--state state)))))

;;;;; Function list view

(defvar-local eprof--table-sort 'self
  "Column the function table is sorted by: `self', `total' or `name'.")

(defvar eprof-table-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'eprof-table-select)
    (define-key map (kbd "SPC") 'eprof-table-select)
    (define-key map [mouse-2] 'eprof-table-mouse-select)
    (define-key map "O" 'eprof-table-cycle-sort)
    (define-key map (kbd "TAB") 'next-line)
    (define-key map [backtab] 'previous-line)
    (define-key map "g" 'eprof-table-redisplay)
    map))

(define-derived-mode eprof-table-mode eprof-view-mode
  "eprof-functions"
  "Mode for the function list, as in speedscope's sandwich view.

Each line shows a function's self samples, where it was the innermost
frame, and its total samples, with it anywhere on the stack.
\\[eprof-table-select] shows a function's callers above its callees, all calls
merged, or hides them if they are shown already.  These are flame graphs,
or call trees after \\[eprof-toggle-callers-callees-graphs]; in either, \\[eprof-callers-and-callees] selects the function at
point in turn.

The transforms of the call tree apply to the function at point too.

\\{eprof-table-mode-map}")

(defun eprof--table-columns ()
  "Return the format of the function table's columns: self, %, total, %."
  (let ((w (eprof--count-width)))
    (format "%%%ds %%6s %%%ds %%6s  " w w)))

(defun eprof--table-refresh ()
  "Redisplay the function table, keeping point on the same function."
  (let* ((inhibit-read-only t)
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (samples (eprof--samples state))
         (grand-total (eprof--samples-total samples))
         (nfunctions (length (eprof-profile-functions profile)))
         (table (eprof--function-table samples nfunctions))
         (self (car table))
         (total (cdr table))
         (flags (eprof--search-flags))
         (selected (eprof-state-selected state))
         (stripe (eprof--stripe-face))
         (columns (eprof--table-columns))
         (old-function (get-text-property (point) 'eprof-function))
         (old-line (line-number-at-pos))
         (ids '()))
    (dotimes (f nfunctions)
      (when (and (> (aref total f) 0)
                 (or (null flags) (eprof--flag flags f)))
        (push f ids)))
    (setq ids
          (sort ids
                (pcase eprof--table-sort
                  (`self (lambda (a b)
                           (or (> (aref self a) (aref self b))
                               (and (= (aref self a) (aref self b))
                                    (> (aref total a) (aref total b))))))
                  (`total (lambda (a b) (> (aref total a) (aref total b))))
                  (`name (lambda (a b)
                           (string< (eprof--function-name profile a)
                                    (eprof--function-name profile b)))))))
    (erase-buffer)
    ;; The column titles are in the header line.
    (when (null ids)
      (insert (if samples
                  "  No samples\n"
                (eprof--no-samples-text state))))
    (eprof--setup-lines)
    (cl-loop
     for f in ids
     for line from 1
     do
      (let ((start (point))
            (face (eprof--name-face profile f)))
        (insert (propertize
                 (format columns
                         (eprof--format-count profile (aref self f))
                         (format "%5.1f%%" (eprof--percent (aref self f)
                                                                 grand-total))
                         (eprof--format-count profile (aref total f))
                         (format "%5.1f%%" (eprof--percent (aref total f)
                                                                 grand-total)))
                 'face 'eprof-number-face)
                (propertize (eprof--display-name profile f)
                            'face face
                            'mouse-face 'highlight
                            'help-echo "mouse-2: show callers and callees")
                "\n")
        (add-text-properties start (point) (list 'eprof-function f))
        (when (and stripe (cl-evenp line))
          (add-face-text-property start (point) stripe t))
        (when (eql f selected)
          (let ((overlay (make-overlay start (point))))
            (overlay-put overlay 'face 'eprof-selected-face)
            (overlay-put overlay 'evaporate t)))))
    (let ((pos (and old-function
                    (text-property-any (point-min) (point-max)
                                       'eprof-function old-function))))
      (goto-char (point-min))
      (if pos
          (goto-char pos)
        (forward-line (1- old-line))))))

(defun eprof--show-point ()
  "Show point in the current buffer's windows, in the middle."
  (when (bound-and-true-p hl-line-mode)
    (hl-line-highlight))
  (let ((pos (point)))
    (dolist (window (get-buffer-window-list nil nil t))
      (with-selected-window window
        (goto-char pos)
        (recenter)))))

(defun eprof--table-goto-function (f)
  "Go to function F's line in the function table, if it has one."
  (let ((pos (text-property-any (point-min) (point-max)
                                'eprof-function f)))
    (when pos
      (goto-char pos)
      (eprof--show-point))))

(defun eprof-table-redisplay ()
  "Redisplay the function table."
  (interactive)
  (eprof--table-refresh))

(defun eprof-table-cycle-sort ()
  "Sort the function table by the next column."
  (interactive)
  (setq eprof--table-sort
        (pcase eprof--table-sort
          (`self 'total) (`total 'name) (_ 'self)))
  (message "Sorted by %s" eprof--table-sort)
  (eprof--table-refresh))

(defun eprof--callers-callees-shown (state)
  "Return the function of STATE whose callers and callees are on screen."
  (and (eprof--part-window state 'callers)
       (eprof-state-selected state)))

(defun eprof--hide-callers-callees (state)
  "Show just STATE's function list, without any callers and callees."
  (setf (eprof-state-selected state) nil)
  (eprof--show 'table state))

(defun eprof-table-select ()
  "Show the callers and callees of the function at point, or hide them.
Hide them if they are already those of that function."
  (interactive)
  (let ((state (eprof--state))
        (f (eprof--function-at-point)))
    (if (and f (eql f (eprof--callers-callees-shown state)))
        (eprof--hide-callers-callees state)
      (eprof--show-callers-callees f))))

(defun eprof-table-mouse-select (event)
  "Show the callers and callees of the function clicked on."
  (interactive "e")
  (mouse-set-point event)
  (eprof--show-callers-callees (eprof--function-at-point)))

(defvar eprof--side-trees nil
  "Whether to show callers and callees as call trees, not flame graphs.")

(defun eprof--callers-callees-buffers (state)
  "Return STATE's buffers for a function's callers and callees.
They are (TABLE CALLERS CALLEES).
TABLE is STATE's main buffer, which this makes show the function table."
  (let ((table (eprof--state-buffer state)))
    (with-current-buffer table
      (eprof--set-view 'table))
    (cons table
          (mapcar (lambda (part)
                    (let ((buffer (eprof--state-buffer state part)))
                      (with-current-buffer buffer
                        (setq eprof--view part))
                      buffer))
                  '(callers callees)))))

(defun eprof--callers-callees-layout (table callers callees)
  "Show the TABLE buffer next to the CALLERS buffer above CALLEES.
Use the selected window for TABLE, splitting it as needed, unless the
three are already displayed.  Return TABLE's window."
  (let ((table-window (get-buffer-window table)))
    (unless (and table-window
                 (get-buffer-window callers)
                 (get-buffer-window callees))
      (setq table-window (selected-window))
      (dolist (buffer (list callers callees))
        (let ((window (get-buffer-window buffer)))
          (when (and window (not (eq window table-window)))
            (delete-window window))))
      (switch-to-buffer table)
      (condition-case nil
          (let* ((side (if (>= (window-total-width table-window) 160)
                           'right
                         'below))
                 (graphs (split-window table-window nil side))
                 (below (split-window graphs nil 'below)))
            (set-window-buffer graphs callers)
            (set-window-buffer below callees))
        (error
         (display-buffer callers)
         (display-buffer callees))))
    table-window))

(defun eprof--show-callers-callees (f)
  "Show the callers and callees of function F beside the function list.
From the callers or callees, or another view of the profile, use the
main buffer's window."
  (when f
    (let* ((state (eprof--state))
           (main (get-buffer-window (eprof--state-buffer state))))
      (setf (eprof-state-selected state) f)
      (when (and main (eq eprof--state state)
                 (memq eprof--view '(callers callees timeline)))
        (select-window main)))
    (cl-destructuring-bind (table callers callees)
        (eprof--callers-callees-buffers (eprof--state))
      (let ((window (eprof--callers-callees-layout table callers callees)))
        (dolist (buffer (list table callers callees))
          (with-current-buffer buffer
            (eprof--refresh)))
        (with-current-buffer table
          (let ((pos (text-property-any (point-min) (point-max)
                                        'eprof-function f)))
            (when pos
              (goto-char pos)
              (set-window-point window pos)))))
      (eprof--strip-show (buffer-local-value 'eprof--state
                                                   table)))))

(defun eprof--side-graphs-p ()
  "Whether callers and callees are shown as flame graphs."
  (not eprof--side-trees))

(defvar-local eprof--side-shown nil
  "The function whose callers or callees the buffer's tree shows.")

(defun eprof--side-refresh ()
  "Redisplay the callers or callees in the current buffer.
Draw them as `eprof--side-graphs-p' says, changing the
buffer's mode if needed.  A tree of another function, or one replacing
a flame graph, starts at its first line."
  (let ((view eprof--view)
        (selected (eprof-state-selected (eprof--state))))
    (if (eprof--side-graphs-p)
        (eprof--flamegraph-refresh)
      (unless (derived-mode-p 'eprof-tree-mode)
        (eprof-tree-mode)
        (setq eprof--view view)
        (eprof--setup-buffer (eprof--state)))
      (unless (eq selected eprof--side-shown)
        (goto-char (point-min)))
      (eprof--tree-refresh)
      (unless (eq selected eprof--side-shown)
        (setq eprof--side-shown selected)
        (goto-char (point-min))
        (when (get-text-property (point) 'eprof-key)
          (eprof--tree-goto-name)
          ;; Undo the shift to the hot path's end that refreshing made.
          (let ((window (get-buffer-window nil t)))
            (when window
              (eprof--tree-follow-point window))))
        (dolist (window (get-buffer-window-list nil nil t))
          (set-window-start window (point-min))
          (set-window-point window (point)))))))

(defun eprof-toggle-callers-callees-graphs ()
  "Show the callers and callees of functions as trees or flame graphs."
  (interactive)
  (setq eprof--side-trees (not eprof--side-trees))
  (message "Callers and callees are shown as %s"
           (if eprof--side-trees "call trees" "flame graphs"))
  (dolist (state (delete-dups
                  (mapcar (lambda (buffer)
                            (buffer-local-value 'eprof--state buffer))
                          (eprof--buffers))))
    (let ((selected (eprof-state-selected state))
          (table (eprof--part-buffer state))
          (callers (eprof--part-buffer state 'callers)))
      (when (and selected table callers (get-buffer-window table))
        (with-selected-window (get-buffer-window table)
          (with-current-buffer table
            (eprof--show-callers-callees selected)))))))

(defun eprof-callers-and-callees ()
  "Show the callers and callees of the function at point, or hide them.
They appear beside the function list.  Hide them if they are already
those of the function at point, or if there is none there."
  (interactive)
  (let* ((state (eprof--state))
         (shown (eprof--callers-callees-shown state))
         (f (plist-get (eprof--context) :function)))
    (if (and shown (or (null f) (eql f shown)))
        (eprof--hide-callers-callees state)
      (eprof--show-callers-callees (eprof--function-at-point)))))

(defun eprof-function-list (&optional reload)
  "Show the functions of the last profile, with their self and total samples.
\\<eprof-table-mode-map>\\[eprof-table-select] there shows or hides a function's callers and callees, and
this command hides them.  From another view, go to the function at point.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (let ((f (and eprof--view eprof--state (not reload)
                (let ((context (eprof--context)))
                  ;; Graphs start with point on the outermost frame.
                  (unless (equal (length (plist-get context :path)) 1)
                    (plist-get context :function))))))
    (eprof--call-with-profile
     reload
     (lambda (state)
       (setf (eprof-state-selected state) nil)
       (with-current-buffer (eprof--show 'table state)
         (when f
           (eprof--table-goto-function f)))))))

;;;;; Timeline
;;;
;;; As in the Firefox Profiler, a strip above the other views shows each
;;; thread's CPU usage over time, if the profiler recorded when samples were
;;; taken.  Selecting a time range in it previews the range: the views
;;; show only its samples.  Zooming into the selection commits it, and
;;; the strip shows just that range, where one can select again.
;;;
;;; Each thread is a line, and each column of it a slice of time, so
;;; that point is always at a thread and a time.  Moving it, by clicking
;;; or with the usual keys, marks that spot: this filters nothing, but
;;; moves the views to what the thread was doing then.  Scrolling moves
;;; point too, but not the spot.

(defvar-local eprof--strip-columns 0
  "The number of columns, that is slices of time, in the timeline.")

(defvar-local eprof--strip-label-width 0
  "The column where the timeline's slices start, after the thread names.")

(defvar-local eprof--strip-usage nil
  "Cache of the timeline's CPU usage: (KEY . USAGE).
KEY is the arguments of `eprof--cpu-usage', whose value USAGE is.")

(defvar-local eprof--strip-anchor nil
  "The slice where the selection being made with the keyboard starts.")

(defvar-local eprof--strip-overlays nil
  "The overlays that show the timeline's selection.")

(defvar-local eprof--strip-position nil
  "Where point was after the last command, as (THREAD SLICE).")

(defvar-local eprof--strip-spot nil
  "The spot marked in the timeline, as (THREAD . TIME-RANGE), or nil.")

(defvar-local eprof--strip-spot-overlay nil
  "The overlay that shows the spot.")

(defvar-local eprof--strip-spot-label nil
  "What the spot's thread was doing then, for the header line.")

(defvar-local eprof--strip-spot-usage nil
  "The share of a CPU that the spot's thread used then.")

(defvar-local eprof--strip-preview-usage nil
  "Cache of the CPU usage in the selected time range: (KEY . USAGE).
KEY is the arguments of `eprof--average-usage'.")

(defvar-local eprof--strip-extend-anchor nil
  "The slice where the selection made with shifted arrow keys starts.")

(defvar eprof--strip-timer nil
  "Timer that updates the views after the timeline's selection changes.")

(defconst eprof--strip-bars " ▁▂▃▄▅▆▇"
  "Characters for CPU usage, from none to all of a CPU.
The full block is not one, to keep the lines of two busy threads apart.")

(defun eprof--cpu-usage (profile range columns)
  "Return how busy PROFILE's threads were in RANGE, split in COLUMNS slices.
The result is a vector, indexed by thread, of vectors with the share of
each slice that the thread spent running, from 0.0 to 1.0.

The CPU time between two samples of a thread is spread evenly over the
time that the second one stands for: see `eprof--sample-start'.
But if it includes GC, what doesn't fit in the rest was used by the GC.
A thread's first sample stands for one sampling interval."
  (let* ((threads (eprof--thread-samples profile))
         (interval (* 1e6 (or (eprof-profile-interval profile) 0.01)))
         (start (float (car range)))
         (slice (/ (- (cdr range) start) columns))
         (usage (make-vector (length threads) nil)))
    (dotimes (thread (length threads))
      (let ((slices (make-vector columns 0.0))
            (last-time nil) (last-cpu nil))
        (cl-loop
         for (nil time cpu) across (aref threads thread)
         do (let* ((from (float (if last-time
                                        (eprof--sample-start
                                         profile time cpu last-time last-cpu)
                                      (- time interval))))
                   (elapsed (- time from))
                   (ran (if (and cpu last-cpu)
                            (max 0 (- cpu last-cpu))
                          (min elapsed interval))))
              (when (and (> elapsed 0) (> time start) (< from (cdr range)))
                (let* ((pauses (eprof--pauses-between profile from time))
                       (paused (cl-loop for (a . b) in pauses sum (- b a)))
                       (running (- elapsed paused)))
                  (cl-flet ((spread (from to ran length)
                              (let ((share (min 1.0 (/ ran (float length)))))
                                (cl-loop
                                 for i from (max 0 (floor (- from start) slice))
                                 to (min (1- columns)
                                         (floor (- to start) slice))
                                 for left = (+ start (* i slice))
                                 for overlap = (- (min to (+ left slice))
                                                  (max from left))
                                 when (> overlap 0)
                                 do (aset slices i
                                          (min 1.0 (+ (aref slices i)
                                                      (* share
                                                         (/ overlap
                                                            slice)))))))))
                    (if (null pauses)
                        (spread from time ran elapsed)
                      (cl-loop for (a . b) in (eprof--running-ranges
                                               profile from time)
                               do (spread a b (min ran running) running))
                      (when (> ran running)
                        (cl-loop for (a . b) in pauses
                                 do (spread a b (- ran running) paused)))))))
              (setq last-time time
                    last-cpu cpu)))
        (aset usage thread slices)))
    usage))

(defconst eprof--strip-gc-share 0.25
  "The share of a slice of time spent in GC from which to mark it.")

(defun eprof--paused-shares (profile range columns)
  "Return the share of each of COLUMNS slices of RANGE spent in GC."
  (let ((slice (/ (- (cdr range) (car range)) (float columns))))
    (vconcat (cl-loop for i below columns
                      for start = (+ (car range) (* i slice))
                      collect (/ (eprof--paused-time profile start
                                                           (+ start slice))
                                 slice)))))

(defun eprof--gc-label (state)
  "Return how much of the time that STATE's views show was spent in GC.
It is for the header line, and is empty if that was nothing, or unknown."
  (let* ((profile (eprof-state-profile state)))
    (if (zerop (length (eprof--pauses profile)))
        ""
      (let* ((range (eprof--chart-range state))
             (paused (eprof--paused-time profile (car range)
                                               (cdr range))))
        (if (zerop paused)
            ""
          (propertize
           (format " · GC %s (%d%%)" (eprof--format-time paused)
                   (round (* 100.0 paused) (- (cdr range) (car range))))
           'help-echo "Time in garbage collection, when there are no \
samples"))))))

(defun eprof--average-usage (profile range thread)
  "Return the average CPU usage of THREAD of PROFILE in the time RANGE.
It is 1.0 for a whole CPU.  If THREAD is nil, add up every thread's."
  (let ((usage (eprof--cpu-usage profile range 1)))
    (if thread
        (aref (aref usage thread) 0)
      (cl-loop for slices across usage sum (aref slices 0)))))

(defun eprof--strip-shown-range ()
  "Return the time range that the timeline shows."
  (let ((state (eprof--state)))
    (or (car (eprof-state-ranges state))
        (eprof--full-range (eprof-state-profile state)))))

;;; Modes and keys

(defvar eprof-timeline-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [down-mouse-1] 'eprof-timeline-mouse-select)
    (define-key map [mouse-1] 'ignore)
    (define-key map [drag-mouse-1] 'ignore)
    (define-key map [double-mouse-1] 'ignore)
    (define-key map [triple-mouse-1] 'ignore)
    (define-key map (kbd "C-SPC") 'eprof-timeline-mark)
    (define-key map (kbd "C-@") 'eprof-timeline-mark)
    (define-key map (kbd "C-g") 'eprof-timeline-cancel)
    (define-key map "c" 'eprof-timeline-cancel)
    (define-key map (kbd "RET") 'eprof-timeline-zoom)
    (define-key map "u" 'eprof-timeline-zoom-out)
    (define-key map "l" 'eprof-timeline-zoom-out)
    (define-key map "^" 'eprof-timeline-zoom-out)
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map [backspace] 'eprof-pop-transform)
    (define-key map [delete] 'eprof-pop-transform)
    (define-key map [deletechar] 'eprof-pop-transform)
    (define-key map (kbd "SPC") 'eprof-timeline-select-thread)
    (define-key map [S-left] 'eprof-timeline-extend-backward)
    (define-key map [S-right] 'eprof-timeline-extend-forward)
    (define-key map "n" 'eprof-timeline-next-line)
    (define-key map "p" 'eprof-timeline-previous-line)
    (define-key map [remap next-line] 'eprof-timeline-next-line)
    (define-key map [remap previous-line] 'eprof-timeline-previous-line)
    (define-key map "t" 'eprof-select-thread)
    (define-key map "/" 'eprof-filter)
    (define-key map "s" 'eprof-search)
    (define-key map "H" 'eprof-toggle-hidden-frames)
    (define-key map "0" 'eprof-timeline)
    (define-key map "o" 'eprof-other-view)
    (define-key map "?" 'eprof-timeline-menu)
    (dolist (key '("1" "2" "3" "4" "5" "6" "e" "z" "|" "," "E" "L" "G" "B" "q"))
      (define-key map key 'eprof-timeline-run-in-view))
    map)
  "Keymap of `eprof-timeline-mode'.")

(define-derived-mode eprof-timeline-mode special-mode "eprof-timeline"
  "Mode for the timeline: the CPU usage of each thread over time.

A thread's line is blank when it was idle, and has another background
when the thread did not exist, if the profile is of wall-clock time.

Click a time, or move point to it, to see what the thread was doing
then: the call tree, function table or graph below moves to it, without
filtering anything.  The header line tells how much CPU the thread used.
\\`C-g' or \\`c' clears this mark, and so does [clear] in the header line.

Drag with \\`mouse-1' to select a time range, or use \\`S-<left>' and
\\`S-<right>', or press \\`C-SPC' and move: the profile views then show
only the samples taken in it, and their header lines say so.  \\`RET'
zooms into the selection, \\`l' undoes it or goes back to the previous
range, in the views too, and \\`C-g' cancels it.  As in the views, \\`DEL'
undoes the last transform.  The zooms in the header
line can be clicked to go back to them.

Click a thread's name, or press \\`SPC' on it, to show only its samples.
[all threads] in the header line, or \\`SPC' again, shows those of every
thread.  The stack chart shows a single thread, which is then the one
marked here, and clicking a time of another thread shows that one.

Counters, such as of memory, have lines after the threads: the mouse
on one tells its value, and the header line tells their values at the
mark and what they did in the selection.

The views' keys \\`1' to \\`6' also work here, \\`o' goes to the view and back, and
\\`0' hides the timeline, and \\`q' quits the view along with it.  \\`?' shows
a menu of these commands.

\\{eprof-timeline-mode-map}"
  (setq truncate-lines t
        buffer-undo-list t
        mode-line-format nil
        window-size-fixed 'height
        header-line-format '(:eval (eprof--strip-header-line)))
  (setq-local auto-hscroll-mode nil)
  (add-hook 'post-command-hook #'eprof--strip-post-command nil t)
  (add-hook 'window-size-change-functions #'eprof--strip-resized nil t)
  (add-hook 'window-configuration-change-hook
            #'eprof--strip-check-later nil t))

(defvar eprof-timeline-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] 'eprof-timeline-header-click)
    (define-key map [header-line mouse-2] 'eprof-timeline-header-click)
    map)
  "Keymap of the buttons in the timeline's header line.")

(defun eprof--strip-button (label action help &optional face)
  "Return LABEL as a button of the timeline's header line.
ACTION is `zoom', `all-threads', `clear-spot', or the number of zooms to
keep, undoing the selection."
  (propertize label
              'eprof-timeline-action action
              'face face
              'mouse-face 'highlight
              'help-echo (concat "mouse-1: " help)
              'local-map eprof-timeline-header-map))

(defun eprof-timeline-header-click (event)
  "Do what the button clicked on in the timeline's header line says."
  (interactive "e")
  (let* ((posn (event-start event))
         (string (posn-string posn))
         (action (and string
                      (get-text-property (cdr string)
                                         'eprof-timeline-action
                                         (car string)))))
    (with-selected-window (posn-window posn)
      (setq eprof--strip-anchor nil)
      (cond ((eq action 'zoom) (eprof-timeline-zoom))
            ((eq action 'all-threads) (eprof--set-thread nil))
            ((eq action 'clear-spot) (eprof--strip-clear-spot))
            ((integerp action)
             (eprof--set-ranges
              (last (eprof-state-ranges (eprof--state))
                    action)))))))

(defun eprof--strip-header-line ()
  "Return the timeline's header line: zooms, thread, selection and spot."
  (if (null eprof--state)
      ""
    (let* ((state eprof--state)
           (profile (eprof-state-profile state))
           (full (eprof--full-range profile))
           (ranges (eprof-state-ranges state))
           (preview (eprof-state-preview state))
           (thread (eprof-state-thread state))
           (spot eprof--strip-spot))
      (concat
       (propertize " " 'display '(space :align-to 0))
       (eprof--escape
        (concat
         (propertize "Timeline" 'face 'eprof-column-title-face)
         " · "
         (eprof--strip-button
          (eprof--format-time (- (cdr full) (car full)))
          0 "show the whole profile")
         (cl-loop for range in (reverse ranges)
                  for keep from 1
                  concat " › "
                  concat (eprof--strip-button
                          (eprof--range-label profile range)
                          keep "go back to this range"))
         (and (or ranges preview)
              (concat " "
                      (eprof--strip-button
                       "[reset]" 0 "undo the zooms and the selection"
                       'link)))
         ;; The stack chart cannot show them all.
         (and thread (not (eprof--strip-chart-p state))
              (concat
               "  "
               (propertize (eprof--abbreviate
                            (aref (eprof-profile-threads profile) thread)
                            20)
                           'face 'bold)
               " "
               (eprof--strip-button "[all threads]" 'all-threads
                                          "show the samples of every thread"
                                          'link)))
         (and preview
              (concat
               "  "
               (propertize (format "selected %s (%s), %s"
                                   (eprof--range-label profile preview)
                                   (eprof--format-time
                                    (- (cdr preview) (car preview)))
                                   (eprof--format-usage
                                    (eprof--strip-preview-usage)))
                           'face 'eprof-timeline-selection)
               (eprof--counters-text profile preview)
               " "
               (eprof--strip-button "[zoom]" 'zoom
                                          "zoom into the selection" 'link)
               " "
               (eprof--strip-button "[clear]" (length ranges)
                                          "undo the selection" 'link)))
         (and spot
              (concat
               "  at "
               (eprof--range-label profile (cdr spot))
               " "
               (eprof--strip-button "[clear]" 'clear-spot
                                          "clear this mark" 'link)
               " "
               (eprof--format-usage eprof--strip-spot-usage)
               ", "
               eprof--strip-spot-label
               (let ((middle (/ (+ (cadr spot) (cddr spot)) 2.0)))
                 (eprof--counters-text profile (cons middle middle)))))))))))

;;; Counters

(defun eprof--counter-interval (profile)
  "Return the time before the first sample of a counter of PROFILE.
It is the sampling interval, in microseconds."
  (* 1e6 (or (eprof-profile-interval profile) 0.001)))

(defun eprof--counter-levels (counter)
  "Return the level of COUNTER after each of its samples, from 0."
  (let ((level 0))
    (cl-map 'vector (lambda (count) (setq level (+ level count)))
            (eprof-counter-counts counter))))

(defun eprof--counter-sample-start (counter i interval)
  "Return the start of the time that sample I of COUNTER is of.
INTERVAL is that of the first."
  (let ((times (eprof-counter-times counter)))
    (if (= i 0) (- (aref times 0) interval) (aref times (1- i)))))

(defun eprof--counter-slices (counter range columns interval)
  "Return the values of COUNTER in RANGE, split in COLUMNS slices.
The result is a vector with a number or nil for each slice.  For a
level, it is the most there was in the slice; for a rate, the average,
per second, over the part of the slice that its samples are of.  It is
nil where there is nothing to tell: before the first sample, more than
INTERVAL after the last, or for a rate, where no sample is of."
  (let* ((times (eprof-counter-times counter))
         (n (length times))
         (start (float (car range)))
         (slice (/ (- (cdr range) start) columns))
         (slices (make-vector columns nil)))
    (if (eq (eprof-counter-kind counter) :accumulated)
        (let ((levels (eprof--counter-levels counter))
              (i 0) (last nil))
          (while (and (< i n) (< (aref times i) start))
            (setq last (aref levels i))
            (cl-incf i))
          (dotimes (column columns)
            (let* ((from (+ start (* column slice)))
                   (end (+ start (* (1+ column) slice)))
                   ;; The level before, unless it changed right then.
                   (most (and (not (and (< i n) (<= (aref times i) from)))
                              last)))
              (while (and (< i n) (< (aref times i) end))
                (setq most (if most (max most (aref levels i))
                             (aref levels i))
                      last (aref levels i))
                (cl-incf i))
              (when (and most (or (< i n)
                                  (<= from (+ (aref times (1- n)) interval))))
                (aset slices column most)))))
      (let ((sums (make-vector columns 0.0))
            (covered (make-vector columns 0.0)))
        (dotimes (i n)
          (let* ((a (eprof--counter-sample-start counter i interval))
                 (b (aref times i))
                 (duration (max 1 (- b a)))
                 (count (aref (eprof-counter-counts counter) i)))
            (when (and (< a (cdr range)) (> b start))
              (cl-loop
               for column from (max 0 (floor (- a start) slice))
               below (min columns (1+ (floor (- b start) slice)))
               for from = (+ start (* column slice))
               for overlap = (- (min b (+ from slice)) (max a from))
               when (> overlap 0)
               do (cl-incf (aref sums column)
                           (/ (* count overlap) duration))
               (cl-incf (aref covered column) overlap)))))
        (dotimes (column columns)
          (when (> (aref covered column) 0)
            (aset slices column (/ (* 1e6 (aref sums column))
                                   (aref covered column)))))))
    slices))

(defun eprof--counter-scale (counter values)
  "Return the bottom and top of COUNTER's graph of VALUES, as a cons.
VALUES are numbers or nil.  A level goes from the least to the most, and
a rate from 0."
  (let ((known (delq nil (append values nil))))
    (cons (if (and known (eq (eprof-counter-kind counter) :accumulated))
              (apply #'min known)
            0)
          (if known (apply #'max known) 0))))

(defun eprof--counter-value (counter time interval)
  "Return the value of COUNTER at TIME, or nil if unknown.
That of a level is after the last sample before TIME, and that of a
rate, per second, of the sample whose time TIME is in."
  (let* ((times (eprof-counter-times counter))
         (n (length times))
         (i (cl-loop for i below n
                     while (<= (aref times i) time)
                     finally return i)))
    (if (eq (eprof-counter-kind counter) :accumulated)
        (and (> i 0) (<= time (+ (aref times (1- n)) interval))
             (aref (eprof--counter-levels counter) (1- i)))
      (when (and (< i n)
                 (> time (eprof--counter-sample-start counter i interval)))
        (/ (* 1e6 (aref (eprof-counter-counts counter) i))
           (max 1 (- (aref times i)
                     (eprof--counter-sample-start counter i interval))))))))

(defun eprof--counter-change (counter range)
  "Return how much COUNTER changed in the time RANGE: its counts there."
  (cl-loop for time across (eprof-counter-times counter)
           for count across (eprof-counter-counts counter)
           when (and (> time (car range)) (<= time (cdr range)))
           sum count))

(defun eprof--counter-most-rate (counter interval)
  "Return the most per second that COUNTER, a rate, ever had."
  (or (eprof-counter-most-rate counter)
      (setf (eprof-counter-most-rate counter)
            (cl-loop for i below (length (eprof-counter-times counter))
                     maximize (/ (* 1e6 (aref (eprof-counter-counts counter)
                                              i))
                                 (max 1 (- (aref (eprof-counter-times counter)
                                                 i)
                                           (eprof--counter-sample-start
                                            counter i interval))))))))

(defun eprof--counter-text (counter value &optional signed most)
  "Return VALUE, of COUNTER, as text.
If SIGNED, it is a change, which has a sign.  MOST is the most per
second that a counter of percents had, which is its 100%."
  (let* ((rate (eq (eprof-counter-kind counter) :rate))
         (sign (if (and signed (> value 0)) "+" ""))
         (text
          (pcase (eprof-counter-unit counter)
            (:bytes (concat (if (< value 0) "-" sign)
                            (eprof--format-bytes (round (abs value)))))
            (:percent (if (and rate most (> most 0))
                          (format "%s%d%%" sign (round (* 100 value) most))
                        (format "%s%.3g" sign value)))
            (_ (format "%s%.4g" sign value)))))
    (if (and rate (not (eq (eprof-counter-unit counter) :percent)))
        (concat text "/s")
      text)))

(defun eprof--counter-summary (profile counter range)
  "Return what COUNTER of PROFILE did in RANGE, or at it if it is a moment.
That is its value then, or how much it changed, or its average rate."
  (let ((interval (eprof--counter-interval profile))
        (moment (< (- (cdr range) (car range)) 1)))
    (if (or moment (eq (eprof-counter-kind counter) :rate))
        (let ((value (if moment
                         (eprof--counter-value counter (car range) interval)
                       (aref (eprof--counter-slices counter range 1 interval)
                             0))))
          (and value
               (eprof--counter-text
                counter value nil
                (and (eq (eprof-counter-unit counter) :percent)
                     (eprof--counter-most-rate counter interval)))))
      (eprof--counter-text counter (eprof--counter-change counter range) t))))

(defun eprof--counter-label (profile counter)
  "Return the name of COUNTER of PROFILE, as the timeline shows it.
If others have the same, it has that of its process, or of its thread."
  (let ((name (eprof-counter-name counter))
        (thread (eprof-counter-thread counter)))
    (if (and thread
             (cl-find-if (lambda (other)
                           (and (not (eq other counter))
                                (equal (eprof-counter-name other) name)))
                         (eprof-profile-counters profile)))
        (format "%s (%s)" name
                (or (eprof--thread-info profile thread :process)
                    (eprof--thread-info profile thread :pid)
                    (aref (eprof-profile-threads profile) thread)))
      name)))

(defvar-local eprof--counters-text nil
  "The last text of `eprof--counters-text', as (PROFILE RANGE TEXT).
The header line is redrawn often.")

(defun eprof--counters-text (profile range)
  "Return what PROFILE's counters did in RANGE, for the header line."
  (if (and (eq (car eprof--counters-text) profile)
           (equal (cadr eprof--counters-text) range))
      (nth 2 eprof--counters-text)
    (let ((text (mapconcat
                 (lambda (counter)
                   (let ((summary (eprof--counter-summary profile counter
                                                          range)))
                     (if summary
                         (format " · %s %s"
                                 (eprof--counter-label profile counter)
                                 summary)
                       "")))
                 (eprof-profile-counters profile) "")))
      (setq eprof--counters-text (list profile range text))
      text)))

(defun eprof--format-usage (usage)
  "Return USAGE, a share of a CPU, for the header line."
  (format "%d%% CPU" (round (* 100 usage))))

(defun eprof--strip-preview-usage ()
  "Return the average CPU usage in the selected time range.
It is that of the thread shown, or of all threads together."
  (let* ((state (eprof--state))
         (key (list (eprof-state-profile state)
                    (eprof-state-preview state)
                    (eprof--strip-thread state))))
    (unless (equal key (car eprof--strip-preview-usage))
      (setq eprof--strip-preview-usage
            (cons key (apply #'eprof--average-usage key))))
    (cdr eprof--strip-preview-usage)))

;;; Drawing

(defun eprof--strip-threads (profile)
  "Return PROFILE's threads in the order the timeline shows them:
the busiest ones first."
  (let ((counts (eprof--thread-loads profile)))
    (sort (number-sequence 0 (1- (length counts)))
          (lambda (a b) (> (aref counts a) (aref counts b))))))

(defun eprof--strip-chart-p (state)
  "Return true if one of STATE's views is the stack chart."
  (cl-some (lambda (buffer)
             (eq (buffer-local-value 'eprof--view buffer) 'stack-chart))
           (eprof--buffers state)))

(defun eprof--strip-thread (state)
  "Return the thread that STATE's views show, or nil if they show all.
The stack chart always shows a single one, even if none was selected."
  (if (eprof--strip-chart-p state)
      (eprof--timeline-thread state)
    (eprof-state-thread state)))

(defun eprof--strip-ruler (profile range columns)
  "Return a ruler for RANGE of PROFILE, split in COLUMNS slices."
  (let* ((origin (car (eprof--full-range profile)))
         (start (- (car range) origin))
         (length (- (cdr range) (car range)))
         (slice (/ length (float columns)))
         ;; The first of 1, 2, 5, 10... µs at least 12 columns wide.
         (step (cl-loop for unit = 1 then (* unit 10)
                        thereis (cl-loop for n in '(1 2 5)
                                         when (>= (* n unit) (* 12 slice))
                                         return (* n unit))))
         (ruler ""))
    (cl-loop for time from (* step (ceiling start step)) by step
             for column = (floor (- time start) slice)
             while (< column columns)
             do (let ((label (concat "╷" (eprof--format-time time step))))
                  (when (<= (+ column (length label)) columns)
                    (setq ruler (concat ruler
                                        (make-string (- column (length ruler))
                                                     ?\s)
                                        label)))))
    ruler))

(defun eprof--window-columns (window)
  "Return how many characters fit in a line of WINDOW."
  (window-max-chars-per-line window))

(defun eprof--strip-refresh ()
  "Redraw the timeline in the current buffer."
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (range (eprof--strip-shown-range))
         (names (eprof-profile-threads profile))
         (window (get-buffer-window nil t))
         (label-width (min 20 (1+ (max (cl-loop for name across names
                                                maximize (string-width name))
                                       (cl-loop for counter across
                                                (eprof-profile-counters profile)
                                                maximize (string-width
                                                          (eprof--counter-label
                                                           profile counter))
                                                into most
                                                finally return (or most 0))))))
         (columns (max 10 (- (if window
                                 (eprof--window-columns window)
                               80)
                             label-width 1)))
         (key (list profile range columns))
         (selected (eprof--strip-thread state))
         (line (line-number-at-pos))
         (column (current-column))
         (new (= (buffer-size) 0))
         (inhibit-read-only t)
         ;; Drawing is not editing: leave the region alone.
         (deactivate-mark nil))
    (unless (equal key (car eprof--strip-usage))
      (setq eprof--strip-usage
            (cons key (eprof--cpu-usage profile range columns))))
    (setq eprof--strip-columns columns
          eprof--strip-label-width label-width)
    (erase-buffer)
    (insert (propertize (concat (make-string label-width ?\s)
                                (eprof--strip-ruler profile range columns))
                        'face 'shadow))
    (cl-loop
     with paused = (eprof--paused-shares profile range columns)
     for thread in (eprof--strip-threads profile) do
      (let ((shown (or (null selected) (eql selected thread)))
            (from (1+ (point))))
        (insert "\n"
                (propertize (truncate-string-to-width
                             (concat (truncate-string-to-width
                                      (aref names thread) (1- label-width)
                                      nil nil "…")
                                     " ")
                             label-width nil ?\s)
                            'face (cond ((eql selected thread) 'bold)
                                        ((not shown) 'shadow)))
                (cl-loop
                 with life = (eprof--thread-lifetime profile thread)
                 with slice = (/ (- (cdr range) (car range)) (float columns))
                 for share across (aref (cdr eprof--strip-usage) thread)
                 for time from (car range) by slice
                 for paused across paused
                 for gc = (and (>= paused eprof--strip-gc-share)
                               '(eprof-gc-face))
                 concat
                 (cond ((>= share 0.01)
                        (propertize
                         (string (aref eprof--strip-bars
                                       (max 1 (round (* 7 share)))))
                         'face (cons (if shown 'eprof-timeline-face
                                       'shadow)
                                     gc)))
                       (gc (propertize " " 'face gc))
                       ((and life (or (<= (+ time slice) (car life))
                                      (>= time (cdr life))))
                        (propertize " " 'face 'eprof-timeline-absent))
                       (t " "))))
        (add-text-properties
         from (point)
         (list 'eprof-thread thread
               'help-echo (format "%s\n\n\
mouse-1: on the name, show only this thread\n\
mouse-1: on a time, show what was running\n\
drag mouse-1: select a time range"
                                  (eprof--thread-description profile
                                                             thread))))))
    (cl-loop
     with interval = (eprof--counter-interval profile)
     for counter across (eprof-profile-counters profile)
     for index from 0
     do (let* ((values (eprof--counter-slices counter range columns
                                              interval))
               (scale (eprof--counter-scale counter values))
               (span (- (cdr scale) (car scale)))
               (level (eq (eprof-counter-kind counter) :accumulated))
               (color (eprof-counter-color counter))
               (face (if (and (stringp color) (color-defined-p color))
                         (list :foreground color)
                       'eprof-counter-face))
               (from (1+ (point))))
          (insert "\n"
                  (propertize (truncate-string-to-width
                               (concat (truncate-string-to-width
                                        (eprof--counter-label profile counter)
                                        (1- label-width) nil nil "…")
                                       " ")
                               label-width nil ?\s)
                              'face 'italic)
                  (cl-loop
                   for value across values
                   concat
                   (let ((bar (cond ((null value) nil)
                                    ;; As in the Firefox Profiler, a level
                                    ;; is drawn from the least shown.
                                    ;; Halves up, whatever the rounding
                                    ;; errors.
                                    (level (if (> span 0)
                                               (1+ (floor
                                                    (+ 0.5 1e-9
                                                       (/ (* 6.0 (- value
                                                                    (car scale)))
                                                          span))))
                                             4))
                                    ((and (> value 0) (> span 0))
                                     (max 1 (floor (+ 0.5 1e-9
                                                      (/ (* 7.0 value)
                                                         span))))))))
                     (if bar
                         (propertize (string (aref eprof--strip-bars bar))
                                     'face face)
                       " "))))
          (add-text-properties from (point)
                               (list 'eprof-counter index
                                     'help-echo #'eprof--strip-counter-echo))))
    (goto-char (point-min))
    (forward-line (if new 1 (1- line)))
    (move-to-column (if new label-width column))
    (eprof--strip-clamp-point)
    (when eprof--strip-position
      (setq eprof--strip-position (eprof--strip-position)))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-hscroll window 0)
      (set-window-point window (point)))
    (eprof--strip-draw-selection)
    (eprof--strip-update-spot)
    (eprof--chart-align state)
    (eprof--marker-chart-align state)))

(defun eprof--strip-counter-echo (_window object position)
  "Return the help of the counter at POSITION in OBJECT, the timeline.
That is its name and, on a time, its value then."
  (when (bufferp object)
    (with-current-buffer object
      (save-excursion
        (goto-char position)
        (let* ((profile (eprof-state-profile (eprof--state)))
               (counter (aref (eprof-profile-counters profile)
                              (get-text-property position 'eprof-counter)))
               (slice (eprof--strip-slice-at-point))
               (range (and slice (eprof--strip-slices-range slice slice)))
               (interval (eprof--counter-interval profile))
               (value (and range (aref (eprof--counter-slices
                                        counter range 1 interval)
                                       0)))
               (summary (and value
                             (eprof--counter-text
                              counter value nil
                              (and (eq (eprof-counter-unit counter) :percent)
                                   (eprof--counter-most-rate counter
                                                             interval))))))
          (concat (eprof--counter-label profile counter)
                  (let ((text (eprof-counter-description counter)))
                    (if text (concat ": " text) ""))
                  (cond (summary
                         (format "\n%s %s, at %s"
                                 (if (eq (eprof-counter-kind counter) :rate)
                                     "averaging" "up to")
                                 summary (eprof--range-label profile range)))
                        (range "\nunknown then")
                        (t ""))
                  "\n\ndrag mouse-1: select a time range"))))))

(defun eprof--strip-range-slices (range)
  "Return the slices of the time RANGE, as (FIRST . END)."
  (let* ((shown (eprof--strip-shown-range))
         (slice (/ (- (cdr shown) (car shown))
                   (float eprof--strip-columns)))
         (first (round (- (car range) (car shown)) slice)))
    (cons first (max (1+ first)
                     (round (- (cdr range) (car shown)) slice)))))

(defun eprof--strip-draw-selection ()
  "Highlight the selected time range in the timeline."
  (mapc #'delete-overlay eprof--strip-overlays)
  (setq eprof--strip-overlays nil)
  (let ((preview (eprof-state-preview (eprof--state))))
    (when preview
      (cl-destructuring-bind (first . end)
          (eprof--strip-range-slices preview)
        (save-excursion
          (goto-char (point-min))
          (while (and (= (forward-line 1) 0) (not (eobp)))
            (let* ((start (+ (point) eprof--strip-label-width))
                   (overlay (make-overlay
                             (+ start first)
                             (min (line-end-position) (+ start end)))))
              (overlay-put overlay 'face 'eprof-timeline-selection)
              (push overlay eprof--strip-overlays))))))))

(defun eprof--strip-resized (window)
  "Redraw the timeline if WINDOW, which shows it, changed width."
  (when (windowp window)
    (with-current-buffer (window-buffer window)
      (when (and (eq eprof--view 'timeline)
                 (/= (max 10 (- (eprof--window-columns window)
                                eprof--strip-label-width 1))
                     eprof--strip-columns))
        (eprof--strip-refresh)))))

;;; Windows

(defun eprof--strip-window-target (state)
  "Return the window above which to show STATE's timeline, or nil.
It is the smallest one that holds every other window showing STATE's
profile: with callers and callees, the parent of all three."
  (let* ((main (eprof--part-window state))
         (windows (delq nil (mapcar (lambda (part)
                                      (eprof--part-window state part))
                                    '(callers callees))))
         (target main))
    (cl-flet ((inside-p (window)
                (while (and window (not (eq window target)))
                  (setq window (window-parent window)))
                window))
      (while (and target (not (cl-every #'inside-p windows)))
        (setq target (window-parent target))))
    (or target main)))

(defun eprof--strip-show (state)
  "Show STATE's timeline above its other views, if it should be shown.
Do nothing if there is no room."
  (when (and eprof-show-timeline
             (eprof--times-known-p
                  (eprof-state-profile state)))
    (let* ((buffer (eprof--state-buffer state 'timeline))
           (window (get-buffer-window buffer))
           (target (eprof--strip-window-target state))
           (nthreads (length (eprof-profile-threads
                              (eprof-state-profile state))))
           ;; The header line and the ruler take one line each.
           (height (+ 2 (min nthreads eprof-timeline-max-threads)
                      (length (eprof-profile-counters
                               (eprof-state-profile state))))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'eprof-timeline-mode)
          (eprof-timeline-mode))
        (setq eprof--view 'timeline)
        (eprof--setup-buffer state))
      (when (and (null window) target
                 (>= (window-total-height target) (+ height 6)))
        (setq window (let ((window-min-height 2)
                           ;; So that TARGET gets the space back later.
                           (window-combination-limit t))
                       (ignore-errors
                         (split-window target (- height) 'above))))
        (when window
          (set-window-buffer window buffer)
          ;; Like the graphs, to line up with them.
          (set-window-fringes window 0 nil)
          (set-window-dedicated-p window t)))
      (with-current-buffer buffer
        (eprof--strip-refresh))
      window)))

(defun eprof--strip-delete (state)
  "Remove STATE's timeline from the screen."
  (let ((buffer (eprof--part-buffer state 'timeline)))
    (when buffer
      (with-current-buffer buffer
        (eprof--strip-clear-spot))
      (dolist (window (get-buffer-window-list buffer nil t))
        (if (window-deletable-p window)
            (ignore-errors (delete-window window))
          (set-window-dedicated-p window nil)
          (switch-to-prev-buffer window 'kill)))
      (kill-buffer buffer)
      (eprof--chart-align state)
      (eprof--marker-chart-align state))))

(defun eprof--strip-check-later ()
  "Remove the current buffer's timeline soon if it is left on its own."
  ;; Not now: this may be in the middle of a change of windows.
  (run-with-timer 0 nil #'eprof--strip-check (current-buffer)))

(defun eprof--strip-check (buffer)
  "Remove the timeline in BUFFER unless its profile's view is shown too."
  (when (buffer-live-p buffer)
    (let ((state (buffer-local-value 'eprof--state buffer)))
      (when (and state
                 (get-buffer-window buffer t)
                 (not (cl-some (lambda (other)
                                 (and (not (eq other buffer))
                                      (get-buffer-window other t)))
                               (eprof--buffers state))))
        (eprof--strip-delete state)))))

(defun eprof-timeline ()
  "Show or hide the timeline, a strip above the profile view.
It shows each thread's CPU usage over time.  See
`eprof-timeline-mode' for what it does, and
`eprof-show-timeline' to show it by default."
  (interactive)
  (let* ((state (eprof--state))
         (strip (eprof--part-buffer state 'timeline)))
    (if (and strip (get-buffer-window strip))
        (progn
          (setq eprof-show-timeline nil)
          (when (eq (current-buffer) strip)
            (eprof--strip-select-view))
          (eprof--strip-delete state)
          ;; Without the timeline, a selection would be hard to undo.
          (when (eprof-state-preview state)
            (eprof--set-ranges (eprof-state-ranges state))))
      (unless (eprof--times-known-p
                  (eprof-state-profile state))
        (user-error "%s" (eprof--no-times-text state "The timeline")))
      (setq eprof-show-timeline t)
      (select-window (or (eprof--strip-show state)
                         (user-error "No room for the timeline"))))))

(defun eprof--strip-select-view ()
  "Select the window of the view under the timeline."
  (let ((window (eprof--part-window (eprof--state))))
    (unless window
      (user-error "The profile's view is not shown"))
    (select-window window)
    (set-buffer (window-buffer window))))

(defun eprof-other-view ()
  "Select the timeline, or in the timeline, the view under it.
Show the timeline if it is not."
  (interactive)
  (if (eq eprof--view 'timeline)
      (eprof--strip-select-view)
    (let ((window (eprof--part-window (eprof--state) 'timeline)))
      (if window
          (select-window window)
        (eprof-timeline)))))

(defun eprof-timeline-run-in-view ()
  "Run this key's command in the view under the timeline."
  (interactive)
  (let ((keys (this-command-keys-vector)))
    (eprof--strip-select-view)
    (let ((command (key-binding keys)))
      (when command
        (setq this-command command)
        (call-interactively command)))))

(defun eprof--strip-call-in-view (command)
  "Call COMMAND in the view under the timeline, as from a menu."
  (eprof--strip-select-view)
  (setq this-command command)
  (call-interactively command))

;;; Selecting time and threads

(defun eprof--strip-clamp-point ()
  "Move point to the nearest slice of a thread."
  (let ((column (min (max (current-column) eprof--strip-label-width)
                     (+ eprof--strip-label-width
                        eprof--strip-columns -1))))
    (when (= (line-number-at-pos) 1)
      (forward-line 1))
    (move-to-column column)))

(defun eprof-timeline-next-line (&optional n)
  "Move down N threads, or up if N is negative.
Stop at the first and last threads without complaining."
  (interactive "^p")
  (let ((n (or n 1))
        (column (current-column)))
    (while (and (/= n 0)
                (let ((line (save-excursion
                              (and (zerop (forward-line (if (> n 0) 1 -1)))
                                   (text-property-not-all
                                    (point) (line-end-position)
                                    'eprof-thread nil)
                                   (point)))))
                  (when line
                    (goto-char line)
                    (move-to-column column)
                    t)))
      (setq n (if (> n 0) (1- n) (1+ n))))))

(defun eprof-timeline-previous-line (&optional n)
  "Move up N threads, or down if N is negative.
Stop at the first and last threads without complaining."
  (interactive "^p")
  (eprof-timeline-next-line (- (or n 1))))

(defun eprof--strip-slice-at-point ()
  "Return the index of the slice of time at point."
  (let ((slice (- (current-column) eprof--strip-label-width)))
    (and (<= 0 slice) (< slice eprof--strip-columns)
         slice)))

(defun eprof--strip-position ()
  "Return the thread and the slice at point, as (THREAD SLICE)."
  (list (get-text-property (point) 'eprof-thread)
        (eprof--strip-slice-at-point)))

(defun eprof--strip-slices-range (a b)
  "Return the time range from slice A to slice B, in either order."
  (let* ((range (eprof--strip-shown-range))
         (slice (/ (- (cdr range) (car range))
                   (float eprof--strip-columns))))
    (cons (+ (car range) (* (min a b) slice))
          (+ (car range) (* (1+ (max a b)) slice)))))

(defun eprof--set-preview (range)
  "Select the time RANGE in the timeline, or nothing if it is nil.
The views follow after a short pause."
  (let ((state (eprof--state)))
    (unless (equal range (eprof-state-preview state))
      (setf (eprof-state-preview state) range)
      (eprof--strip-clear-spot)
      (eprof--strip-draw-selection)
      (force-mode-line-update)
      (eprof--strip-cancel-update)
      (setq eprof--strip-timer
            (run-with-idle-timer 0.15 nil #'eprof--strip-update-views
                                 (current-buffer))))))

(defun eprof--strip-cancel-update ()
  (when eprof--strip-timer
    (cancel-timer eprof--strip-timer)
    (setq eprof--strip-timer nil)))

(defun eprof--strip-update-views (buffer)
  "Make the views show the time range selected in BUFFER's timeline."
  (eprof--strip-cancel-update)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((deactivate-mark nil))
        (eprof--invalidate)))))

(defun eprof--strip-post-command ()
  "Keep point on the threads, and mark the spot it moved to.
If a selection is being made, extend it instead.  Scrolling may move
point, but is not to mark anything."
  (when (eq eprof--view 'timeline)
    (eprof--strip-clamp-point)
    (let ((position (eprof--strip-position)))
      (unless (equal position eprof--strip-position)
        (cond ((and (symbolp this-command)
                    (string-match-p "scroll" (symbol-name this-command))))
              (eprof--strip-anchor
               (eprof--set-preview
                (eprof--strip-slices-range eprof--strip-anchor
                                                 (nth 1 position))))
              ((memq this-command '(eprof-timeline-extend-forward
                                    eprof-timeline-extend-backward)))
              ;; Not when the timeline was just shown.
              (eprof--strip-position
               (eprof--strip-follow-later)))
        (setq eprof--strip-position position)))))

;;; Moving the views to what was running at point

(defvar eprof--strip-follow-timer nil
  "Timer that moves the views to what was running at the timeline's point.")

(defun eprof--strip-follow-later ()
  "Call `eprof--strip-follow' after a short pause."
  (eprof--strip-cancel-follow)
  (setq eprof--strip-follow-timer
        (run-with-idle-timer 0.05 nil #'eprof--strip-follow
                             (current-buffer))))

(defun eprof--strip-cancel-follow ()
  (when eprof--strip-follow-timer
    (cancel-timer eprof--strip-follow-timer)
    (setq eprof--strip-follow-timer nil)))

(defun eprof--paused-at-p (profile range)
  "Whether PROFILE's program was stopped for GC in the middle of RANGE."
  (let ((middle (/ (+ (car range) (cdr range)) 2.0)))
    (eprof--pauses-between profile middle (+ middle 0.001))))

(defun eprof--sample-at (profile thread range)
  "Return the sample of THREAD that tells what it did in the time RANGE.
As in the stack chart, a sample stands for the time that led to it, from
`eprof--sample-start'.  Return the one that stands for the middle
of RANGE, or else for most of it, or nil if the thread was idle, or
stopped for GC.  The
sample is (STACK TIME CPU-TIME)."
  (let ((middle (/ (+ (car range) (cdr range)) 2.0))
        (last nil) (last-cpu nil)
        (best nil) (most 0))
    (unless (eprof--paused-at-p profile range)
     (cl-loop for sample across (aref (eprof--thread-samples profile)
                                     thread)
             for (nil time cpu) = sample
             for start = (eprof--sample-start profile time cpu
                                                    last last-cpu)
             for overlap = (- (min time (cdr range)) (max start (car range)))
             do (setq last time last-cpu cpu)
             when (and (< start middle) (<= middle time)) return sample
             do (when (> overlap most)
                  (setq best sample most overlap))
             finally return best))))

(defun eprof--strip-switch-thread ()
  "If the views show just one thread, make it the one at point."
  (let* ((state (eprof--state))
         (thread (get-text-property (point) 'eprof-thread))
         (shown (eprof--strip-thread state)))
    (when (and thread shown (not (eql thread shown)))
      (eprof--set-thread thread))))

(defun eprof--stack-label (profile stack)
  "Return the name of the function running in STACK, for the header line.
If it is not the program's own code, or belongs to the runtime or to
the frames that can be hidden, name the innermost other one too: see
`eprof-profile-internal-groups' and `eprof-profile-hideable'."
  (let* ((internal (eprof-profile-internal-groups profile))
         (own-p (lambda (f)
                  (and (eprof--own-kind-p
                        (eprof--function-kind profile f))
                       (let ((group (eprof--function-group profile f)))
                         (and group
                              (not (member group internal))
                              (not (eprof--hideable-group-p
                                    profile group)))))))
         (leaf (aref stack (1- (length stack))))
         (own (cl-find-if own-p stack :from-end t)))
    (concat (eprof--display-name profile leaf)
            (and own (not (eql own leaf))
                 (concat ", in " (eprof--display-name profile own))))))

(defun eprof--strip-follow (buffer)
  "Mark the spot at point in BUFFER, a timeline.
Move the views to what was running there."
  (eprof--strip-cancel-follow)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((state (eprof--state))
             (thread (get-text-property (point) 'eprof-thread))
             (slice (eprof--strip-slice-at-point))
             (deactivate-mark nil))
        (when (and thread slice)
          (setq eprof--strip-spot
                (cons thread (eprof--strip-slices-range slice slice)))
          (eprof--strip-update-spot)
          (let* ((sample (eprof--spot-sample state))
                 (stack (and sample
                             (eprof--shown-stack state sample thread))))
            (dolist (view (cl-remove buffer (eprof--buffers state)))
              (with-current-buffer view
                (pcase eprof--view
                  (`tree (when stack (eprof--tree-show-stack stack)))
                  (`table (when stack (eprof--table-show-stack stack)))
                  ((or `flamegraph `stack-chart)
                   (eprof--graph-show-node
                    (eprof--graph-spot-nodes state))))))))
        (force-mode-line-update t)))))

(defun eprof--strip-clear-spot ()
  "Unmark the timeline's spot, here and in the graphs."
  (eprof--strip-cancel-follow)
  (when eprof--strip-spot
    (setq eprof--strip-spot nil)
    (eprof--strip-update-spot)
    (dolist (buffer (eprof--buffers (eprof--state)))
      (with-current-buffer buffer
        (when (memq eprof--view '(flamegraph stack-chart))
          (eprof--graph-show-node nil))))
    (force-mode-line-update t)))

(defun eprof--strip-update-spot ()
  "Draw the spot in the timeline, and find what to say about it."
  (when eprof--strip-spot-overlay
    (delete-overlay eprof--strip-spot-overlay)
    (setq eprof--strip-spot-overlay nil))
  (when eprof--strip-spot
    (cl-destructuring-bind (thread . range) eprof--strip-spot
      (let* ((state (eprof--state))
             (profile (eprof-state-profile state))
             (shown (eprof--strip-thread state))
             (sample (eprof--sample-at profile thread range))
             (stack (and sample
                         (eprof--sample-stack state sample thread)))
             (slices (eprof--strip-range-slices range))
             (first (max 0 (car slices)))
             (end (min eprof--strip-columns (cdr slices)))
             (line (text-property-any (point-min) (point-max)
                                      'eprof-thread thread)))
        (setq eprof--strip-spot-usage
              (eprof--average-usage profile range thread)
              eprof--strip-spot-label
              (concat
               (cond ((eprof--paused-at-p profile range)
                      "garbage collection")
                     ((null sample)
                      (if (eprof--thread-lifetime profile thread)
                          "thread not running"
                        "idle, no samples"))
                     ((null stack) "not among the samples shown")
                     (t (eprof--stack-label profile stack)))
               (and shown (not (eql thread shown))
                    (format " (%s is not shown)"
                            (aref (eprof-profile-threads profile)
                                  thread)))))
        (when (and line (< first end))
          (let ((start (+ line eprof--strip-label-width))
                (color (face-background 'eprof-spot-face nil t)))
            (setq eprof--strip-spot-overlay
                  (make-overlay (+ start first) (+ start end)))
            (overlay-put eprof--strip-spot-overlay
                         ;; A solid block, whatever the CPU usage.
                         'face (if color
                                   (list :background color :foreground color)
                                 'eprof-spot-face))
            (overlay-put eprof--strip-spot-overlay 'priority 1)))))))

(defun eprof--spot-sample (state)
  "Return the sample at the spot of STATE's timeline, if its thread is shown.
See `eprof--sample-at'."
  (let* ((strip (eprof--part-buffer state 'timeline))
         (spot (and strip (buffer-local-value 'eprof--strip-spot strip)))
         (shown (eprof--strip-thread state)))
    (and spot
         (or (null shown) (eql (car spot) shown))
         (eprof--sample-at (eprof-state-profile state)
                                 (car spot) (cdr spot)))))

(defun eprof--graph-spot-nodes (state)
  "Return the current graph's nodes that ran at the spot of STATE's timeline."
  (let ((sample (eprof--spot-sample state)))
    (when sample
      (if (eq eprof--view 'stack-chart)
          (eprof--chart-nodes (nth 1 sample))
        (eprof--graph-stack-nodes
         (eprof--shown-stack
          state sample
          (car (buffer-local-value
                'eprof--strip-spot
                (eprof--part-buffer state 'timeline)))))))))

(defun eprof--sample-stack (state sample thread)
  "Return the stack of SAMPLE, of THREAD, with STATE's transforms.
Return nil if they or the filter leave it out."
  (let ((kept (eprof--kept-times state)))
    (and (or (null kept)
             (eprof--kept-range kept thread (nth 1 sample)))
         (car (car (eprof--transform-samples
                    (eprof-state-profile state)
                    :samples (vector (vector (nth 0 sample) thread 1))
                    :hide (eprof-state-hide state)
                    :transforms (reverse (eprof-state-transforms state))
                    :filter (eprof-state-filter state)))))))

(defun eprof--shown-stack (state sample thread)
  "Return the stack of SAMPLE, of THREAD, as STATE's views show it.
Return nil if they don't, because of a transform, filter or time range."
  (let ((range (eprof--range state)))
    (and (or (null range)
             (cl-find (nth 1 sample)
                      (eprof--thread-samples-between
                       (eprof-state-profile state) thread range)
                      :key (lambda (other) (nth 3 other))))
         (eprof--sample-stack state sample thread))))

(defvar-local eprof--tree-followed nil
  "Keys of the nodes expanded only to show what was running at some time.")

(defun eprof--tree-show-stack (stack)
  "Go to the node of STACK in the call tree, expanding its callers.
Collapse those that this expanded the last time.  In the inverted tree,
go to the function that was running."
  (dolist (key eprof--tree-followed)
    (remhash key eprof--expanded))
  (setq eprof--tree-followed nil)
  (let ((key (if (eprof-state-inverted (eprof--state))
                 (list (aref stack (1- (length stack))))
               (reverse (append stack nil)))))
    (cl-loop for caller on (cdr key)
             do (unless (gethash caller eprof--expanded)
                  (puthash caller t eprof--expanded)
                  (push caller eprof--tree-followed)))
    (eprof--tree-render)
    (when (eprof--tree-goto-key key)
      (let ((window (get-buffer-window nil t)))
        (when window
          (eprof--tree-follow-point window)))
      (eprof--show-point))))

(defun eprof--table-show-stack (stack)
  "Go to the line of the function that was running in STACK."
  (eprof--table-goto-function (aref stack (1- (length stack)))))

(defvar eprof-flamegraph--top)

(defun eprof--graph-stack-nodes (stack)
  "Return the nodes of STACK in the flame graph, outermost first."
  (let ((node eprof-flamegraph--top))
    (cl-loop for f across stack
             do (setq node (cl-find f (profiler-calltree-children node)
                                    :key #'eprof--calltree-function))
             while node collect node)))

(defun eprof--chart-nodes (time)
  "Return the nodes of the stack chart's sample at TIME, outermost first.
Return nil if the chart doesn't show that sample."
  (let ((node (cdr (assoc time eprof--chart-leaves)))
        (nodes '()))
    (while (and node (profiler-calltree-entry node))
      (push node nodes)
      (setq node (profiler-calltree-parent node)))
    nodes))

(defun eprof--calltree-key (node)
  "Return the key of NODE, a node of a flame graph, as in the call tree.
That is its function and those of its callers, innermost first.  Return
nil if one is a garbage collection, which the call tree does not show."
  (let ((key '()) (ok t))
    (while (and ok node (profiler-calltree-entry node))
      (let ((f (eprof--calltree-function node)))
        (if f (push f key) (setq ok nil)))
      (setq node (profiler-calltree-parent node)))
    (and ok (nreverse key))))

(defvar-local eprof--selection-overlays nil
  "The overlays on the frames of the selected call node.")

(defun eprof--graph-key-p (node key)
  "Whether NODE, a node of a graph, has KEY in the call tree.
See `eprof--calltree-key'."
  (while (and key node (profiler-calltree-entry node)
              (eql (eprof--calltree-function node) (car key)))
    (setq key (cdr key)
          node (profiler-calltree-parent node)))
  (and (null key) (or (null node) (null (profiler-calltree-entry node)))))

(defun eprof--graph-selected-positions (key)
  "Return the positions of the drawn frames of the call node with KEY.
If it has none, return those of its nearest caller that has some."
  (let ((positions nil))
    (while (and key (not positions))
      (setq positions
            (cl-loop for pos across eprof-flamegraph--frame-positions
                     for frame = (get-text-property
                                  pos 'eprof-flamegraph-frame)
                     when (and frame
                               (eprof--graph-key-p
                                (eprof-flamegraph-frame-node frame) key))
                     collect pos)
            key (cdr key)))
    (sort positions #'<)))

(defun eprof--graph-mark-selection ()
  "Mark the frames of the selected call node, and return the first one.
In the flame graph it has one frame, in the stack chart one for each
call.  If none is drawn, mark those of its nearest caller that has
some.  Return nil if there is no selection, or it is not in the graph."
  (mapc #'delete-overlay eprof--selection-overlays)
  (setq eprof--selection-overlays nil)
  (let ((key (and (memq eprof--view '(flamegraph stack-chart))
                  (eprof-state-selection (eprof--state)))))
    (when key
      (let ((positions (eprof--graph-selected-positions key)))
        (dolist (pos positions)
          (let ((frame (get-text-property pos 'eprof-flamegraph-frame))
                (start pos)
                (end (next-single-property-change
                      pos 'eprof-flamegraph-frame nil (point-max))))
            ;; Its border and padding before the label.
            (while (and (> start (point-min))
                        (eq (get-text-property (1- start)
                                               'eprof-flamegraph-frame)
                            frame))
              (setq start (1- start)))
            (let ((overlay (make-overlay start end)))
              (overlay-put overlay 'face 'eprof-selection-face)
              (overlay-put overlay 'priority 10)
              (push overlay eprof--selection-overlays))))
        (car positions)))))

(defun eprof--graph-select-at-point ()
  "Select the frame at point, if point moved since the flame graph
showed the selection.  This is for `post-command-hook'."
  (when (and (memq eprof--view '(flamegraph stack-chart))
             (not (eql (point) eprof--selection-point)))
    (setq eprof--selection-point (point))
    ;; Point may be on a gap, about to move to the frame beside it.
    (let* ((pos (if (get-text-property (point) 'eprof-flamegraph-frame)
                    (point)
                  (and (bound-and-true-p cursor-intangible-mode)
                       (ignore-errors
                         (cursor-sensor-tangible-pos (point)
                                                     (selected-window))))))
           (frame (and pos (get-text-property pos 'eprof-flamegraph-frame)))
           (key (and frame (eprof--calltree-key
                            (eprof-flamegraph-frame-node frame)))))
      (when key
        (eprof--select (eprof--state) key)
        (eprof--graph-mark-selection)))))

(defvar-local eprof--spot-nodes nil
  "The nodes that were running at the timeline's point, if any.")

(defvar-local eprof--spot-overlays nil
  "Overlays on the frames that were running at the timeline's point.")

(defun eprof--graph-show-node (nodes &optional stay)
  "Highlight NODES in the graph, and go to the innermost one drawn.
NODES are those of a stack, outermost first.  If nil, highlight none.
If STAY, do not move point."
  (mapc #'delete-overlay eprof--spot-overlays)
  (setq eprof--spot-overlays nil
        eprof--spot-nodes nodes)
  (let ((found -1) (target nil) (pos (point-min)))
    (while (and nodes (< pos (point-max)))
      (let* ((end (next-single-property-change pos 'eprof-flamegraph-frame
                                               nil (point-max)))
             (node (save-excursion
                     (goto-char pos)
                     (eprof-flamegraph-node-at-point)))
             (depth (and node (cl-position node nodes :test #'eq))))
        (when depth
          (let ((overlay (make-overlay pos end)))
            (overlay-put overlay 'face 'eprof-spot-face)
            (overlay-put overlay 'evaporate t)
            (push overlay eprof--spot-overlays))
          (when (> depth found)
            ;; The end of a frame is where the cursor can be.
            (setq found depth
                  target (1- end))))
        (setq pos end)))
    (when (and target (not stay))
      (goto-char target)
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-point window target)
        (unless (pos-visible-in-window-p target window)
          (with-selected-window window
            (goto-char target)
            (recenter)))))))

;;; Selecting

(defun eprof-timeline-mark ()
  "Start selecting a time range at point, or finish the selection."
  (interactive)
  (if eprof--strip-anchor
      (setq eprof--strip-anchor nil)
    (setq eprof--strip-anchor (eprof--strip-slice-at-point))
    (message "%s" (substitute-command-keys "Move to select a time range; \
\\<eprof-timeline-mode-map>\\[eprof-timeline-zoom] zooms into it"))))

(defun eprof-timeline-extend-forward (n)
  "Extend the selected time range to the next slice, or N slices on.
Start selecting at point if the last command did not select either."
  (interactive "p")
  (let ((here (eprof--strip-slice-at-point)))
    (setq eprof--strip-anchor nil)
    (unless (and eprof--strip-extend-anchor
                 (memq last-command '(eprof-timeline-extend-forward
                                      eprof-timeline-extend-backward)))
      (setq eprof--strip-extend-anchor here))
    (let ((slice (min (max 0 (+ here n)) (1- eprof--strip-columns))))
      (move-to-column (+ eprof--strip-label-width slice))
      (eprof--set-preview
       (eprof--strip-slices-range eprof--strip-extend-anchor
                                        slice)))))

(defun eprof-timeline-extend-backward (n)
  "Extend the selected time range to the previous slice, or N slices back.
See `eprof-timeline-extend-forward'."
  (interactive "p")
  (eprof-timeline-extend-forward (- n)))

(defun eprof-timeline-cancel ()
  "Cancel the selection of a time range, and unmark the spot."
  (interactive)
  (setq eprof--strip-anchor nil)
  (eprof--strip-clear-spot)
  (eprof--set-preview nil)
  (keyboard-quit))

(defun eprof-timeline-zoom ()
  "Zoom into the selected time range.
The views keep showing only its samples until zooming out."
  (interactive)
  (let* ((state (eprof--state))
         (preview (eprof-state-preview state)))
    (unless preview
      (user-error "Select a time range first: drag the mouse, \
or use the arrow keys with Shift"))
    (setq eprof--strip-anchor nil)
    (setf (eprof-state-preview state) nil)
    (push preview (eprof-state-ranges state))
    (eprof--strip-update-views (current-buffer))))

(defun eprof-timeline-zoom-out (&optional all)
  "Undo the selection of a time range, or else the last zoom.
With prefix argument ALL, undo all of them.  This works in every view.
Transforms are undone by \\<eprof-view-common-map>\
\\[eprof-pop-transform] instead."
  (interactive "P")
  (let ((state (eprof--state)))
    (dolist (buffer (eprof--buffers state))
      (when (eq (buffer-local-value 'eprof--view buffer) 'timeline)
        (with-current-buffer buffer
          (setq eprof--strip-anchor nil))))
    (cond ((and all (eprof--range state)) (eprof--set-ranges nil))
          ((eprof--pop-range))
          ((eprof-state-transforms state)
           (message "No time range; %s undoes the last transform"
                    (substitute-command-keys
                     "\\<eprof-view-common-map>\\[eprof-pop-transform]")))
          (t (message "No time range")))))

(defun eprof-timeline-select-thread ()
  "Show only the samples of the thread at point, or if it is, of all.
The stack chart cannot show all threads, so there just show this one."
  (interactive)
  (let* ((state (eprof--state))
         (thread (get-text-property (point) 'eprof-thread))
         (shown-p (eql thread (eprof--strip-thread state))))
    (when (and thread
               (not (and shown-p (eprof--strip-chart-p state))))
      (eprof--set-thread (unless shown-p thread)))))

(defun eprof-timeline-mouse-select (event)
  "Select the time range that the mouse is dragged over.
If EVENT is just a click on a thread's name, show only its samples.  If
it is a click on a time, undo the selection, and move the views to what
the thread was doing then, switching to it if they show just another."
  (interactive "e")
  (let* ((start (event-start event))
         (window (posn-window start)))
    (select-window window)
    (set-buffer (window-buffer window))
    (setq eprof--strip-anchor nil)
    (when (posn-point start)
      (goto-char (posn-point start))
      (eprof--strip-clamp-point)
      (let ((anchor (eprof--strip-slice-at-point))
            (name (< (car (posn-col-row start))
                     eprof--strip-label-width))
            (dragged nil)
            (next nil))
        (track-mouse
          (while (progn
                   (setq next (read-event))
                   (or (mouse-movement-p next)
                       (memq (car-safe next)
                             '(switch-frame select-window focus-in focus-out))))
            (when (mouse-movement-p next)
              (let ((slice (eprof--strip-mouse-slice next window)))
                (when (and slice (or dragged (/= slice anchor)))
                  (setq dragged t)
                  (move-to-column (+ eprof--strip-label-width slice))
                  (eprof--set-preview
                   (eprof--strip-slices-range anchor slice)))))))
        (unless (memq (event-basic-type next) '(mouse-1))
          (push next unread-command-events))
        (cond (dragged
               ;; Point moved, but to select.
               (setq eprof--strip-position
                     (eprof--strip-position)))
              (name
               (setq eprof--strip-position
                     (eprof--strip-position))
               (unless (eql (car eprof--strip-position)
                            (eprof--strip-thread (eprof--state)))
                 (eprof-timeline-select-thread)))
              (t
               (when (eprof-state-preview (eprof--state))
                 (eprof--set-preview nil)
                 (eprof--strip-update-views (current-buffer)))
               (eprof--strip-switch-thread)
               (eprof--strip-follow-later)))))))

(defun eprof--strip-mouse-slice (event window)
  "Return the slice of time under the mouse in EVENT, or the nearest one.
WINDOW is the timeline's; the mouse may be in another."
  (let* ((posn (event-start event))
         (column (car (posn-col-row posn)))
         (other (posn-window posn)))
    (when column
      (when (and (windowp other) (not (eq other window)))
        (setq column (+ column (- (window-left-column other)
                                  (window-left-column window)))))
      (min (max 0 (- column eprof--strip-label-width))
           (1- eprof--strip-columns)))))

;;;;; Markers
;;;
;;; Markers are intervals that the profiler recorded, rather than
;;; sampled: GCs (kind :gc), calls to traced functions (:trace) and
;;; intervals that the program marked (:user), such as those of SBCL's
;;; WITH-MARKER.  As in the Firefox Profiler, they have a chart and a
;;; table, and the stack chart shows those of programs above its stacks.
;;; Not every profiler records them.

(defun eprof--marker-end-time (profile marker)
  "Return when MARKER ended, or if it didn't, when PROFILE did."
  (or (eprof-marker-end marker)
      (max (eprof-marker-start marker) (cdr (eprof--full-range profile)))))

(defun eprof--marker-label (profile marker)
  "Return MARKER's name, as the views of PROFILE show it."
  (let ((name (eprof-marker-name marker)))
    (if (and eprof-downcase-names (eq (eprof-marker-kind marker) :trace)
             (eprof-profile-case-folded profile))
        (eprof--downcase-name name)
      name)))

(defun eprof--marker-short-label (profile marker width)
  "Return MARKER's name, without its package if WIDTH is too little.
Only the names of traced Common Lisp functions have packages: see
`eprof-profile-case-folded'."
  (let ((label (eprof--marker-label profile marker)))
    (if (and (eq (eprof-marker-kind marker) :trace)
             (eprof-profile-case-folded profile)
             (> (string-width label) width)
             (string-match "\\`[^][ ()|\":]+::?" label))
        (substring label (match-end 0))
      label)))

(defun eprof--format-bytes (bytes)
  "Return BYTES as text."
  (cl-loop for (unit . name) in '((1e9 . "GB") (1e6 . "MB") (1e3 . "kB"))
           when (>= bytes unit)
           return (format "%.1f %s" (/ bytes unit) name)
           finally return (format "%d B" bytes)))

(defun eprof--marker-details (marker)
  "Return what is known of MARKER besides its name and time, as text."
  (cl-destructuring-bind (kind _thread _name _start end data) marker
    (mapconcat
     #'identity
     (delq nil
           (append
            (pcase kind
              (:gc
               (let ((before (plist-get data :usage-before))
                     (after (plist-get data :usage-after))
                     (generation (plist-get data :generation)))
                 (list (and before after
                            (format "freed %s (%s → %s)"
                                    (eprof--format-bytes
                                     (max 0 (- before after)))
                                    (eprof--format-bytes before)
                                    (eprof--format-bytes after)))
                       (and generation (format "generation %d" generation))
                       (and (plist-get data :thread)
                            (format "ran in %s" (plist-get data :thread))))))
              (:trace
               (list "traced call"
                     (and (plist-get data :non-local-exit) "non-local exit")))
              (_ (list (or (plist-get data :details) "marker"))))
            (list (and (null end) "still going when profiling stopped"))))
     ", ")))

(defun eprof--marker-text (profile marker)
  "Return a description of MARKER of PROFILE, for the echo area."
  (let ((start (eprof-marker-start marker))
        (end (eprof--marker-end-time profile marker)))
    (format "%s: %s, %s, %s"
            (eprof--marker-label profile marker)
            (eprof--format-time (- end start))
            (eprof--range-label profile (cons start (max end (1+ start))))
            (eprof--marker-details marker))))

(defun eprof--markers (state &optional thread)
  "Return the markers that STATE's views show, in order.
They are those in its time range and thread, or THREAD if given, that
match the search, if any.  GCs are in every thread, as they stop them all."
  (let* ((profile (eprof-state-profile state))
         (range (eprof--range state))
         (thread (or thread (eprof-state-thread state)))
         (search (eprof-state-search state))
         (matcher (and search (eprof--marker-matcher search))))
    (cl-loop for marker across (eprof-profile-markers profile)
             for start = (eprof-marker-start marker)
             when (and (or (null thread)
                           (eprof--marker-in-thread-p marker thread))
                       (or (null range)
                           (and (< start (cdr range))
                                (>= (eprof--marker-end-time profile marker)
                                    (car range))))
                       (or (null matcher) (funcall matcher marker)))
             collect marker)))

(defun eprof--no-markers-text (state)
  "Say why STATE's marker views are empty."
  (let ((profile (eprof-state-profile state)))
    (cond ((not (eprof-profile-records-markers profile))
           (or (eprof-backend-help (eprof--backend state) 'no-markers)
               "This profiler does not record markers \
(GCs, traced calls and such)."))
          ((> (length (eprof-profile-markers profile)) 0)
           "No markers here: see the thread, time range and search above.")
          ((not (eprof--times-known-p profile))
           "No markers: they need to know when samples were taken.")
          (t
           (or (eprof-backend-help (eprof--backend state) 'markers)
               "No markers were recorded.")))))

;;; Drawing intervals

(defun eprof--marker-rows (profile markers)
  "Arrange MARKERS of PROFILE in rows where they do not overlap.
Those inside others go below them.  Return a list of lists of markers."
  (let ((rows '()))                     ; (END . MARKERS), in order
    (dolist (marker (sort (copy-sequence markers)
                          (lambda (a b)
                            (or (< (eprof-marker-start a)
                                   (eprof-marker-start b))
                                (and (= (eprof-marker-start a)
                                        (eprof-marker-start b))
                                     (> (eprof--marker-end-time profile a)
                                        (eprof--marker-end-time profile b)))))))
      (let* ((depth (or (cl-position-if (lambda (row)
                                          (<= (car row)
                                              (eprof-marker-start marker)))
                                        rows)
                        (length rows)))
             (row (nth depth rows)))
        (unless row
          (setq row (list 0)
                rows (append rows (list row))))
        (setcar row (eprof--marker-end-time profile marker))
        (push marker (cdr row))))
    (mapcar (lambda (row) (reverse (cdr row))) rows)))

(defun eprof--marker-face (marker alternate)
  "Return the face of the box of MARKER.
If ALTERNATE, it is a little darker, to tell it from the last one."
  (if (eprof--marker-gc-p marker)
      'eprof-gc-face
    (let ((name (eprof-marker-name marker)))
      (list :background (if alternate
                            (eprof--hash-color name '(120 180 140)
                                                     '(160 205 180))
                          (eprof--hash-color name '(145 205 165)
                                                   '(185 230 205)))
            :foreground "black"))))

(defun eprof--marker-line (profile markers range columns)
  "Draw MARKERS of PROFILE, which do not overlap, as a line of text.
The line is RANGE, split in COLUMNS slices of time.  Every marker takes up
at least one, so short ones may hide others."
  (let ((line (propertize (make-string columns ?\s) 'face 'default))
        (slice (/ (- (cdr range) (car range)) (float columns)))
        (alternate nil))
    (dolist (marker markers)
      (let* ((start (- (max (eprof-marker-start marker) (car range))
                       (car range)))
             (end (- (min (eprof--marker-end-time profile marker) (cdr range))
                     (car range)))
             ;; Round both, so that one that starts as another ends does
             ;; not cover its end.
             (from (min (1- columns) (max 0 (round start slice))))
             (to (min columns (max (1+ from) (round end slice))))
             (label (if (>= (- to from) 3)
                        (truncate-string-to-width
                         (eprof--marker-short-label profile marker (- to from))
                         (- to from) nil ?\s "…")
                      (make-string (- to from) ?\s))))
        ;; Wide characters could make it longer.
        (when (= (length label) (- to from))
          (setq line (concat (substring line 0 from)
                             (propertize
                              label
                              'face (eprof--marker-face marker alternate)
                              'eprof-marker marker
                              'mouse-face 'highlight
                              'help-echo (eprof--marker-text profile
                                                                   marker))
                             (substring line to))))
        (setq alternate (not alternate))))
    line))

;;; Above the stack chart

(defcustom eprof-chart-markers t
  "Whether the stack chart shows markers above its stacks.
These are the calls to traced functions, and the intervals that the
program marked, such as with SBCL's WITH-MARKER: all but GCs."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defconst eprof--chart-marker-rows 6
  "The most rows of markers above the stack chart.")

(defvar-local eprof--chart-marker-overlay nil
  "The overlay that holds the markers above the stack chart.")

(put 'eprof--chart-marker-overlay 'permanent-local t)

(defvar eprof-flamegraph-width)

(defun eprof--chart-delete-markers ()
  "Remove the markers above the stack chart, if it has any."
  (when eprof--chart-marker-overlay
    (delete-overlay eprof--chart-marker-overlay)
    (setq eprof--chart-marker-overlay nil)))

(defun eprof--chart-draw-markers ()
  "Show markers above the stack chart in the current buffer.
This is for `eprof-flamegraph-draw-hook'."
  (eprof--chart-delete-markers)
  (when (and eprof-chart-markers (eq eprof--view 'stack-chart))
    (let* ((state (eprof--state))
           (profile (eprof-state-profile state))
           (range (eprof--chart-range state))
           (window (get-buffer-window nil t))
           (columns (max 10 (or eprof-flamegraph-width
                                (and window
                                     (1- (eprof--window-columns window)))
                                80)))
           (markers (cl-remove-if
                     (lambda (marker)
                       (or (eprof--marker-gc-p marker)
                           (>= (eprof-marker-start marker) (cdr range))
                           (< (eprof--marker-end-time profile marker)
                              (car range))))
                     (eprof--markers
                      state (eprof--timeline-thread state))))
           (rows (eprof--marker-rows profile markers))
           (more (- (length rows) eprof--chart-marker-rows)))
      (when rows
        (setq eprof--chart-marker-overlay
              (make-overlay (point-min) (point-min)))
        (overlay-put
         eprof--chart-marker-overlay 'before-string
         (concat
          (cl-loop for row in rows
                   repeat eprof--chart-marker-rows
                   concat (eprof--marker-line profile row range columns)
                   ;; Otherwise, it has the face of the box below.  In
                   ;; Emacs 27, so does the rest of the line, unless the
                   ;; background is given here, not inherited.
                   concat (propertize
                           "\n" 'face `(:background
                                        ,(face-background 'default nil t)
                                        :extend t :inherit default)))
          (if (> more 0)
              (propertize (format "… %d more rows of markers\n" more)
                          'face 'shadow)
            "")))))))

(defun eprof-toggle-chart-markers ()
  "Toggle `eprof-chart-markers'."
  (interactive)
  (eprof--toggle-option 'eprof-chart-markers))

;;; Marker chart and table

(defvar eprof-marker-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'eprof-marker-zoom)
    (define-key map [double-mouse-1] 'eprof-marker-mouse-zoom)
    (define-key map [mouse-2] 'eprof-marker-mouse-zoom)
    (define-key map "^" 'eprof-timeline-zoom-out)
    (define-key map "u" 'eprof-timeline-zoom-out)
    (define-key map "g" 'eprof-marker-redisplay)
    (define-key map (kbd "SPC") 'eprof-marker-select)
    (define-key map "[" 'eprof-marker-select-from-start)
    (define-key map "]" 'eprof-marker-select-to-end)
    (define-key map "{" 'eprof-marker-select-to-start)
    (define-key map "}" 'eprof-marker-select-from-end)
    (define-key map "k" 'eprof-marker-keep-samples)
    (define-key map "w" 'eprof-marker-copy-description)
    (define-key map [mouse-3] 'eprof-marker-context-menu)
    ;; There are only markers here, not functions.
    (dolist (key '("f" "F" "m" "M" "d" "c" "r" "R" "C" "=" "S" "v" "D"))
      (define-key map key 'undefined))
    (define-key map (kbd "M-.") 'undefined)
    map)
  "Keys shared by the marker chart and the marker table.")

(define-derived-mode eprof-marker-mode eprof-view-mode
  "eprof-markers"
  "Parent mode of the marker chart and the marker table."
  (add-hook 'post-command-hook #'eprof--marker-echo nil t))

(defvar eprof-marker-chart-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") 'eprof-next-marker)
    (define-key map [backtab] 'eprof-previous-marker)
    map))

(define-derived-mode eprof-marker-chart-mode eprof-marker-mode
  "eprof-marker-chart"
  "Mode for the marker chart: what happened when, by name.

Each line is a name, and each box a garbage collection, a call to a
traced function, or an interval that the program marked.  Boxes of
the same name that overlap, as when a traced function calls itself, take
up several lines.  Unlike samples, these times are exact.

\\`RET' on a box shows only the time that it took, in every view, and \\`l'
undoes that.  \\`SPC' selects that time instead, as in the
timeline, and \\`[' and \\`]' just where the selection starts and ends.
\\`k' shows only the samples taken inside the boxes that match the
search, or have the same name.  \\`TAB' moves to the next box.

\\{eprof-marker-chart-mode-map}"
  (setq-local hl-line-range-function #'eprof--marker-highlight-range)
  (add-hook 'window-size-change-functions #'eprof--marker-resized nil t))

(defvar-local eprof--marker-label-width nil
  "The width of the names on the left of the marker chart, if it has any.")

(defun eprof--marker-highlight-range ()
  "Return the part of the marker chart's current line to highlight.
That is the name on the left.  The boxes are just backgrounds, which the
highlight would hide, or be hard to tell from."
  (cons (line-beginning-position)
        (if eprof--marker-label-width
            (min (line-end-position)
                 (+ (line-beginning-position) eprof--marker-label-width))
          (line-beginning-position 2))))

(defvar eprof-marker-table-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "O" 'eprof-marker-cycle-sort)
    (define-key map (kbd "TAB") 'next-line)
    (define-key map [backtab] 'previous-line)
    map))

(define-derived-mode eprof-marker-table-mode eprof-marker-mode
  "eprof-marker-table"
  "Mode for the marker table: a line for each marker.

These are garbage collections, calls to traced functions, and intervals
that the program marked.  \\`RET' shows only the time that the
one at point took, in every view, and \\`l' undoes that.
\\`SPC' selects that time instead, as in the timeline, and \\`[' and \\`]'
just where the selection starts and ends.  \\`k' shows only the samples
taken inside the markers that match the search, or have the same name.
\\`O', or clicking a column's title, sorts them.

\\{eprof-marker-table-mode-map}")

(defvar-local eprof--marker-sort 'start
  "Column the marker table is sorted by: `start', `duration' or `name'.")

(defvar-local eprof--marker-echoed nil
  "The text that `eprof--marker-echo' last showed.")

(defconst eprof--marker-table-limit 2000
  "The most lines of the marker table, as drawing many is slow.")

(defun eprof--marker-at-point ()
  (or (get-text-property (point) 'eprof-marker)
      (user-error "No marker at point")))

(defun eprof--marker-echo ()
  "Describe the box at point in the echo area.
Do nothing when the echo area shows another message, as each command
clears the echo area."
  (when (eq eprof--view 'marker-chart)
    (let ((marker (get-text-property (point) 'eprof-marker))
          (current (current-message)))
      (when (and marker
                 (or (null current) (equal current eprof--marker-echoed)))
        (let ((text (eprof--marker-text (eprof--profile) marker))
              (message-log-max nil))
          (setq eprof--marker-echoed text)
          (message "%s" text))))))

(defun eprof-marker-zoom ()
  "Show only the time that the marker at point took, in every view."
  (interactive)
  (let* ((marker (eprof--marker-at-point))
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (start (eprof-marker-start marker))
         (range (cons start (max (1+ start)
                                 (eprof--marker-end-time profile marker)))))
    (unless (equal range (car (eprof-state-ranges state)))
      (eprof--set-ranges (cons range (eprof-state-ranges state))))
    (message "Showing only %s; %s goes back"
             (eprof--marker-text profile marker)
             (substitute-command-keys
              "\\<eprof-view-common-map>\\[eprof-timeline-zoom-out]"))))

(defun eprof-marker-mouse-zoom (event)
  "Show only the time that the marker clicked on took."
  (interactive "e")
  (mouse-set-point event)
  (eprof-marker-zoom))

(defalias 'eprof-marker-zoom-out #'eprof-timeline-zoom-out)

;; As in the Firefox Profiler's menu of markers.

(defun eprof--marker-select (start end)
  "Select the time from START to END, as dragging in the timeline does.
If either is nil, it stays where it is.  What the views were zoomed into
is the most that can be selected."
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (zoomed (or (car (eprof-state-ranges state))
                     (eprof--full-range profile)))
         (selected (or (eprof-state-preview state) zoomed))
         (from (max (car zoomed) (or start (car selected))))
         (to (min (cdr zoomed) (or end (cdr selected)))))
    ;; An instant takes no time, but something must be selected.
    (when (and start end (= start end))
      (setq to (1+ from)))
    (unless (< from to)
      (user-error (if start "That is after the end of the selection"
                    "That is before the start of the selection")))
    (eprof--strip-cancel-update)
    (setf (eprof-state-preview state) (cons from to))
    (eprof--invalidate)
    (message "Selected %s, %s; %s undoes it"
             (eprof--format-time (- to from))
             (eprof--range-label profile (cons from to))
             (substitute-command-keys
              "\\<eprof-view-common-map>\\[eprof-timeline-zoom-out]"))))

(defun eprof-marker-select ()
  "Select the time that the marker at point took, as in the timeline."
  (interactive)
  (let ((marker (eprof--marker-at-point)))
    (eprof--marker-select (eprof-marker-start marker)
                          (eprof--marker-end-time (eprof--profile) marker))))

(defun eprof-marker-select-from-start ()
  "Start the selection of time where the marker at point starts."
  (interactive)
  (eprof--marker-select (eprof-marker-start (eprof--marker-at-point)) nil))

(defun eprof-marker-select-from-end ()
  "Start the selection of time where the marker at point ends."
  (interactive)
  (eprof--marker-select (eprof--marker-end-time (eprof--profile)
                                                (eprof--marker-at-point))
                        nil))

(defun eprof-marker-select-to-start ()
  "End the selection of time where the marker at point starts."
  (interactive)
  (eprof--marker-select nil (eprof-marker-start (eprof--marker-at-point))))

(defun eprof-marker-select-to-end ()
  "End the selection of time where the marker at point ends."
  (interactive)
  (eprof--marker-select nil (eprof--marker-end-time (eprof--profile)
                                                    (eprof--marker-at-point))))

(defun eprof-marker-keep-samples ()
  "Show only the samples taken inside some markers, in every view.
They are the markers that match the search, or without one, those with
the same name as the marker at point.  Each thread keeps the samples
inside its own markers.  This is a transform, and is undone like them."
  (interactive)
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (search (eprof-state-search state))
         (text (or search (eprof-marker-name (eprof--marker-at-point))))
         (transform (list 'inside-markers text (not search))))
    (unless (eprof--times-known-p profile)
      (user-error "%s" (eprof--no-times-text state "This")))
    (let ((times (eprof--marker-times profile text (not search)))
          (thread (eprof-state-thread state)))
      (when (cl-every (lambda (ranges) (= (length ranges) 0)) times)
        (user-error "No time was spent inside markers matching %s" text))
      (when (and thread (= (length (aref times thread)) 0))
        (user-error "Thread %s has no markers matching %s; %s shows others"
                    (aref (eprof-profile-threads profile) thread) text
                    (substitute-command-keys "\\[eprof-select-thread]"))))
    (when (member transform (eprof-state-transforms state))
      (user-error "Already showing only samples inside %s" text))
    (eprof--push-transform transform)))

(defun eprof-marker-copy-description ()
  "Copy the description of the marker at point to the kill ring."
  (interactive)
  (let ((text (substring-no-properties
               (eprof--marker-text (eprof--profile)
                                   (eprof--marker-at-point)))))
    (kill-new text)
    (message "Copied %s" text)))

(defun eprof--marker-keep-text ()
  "Say what `eprof-marker-keep-samples' would do, for menus."
  (with-current-buffer (eprof--menu-buffer)
    (let ((text (or (and eprof--state (eprof-state-search eprof--state))
                    (eprof-marker-name
                     (get-text-property (point) 'eprof-marker)))))
      (if text
          (format "keep samples inside \"%s\"" (eprof--abbreviate text 16))
        "keep samples inside markers"))))

(defconst eprof--marker-menu
  '("Marker"
    ["Zoom into its time" eprof-marker-zoom]
    ["Select its time" eprof-marker-select]
    "--"
    ["Select from its start" eprof-marker-select-from-start]
    ["Select from its end" eprof-marker-select-from-end]
    ["Select up to its start" eprof-marker-select-to-start]
    ["Select up to its end" eprof-marker-select-to-end]
    "--"
    ["Keep samples inside markers" eprof-marker-keep-samples
     :label (concat "K" (substring (eprof--marker-keep-text) 1))
     :active (and eprof--state
                  (eprof--times-known-p (eprof--profile)))]
    "--"
    ["Undo selection or zoom" eprof-timeline-zoom-out
     :active (and eprof--state (eprof--range eprof--state))]
    ["Copy description" eprof-marker-copy-description])
  "Menu of what to do with the marker at point.")

(defun eprof-marker-context-menu (event)
  "Show a menu of what to do with the marker clicked on."
  (interactive "e")
  (mouse-set-point event)
  (eprof--marker-at-point)
  (popup-menu eprof--marker-menu event))

(defun eprof-marker-redisplay ()
  "Redisplay the marker chart or table."
  (interactive)
  (eprof--refresh))

(defun eprof-next-marker (&optional backward)
  "Move to the next box of the marker chart.
If BACKWARD, move to the previous one."
  (interactive)
  (let ((pos (point)) (found nil)
        (here (get-text-property (point) 'eprof-marker)))
    (while (and pos (not found))
      (setq pos (if backward
                    (and (> pos (point-min))
                         (previous-single-property-change
                          pos 'eprof-marker nil (point-min)))
                  (next-single-property-change pos 'eprof-marker)))
      (let ((marker (and pos (get-text-property pos 'eprof-marker))))
        (if (and marker (not (eq marker here)))
            (setq found pos)
          (when (and backward (eql pos (point-min)))
            (setq pos nil)))))
    (if found
        (goto-char found)
      (user-error "No more markers"))))

(defun eprof-previous-marker ()
  "Move to the previous box of the marker chart."
  (interactive)
  (eprof-next-marker t))

(defun eprof--insert-no-markers (state)
  (insert (replace-regexp-in-string
           "^" "  " (eprof--no-markers-text state))
          "\n"))

(defun eprof--marker-goto (marker line column)
  "Go to MARKER, if it is drawn, or else to LINE and COLUMN."
  (let ((pos (and marker (text-property-any (point-min) (point-max)
                                            'eprof-marker marker))))
    (if pos
        (goto-char pos)
      (goto-char (point-min))
      (forward-line (1- line))
      (move-to-column column))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point)))))

(defvar-local eprof--marker-layout nil
  "The `eprof--marker-chart-layout' of the marker chart drawn.")

(defun eprof--marker-chart-layout (state)
  "Return (LABEL-WIDTH COLUMNS) for the marker chart of STATE.
They are those of the timeline, if it is above.  Otherwise, LABEL-WIDTH is
nil, and COLUMNS is the width of the window."
  (let ((window (eprof--part-window state nil t))
        (aligned (eprof--strip-layout state)))
    (if aligned
        (list (car aligned) (cdr aligned))
      (list nil (if window (eprof--window-columns window) 80)))))

(defun eprof--marker-chart-refresh ()
  "Redraw the marker chart.
Line it up with the timeline, if that is above."
  (let* ((inhibit-read-only t)
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (markers (eprof--markers state))
         (old (get-text-property (point) 'eprof-marker))
         (line (line-number-at-pos))
         (column (current-column))
         (names '())
         (groups (make-hash-table :test 'equal)))
    (dolist (marker markers)
      (let ((key (list (eprof--marker-gc-p marker)
                       (eprof--marker-label profile marker))))
        (unless (gethash key groups) (push key names))
        (push marker (gethash key groups))))
    ;; GCs first.
    (setq names (cl-stable-sort (nreverse names)
                                (lambda (a b) (and (car a) (not (car b))))))
    (erase-buffer)
    (eprof--setup-lines)
    (setq eprof--marker-label-width nil)
    (if (null markers)
        (eprof--insert-no-markers state)
      (let* ((layout (eprof--marker-chart-layout state))
             (aligned (nth 0 layout))
             (window (get-buffer-window nil t))
             (width (or aligned
                        (min 30 (1+ (cl-loop for (_ name) in names
                                             maximize (string-width name))))))
             (columns (if aligned (nth 1 layout)
                        (max 10 (- (nth 1 layout) width 1))))
             (range (eprof--chart-range state)))
        ;; The graphs and the timeline have no left fringe.
        (when aligned (set-window-fringes window 0 nil))
        (setq eprof--marker-layout layout
              eprof--marker-label-width width)
        (insert (propertize (concat (make-string width ?\s)
                                    (eprof--strip-ruler profile range
                                                              columns))
                            'face 'shadow)
                "\n")
        (dolist (key names)
          (let* ((name (nth 1 key))
                 (group (nreverse (gethash key groups)))
                 (total (cl-loop for marker in group
                                 sum (- (eprof--marker-end-time profile marker)
                                        (eprof-marker-start marker)))))
            (cl-loop
             for row in (eprof--marker-rows profile group)
             for first = t then nil
             do (insert (propertize
                         (truncate-string-to-width
                          (if first
                              (concat (truncate-string-to-width
                                       name (1- width) nil nil "…")
                                      " ")
                            "")
                          width nil ?\s)
                         'help-echo (format "%s: %d, %s in all" name
                                            (length group)
                                            (eprof--format-time total)))
                        (eprof--marker-line profile row range columns)
                        "\n"))))))
    (eprof--marker-goto old line column)))

(defconst eprof--marker-table-columns "%10s %10s  "
  "The format of the marker table's columns: start and duration.")

(defun eprof--marker-table-refresh ()
  "Redisplay the marker table, keeping point on the same marker."
  (let* ((inhibit-read-only t)
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (markers (eprof--markers state))
         (old (get-text-property (point) 'eprof-marker))
         (line (line-number-at-pos))
         (column (current-column))
         (stripe (eprof--stripe-face))
         (threads (eprof-profile-threads profile))
         (left-out (- (length markers) eprof--marker-table-limit))
         (origin (and markers (car (eprof--full-range profile)))))
    (cl-flet ((duration (marker)
                (- (eprof--marker-end-time profile marker)
                   (eprof-marker-start marker))))
      (pcase eprof--marker-sort
        (`duration (setq markers (cl-stable-sort markers #'> :key #'duration)))
        (`name (setq markers (cl-stable-sort
                              markers #'string<
                              :key (lambda (marker)
                                     (eprof--marker-label profile marker))))))
      (erase-buffer)
      (eprof--setup-lines)
      (when (null markers)
        (eprof--insert-no-markers state))
      (let ((width (cl-loop with width = 0
                            for marker in markers
                            repeat eprof--marker-table-limit
                            do (setq width (max width
                                                (string-width
                                                 (eprof--marker-label
                                                  profile marker))))
                            finally return (min 50 width))))
        (cl-loop
         for marker in markers
         for n from 1 to eprof--marker-table-limit
         do (let ((start (point))
                  (label (eprof--marker-label profile marker))
                  (thread (and (not (eprof--marker-gc-p marker))
                               (null (eprof-state-thread state))
                               (eprof-marker-thread marker))))
              (insert (propertize
                       (format eprof--marker-table-columns
                               ;; It may begin before profiling did.
                               (let ((time (- (eprof-marker-start marker)
                                              origin)))
                                 (concat (if (< time 0) "-" "")
                                         (eprof--format-time (abs time))))
                               (eprof--format-time (duration marker)))
                       'face 'eprof-number-face)
                      (propertize
                       (truncate-string-to-width label width nil ?\s "…")
                       'face (and (eprof--marker-gc-p marker)
                                  'eprof-foreign-face)
                       'mouse-face 'highlight
                       'help-echo (concat (eprof--marker-text profile
                                                                    marker)
                                          "\nmouse-2: show only this time"))
                      "  "
                      (propertize
                       (concat (eprof--marker-details marker)
                               (and thread
                                    (format ", in %s" (aref threads thread))))
                       'face 'shadow)
                      "\n")
              (put-text-property start (point) 'eprof-marker marker)
              (when (and stripe (cl-evenp n))
                (add-face-text-property start (point) stripe t)))))
      (when (> left-out 0)
        (insert (propertize (format "  … %d more: choose a time range, a \
thread or a search\n" left-out)
                            'face 'shadow))))
    (eprof--marker-goto old line column)))

(defun eprof-marker-cycle-sort ()
  "Sort the marker table by the next column."
  (interactive)
  (setq eprof--marker-sort
        (pcase eprof--marker-sort
          (`start 'duration) (`duration 'name) (_ 'start)))
  (message "Sorted by %s" eprof--marker-sort)
  (eprof--marker-table-refresh))

(defun eprof--marker-resized (window)
  "Redraw the marker chart in WINDOW if the window's width changed."
  (when (windowp window)
    (with-current-buffer (window-buffer window)
      (when (eq eprof--view 'marker-chart)
        (eprof--marker-chart-align (eprof--state))))))

(defun eprof--marker-chart-align (state)
  "Redraw STATE's marker chart, if it is shown and its layout changed."
  (let ((buffer (eprof--part-buffer state)))
    (when (and buffer
               (eq (buffer-local-value 'eprof--view buffer) 'marker-chart)
               (get-buffer-window buffer t))
      (with-current-buffer buffer
        (unless (equal eprof--marker-layout
                       (eprof--marker-chart-layout state))
          (eprof--marker-chart-refresh))))))

(defun eprof-marker-chart (&optional reload)
  "Show the marker chart of the last profile, as in the Firefox Profiler.
It is a timeline of garbage collections, of calls to traced functions,
and of the intervals that the program marked, for profilers that record
them, such as SBCL's sb-sprof.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'marker-chart state))))

(defun eprof-marker-table (&optional reload)
  "Show the markers of the last profile in a table.
See `eprof-marker-chart' for what they are.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'marker-table state))))

;;;;; Menu bar

(defun eprof--toggle-option (symbol)
  "Toggle the boolean option SYMBOL, redisplaying the profile views."
  (eprof--set-and-refresh symbol (not (symbol-value symbol)))
  (message "%s %s" symbol (if (symbol-value symbol) "on" "off")))

(defun eprof-toggle-downcase-names ()
  "Toggle `eprof-downcase-names'."
  (interactive)
  (eprof--toggle-option 'eprof-downcase-names))

(defun eprof-toggle-highlight-line ()
  "Toggle `eprof-highlight-line'."
  (interactive)
  (eprof--toggle-option 'eprof-highlight-line))

(defun eprof-toggle-stripes ()
  "Toggle `eprof-stripes'."
  (interactive)
  (eprof--toggle-option 'eprof-stripes))

(defun eprof--menu-transforms-p ()
  (and eprof--state (eprof-state-transforms eprof--state) t))

(defconst eprof--menu-views
  '(["Call tree" eprof-call-tree]
    ["Flame graph" eprof-flame-graph]
    ["Function list" eprof-function-list]
    ["Stack chart" eprof-stack-chart]
    ["Marker chart" eprof-marker-chart]
    ["Marker table" eprof-marker-table])
  "The views, in the Profile menu.")

(defconst eprof--menu-full-frame
  ["Full frame" eprof-toggle-full-frame
   :style toggle
   :selected (and eprof--state
                  (eprof--full-frame-p eprof--state))]
  "The full frame option, in the Profile menu.")

(defconst eprof--menu-display
  '("Display"
    ["Flame graph bottom-up" eprof-flame-graph-toggle-orientation
     :style toggle
     :selected (eq eprof-flame-graph-orientation 'bottom-up)]
    ["Callers and callees as flame graphs" eprof-toggle-callers-callees-graphs
     :style toggle
     :selected (eprof--side-graphs-p)]
    ["Markers above the stack chart" eprof-toggle-chart-markers
     :style toggle :selected eprof-chart-markers]
    ["Lower-case names" eprof-toggle-downcase-names
     :style toggle :selected eprof-downcase-names]
    ["Highlight line" eprof-toggle-highlight-line
     :style toggle :selected eprof-highlight-line]
    ["Stripes" eprof-toggle-stripes
     :style toggle :selected eprof-stripes]
    "--"
    ["Customize..." eprof-customize])
  "The Display submenu of the Profile menu.")

(defconst eprof--menu-hide-frames
  ["Hide frames" eprof-toggle-hidden-frames
   :label (format "Hide %s frames"
                  (or (and eprof--state
                           (eprof--hideable-label
                            (eprof--profile)))
                      "profiler"))
   :style toggle
   :active (and eprof--state
                (eprof--hideable-label (eprof--profile)))
   :selected (and eprof--state
                  (eprof-state-hide eprof--state))]
  "The option to hide frames, in the Profile menu.")

(defconst eprof--menu-profile
  '(["Fetch again" eprof-reload]
    ["Load..." eprof-find-file]
    ("Export"
     ["To a file..." eprof-export]
     ["Open in Firefox Profiler" eprof-firefox-profiler]
     ["Open in speedscope" eprof-speedscope]))
  "The commands about the whole profile, in the Profile menu.")

(easy-menu-define eprof-view-menu
  (list eprof-view-mode-map eprof-graph-mode-map)
  "Menu of the profile views."
  `("Profile"
    ,@eprof--menu-views
    ["Timeline" eprof-timeline
     :style toggle
     :selected eprof-show-timeline
     :active (and eprof--state
                  (eprof--times-known-p (eprof--profile)))]
    ["Go to timeline" eprof-other-view
     :active (and eprof--state
                  (eprof--times-known-p (eprof--profile)))]
    ,eprof--menu-full-frame
    "--"
    ("Transform"
     ["Focus on function" eprof-focus-function
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Focus on call node" eprof-focus-subtree
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Merge function" eprof-merge-function
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Merge call node" eprof-merge-call-node
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Drop samples with function" eprof-drop-function
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Collapse function's subtree" eprof-collapse-function-subtree
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Collapse recursion" eprof-collapse-recursion
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Collapse direct recursion" eprof-collapse-direct-recursion
      :active (not (derived-mode-p 'eprof-marker-mode))]
     ["Collapse group" eprof-collapse-group
      :active (not (derived-mode-p 'eprof-marker-mode))]
     "--"
     ["Keep samples inside markers" eprof-marker-keep-samples
      :active (derived-mode-p 'eprof-marker-mode)])
    ["Undo last transform" eprof-pop-transform
     :active (eprof--menu-transforms-p)]
    ["Undo time range" eprof-timeline-zoom-out
     :active (and eprof--state (eprof--range eprof--state))]
    ["Go back to a step..." eprof-pop-to-transform
     :active (eprof--menu-transforms-p)]
    "--"
    ["Filter stacks..." eprof-filter]
    ["Search..." eprof-search]
    ["Thread..." eprof-select-thread]
    ,eprof--menu-hide-frames
    "--"
    ["Describe function" eprof-describe-function
     :active (not (derived-mode-p 'eprof-marker-mode))]
    ["Callers and callees" eprof-callers-and-callees
     :active (not (derived-mode-p 'eprof-marker-mode))]
    ["Source" eprof-view-source
     :active (not (derived-mode-p 'eprof-marker-mode))]
    ["Disassemble" eprof-disassemble
     :active (not (derived-mode-p 'eprof-marker-mode))]
    ["Copy name" eprof-copy-function-name
     :active (not (derived-mode-p 'eprof-marker-mode))]
    "--"
    ("Call tree"
     :visible (derived-mode-p 'eprof-tree-mode)
     ["Expand or collapse" eprof-tree-toggle]
     ["Expand all below" eprof-tree-expand-all]
     ["Collapse, hot paths, expand all" eprof-tree-cycle-global]
     ["Go to caller" eprof-tree-parent]
     ["Inverted" eprof-tree-toggle-inverted
      :style toggle
      :active (eq eprof--view 'tree)
      :selected (and eprof--state
                     (eprof-state-inverted eprof--state))]
     ["Next match" eprof-next-match]
     ["Previous match" eprof-previous-match])
    ("Function list"
     :visible (derived-mode-p 'eprof-table-mode)
     ["Callers and callees" eprof-table-select]
     ["Sort by next column" eprof-table-cycle-sort])
    ("Flame graph"
     :visible (and (bound-and-true-p eprof-graph-mode)
                   (memq eprof--view '(callers callees)))
     ["Zoom into frame" eprof-flamegraph-zoom]
     ["Zoom out" eprof-flamegraph-zoom-out]
     ["Reset zoom" eprof-flamegraph-zoom-reset]
     ["Back" eprof-flamegraph-back]
     ["Forward" eprof-flamegraph-forward])
    (,(car eprof--marker-menu)
     :visible (derived-mode-p 'eprof-marker-mode)
     ,@(cdr eprof--marker-menu)
     "--"
     ["Sort table by next column" eprof-marker-cycle-sort
      :active (eq eprof--view 'marker-table)])
    ,eprof--menu-display
    "--"
    ,@eprof--menu-profile
    ["All commands..." eprof-menu]
    "--"
    ["Quit" eprof-quit]))

(defun eprof--menu-in-view (item)
  "Return the menu ITEM, a submenu or a list of items, made to run its
commands in the view under the timeline.
Show the key of a command if the timeline passes it on to the view: the
menu cannot find it, as the key runs `eprof-timeline-run-in-view'."
  (cond ((vectorp item)
         (let ((command (aref item 1)))
           (if (not (and command (symbolp command)))
               item
             (let ((key (where-is-internal command eprof-view-mode-map t)))
               (vconcat
                (list (aref item 0)
                      `(eprof--strip-call-in-view ',command))
                (and key
                     (eq (lookup-key eprof-timeline-mode-map key)
                         'eprof-timeline-run-in-view)
                     (list :keys (key-description key)))
                (substring item 2))))))
        ((consp item) (mapcar #'eprof--menu-in-view item))
        (t item)))

(easy-menu-define eprof--timeline-menu-bar eprof-timeline-mode-map
  "Menu of the timeline."
  `("Profile"
    ,@(eprof--menu-in-view eprof--menu-views)
    ["Hide timeline" eprof-timeline]
    ["Go to view" eprof-other-view]
    ,(eprof--menu-in-view eprof--menu-full-frame)
    "--"
    ["Start selecting" eprof-timeline-mark]
    ["Zoom into selection" eprof-timeline-zoom]
    ["Undo selection or zoom" eprof-timeline-zoom-out]
    ["Undo last transform" eprof-pop-transform
     :active (eprof--menu-transforms-p)]
    ["Clear mark or selection" eprof-timeline-cancel]
    "--"
    ["Only this thread, or all" eprof-timeline-select-thread]
    ["Thread..." eprof-select-thread]
    ["Filter stacks..." eprof-filter]
    ["Search..." eprof-search]
    ,eprof--menu-hide-frames
    "--"
    ,(eprof--menu-in-view eprof--menu-display)
    "--"
    ,@(eprof--menu-in-view eprof--menu-profile)
    ["All commands..." eprof-timeline-menu]
    "--"
    ,(eprof--menu-in-view ["Quit" eprof-quit])))

;;;;; Export and import

(defun eprof--report (state &optional limit min-percent)
  "Return a human readable report of what STATE's views show.
It lists the LIMIT functions with the most self samples, and the call
tree's nodes with at least MIN-PERCENT of the samples."
  (let* ((limit (or limit 30))
         (min-percent (or min-percent 1.0))
         (profile (eprof-state-profile state))
         (samples (eprof--samples state))
         (grand-total (eprof--samples-total samples))
         (nfunctions (length (eprof-profile-functions profile)))
         (table (eprof--function-table samples nfunctions))
         (self (car table))
         (total (cdr table))
         (ids (sort (cl-loop for f below nfunctions
                             when (> (aref total f) 0) collect f)
                    (lambda (a b) (> (aref self a) (aref self b))))))
    (with-temp-buffer
      (insert (format "Mode: %s, %s, %s shown\n"
                      (upcase
                       (substring (symbol-name (or (eprof-profile-mode
                                                   profile)
                                                  :cpu))
                                 1))
                      (if (eprof-profile-interval profile)
                          (format "sampling every %s s"
                                  (eprof-profile-interval profile))
                        "interval unknown")
                      (eprof--count-text profile grand-total))
              (format "Shown: %s\n\n" (substring-no-properties
                                       (eprof--breadcrumbs state))))
      (insert "Functions with the most self samples:\n\n"
              (format "%9s %6s %9s %6s  %s\n"
                      "Self" "%" "Total" "%" "Function"))
      (cl-loop for f in ids
               repeat limit
               do (insert (format "%9s %5.1f%% %9s %5.1f%%  %s\n"
                                  (eprof--format-count profile (aref self f))
                                  (eprof--percent (aref self f)
                                                        grand-total)
                                  (eprof--format-count profile (aref total f))
                                  (eprof--percent (aref total f)
                                                        grand-total)
                                  (eprof--function-name profile f))))
      (insert (format "\nCall tree, down to nodes with %s%% of the samples:\n\n"
                      min-percent)
              (format "%9s %6s %9s  %s\n" "Total" "%" "Self" "Function"))
      (let ((todo (mapcar (lambda (child) (cons child 0))
                          (eprof-node-children
                           (eprof--build-tree samples))))
            (limit (* grand-total (/ min-percent 100.0))))
        (while todo
          (let* ((item (pop todo)) (node (car item)) (depth (cdr item)))
            (when (>= (eprof-node-total node) limit)
              (insert (format "%9s %5.1f%% %9s  %s%s\n"
                              (eprof--format-count profile
                                                   (eprof-node-total node))
                              (eprof--percent (eprof-node-total node)
                                                    grand-total)
                              (eprof--format-count profile
                                                   (eprof-node-self node))
                              (make-string (* 2 depth) ?\s)
                              (eprof--function-name
                               profile (eprof-node-func node))))
              (dolist (child (reverse (eprof-node-children node)))
                (push (cons child (1+ depth)) todo))))))
      (buffer-string))))

(defun eprof--folded-stacks (state)
  "Return the stacks STATE's views show in the folded stacks format."
  (let ((profile (eprof-state-profile state)))
    (mapconcat
     (lambda (sample)
       (format "%s %d"
               (mapconcat (lambda (f)
                            (replace-regexp-in-string
                             "[; \n]" "_"
                             (eprof--function-name profile f)))
                          (car sample) ";")
               (cdr sample)))
     (eprof--samples state)
     "\n")))

(defun eprof-export (file)
  "Write the profile to FILE, to load it later or share it.
It holds the whole profile, without the views' transforms and filters,
after a summary of it, as comments: load it with \\[eprof-find-file].
Other programs can write such files too: see Info node `(eprof) File
format'.

If FILE ends in \".folded\", write instead the stacks the views show, in
the folded stacks format of flame graph tools (one line per stack:
frames separated by semicolons, then a sample count).

If FILE ends in \".json\" or \".json.gz\", write the whole profile in the
Firefox Profiler's format, without the views' transforms and filters.
To open it there directly, use \\[eprof-firefox-profiler].

If FILE ends in \".speedscope.json\" or \".speedscope.json.gz\", do the
same in speedscope's format: see \\[eprof-speedscope]."
  (interactive
   (list (read-file-name "Export profile to (.eprof, .folded or .json): "
                         nil nil nil "profile.eprof")))
  (if (string-match-p "\\.json\\(?:\\.gz\\)?\\'" file)
      (let ((json (if (string-match-p "\\.speedscope\\.json" file)
                      (eprof--speedscope-json (eprof--state))
                    (eprof--firefox-json (eprof--state))))
            (coding-system-for-write 'no-conversion))
        (with-temp-file file
          (set-buffer-multibyte nil)
          (insert json))
        (message "Exported the profile to %s" file))
    (eprof--export-text file)))

(defun eprof--export-text (file)
  "Write the profile, or its folded stacks, to FILE.
See `eprof-export'."
  (let ((state (eprof--state))
        (folded (string-match-p "\\.folded\\'" file))
        (coding-system-for-write 'utf-8-unix))
    (unless folded
      (eprof--fetch-locations state))
    (with-temp-file file
      (if folded
          (insert (eprof--folded-stacks state) "\n")
        (eprof-file-insert state)))
    (message "Exported the profile to %s" file)))

(defvar eprof-file-readers
  '(eprof-file-read-file eprof-emacs-read-file eprof-firefox-read-file
    eprof-speedscope-read-file eprof-chrome-read-file eprof-perf-read-file eprof-folded-read-file)
  "Functions that read profiles in files, for `eprof-find-file'.
Each is called with the name of the file, in a buffer with its
contents, and returns a profile made by `eprof-parse-profile', or nil
if the file is not in its format.")

(defun eprof-find-file (file)
  "Load a profile from FILE, and show it.
FILE may have been written by `eprof-export' or by another program that
writes .eprof files, or be in one of the other formats of
`eprof-file-readers': the profiles that `profiler-report-write-profile'
saves, those of the Firefox Profiler and speedscope, those and the traces
of Chrome and Node.js, the output of `perf script', and folded stacks.
As it is not in a running program, the disassembly of its functions is
not available, but their sources may be: see `eprof-view-source'."
  (interactive (list (read-file-name "Load profile: " nil nil t)))
  (message nil)
  (let* ((profile (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (run-hook-with-args-until-success 'eprof-file-readers
                                                      file)))
         ;; Such as that part of the file was skipped.
         (warning (current-message)))
    (unless profile
      (user-error "%s is not a profile that eprof can read" file))
    (prog1 (eprof-show profile :name (eprof--unique-name
                                      (file-name-nondirectory file)))
      (when warning
        (message "%s" warning)))))

;;;;; Firefox Profiler
;;;
;;; The Firefox Profiler is a web application, which also displays
;;; profiles that don't come from Firefox.  Its processed profile format
;;; is described in <https://github.com/firefox-devtools/profiler>, in
;;; docs-developer and src/types/profile.ts.  It upgrades profiles in
;;; older versions of the format, so there is no need to follow it.

(defcustom eprof-firefox-profiler-url "https://profiler.firefox.com"
  "Where `eprof-firefox-profiler' finds the Firefox Profiler.
The profiler runs in the browser: it reads the profile from Emacs, and
sends it nowhere unless told to upload it."
  :type 'string
  :group 'eprof)

(defvar eprof--firefox-categories
  '((:lisp "Lisp" "yellow")
    (:foreign "Foreign" "purple")
    (:assembly "Assembly" "lightblue")
    (:gc "GC" "orange")
    (:elisp "Emacs Lisp" "yellow")
    (:code "Code" "yellow")
    (:unknown "Other" "grey"))
  "The categories of the kinds of functions: (KIND NAME COLOR).
Functions of kinds that are not here are in the last one.  Programs that
make profiles with other kinds add them before it.  The Firefox Profiler
draws UserTiming markers in the first one's color.")

(defconst eprof--firefox-marker-schema
  '[((name . "GC")
     (tooltipLabel . "GC") (chartLabel . "GC")
     (tableLabel . "{marker.data.details}")
     (description . "A garbage collection.  All threads stop, and no \
samples are taken.")
     (display . ["marker-chart" "marker-table" "timeline-overview"])
     (fields . [((key . "details") (label . "Details") (format . "string"))
                ((key . "before") (label . "Heap usage before")
                 (format . "bytes"))
                ((key . "after") (label . "Heap usage after")
                 (format . "bytes"))]))
    ((name . "UserTiming")
     (tooltipLabel . "{marker.data.name}") (chartLabel . "{marker.data.name}")
     (tableLabel . "{marker.data.details}")
     (description . "A call to a traced function, or an interval that the \
program marked.")
     (display . ["marker-chart" "marker-table"])
     (fields . [((key . "name") (label . "Name") (format . "string"))
                ((key . "details") (label . "Details")
                 (format . "string"))]))]
  "The types of our markers, for the Firefox Profiler.
Its stack chart can show UserTiming ones above the stacks.")

(defun eprof--firefox-markers (profile markers intern)
  "Return MARKERS, of PROFILE, in the Firefox Profiler's format.
INTERN is as for `eprof--firefox-thread'."
  (cl-flet ((column (function) (vconcat (mapcar function markers))))
    `((data
       . ,(column
           (lambda (marker)
             (let ((data (eprof-marker-data marker)))
               (if (eprof--marker-gc-p marker)
                   `((type . "GC")
                     (details . ,(eprof--marker-details marker))
                     ,@(and (plist-get data :usage-before)
                            `((before . ,(plist-get data :usage-before))
                              (after . ,(plist-get data :usage-after)))))
                 `((type . "UserTiming") (entryType . "measure")
                   (name . ,(eprof--marker-label profile marker))
                   (details . ,(eprof--marker-details marker))))))))
      (name . ,(column (lambda (marker)
                         (funcall intern (eprof--marker-label profile marker)))))
      (startTime . ,(column (lambda (marker)
                              (/ (eprof-marker-start marker) 1000.0))))
      (endTime . ,(column (lambda (marker)
                            (if (eprof-marker-end marker)
                                (/ (eprof-marker-end marker) 1000.0)
                              :null))))
      ;; 1 is an interval, and 2 the start of one whose end is unknown.
      (phase . ,(column (lambda (marker) (if (eprof-marker-end marker) 1 2))))
      (category . ,(column (lambda (marker)
                             (if (eprof--marker-gc-p marker)
                                 (cl-position :gc eprof--firefox-categories
                                              :key #'car)
                               0))))
      (length . ,(length markers)))))

(defun eprof--firefox-thread-markers (profile index samples)
  "Return the markers to show in thread INDEX of PROFILE.
SAMPLES are its samples.  GCs are in all the threads that seem to have
been alive, as the Firefox Profiler shows the markers of one thread."
  (let ((first (nth 1 (car samples)))
        (last (nth 1 (car (last samples)))))
    (cl-loop for marker across (eprof-profile-markers profile)
             for (kind thread _ start) = marker
             when (or (eql thread index)
                      (and (eq kind :gc)
                           first
                           (<= start last)
                           (<= first (eprof--marker-end-time profile marker))))
             collect marker)))

(defun eprof--firefox-gaps (profile samples)
  "Return SAMPLES with one without a stack where each GC pause began.
Otherwise, as the Firefox Profiler takes a sample to last until the next
one, whatever ran before the GC would seem to last as long as it did."
  (let ((pauses (append (eprof--pauses profile) nil))
        (result '()))
    (dolist (sample samples (nreverse result))
      (while (and pauses (< (car (car pauses)) (nth 1 sample)))
        (let ((start (car (pop pauses)))
              (previous (car result)))
          (when (and previous (< (nth 1 previous) start))
            (push (list [] start
                        ;; Leave CPU time used since then to the next
                        ;; sample, if this thread ran the GC.
                        (and (nth 2 previous) (nth 2 sample)
                             (min (nth 2 sample)
                                  (+ (nth 2 previous)
                                     (- start (nth 1 previous))))))
                  result))))
      (push sample result))))

(defun eprof--firefox-samples (profile)
  "Return the samples of each thread of PROFILE, one by one.
The result is a vector, indexed by thread, of lists of (STACK TIME
CPU-TIME WEIGHT) in the order they were taken; times are in
microseconds.  If the profiler did not record when they were taken,
pretend that each thread was sampled at regular intervals, with equal
stacks together.  WEIGHT is nil, but for profiles whose counts are
bytes, where each stack is one sample, weighing its count."
  (let* ((timeline (eprof-profile-timeline profile))
         (wall-times (and timeline (eprof-profile-wall-times profile)))
         (cpu-times (and wall-times (eprof-profile-cpu-times profile)))
         (interval (* 1e6 (or (eprof-profile-interval profile) 0.01)))
         (nthreads (length (eprof-profile-threads profile)))
         (threads (make-vector nthreads nil))
         (previous (make-vector nthreads nil))
         (i 0))
    (cl-loop
     for sample across (or timeline (eprof-profile-samples profile))
     for thread = (aref sample 1)
     if (eq (eprof-profile-unit profile) 'bytes)
     do (let ((last (aref previous thread)))
          (aset previous thread (if last (+ last interval) 0))
          (push (list (aref sample 0) (aref previous thread) nil
                      (aref sample 2))
                (aref threads thread)))
     else
     do (dotimes (_ (aref sample 2))
          (let ((last (aref previous thread))
                (time (and wall-times (aref wall-times i))))
            (cond ((null time)
                   (setq time (if last (+ last interval) 0)))
                  ;; The profiler needs increasing times.
                  ((and last (<= time last))
                   (setq time (+ last 0.001))))
            (aset previous thread time)
            (push (list (aref sample 0) time
                        (and cpu-times (aref cpu-times i)))
                  (aref threads thread)))
          (cl-incf i)))
    (dotimes (thread nthreads)
      (aset threads thread (nreverse (aref threads thread))))
    threads))

(defun eprof--product (profile)
  "Return the name of the program that PROFILE is from."
  (or (eprof-profile-product profile) "Unknown"))

(defun eprof--firefox-thread (profile index samples intern lines
                                            &optional markers)
  "Return thread INDEX of PROFILE in the Firefox Profiler's format.
SAMPLES are its samples: see `eprof--firefox-samples'.  INTERN is
a function that returns the index of a string in the profile's string
table.  LINES are the (FILE . LINE) of the functions' sources: see
`eprof-backend-file-lines'.  MARKERS are the
thread's markers."
  (let ((func-ids (make-hash-table))
        (funcs '())
        (resource-ids (make-hash-table :test 'equal))
        (resources '())
        (stack-ids (make-hash-table :test 'equal))
        (stacks '())
        (sample-stacks '())
        (name (aref (eprof-profile-threads profile) index)))
    (cl-flet ((info (key) (eprof--thread-info profile index key))
              (func-id (f)
                (or (gethash f func-ids)
                    (progn (push f funcs)
                           (puthash f (hash-table-count func-ids) func-ids))))
              (resource-id (f)
                (let ((package (eprof--function-group profile f)))
                  (cond ((null package) -1)
                        ((gethash package resource-ids))
                        (t (push package resources)
                           (puthash package (hash-table-count resource-ids)
                                    resource-ids)))))
              (category (f)
                (or (cl-position (eprof--function-kind profile f)
                                 eprof--firefox-categories :key #'car)
                    (1- (length eprof--firefox-categories)))))
      (dolist (sample samples)
        (let ((id nil))
          (cl-loop for f across (car sample)
                   for key = (cons id (func-id f))
                   do (setq id (or (gethash key stack-ids)
                                   (progn
                                     (push key stacks)
                                     (puthash key (hash-table-count stack-ids)
                                              stack-ids)))))
          (push (or id :null) sample-stacks)))
      (setq funcs (nreverse funcs)
            stacks (nreverse stacks))
      (let* ((n (length funcs))
             (nulls (make-vector n :null))
             (zeros (make-vector n 0))
             (falses (make-vector n :false))
             (func-resources (vconcat (mapcar #'resource-id funcs)))
             (func-lines (vconcat (mapcar (lambda (f)
                                            (or (and (< f (length lines))
                                                     (cdr (aref lines f)))
                                                :null))
                                          funcs))))
        (setq resources (nreverse resources))
        `((processType . "default")
          (processStartupTime . 0)
          (processShutdownTime . :null)
          (registerTime . 0)
          (unregisterTime . :null)
          (pausedRanges . [])
          (name . ,(or (info :name) name))
          (isMainThread . ,(if (if (eprof-profile-thread-info profile)
                                   (info :main)
                                 ;; SBCL's, from profiles without them.
                                 (equal name "main thread"))
                               t
                             :false))
          (processName . ,(or (info :process) (eprof--product profile)))
          (pid . ,(format "%s" (or (info :pid) 1)))
          (tid . ,(or (info :tid) (1+ index)))
          (nativeSymbols . ((libIndex . []) (address . []) (name . [])
                            (functionSize . []) (length . 0)))
          ;; Frames are functions: there is nothing to tell apart the
          ;; calls in one.
          (frameTable . ((address . ,(make-vector n -1))
                         (inlineDepth . ,zeros)
                         (category . ,(vconcat (mapcar #'category funcs)))
                         (subcategory . ,zeros)
                         (func . ,(vconcat (number-sequence 0 (1- n))))
                         (nativeSymbol . ,nulls)
                         (innerWindowID . ,zeros)
                         (line . ,nulls)
                         (column . ,nulls)
                         (length . ,n)))
          (funcTable
           . ((isJS . ,falses)
              (relevantForJS . ,falses)
              (name . ,(vconcat
                        (mapcar (lambda (f)
                                  (funcall intern (eprof--display-name
                                                   profile f)))
                                funcs)))
              (resource . ,func-resources)
              (fileName . ,(vconcat
                            (mapcar (lambda (f)
                                      (let ((file (and (< f (length lines))
                                                       (car (aref lines f)))))
                                        (if file (funcall intern file) :null)))
                                    funcs)))
              (lineNumber . ,func-lines)
              (columnNumber . ,nulls)
              (length . ,n)))
          ;; Packages are resources, which can be collapsed.
          (resourceTable
           . ((lib . ,(make-vector (length resources) :null))
              (name . ,(vconcat (mapcar intern resources)))
              (host . ,(make-vector (length resources) :null))
              ;; 1 is a library.
              (type . ,(make-vector (length resources) 1))
              (length . ,(length resources))))
          (stackTable
           . ((frame . ,(vconcat (mapcar #'cdr stacks)))
              (prefix . ,(vconcat (mapcar (lambda (stack)
                                            (or (car stack) :null))
                                          stacks)))
              (length . ,(length stacks))))
          (showMarkersInTimeline . t)
          (markers . ,(eprof--firefox-markers profile markers intern))
          (samples
           . ((stack . ,(vconcat (nreverse sample-stacks)))
              (time . ,(vconcat (mapcar (lambda (sample)
                                          (/ (nth 1 sample) 1000.0))
                                        samples)))
              ,@(if (eq (eprof-profile-unit profile) 'bytes)
                    `((weight . ,(vconcat (mapcar #'cl-fourth samples)))
                      (weightType . "bytes"))
                  '((weight . :null)
                    (weightType . "samples")))
              ,@(when (cl-some #'cl-third samples)
                  `((threadCPUDelta
                     . ,(vconcat
                         (cl-loop for last = nil then cpu
                                  for (_ _ cpu) in samples
                                  collect (if (and cpu last)
                                              (max 0 (- cpu last))
                                            :null))))))
              (length . ,(length samples)))))))))

(defun eprof--firefox-profile (state)
  "Return STATE's profile in the Firefox Profiler's format.
It is an object as `json-serialize' takes it.  It holds every sample,
whatever the views show."
  (let* ((profile (eprof-state-profile state))
         (strings '())
         (string-ids (make-hash-table :test 'equal))
         (lines (or (eprof-backend-file-lines
                     (eprof--backend state) profile)
                    []))
         (intern (lambda (string)
                   (or (gethash string string-ids)
                       (progn
                         (push string strings)
                         (puthash string (hash-table-count string-ids)
                                  string-ids)))))
         (samples (eprof--firefox-samples profile))
         (markers (cl-loop for i from 0 below (length samples)
                           collect (eprof--firefox-thread-markers
                                    profile i (aref samples i))))
         ;; Leave out threads without anything to show.
         (threads (cl-loop for i from 0 below (length samples)
                           when (or (aref samples i) (nth i markers))
                           collect i)))
    `((meta
       . ((interval . ,(* 1000.0 (or (eprof-profile-interval profile)
                                     0.01)))
          (startTime . ,(or (eprof-profile-start-time profile) 0))
          ,@(when (eprof--times-known-p profile)
              (let ((range (eprof--full-range profile)))
                `((profilingStartTime . ,(/ (car range) 1000.0))
                  (profilingEndTime . ,(/ (cdr range) 1000.0)))))
          (processType . 0)
          (product . ,(eprof--product profile))
          (stackwalk . 0)
          (version . 31)
          (preprocessedProfileVersion . 57)
          (categories . ,(vconcat
                          (mapcar (lambda (category)
                                    `((name . ,(nth 1 category))
                                      (color . ,(nth 2 category))
                                      (subcategories . ["Other"])))
                                  eprof--firefox-categories)))
          (markerSchema . ,eprof--firefox-marker-schema)
          (sampleUnits . ((time . "ms") (eventDelay . "ms")
                          (threadCPUDelta . "µs")))
          (symbolicationNotSupported . t)
          (usesOnlyOneStackType . t)
          (sourceCodeIsNotOnSearchfox . t)
          ,@(let ((selected (cl-position (eprof--timeline-thread state)
                                         threads)))
              (when selected
                `((initialSelectedThreads . [,selected]))))))
      (libs . [])
      (counters . ,(eprof--firefox-counters profile threads))
      (threads . ,(vconcat (mapcar (lambda (i)
                                     (eprof--firefox-thread
                                      profile i
                                      (eprof--firefox-gaps
                                       profile (aref samples i))
                                      intern lines (nth i markers)))
                                   threads)))
      ;; After the threads, which add to it.
      (shared . ((stringArray . ,(vconcat (nreverse strings))))))))

(defconst eprof--firefox-graph-colors
  '("blue" "green" "grey" "ink" "magenta" "orange" "purple" "red" "teal"
    "yellow")
  "The colors that the Firefox Profiler can draw counters with.")

(defun eprof--firefox-counters (profile threads)
  "Return the counters of PROFILE in the Firefox Profiler's format.
THREADS are the indexes of the threads exported, in order.  A counter
is of the process of its thread, and shown with the first of those
threads that is of that process, the main one if it is there.  Those of
processes without any are left out, and so are all of them if the times
of samples are unknown, as they then don't line up with those exported."
  (cl-flet ((pid (thread)
              (format "%s" (or (and thread
                                    (eprof--thread-info profile thread :pid))
                               1))))
    (if
     (null (eprof-profile-wall-times profile))
     []
     (vconcat
      (cl-loop
       for counter across (eprof-profile-counters profile)
       for thread = (eprof-counter-thread counter)
       for pid = (pid thread)
       for index = (or (and thread (cl-position thread threads))
                       (cl-position pid threads :key #'pid :test #'equal))
       for kind = (eprof-counter-kind counter)
       for unit = (eprof-counter-unit counter)
       for numbers = (eprof-counter-numbers counter)
       when index
       collect
       `((name . ,(if (eq unit :percent) "processCPU"
                    (eprof-counter-name counter)))
         ;; The Firefox Profiler describes those of memory and CPU by
         ;; their categories.
         (category . ,(cond ((and (eq kind :accumulated) (eq unit :bytes))
                             "Memory")
                            ((eq unit :percent) "CPU")
                            (t "Other")))
         (description . ,(or (eprof-counter-description counter) ""))
         (pid . ,pid)
         (mainThreadIndex . ,index)
         (samples
          . ((time . ,(cl-map 'vector (lambda (time) (/ time 1000.0))
                              (eprof-counter-times counter)))
             (count . ,(eprof-counter-counts counter))
             ,@(and numbers `((number . ,numbers)))
             (length . ,(length (eprof-counter-times counter)))))
         ;; Versions before 62 don't have this, and newer ones keep it.
         (display
          . ((graphType . ,(if (eq kind :rate) "line-rate"
                             "line-accumulated"))
             (unit . ,(pcase unit (:bytes "bytes") (:percent "percent")
                             (_ "")))
             (color . ,(or (car (member (eprof-counter-color counter)
                                        eprof--firefox-graph-colors))
                           (if (eq unit :bytes) "orange" "grey")))
             (markerSchemaLocation . ,(if (eq unit :bytes) "timeline-memory"
                                        :null))
             (sortWeight . ,(if (eq unit :bytes) 20 50))
             (label . ,(eprof-counter-name counter))))))))))

(defun eprof--firefox-json (state)
  "Return STATE's profile as JSON for the Firefox Profiler, in UTF-8.
Tell the user if sample times are missing."
  (let* ((profile (eprof-state-profile state))
         (timeline (eprof-profile-timeline profile)))
    (eprof--fetch-locations state)
    (let* ((object (eprof--firefox-profile state))
           (json (eprof--json object)))
      (cl-flet ((total (samples)
                  (cl-loop for sample across samples sum (aref sample 2))))
        (if (null timeline)
            (message "The profiler did not record when samples were taken: their \
order in the Firefox Profiler is made up")
          (let ((skipped (- (total (eprof-profile-samples profile))
                            (total timeline))))
            (when (> skipped 0)
              (message "Left out %d samples whose time is unknown" skipped)))))
      json)))

;;;;; Web viewers
;;;
;;; The Firefox Profiler and speedscope run in a web browser, and fetch
;;; the profile from Emacs.

(defun eprof--json (object)
  "Return OBJECT, as `json-serialize' takes it, as JSON in UTF-8."
  (let ((json (if (fboundp 'json-serialize)
                  (json-serialize object)
                ;; Before Emacs 30, it was optional.
                (require 'json)
                (defvar json-null)
                (defvar json-false)
                (let ((json-null :null) (json-false :false))
                  (json-encode object)))))
    (if (multibyte-string-p json)
        (encode-coding-string json 'utf-8 t)
      json)))

(defvar eprof--servers '()
  "Alist of (VIEWER . PROCESS), the servers of the profiles last opened.
VIEWER is the URL of a web viewer.")

(defun eprof--server-reply (process request path origin json)
  "Reply to REQUEST, received by PROCESS, with JSON if it asks for PATH.
Only let pages from ORIGIN read it."
  (let* ((found (string-match-p (format "\\`\\(?:GET\\|HEAD\\|OPTIONS\\) %s "
                                        (regexp-quote path))
                                request))
         (body (if (and found (string-prefix-p "GET " request)) json "")))
    (process-send-string
     process
     (concat (if found "HTTP/1.1 200 OK\r\n" "HTTP/1.1 404 Not Found\r\n")
             (format "Access-Control-Allow-Origin: %s\r\n" origin)
             ;; Chrome may ask before letting public pages fetch from
             ;; this machine.
             "Access-Control-Allow-Private-Network: true\r\n"
             "Content-Type: application/json\r\n"
             "Cache-Control: no-store\r\n"
             (format "Content-Length: %d\r\n" (string-bytes body))
             "Connection: close\r\n\r\n"
             body))
    (process-send-eof process)))

(defun eprof--serve (json viewer)
  "Serve JSON to VIEWER, a URL, on this machine, and return its URL.
It replaces the last one served to VIEWER, and is there until Emacs
exits, so that the page can be reloaded.  The URL can't be guessed by
other pages."
  (let ((previous (alist-get viewer eprof--servers nil nil #'equal)))
    (when (process-live-p previous)
      (delete-process previous)))
  (let* ((path (format "/%s.json"
                       (mapconcat (lambda (_) (format "%04x" (random 65536)))
                                  (number-sequence 1 8) "")))
         (origin (if (string-match "\\`[^:/]+://[^/#?]+" viewer)
                     (match-string 0 viewer)
                   (user-error "Not a URL: %s" viewer)))
         (server
          (make-network-process
           :name "eprof-server"
           :server t
           :host "127.0.0.1"
           :service t
           :family 'ipv4
           :coding 'binary
           :noquery t
           :filter (lambda (process chunk)
                     (let ((request (concat (process-get process 'request)
                                            chunk)))
                       (process-put process 'request request)
                       (when (string-match-p "\r\n\r\n" request)
                         (process-put process 'request nil)
                         (eprof--server-reply process request path
                                              origin json)))))))
    (setf (alist-get viewer eprof--servers nil nil #'equal) server)
    (format "http://127.0.0.1:%d%s" (process-contact server :service) path)))

(defun eprof-firefox-profiler (&optional reload)
  "Open the profile in the Firefox Profiler, in a web browser.
Called from outside the profile views, open the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'.

The browser gets every sample from Emacs, without the transforms and
filters of the views, as the Firefox Profiler has its own.  The profile
stays on this machine unless you upload it from there.

See `eprof-firefox-profiler-url', and to use a browser other than
the default one, `browse-url-browser-function'.  To write a file for the
Firefox Profiler instead, export the profile to a .json file with
\\[eprof-export]."
  (interactive "P")
  (eprof--call-with-profile
   reload
   (lambda (state)
     (browse-url
      (format "%s/from-url/%s%s"
              (string-remove-suffix "/" eprof-firefox-profiler-url)
              (url-hexify-string
               (eprof--serve (eprof--firefox-json state)
                             eprof-firefox-profiler-url))
              ;; Its stack chart doesn't show these by default.
              (if (cl-some (lambda (marker) (not (eprof--marker-gc-p marker)))
                           (eprof-profile-markers
                            (eprof-state-profile state)))
                  "/?showUserTimings"
                ""))))))

;;;;; speedscope
;;;
;;; speedscope is another web application.  Its file format is described
;;; in <https://github.com/jlfwong/speedscope>, in
;;; src/lib/file-format-spec.ts.

(defcustom eprof-speedscope-url "https://www.speedscope.app"
  "Where `eprof-speedscope' finds speedscope.
It runs in the browser: it reads the profile from Emacs, and sends it
nowhere."
  :type 'string
  :group 'eprof)

(defun eprof--speedscope-timed (profile thread gc)
  "Return what THREAD of PROFILE did over time, as (STACK . TIME) pairs.
STACK is a vector, empty when the thread was idle, or with only GC, a
frame, when the program was stopped for a garbage collection.  They are in
order, and cover all of the profile's time."
  (let* ((range (eprof--full-range profile))
         (now (car range))
         (result '()))
    (cl-labels ((add (stack time)
                  (when (> time 0)
                    (if (and result (equal stack (caar result)))
                        (cl-incf (cdar result) time)
                      (push (cons stack time) result))))
                (wait (until)
                  ;; Nothing ran from now UNTIL then, but for GCs.
                  (dolist (pause (eprof--pauses-between profile now until))
                    (add [] (- (car pause) now))
                    (add (vector gc) (- (cdr pause) (car pause)))
                    (setq now (cdr pause)))
                  (add [] (- until now))
                  (setq now until)))
      (cl-loop for (stack start end) in (eprof--thread-samples-between
                                         profile thread range)
               do (wait (max start now))
                  (add stack (- end now))
                  (setq now (max end now)))
      ;; The range ends just after the last sample.
      (wait (1- (cdr range))))
    (nreverse result)))

(defun eprof--speedscope-profile (state)
  "Return STATE's profile in speedscope's format.
It is an object as `json-serialize' takes it, with a profile for each
thread.  It holds every sample, whatever the views show."
  (let* ((profile (eprof-state-profile state))
         (functions (eprof-profile-functions profile))
         (gc (length functions))
         (timed (eprof--times-known-p profile))
         (counts (eprof--thread-counts profile))
         ;; Those without samples have nothing to show.
         (threads (cl-loop for i from 0 below (length counts)
                           when (> (aref counts i) 0) collect i))
         (lines (or (eprof-backend-file-lines
                     (eprof--backend state) profile)
                    [])))
    `(($schema . "https://www.speedscope.app/file-format-schema.json")
      (exporter . "eprof")
      (name . ,(substring-no-properties (eprof-state-name state)))
      (activeProfileIndex
       . ,(or (cl-position (eprof--timeline-thread state) threads) 0))
      (shared
       . ((frames
           . ,(vconcat
               (cl-loop
                for f from 0 below gc
                for (file . line) = (and (< f (length lines)) (aref lines f))
                ;; It colors frames by file: groups do as well.
                for place = (or file (eprof--function-group profile f))
                collect `((name . ,(substring-no-properties
                                    (eprof--display-name profile f)))
                          ,@(and place `((file . ,place)))
                          ,@(and file line `((line . ,line)))))
               '(((name . "(garbage collection)")))))))
      (profiles
       . ,(vconcat
           (mapcar
            (lambda (thread)
              (let* ((samples
                      (if timed
                          (eprof--speedscope-timed profile thread gc)
                        (cl-loop for sample across (eprof-profile-samples
                                                    profile)
                                 when (eql (aref sample 1) thread)
                                 collect (cons (aref sample 0)
                                               (aref sample 2)))))
                     (total (cl-loop for (nil . weight) in samples
                                     sum weight)))
                `((type . "sampled")
                  (name . ,(aref (eprof-profile-threads profile) thread))
                  (unit . ,(cond (timed "microseconds")
                                 ((eq (eprof-profile-unit profile) 'bytes)
                                  "bytes")
                                 (t "none")))
                  (startValue . 0)
                  (endValue . ,total)
                  (samples . ,(vconcat (mapcar #'car samples)))
                  (weights . ,(vconcat (mapcar #'cdr samples))))))
            threads))))))

(defun eprof--speedscope-json (state)
  "Return STATE's profile as JSON for speedscope, in UTF-8."
  (eprof--fetch-locations state)
  (eprof--json (eprof--speedscope-profile state)))

(defun eprof-speedscope (&optional reload)
  "Open the profile in speedscope, in a web browser.
Called from outside the profile views, open the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'.

The browser gets every sample from Emacs, without the transforms and
filters of the views.  Each thread is a profile there.  If sample times
are known, its \"Time Order\" view is like our stack chart.  The profile
stays on this machine.  The browser may ask whether to let the page
access this device: allow it.

See `eprof-speedscope-url', and to use a browser other than the default
one, `browse-url-browser-function'.  To write a file for speedscope
instead, export the profile to a .speedscope.json file with
\\[eprof-export]."
  (interactive "P")
  (eprof--call-with-profile
   reload
   (lambda (state)
     (browse-url
      ;; With a title here, speedscope would give it to every thread.
      (format "%s/#profileURL=%s%s"
              (string-remove-suffix "/" eprof-speedscope-url)
              (url-hexify-string
               (eprof--serve (eprof--speedscope-json state)
                             eprof-speedscope-url))
              ;; Without times, only the other views mean something.
              (if (eprof--times-known-p (eprof-state-profile state))
                  ""
                "&view=left-heavy"))))))

(provide 'eprof)

;;; eprof.el ends here
