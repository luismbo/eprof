;;; eprof-profile.el --- Profiles, and what the views compute from them  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Luís Oliveira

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

;; What eprof.el knows of profiles, apart from how to show them: the
;; samples and markers of a profile, the state that its views share,
;; transforms, time ranges, and the call trees and function tables that
;; the views draw.  Nothing here uses buffers or windows.

;;; Code:

(require 'cl-lib)
(require 'compat)
(require 'subr-x)

;; Options, in eprof.el.
(defvar eprof-breadcrumb-name-width)
(defvar eprof-downcase-names)

;;;;; Garbage collection

(defmacro eprof--with-less-gc (&rest body)
  "Evaluate BODY, collecting garbage only once the heap has doubled.
Reading a profile and drawing its views make many objects, most of them
in use until the end, so collecting them often is slow and frees little.
This leaves the garbage collection of other programs as it was."
  (declare (indent 0) (debug t))
  `(let ((gc-cons-percentage (max gc-cons-percentage 1.0)))
     ,@body))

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
allocated.  CACHE is for `eprof--cached'."
  mode interval threads functions samples timeline names groups locations
  wall-times cpu-times start-time product internal-groups
  markers records-markers thread-info (counters [])
  source (group-label "group") hideable case-folded (unit 'samples)
  profiling-start profiling-end cache)

(defmacro eprof--cached (profile key &rest body)
  "Return the value of BODY, computed just once for PROFILE.
KEY, a symbol, names it in the profile's cache.  It must not be nil, nor
depend on anything that changes."
  (declare (indent 2) (debug (form symbolp body)))
  (let ((object (make-symbol "profile")) (value (make-symbol "value")))
    `(let ((,object ,profile))
       (or (plist-get (eprof-profile-cache ,object) ',key)
           ;; Not the value of `setf', which can be the whole plist.
           (let ((,value (progn ,@body)))
             (setf (plist-get (eprof-profile-cache ,object) ',key) ,value)
             ,value)))))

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

(defun eprof--format-bytes (bytes)
  "Return BYTES as text."
  (cl-loop for (unit . name) in '((1e9 . "GB") (1e6 . "MB") (1e3 . "kB"))
           when (>= bytes unit)
           return (format "%.1f %s" (/ bytes unit) name)
           finally return (format "%d B" bytes)))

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
transformed samples and the `eprof-chart'.  NAME names the profile's buffers:
see `eprof--buffer-name'.  TREE is the call tree's expanded nodes
and point, kept while other views are shown: see
`eprof--set-view'.  RANGES are the time ranges zoomed into in the
timeline, each inside the next, and PREVIEW is the one selected there,
or nil: see `eprof--range'.  BACKEND is the
`eprof-backend' that the profile came from, or nil to make one from
the profile's source: see `eprof--backend'.  SELECTION is the key of the
selected call node, which the call tree and flame graph share, and
SELECTION-HISTORY what it was before each transform: see
`eprof--select'.  MARKER-ROWS caches how markers are arranged: see
`eprof--cached-marker-rows'."
  profile backend (name "profile") (tree nil)
  (thread nil) (transforms nil) (filter nil) (search nil)
  (hide nil) (inverted nil) (selected nil)
  (selection nil) (selection-history nil)
  (ranges nil) (preview nil)
  (samples :none) (chart :none) (marker-rows nil))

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

(defun eprof--full-range (profile)
  "Return the time range of PROFILE, which must have the times of samples.
A time range is (START . END), in microseconds, START included and END
not.  As in the Firefox Profiler, it starts when profiling did, if that
is known.  Otherwise, it starts with the first sample or marker."
  (eprof--cached profile full-range
    (let* ((times (eprof-profile-wall-times profile))
           (first (cl-reduce #'min times))
           (end (1+ (cl-reduce #'max times))))
      (cons (min first
                 (or (eprof-profile-profiling-start profile)
                     (cl-loop for marker across (eprof-profile-markers profile)
                              minimize (eprof-marker-start marker))
                     first))
            (max end (or (eprof-profile-profiling-end profile) end))))))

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

(defun eprof--pauses (profile)
  "Return when PROFILE's program was stopped for GC, if that was recorded.
The result is a vector of time ranges, in order, that do not overlap."
  (eprof--cached profile pauses
    (eprof--merge-ranges
     (cl-loop for (kind _ _ start end) across (eprof-profile-markers profile)
              when (and (eq kind :gc) end (> end start))
              collect (cons start end)))))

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

(defun eprof--marker-end-time (profile marker)
  "Return when MARKER ended, or if it didn't, when PROFILE did."
  (or (eprof-marker-end marker)
      (max (eprof-marker-start marker) (cdr (eprof--full-range profile)))))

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

(defun eprof--view-samples (state samples &optional thread)
  "Return SAMPLES as STATE's views show them, only those of THREAD if given.
SAMPLES is a vector like `eprof-profile-samples', or nil for all of the
profile's.  The result is as from `eprof--transform-samples', with
STATE's hidden frames, transforms and filter."
  (eprof--transform-samples (eprof-state-profile state)
                            :samples samples
                            :thread thread
                            :hide (eprof-state-hide state)
                            :transforms (reverse (eprof-state-transforms state))
                            :filter (eprof-state-filter state)))

(defun eprof--samples (&optional state)
  "Return the samples shown in STATE's views, as (STACK . COUNT) pairs."
  (let ((state (or state (eprof--state))))
    (if (not (eq (eprof-state-samples state) :none))
        (eprof-state-samples state)
      (setf (eprof-state-samples state)
            (eprof--view-samples
             state
             (let ((range (eprof--range state))
                   (kept (eprof--kept-times state)))
               (and (or range kept)
                    (eprof--samples-between
                     (eprof-state-profile state) range kept)))
             (eprof-state-thread state))))))

(defun eprof--thread-counts (profile &optional samples)
  "Return the number of samples of each thread of PROFILE, as a vector.
Count those in SAMPLES, if given, rather than all."
  (let ((counts (make-vector (length (eprof-profile-threads profile))
                             0)))
    (cl-loop for sample across (or samples
                                   (eprof-profile-samples profile))
             do (cl-incf (aref counts (aref sample 1)) (aref sample 2)))
    counts))

(defun eprof--samples-by-thread (profile)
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

(defun eprof--thread-samples (profile)
  "Return the samples of each thread of PROFILE, a vector of vectors.
Their elements are (STACK TIME CPU-TIME), as in
`eprof--samples-by-thread'."
  (eprof--cached profile thread-samples
    (vconcat (mapcar #'vconcat (eprof--samples-by-thread profile)))))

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

(defun eprof--usual-gap (profile)
  "Return the usual time between a running thread's samples in PROFILE.
It can be longer than the interval asked for, as timers are coarse.
This is the lower quartile over all threads, as those that seldom run
may have no samples for long."
  (eprof--cached profile usual-gap
    (let ((gaps '()))
      (cl-loop for samples across (eprof--thread-samples profile)
               do (cl-loop for last = nil then time
                           for (nil time) across samples
                           when last do (push (- time last) gaps)))
      (if gaps
          (nth (/ (length gaps) 4) (sort gaps #'<))
        (* 1e6 (or (eprof-profile-interval profile) 0.01))))))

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

(cl-defstruct (eprof-chart
               (:constructor eprof--make-chart (samples rows))
               (:copier nil))
  "The calls of a thread over time, as the stack chart draws them.
SAMPLES are those of the whole profile, as a list of (STACK START END
TIME): see `eprof--thread-samples-between'.  ROWS is a vector with the
calls at each depth, outermost first: see `eprof--chart-rows'."
  samples rows)

(defun eprof--chart (state)
  "Return the `eprof-chart' of `eprof--timeline-thread' in STATE.
It has the whole profile, whatever the time range, so that it does not
have to be made again to show another."
  (if (not (eq (eprof-state-chart state) :none))
      (eprof-state-chart state)
    (setf (eprof-state-chart state)
          (let* ((profile (eprof-state-profile state))
                 (thread (eprof--timeline-thread state))
                 (kept (eprof--kept-times state))
                 (samples (eprof--thread-samples-between
                           profile thread '(-1.0e+INF . 1.0e+INF))))
            (when kept
              (setq samples
                    (cl-loop
                     for (stack start end time) in samples
                     for range = (eprof--kept-range kept thread time)
                     for from = (and range (max start (car range)))
                     for to = (and range (min end (cdr range)))
                     when (and range (< from to))
                     collect (list stack from to time))))
            (setq samples
                  (eprof--view-samples
                   state
                   (vconcat (mapcar (lambda (sample)
                                      (vector (car sample) thread
                                              (cdr sample)))
                                    samples))))
            (eprof--make-chart
             samples (eprof--chart-rows samples (eprof--pauses profile)))))))

(defun eprof--chart-samples (state)
  "Return the samples shown in STATE's stack chart, in order.
They are those of `eprof--timeline-thread', as a list of
\(STACK START END TIME), cut to the time range shown."
  (cl-loop with (from . to) = (eprof--chart-range state)
           for sample in (eprof-chart-samples (eprof--chart state))
           for (stack start end time) = sample
           when (and (< start to) (> end from))
           collect (if (and (<= from start) (<= end to))
                       sample
                     (list stack (max start from) (min end to) time))))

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
innermost frame, and CHILDREN a list sorted by decreasing TOTAL."
  func parent (total 0) (self 0) children)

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

;; A long profile has very many calls, so they are not objects of their
;; own, but indices into vectors of numbers.  These take less memory, are
;; quick to collect as garbage, and finding what is at some time does not
;; need to look at every call.

(defun eprof--chart-rows (samples pauses)
  "Return the calls of the stack chart of SAMPLES, by depth.
SAMPLES are those of an `eprof-chart', and PAUSES as `eprof--pauses'
returns them.  Samples with no time between them share the calls that
their stacks have in common.  No call goes on through a GC.

The result is a vector of (STARTS ENDS FUNCTIONS), each a vector with an
element for each call at that depth, in order.  They do not overlap, and
a call is inside one of the row before.  GC pauses are in the first row,
and their function is `:gc'."
  (let* ((depths (cl-loop with most = 1
                          for (stack) in samples
                          do (setq most (max most (length stack)))
                          finally return most))
         ;; Lists, reversed for now.
         (starts (make-vector depths nil))
         (ends (make-vector depths nil))
         (functions (make-vector depths nil))
         (path [])
         (last nil)
         (npauses (length pauses))
         (pause 0))
    (cl-flet ((add-pauses (time)
                ;; Those that ended by TIME, or all if nil.
                (while (and (< pause npauses)
                            (or (null time)
                                (<= (cdr (aref pauses pause)) time)))
                  (push (car (aref pauses pause)) (aref starts 0))
                  (push (cdr (aref pauses pause)) (aref ends 0))
                  (push :gc (aref functions 0))
                  (setq pause (1+ pause)))))
      (cl-loop
       for (stack start end) in samples
       do (let ((n (length stack))
                (common 0))
            (when (eql start last)
              (while (and (< common n) (< common (length path))
                          (eql (aref stack common) (aref path common)))
                (setq common (1+ common))))
            (cl-loop for depth from common below (length path)
                     do (push last (aref ends depth)))
            (when (= common 0)
              (add-pauses start))
            (cl-loop for depth from common below n
                     do (push start (aref starts depth))
                     (push (aref stack depth) (aref functions depth)))
            (setq path stack
                  last end)))
      (dotimes (depth (length path))
        (push last (aref ends depth)))
      (add-pauses nil))
    (cl-flet ((column (lists depth) (vconcat (nreverse (aref lists depth)))))
      (vconcat (cl-loop for depth below depths
                        collect (list (column starts depth)
                                      (column ends depth)
                                      (column functions depth)))))))

(defun eprof--row-index (ends time &optional from)
  "Return the index of the first of ENDS that is after TIME.
ENDS is a vector of times in order, such as when the calls of a row end.
Return its length if there is none.  FROM is an index that is not after
it, and may be near."
  (let* ((n (length ends))
         (low (or from 0))
         (high low)
         (step 1))
    (while (and (< high n) (<= (aref ends high) time))
      (setq low (1+ high)
            high (+ high step)
            step (* 2 step)))
    (setq high (min high n))
    (while (< low high)
      (let ((middle (/ (+ low high) 2)))
        (if (<= (aref ends middle) time)
            (setq low (1+ middle))
          (setq high middle))))
    low))

(defun eprof--chart-call-at (chart depth time)
  "Return the index of the call of CHART at DEPTH that was running at TIME.
Return nil if there was none."
  (when (< depth (length (eprof-chart-rows chart)))
    (pcase-let* ((`(,starts ,ends ,_) (aref (eprof-chart-rows chart) depth))
                 (i (eprof--row-index ends time)))
      (and (< i (length ends))
           (<= (aref starts i) time)
           i))))

(defun eprof--chart-idle-time (chart range)
  "Return how much of the time RANGE has neither calls nor GCs in CHART."
  (pcase-let ((`(,starts ,ends ,_) (aref (eprof-chart-rows chart) 0))
              (`(,from . ,to) range))
    (- to from
       (cl-loop for i from (eprof--row-index ends from) below (length ends)
                while (< (aref starts i) to)
                sum (- (min to (aref ends i)) (max from (aref starts i)))))))

(defun eprof--chart-visible (chart range width)
  "Return the calls of CHART to draw to show RANGE in WIDTH pixels.
The result is a list of (DEPTH INDEX START WIDTH), by depth and then
time, where START and WIDTH are fractions of the time shown.

A call is drawn from the pixel nearest its start to the one nearest its
end, and not at all if they are the same.  So those drawn are the ones
running in the middle of some pixel, and the time that this takes
depends on the width, and hardly on how many calls there are."
  (let* ((from (car range))
         (to (cdr range))
         (total (float (- to from)))
         (visible '()))
    (dotimes (depth (length (eprof-chart-rows chart)))
      (pcase-let ((`(,starts ,ends ,_) (aref (eprof-chart-rows chart) depth))
                  (i 0) (x 0))
        (while (< x width)
          ;; A little before the middle, for rounding errors.  What is
          ;; found is checked.
          (setq i (eprof--row-index
                   ends (+ from (* total (/ (+ x 0.499999) width))) i))
          (if (or (>= i (length ends)) (>= (aref starts i) to))
              (setq x width)
            (let* ((start (/ (- (max from (aref starts i)) from) total))
                   (length (/ (- (min to (aref ends i))
                                 (max from (aref starts i)))
                              total))
                   (left (round (* start width)))
                   (right (round (* (+ start length) width))))
              (if (< left right)
                  (progn
                    (push (list depth i start length) visible)
                    (setq x right))
                (setq x (max x left)))
              (setq i (1+ i)))))))
    (nreverse visible)))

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

(provide 'eprof-profile)

;;; eprof-profile.el ends here
