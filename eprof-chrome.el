;;; eprof-chrome.el --- Read profiles and traces of Chrome  -*- lexical-binding: t; -*-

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

;; Reads, for `eprof-find-file':
;;
;; - .cpuprofile files, which Node.js writes with --cpu-prof, and Chrome's
;;   developer tools saved, in their current and old formats;
;; - .heapprofile files, which Node.js writes with --heap-prof;
;; - traces in the Trace Event Format, such as those that the Performance
;;   panel of the developer tools saves, and that clang -ftime-trace and
;;   other programs write.
;;
;; The first two are described in
;; <https://chromedevtools.github.io/devtools-protocol/v8/>, under Profiler
;; and HeapProfiler, and the last in
;; <https://docs.google.com/document/d/1CvAClvFfyA5R-PhYUmn5OOQtYMH4h6I0nSsKchNAySU>.
;;
;; A trace can have CPU profiles of some threads.  If so, we show those,
;; with the other events of the same threads as markers.  Otherwise, we
;; show the samples that it may have of its own, and if there are none, the
;; events that have a duration, as if they were function calls.

;;; Code:

(require 'cl-lib)
(require 'eprof)
(require 'eprof-import)

(defun eprof-chrome--number (value)
  "Return VALUE, which can be a number in a string, as a number, or nil."
  (cond ((numberp value) value)
        ((stringp value) (string-to-number value))))

;;; CPU and heap profiles

(defun eprof-chrome--function (builder frame)
  "Return the id in BUILDER of the function of FRAME, or nil for none.
FRAME is a call frame of V8."
  (let* ((name (or (alist-get 'functionName frame) ""))
         (url (or (alist-get 'url frame) ""))
         (line (alist-get 'lineNumber frame)))
    (unless (member name '("(root)" "(idle)"))
      (eprof-import--add-function
       builder
       (if (equal name "") "(anonymous)" name)
       (cond ((equal url "") nil)
             ((string-prefix-p "node:" url) "node")
             ;; The package it is from.
             ((string-match ".*/node_modules/\\(\\(?:@[^/]+/\\)?[^/]+\\)/" url)
              (match-string 1 url))
             (t (file-name-nondirectory
                 (replace-regexp-in-string "[?#].*" "" url))))
       (and (not (equal url "")) url)
       ;; It counts from 0.
       (and (integerp line) (>= line 0) (not (equal url "")) (1+ line))
       (cond ((equal name "(garbage collector)") :gc)
             ((equal name "(program)") :foreign)
             ;; Built in functions, such as `push', have no place.
             ((and (equal url "") (not (equal name ""))) :foreign)
             (t :code))))))

(defun eprof-chrome--flatten (head)
  "Return the nodes of the tree HEAD, as in the current format.
Old CPU profiles, and heap profiles, have trees of nodes.  Those without
ids get them."
  (let ((todo (list (cons head nil))) (nodes '()) (count 0))
    (while todo
      (pcase-let* ((`(,node . ,parent) (pop todo))
                   (id (or (alist-get 'id node) (cl-decf count))))
        (push `((id . ,id) (parent . ,parent)
                (callFrame . ,(or (alist-get 'callFrame node) node))
                (selfSize . ,(alist-get 'selfSize node)))
              nodes)
        (cl-loop for child across (or (alist-get 'children node) [])
                 do (push (cons child id) todo))))
    (nreverse nodes)))

(defun eprof-chrome--stacks (builder nodes)
  "Return a function from ids of NODES to stacks of BUILDER.
NODES is a sequence, and the stack of the root and of idle time is nil."
  (let ((table (make-hash-table)) (parents (make-hash-table))
        (stacks (make-hash-table)))
    (seq-doseq (node nodes)
      (let ((id (alist-get 'id node)))
        (puthash id node table)
        (when (alist-get 'parent node)
          (puthash id (alist-get 'parent node) parents))
        (seq-doseq (child (alist-get 'children node))
          (puthash child id parents))))
    (lambda (id)
      (let ((todo '()) (next id))
        (while (and next (gethash next table)
                    (eq (gethash next stacks :none) :none)
                    (not (memq next todo)))
          (push next todo)
          (setq next (gethash next parents)))
        (dolist (id todo)
          (let ((prefix (gethash (gethash id parents) stacks))
                (function (eprof-chrome--function
                           builder (alist-get 'callFrame (gethash id table)))))
            (puthash id (if function
                            (eprof-import--add-stack builder prefix function)
                          prefix)
                     stacks)))
        (gethash id stacks)))))

(defun eprof-chrome--cpu-samples (builder profile)
  "Return the samples of PROFILE, a CPU profile of V8, and its interval.
The samples are (STACK TIME 1), with stacks of BUILDER.  The interval is
in microseconds."
  (let* ((stacks (eprof-chrome--stacks builder (alist-get 'nodes profile)))
         (now (or (alist-get 'startTime profile) 0))
         (latest now)
         (deltas (alist-get 'timeDeltas profile))
         (times (alist-get 'timestamps profile))
         (gaps '()) (samples '()))
    (cl-loop for id across (or (alist-get 'samples profile) [])
             for i from 0
             for stack = (funcall stacks id)
             do (setq now (or (eprof-import--ref times i)
                              (+ now (or (eprof-import--ref deltas i) 0))))
             ;; Some deltas are negative.
             (when (> i 0) (push (max 0 (- now latest)) gaps))
             (setq latest (max latest now))
             (when stack (push (list stack latest 1) samples)))
    (list (nreverse samples)
          (and gaps (nth (/ (length gaps) 2) (sort gaps #'<))))))

(defun eprof-chrome--cpu-data (threads markers start)
  "Return the properties of CPU profiles for `eprof-parse-profile'.
THREADS is an alist of names and lists of CPU profiles of V8.  MARKERS is
a list of markers, which have times like those of the samples.  START is
when the program began by the same clock, in milliseconds since 1970, or
nil."
  (let* ((builder (eprof-import--make-builder))
         (intervals '())
         (samples (cl-loop
                   for (_ . profiles) in threads
                   collect (cl-stable-sort
                            (cl-loop for profile in profiles
                                     for (samples interval)
                                     = (eprof-chrome--cpu-samples
                                        builder profile)
                                     when interval do (push interval intervals)
                                     nconc samples)
                            #'< :key #'cadr)))
         (first (or (cl-loop for samples in samples
                             when samples minimize (cadr (car samples)))
                    0))
         (profiles (cl-loop for (_ . profiles) in threads append profiles))
         ;; Old profiles, with timestamps, have these in seconds.
         (timed (cl-loop for profile in profiles
                         always (and (alist-get 'startTime profile)
                                     (null (alist-get 'timestamps profile)))))
         (base (if timed
                   (cl-loop for profile in profiles
                            minimize (alist-get 'startTime profile) into start
                            finally return (min start first))
                 first))
         (end (and timed
                   (cl-loop for profile in profiles
                            for end = (alist-get 'endTime profile)
                            when end maximize end))))
    (dolist (thread samples)
      (dolist (sample thread) (cl-decf (nth 1 sample) base)))
    (append
     (list :source :chrome
           :chrome-base base
           :mode :cpu
           :profiling-start 0
           :profiling-end (and end (round (- end base)))
           :interval (let ((interval (car (sort intervals #'<))))
                       (and interval (> interval 0) (/ interval 1000000.0)))
           :start-time (and start (round (+ start (/ base 1000.0))))
           :group-label "file"
           :threads (eprof-import--unique-names (mapcar #'car threads))
           :records-markers (and markers t)
           :markers (eprof-chrome--rebase markers base))
     (eprof-import--samples samples t)
     (eprof-import--tables builder))))

(defun eprof-chrome--heap-data (json)
  "Return JSON, a sampling heap profile, for `eprof-parse-profile'."
  (let* ((builder (eprof-import--make-builder))
         (nodes (eprof-chrome--flatten (alist-get 'head json)))
         (stacks (eprof-chrome--stacks builder nodes)))
    (append
     (list :source :chrome :mode :alloc :unit 'bytes :group-label "file"
           :threads '("heap"))
     (eprof-import--samples
      (list (cl-loop for node in nodes
                     for stack = (funcall stacks (alist-get 'id node))
                     for size = (round (or (alist-get 'selfSize node) 0))
                     when (and stack (> size 0))
                     collect (list stack nil size)))
      nil)
     (eprof-import--tables builder))))

;;; Traces
;;
;; The events of a thread are lists (NAME START END EVENT), in
;; microseconds, with END nil for those that had not ended.

(defun eprof-chrome--thread-key (event)
  "Return what identifies the thread of EVENT."
  (format "%s:%s" (alist-get 'pid event) (alist-get 'tid event)))

(defun eprof-chrome--thread-names (events)
  "Return a function from the keys of the threads of EVENTS to names.
With a second argument, non-nil, it returns what is known of the thread
instead, as `eprof-parse-profile' takes it.  As in the Firefox Profiler,
the main threads of processes are those whose names begin with Cr and
end with Main, and those whose id is that of their process."
  (let ((threads (make-hash-table :test 'equal))
        (processes (make-hash-table :test 'equal))
        (pids (make-hash-table :test 'equal)))
    (cl-loop for event across events
             for name = (alist-get 'name (alist-get 'args event))
             for pid = (format "%s" (alist-get 'pid event))
             do (if (equal (alist-get 'ph event) "M")
                    (when (and (stringp name) (not (equal name "")))
                      (pcase (alist-get 'name event)
                        ("thread_name" (puthash (eprof-chrome--thread-key event)
                                                name threads))
                        ("process_name" (puthash pid name processes))))
                  (puthash pid t pids)))
    (lambda (key &optional info)
      (let* ((pid (car (split-string key ":")))
             (tid (substring key (1+ (length pid))))
             (thread (gethash key threads))
             (process (gethash pid processes)))
        (cond (info
               (append (and (not (member pid '("" "nil"))) (list :pid pid))
                       (and process (list :process process))
                       (and (not (member tid '("" "nil")))
                            (list :tid (if (string-match-p "\\`[0-9]+\\'" tid)
                                           (string-to-number tid)
                                         tid)))
                       (and (or (and thread
                                     (string-prefix-p "Cr" thread)
                                     (string-suffix-p "Main" thread))
                                (and (not (member pid '("" "nil" "0")))
                                     (equal pid tid)))
                            (list :main t))
                       (and thread (list :name thread))))
              ((and thread (> (hash-table-count pids) 1))
               (format "%s (%s)" thread
                       (if process (format "%s %s" process pid) pid)))
              (thread)
              (process (format "%s %s" process key))
              (t (format "thread %s" key)))))))

(defun eprof-chrome--spans (events)
  "Return the spans and other events of EVENTS, a list of one thread's.
EVENTS are in order of time.  The result is a cons of two lists: those
that nest, as function calls, and the others."
  (let* ((open '()) (asyncs (make-hash-table :test 'equal))
         (spans '()) (others '()) (last 0))
    (dolist (event events)
      (let* ((name (format "%s" (or (alist-get 'name event) "?")))
             (start (eprof-chrome--number (alist-get 'ts event)))
             (async (list name (alist-get 'cat event) (alist-get 'id event)))
             (duration (eprof-chrome--number (alist-get 'dur event)))
             (this (list name start nil event)))
        (setq last (max last (+ start (or duration 0))))
        (pcase (alist-get 'ph event)
          ("X" (setf (nth 2 this) (+ start (max 0 (or duration 0))))
           (push this spans))
          ("B" (push this open) (push this spans))
          ("E" (let ((begun (if (alist-get 'name event)
                                (cl-find name open :key #'car :test #'equal)
                              (car open))))
                 (when begun
                   (setf (nth 2 begun) start
                         ;; It can have more to say at its end.
                         (nth 3 begun)
                         (cons (cons 'end-args (alist-get 'args event))
                               (nth 3 begun)))
                   (setq open (delq begun open)))))
          ((or "b" "S")
           (push this (gethash async asyncs))
           (push this others))
          ((or "e" "F")
           (let ((begun (pop (gethash async asyncs))))
             (when begun (setf (nth 2 begun) start))))
          ((or "i" "I" "R" "n")
           ;; Those of counters are counters.
           (unless (equal name "UpdateCounters")
             (setf (nth 2 this) start)
             (push this others))))))
    ;; What didn't end lasted until the end.
    (dolist (span open) (setf (nth 2 span) last))
    (cons (nreverse spans) (nreverse others))))

(defun eprof-chrome--slices (builder spans)
  "Return SPANS, of one thread, as slices of stacks of BUILDER.
They are as for `eprof-import--sample-slices'."
  (let ((open '())                      ; as (END . STACK), innermost first
        (now 0) (slices '()))
    (cl-flet* ((advance (time)
                 (when (> time now)
                   (push (list (cdar open) now time) slices)
                   (setq now time)))
               (close-until (time)
                 (while (and open (<= (caar open) time))
                   (advance (caar open))
                   (pop open))))
      (pcase-dolist (`(,name ,start ,end ,event)
                     (cl-stable-sort
                      (copy-sequence spans)
                      (lambda (a b)
                        (or (< (nth 1 a) (nth 1 b))
                            (and (= (nth 1 a) (nth 1 b))
                                 ;; The longest is the outermost.
                                 (> (nth 2 a) (nth 2 b)))))))
        (close-until start)
        (advance start)
        (let* ((args (alist-get 'args event))
               (url (alist-get 'url args))
               (line (alist-get 'line args))
               (file (and (stringp url) (not (equal url "")) url)))
          (push (cons (if open (min end (caar open)) end)
                      (eprof-import--add-stack
                       builder (cdar open)
                       (eprof-import--add-function
                        builder name
                        (let ((category (alist-get 'cat event)))
                          (and (stringp category) (not (equal category ""))
                               category))
                        file (and file (integerp line) line) :code)))
                open)))
      (close-until most-positive-fixnum))
    (nreverse slices)))

(defun eprof-chrome--details (event)
  "Return a description of EVENT, or nil."
  (let* ((args (alist-get 'args event))
         (data (alist-get 'data args))
         (before (alist-get 'usedHeapSizeBefore args))
         (after (alist-get 'usedHeapSizeAfter (alist-get 'end-args event))))
    (if (and (numberp before) (numberp after))
        (format "%s → %s" (eprof--format-bytes before)
                (eprof--format-bytes after))
      (cl-loop for source in (list data args)
               thereis (and (consp source)
                            (cl-loop for key in '(type functionName url name
                                                       message detail)
                                     for text = (alist-get key source)
                                     thereis (and (stringp text)
                                                  (not (equal text ""))
                                                  text)))))))

(defun eprof-chrome--markers (events thread only)
  "Return the spans and other events in EVENTS of THREAD, as markers.
ONLY is non-nil if no other thread is shown.  Garbage collections are then
pauses of the whole profile."
  (pcase-let ((`(,spans . ,others) (eprof-chrome--spans events)))
    (cl-loop
     for (name start end event) in (nconc spans others)
     collect
     (let ((args (alist-get 'args event)))
       (if (and only (member name '("MinorGC" "MajorGC")))
           (list :gc nil "GC" start end
                 (let ((before (alist-get 'usedHeapSizeBefore args))
                       (after (alist-get 'usedHeapSizeAfter
                                         (alist-get 'end-args event))))
                   (append (list :generation (if (equal name "MinorGC") 0 1))
                           (and (numberp before) (numberp after)
                                (list :usage-before before
                                      :usage-after after)))))
         (let ((details (eprof-chrome--details event)))
           (list :user thread name start end
                 (and details (list :details details)))))))))

(defun eprof-chrome--rebase (markers base)
  "Return MARKERS in order, with times in whole microseconds since BASE."
  (cl-stable-sort
   (cl-loop for (kind thread name start end data) in markers
            collect (list kind thread name (max 0 (round (- start base)))
                          (and end (max 0 (round (- end base))))
                          data))
   #'< :key #'eprof-marker-start))

(defun eprof-chrome--trace-profiles (events)
  "Return the CPU profiles in EVENTS, an alist from thread keys to lists.
EVENTS is a vector."
  (let ((profiles (make-hash-table :test 'equal)) (order '()))
    ;; Each is (THREAD START NODES SAMPLES DELTAS), the last three being
    ;; lists of vectors, reversed.
    (cl-flet ((add (event thread)
                (let* ((data (alist-get 'data (alist-get 'args event)))
                       (profile (alist-get 'cpuProfile data))
                       (id (if (alist-get 'id event)
                               (format "%s/%s" (alist-get 'pid event)
                                       (alist-get 'id event))
                             (eprof-chrome--thread-key event)))
                       (entry (or (gethash id profiles)
                                  (let ((new (list nil nil nil nil nil)))
                                    (push new order)
                                    (puthash id new profiles)))))
                  (when thread (setf (nth 0 entry) thread))
                  (let ((start (or (alist-get 'startTime data)
                                   (alist-get 'startTime profile))))
                    (when start (setf (nth 1 entry) start)))
                  (push (alist-get 'nodes profile) (nth 2 entry))
                  (push (alist-get 'samples profile) (nth 3 entry))
                  (push (or (alist-get 'timeDeltas data)
                            (alist-get 'timeDeltas profile))
                        (nth 4 entry)))))
      (cl-loop for event across events
               do (pcase (alist-get 'name event)
                    ((or "Profile" "CpuProfile")
                     (add event (eprof-chrome--thread-key event)))
                    ;; These may come from the thread of the profiler.
                    ("ProfileChunk" (add event nil)))))
    (let ((threads '()))
      (pcase-dolist (`(,thread ,start ,nodes ,samples ,deltas)
                     (nreverse order))
        (when (and thread (cl-some #'cl-plusp (mapcar #'length samples)))
          (push `((startTime . ,start)
                  (nodes . ,(apply #'vconcat (reverse nodes)))
                  (samples . ,(apply #'vconcat (reverse samples)))
                  (timeDeltas . ,(apply #'vconcat (reverse deltas))))
                (alist-get thread threads nil nil #'equal))))
      (mapcar (lambda (thread) (cons (car thread) (nreverse (cdr thread))))
              (nreverse threads)))))

(defun eprof-chrome--by-thread (events)
  "Return the EVENTS with a time, an alist from thread keys, in order."
  (let ((table (make-hash-table :test 'equal)) (keys '()))
    (cl-loop for event across events
             for key = (eprof-chrome--thread-key event)
             when (and (alist-get 'ts event)
                       (not (equal (alist-get 'ph event) "M"))
                       (not (member (alist-get 'name event)
                                    '("Profile" "ProfileChunk" "CpuProfile"))))
             do (unless (gethash key table) (push key keys))
             (push event (gethash key table)))
    (mapcar (lambda (key)
              (cons key (cl-stable-sort
                         (nreverse (gethash key table)) #'<
                         :key (lambda (event)
                                (eprof-chrome--number
                                 (alist-get 'ts event))))))
            (nreverse keys))))

(defun eprof-chrome--frame-function (builder frame)
  "Return the id in BUILDER of the function of FRAME, of a trace's samples.
Some have its place at the end of its name, as in \"f(a.js:1:2)\"."
  (let* ((name (or (alist-get 'name frame) "?"))
         (place (string-match "\\`\\([^(]+\\)(\\(.+\\):\\([0-9]+\\):[0-9]+)\\'"
                              name))
         (file (and place (match-string 2 name)))
         (line (and place (string-to-number (match-string 3 name)))))
    (eprof-import--add-function
     builder (if place (match-string 1 name) name)
     (alist-get 'category frame) file line
     (if (string-prefix-p "[GC " name) :gc :code))))

(defun eprof-chrome--trace-samples (json names)
  "Return the profile of the samples of JSON, a trace that has its own.
NAMES returns the name of a thread from its key."
  (let* ((builder (eprof-import--make-builder))
         (frames (alist-get 'stackFrames json))
         (threads '()) (stacks (make-hash-table :test 'equal)))
    (cl-labels ((stack (id)
                  (let ((key (format "%s" id)))
                    (or (gethash key stacks)
                        (let* ((frame (alist-get (intern key) frames))
                               (parent (alist-get 'parent frame)))
                          (and frame
                               (puthash key
                                        (eprof-import--add-stack
                                         builder (and parent (stack parent))
                                         (eprof-chrome--frame-function
                                          builder frame))
                                        stacks)))))))
      (cl-loop for sample across (alist-get 'samples json)
               for stack = (stack (alist-get 'sf sample))
               for weight = (eprof-chrome--number (alist-get 'weight sample))
               when stack
               do (push (list stack
                              (round (or (eprof-chrome--number
                                          (alist-get 'ts sample))
                                         0))
                              (max 1 (round (or weight 1))))
                        (alist-get (eprof-chrome--thread-key sample) threads
                                   nil nil #'equal))))
    (let* ((samples (mapcar (lambda (thread)
                              (cl-stable-sort (reverse (cdr thread)) #'<
                                              :key #'cadr))
                            threads))
           (base (or (cl-loop for samples in samples
                              minimize (cadr (car samples)))
                     0)))
      (dolist (thread samples)
        (dolist (sample thread) (cl-decf (nth 1 sample) base)))
      (append
       (list :source :chrome :mode :samples :group-label "category"
             :chrome-base base
             :threads (eprof-import--unique-names
                       (mapcar (lambda (thread) (funcall names (car thread)))
                               threads))
             :thread-info (mapcar (lambda (thread)
                                    (funcall names (car thread) t))
                                  threads))
       (eprof-import--samples samples t)
       (eprof-import--tables builder)))))

(defun eprof-chrome--trace-spans (events names)
  "Return the profile of the EVENTS that have a duration.
EVENTS is an alist from thread keys.  NAMES returns the name of a thread
from its key."
  (let* ((builder (eprof-import--make-builder))
         (base (or (cl-loop for (_ . events) in events
                            minimize (eprof-chrome--number
                                      (alist-get 'ts (car events))))
                   0))
         (markers '()) (index 0) (infos '())
         (threads
          (cl-loop
           for (key . events) in events
           for (spans . others) = (eprof-chrome--spans events)
           ;; Threads without any have nothing to show.
           when spans
           do (cl-loop for (name start end event) in others
                       for details = (eprof-chrome--details event)
                       do (push (list :user index name start end
                                      (and details (list :details details)))
                                markers))
           (cl-incf index)
           (push (funcall names key t) infos)
           and collect
           (cons (funcall names key)
                 (cl-loop for (stack start end) in (eprof-chrome--slices
                                                    builder spans)
                          when stack
                          collect (list stack (- start base) (- end base))))))
         (interval
          (eprof-import--interval
           (or (cl-loop for (_ . slices) in threads
                        maximize (cl-loop for (nil start end) in slices
                                          sum (- end start)))
               0))))
    (append
     (list :source :chrome :mode :time
           :chrome-base base
           :interval (/ interval 1000000.0)
           :group-label "category"
           :threads (eprof-import--unique-names (mapcar #'car threads))
           :thread-info (nreverse infos)
           :records-markers t
           :markers (eprof-chrome--rebase (nreverse markers) base))
     (eprof-import--samples
      (mapcar (lambda (thread)
                (eprof-import--sample-slices (cdr thread) interval))
              threads)
      t)
     (eprof-import--tables builder))))

(defconst eprof-chrome--update-counters
  '((jsHeapSizeUsed "JS heap" :bytes) (documents "Documents" :number)
    (nodes "Nodes" :number) (jsEventListeners "Listeners" :number))
  "The counters of UpdateCounters events, which Chrome's developer tools
show: (KEY NAME UNIT).")

(defun eprof-chrome--counters (events base infos)
  "Return the counters of EVENTS, for `eprof-parse-profile'.
They are the values of counter events, whose phase is C, and those of
UpdateCounters events, which Chrome's developer tools show.  BASE is
when the profile's time starts, in microseconds, and INFOS what is known
of its threads, as `eprof-parse-profile' takes it: a counter is of the
main thread of its process, or of another of its threads."
  (let ((series (make-hash-table :test 'equal)) (order '())
        (keys (make-hash-table :test 'equal)))
    (cl-flet ((add (pid name key unit value ts)
                (let ((id (list pid name key)))
                  (unless (gethash id series)
                    (push id order)
                    (puthash id (list unit) series))
                  (push (cons ts value) (cdr (gethash id series))))))
      (cl-loop
       for event across events
       for name = (alist-get 'name event)
       for args = (alist-get 'args event)
       for ts = (eprof-chrome--number (alist-get 'ts event))
       for pid = (format "%s" (alist-get 'pid event))
       when ts
       do (cond ((and (equal (alist-get 'ph event) "C") (stringp name)
                      (consp args))
                 (pcase-dolist (`(,key . ,value) args)
                   (when (numberp value)
                     (puthash (cons pid name)
                              (cl-adjoin key (gethash (cons pid name) keys))
                              keys)
                     (add pid name key :number value ts))))
                ((equal name "UpdateCounters")
                 (pcase-dolist (`(,key ,label ,unit)
                                eprof-chrome--update-counters)
                   (let ((value (alist-get key (alist-get 'data args))))
                     (when (numberp value)
                       (add pid label nil unit value ts))))))))
    (cl-loop
     for (pid name key) in (nreverse order)
     for (unit . samples) = (gethash (list pid name key) series)
     for sorted = (cl-stable-sort (nreverse samples) #'< :key #'car)
     for previous = 0
     collect
     (list :name (if (and key (cdr (gethash (cons pid name) keys)))
                     (format "%s %s" name key)
                   name)
           :kind :accumulated
           :unit unit
           :thread (or (cl-position-if (lambda (info)
                                         (and (equal (plist-get info :pid) pid)
                                              (plist-get info :main)))
                                       infos)
                       (cl-position pid infos
                                    :key (lambda (info) (plist-get info :pid))
                                    :test #'equal))
           :times (mapcar (lambda (sample) (round (- (car sample) base)))
                          sorted)
           ;; The values are levels, and counts what changed.
           :counts (mapcar (lambda (sample)
                             (prog1 (- (cdr sample) previous)
                               (setq previous (cdr sample))))
                           sorted)))))

(defun eprof-chrome--trace-data (events json)
  "Return EVENTS, those of a trace, for `eprof-parse-profile'.
JSON is the object that they are in, or nil."
  (let ((data (eprof-chrome--trace-sources events json)))
    (append (list :counters (eprof-chrome--counters
                             events (or (plist-get data :chrome-base) 0)
                             (plist-get data :thread-info)))
            data)))

(defun eprof-chrome--trace-sources (events json)
  "Return EVENTS, those of a trace, for `eprof-parse-profile', but counters.
JSON is the object that they are in, or nil."
  (let* ((profiles (eprof-chrome--trace-profiles events))
         (names (eprof-chrome--thread-names events)))
    (cond (profiles
           (let ((by-thread (eprof-chrome--by-thread events)))
             (append
              (list :thread-info (cl-loop for (key) in profiles
                                          collect (funcall names key t)))
              (eprof-chrome--cpu-data
              (cl-loop for (key . profiles) in profiles
                       collect (cons (funcall names key) profiles))
              (cl-loop for (key) in profiles
                       for thread from 0
                       nconc (eprof-chrome--markers
                              (cdr (assoc key by-thread)) thread
                              (null (cdr profiles))))
              nil))))
          ((and (< 0 (length (alist-get 'samples json)))
                (alist-get 'stackFrames json))
           (eprof-chrome--trace-samples json names))
          (t (eprof-chrome--trace-spans (eprof-chrome--by-thread events)
                                        names)))))

;;;###autoload
(defun eprof-chrome-read-file (_file)
  "Read a profile or trace of Chrome or Node.js in the current buffer.
Return nil if it is something else: see `eprof-file-readers'."
  (let* ((json (eprof-import--json))
         (object (and (consp json) json))
         (events (if (vectorp json) json (alist-get 'traceEvents object)))
         (data
          (cond ((and (vectorp events) (< 0 (length events))
                      (consp (aref events 0)) (assq 'ph (aref events 0)))
                 (eprof-chrome--trace-data events object))
                ((and (vectorp (alist-get 'nodes object))
                      (vectorp (alist-get 'samples object)))
                 (eprof-chrome--cpu-data (list (list "JavaScript" object))
                                         nil nil))
                ((consp (alist-get 'head object))
                 (if (vectorp (alist-get 'timestamps object))
                     (eprof-chrome--cpu-data
                      `(("JavaScript"
                         ((nodes . ,(eprof-chrome--flatten
                                     (alist-get 'head object)))
                          ,@object)))
                      nil nil)
                   (eprof-chrome--heap-data object))))))
    (and data (eprof-parse-profile data))))

(provide 'eprof-chrome)

;;; eprof-chrome.el ends here
