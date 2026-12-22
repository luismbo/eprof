;;; eprof-firefox.el --- Read profiles of the Firefox Profiler  -*- lexical-binding: t; -*-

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

;; Reads the profiles that the Firefox Profiler saves, for
;; `eprof-find-file': those of Firefox, of programs such as samply that
;; write its format, and of others that it imported.  eprof.el writes it.
;;
;; This is its "processed" format, described in its repository,
;; <https://github.com/firefox-devtools/profiler>, in
;; docs-developer/CHANGELOG-formats.md and src/types/profile.ts.  Files
;; stay in the version that wrote them, so this reads all versions, up to
;; 79, by looking at which columns the tables have:
;;
;; - Each thread had its own tables and strings.  Strings (version 56),
;;   then the others (60) moved to a shared place.
;; - In the stack table, prefixes became relative, with 0 for none (66).
;; - In the frame and function tables, null became a number without
;;   meaning, with a column of flags that tells (71, 75).
;; - Functions had file names, and now indices of a table of sources (58).
;; - Samples can have the time since the previous one instead (50).
;; - Markers had only one time (before 29), and now a start and an end.
;;
;; Not read: allocations, screenshots, and the original places
;; of code with source maps.
;;
;; The format that Firefox itself writes, "Gecko profiles", is another.

;;; Code:

(require 'cl-lib)
(require 'eprof)
(require 'eprof-import)

(defconst eprof-firefox--version 79
  "The last version of the format that this was written for.")

;;; Tables

(defun eprof-firefox--flagged (table name flag)
  "Return the column NAME of TABLE, with nil where it has no value.
If TABLE has a column of flags, those without FLAG have none."
  (let ((column (alist-get name table)) (flags (alist-get 'flags table)))
    (if (and flags column)
        (cl-map 'vector (lambda (value flags)
                          (and (/= 0 (logand flags flag)) value))
                column flags)
      column)))

(defun eprof-firefox--times (table base)
  "Return the times of TABLE, of samples, in microseconds since BASE.
BASE is in milliseconds."
  (let ((times (alist-get 'time table)) (deltas (alist-get 'timeDeltas table)))
    (cond (times (cl-map 'vector (lambda (time)
                                   (and time (round (* 1000 (- time base)))))
                         times))
          (deltas (let ((time (- base)))
                    (cl-map 'vector (lambda (delta)
                                      (setq time (+ time (or delta 0)))
                                      (round (* 1000 time)))
                            deltas))))))

;;; Functions

(cl-defstruct (eprof-firefox--builder
               (:include eprof-import--builder)
               (:constructor eprof-firefox--make-builder)
               (:copier nil))
  "What is known so far of the profile being read.
KINDS is a vector of the kinds of functions by category, or nil if the
profile was not made by eprof, and SCRIPTS is non-nil if it has functions
in JavaScript."
  kinds scripts)

(defun eprof-firefox--kinds (meta)
  "Return the kinds of functions of the categories in META, or nil.
They are known if eprof wrote the profile."
  (let ((kinds (cl-map 'vector
                       (lambda (category)
                         (car (cl-find (alist-get 'name category)
                                       eprof--firefox-categories
                                       :key #'cadr :test #'equal)))
                       (alist-get 'categories meta))))
    (and (cl-find :lisp kinds) (cl-find :assembly kinds)
         (not (cl-find nil kinds))
         kinds)))

(defun eprof-firefox--kind (builder name script category category-name)
  "Return the kind of function NAME, for BUILDER.
SCRIPT is non-nil if it is in JavaScript."
  (cond ((eprof-firefox--builder-kinds builder)
         (or (eprof-import--ref (eprof-firefox--builder-kinds builder)
                                 category)
             :unknown))
        (script :code)
        ((string-match-p "\\`0x[0-9a-f]+\\'" name) :unknown)
        ((equal category-name "Kernel") :foreign)
        ;; Set apart what runs the scripts.
        ((eprof-firefox--builder-scripts builder) :foreign)
        (t :code)))

(defun eprof-firefox--stack-mapper (builder tables strings meta)
  "Return a function from indices in the stack table of TABLES to stack ids.
TABLES is an alist with the tables, STRINGS the strings they refer to, and
META the profile's.  The stacks go to BUILDER as they are asked for."
  (let* ((stack-table (alist-get 'stackTable tables))
         (frame-table (alist-get 'frameTable tables))
         (func-table (alist-get 'funcTable tables))
         (resources (alist-get 'name (alist-get 'resourceTable tables)))
         (sources (alist-get 'filename (alist-get 'sources tables)))
         (stack-frames (alist-get 'frame stack-table))
         (prefixes (alist-get 'prefix stack-table))
         (offsets (alist-get 'prefixOffset stack-table))
         (frame-funcs (alist-get 'func frame-table))
         (categories (eprof-firefox--flagged frame-table 'category 4))
         (names (alist-get 'name func-table))
         (func-flags (alist-get 'flags func-table))
         (scripts (if func-flags
                      (cl-map 'vector (lambda (flags) (/= 0 (logand flags 1)))
                              func-flags)
                    (alist-get 'isJS func-table)))
         (func-resources (eprof-firefox--flagged func-table 'resource 4))
         (func-sources (eprof-firefox--flagged func-table 'source 8))
         (files (alist-get 'fileName func-table))
         (lines (eprof-firefox--flagged func-table 'lineNumber 16))
         (category-names (cl-map 'vector (lambda (category)
                                           (alist-get 'name category))
                                 (alist-get 'categories meta)))
         (functions (make-vector (length names) nil))
         (stacks (make-vector (length stack-frames) nil)))
    (when (cl-find-if #'identity scripts)
      (setf (eprof-firefox--builder-scripts builder) t))
    (cl-labels
        ((prefix (stack)
           (if offsets
               (let ((offset (aref offsets stack)))
                 (and (> offset 0) (- stack offset)))
             (aref prefixes stack)))
         (function-id (frame)
           (let ((func (aref frame-funcs frame)))
             (or (aref functions func)
                 (let ((name (or (eprof-import--ref strings (aref names func))
                                 "[unknown]"))
                       (category (eprof-import--ref categories frame))
                       (file (eprof-import--ref
                              strings
                              (if func-sources
                                  (eprof-import--ref
                                   sources (aref func-sources func))
                                (eprof-import--ref files func)))))
                   (aset functions func
                         (eprof-import--add-function
                          builder name
                          (eprof-import--ref
                           strings (eprof-import--ref
                                    resources
                                    (eprof-import--ref func-resources func)))
                          (and (not (equal file "")) file)
                          (eprof-import--ref lines func)
                          (eprof-firefox--kind
                           builder name (eprof-import--ref scripts func)
                           category
                           (eprof-import--ref category-names category))))))))
         (new-id (stack)
           (eprof-import--add-stack
            builder
            (let ((prefix (prefix stack)))
              (and prefix (aref stacks prefix)))
            (function-id (aref stack-frames stack)))))
      (lambda (stack)
        (let ((todo '()) (next stack))
          ;; Its callers come first.
          (while (and next (null (aref stacks next)))
            (push next todo)
            (setq next (prefix next)))
          (dolist (stack todo)
            (aset stacks stack (new-id stack)))
          (aref stacks stack))))))

;;; Markers

(defun eprof-firefox--field-text (value format strings)
  "Return VALUE of a marker's field, of FORMAT, as text.
STRINGS are those that some formats refer to."
  (cond ((and (integerp value)
              (member format '("unique-string" "flow-id"
                               "terminating-flow-id")))
         (or (eprof-import--ref strings value) ""))
        ((and (numberp value) (equal format "bytes"))
         (eprof--format-bytes value))
        ((and (numberp value) (member format '("duration" "time" "milliseconds")))
         (eprof--format-time (* 1000.0 value)))
        ((stringp value) value)
        ((numberp value) (number-to-string value))
        (t "")))

(defun eprof-firefox--marker-details (name data schemas strings)
  "Return a description of the marker NAME with DATA, or nil.
SCHEMAS maps types of markers to their schemas, and STRINGS are those that
DATA refers to."
  (let* ((schema (gethash (alist-get 'type data) schemas))
         (label (or (alist-get 'tableLabel schema)
                    (alist-get 'chartLabel schema)))
         (text
          (if (stringp label)
              (replace-regexp-in-string
               "{marker\\.\\([^}]*\\)}"
               (lambda (match)
                 (let ((path (substring match 8 -1)))
                   (save-match-data
                     (cond
                      ((equal path "name") name)
                      ((string-prefix-p "data." path)
                       (let* ((key (substring path 5))
                              (field (cl-find
                                      key (or (alist-get 'fields schema)
                                              (alist-get 'data schema))
                                      :key (lambda (f) (alist-get 'key f))
                                      :test #'equal)))
                         (eprof-firefox--field-text
                          (alist-get (intern key) data)
                          (alist-get 'format field) strings)))
                      (t "")))))
               label t t)
            ;; A Text marker, from before they had schemas.
            (let ((text (alist-get 'name data)))
              (and (stringp text) text)))))
    (when text
      ;; The views show the name beside it.
      (setq text (string-trim
                  (replace-regexp-in-string
                   "[\n\t ]+" " "
                   (if (string-match (concat "\\`" (regexp-quote name)
                                             "\\(?: [-—] \\|: \\|\\'\\)")
                                     text)
                       (substring text (match-end 0))
                     text))))
      (and (not (equal text "")) text))))

(defun eprof-firefox--first-marker (table)
  "Return when the first of the markers of TABLE began, or nil."
  (let ((phases (alist-get 'phase table))
        (datas (alist-get 'data table)))
    (cl-loop for time across (or (alist-get 'startTime table)
                                 (alist-get 'time table)
                                 [])
             for i from 0
             for start = (or (and (null phases)
                                  (alist-get 'startTime
                                             (eprof-import--ref datas i)))
                             time)
             ;; Those of phase 3 only have an end.
             when (and start (not (eql (eprof-import--ref phases i) 3)))
             minimize start)))

(defun eprof-firefox--markers (table thread base strings schemas own)
  "Return the markers of TABLE, of THREAD, for `eprof-parse-profile'.
BASE is the time that times are relative to, and STRINGS and SCHEMAS as
for `eprof-firefox--marker-details'.  OWN is non-nil if eprof wrote the
profile: GCs then stopped every thread."
  (let* ((names (alist-get 'name table))
         (datas (alist-get 'data table))
         (phases (alist-get 'phase table))
         (starts (or (alist-get 'startTime table) (alist-get 'time table)))
         (ends (alist-get 'endTime table))
         (open (make-hash-table :test 'equal))
         (markers '()))
    (cl-flet ((time (ms) (and ms (max 0 (round (* 1000 (- ms base)))))))
      (dotimes (i (length names))
        (let* ((data (eprof-import--ref datas i))
               (name (or (eprof-import--ref strings (aref names i)) "?"))
               ;; Before version 29, only data could have an end.
               (phase (cond (phases (aref phases i))
                            ((alist-get 'endTime data) 1)
                            (t 0)))
               (start (time (or (and (null phases) (alist-get 'startTime data))
                                (eprof-import--ref starts i))))
               (end (time (if phases
                              (eprof-import--ref ends i)
                            (alist-get 'endTime data))))
               (type (alist-get 'type data))
               (gc (and own (equal type "GC")))
               (label (if (and (equal type "UserTiming")
                               (stringp (alist-get 'name data)))
                          (alist-get 'name data)
                        name)))
          (if (eql phase 3)
              ;; The end of one that began before, maybe before profiling.
              (let ((begun (pop (gethash name open))))
                (if begun
                    (setf (eprof-marker-end begun)
                          (max end (eprof-marker-start begun)))
                  (push (list :user thread label 0 end nil) markers)))
            (let ((marker
                   (list (if gc :gc :user)
                         (and (not gc) thread)
                         label start
                         (cl-case phase
                           (1 (max start (or end start)))
                           (2 nil)
                           (t start))
                         (if gc
                             (let ((details (alist-get 'details data)))
                               (append
                                (and (alist-get 'before data)
                                     (list :usage-before
                                           (alist-get 'before data)
                                           :usage-after
                                           (alist-get 'after data)))
                                (and (stringp details)
                                     (string-match "generation \\([0-9]+\\)"
                                                   details)
                                     (list :generation
                                           (string-to-number
                                            (match-string 1 details))))))
                           (let ((details (eprof-firefox--marker-details
                                           label data schemas strings)))
                             (and details (list :details details)))))))
              (when (eql phase 2) (push marker (gethash name open)))
              (push marker markers))))))
    markers))

;;; Counters

(defun eprof-firefox--counter-display (counter)
  "Return how to show COUNTER: (KIND UNIT COLOR LABEL SORT-WEIGHT).
Profiles before version 62 don't say, and the Firefox Profiler then goes
by its category and name."
  (let* ((display (alist-get 'display counter))
         (name (or (alist-get 'name counter) "Counter"))
         (default
          (pcase (list (alist-get 'category counter) name)
            ((or `("Memory" ,_) `(,_ "malloc"))
             '(:accumulated :bytes "orange" "Memory" 20))
            (`("Bandwidth" ,_) '(:rate :bytes "blue" "Bandwidth" 10))
            ('("CPU" "processCPU") '(:rate :percent "grey" "Process CPU" 40))
            (_ (list :rate :number "grey" name 50)))))
    (if (not (consp display))
        default
      (list (pcase (alist-get 'graphType display)
              ("line-accumulated" :accumulated)
              ("line-rate" :rate)
              (_ (nth 0 default)))
            (pcase (alist-get 'unit display)
              ("bytes" :bytes)
              ("percent" :percent)
              ('nil (nth 1 default))
              (_ :number))
            (or (alist-get 'color display) (nth 2 default))
            (let ((label (alist-get 'label display)))
              (if (and (stringp label) (not (equal label ""))) label
                (nth 3 default)))
            (or (alist-get 'sortWeight display) (nth 4 default))))))

(defun eprof-firefox--counters (json threads base)
  "Return the counters of JSON, for `eprof-parse-profile'.
THREADS are those of its threads that eprof shows, and BASE is the time
the profile's times count from, in milliseconds."
  (let ((all (append (alist-get 'threads json) nil))
        (counters '()))
    (cl-loop
     for counter across (or (alist-get 'counters json) [])
     for groups = (alist-get 'sampleGroups counter)
     ;; Before version 43, samples were in sample groups.
     for samples = (or (alist-get 'samples counter)
                       (alist-get 'samples (if (vectorp groups)
                                               (eprof-import--ref groups 0)
                                             groups)))
     for main = (eprof-import--ref (vconcat all)
                                   (alist-get 'mainThreadIndex counter))
     for pid = (alist-get 'pid counter)
     for thread = (or (and main (cl-position main threads :test #'eq))
                      (and pid
                           (cl-position (format "%s" pid) threads
                                        :key (lambda (thread)
                                               (format "%s" (alist-get
                                                             'pid thread)))
                                        :test #'equal)))
     for times = (and samples (eprof-firefox--times samples base))
     for counts = (alist-get 'count samples)
     for numbers = (alist-get 'number samples)
     for (kind unit color label weight) = (eprof-firefox--counter-display
                                           counter)
     when (and (vectorp times) (vectorp counts))
     do (let ((kept (cl-loop for i below (min (length times) (length counts))
                             when (aref times i) collect i)))
          (when kept
            (push (cons (if (numberp weight) weight 0)
                        (list :name label
                              :description
                              (let ((text (alist-get 'description counter)))
                                (and (stringp text) (not (equal text ""))
                                     text))
                              :kind kind :unit unit :color color
                              :thread thread
                              :times (mapcar (lambda (i) (aref times i)) kept)
                              :counts (mapcar (lambda (i)
                                                (or (aref counts i) 0))
                                              kept)
                              :numbers (and (vectorp numbers)
                                            (mapcar (lambda (i)
                                                      (or (eprof-import--ref
                                                           numbers i)
                                                          0))
                                                    kept))))
                  counters))))
    ;; As the Firefox Profiler orders them.
    (mapcar #'cdr (cl-stable-sort (nreverse counters) #'< :key #'car))))

;;; Profiles

(defun eprof-firefox--thread-info (thread)
  "Return what is known of THREAD, as `eprof-parse-profile' takes it."
  (cl-flet ((known (key)
              (let ((value (alist-get key thread)))
                (and (not (memq value '(nil :null :false)))
                     (not (equal value ""))
                     value))))
    (let ((name (known 'name)))
      (append (and (known 'pid) (list :pid (format "%s" (known 'pid))))
              (and (known 'processName) (list :process (known 'processName)))
              (and (known 'tid) (list :tid (known 'tid)))
              (and (eq (known 'isMainThread) t) (list :main t))
              (and name (list :name name))))))

(defun eprof-firefox--thread-names (threads)
  "Return a list of names for THREADS, all different.
They have the name of the process if there are many."
  (let* ((pids (delete-dups (mapcar (lambda (thread)
                                      (format "%s" (alist-get 'pid thread)))
                                    threads)))
         (names (mapcar (lambda (thread)
                          (let ((name (or (alist-get 'name thread) "?"))
                                (process (alist-get 'processName thread)))
                            (cond ((null (cdr pids)) name)
                                  ((member process '(nil ""))
                                   (format "%s (%s)" name
                                           (alist-get 'pid thread)))
                                  (t (format "%s (%s %s)" name process
                                             (alist-get 'pid thread))))))
                        threads)))
    (cl-loop for name in names
             for thread in threads
             for i from 1
             for tid = (or (alist-get 'tid thread) (format "#%d" i))
             collect (if (> (cl-count name names :test #'equal) 1)
                         (format "%s %s" name tid)
                       name))))

(defun eprof-firefox--mode (meta bytes gaps)
  "Return the mode of a profile with META.
BYTES is non-nil if it counts them.  GAPS is a list of (TIME . CPU-TIME)
between the samples of each thread, if they are known."
  (let ((interval (* 1000 (or (alist-get 'interval meta) 1))))
    (cond (bytes :alloc)
          ;; Idle threads are sampled too.
          ((string-prefix-p "Firefox" (or (alist-get 'product meta) "")) :time)
          ((null gaps) :samples)
          ((> (cl-count-if (lambda (gap)
                             (and (<= (car gap) (* 3 interval))
                                  (< (cdr gap) (* 0.5 (car gap)))))
                           gaps)
              (* 0.1 (length gaps)))
           :time)
          (t :cpu))))

(defun eprof-firefox--profile-data (json)
  "Return JSON, a parsed profile, as a plist for eprof."
  (let* ((meta (alist-get 'meta json))
         (shared (alist-get 'shared json))
         (kinds (eprof-firefox--kinds meta))
         (builder (eprof-firefox--make-builder :kinds kinds))
         (schemas (make-hash-table :test 'equal))
         (interval (alist-get 'interval meta))
         (threads (cl-remove-if-not
                   (lambda (thread)
                     (or (cl-find-if #'identity
                                     (alist-get 'stack
                                                (alist-get 'samples thread)))
                         (< 0 (length (alist-get
                                       'name (alist-get 'markers thread))))))
                   (append (alist-get 'threads json) nil)))
         (first (cl-loop
                 for thread in threads
                 for samples = (alist-get 'samples thread)
                 for first = (eprof-import--ref
                              (or (alist-get 'time samples)
                                  (alist-get 'timeDeltas samples))
                              0)
                 when first minimize first))
         ;; The Firefox Profiler ignores one without the other.
         (end (and first (alist-get 'profilingStartTime meta)
                   (alist-get 'profilingEndTime meta)))
         (base (and first
                    (min first
                         (or (and end (alist-get 'profilingStartTime meta))
                             (cl-loop for thread in threads
                                      for start = (eprof-firefox--first-marker
                                                   (alist-get 'markers thread))
                                      when start minimize start)
                             first))))
         (cpu-unit (alist-get 'threadCPUDelta (alist-get 'sampleUnits meta)))
         (cpu-scale (cond ((member cpu-unit '("µs" "us")) 1.0)
                          ((equal cpu-unit "ns") 0.001)))
         (shared-mapper nil)
         (bytes nil) (negative nil) (timed t)
         (timeline '()) (wall-times '()) (cpu-times '()) (gaps '())
         (markers '())
         (counts (make-hash-table :test 'equal)) (order '()))
    (setq base (or base 0))
    (cl-loop for schema across (or (alist-get 'markerSchema meta) [])
             do (puthash (alist-get 'name schema) schema schemas))
    (cl-loop
     for thread in threads
     for index from 0
     for samples = (alist-get 'samples thread)
     for strings = (or (alist-get 'stringArray shared)
                       (alist-get 'stringArray thread)
                       (alist-get 'stringTable thread))
     for mapper = (if (alist-get 'stackTable shared)
                      (or shared-mapper
                          (setq shared-mapper
                                (eprof-firefox--stack-mapper
                                 builder shared strings meta)))
                    (eprof-firefox--stack-mapper
                     builder
                     (cons (cons 'sources (alist-get 'sources shared)) thread)
                     strings meta))
     do
     (let ((times (eprof-firefox--times samples base))
           (weights (alist-get 'weight samples))
           (weight-type (alist-get 'weightType samples))
           (deltas (and cpu-scale (alist-get 'threadCPUDelta samples)))
           (cpu 0.0) (last nil) (rest 0.0))
       (when (equal weight-type "bytes") (setq bytes t))
       (cl-loop
        for stack across (or (alist-get 'stack samples) [])
        for i from 0
        for time = (eprof-import--ref times i)
        for delta = (eprof-import--ref deltas i)
        for weight = (if weights (or (aref weights i) 0) 1)
        do
        (when delta (cl-incf cpu (* cpu-scale delta)))
        (when (and time last delta)
          (push (cons (- time last) (* cpu-scale delta)) gaps))
        (setq last time)
        (when (< weight 0) (setq negative t))
        (when (equal weight-type "tracing-ms")
          ;; The time it stands for: that many samples, on average.
          (let ((exact (+ rest (/ weight (float (or interval 1))))))
            (setq weight (round exact)
                  rest (- exact weight))))
        (setq weight (round weight))
        (when (and stack (> weight 0))
          (let* ((id (funcall mapper stack))
                 (key (cons id index)))
            (unless (gethash key counts) (push key order))
            (cl-incf (gethash key counts 0) weight)
            (if (null time)
                (setq timed nil)
              (push (list id index weight) timeline)
              (dotimes (_ (if (equal weight-type "bytes") 1 weight))
                (push time wall-times)
                (push (and deltas (round cpu)) cpu-times)))))))
     (setq markers (nconc (eprof-firefox--markers
                           (alist-get 'markers thread) index base strings
                           schemas kinds)
                          markers)))
    (when negative
      (user-error "This compares two profiles, which eprof can't show"))
    (unless order
      (user-error "This profile has no samples"))
    ;; The times of a profile of bytes are those of allocations, not of
    ;; regular samples, which is what the views of time need.
    (when bytes (setq timed nil))
    (let ((gcs (make-hash-table :test 'equal)))
      (setq markers
            (cl-stable-sort
             (cl-delete-if (lambda (marker)
                             ;; Our GCs are in all the threads.
                             (and (eq (car marker) :gc)
                                  (or (gethash marker gcs)
                                      (progn (puthash marker t gcs) nil))))
                           (nreverse markers))
             #'< :key #'eprof-marker-start)))
    (let ((locations (eprof-firefox--builder-locations builder)))
      (list :source :firefox
            :product (alist-get 'product meta)
            :mode (eprof-firefox--mode meta bytes gaps)
            :unit (if bytes 'bytes 'samples)
            :interval (and interval (> interval 0) (/ interval 1000.0))
            :start-time (let ((start (alist-get 'startTime meta)))
                          (and start (> start 0) (round (+ start base))))
            :profiling-start (and timed 0)
            :profiling-end (and timed end (round (* 1000 (- end base))))
            :group-label (if kinds "group" "resource")
            :threads (eprof-firefox--thread-names threads)
            :thread-info (mapcar #'eprof-firefox--thread-info threads)
            :counters (and timed (eprof-firefox--counters json threads base))
            :functions (reverse (eprof-firefox--builder-functions builder))
            :locations (and (cl-some #'identity locations) (reverse locations))
            :stacks (reverse (eprof-firefox--builder-stacks builder))
            :samples (mapcar (lambda (key)
                               (list (car key) (cdr key) (gethash key counts)))
                             (nreverse order))
            :timeline (and timed (nreverse timeline))
            :wall-times (and timed (nreverse wall-times))
            :cpu-times (and timed (cl-some #'identity cpu-times)
                            (nreverse cpu-times))
            :records-markers (and timed t)
            :markers (and timed markers)))))

;;;###autoload
(defun eprof-firefox-read-file (file)
  "Read a profile of the Firefox Profiler in the current buffer, from FILE.
Return nil if it is something else: see `eprof-file-readers'."
  (goto-char (point-min))
  (skip-chars-forward " \t\r\n")
  (when (eq (char-after) ?{)
    (let* ((json (eprof-import--json))
           (meta (and (consp json) (alist-get 'meta json)))
           (meta (and (consp meta) meta))
           (threads (and meta (alist-get 'threads json)))
           (version (alist-get 'preprocessedProfileVersion meta)))
      (when (vectorp threads)
        (when (and (null version) (> (length threads) 0)
                   (alist-get 'schema (alist-get 'samples (aref threads 0))))
          (user-error "%s is as Firefox wrote it: open it in the Firefox \
Profiler, and save it from there"
                      (file-name-nondirectory file)))
        (when (and version (> version eprof-firefox--version))
          (message "%s is in a newer version of the format than eprof knows"
                   (file-name-nondirectory file)))
        (eprof-parse-profile (eprof-firefox--profile-data json))))))

(provide 'eprof-firefox)

;;; eprof-firefox.el ends here
