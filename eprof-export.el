;;; eprof-export.el --- Export profiles to files and other programs  -*- lexical-binding: t; -*-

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

;; `eprof-export' writes profiles to files, and `eprof-firefox-profiler'
;; and `eprof-speedscope' open them in those programs, which run in a web
;; browser.  This is loaded when one of them is first used.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'eprof)

;;;;; Reports and files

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

;;;;; Firefox Profiler
;;;
;;; The Firefox Profiler is a web application, which also displays
;;; profiles that don't come from Firefox.  Its processed profile format
;;; is described in <https://github.com/firefox-devtools/profiler>, in
;;; docs-developer and src/types/profile.ts.  It upgrades profiles in
;;; older versions of the format, so there is no need to follow it.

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

(defun eprof--product (profile)
  "Return the name of the program that PROFILE is from."
  (or (eprof-profile-product profile) "Unknown"))

(defun eprof--firefox-thread (profile index samples intern lines
                                            &optional markers)
  "Return thread INDEX of PROFILE in the Firefox Profiler's format.
SAMPLES are its samples: see `eprof--samples-by-thread'.  INTERN is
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
         (samples (eprof--samples-by-thread profile))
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

(defconst eprof--firefox-byte-rate-rows
  (cl-flet ((row (source unit label &rest more)
              `((type . "value") (source . ,source)
                (format . ((unit . ,unit))) (label . ,label) ,@more)))
    (vector (row "rate" "bytes-per-second" "Rate for this sample")
            (row "sample-number" "number" "Operations since the previous sample")
            '((type . "separator"))
            (row "count-range" "bytes" "Total in the visible range")
            (row "selection-total" "bytes" "Total in the current selection"
                 '(requiresPreviewSelection . t))))
  "The rows of the Firefox Profiler's tooltips for rates of bytes.
It leaves out that of operations for counters without `numbers'.")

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
             (label . ,(eprof-counter-name counter))
             ;; Without this, since version 63, it goes by the category,
             ;; and shows counters of "Other" as numbers without units.
             ,@(when (and (eq kind :rate) (eq unit :bytes))
                 `((tooltipRows . ,eprof--firefox-byte-rate-rows)))))))))))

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

(provide 'eprof-export)

;;; eprof-export.el ends here
