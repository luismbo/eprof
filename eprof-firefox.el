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
;; Not read: allocations, counters, screenshots, and the original places
;; of code with source maps.
;;
;; The format that Firefox itself writes, "Gecko profiles", is another.

;;; Code:

(require 'cl-lib)
(require 'url-util)
(require 'eprof)

(defconst eprof-firefox--version 79
  "The last version of the format that this was written for.")

;;; Tables

(defun eprof-firefox--parse ()
  "Return the JSON value at point: objects as alists, arrays as vectors.
Both null and false are nil."
  (if (fboundp 'json-parse-buffer)
      (json-parse-buffer :object-type 'alist :null-object nil
                         :false-object nil)
    (require 'json)
    (defvar json-array-type) (defvar json-object-type) (defvar json-key-type)
    (defvar json-null) (defvar json-false)
    (let ((json-array-type 'vector) (json-object-type 'alist)
          (json-key-type 'symbol) (json-null nil) (json-false nil))
      (json-read))))

(defun eprof-firefox--ref (column index)
  "Return the element of COLUMN at INDEX, or nil if either is missing."
  (and (vectorp column) (integerp index) (< -1 index (length column))
       (aref column index)))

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
               (:constructor eprof-firefox--make-builder)
               (:copier nil))
  "What is known so far of the profile being read.
FUNCTIONS, LOCATIONS and STACKS are for `eprof-parse-profile', reversed.
IDS maps what identifies functions to their ids, NAMES is the set of
names taken, and STACK-IDS maps (PREFIX . FUNCTION) to stack ids.
KINDS is a vector of the kinds of functions by category, or nil if the
profile was not made by eprof, and SCRIPTS is non-nil if it has functions
in JavaScript."
  functions locations stacks kinds scripts
  (ids (make-hash-table :test 'equal))
  (names (make-hash-table :test 'equal))
  (stack-ids (make-hash-table :test 'equal)))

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

(defun eprof-firefox--file (name)
  "Return file NAME, or what it names if it is a file: URL."
  (if (string-match "\\`file://\\(/.*\\)" name)
      (url-unhex-string (match-string 1 name))
    name))

(defun eprof-firefox--kind (builder name script category category-name)
  "Return the kind of function NAME, for BUILDER.
SCRIPT is non-nil if it is in JavaScript."
  (cond ((eprof-firefox--builder-kinds builder)
         (or (eprof-firefox--ref (eprof-firefox--builder-kinds builder)
                                 category)
             :unknown))
        (script :code)
        ((string-match-p "\\`0x[0-9a-f]+\\'" name) :unknown)
        ((equal category-name "Kernel") :foreign)
        ;; Set apart what runs the scripts.
        ((eprof-firefox--builder-scripts builder) :foreign)
        (t :code)))

(defun eprof-firefox--add-function (builder name group file line kind)
  "Return the id in BUILDER of a function, adding it if it is new."
  (let* ((ids (eprof-firefox--builder-ids builder))
         (names (eprof-firefox--builder-names builder))
         (key (list name group file line)))
    (or (gethash key ids)
        (let ((unique name)
              (place (cond (file (format "%s%s" (file-name-nondirectory file)
                                         (if line (format ":%d" line) "")))
                           (group)))
              (n 1))
          ;; The views tell functions apart by name.
          (when (and place (gethash unique names))
            (setq unique (format "%s (%s)" name place)))
          (while (gethash unique names)
            (setq n (1+ n)
                  unique (format "%s <%d>" name n)))
          (puthash unique t names)
          (push (list unique group kind)
                (eprof-firefox--builder-functions builder))
          (push (and file (append (list :file (eprof-firefox--file file))
                                  (and line (list :line line))))
                (eprof-firefox--builder-locations builder))
          (puthash key (hash-table-count ids) ids)))))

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
         (stacks (make-vector (length stack-frames) nil))
         (stack-ids (eprof-firefox--builder-stack-ids builder)))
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
                 (let ((name (or (eprof-firefox--ref strings (aref names func))
                                 "[unknown]"))
                       (category (eprof-firefox--ref categories frame))
                       (file (eprof-firefox--ref
                              strings
                              (if func-sources
                                  (eprof-firefox--ref
                                   sources (aref func-sources func))
                                (eprof-firefox--ref files func)))))
                   (aset functions func
                         (eprof-firefox--add-function
                          builder name
                          (eprof-firefox--ref
                           strings (eprof-firefox--ref
                                    resources
                                    (eprof-firefox--ref func-resources func)))
                          (and (not (equal file "")) file)
                          (eprof-firefox--ref lines func)
                          (eprof-firefox--kind
                           builder name (eprof-firefox--ref scripts func)
                           category
                           (eprof-firefox--ref category-names category))))))))
         (new-id (stack)
           (let ((key (cons (let ((prefix (prefix stack)))
                              (and prefix (aref stacks prefix)))
                            (function-id (aref stack-frames stack)))))
             (or (gethash key stack-ids)
                 (progn
                   (push (list (cdr key) (car key))
                         (eprof-firefox--builder-stacks builder))
                   (puthash key (hash-table-count stack-ids) stack-ids))))))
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
         (or (eprof-firefox--ref strings value) ""))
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
        (let* ((data (eprof-firefox--ref datas i))
               (name (or (eprof-firefox--ref strings (aref names i)) "?"))
               ;; Before version 29, only data could have an end.
               (phase (cond (phases (aref phases i))
                            ((alist-get 'endTime data) 1)
                            (t 0)))
               (start (time (or (and (null phases) (alist-get 'startTime data))
                                (eprof-firefox--ref starts i))))
               (end (time (if phases
                              (eprof-firefox--ref ends i)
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
                    (setf (nth 4 begun) (max end (nth 3 begun)))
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

;;; Profiles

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
         (base (cl-loop
                for thread in threads
                for samples = (alist-get 'samples thread)
                for first = (eprof-firefox--ref
                             (or (alist-get 'time samples)
                                 (alist-get 'timeDeltas samples))
                             0)
                when first minimize first))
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
        for time = (eprof-firefox--ref times i)
        for delta = (eprof-firefox--ref deltas i)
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
             #'< :key #'cl-fourth)))
    (let ((locations (eprof-firefox--builder-locations builder)))
      (list :source :firefox
            :product (alist-get 'product meta)
            :mode (eprof-firefox--mode meta bytes gaps)
            :unit (if bytes 'bytes 'samples)
            :interval (and interval (> interval 0) (/ interval 1000.0))
            :start-time (let ((start (alist-get 'startTime meta)))
                          (and start (> start 0) (round (+ start base))))
            :group-label (if kinds "group" "resource")
            :threads (eprof-firefox--thread-names threads)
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
    (let* ((json (ignore-errors (eprof-firefox--parse)))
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
