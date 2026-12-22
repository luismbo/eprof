;;; eprof-file.el --- Read and write .eprof files  -*- lexical-binding: t; -*-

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

;; The format that `eprof-export' writes, which other programs can write
;; too.  The manual describes it: see (eprof) File format.

;;; Code:

(require 'cl-lib)
(require 'eprof)
(require 'eprof-import)

(defconst eprof-file--version 1
  "The version of the format.
It only changes when older readers would misunderstand new files.")

(defconst eprof-file--languages
  '((:common-lisp :slime :lisp) (:emacs-lisp :emacs :elisp))
  "The languages that eprof knows: (LANGUAGE SOURCE KIND).
SOURCE is as in `eprof-source-backends', and KIND that of the functions
whose kind the file does not say.")

(defconst eprof-file--kinds '(:foreign :assembly :gc :unknown)
  "The kinds that functions can have in a file.")

;;; Reading

(defun eprof-file--check (condition format &rest args)
  "Unless CONDITION, signal that the file is wrong, with FORMAT and ARGS."
  (unless condition
    (user-error "This .eprof file is wrong: %s"
                (apply #'format-message format args))))

(defun eprof-file--number (name)
  "Return the number that NAME, of a symbol, is in Common Lisp, or nil.
Emacs reads numbers such as 1.5d0, 1.5f0 and 3/2 as symbols."
  (cond ((string-match "\\`\\([-+]?[0-9]+\\)/\\([0-9]*[1-9][0-9]*\\)\\'" name)
         (/ (float (string-to-number (match-string 1 name)))
            (string-to-number (match-string 2 name))))
        ((string-match "\\`\\([-+]?[0-9]*\\.?[0-9]+\\)[dfsl]\\([-+]?[0-9]+\\)\\'"
                       name)
         (string-to-number (concat (match-string 1 name) "e"
                                   (match-string 2 name))))))

(defun eprof-file--normalize (data)
  "Return DATA, modified to have symbols and numbers as Emacs writes them.
Common Lisp prints symbols in upper case, and some numbers in ways that
Emacs reads as symbols."
  (cond ((consp data)
         (let ((tail data))
           (while (consp tail)
             (setcar tail (eprof-file--normalize (car tail)))
             (setq tail (cdr tail))))
         data)
        ((keywordp data) (intern (downcase (symbol-name data))))
        ((and data (symbolp data))
         (pcase (downcase (symbol-name data))
           ("nil" nil)
           ("t" t)
           (name (or (eprof-file--number name) data))))
        (t data)))

(defun eprof-file--microseconds (time)
  "Return TIME, in milliseconds as in a file, or nil, as eprof keeps it."
  (and time (round (* 1000 time))))

(defun eprof-file--milliseconds (time)
  "Return TIME, in microseconds, or nil, as in a file."
  (and time
       (let ((ms (/ time 1000.0)))
         (if (= ms (ftruncate ms)) (truncate ms) ms))))

(defun eprof-file--functions (functions kind)
  "Return FUNCTIONS, as in a file, for `eprof-parse-profile'.
KIND is that of those that don't say."
  (dolist (function functions)
    (eprof-file--check (and (consp function) (stringp (car function)))
                       "%S is not a function" function))
  (cl-loop for (nil . properties) in functions
           for name in (eprof-import--unique-names (mapcar #'car functions))
           for own = (plist-get properties :kind)
           collect (list name (plist-get properties :group)
                         (cond ((memq own eprof-file--kinds) own)
                               (t kind)))))

(defun eprof-file--locations (functions directory)
  "Return the locations of FUNCTIONS, as in a file, or nil without any.
The names of files are relative to DIRECTORY."
  (let ((locations
         (cl-loop for (nil . properties) in functions
                  for file = (plist-get properties :file)
                  collect (and (stringp file)
                               (list :file (expand-file-name file directory)
                                     :line (plist-get properties :line)
                                     :column (plist-get properties
                                                        :column))))))
    (and (cl-some #'identity locations) locations)))

(defun eprof-file--canonical-stacks (stacks nfunctions)
  "Check STACKS, as in a file, and return a vector with an id for each.
Those with the same functions have the same id, that of the first one:
they may differ in their lines.  There are NFUNCTIONS functions."
  (let ((ids (make-vector (length stacks) nil))
        (seen (make-hash-table :test 'equal)))
    (cl-loop
     for stack in stacks
     for i from 0
     for (function caller) = (and (consp stack) stack)
     do
     (eprof-file--check (and (natnump function) (< function nfunctions))
                        "stack %d has no function, or one that isn't there: %S"
                        i stack)
     (eprof-file--check (or (null caller)
                            (and (natnump caller) (< caller i)))
                        "stack %d must come after its caller's: %S" i stack)
     (let ((key (cons function (and caller (aref ids caller)))))
       (aset ids i (or (gethash key seen) (puthash key i seen)))))
    ids))

(defun eprof-file--samples (threads ids timed)
  "Return the samples of THREADS, as in a file, by thread.
Each is a list of (STACK TIME CPU COUNT).  IDS is as
`eprof-file--canonical-stacks' returns it.  If TIMED, they are in the
order they were taken."
  (cl-loop
   for thread in threads
   for samples = (cl-loop
                  for sample in (plist-get thread :samples)
                  for (stack time cpu count) = (and (consp sample) sample)
                  do (eprof-file--check
                      (and (natnump stack) (< stack (length ids))
                           (or (null time) (numberp time))
                           (or (null cpu) (numberp cpu))
                           (or (null count) (natnump count)))
                      "%S is not a sample, or its stack isn't there" sample)
                  collect (list (aref ids stack)
                                (eprof-file--microseconds time)
                                (eprof-file--microseconds cpu)
                                (or count 1)))
   collect (if timed
               (cl-stable-sort samples #'< :key #'cadr)
             samples)))

(defun eprof-file--thread-info (thread)
  "Return what THREAD, as in a file, says of itself, for `eprof-parse-profile'.
That is its process, ids and whether it is the main one."
  (cl-flet ((id (value) (and (or (natnump value) (stringp value)) value)))
    (let ((pid (id (plist-get thread :pid)))
          (tid (id (plist-get thread :tid)))
          (process (plist-get thread :process))
          (own (plist-get thread :own-name)))
      (append (and pid (list :pid pid))
              (and (stringp process) (list :process process))
              (and tid (list :tid tid))
              (and (plist-get thread :main) (list :main t))
              (and (stringp own) (list :name own))))))

(defun eprof-file--counters (counters nthreads)
  "Return COUNTERS, as in a file, for `eprof-parse-profile'.
There are NTHREADS threads."
  (eprof-file--check (listp counters) "%S are not counters" counters)
  (cl-loop
   for counter in counters
   for thread = (plist-get counter :thread)
   for samples = (plist-get counter :samples)
   do (eprof-file--check (and (listp counter) (listp samples)
                              (or (null thread)
                                  (and (natnump thread) (< thread nthreads))))
                         "%S is not a counter" counter)
   (dolist (sample samples)
     (eprof-file--check (and (consp sample) (numberp (car sample))
                             (numberp (cadr sample))
                             (or (null (cddr sample)) (numberp (nth 2 sample))))
                        "%S is not a sample of a counter" sample))
   collect (let ((sorted (cl-stable-sort (copy-sequence samples) #'<
                                         :key #'car)))
             (list :name (let ((name (plist-get counter :name)))
                           (if (stringp name) name "Counter"))
                   :description (let ((text (plist-get counter :description)))
                                  (and (stringp text) text))
                   :kind (plist-get counter :kind)
                   :unit (plist-get counter :unit)
                   :color (let ((color (plist-get counter :color)))
                            (and (stringp color) color))
                   :thread thread
                   :times (mapcar (lambda (sample)
                                    (eprof-file--microseconds (car sample)))
                                  sorted)
                   :counts (mapcar #'cadr sorted)
                   :numbers (and (cl-every #'cddr sorted)
                                 (mapcar (lambda (sample) (nth 2 sample))
                                         sorted))))))

(defun eprof-file--counter-rows (profile)
  "Return the counters of PROFILE, as in a file.
Each is a cons of its properties but its samples, and its samples."
  (cl-loop
   for counter across (eprof-profile-counters profile)
   for numbers = (eprof-counter-numbers counter)
   collect (cons
            (eprof-file--plist
             :name (substring-no-properties (eprof-counter-name counter))
             :description (let ((text (eprof-counter-description counter)))
                            (and text (substring-no-properties text)))
             :kind (eprof-counter-kind counter)
             :unit (eprof-counter-unit counter)
             :color (eprof-counter-color counter)
             :thread (eprof-counter-thread counter))
            (cl-loop for time across (eprof-counter-times counter)
                           for count across (eprof-counter-counts counter)
                           for i from 0
                           collect (append
                                    (list (eprof-file--milliseconds time)
                                          count)
                                    (and numbers
                                         (list (aref numbers i))))))))

(defun eprof-file--markers (markers thread name)
  "Return MARKERS, as in a file, for `eprof-parse-profile'.
THREAD is the id of the thread they are of, and NAME its name, or both
are nil."
  (cl-loop
   for marker in markers
   for (kind label start end . properties) = (and (consp marker) marker)
   do (eprof-file--check (and (stringp label) (numberp start)
                              (or (null end) (numberp end)))
                         "%S is not a marker" marker)
   collect (list (if (memq kind '(:gc :trace)) kind :user)
                 (or thread (and (not (eq kind :gc)) 0))
                 label
                 (eprof-file--microseconds start)
                 (eprof-file--microseconds end)
                 (if (and (eq kind :gc) name)
                     (cons :thread (cons name properties))
                   properties))))

(defun eprof-file--parse (data directory)
  "Return the profile in DATA, the contents of a file in DIRECTORY."
  (let* ((language (assq (plist-get data :language) eprof-file--languages))
         (functions (plist-get data :functions))
         (stacks (plist-get data :stacks))
         (threads (plist-get data :threads))
         (names (progn
                  (eprof-file--check (consp threads) "it has no threads")
                  (eprof-import--unique-names
                   (cl-loop for thread in threads
                            for i from 1
                            do (eprof-file--check (listp thread)
                                                  "%S is not a thread" thread)
                            collect (or (plist-get thread :name)
                                        (format "thread %d" i))))))
         (bytes (eq (plist-get data :unit) :bytes))
         ;; The times of a profile of bytes are those of allocations, not
         ;; of regular samples, which is what the views of time need.
         (timed (and (not bytes)
                     (cl-loop for thread in threads
                              always (cl-every #'cadr
                                               (plist-get thread :samples)))))
         (samples (eprof-file--samples
                   threads
                   (eprof-file--canonical-stacks stacks (length functions))
                   timed))
         (counts (make-hash-table :test 'equal)) (order '())
         (timeline '()) (wall-times '()) (cpu-times '())
         (interval (plist-get data :interval))
         (hideable (plist-get data :hideable)))
    (eprof-file--check (cl-some #'identity samples) "it has no samples")
    (cl-loop
     for thread in samples
     for index from 0
     do (cl-loop
         for (stack time cpu count) in thread
         for key = (cons stack index)
         when (> count 0)
         do
         (unless (gethash key counts) (push key order))
         (cl-incf (gethash key counts 0) count)
         (when timed
           (push (list stack index count) timeline)
           (dotimes (_ count)
             (push time wall-times)
             (push cpu cpu-times)))))
    (eprof-parse-profile
     (list
      :source (nth 1 language)
      :product (plist-get data :product)
      :mode (or (plist-get data :mode) :samples)
      :unit (if bytes 'bytes 'samples)
      :interval (and (numberp interval) (> interval 0) (/ interval 1e3))
      :start-time (plist-get data :start-time)
      :profiling-start (eprof-file--microseconds
                        (plist-get data :profiling-start))
      :profiling-end (eprof-file--microseconds
                      (plist-get data :profiling-end))
      :threads names
      :thread-info (mapcar #'eprof-file--thread-info threads)
      :counters (eprof-file--counters (plist-get data :counters)
                                      (length threads))
      :functions (eprof-file--functions functions (or (nth 2 language) :code))
      :locations (eprof-file--locations functions directory)
      :stacks (mapcar (lambda (stack) (list (nth 0 stack) (nth 1 stack)))
                      stacks)
      :samples (mapcar (lambda (key)
                         (list (car key) (cdr key) (gethash key counts)))
                       (nreverse order))
      :timeline (nreverse timeline)
      :wall-times (nreverse wall-times)
      :cpu-times (and (cl-some #'identity cpu-times) (nreverse cpu-times))
      :records-markers (and (or (plist-member data :markers)
                                (cl-some (lambda (thread)
                                           (plist-member thread :markers))
                                         threads))
                            t)
      :markers (and timed
                    (cl-stable-sort
                     (nconc (cl-loop for thread in threads
                                     for name in names
                                     for index from 0
                                     nconc (eprof-file--markers
                                            (plist-get thread :markers)
                                            index name))
                            (eprof-file--markers (plist-get data :markers)
                                                 nil nil))
                     #'< :key #'eprof-marker-start))
      :group-label (plist-get data :group-label)
      :internal-groups (plist-get data :internal-groups)
      :hideable (and (cdr hideable)
                     (cons (car hideable)
                           (concat "\\`" (regexp-opt (cdr hideable)) "\\'")))
      :case-folded (plist-get data :case-folded)))))

;;;###autoload
(defun eprof-file-read-file (file)
  "Read an .eprof profile in the current buffer, from FILE.
Return nil if it is something else: see `eprof-file-readers'."
  (goto-char (point-min))
  (while (looking-at "[ \t\r\n]*;.*\n") (goto-char (match-end 0)))
  (when (let ((case-fold-search t))
          (looking-at "[ \t\r\n]*([ \t\r\n]*:eprof[ \t\r\n]+\\([0-9]+\\)"))
    (when (> (string-to-number (match-string 1)) eprof-file--version)
      (user-error "%s needs a newer version of eprof"
                  (file-name-nondirectory file)))
    (let ((data (condition-case err
                    (let ((read-circle nil))
                      (read (current-buffer)))
                  (error (eprof-file--check nil "%s"
                                            (error-message-string err))))))
      (eprof-file--parse (eprof-file--normalize data)
                         (file-name-directory (expand-file-name file))))))

;;; Writing

(defun eprof-file--insert-rows (key rows &optional one-by-one)
  "Insert the property KEY, with the list ROWS as its value.
Put many in a line, or if ONE-BY-ONE, just one."
  (insert " " key " (")
  (let ((column (current-column)) (first t))
    (dolist (row rows)
      (let ((text (prin1-to-string row)))
        (cond (first (setq first nil))
              ((or one-by-one
                   (> (+ (current-column) 1 (length text)) 78))
               (insert "\n" (make-string column ?\s)))
              (t (insert " ")))
        (insert text))))
  (insert ")"))

(defun eprof-file--plist (&rest properties)
  "Return the plist PROPERTIES without those whose value is nil."
  (cl-loop for (key value) on properties by #'cddr
           when value nconc (list key value)))

(defun eprof-file--function-rows (profile lines)
  "Return the functions of PROFILE as in a file.
LINES is a vector with the (FILE . LINE) of each, or is empty."
  (let ((default (or (nth 2 (cl-find (eprof-profile-source profile)
                                     eprof-file--languages :key #'cadr))
                     :code)))
    (cl-loop
     for (name group kind) across (eprof-profile-functions profile)
     for f from 0
     for (file . line) = (and (< f (length lines)) (aref lines f))
     ;; These are made by transforms, and are the last ones.
     until (eq kind :group)
     collect (cons (substring-no-properties name)
                   (eprof-file--plist
                    :group (and group (format "%s" group))
                    :kind (and (not (eq kind default))
                               (memq kind eprof-file--kinds)
                               kind)
                    :file (and file (substring-no-properties file))
                    :line (and file line))))))

(defun eprof-file--thread-rows (profile)
  "Return the stacks of PROFILE and the samples of its threads, as in a file.
The result is (STACKS . THREADS), THREADS being a vector of lists."
  (let* ((timed (eprof--times-known-p profile))
         (wall-times (eprof-profile-wall-times profile))
         (cpu-times (eprof-profile-cpu-times profile))
         (threads (make-vector (length (eprof-profile-threads profile)) '()))
         (ids (make-hash-table :test 'equal))
         (stacks '())
         (i 0))
    (cl-flet ((stack-id (stack)
                (let ((caller nil))
                  (cl-loop for f across stack
                           for key = (cons f caller)
                           do (setq caller
                                    (or (gethash key ids)
                                        (progn
                                          (push (list f caller) stacks)
                                          (puthash key (hash-table-count ids)
                                                   ids)))))
                  caller)))
      (cl-loop
       for sample across (if timed (eprof-profile-timeline profile)
                           (eprof-profile-samples profile))
       for id = (stack-id (aref sample 0))
       for count = (aref sample 2)
       ;; Samples without a stack can't be in a file.
       do (if (not timed)
              (when id
                (push (list id nil nil count)
                      (aref threads (aref sample 1))))
            (dotimes (_ count)
              (when id
                (push (cons id (cons (eprof-file--milliseconds
                                      (aref wall-times i))
                                     (let ((cpu (and cpu-times
                                                     (aref cpu-times i))))
                                       (and cpu
                                            (list (eprof-file--milliseconds
                                                   cpu))))))
                      (aref threads (aref sample 1))))
              (cl-incf i)))))
    (cons (nreverse stacks) (vconcat (mapcar #'nreverse threads)))))

(defun eprof-file--marker-rows (profile thread)
  "Return the markers of THREAD of PROFILE, as in a file.
If THREAD is nil, return those of no thread."
  (cl-loop for (kind of name start end data) across (eprof-profile-markers
                                                     profile)
           when (eql of thread)
           collect (append (list kind (substring-no-properties name)
                                 (eprof-file--milliseconds start)
                                 (eprof-file--milliseconds end))
                           (cl-loop for (key value) on data by #'cddr
                                    unless (and thread (eq key :thread))
                                    nconc (list key value)))))

(defun eprof-file--hideable (profile)
  "Return what PROFILE can hide as in a file: (LABEL GROUP...), or nil."
  (let ((label (eprof--hideable-label profile))
        (groups (delete-dups
                 (cl-loop for (nil group) across (eprof-profile-functions
                                                  profile)
                          when (and (stringp group)
                                    (eprof--hideable-group-p profile group))
                          collect group))))
    (and groups (cons label groups))))

(defun eprof-file--thread-plist (profile thread name)
  "Return what is known of THREAD of PROFILE, named NAME, as in a file.
That is all but its name and samples."
  (cl-flet ((info (key) (eprof--thread-info profile thread key)))
    (let ((own (info :name)))
      (append (and (info :pid) (list :pid (info :pid)))
              (and (info :process)
                   (list :process (substring-no-properties (info :process))))
              (and (info :tid) (list :tid (info :tid)))
              (and (info :main) (list :main t))
              (and own (not (equal own name))
                   (list :own-name (substring-no-properties own)))))))

(defun eprof-file-insert (state)
  "Insert STATE's profile as an .eprof file, after a summary of it.
It is the whole profile, whatever the views show."
  (let* ((profile (eprof-state-profile state))
         (backend (eprof--backend state))
         (lines (or (eprof-backend-file-lines backend profile) []))
         (rows (eprof-file--thread-rows profile))
         (records (eprof-profile-records-markers profile))
         (others (and records (eprof-file--marker-rows profile nil)))
         (interval (eprof-profile-interval profile))
         (print-length nil) (print-level nil) (print-circle nil)
         (print-escape-newlines nil)
         (first t))
    (insert ";;; -*- mode: lisp-data; coding: utf-8 -*-\n"
            ";;; Statistical profile, saved "
            (format-time-string "%Y-%m-%d %H:%M")
            (let ((product (eprof-profile-product profile)))
              (if product (format ", of %s" product) ""))
            "\n;;;\n")
    (dolist (line (split-string (eprof--report
                                 (eprof--make-state profile backend))
                                "\n"))
      (insert (if (equal line "") ";;;" ";;; ") line "\n"))
    (insert ";;; Open this profile in Emacs with M-x eprof-find-file:\n"
            ";;; see <https://github.com/luismbo/eprof>.\n\n"
            (format "(:eprof %d\n" eprof-file--version))
    (cl-loop for (key value) on
             (eprof-file--plist
              :product (eprof-profile-product profile)
              :language (car (cl-find (eprof-profile-source profile)
                                      eprof-file--languages :key #'cadr))
              :mode (eprof-profile-mode profile)
              :unit (and (eq (eprof-profile-unit profile) 'bytes) :bytes)
              :interval (and interval
                             (eprof-file--milliseconds (* 1e6 interval)))
              :start-time (eprof-profile-start-time profile)
              :profiling-start (eprof-file--milliseconds
                                (eprof-profile-profiling-start profile))
              :profiling-end (eprof-file--milliseconds
                              (eprof-profile-profiling-end profile))
              :group-label (eprof-profile-group-label profile)
              :internal-groups (cl-remove-if-not
                                #'stringp
                                (eprof-profile-internal-groups profile))
              :hideable (eprof-file--hideable profile)
              :case-folded (and (eprof-profile-case-folded profile) t))
             by #'cddr
             do (insert (format " %S %S\n" key value)))
    (eprof-file--insert-rows ":functions"
                             (eprof-file--function-rows profile lines) t)
    (insert "\n")
    (eprof-file--insert-rows ":stacks" (car rows))
    (when others
      (insert "\n")
      (eprof-file--insert-rows ":markers" others t))
    (let ((counters (eprof-file--counter-rows profile)))
      (when counters
        (insert "\n :counters\n (")
        (cl-loop for (properties . samples) in counters
                 for first = t then nil
                 do (insert (if first "" "\n  ")
                            (substring (prin1-to-string properties) 0 -1)
                            "\n  ")
                 (eprof-file--insert-rows ":samples" samples)
                 (insert ")"))
        (insert ")")))
    (insert "\n :threads\n (")
    (cl-loop
     for name across (eprof-profile-threads profile)
     for samples across (cdr rows)
     for thread from 0
     do
     (insert (if first "" "\n  ")
             (format "(:name %S" (substring-no-properties name)))
     (cl-loop for (key value) on (eprof-file--thread-plist profile thread name)
              by #'cddr
              do (insert (format " %S %S" key value)))
     (setq first nil)
     (when samples
       (insert "\n  ")
       (eprof-file--insert-rows ":samples" samples))
     (when records
       (insert "\n  ")
       (eprof-file--insert-rows ":markers"
                                (eprof-file--marker-rows profile thread) t))
     (insert ")"))
    (insert "))\n")))

(provide 'eprof-file)

;;; eprof-file.el ends here
