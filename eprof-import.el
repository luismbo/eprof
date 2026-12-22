;;; eprof-import.el --- What the readers of files share  -*- lexical-binding: t; -*-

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

;; Used by the readers in `eprof-file-readers', to collect the functions,
;; stacks and samples that they find, and by those whose formats are in
;; JSON, to parse it.

;;; Code:

(require 'cl-lib)
(require 'url-util)
(require 'eprof)

;;; JSON

(defun eprof-import--parse ()
  "Return the JSON value at point: objects as alists, arrays as vectors.
Both null and false are nil."
  (if (fboundp 'json-parse-buffer)
      (json-parse-buffer :object-type 'alist :null-object nil
                         :false-object nil)
    ;; Before Emacs 30, it was optional.
    (require 'json)
    (defvar json-array-type) (defvar json-object-type) (defvar json-key-type)
    (defvar json-null) (defvar json-false)
    (let ((json-array-type 'vector) (json-object-type 'alist)
          (json-key-type 'symbol) (json-null nil) (json-false nil))
      (json-read))))

(defvar-local eprof-import--json nil
  "The JSON value in this buffer, in a list, or `none'.
The readers look at it one after the other.")

(defun eprof-import--json ()
  "Return the JSON value that the current buffer has, or nil.
It is an object or an array, as `eprof-import--parse' returns them.
Arrays may lack their end: programs that write traces can stop before."
  (unless eprof-import--json
    (save-excursion
      (goto-char (point-min))
      (skip-chars-forward " \t\r\n\ufeff")
      (setq eprof-import--json
            (let ((start (point)))
              (or (and (memq (char-after) '(?{ ?\[))
                       (condition-case nil
                           (list (eprof-import--parse))
                         (error
                          (goto-char start)
                          (and (eq (char-after) ?\[)
                               (let ((text (buffer-substring
                                            start (point-max))))
                                 (with-temp-buffer
                                   (insert text)
                                   (skip-chars-backward ", \t\r\n")
                                   (delete-region (point) (point-max))
                                   (insert "]")
                                   (goto-char (point-min))
                                   (ignore-errors
                                     (list (eprof-import--parse)))))))))
                  'none)))))
  (car-safe eprof-import--json))

(defun eprof-import--ref (column index)
  "Return the element of COLUMN at INDEX, or nil if either is missing."
  (and (vectorp column) (integerp index) (< -1 index (length column))
       (aref column index)))

;;; Functions and stacks

(cl-defstruct (eprof-import--builder
               (:constructor eprof-import--make-builder)
               (:copier nil))
  "The functions and stacks found so far in a file.
FUNCTIONS and STACKS are for `eprof-parse-profile', reversed.  PLACES
maps the ids of functions to their (FILE . LINE), if known.  IDS maps
what identifies functions to their ids, NAMES is the set of names taken,
and STACK-IDS maps (PREFIX . FUNCTION) to stack ids."
  functions stacks
  (places (make-hash-table))
  (ids (make-hash-table :test 'equal))
  (names (make-hash-table :test 'equal))
  (stack-ids (make-hash-table :test 'equal)))

(defun eprof-import--file (name)
  "Return file NAME, or what it names if it is a file: URL."
  (if (string-match "\\`file://\\(/.*\\)" name)
      (url-unhex-string (match-string 1 name))
    name))

(defun eprof-import--add-function (builder name group file line kind)
  "Return the id in BUILDER of a function, adding it if it is new."
  (let* ((ids (eprof-import--builder-ids builder))
         (names (eprof-import--builder-names builder))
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
                (eprof-import--builder-functions builder))
          (prog1 (puthash key (hash-table-count ids) ids)
            (when file
              (eprof-import--add-place builder (gethash key ids)
                                       (eprof-import--file file) line)))))))

(defun eprof-import--add-place (builder function file line)
  "Say in BUILDER that FUNCTION, an id, is in FILE, and has LINE, or nil.
If more than one of its lines is known, keep the first one in the file,
as it is the closest to its start."
  (let* ((places (eprof-import--builder-places builder))
         (place (gethash function places)))
    (cond ((null place) (puthash function (cons file line) places))
          (line (setcdr place (min line (or (cdr place) line)))))))

(defun eprof-import--add-stack (builder prefix function)
  "Return the id in BUILDER of a stack, adding it if it is new.
It is that of FUNCTION called by PREFIX, a stack id or nil."
  (let ((ids (eprof-import--builder-stack-ids builder))
        (key (cons prefix function)))
    (or (gethash key ids)
        (progn
          (push (list function prefix) (eprof-import--builder-stacks builder))
          (puthash key (hash-table-count ids) ids)))))

(defun eprof-import--locations (builder directory)
  "Return the locations of BUILDER's functions, or nil if none is known.
See `eprof-import--tables' for DIRECTORY."
  (let ((places (eprof-import--builder-places builder)))
    (and (> (hash-table-count places) 0)
         (cl-loop
          for id below (hash-table-count (eprof-import--builder-ids builder))
          for (file . line) = (gethash id places)
          for full = (and file directory (expand-file-name file directory))
          collect (and file
                       (append
                        (list :file (if (and full (file-exists-p full))
                                        full
                                      file))
                        (and line (list :line line))))))))

(defun eprof-import--tables (builder &optional directory)
  "Return the properties of BUILDER's tables for `eprof-parse-profile'.
If DIRECTORY is given, the names of files may be relative to it."
  (list :functions (reverse (eprof-import--builder-functions builder))
        :locations (eprof-import--locations builder directory)
        :stacks (reverse (eprof-import--builder-stacks builder))))

;;; Samples

(defun eprof-import--unique-names (names)
  "Return NAMES, a list of strings, with numbers added to repeated ones."
  (let ((taken (make-hash-table :test 'equal)))
    (mapcar (lambda (name)
              (let ((unique name) (n 1))
                (while (gethash unique taken)
                  (setq n (1+ n)
                        unique (format "%s <%d>" name n)))
                (puthash unique t taken)
                unique))
            names)))

(defun eprof-import--samples (threads timed)
  "Return the properties of the samples of THREADS for `eprof-parse-profile'.
THREADS is a list with a list of samples for each, in order, which are
lists (STACK TIME COUNT CPU-TIME).  See `eprof-import--merged-samples'."
  (eprof-import--merged-samples
   (cl-loop for samples in threads
            for thread from 0
            nconc (mapcar (lambda (sample) (cons thread sample)) samples))
   timed))

(defun eprof-import--merged-samples (samples timed &optional sorted)
  "Return the properties of SAMPLES for `eprof-parse-profile'.
SAMPLES is a list of (THREAD STACK TIME COUNT CPU-TIME).  Times are in
microseconds, and unused unless TIMED is non-nil, and CPU-TIME is nil if
unknown.  Those of each thread must be in order, or else SORTED be the
same samples in order."
  (let ((counts (make-hash-table :test 'equal)) (order '())
        (timeline '()) (times '()) (cpu-times '()))
    (cl-loop for (thread stack _ count) in samples
             for key = (cons stack thread)
             do (unless (gethash key counts) (push key order))
             (cl-incf (gethash key counts 0) count))
    (when timed
      (cl-loop for (thread stack time count cpu) in (or sorted samples)
               do (push (list stack thread count) timeline)
               (dotimes (_ count)
                 (push time times)
                 (push cpu cpu-times))))
    (unless order
      (user-error "This profile has no samples"))
    (list :samples (mapcar (lambda (key)
                             (list (car key) (cdr key) (gethash key counts)))
                           (nreverse order))
          :timeline (nreverse timeline)
          :wall-times (nreverse times)
          :cpu-times (and (cl-some #'identity cpu-times)
                          (nreverse cpu-times)))))

;;; Recordings of every call
;;
;; Some files have how long each stack lasted, rather than samples.  Our
;; views count samples, so these are made from it, as a profiler that
;; interrupts the program regularly would have.

(defun eprof-import--interval (total)
  "Return an interval to sample TOTAL microseconds at, in microseconds.
It is a round number, and gives 5000 samples or a few more."
  (let* ((exact (max 1.0 (/ total 5000.0)))
         (power (expt 10 (floor (log exact 10)))))
    (cond ((>= exact (* 5 power)) (* 5 power))
          ((>= exact (* 2 power)) (* 2 power))
          (t power))))

(defun eprof-import--sample-slices (slices interval)
  "Return the samples of SLICES, taken every INTERVAL.
SLICES are lists (STACK START END), in order, of times in microseconds,
whose STACK is nil if nothing ran.  The samples are as for
`eprof-import--samples'."
  (let ((rest 0.0) (samples '()))
    (cl-loop for (stack start end) in slices
             do (when stack
                  ;; Keep what is left, so that many short slices count.
                  (let* ((exact (+ rest (/ (- end start) (float interval))))
                         (count (max 0 (round exact))))
                    (setq rest (- exact count))
                    (cl-loop for i from 1 to count
                             do (push (list stack
                                            (round (+ start
                                                      (/ (* i (- end start))
                                                         (float count))))
                                            1)
                                      samples)))))
    (nreverse samples)))

(provide 'eprof-import)

;;; eprof-import.el ends here
