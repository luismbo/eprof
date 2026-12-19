;;; eprof-speedscope.el --- Read profiles of speedscope  -*- lexical-binding: t; -*-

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

;; Reads the profiles that speedscope saves, and that py-spy, rbspy and
;; others write in its format, for `eprof-find-file'.  eprof.el writes it.
;;
;; The format is described in <https://github.com/jlfwong/speedscope>, in
;; src/lib/file-format-spec.ts.  A file has profiles, which are usually
;; threads, and are shown as such.  They are of two types: "sampled", with
;; stacks and how much each weighs, and "evented", with the start and end
;; of each call.

;;; Code:

(require 'cl-lib)
(require 'eprof)
(require 'eprof-import)

(defconst eprof-speedscope--units
  '(("nanoseconds" . 0.001) ("microseconds" . 1.0) ("milliseconds" . 1000.0)
    ("seconds" . 1000000.0))
  "The units of time, in microseconds.")

(defun eprof-speedscope--functions (builder frames)
  "Add FRAMES, those of the file, to BUILDER, and return a vector of ids."
  (cl-map 'vector
          (lambda (frame)
            (let* ((name (or (alist-get 'name frame) "(anonymous)"))
                   (file (alist-get 'file frame))
                   (file (and (stringp file) (not (equal file "")) file))
                   (line (alist-get 'line frame))
                   ;; Not every "file" is one: eprof has groups there.
                   (path (and file (or line (string-match-p "[/\\\\.]" file))
                              file)))
              (eprof-import--add-function
               builder name
               (and file (if path (file-name-nondirectory path) file))
               path (and (integerp line) (> line 0) line)
               (if (string-match-p "\\`(garbage collect\\(?:ion\\|or\\))\\'"
                                   name)
                   :gc
                 :code))))
          frames))

(defun eprof-speedscope--sampled (builder functions profile)
  "Return the slices of PROFILE, a \"sampled\" one, in its unit.
They are as for `eprof-import--sample-slices', with stacks added to
BUILDER.  FUNCTIONS maps frames to function ids."
  (let ((now (or (alist-get 'startValue profile) 0)))
    (cl-loop for frames across (alist-get 'samples profile)
             for weight across (alist-get 'weights profile)
             for stack = nil
             do (cl-loop for frame across frames
                         do (setq stack (eprof-import--add-stack
                                         builder stack
                                         (aref functions frame))))
             collect (list stack now (setq now (+ now (max 0 weight)))))))

(defun eprof-speedscope--evented (builder functions profile)
  "Return the slices of PROFILE, an \"evented\" one, in its unit.
BUILDER and FUNCTIONS are as for `eprof-speedscope--sampled'."
  (let ((now (or (alist-get 'startValue profile) 0))
        ;; Innermost first, as (FRAME . STACK).
        (open '()) (slices '()))
    (cl-flet ((advance (at)
                (when (> at now)
                  (push (list (cdar open) now at) slices)
                  (setq now at))))
      (cl-loop for event across (alist-get 'events profile)
               for frame = (alist-get 'frame event)
               do (advance (alist-get 'at event))
               (if (equal (alist-get 'type event) "O")
                   (push (cons frame
                               (eprof-import--add-stack
                                builder (cdar open) (aref functions frame)))
                         open)
                 ;; Calls inside this one can't outlive it.
                 (let ((this (cl-member frame open :key #'car)))
                   (when this (setq open (cdr this))))))
      (advance (or (alist-get 'endValue profile) now)))
    (nreverse slices)))

(defun eprof-speedscope--sample-interval (weights)
  "Return the interval at which samples with WEIGHTS were taken, or nil.
WEIGHTS is a list of numbers.  It is nil if they differ too much."
  (let* ((weights (sort (cl-remove-if-not #'cl-plusp weights) #'<))
         (count (length weights))
         (median (and weights (nth (/ count 2) weights))))
    (and median
         (>= (cl-count-if (lambda (weight)
                            (< (* 0.7 median) weight (* 1.3 median)))
                          weights)
             (* 0.9 count))
         median)))

(defun eprof-speedscope--profile-data (json)
  "Return JSON, a parsed file, as a plist for eprof."
  (let* ((builder (eprof-import--make-builder))
         (functions (eprof-speedscope--functions
                     builder (alist-get 'frames (alist-get 'shared json))))
         (profiles (append (alist-get 'profiles json) nil))
         (units (delete-dups (mapcar (lambda (profile)
                                       (or (alist-get 'unit profile) "none"))
                                     profiles)))
         (scales (mapcar (lambda (unit)
                           (cdr (assoc unit eprof-speedscope--units)))
                         units))
         (timed (and scales (not (memq nil scales))))
         (evented nil))
    (when (and (cdr units) (not timed))
      (user-error "The profiles in this file are in different units: %s"
                  (string-join units ", ")))
    (let* ((threads
            (cl-loop
             for profile in profiles
             for scale = (and timed
                              (cdr (assoc (alist-get 'unit profile)
                                          eprof-speedscope--units)))
             for slices = (if (equal (alist-get 'type profile) "evented")
                              (progn (setq evented t)
                                     (eprof-speedscope--evented
                                      builder functions profile))
                            (eprof-speedscope--sampled
                             builder functions profile))
             do (when scale
                  (dolist (slice slices)
                    (setf (nth 1 slice) (* scale (nth 1 slice))
                          (nth 2 slice) (* scale (nth 2 slice)))))
             collect slices))
           (base (or (cl-loop for slices in threads
                              when slices minimize (nth 1 (car slices)))
                     0))
           (interval 1))
      (when timed
        (setq interval
              (or (and (not evented)
                       (eprof-speedscope--sample-interval
                        (cl-loop for slices in threads
                                 nconc (cl-loop for (stack start end) in slices
                                                when stack
                                                collect (- end start)))))
                  (eprof-import--interval
                   (cl-loop for slices in threads
                            maximize (cl-loop for (stack start end) in slices
                                              when stack
                                              sum (- end start))))))
        (dolist (slices threads)
          (dolist (slice slices)
            (cl-decf (nth 1 slice) base)
            (cl-decf (nth 2 slice) base))))
      (append
       (list :source :speedscope
             :product (alist-get 'exporter json)
             :mode (cond ((equal units '("bytes")) :alloc)
                         (evented :time)
                         (t :samples))
             :unit (if (equal units '("bytes")) 'bytes 'samples)
             :interval (and timed (/ interval 1000000.0))
             :group-label "file"
             :threads (eprof-import--unique-names
                       (mapcar (lambda (profile)
                                 (or (alist-get 'name profile) "?"))
                               profiles)))
       (eprof-import--samples
        (mapcar (lambda (slices)
                  (if timed
                      (eprof-import--sample-slices slices interval)
                    (eprof-speedscope--counts slices)))
                threads)
        timed)
       (eprof-import--tables builder)))))

(defun eprof-speedscope--counts (slices)
  "Return SLICES, of a profile without times, as samples."
  (let ((rest 0))
    (cl-loop for (stack start end) in slices
             for exact = (if stack (+ rest (- end start)) 0)
             for count = (max 0 (round exact))
             when stack do (setq rest (- exact count))
             when (and stack (> count 0)) collect (list stack nil count))))

;;;###autoload
(defun eprof-speedscope-read-file (_file)
  "Read a profile in speedscope's format in the current buffer.
Return nil if it is something else: see `eprof-file-readers'."
  (let* ((json (eprof-import--json))
         (schema (and (consp json) (alist-get '$schema json))))
    (when (and (stringp schema) (string-match-p "speedscope" schema)
               (vectorp (alist-get 'profiles json)))
      (eprof-parse-profile (eprof-speedscope--profile-data json)))))

(provide 'eprof-speedscope)

;;; eprof-speedscope.el ends here
