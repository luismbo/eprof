;;; eprof-folded.el --- Read folded stacks  -*- lexical-binding: t; -*-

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

;; Reads folded (or collapsed) stacks, for `eprof-find-file'.  It is the
;; format that flamegraph.pl and similar tools read, and that the
;; stackcollapse scripts, inferno, async-profiler, py-spy, rbspy and
;; others write: a line of text for each stack, with its frames, outermost
;; first, separated by semicolons, then a space and a count.
;;
;;   main;parse;read_char 12
;;
;; The format says nothing else: neither what the counts are, nor threads
;; or times.  Some programs put more in the names of frames, of which this
;; understands:
;;
;;   name_[k]             a function of the kernel
;;   name_[i]             an inlined function
;;   [library.so]         an unknown function of a library
;;   library`name         a function of a library, from DTrace
;;   name (file.py:12)    a line of a function, from py-spy
;;   name - file.rb:12    the same, from rbspy

;;; Code:

(require 'cl-lib)
(require 'eprof)

(defconst eprof-folded--line-regexp
  "^\\(.*[^ \t\r\n]\\)[ \t]+\\([0-9]+\\(?:\\.[0-9]*\\)?\\)[ \t\r]*$"
  "Matches a line of folded stacks: the stack, and its count.")

(defconst eprof-folded--source-regexp
  "\\`\\(.+?\\)\\( (\\| - \\)\\([^():]+\\.[a-z]+\\):\\([0-9]+\\))?\\'"
  "Matches a frame with a source line: function, separator, file, line.")

(defun eprof-folded--frame (frame)
  "Return (NAME GROUP KIND FILE LINE) for FRAME, a string.
The last two are nil unless FRAME has them.  Frames of the same name are
the same function, so the name keeps what tells functions apart."
  (cond
   ((string-match eprof-folded--source-regexp frame)
    ;; Lines of the same function are the same function.
    (let* ((name (match-string 1 frame))
           (separator (match-string 2 frame))
           (file (match-string 3 frame))
           (line (string-to-number (match-string 4 frame))))
      (list (concat name separator file (if (equal separator " (") ")" ""))
            file :code file line)))
   ((string-suffix-p "_[k]" frame) (list frame "kernel" :foreign))
   ((and (string-suffix-p "_[i]" frame) (> (length frame) 4))
    (eprof-folded--frame (substring frame 0 -4)))
   ((string-match "\\`\\[\\(.*\\)\\]\\'" frame)
    (let ((inside (match-string 1 frame)))
      (list frame
            (and (string-match-p "\\.\\(?:so\\|dylib\\|dll\\)\\_>" inside)
                 inside)
            :unknown)))
   ((string-match "\\`\\([^`]+\\)`." frame)
    (list frame (match-string 1 frame) :code))
   (t (list frame nil :code))))

(defun eprof-folded--p (file)
  "Whether the current buffer, with the contents of FILE, has folded stacks.
If the name of FILE does not say so, all of its lines must look like it."
  (or (let ((case-fold-search t))
        (string-match-p "\\.\\(?:folded\\|collapsed\\)\\(?:\\.[a-z0-9]+\\)?\\'"
                        file))
      (save-excursion
        (goto-char (point-min))
        (and (re-search-forward "^[^#; \t\n][^\n]*;" nil t)
             (progn
               (goto-char (point-min))
               (while (and (not (eobp))
                           (looking-at-p
                            (concat "[ \t\r]*$\\|#\\|"
                                    eprof-folded--line-regexp)))
                 (forward-line 1))
               (eobp))))))

;;;###autoload
(defun eprof-folded-read-file (file)
  "Read folded stacks from the current buffer, the contents of FILE.
Return a profile, or nil if it has something else: see
`eprof-file-readers'."
  (when (eprof-folded--p file)
    (let ((frame-ids (make-hash-table :test 'equal)) ; as in the file
          (function-ids (make-hash-table :test 'equal))
          (functions '())
          (places (make-hash-table))    ; function -> (FILE . LINE)
          (stack-ids (make-hash-table :test 'equal))
          (stacks '())
          (counts (make-hash-table))
          (order '())
          (skipped 0)
          (comparison t))
      (cl-labels
          ((function-id (frame)
             (or (gethash frame frame-ids)
                 (pcase-let* ((`(,name ,group ,kind ,source ,line)
                               (eprof-folded--frame frame))
                              (id (gethash name function-ids)))
                   (unless id
                     (setq id (hash-table-count function-ids))
                     (puthash name id function-ids)
                     (push (list name group kind) functions))
                   (when source
                     ;; The first line known is the closest to the start.
                     (let ((place (gethash id places)))
                       (if place
                           (setcdr place (min (cdr place) line))
                         (puthash id (cons source line) places))))
                   (puthash frame id frame-ids))))
           (stack-id (prefix f)
             (let ((key (cons prefix f)))
               (or (gethash key stack-ids)
                   (progn
                     (push (list f prefix) stacks)
                     (puthash key (hash-table-count stack-ids)
                              stack-ids))))))
        (goto-char (point-min))
        (while (not (eobp))
          (cond
           ((looking-at eprof-folded--line-regexp)
            (let ((frames (match-string-no-properties 1))
                  (count (round (string-to-number (match-string 2))))
                  (stack nil))
              (unless (eq (char-after) ?#)
                (when comparison
                  (setq comparison
                        (string-match-p "[ \t][0-9]+\\(?:\\.[0-9]*\\)?\\'"
                                        frames)))
                (when (> count 0)
                  (dolist (frame (split-string frames ";" t "[ \t]+"))
                    (setq stack (stack-id stack (function-id frame))))
                  (when stack
                    (unless (gethash stack counts) (push stack order))
                    (cl-incf (gethash stack counts 0) count))))))
           ((not (looking-at-p "[ \t\r]*$\\|#"))
            (setq skipped (1+ skipped))))
          (forward-line 1)))
      (cond ((null order)
             (user-error "%s has no folded stacks" file))
            (comparison
             (user-error "%s compares two profiles, which eprof can't show"
                         file)))
      (when (> skipped 0)
        (message "Skipped %d lines of %s that are not folded stacks"
                 skipped (file-name-nondirectory file)))
      (eprof-parse-profile
       (list :source :folded
             :mode :samples
             :group-label (if (zerop (hash-table-count places))
                              "library"
                            "file")
             :threads '("all")
             :functions (nreverse functions)
             :stacks (nreverse stacks)
             :samples (mapcar (lambda (stack)
                                (list stack 0 (gethash stack counts)))
                              (nreverse order))
             :locations
             (and (> (hash-table-count places) 0)
                  (cl-loop
                   for id below (hash-table-count function-ids)
                   for place = (gethash id places)
                   collect
                   (and place
                        ;; Relative names may be relative to the profile.
                        (let ((full (expand-file-name
                                     (car place)
                                     (file-name-directory
                                      (expand-file-name file)))))
                          (list :file (if (file-exists-p full)
                                          full
                                        (car place))
                                :line (cdr place)))))))))))

(provide 'eprof-folded)

;;; eprof-folded.el ends here
