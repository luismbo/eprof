;;; eprof-demo.el --- A recorded profile to explore  -*- lexical-binding: t; -*-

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

;; `M-x eprof-demo' shows demo/eprof-demo.sprof, a profile of the Common Lisp
;; program in demo/eprof-demo.lisp.  It was recorded with a version of SBCL's
;; profiler that keeps the time of each sample, and markers, so all of the
;; views have something to show.  Nothing is run.
;;
;; Some things to try:
;;
;; - In the stack chart, `4', follow the "main" thread's phases: "warm up",
;;   "crunch numbers", "hash and recurse" and so on are markers.
;; - The demo starts with the "main" thread: choose another, or all of them,
;;   with `T'.
;; - In the timeline, select the time that "server" works on one request,
;;   and see what it did in the call tree.  It mostly sleeps.
;; - In the marker table, `7', compare the garbage collections, and find the
;;   calls of HANDLE-REQUEST that were left with a non-local exit.
;; - In the flame graph, `2', FIB is a tower: collapse its recursion with
;;   `x r'.  Do it to DEEP-WALK too.
;; - Show the source of a function of the program with `v'.
;;
;; `M-x eprof-emacs-demo' profiles an Emacs Lisp program instead.

;;; Code:

(require 'cl-lib)
(require 'eprof)

(defconst eprof-demo--directory
  (expand-file-name "demo" (file-name-directory
                            (or load-file-name buffer-file-name
                                (locate-library "eprof-demo"))))
  "Where the demo's profile and program are.")

(defun eprof-demo--locations (functions)
  "Return the source locations of FUNCTIONS, for those of the demo program.
FUNCTIONS are as `eprof-parse-profile' takes them."
  (let ((file (expand-file-name "eprof-demo.lisp" eprof-demo--directory)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (cl-loop
         with case-fold-search = t
         for (name) in functions
         collect (and (string-match "\\`SPROF-DEMO::?\\([^ ]+\\)\\'" name)
                      (progn
                        (goto-char (point-min))
                        (re-search-forward
                         (format "^(defun %s " (regexp-quote
                                                (match-string 1 name)))
                         nil t))
                      (list :file file :line (line-number-at-pos))))))))

(defun eprof-demo--profile ()
  "Return the demo's profile."
  (let ((file (expand-file-name "eprof-demo.sprof" eprof-demo--directory)))
    (unless (file-exists-p file)
      (user-error "The demo's profile is missing: %s" file))
    (let ((data (with-temp-buffer
                  (insert-file-contents file)
                  (read (current-buffer)))))
      (eprof-parse-profile
       (plist-put data :locations
                  (eprof-demo--locations (plist-get data :functions)))))))

;;;###autoload
(defun eprof-demo ()
  "Show a recorded profile, to try the profile views.
It is of a Common Lisp program with three threads, and has the times of
samples, and markers.  The commentary of eprof-demo.el suggests what to
look at.  This also turns the timeline on, as \\<eprof-view-common-map>\
\\[eprof-timeline] in the views does.

See `eprof-emacs-demo' for a demo that profiles Emacs Lisp."
  (interactive)
  (let ((profile (eprof-demo--profile)))
    (setq eprof-show-timeline t)
    (eprof-add-profile profile :name "demo")
    ;; The other threads mostly wait.
    (setf (eprof-state-thread eprof--last-state)
          (cl-position "main" (eprof-profile-threads profile) :test #'equal))
    (eprof--show 'tree eprof--last-state)))

(provide 'eprof-demo)

;;; eprof-demo.el ends here
