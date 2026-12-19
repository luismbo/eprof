;;; eprof-emacs.el --- Profiles of Emacs, from its own profiler -*- lexical-binding: t; -*-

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

;; Shows the profiles of Emacs's native profiler (see `profiler-start')
;; in eprof's views: `M-x eprof-profiler-report' instead of
;; `profiler-report'.  `eprof-find-file' also opens the profiles that
;; `profiler-report-write-profile' saves.
;;
;; Emacs's profiler counts how often it saw each backtrace, of which it
;; only keeps the innermost frames: 16 by default, or
;; `profiler-max-stack-depth'.  As `profiler-report' does, this looks for
;; the missing frames in other backtraces: see `eprof-emacs--parents'.
;; Those not found are shown as a frame named "…".
;;
;; CPU profiles count samples, one every `profiler-sampling-interval'
;; nanoseconds, and memory profiles count the bytes allocated.  The profiler records neither when samples were taken
;; nor threads, so there is no timeline or stack chart.
;;
;; Functions are grouped by the library that defines them.  Those defined
;; in C are of kind :foreign, and garbage collections, of kind :gc.

;;; Code:

(require 'cl-lib)
(require 'eprof)
(require 'profiler)

(declare-function help-fns-function-name "help-fns")
(declare-function find-function-noselect "find-func")
(declare-function find-lisp-object-file-name "help-fns")

(cl-defstruct (eprof-emacs-backend
               (:constructor eprof-emacs--make-backend (type))
               (:copier nil))
  "Where a profile of this Emacs came from.
TYPE is `cpu' or `memory' for a profile of the native profiler's current
log, or nil for one loaded from a file."
  type)

(defun eprof-emacs--entry-name (entry)
  "Return the name of ENTRY, a function in a backtrace of the profiler."
  (cond ((symbolp entry) (symbol-name entry))
        ((stringp entry) entry)
        (t (require 'help-fns)
           (if (fboundp 'help-fns-function-name)
               (substring-no-properties (help-fns-function-name entry))
             (format "%S" entry)))))

(defun eprof-emacs--describe (entry)
  "Return the (NAME GROUP KIND) of ENTRY, a function in a backtrace."
  (let ((name (eprof-emacs--entry-name entry)))
    (cond ((equal name "Automatic GC") (list name nil :gc))
          ((string-prefix-p "[" name) (list name nil :unknown))
          ((not (and (symbolp entry) (fboundp entry)))
           (list name nil :elisp))
          (t
           (let ((function (indirect-function entry)))
             (if (and (subrp function)
                      (not (and (fboundp 'native-comp-function-p)
                                (native-comp-function-p function)))
                      (not (and (fboundp 'subr-native-elisp-p)
                                (subr-native-elisp-p function))))
                 (list name nil :foreign)
               (list name (eprof-emacs--library entry) :elisp)))))))

(defun eprof-emacs--library (symbol)
  "Return the name of the library that defines function SYMBOL, or nil."
  (let ((file (ignore-errors (symbol-file symbol 'defun))))
    (and file
         (let ((base (file-name-nondirectory file)))
           (while (string-match "\\.\\(?:el\\|elc\\|eln\\|gz\\)\\'" base)
             (setq base (substring base 0 (match-beginning 0))))
           base))))

(defun eprof-emacs--full-p (backtrace)
  "Whether BACKTRACE uses all of its slots, so may lack its outer frames."
  (and (> (length backtrace) 0)
       (aref backtrace (1- (length backtrace)))
       t))

(defun eprof-emacs--parents (backtraces)
  "Find where the outer frames missing from BACKTRACES are.
Each of them is a vector of function ids, innermost first, padded with
nil.  Return a hash table from those that are full to (INDEX . PARENT):
the frames of PARENT, another of them, after INDEX are the callers of the
full one.  It is a guess, the same that `profiler-report' makes: PARENT
also calls the full one's outermost function, and agrees with it on as
many of the next frames as possible."
  (let ((users (make-hash-table))       ; function -> ((INDEX . BACKTRACE)...)
        (parents (make-hash-table :test 'eq)))
    (dolist (backtrace backtraces)
      (dotimes (i (1- (length backtrace)))
        (let ((f (aref backtrace i)))
          (when f (push (cons i backtrace) (gethash f users))))))
    (dolist (backtrace backtraces)
      (when (eprof-emacs--full-p backtrace)
        (let* ((last (1- (length backtrace)))
               (best nil)
               (best-length 0))
          (dolist (user (gethash (aref backtrace last) users))
            (let ((length 1) (i (1- (car user))) (parent (cdr user)))
              (while (and (>= i 0) (< length (1+ last))
                          (eql (aref parent i)
                               (aref backtrace (- last length))))
                (setq length (1+ length) i (1- i)))
              (when (and (> length best-length)
                         ;; Don't go around in circles.
                         (let ((ancestor parent))
                           (while (and ancestor (not (eq ancestor backtrace)))
                             (setq ancestor (cdr (gethash ancestor parents))))
                           (null ancestor)))
                (setq best user best-length length))))
          (when best (puthash backtrace best parents)))))
    parents))

(defun eprof-emacs--stack (backtrace parents root-p)
  "Return the frames of BACKTRACE, outermost first, and those of its PARENTS.
See `eprof-emacs--parents'.  The list starts with nil if frames are still
missing.  ROOT-P tells whether a function has no callers."
  (let ((stack (cl-remove nil (reverse (append backtrace nil))))
        (current backtrace)
        (parent nil))
    (while (setq parent (gethash current parents))
      (setq current (cdr parent)
            stack (nconc (cl-remove nil (nreverse
                                         (append (substring current
                                                            (1+ (car parent)))
                                                 nil)))
                         stack)))
    (if (and (eprof-emacs--full-p current)
             (not (funcall root-p (car stack))))
        (cons nil stack)
      stack)))

(defun eprof-emacs--profile-data (log type)
  "Return LOG, a log of Emacs's profiler, as a plist for eprof.
TYPE is `cpu' or `memory'."
  (let ((function-ids (make-hash-table :test 'equal))
        (functions '())
        (stack-ids (make-hash-table :test 'equal))
        (stacks '())
        (counts (make-hash-table))
        (order '())
        (backtraces '()))
    (cl-labels ((add-function (name description)
                  (or (gethash name function-ids)
                      (progn
                        (push (or description (list name nil :unknown))
                              functions)
                        (puthash name (hash-table-count function-ids)
                                 function-ids))))
                (function-id (entry)
                  (let ((name (eprof-emacs--entry-name entry)))
                    (or (gethash name function-ids)
                        (add-function name (eprof-emacs--describe entry)))))
                (stack-id (prefix f)
                  (let ((key (cons prefix f)))
                    (or (gethash key stack-ids)
                        (progn
                          (push (list f prefix) stacks)
                          (puthash key (hash-table-count stack-ids)
                                   stack-ids))))))
      (maphash (lambda (backtrace count)
                 (when (> count 0)
                   (push (cons (vconcat (mapcar (lambda (entry)
                                                  (and entry
                                                       (function-id entry)))
                                                backtrace))
                               count)
                         backtraces)))
               log)
      (setq backtraces (nreverse backtraces))
      (let ((parents (eprof-emacs--parents (mapcar #'car backtraces)))
            (top (gethash "normal-top-level" function-ids)))
        (pcase-dolist (`(,backtrace . ,count) backtraces)
          (let ((stack nil))
            (dolist (f (eprof-emacs--stack backtrace parents
                                           (lambda (f) (eql f top))))
              (setq stack (stack-id stack (or f (add-function "…" nil)))))
            (when stack
              (unless (gethash stack counts) (push stack order))
              (cl-incf (gethash stack counts 0) count)))))
      (list :source :emacs
            :product (format "GNU Emacs %s" emacs-version)
            :mode (if (eq type 'memory) :alloc :cpu)
            :interval (and (eq type 'cpu)
                           (/ (or profiler-sampling-interval 1000000) 1e9))
            :unit (if (eq type 'memory) 'bytes 'samples)
            :group-label "library"
            :threads '("Emacs")
            :functions (nreverse functions)
            :stacks (nreverse stacks)
            :samples (mapcar (lambda (stack)
                               (list stack 0 (gethash stack counts)))
                             (nreverse order))))))

(defun eprof-emacs--running-p (type)
  "Whether the profiler is making a profile of TYPE, `cpu' or `memory'."
  (if (eq type 'cpu)
      (and (fboundp 'profiler-cpu-running-p) (profiler-cpu-running-p))
    (profiler-memory-running-p)))

(defun eprof-emacs--recorded-p (type)
  "Whether the profiler has, or is making, a profile of TYPE."
  (or (if (eq type 'cpu) profiler-cpu-log profiler-memory-log)
      (eprof-emacs--running-p type)))

(defun eprof-emacs--profile (type)
  "Return the profiler's last profile of TYPE, `cpu' or `memory'.
If it is running, take what it recorded so far: it then starts another."
  (unless (eprof-emacs--recorded-p type)
    (user-error "No %s profile recorded: use M-x profiler-start"
                (if (eq type 'cpu) "CPU" "memory")))
  ;; Reading the log of a running profiler empties it, so do it once, and
  ;; keep it where `profiler-report' does.
  (let ((log (if (eq type 'cpu)
                 (if (eprof-emacs--running-p 'cpu)
                     (setq profiler-cpu-log (profiler-cpu-log))
                   profiler-cpu-log)
               (if (eprof-emacs--running-p 'memory)
                   (setq profiler-memory-log (profiler-memory-log))
                 profiler-memory-log))))
    (eprof-parse-profile (eprof-emacs--profile-data log type))))

;;;###autoload
(defun eprof-profiler-report (&optional type)
  "Show the profile that Emacs's profiler recorded, in eprof's views.
Start profiling with `profiler-start', and stop with `profiler-stop'.  If
the profiler is still running, show what it recorded since the last
report, as `profiler-report' does.

TYPE is `cpu' or `memory'.  Interactively, if both were recorded, it is
`cpu', or with a prefix argument, ask for it."
  (interactive
   (list (and current-prefix-arg
              (intern (completing-read "Profile: " '("cpu" "memory") nil t)))))
  (let ((type (or type
                  (if (and (not (eprof-emacs--recorded-p 'cpu))
                           (eprof-emacs--recorded-p 'memory))
                      'memory
                    'cpu))))
    (eprof-show (eprof-emacs--profile type)
                :name (format "emacs %s" type)
                :backend (eprof-emacs--make-backend type))))

;;;###autoload
(defun eprof-emacs-read-file (_file)
  "Read the current buffer, a profile saved by Emacs's profiler, or nil.
Those are what `profiler-report-write-profile' writes: see
`eprof-file-readers'."
  (goto-char (point-min))
  (when (looking-at-p "[ \t\n]*\\[profiler-profile ")
    (let ((data (read (current-buffer))))
      (when (and (vectorp data) (eq (aref data 0) 'profiler-profile))
        (when (profiler-profile-diff-p data)
          (user-error "eprof can't show comparisons of two profiles"))
        (eprof-parse-profile
         (eprof-emacs--profile-data (profiler-profile-log data)
                                    (profiler-profile-type data)))))))

;;; The backend

(defun eprof-emacs--function-symbol (profile id)
  "Return function ID of PROFILE as a symbol defined in this Emacs, or nil."
  (let* ((function (aref (eprof-profile-functions profile) id))
         (symbol (intern-soft (car function))))
    (and symbol (fboundp symbol) (not (memq (nth 2 function) '(:gc :unknown)))
         symbol)))

(cl-defmethod eprof-backend-fetch ((backend eprof-emacs-backend) continuation)
  (let ((type (or (eprof-emacs-backend-type backend)
                  (user-error "This profile was loaded from a file"))))
    (funcall continuation (eprof-emacs--profile type))))

(cl-defmethod eprof-backend-show-source ((_backend eprof-emacs-backend)
                                         profile id)
  "Show the definition of the function in this Emacs."
  (let ((symbol (or (eprof-emacs--function-symbol profile id)
                    (user-error "No function of that name in this Emacs"))))
    (require 'find-func)
    (let ((place (condition-case err
                     (find-function-noselect symbol t)
                   (error (user-error "%s" (error-message-string err))))))
      (pop-to-buffer (car place))
      (when (cdr place) (goto-char (cdr place))))))

(cl-defmethod eprof-backend-disassemble ((_backend eprof-emacs-backend)
                                         profile id)
  (let ((symbol (or (eprof-emacs--function-symbol profile id)
                    (user-error "No function of that name in this Emacs"))))
    (disassemble symbol)))

(cl-defmethod eprof-backend-file-lines ((_backend eprof-emacs-backend)
                                        profile)
  (require 'help-fns)
  (vconcat
   (cl-loop for id below (length (eprof-profile-functions profile))
            collect (let* ((symbol (eprof-emacs--function-symbol profile id))
                           (file (and symbol
                                      (ignore-errors
                                        (find-lisp-object-file-name
                                         symbol (symbol-function symbol))))))
                      (and (stringp file) (cons file nil))))))

(cl-defmethod eprof-backend-help ((_backend eprof-emacs-backend) topic)
  (pcase topic
    (`no-times "Emacs's profiler counts samples, but does not record \
when it takes them.")
    ((or `no-markers `markers) "Emacs's profiler does not record markers.")))

;;;###autoload
(defun eprof-emacs-file-backend (_profile)
  "Return the backend of a profile of Emacs loaded from a file.
See `eprof-source-backends'."
  (eprof-emacs--make-backend nil))

(provide 'eprof-emacs)

;;; eprof-emacs.el ends here
