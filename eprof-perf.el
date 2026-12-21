;;; eprof-perf.el --- Read the output of perf script  -*- lexical-binding: t; -*-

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

;; Reads the text that `perf script' prints, for `eprof-find-file':
;;
;;   perf record -g PROGRAM
;;   perf script > FILE
;;
;; For each sample, it has a line with the thread, time and event, and
;; then, with -g, the stack, innermost frame first:
;;
;;   nginx  1234/1235 [003] 5180.246721:     250000 cycles:P:
;;           ffffffff81a0 do_syscall_64+0x5b ([kernel.kallsyms])
;;               7f3c1a2b write+0x4f (/usr/lib/libc.so.6)
;;               55d0c3a1 main+0x1d (/usr/sbin/nginx)
;;
;; Which fields there are depends on the version of perf and on options.
;; This needs the thread and the event, and the CPU or the time.  It also
;; reads the source lines that `-F +srcline' adds after frames.
;;
;; Every sample counts as one: the number before the event, how many of
;; them the sample stands for, is ignored, as the stackcollapse scripts do.

;;; Code:

(require 'cl-lib)
(require 'eprof)

(defconst eprof-perf--sample-regexp
  (concat "^[ \t]*\\([^ \t\n#].*?\\)[ \t]+"         ; 1: command
          ;; The groups after this one need their numbers.
          "\\(?:\\(?8:-?[0-9]+\\)/\\)?"             ; 8: process
          "\\(?2:-?[0-9]+\\)[ \t]+"                  ; 2: thread
          "\\(?:"
          "\\[\\(?3:[0-9]+\\)\\]\\(?:[ \t]+[^ \t\n]+\\)??" ; 3: CPU, flags
          "\\(?:[ \t]+\\(?4:[0-9]+\\.[0-9]+\\):\\)?" ; 4: time
          "\\|\\(?5:[0-9]+\\.[0-9]+\\):"             ; 5: time, if no CPU
          "\\)[ \t]+"
          "\\(?:[0-9]+[ \t]+\\)?"                   ; period
          "\\(?6:[^ \t\n]*[a-zA-Z][^ \t\n]*\\):"     ; 6: event
          "\\(?:[ \t]+\\(?7:.*\\)\\)?$")             ; 7: the rest
  "Matches the first line of a sample.")

(defconst eprof-perf--frame-regexp
  "[ \t]*\\([0-9a-f]+\\)[ \t]+\\([^ \t\n].*\\)$"
  "Matches a frame: its address, and then its function and library.")

(defconst eprof-perf--function-regexp
  (concat "\\`\\(.*?\\)\\(?:\\+0x[0-9a-f]+\\)?"
          " (\\([^()]*\\(?: (deleted)\\)?\\))[ \t\r]*\\'")
  "Matches what follows the address in a frame: function, library.")

(defconst eprof-perf--source-regexp
  (concat "[ \t]+\\([^ \t\n].*\\):\\([0-9]+\\)"
          "\\( (inlined)\\)?[ \t\r]*$")
  "Matches the source line of the frame before: file, line, inlined.")

(defun eprof-perf--event-name (event)
  "Return EVENT without what does not change what it counts.
That is the kind of core, as hybrid processors have an event for each,
and modifiers such as those for precision."
  (let ((name (replace-regexp-in-string
               "\\`cpu\\(?:_core\\|_atom\\)?/\\([^/]*\\)/.*\\'" "\\1" event)))
    (replace-regexp-in-string ":[ukhGHpPSDIeW]+\\'" "" name)))

(defun eprof-perf--frame (address text)
  "Return (NAME GROUP KIND) for a frame with ADDRESS and TEXT, strings.
GROUP is `inlined' for an inlined function."
  (if (not (string-match eprof-perf--function-regexp text))
      ;; An inlined function, if source lines are shown: the next line
      ;; says so.
      (list (replace-regexp-in-string "\\+0x[0-9a-f]+\\'" "" (string-trim text))
            nil :code)
    (let* ((name (match-string 1 text))
           (library (match-string 2 text))
           (group (file-name-nondirectory
                   (string-remove-suffix " (deleted)" library)))
           (kernel (or (string-match-p "\\`\\[\\(?:guest\\.\\)?kernel" library)
                       ;; Its modules are in the same half of the addresses.
                       (and (= (length address) 16)
                            (string-prefix-p "ffff" address)
                            (not (equal library "[vsyscall]"))))))
      (when (string-match-p "\\`\\[\\(?:guest\\.\\)?kernel\\|\\`vmlinux" group)
        (setq group "kernel"))
      (cond ((equal library "inlined") (list name 'inlined :code))
            ((member name '("[unknown]" ""))
             (if (member group '("[unknown]" ""))
                 (list "[unknown]" nil :unknown)
               (list (format "[%s]" (string-trim group "\\[" "\\]"))
                     group :unknown)))
            (t (list name
                     (and (not (equal group "[unknown]")) group)
                     (if kernel :foreign :code)))))))

(defun eprof-perf--read-samples ()
  "Return the samples in the current buffer, the output of `perf script'.
They are in order, each (EVENT TIME THREAD COMMAND PID FRAMES): TIME is
in microseconds, or nil, THREAD a thread id, or for the idle threads, a
string, and PID the id of its process, if known: `perf script -F +pid'
tells it.  FRAMES are (NAME GROUP KIND PLACE), outermost first, the same
object for the same line of text.  PLACE is nil, or (FILE . LINE)."
  (let ((cache (make-hash-table :test 'equal))
        (events (make-hash-table :test 'equal))
        (samples '())
        (frames '())
        (sample nil))
    (cl-flet ((finish ()
                (when sample
                  (push (append sample (list frames)) samples))
                (setq sample nil frames '()))
              (frame (address text &optional place)
                (let ((key (cons text place)))
                  (or (gethash key cache)
                      (puthash key (append (eprof-perf--frame address text)
                                           (list place))
                               cache)))))
      (goto-char (point-min))
      (while (not (eobp))
        (cond
         ((memq (char-after) '(?\n ?\r)) (finish))
         ;; Most lines are frames, and begin with a tab and an address.
         ((and sample
               (looking-at eprof-perf--frame-regexp)
               (not (save-match-data
                      (looking-at-p eprof-perf--sample-regexp))))
          (push (frame (match-string-no-properties 1)
                       (match-string-no-properties 2))
                frames))
         ((looking-at eprof-perf--sample-regexp)
          (finish)
          (let ((command (match-string-no-properties 1))
                (thread (string-to-number (match-string 2)))
                (cpu (match-string-no-properties 3))
                (time (or (match-string 4) (match-string 5)))
                (event (match-string-no-properties 6))
                (rest (match-string-no-properties 7))
                (pid (and (match-string 8)
                          (string-to-number (match-string 8)))))
            (setq sample
                  (list (or (gethash event events)
                            (puthash event (eprof-perf--event-name event)
                                     events))
                        (and time (* 1e6 (string-to-number time)))
                        ;; Each CPU has an idle thread, all with id 0.
                        (if (and (eql thread 0) cpu)
                            (format "CPU %d" (string-to-number cpu))
                          thread)
                        command
                        pid))
            ;; Without -g, the function is on the same line.
            (when (and rest
                       (string-match (concat "\\`" eprof-perf--frame-regexp)
                                     rest))
              (let ((address (match-string 1 rest))
                    (text (match-string 2 rest)))
                (when (string-match-p eprof-perf--function-regexp text)
                  (push (frame address text) frames))))))
         ;; The source line of the frame above.
         ((and frames
               (looking-at eprof-perf--source-regexp))
          (let ((place (and (not (equal (match-string 1) "??"))
                            (cons (match-string-no-properties 1)
                                  (string-to-number (match-string 2)))))
                (inlined (match-beginning 3))
                (last (pop frames)))
            (push (let ((key (list last place inlined)))
                    (or (gethash key cache)
                        (puthash key (list (nth 0 last)
                                           (if inlined 'inlined (nth 1 last))
                                           (nth 2 last) place)
                                 cache)))
                  frames))))
        (forward-line 1))
      (finish))
    (nreverse samples)))

(defun eprof-perf--choose-event (samples)
  "Return the name of the event of SAMPLES to show, asking if there are many."
  (let ((counts '()))
    (dolist (sample samples)
      (cl-incf (alist-get (car sample) counts 0 nil #'equal)))
    (setq counts (sort counts (lambda (a b) (> (cdr a) (cdr b)))))
    (if (or (null (cdr counts)) noninteractive)
        (caar counts)
      (let ((completion-extra-properties
             (list :annotation-function
                   (lambda (event)
                     (format "  %d samples"
                             (cdr (assoc event counts)))))))
        (completing-read (format-prompt "Show the samples of event"
                                        (caar counts))
                         counts nil t nil nil (caar counts))))))

(defun eprof-perf--interval (timed)
  "Return the usual time between samples of a thread, in seconds, or nil.
TIMED is a list of (TIME THREAD . REST), in order.  This is the lower
quartile, as a thread that waits has no samples."
  (let ((last (make-hash-table)) (gaps '()))
    (pcase-dolist (`(,time ,thread . ,_) timed)
      (let ((previous (gethash thread last)))
        (when previous (push (- time previous) gaps)))
      (puthash thread time last))
    (and gaps
         (let ((gap (nth (/ (length gaps) 4) (sort gaps #'<))))
           (and (> gap 0) (/ (fround gap) 1e6))))))

(defun eprof-perf--profile-data (samples event directory)
  "Return SAMPLES of EVENT as a plist for eprof.
SAMPLES are as from `eprof-perf--read-samples'.  Source files may be
relative to DIRECTORY."
  (let ((threads (make-hash-table :test 'equal)) ; thread -> (INDEX NAME PID)
        (commands (make-hash-table)) ; thread id -> its last command
        (pids (make-hash-table)) ; the ids of the processes
        (frame-ids (make-hash-table :test 'eq))
        (function-ids (make-hash-table :test 'equal)) ; (NAME . GROUP) -> id
        (names (make-hash-table :test 'equal))
        (functions '())
        (places (make-hash-table))
        (stack-ids (make-hash-table :test 'equal))
        (stacks '())
        (counts (make-hash-table :test 'equal))
        (order '())
        (timed '()))
    (cl-labels
        ((function-id (name group kind)
           (let ((key (cons name group)))
             (or (gethash key function-ids)
                 (let ((unique name))
                   ;; Libraries may have functions of the same name, but
                   ;; the views tell functions apart by name.
                   (when (gethash name names)
                     (setq unique (format "%s (%s)" name (or group "?"))))
                   (puthash unique t names)
                   (push (list unique group kind) functions)
                   (puthash key (hash-table-count function-ids)
                            function-ids)))))
         (frame-id (frame caller-group)
           (pcase-let ((`(,name ,group ,kind ,place) frame))
             (or (gethash frame frame-ids)
                 (let* ((inlined (eq group 'inlined))
                        ;; An inlined function is part of its caller.
                        (id (function-id name (if inlined caller-group group)
                                         kind)))
                   (when place
                     (let ((known (gethash id places)))
                       (if known
                           (setcdr known (min (cdr known) (cdr place)))
                         (puthash id (cons (car place) (cdr place)) places))))
                   (unless inlined (puthash frame id frame-ids))
                   id))))
         (stack-id (prefix f)
           (let ((key (cons prefix f)))
             (or (gethash key stack-ids)
                 (progn
                   (push (list f prefix) stacks)
                   (puthash key (hash-table-count stack-ids) stack-ids))))))
      (pcase-dolist (`(,sample-event ,time ,thread ,command ,pid ,frames)
                     samples)
        (when (equal sample-event event)
          (let ((entry (or (gethash thread threads)
                           (puthash thread
                                    (list (hash-table-count threads) nil nil)
                                    threads)))
                (stack nil)
                (group nil))
            ;; The last name is best: it was another until it called exec.
            (setf (nth 1 entry) (if (stringp thread)
                                    (format "%s, %s" command thread)
                                  (format "%s %d" command thread)))
            (puthash thread command commands)
            (when (and pid (> pid 0))
              (setf (nth 2 entry) pid)
              (puthash pid t pids))
            (dolist (frame (or frames '(("[no stack]" nil :unknown nil))))
              (unless (eq (nth 1 frame) 'inlined) (setq group (nth 1 frame)))
              (setq stack (stack-id stack (frame-id frame group))))
            (let ((key (cons stack (car entry))))
              (unless (gethash key counts) (push key order))
              (cl-incf (gethash key counts 0)))
            (push (list time (car entry) stack) timed)))))
    ;; Samples may be slightly out of order between CPUs.
    (setq timed (and (cl-every #'car timed)
                     (cl-stable-sort (nreverse timed) #'< :key #'car)))
    (let ((start (caar timed))
          (mode (if (string-match-p
                     "\\`\\(?:cpu-\\)?cycles\\|\\`cpu-clock\\|\\`task-clock"
                     event)
                    :cpu
                  :samples)))
      (list :source :perf
            :mode mode
            :interval (and (eq mode :cpu) (eprof-perf--interval timed))
            :group-label "library"
            :internal-groups '("kernel")
            :threads (let ((names (make-vector (hash-table-count threads)
                                               nil)))
                       (maphash (lambda (_ entry)
                                  (aset names (car entry) (nth 1 entry)))
                                threads)
                       (append names nil))
            ;; As in the Firefox Profiler, a process's main thread is the
            ;; one with its id, and its command names the process.
            :thread-info
            (let ((infos (make-vector (hash-table-count threads) nil)))
              (maphash
               (lambda (thread entry)
                 (let* ((main (and (integerp thread) (gethash thread pids)))
                        (pid (or (nth 2 entry) (and main thread))))
                   (aset infos (car entry)
                         (append
                          (and pid (list :pid pid))
                          (and pid (gethash pid commands)
                               (list :process (gethash pid commands)))
                          (and (integerp thread) (> thread 0)
                               (list :tid thread))
                          (and main (list :main t))))))
               threads)
              (append infos nil))
            :functions (nreverse functions)
            :stacks (nreverse stacks)
            :samples (mapcar (lambda (key)
                               (list (car key) (cdr key) (gethash key counts)))
                             (nreverse order))
            :timeline (mapcar (lambda (sample)
                                (list (nth 2 sample) (nth 1 sample) 1))
                              timed)
            :wall-times (mapcar (lambda (sample) (round (- (car sample) start)))
                                timed)
            :locations
            (and (> (hash-table-count places) 0)
                 (cl-loop
                  for id below (hash-table-count function-ids)
                  for (file . line) = (gethash id places)
                  collect (and file
                               (let ((full (expand-file-name file directory)))
                                 (list :file (if (file-exists-p full)
                                                 full
                                               file)
                                       :line line)))))))))

;;;###autoload
(defun eprof-perf-read-file (file)
  "Read the output of `perf script' in the current buffer, from FILE.
Return a profile, or nil if it is something else: see
`eprof-file-readers'."
  (goto-char (point-min))
  (when (looking-at-p "PERFILE2")
    (user-error "%s is perf's own format: open the output of `perf script -i \
%s' instead"
                (file-name-nondirectory file) (file-name-nondirectory file)))
  (while (and (looking-at-p "#\\|[ \t\r]*$") (not (eobp)))
    (forward-line 1))
  (when (looking-at-p eprof-perf--sample-regexp)
    (let* ((samples (eprof-perf--read-samples))
           (event (eprof-perf--choose-event samples)))
      (eprof-parse-profile
       (eprof-perf--profile-data samples event
                                 (file-name-directory
                                  (expand-file-name file)))))))

(provide 'eprof-perf)

;;; eprof-perf.el ends here
