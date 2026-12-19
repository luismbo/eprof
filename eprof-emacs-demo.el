;;; eprof-emacs-demo.el --- Slow and fast Emacs Lisp, to profile  -*- lexical-binding: t; -*-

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

;; `M-x eprof-emacs-demo' profiles this, and shows the profile.
;;
;; The program makes an index of the symbols in an Emacs Lisp file: how
;; often each is used, and on which line it first appears.  It does so
;; twice, with the same result: `eprof-emacs-demo-slow-index' has performance
;; problems that are common in Emacs Lisp, and `eprof-emacs-demo-fast-index'
;; has the usual solutions.  Their steps correspond:
;;
;;   slow                           fast
;;   `line-number-at-pos' at each   Count lines from the last match
;;     match, from the start          only
;;   `nth' of each index of a list  `dolist'
;;   `assoc' in a long alist        `gethash'
;;   `concat' in a loop             `insert' in a temporary buffer
;;
;; Then, `eprof-emacs-demo-fontify' highlights some code, as an example of where
;; time goes in Emacs's own Lisp.
;;
;; Some things to try in the profile:
;;
;; - In the call tree, compare the steps of the two versions.
;; - Invert the call tree, or sort the function list by self time, to see
;;   which functions the time is spent in, whoever calls them.
;; - Look at `eprof-emacs-demo-slow-count', whose own code takes most of its
;;   time: some functions, such as `nth', are part of the byte-code, and
;;   their time is that of the function that uses them.
;; - Look at "Automatic GC": garbage collection is the price of
;;   allocating memory.  To see who allocates it, see the memory profile,
;;   with `C-u M-x eprof-profiler-report': it is mostly
;;   `eprof-emacs-demo-slow-render', which hardly shows in the CPU profile.

;;; Code:

(require 'cl-lib)
(require 'eprof-emacs)

(defconst eprof-emacs-demo--symbol-regexp "\\_<[a-z][a-z0-9-]+\\_>"
  "Matches the symbols to index.")

;;; The slow version

(defun eprof-emacs-demo-slow-scan ()
  "Return the (SYMBOL . LINE) of each symbol in the buffer, in order."
  (let ((found '()))
    (goto-char (point-min))
    (while (re-search-forward eprof-emacs-demo--symbol-regexp nil t)
      ;; This takes longer the further it gets.
      (push (cons (match-string-no-properties 0) (line-number-at-pos))
            found))
    (nreverse found)))

(defun eprof-emacs-demo-slow-count (found)
  "Return a list of (SYMBOL COUNT LINE) for FOUND, a list of (SYMBOL . LINE)."
  (let ((entries '()))
    (dotimes (i (length found))
      ;; `nth' walks the list from its start, each time.  Byte-code does
      ;; that without calling a function, so the profile shows it as time
      ;; in this function itself.
      (pcase-let* ((`(,symbol . ,line) (nth i found))
                   ;; This compares strings until it finds the right one.
                   (entry (assoc symbol entries)))
        (if entry
            (cl-incf (nth 1 entry))
          (push (list symbol 1 line) entries))))
    entries))

(defun eprof-emacs-demo-slow-render (entries)
  "Return the text of the index with ENTRIES."
  (let ((text ""))
    (dolist (entry entries)
      ;; This copies all of the text so far.
      (setq text (concat text (eprof-emacs-demo-format-entry entry))))
    text))

(defun eprof-emacs-demo-slow-index ()
  "Return an index of the symbols in the current buffer, slowly."
  (eprof-emacs-demo-slow-render
   (eprof-emacs-demo-sort (eprof-emacs-demo-slow-count (eprof-emacs-demo-slow-scan)))))

;;; The fast version

(defun eprof-emacs-demo-fast-scan ()
  "Return the (SYMBOL . LINE) of each symbol in the buffer, in order."
  (let ((found '()) (line 1) (last (point-min)))
    (goto-char last)
    (while (re-search-forward eprof-emacs-demo--symbol-regexp nil t)
      (setq line (+ line (count-lines last (line-beginning-position)))
            last (line-beginning-position))
      (push (cons (match-string-no-properties 0) line) found))
    (nreverse found)))

(defun eprof-emacs-demo-fast-count (found)
  "Return a list of (SYMBOL COUNT LINE) for FOUND, a list of (SYMBOL . LINE)."
  (let ((table (make-hash-table :test 'equal)) (entries '()))
    (pcase-dolist (`(,symbol . ,line) found)
      (let ((entry (gethash symbol table)))
        (if entry
            (cl-incf (nth 1 entry))
          (push (puthash symbol (list symbol 1 line) table) entries))))
    entries))

(defun eprof-emacs-demo-fast-render (entries)
  "Return the text of the index with ENTRIES."
  (with-temp-buffer
    (dolist (entry entries)
      (insert (eprof-emacs-demo-format-entry entry)))
    (buffer-string)))

(defun eprof-emacs-demo-fast-index ()
  "Return an index of the symbols in the current buffer, fast."
  (eprof-emacs-demo-fast-render
   (eprof-emacs-demo-sort (eprof-emacs-demo-fast-count (eprof-emacs-demo-fast-scan)))))

;;; What both versions do

(defun eprof-emacs-demo-sort (entries)
  "Return ENTRIES sorted by name."
  (sort entries (lambda (a b) (string< (car a) (car b)))))

(defun eprof-emacs-demo-format-entry (entry)
  "Return the line of the index for ENTRY."
  (pcase-let ((`(,symbol ,count ,line) entry))
    (format "%-50s %5d uses, first on line %d\n" symbol count line)))

(defun eprof-emacs-demo-fontify ()
  "Highlight the Emacs Lisp code in the current buffer."
  (delay-mode-hooks (emacs-lisp-mode))
  (font-lock-ensure))

;;; Running it

(defun eprof-emacs-demo-run ()
  "Run the program, on the first lines of eprof's own source."
  (let ((file (or (locate-library "eprof.el" t)
                  (user-error "The demo needs eprof.el, which is missing")))
        ;; With the default, it would spend most of its time collecting
        ;; garbage.
        (gc-cons-threshold (max gc-cons-threshold (* 32 1024 1024))))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (forward-line 5000)
      (delete-region (point) (point-max))
      (with-syntax-table emacs-lisp-mode-syntax-table
        (eprof-emacs-demo-slow-index)
        (eprof-emacs-demo-fast-index))
      (eprof-emacs-demo-fontify))))

;;;###autoload
(defun eprof-emacs-demo ()
  "Profile a demo program in Emacs Lisp, and show its call tree.
The program does the same work twice, first with slow idioms that are
common in Emacs Lisp, and then with faster ones: see the commentary of
eprof-emacs-demo.el.  It takes a second or two.

This profiles both CPU and memory, and replaces the last profiles of
Emacs's profiler.  To see the memory profile, use
\\[universal-argument] \\[eprof-profiler-report]."
  (interactive)
  (when (or (eprof-emacs--running-p 'cpu) (eprof-emacs--running-p 'memory))
    (user-error "The profiler is already running: use M-x profiler-stop"))
  (message "Profiling the demo program...")
  (let ((cpu (fboundp 'profiler-cpu-start)))
    (let ((inhibit-message t) (message-log-max nil))
      (profiler-start (if cpu 'cpu+mem 'mem))
      (unwind-protect (eprof-emacs-demo-run)
        (profiler-stop)))
    (prog1 (eprof-profiler-report (if cpu 'cpu 'memory))
      (message "%s" (substitute-command-keys
                     "For the memory profile: \
\\[universal-argument] \\[eprof-profiler-report]")))))

(provide 'eprof-emacs-demo)

;;; eprof-emacs-demo.el ends here
