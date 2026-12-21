;;; eprof-demo.lisp --- The program whose profile M-x eprof-demo shows
;;
;; License: MIT
;;
;;; Commentary:
;;
;; This does nothing useful, but its profile has something for each of
;; the profile views to show: phases of different work, deep
;; recursion, sleeping, garbage collection, a heap that grows and
;; shrinks, and threads that start, wait for others and end.
;; eprof-demo.eprof is a profile of it, made by SBCL's sb-sprof in :TIME
;; mode, with the functions CRUNCH, SORT-STUFF, HASH-STUFF and
;; HANDLE-REQUEST traced.  Its stacks begin at the function of each
;; thread: SBCL's own frames above it were left out, and so were SBCL's
;; other threads.  "make demo" records it again, with record-demo.lisp.
;;
;;; Code:

#-sbcl
(error "The profiler demo needs SBCL.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)                       ; for uiop:split-string
  (require :sb-concurrency))            ; for mailboxes

(defpackage :sprof-demo
  (:use :cl)
  (:export #:profile #:run))

(in-package :sprof-demo)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun markers-supported-p ()
    "Whether this version of sb-sprof can record markers."
    (and (find-symbol "WITH-MARKER" :sb-sprof) t)))

(defmacro with-marker ((name) &body body)
  "Mark the time that BODY takes as NAME, if sb-sprof can."
  (if (markers-supported-p)
      `(,(find-symbol "WITH-MARKER" :sb-sprof) (,name) ,@body)
      `(progn ,@body)))

(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(defun parse-numbers (s)
  (loop for w in (uiop:split-string s)
        when (parse-integer w :junk-allowed t) collect it))

(defun make-text ()
  (with-output-to-string (o)
    (dotimes (i 20000) (format o "~D " (random 100000)))))

(defun crunch () (reduce #'+ (parse-numbers (make-text))))

(defun sort-stuff () (sort (loop repeat 200000 collect (random 1.0)) #'<))

(defun hash-stuff ()
  (let ((h (make-hash-table :test 'equal)))
    (dotimes (i 200000)
      (setf (gethash (format nil "k~D" (mod i 5000)) h) i))
    h))

(declaim (notinline deep-walk))
(defun deep-walk (n) (if (zerop n) (fib 33) (1+ (deep-walk (1- n)))))

(defun wait-for-disk () (sleep 0.15))
(defun wait-for-network () (sleep 0.08))

(defun phase-1 () (dotimes (i 3) (fib 30)))
(defun phase-2 () (dotimes (i 3) (crunch) (sort-stuff) (wait-for-disk)))
(defun phase-3 () (dotimes (i 3) (hash-stuff) (deep-walk 60)))

(defvar *index* nil)

(defun build-index ()
  "Keep many objects, so that the heap grows and garbage collections
take a while."
  (setf *index* (loop for i below 1000000
                      collect (list i (format nil "entry ~D" i)))))

(defun phase-4 ()
  (build-index)
  (sb-ext:gc)
  (fib 30)
  (setf *index* nil)
  (sb-ext:gc :full t))

(defun work ()
  (with-marker ("warm up") (phase-1) (wait-for-disk))
  (with-marker ("crunch numbers")
    (phase-2)
    (with-marker ("hash and recurse") (phase-3)))
  (with-marker ("index, then clean up") (phase-4))
  (with-marker ("finish") (wait-for-disk) (phase-1))
  nil)

(defun handle-request (n)
  "Compute something, but give up on some requests."
  (fib 28)
  (when (= (mod n 5) 3)
    (throw 'request-failed nil))
  (fib 25))

(defun serve-requests ()
  "Mostly idle: a burst of work for each request."
  (dotimes (i 16)
    (wait-for-network)
    (catch 'request-failed (handle-request i))))

(defun consume (queue)
  "Blocked on QUEUE until there is a job."
  (loop for job = (sb-concurrency:receive-message queue)
        until (eq job :stop)
        do (sort-stuff)))

(defun run ()
  "Work in this thread, and in two others that mostly wait."
  (let* ((queue (sb-concurrency:make-mailbox))
         (server (sb-thread:make-thread #'serve-requests :name "server"))
         (consumer (sb-thread:make-thread #'consume :name "consumer"
                                                    :arguments (list queue))))
    (dotimes (i 4) (sb-concurrency:send-message queue i))
    (work)
    (dotimes (i 4) (sb-concurrency:send-message queue i))
    (sb-concurrency:send-message queue :stop)
    (sb-thread:join-thread server)
    (sb-thread:join-thread consumer)
    nil))
