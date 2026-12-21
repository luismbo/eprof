;;; record-demo.lisp --- Profile eprof-demo.lisp for eprof-demo.eprof
;;
;; License: MIT
;;
;;; Commentary:
;;
;; Run by "make demo", which then saves the profile with record-demo.el.
;; It needs an SBCL whose sb-sprof records markers and the heap in use,
;; and SLIME, whose directory is in the environment variable SLIME: the
;; profile is the one that slime-sprof would get, made by swank-sprof.
;; It is written, as Emacs can read it, to the file in OUT.
;;
;; The stacks begin at the function of each of the demo's threads, as
;; SBCL's own frames above it are the same in every profile, and SBCL's
;; other threads are left out.  The main thread is called "main".  Only
;; the source locations of the demo's own functions are kept, with the
;; file's name alone.
;;
;;; Code:

(require :asdf)                         ; for UIOP

(defpackage :record-demo
  (:use :cl))

(in-package :record-demo)

(defvar *directory*
  (make-pathname :name nil :type nil :defaults *load-truename*))

(defvar *fasls*
  (merge-pathnames (format nil "record-demo-~D/" (sb-unix:unix-getpid))
                   (uiop:temporary-directory))
  "Where to compile SLIME and the demo.")

(load (merge-pathnames "swank-loader.lisp"
                       (uiop:ensure-directory-pathname
                        (or (uiop:getenv "SLIME")
                            (error "SLIME must be SLIME's directory.")))))
(setf (symbol-value (find-symbol "*FASL-DIRECTORY*" :swank-loader)) *fasls*)
(funcall (find-symbol "INIT" :swank-loader) :load-contribs nil)
(funcall (find-symbol "SWANK-REQUIRE" :swank) :swank-sprof)

(defvar *source* (merge-pathnames "eprof-demo.lisp" *directory*))

(load (compile-file *source*
                    :output-file (merge-pathnames "eprof-demo.fasl" *fasls*)))

(unless (and (find-symbol "MAP-MARKERS" :sb-sprof)
             (find-symbol "TRACE-HEAP-USAGE" :sb-sprof))
  (error "This SBCL's sb-sprof doesn't record markers and the heap in use."))

;;; What swank-sprof sees of the profile.

(defvar *roots* '("RUN" "SERVE-REQUESTS" "CONSUME")
  "The functions of the demo's threads, in package SPROF-DEMO.")

(defun root-p (frame)
  (multiple-value-bind (name package)
      (swank-sprof::frame-description frame)
    (and (equal package "SPROF-DEMO")
         (member name *roots*
                 :test (lambda (name root) (search root name))))))

(let ((map-samples (fdefinition 'swank-sprof::map-samples)))
  (setf (fdefinition 'swank-sprof::map-samples)
        (lambda (function)
          (funcall map-samples
                   (lambda (thread frames &rest more)
                     (let ((frames (member-if #'root-p frames)))
                       (when frames
                         (apply function thread frames more))))))))

(let ((thread-name (fdefinition 'swank-sprof::thread-name)))
  (setf (fdefinition 'swank-sprof::thread-name)
        (lambda (thread)
          (if (and thread (sb-thread:main-thread-p thread))
              "main"
              (funcall thread-name thread)))))

;; Its process and thread ids are of no use to others.
(setf (fdefinition 'swank-sprof::thread-info)
      (lambda (thread)
        (list :main (and thread (sb-thread:main-thread-p thread) t))))

;;; Profile

(trace :report nil
       sprof-demo::crunch sprof-demo::sort-stuff sprof-demo::hash-stuff
       sprof-demo::handle-request)

(swank::swank-sprof-start :mode :time)
(sprof-demo:run)
(swank::swank-sprof-stop)

(untrace)

(defun line-at (file position)
  "Return the line of FILE of the form at character POSITION, from 1.
SBCL's position is where reading it began, which may be before
whitespace, as SLIME knows."
  (with-open-file (in file)
    (let ((lines (loop repeat (1- position)
                       for char = (read-char in nil)
                       while char
                       count (char= char #\Newline))))
      (loop for char = (peek-char nil in nil)
            while (member char '(#\Space #\Tab #\Newline))
            do (when (char= (read-char in) #\Newline)
                 (incf lines)))
      (1+ lines))))

(defun demo-location (location)
  "Return LOCATION, as swank gives it, as eprof saves it, if it is of the
demo's source."
  (destructuring-bind (&optional kind file position &rest more) location
    (declare (ignore more))
    (when (and (eq kind :location)
               (eq (first file) :file)
               (equal (namestring (truename (second file)))
                      (namestring (truename *source*)))
               (eq (first position) :position))
      (list :file (file-namestring *source*)
            :line (line-at *source* (second position))))))

(defun doubles (tree)
  "Return TREE with its floats as doubles, which print as Emacs reads them."
  (typecase tree
    ;; As they print, as 0.01 for 0.01f0.
    (float (coerce (rationalize tree) 'double-float))
    (cons (cons (doubles (car tree)) (doubles (cdr tree))))
    (t tree)))

(let* ((profile (doubles (swank-sprof::get-profile)))
       ;; Of no use to others either, and the same for every SBCL.
       (profile (list* :product "SBCL"
                       (loop for (key value) on profile by #'cddr
                             unless (member key '(:product :start-time))
                               append (list key value))))
       (locations (mapcar #'demo-location
                          (swank-sprof::function-source-locations))))
  (with-open-file (out (or (uiop:getenv "OUT") (error "OUT must be a file."))
                       :direction :output :if-exists :supersede
                       :external-format :utf-8)
    (with-standard-io-syntax
      ;; As Emacs reads them.
      (let ((*package* (find-package :cl-user))
            (*print-case* :downcase)
            (*print-readably* nil)
            (*read-default-float-format* 'double-float))
        (prin1 (list* :locations locations profile) out)
        (terpri out)))))

(uiop:delete-directory-tree *fasls* :validate t :if-does-not-exist :ignore)
