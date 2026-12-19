;;; write-eprof.lisp --- An example of how to write .eprof files

(defun write-eprof (file samples &key product mode interval)
  "Write SAMPLES to FILE, for eprof.
They are lists (THREAD STACK TIME): the name of a thread, a list of the
names of functions, outermost first, and when the sample was taken, in
milliseconds since profiling started.  INTERVAL is in milliseconds."
  (let ((functions (make-hash-table :test 'equal))
        (stacks (make-hash-table :test 'equal))
        (threads '()))
    (labels ((id (key table)
               ;; The index of KEY in TABLE, which numbers its keys in order.
               (or (gethash key table)
                   (setf (gethash key table) (hash-table-count table))))
             (rows (table)
               (sort (loop for key being the hash-keys of table
                             using (hash-value id)
                           collect (cons id key))
                     #'< :key #'car))
             (stack-id (names)
               (let ((caller nil))
                 (dolist (name names caller)
                   (setf caller (id (list (id name functions) caller)
                                    stacks))))))
      (loop for (thread stack time) in samples
            for entry = (or (assoc thread threads :test #'equal)
                            (first (push (list thread) threads)))
            do (push (list (stack-id stack) (coerce time 'double-float))
                     (rest entry)))
      (with-open-file (out file :direction :output :if-exists :supersede
                                :external-format :utf-8)
        (with-standard-io-syntax
          ;; Otherwise, some strings are printed in ways only Lisp can read.
          (let ((*print-readably* nil)
                ;; And this prints doubles without "d0".
                (*read-default-float-format* 'double-float))
            (format out "(:eprof 1~% :product ~S~% :language :common-lisp~%"
                    product)
            (format out " :mode ~S~% :interval ~D~% :profiling-start 0~%"
                    mode (coerce interval 'double-float))
            (format out " :functions (~{~S~^~%  ~})~%"
                    (loop for (nil . name) in (rows functions)
                          collect (list name)))
            (format out " :stacks (~{~S~^~%  ~})~%"
                    (mapcar #'rest (rows stacks)))
            (format out " :threads (~{~S~^~%  ~}))~%"
                    (loop for (name . samples) in (reverse threads)
                          collect (list :name name
                                        :samples (reverse samples))))))))))

;; (write-eprof "/tmp/example.eprof"
;;              '(("main" ("MAIN" "PARSE") 10.372d0)
;;                ("main" ("MAIN" "PARSE" "READ-CHAR") 20.49d0)
;;                ("main" ("MAIN" "PRINT") 30.582d0))
;;              :product "Example" :mode :cpu :interval 10)
