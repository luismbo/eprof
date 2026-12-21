;;; eprof-file-tests.el --- Tests of eprof-file -*- lexical-binding: t; -*-

(require 'eprof-file)
(require 'eprof-tests)
(require 'eprof-firefox-tests)

(defun eprof-file-tests--read (text &optional file)
  "Return the profile in TEXT, read as from FILE."
  (with-temp-buffer
    (insert text)
    (run-hook-with-args-until-success 'eprof-file-readers
                                      (or file "/dir/x.eprof"))))

(defun eprof-file-tests--again (profile)
  "Return PROFILE after writing and reading it."
  (with-temp-buffer
    (eprof-file-insert (eprof--make-state profile nil))
    (eprof-file-read-file "/dir/x.eprof")))

(defun eprof-file-tests--samples (profile)
  "Return the samples of PROFILE, by name: (THREAD NAMES COUNT)."
  (sort (cl-loop for sample across (eprof-profile-samples profile)
                 collect (list (aref (eprof-profile-threads profile)
                                     (aref sample 1))
                               (mapcar (lambda (f)
                                         (eprof--function-name profile f))
                                       (aref sample 0))
                               (aref sample 2)))
        (lambda (a b) (string< (format "%S" a) (format "%S" b)))))

;; As Common Lisp prints it.
(defconst eprof-file-tests--example
  ";;; A summary.

; And more.
(:EPROF 1 :PRODUCT \"Lisp 1.0\" :LANGUAGE :COMMON-LISP :MODE :TIME
 :INTERVAL 10.0d0 :START-TIME 1000 :PROFILING-START 0 :CASE-FOLDED T
 :SOMETHING-NEW (1 |Two| 3.0)
 :GROUP-LABEL \"package\" :INTERNAL-GROUPS (\"SB-IMPL\")
 :HIDEABLE (\"Swank\" \"SWANK\" \"SWANK/SBCL\")
 :FUNCTIONS ((\"MAIN\" :GROUP \"CL-USER\" :FILE \"a.lisp\" :LINE 12)
             (\"FOO\" :GROUP \"SWANK\" :FILE \"/src/b.lisp\" :NEW 1)
             (\"malloc\" :KIND :FOREIGN)
             (\"FOO\" :GROUP NIL :KIND :ODD))
 :STACKS ((0 NIL 14) (1 0 31) (0 NIL 15) (1 2 33) (2 0) (3 NIL))
 :MARKERS ((:GC \"GC\" 5 6.0f0 :THREAD \"finalizer\" :GENERATION 1))
 :THREADS ((:NAME \"main\" :PID 4242 :PROCESS \"sbcl\" :TID 4242 :MAIN T
            :SAMPLES ((3 20.0 1/5) (1 1.0d+1 0.1d0) (4 30 3.0D-1 2))
            :MARKERS ((:USER \"phase\" 2.0004 NIL :DETAILS \"one\")
                      (:GC \"GC\" 25 26)))
           (:SAMPLES ((5 10)))))")

(ert-deftest eprof-file-read ()
  "Files written by other programs can be read."
  (let ((profile (eprof-file-tests--read eprof-file-tests--example)))
    (should (eq (eprof-profile-source profile) :slime))
    (should (eq (eprof-profile-mode profile) :time))
    (should (equal (eprof-profile-product profile) "Lisp 1.0"))
    (should (= (eprof-profile-interval profile) 0.01))
    (should (= (eprof-profile-start-time profile) 1000))
    (should (eq (eprof-profile-case-folded profile) t))
    (should (equal (append (eprof-profile-functions profile) nil)
                   '(("MAIN" "CL-USER" :lisp) ("FOO" "SWANK" :lisp)
                     ("malloc" nil :foreign) ("FOO <2>" nil :lisp))))
    ;; Relative names are from the file's directory.
    (should (equal (append (eprof-profile-locations profile) nil)
                   `((:file ,(expand-file-name "/dir/a.lisp")
                      :line 12 :column nil)
                     (:file ,(expand-file-name "/src/b.lisp")
                      :line nil :column nil)
                     nil nil)))
    ;; Stacks that differ in their lines are the same.
    (should (equal (eprof-file-tests--samples profile)
                   '(("main" ("MAIN" "FOO") 2) ("main" ("MAIN" "malloc") 2)
                     ("thread 2" ("FOO <2>") 1))))
    ;; Samples are sorted.
    (should (equal (append (eprof-profile-wall-times profile) nil)
                   '(10000 20000 30000 30000 10000)))
    (should (equal (append (eprof-profile-cpu-times profile) nil)
                   '(100 200 300 300 nil)))
    (should (equal (append (eprof-profile-markers profile) nil)
                   '((:user 0 "phase" 2000 nil (:details "one"))
                     (:gc nil "GC" 5000 6000
                          (:thread "finalizer" :generation 1))
                     (:gc 0 "GC" 25000 26000 (:thread "main")))))
    (should (eprof-profile-records-markers profile))
    (should (eprof--hideable-group-p profile "SWANK/SBCL"))
    (should-not (eprof--hideable-group-p profile "SWANK-CLIENT"))))

(ert-deftest eprof-file-minimal ()
  "Only functions, stacks and samples are needed."
  (let ((profile (eprof-file-tests--read
                  "(:eprof 1 :functions ((\"a\") (\"b\")) :stacks ((0 nil) (1 0))
 :threads ((:samples ((1 nil nil 12) (0)))))")))
    (should (equal (eprof-file-tests--samples profile)
                   '(("thread 1" ("a" "b") 12) ("thread 1" ("a") 1))))
    (should (eq (eprof--function-kind profile 0) :code))
    (should-not (eprof--times-known-p profile))
    (should-not (eprof-profile-records-markers profile))))

(ert-deftest eprof-file-round-trip ()
  "Profiles are the same after writing and reading them."
  (dolist (profile (list (eprof-tests--profile)
                         (eprof-tests--marked-profile :profiling-start 0
                                                      :profiling-end 120000)
                         (eprof-tests--marked-profile :markers nil)
                         (eprof-tests--marked-profile :source :slime)
                         (eprof-state-profile (eprof-tests--timed-state))))
    (let ((again (eprof-file-tests--again profile)))
      (should (equal (eprof-file-tests--samples again)
                     (eprof-file-tests--samples profile)))
      (dolist (part '(eprof-profile-mode eprof-profile-interval
                      eprof-profile-threads eprof-profile-wall-times
                      eprof-profile-cpu-times eprof-profile-markers
                      eprof-profile-records-markers eprof-profile-source
                      eprof-profile-group-label eprof-profile-case-folded
                      eprof-profile-profiling-end))
        (should (equal (funcall part again) (funcall part profile))))
      (when (eprof--times-known-p profile)
        (should (equal (eprof--full-range again) (eprof--full-range profile)))
        (should (= (length (eprof--pauses again))
                   (length (eprof--pauses profile)))))))
  ;; Profiles of bytes, with kinds, strange names and hideable groups.
  (let* ((profile (eprof-parse-profile
                   '(:mode :alloc :unit bytes :threads ("a \"b\"\\c")
                     :hideable ("Swank" . "swank")
                     :functions (("é\n|x|" "SWANK/BACKEND" :lisp)
                                 ("gc" nil :gc) ("x" "lib" :assembly))
                     :stacks ((0 nil) (1 0) (2 0))
                     :samples ((1 0 1000) (2 0 24)))))
         (again (eprof-file-tests--again profile)))
    (should (equal (eprof-file-tests--samples again)
                   (eprof-file-tests--samples profile)))
    (should (eq (eprof-profile-unit again) 'bytes))
    (should (eq (eprof--function-kind again 1) :gc))
    (should (eq (eprof--function-kind again 2) :assembly))
    (should (eprof--hideable-group-p again "SWANK/BACKEND"))
    (should-not (eprof--hideable-group-p again "lib"))))

(ert-deftest eprof-file-whole-profile ()
  "The views' transforms, filters and threads are not saved."
  (let ((file (make-temp-file "eprof" nil ".eprof"))
        (profile (eprof-tests--profile)))
    (unwind-protect
        (let ((eprof--state (eprof--make-state profile nil)))
          (setf (eprof-state-transforms eprof--state)
                (list (list 'collapse-group "FOO"
                            (eprof--group-function profile "FOO")))
                (eprof-state-filter eprof--state) "bar"
                (eprof-state-thread eprof--state) 1)
          (eprof-export file)
          (with-temp-buffer
            (insert-file-contents file)
            (should (looking-at ";;; -\\*- mode: lisp-data"))
            (should (search-forward "11 samples shown" nil t))
            (should (search-forward "FOO::B\n" nil t))
            (should-not (search-forward "FOO (package)" nil t)))
          (eprof-find-file file)
          (should-not (eprof-state-transforms eprof--state))
          (should-not (eprof-state-filter eprof--state))
          (should-not (eprof-state-thread eprof--state))
          (should (= (length (eprof-profile-functions (eprof--profile))) 5)))
      (delete-file file)
      (eprof-tests--kill-buffers))))

(ert-deftest eprof-file-wrong ()
  "Files that are wrong are refused, saying why."
  (cl-flet ((try (stacks samples)
              (condition-case err
                  (progn (eprof-file-tests--read
                          (format "(:eprof 1 :functions ((\"a\")) :stacks %s
 :threads ((:samples %s)))" stacks samples))
                         nil)
                (user-error (cadr err)))))
    (should-not (try "((0 nil))" "((0 1))"))
    (should (string-match-p "stack 0 has no function" (try "((1 nil))" "((0))")))
    (should (string-match-p "stack 0 must come after" (try "((0 0))" "((0))")))
    (should (string-match-p "(1) is not a sample" (try "((0 nil))" "((1))")))
    (should (string-match-p "\"1\") is not a sample"
                            (try "((0 nil))" "((0 \"1\"))")))
    (should (string-match-p "no samples" (try "((0 nil))" "()")))
    ;; It ends too soon, or refers to itself.
    (should (string-match-p "wrong" (try "((0 nil))" "((0)")))
    (should (try "#1=((0 nil) . #1#)" "((0))")))
  (should-error (eprof-file-tests--read "(:eprof 1 :functions ((\"a\")))")
                :type 'user-error)
  (should (string-match-p "newer" (condition-case err
                                      (eprof-file-tests--read "(:eprof 2)")
                                    (user-error (cadr err)))))
  (should-not (eprof-file-tests--read "(:format 2)")))

(ert-deftest eprof-file-example ()
  "The manual's example, in Common Lisp, writes files that can be read."
  (skip-unless (executable-find "sbcl"))
  (let ((file (make-temp-file "eprof" nil ".eprof")))
    (unwind-protect
        (progn
          (should
           (zerop (call-process
                   "sbcl" nil nil nil "--noinform" "--non-interactive"
                   "--no-userinit" "--no-sysinit" "--load"
                   (expand-file-name "demo/write-eprof.lisp"
                                     (file-name-directory
                                      (locate-library "eprof")))
                   "--eval"
                   (format "(write-eprof %S
 (list (list \"main\" (list \"MAIN\" (coerce \"PARSE\" 'base-string)) 10.372d0)
       (list \"other\" (list \"MAIN\") 15)
       (list \"main\" (list \"MAIN\" \"PARSE\" \"é\") 100000.001d0))
 :product \"Example\" :mode :cpu :interval 10)" file))))
          (let ((profile (with-temp-buffer
                           (insert-file-contents file)
                           (eprof-file-read-file file))))
            (should (equal (eprof-file-tests--samples profile)
                           '(("main" ("MAIN" "PARSE" "é") 1)
                             ("main" ("MAIN" "PARSE") 1)
                             ("other" ("MAIN") 1))))
            (should (equal (append (eprof-profile-wall-times profile) nil)
                           '(10372 100000001 15000)))
            (with-temp-buffer
              (insert-file-contents file)
              (should (search-forward " 100000.001)" nil t)))
            (should (= (eprof-profile-interval profile) 0.01))))
      (delete-file file))))

(ert-deftest eprof-file-processes ()
  "Threads keep their processes and ids, and their own names."
  (let ((profile (eprof-file-tests--read eprof-file-tests--example)))
    (should (equal (eprof-profile-thread-info profile)
                   [(:pid 4242 :process "sbcl" :tid 4242 :main t) nil]))
    (setf (eprof-profile-thread-info profile)
          [(:pid "10" :process "app" :tid 10 :main t :name "main")
           (:tid "x" :name "other")])
    (should (equal (eprof-profile-thread-info
                    (eprof-file-tests--again profile))
                   [(:pid "10" :process "app" :tid 10 :main t)
                    (:tid "x" :name "other")]))))

(ert-deftest eprof-file-counters ()
  "Counters are written and read again, and their samples put in order."
  (let ((profile (eprof-file-tests--read eprof-file-tests--example)))
    (setf (eprof-profile-counters profile)
          (vector (eprof--make-counter :name "Memory" :kind :accumulated
                                       :unit :bytes :thread 0
                                       :times [0 1500] :counts [4096 -96]
                                       :numbers [2 1])
                  (eprof--make-counter :name "CPU" :description "All of it"
                                       :kind :rate :unit :percent
                                       :color "grey"
                                       :times [10000] :counts [3.5])))
    (let ((again (eprof-file-tests--again profile)))
      (should (equal (mapcar #'eprof-firefox-tests--counter
                             (eprof-profile-counters again))
                     (mapcar #'eprof-firefox-tests--counter
                             (eprof-profile-counters profile))))))
  (let ((profile (eprof-file-tests--read
                  (replace-regexp-in-string
                   " :THREADS" " :COUNTERS ((:NAME \"Heap\" :KIND :RATE :THREAD 0
                     :SAMPLES ((2 10 1) (1 5 1))))
 :THREADS" eprof-file-tests--example t t))))
    (should (equal (mapcar #'eprof-firefox-tests--counter
                           (eprof-profile-counters profile))
                   '((:name "Heap" :description nil :kind :rate :unit :number
                            :color nil :thread 0 :times [1000 2000]
                            :counts [5 10] :numbers [1 1])))))
  (dolist (wrong '("(:THREAD 9 :SAMPLES ((1 2)))" "(:SAMPLES ((1)))"
                   "(:SAMPLES (x))"))
    (should-error
     (eprof-file-tests--read
      (replace-regexp-in-string
       " :THREADS" (format " :COUNTERS (%s)\n :THREADS" wrong)
       eprof-file-tests--example t t))
     :type 'user-error)))

(provide 'eprof-file-tests)

;;; eprof-file-tests.el ends here
