;;; eprof-firefox-tests.el --- Tests of eprof-firefox -*- lexical-binding: t; -*-

(require 'eprof-firefox)
(require 'eprof-tests)

;;; The same profile, in an old version of the format and in the last one
;;; that eprof knows.  Two threads of two processes:
;;;
;;;   main: start work 1, start work2 (in JavaScript) 2, no stack 1
;;;   other: start 1
;;;
;;; with markers: an interval, an instant, and one with separate start and
;;; end; and one that ends without having started.

(defconst eprof-firefox-tests--old
  "{\"meta\": {\"interval\": 1, \"startTime\": 1000000, \"product\": \"app\",
  \"preprocessedProfileVersion\": 40,
  \"categories\": [{\"name\": \"Other\", \"color\": \"grey\"},
                   {\"name\": \"Kernel\", \"color\": \"orange\"}],
  \"markerSchema\": [{\"name\": \"Load\",
    \"tableLabel\": \"{marker.name} — {marker.data.url} ({marker.data.size})\",
    \"data\": [{\"key\": \"url\", \"format\": \"url\"},
               {\"key\": \"size\", \"format\": \"bytes\"}]}]},
 \"threads\": [
  {\"name\": \"main\", \"processName\": \"app\", \"pid\": 10, \"tid\": 10,
   \"isMainThread\": true,
   \"stringArray\": [\"start\", \"work\", \"work2\", \"libapp.so\", \"https://x.org\",
                     \"/src/app.c\", \"https://x.org/a.js\", \"Load\", \"Paint\"],
   \"samples\": {\"length\": 4, \"stack\": [1, 2, null, 2],
     \"time\": [500, 501, 502, 503], \"weight\": null, \"weightType\": \"samples\"},
   \"stackTable\": {\"length\": 3, \"frame\": [0, 1, 2], \"prefix\": [null, 0, 0]},
   \"frameTable\": {\"length\": 3, \"func\": [0, 1, 2], \"category\": [1, 0, null]},
   \"funcTable\": {\"length\": 3, \"name\": [0, 1, 2], \"isJS\": [false, false, true],
     \"resource\": [-1, 0, 1], \"fileName\": [null, 5, 6],
     \"lineNumber\": [null, 12, 7]},
   \"resourceTable\": {\"length\": 2, \"name\": [3, 4], \"type\": [1, 3]},
   \"markers\": {\"length\": 5, \"name\": [7, 8, 8, 7, 8],
     \"startTime\": [500.5, 501, 501.5, null, null],
     \"endTime\": [502, null, null, 500.2, 502.5],
     \"phase\": [1, 0, 2, 3, 3], \"category\": [0, 0, 0, 0, 0],
     \"data\": [{\"type\": \"Load\", \"url\": \"x.org\", \"size\": 2500},
                null, null, null, null]}},
  {\"name\": \"other\", \"processName\": \"child\", \"pid\": 11, \"tid\": 12,
   \"stringArray\": [\"start\"],
   \"samples\": {\"length\": 1, \"stack\": [0], \"time\": [502.25]},
   \"stackTable\": {\"length\": 1, \"frame\": [0], \"prefix\": [null]},
   \"frameTable\": {\"length\": 1, \"func\": [0], \"category\": [1]},
   \"funcTable\": {\"length\": 1, \"name\": [0], \"isJS\": [false], \"resource\": [-1],
     \"fileName\": [null], \"lineNumber\": [null]},
   \"resourceTable\": {\"length\": 0, \"name\": []},
   \"markers\": {\"length\": 0, \"name\": []}},
  {\"name\": \"empty\", \"pid\": 11, \"samples\": {\"length\": 1, \"stack\": [null],
   \"time\": [0]}, \"stringArray\": [], \"markers\": {\"length\": 0, \"name\": []}}]}")

(defconst eprof-firefox-tests--new
  "{\"meta\": {\"interval\": 1, \"startTime\": 1000000, \"product\": \"app\",
  \"preprocessedProfileVersion\": 79,
  \"categories\": [{\"name\": \"Other\", \"color\": \"grey\"},
                   {\"name\": \"Kernel\", \"color\": \"orange\"}],
  \"markerSchema\": [{\"name\": \"Load\",
    \"tableLabel\": \"{marker.name} — {marker.data.url} ({marker.data.size})\",
    \"fields\": [{\"key\": \"url\", \"format\": \"unique-string\"},
                 {\"key\": \"size\", \"format\": \"bytes\"}]}]},
 \"shared\": {
  \"stringArray\": [\"start\", \"work\", \"work2\", \"libapp.so\", \"https://x.org\",
                    \"/src/app.c\", \"https://x.org/a.js\", \"Load\", \"Paint\", \"x.org\"],
  \"sources\": {\"length\": 2, \"filename\": [5, 6]},
  \"stackTable\": {\"length\": 3, \"frame\": [0, 1, 2], \"prefixOffset\": [0, 1, 2]},
  \"frameTable\": {\"length\": 3, \"func\": [0, 1, 2], \"category\": [1, 0, 1],
    \"flags\": [4, 4, 0]},
  \"funcTable\": {\"length\": 3, \"name\": [0, 1, 2], \"flags\": [0, 28, 29],
    \"resource\": [0, 0, 1], \"source\": [0, 0, 1], \"lineNumber\": [0, 12, 7]},
  \"resourceTable\": {\"length\": 2, \"name\": [3, 4], \"type\": [1, 3]}},
 \"threads\": [
  {\"name\": \"main\", \"processName\": \"app\", \"pid\": \"10\", \"tid\": 10,
   \"isMainThread\": true,
   \"samples\": {\"length\": 4, \"stack\": [1, 2, null, 2],
     \"timeDeltas\": [500, 1, 1, 1], \"weight\": null, \"weightType\": \"samples\"},
   \"markers\": {\"length\": 5, \"name\": [7, 8, 8, 7, 8],
     \"startTime\": [500.5, 501, 501.5, 0, 0],
     \"endTime\": [502, 0, 0, 500.2, 502.5],
     \"phase\": [1, 0, 2, 3, 3], \"category\": [0, 0, 0, 0, 0],
     \"data\": [{\"type\": \"Load\", \"url\": 9, \"size\": 2500},
                null, null, null, null]}},
  {\"name\": \"other\", \"processName\": \"child\", \"pid\": \"11\", \"tid\": 12,
   \"samples\": {\"length\": 1, \"stack\": [0], \"timeDeltas\": [502.25]},
   \"markers\": {\"length\": 0, \"name\": []}}]}")

(defun eprof-firefox-tests--read (text)
  "Return the profile in TEXT, or nil."
  (with-temp-buffer
    (insert text)
    (eprof-firefox-read-file "/tmp/profile.json")))

(defun eprof-firefox-tests--contents (profile)
  "Return what PROFILE has, with functions by name."
  (cl-flet ((samples (samples)
              (mapcar (lambda (sample)
                        (list (aref (eprof-profile-threads profile)
                                    (aref sample 1))
                              (aref sample 2)
                              (mapcar (lambda (f)
                                        (eprof--function-name profile f))
                                      (aref sample 0))))
                      samples)))
    (list :samples (sort (samples (eprof-profile-samples profile))
                         (lambda (a b) (string< (format "%S" a)
                                                (format "%S" b))))
          :timeline (samples (eprof-profile-timeline profile))
          :times (append (eprof-profile-wall-times profile) nil)
          :markers (append (eprof-profile-markers profile) nil))))

(ert-deftest eprof-firefox-versions ()
  "Old and new versions of the format say the same."
  (let ((old (eprof-firefox-tests--read eprof-firefox-tests--old))
        (new (eprof-firefox-tests--read eprof-firefox-tests--new)))
    (dolist (part '(eprof-firefox-tests--contents eprof-profile-functions
                    eprof-profile-locations eprof-profile-interval
                    eprof-profile-start-time eprof-profile-mode))
      (should (equal (funcall part old) (funcall part new))))
    (should (equal (eprof-firefox-tests--contents new)
                   '(:samples (("main (app 10)" 1 ("start" "work"))
                               ("main (app 10)" 2 ("start" "work2"))
                               ("other (child 11)" 1 ("start")))
                     :timeline (("main (app 10)" 1 ("start" "work"))
                                ("main (app 10)" 1 ("start" "work2"))
                                ("main (app 10)" 1 ("start" "work2"))
                                ("other (child 11)" 1 ("start")))
                     :times (0 1000 3000 2250)
                     :markers
                     ((:user 0 "Load" 0 200 nil)
                      (:user 0 "Load" 500 2000
                             (:details "x.org (2.5 kB)"))
                      (:user 0 "Paint" 1000 1000 nil)
                      (:user 0 "Paint" 1500 2500 nil)))))
    (should (equal (append (eprof-profile-functions new) nil)
                   '(("start" nil :foreign)
                     ("work" "libapp.so" :foreign)
                     ("work2" "https://x.org" :code))))
    (should (equal (append (eprof-profile-locations new) nil)
                   '(nil (:file "/src/app.c" :line 12)
                         (:file "https://x.org/a.js" :line 7))))
    (should (= (eprof-profile-start-time new) 1000500))
    (should (= (eprof-profile-interval new) 0.001))))

(ert-deftest eprof-firefox-origin ()
  "Time counts from when profiling started, or the first sample or marker."
  (cl-flet ((times (from to)
              (let ((profile (eprof-firefox-tests--read
                              (replace-regexp-in-string
                               (regexp-quote from) to
                               eprof-firefox-tests--new t t))))
                (list (eprof--full-range profile)
                      (aref (eprof-profile-wall-times profile) 0)
                      (nth 3 (aref (eprof-profile-markers profile) 1))
                      (eprof-profile-start-time profile)))))
    (let ((meta "\"startTime\": 1000000,"))
      (should (equal (times meta meta) '((0 . 3001) 0 500 1000500)))
      (should (equal (times meta (concat meta " \"profilingStartTime\": 490,
                                         \"profilingEndTime\": 510,"))
                     '((0 . 20000) 10000 10500 1000490)))
      ;; The Firefox Profiler wants both.
      (should (equal (times meta (concat meta " \"profilingStartTime\": 490,"))
                     '((0 . 3001) 0 500 1000500))))
    ;; A marker before the first sample.
    (should (equal (car (times "500.5, 501" "498, 501")) '(0 . 5001)))))

(defun eprof-firefox-tests--simple (samples &optional meta)
  "Return a profile in JSON with SAMPLES and META, whose functions are a and b."
  (format "{\"meta\": {\"interval\": 2, \"preprocessedProfileVersion\": 56 %s},
 \"shared\": {\"stringArray\": [\"a\", \"b\"]},
 \"threads\": [{\"name\": \"t\", \"samples\": {%s},
  \"stackTable\": {\"frame\": [0, 1], \"prefix\": [null, 0]},
  \"frameTable\": {\"func\": [0, 1]}, \"funcTable\": {\"name\": [0, 1]}}]}"
          (or meta "") samples))

(ert-deftest eprof-firefox-weights ()
  "Samples can weigh bytes, or milliseconds."
  (let ((profile (eprof-firefox-tests--read
                  (eprof-firefox-tests--simple
                   "\"stack\": [0, 1, 1], \"time\": [0, 1, 2],
\"weight\": [100, 2000, 5], \"weightType\": \"bytes\""))))
    (should (eq (eprof-profile-unit profile) 'bytes))
    (should (eq (eprof-profile-mode profile) :alloc))
    (should-not (eprof-profile-timeline profile))
    (should (equal (mapcar (lambda (s) (aref s 2))
                           (eprof-profile-samples profile))
                   '(100 2005))))
  ;; The interval is 2 ms: 15 ms are some 7 samples, whatever each one is.
  (let ((profile (eprof-firefox-tests--read
                  (eprof-firefox-tests--simple
                   "\"stack\": [0, 1, 1, 1, 1], \"time\": [0, 1, 2, 3, 4],
\"weight\": [11, 1, 1, 1, 1], \"weightType\": \"tracing-ms\""))))
    (should (<= 7 (cl-loop for s across (eprof-profile-samples profile)
                           sum (aref s 2))
                8)))
  (should-error (eprof-firefox-tests--read
                 (eprof-firefox-tests--simple
                  "\"stack\": [0, 1], \"time\": [0, 1], \"weight\": [1, -1]"))
                :type 'user-error))

(ert-deftest eprof-firefox-modes ()
  "Whether threads are sampled when idle shows in the CPU time they use."
  (pcase-dolist
      (`(,mode ,meta ,samples)
       '((:cpu ", \"sampleUnits\": {\"threadCPUDelta\": \"ns\"}"
               "\"threadCPUDelta\": [null, 2000000, 1900000, 2000000]")
         (:time ", \"sampleUnits\": {\"threadCPUDelta\": \"µs\"}"
                "\"threadCPUDelta\": [null, 2000, 0, 0]")
         (:time ", \"product\": \"Firefox\"" "\"x\": 1")
         (:samples "" "\"x\": 1")))
    (let ((profile (eprof-firefox-tests--read
                    (eprof-firefox-tests--simple
                     (concat "\"stack\": [0, 1, 1, 0], \"time\": [0, 2, 4, 6], "
                             samples)
                     meta))))
      (should (eq (eprof-profile-mode profile) mode))
      (when (eq mode :cpu)
        (should (equal (append (eprof-profile-cpu-times profile) nil)
                       '(0 2000 3900 5900)))))))

(ert-deftest eprof-firefox-detection ()
  "Other JSON, and other files, are left for other readers."
  (dolist (text '("" "{}" "{\"meta\": {}}" "[1, 2]" "{broken" "a;b 3"
                  "{\"traceEvents\": []}" "{\"meta\": 3, \"threads\": []}"))
    (should-not (eprof-firefox-tests--read text)))
  ;; As Firefox itself writes it.
  (should-error (eprof-firefox-tests--read
                 "{\"meta\": {\"version\": 34}, \"threads\":
[{\"samples\": {\"schema\": {\"stack\": 0}, \"data\": []}}]}")
                :type 'user-error)
  (should-error (eprof-firefox-tests--read
                 "{\"meta\": {\"preprocessedProfileVersion\": 60},
\"threads\": []}")
                :type 'user-error))

(ert-deftest eprof-firefox-round-trip ()
  "What eprof exports comes back, but for what the format lacks."
  (let* ((file (make-temp-file "eprof" nil ".json.gz"))
         (profile (eprof-tests--profile))
         (names (lambda (samples)
                  (sort (mapcar (lambda (entry) (format "%S" entry)) samples)
                        #'string<)))
         (eprof-downcase-names nil))
    (setf (eprof-profile-wall-times profile)
          (vconcat (number-sequence 0 100000 10000))
          (eprof-profile-product profile) "SBCL"
          (eprof-profile-records-markers profile) t
          (eprof-profile-markers profile)
          (vector (list :gc nil "GC" 15000 16000
                        '(:usage-before 5000 :usage-after 1000 :generation 2))
                  (list :user 0 "phase" 20000 60000 nil)))
    (save-window-excursion
      (unwind-protect
          (progn
            (eprof-show profile :name "original")
            (eprof-export file)
            (eprof-find-file file)
            (let* ((read (eprof--profile))
                   (contents (eprof-firefox-tests--contents read))
                   (original (eprof-firefox-tests--contents profile)))
              (should-not (eq read profile))
              (should (equal (plist-get contents :samples)
                             (plist-get original :samples)))
              (should (equal (funcall names (eprof-profile-functions read))
                             (funcall names (eprof-profile-functions profile))))
              (should (equal (eprof-profile-product read) "SBCL"))
              ;; Once, though it was in both threads.
              (should (equal (car (plist-get contents :markers))
                             (aref (eprof-profile-markers profile) 0)))
              (should (equal (mapcar (lambda (m) (seq-take m 5))
                                     (cdr (plist-get contents :markers)))
                             '((:user 0 "phase" 20000 60000))))))
        (delete-file file)
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-firefox-processes ()
  "Threads keep their processes, and so does a profile exported again."
  (skip-unless (featurep 'let-alist))
  (let ((old (eprof-firefox-tests--read eprof-firefox-tests--old))
        (new (eprof-firefox-tests--read eprof-firefox-tests--new)))
    (should (equal (eprof-profile-thread-info old)
                   (eprof-profile-thread-info new)))
    (should (equal (eprof-profile-thread-info new)
                   [(:pid "10" :process "app" :tid 10 :main t :name "main")
                    (:pid "11" :process "child" :tid 12 :name "other")]))
    (let ((threads (alist-get 'threads
                              (eprof--firefox-profile
                               (eprof--make-state new nil)))))
      (should (equal (mapcar (lambda (thread)
                               (let-alist thread
                                 (list .name .processName .pid .tid
                                       .isMainThread)))
                             threads)
                     '(("main" "app" "10" 10 t)
                       ("other" "child" "11" 12 :false)))))))

(defconst eprof-firefox-tests--counters
  "\"counters\": [
  {\"name\": \"processCPU\", \"category\": \"CPU\", \"pid\": \"10\",
   \"mainThreadIndex\": 0,
   \"samples\": {\"length\": 2, \"time\": [501, 502], \"count\": [5, 7]},
   \"display\": {\"graphType\": \"line-rate\", \"unit\": \"percent\",
                 \"color\": \"grey\", \"label\": \"Process CPU\", \"sortWeight\": 40}},
  {\"name\": \"malloc\", \"category\": \"Memory\", \"description\": \"Memory allocated\",
   \"pid\": \"11\", \"mainThreadIndex\": 1,
   \"sampleGroups\": [{\"samples\": {\"length\": 3, \"timeDeltas\": [501, 1, 1],
                                   \"count\": [100, -20, 5], \"number\": [3, 1, 2]}}]},
  {\"name\": \"unknown\", \"pid\": \"99\", \"mainThreadIndex\": 7,
   \"samples\": {\"length\": 1, \"time\": [501], \"count\": [1]}}],"
  "Counters of the profile `eprof-firefox-tests--new': of its two
processes, in old and new versions of the format, and of a process
that isn't there.")

(defun eprof-firefox-tests--with-counters ()
  "Return `eprof-firefox-tests--new', read with counters."
  (eprof-firefox-tests--read
   (replace-regexp-in-string "^ \"threads\": \\["
                             (concat " " eprof-firefox-tests--counters
                                     "\n \"threads\": [")
                             eprof-firefox-tests--new t t)))

(defun eprof-firefox-tests--counter (counter)
  "Return COUNTER as a plist, with its slots as keys."
  (cl-loop for slot in '(name description kind unit color thread times counts
                              numbers)
           nconc (list (intern (format ":%s" slot))
                       (cl-struct-slot-value 'eprof-counter slot counter))))

(ert-deftest eprof-firefox-counters ()
  "Counters are read as the Firefox Profiler shows them, and exported."
  (skip-unless (featurep 'let-alist))
  (let ((profile (eprof-firefox-tests--with-counters)))
    ;; By the weights of their order.
    (should (equal (mapcar #'eprof-firefox-tests--counter
                           (eprof-profile-counters profile))
                   '((:name "Memory" :description "Memory allocated"
                            :kind :accumulated :unit :bytes :color "orange"
                            :thread 1 :times [1000 2000 3000]
                            :counts [100 -20 5] :numbers [3 1 2])
                     (:name "Process CPU" :description nil :kind :rate
                            :unit :percent :color "grey" :thread 0
                            :times [1000 2000] :counts [5 7] :numbers nil)
                     (:name "unknown" :description nil :kind :rate
                            :unit :number :color "grey" :thread nil
                            :times [1000] :counts [1] :numbers nil))))
    (let ((counters (alist-get 'counters
                               (eprof--firefox-profile
                                (eprof--make-state profile nil)))))
      ;; That of no thread can't be shown.
      (should (equal (mapcar (lambda (counter)
                               (let-alist counter
                                 (list .name .category .pid .mainThreadIndex
                                       .samples.time .samples.count
                                       .samples.number .display.graphType
                                       .display.unit .display.label)))
                             counters)
                     '(("Memory" "Memory" "11" 1 [1.0 2.0 3.0] [100 -20 5]
                        [3 1 2] "line-accumulated" "bytes" "Memory")
                       ("processCPU" "CPU" "10" 0 [1.0 2.0] [5 7] nil
                        "line-rate" "percent" "Process CPU")))))))

(ert-deftest eprof-firefox-byte-rates ()
  "Rates of bytes are exported with their unit, for tooltips too."
  (skip-unless (featurep 'let-alist))
  (let ((profile (eprof-firefox-tests--with-counters)))
    (setf (eprof-profile-counters profile)
          (vector (eprof--make-counter :name "Allocation" :kind :rate
                                       :unit :bytes :thread 0
                                       :times [1000 2000] :counts [5 7])))
    (let-alist (aref (alist-get 'counters
                                (eprof--firefox-profile
                                 (eprof--make-state profile nil)))
                     0)
      (should (equal .display.graphType "line-rate"))
      (should (equal .display.unit "bytes"))
      (should (equal (mapcar (lambda (row)
                               (let-alist row (list .source .format.unit)))
                             .display.tooltipRows)
                     '(("rate" "bytes-per-second") ("sample-number" "number")
                       (nil nil) ("count-range" "bytes")
                       ("selection-total" "bytes")))))))

(provide 'eprof-firefox-tests)

;;; eprof-firefox-tests.el ends here
