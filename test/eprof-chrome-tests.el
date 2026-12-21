;;; eprof-chrome-tests.el --- Tests of eprof-chrome -*- lexical-binding: t; -*-

(require 'eprof-chrome)
(require 'eprof-tests)
(require 'eprof-firefox-tests)

(defun eprof-chrome-tests--read (text)
  "Return the profile that TEXT, a file, has."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((profile (run-hook-with-args-until-success 'eprof-file-readers "x")))
      (should (eprof-profile-p profile))
      profile)))

(defun eprof-chrome-tests--leaves (profile)
  "Return the (NAME THREAD COUNT) of the samples of PROFILE, by name."
  (sort (mapcar (lambda (sample)
                  (list (mapconcat (lambda (f) (eprof--function-name profile f))
                                   (aref sample 0) ";")
                        (aref sample 1) (aref sample 2)))
                (eprof-profile-samples profile))
        (lambda (a b) (string< (car a) (car b)))))

(defconst eprof-chrome-tests--nodes
  "[{\"id\": 1, \"callFrame\": {\"functionName\": \"(root)\", \"url\": \"\",
                            \"lineNumber\": -1}, \"children\": [2, 4, 5]},
    {\"id\": 2, \"callFrame\": {\"functionName\": \"\", \"lineNumber\": 4,
      \"url\": \"file:///app/node_modules/@x/y/lib/a.js\"}, \"children\": [3]},
    {\"id\": 3, \"callFrame\": {\"functionName\": \"push\", \"url\": \"\",
                            \"lineNumber\": -1}},
    {\"id\": 4, \"callFrame\": {\"functionName\": \"(idle)\", \"url\": \"\"}},
    {\"id\": 5, \"callFrame\": {\"functionName\": \"(garbage collector)\",
                            \"url\": \"\"}}]")

(ert-deftest eprof-chrome-cpuprofile ()
  "CPU profiles have the times of samples, without the idle ones."
  (let ((profile
         (eprof-chrome-tests--read
          (format "{\"nodes\": %s, \"startTime\": 5000, \"endTime\": 9000,
  \"samples\": [2, 3, 4, 3, 5], \"timeDeltas\": [100, 1000, 1000, 1000, -200]}"
                  eprof-chrome-tests--nodes))))
    (should (equal (eprof-chrome-tests--leaves profile)
                   '(("(anonymous)" 0 1) ("(anonymous);push" 0 2)
                     ("(garbage collector)" 0 1))))
    ;; Time never goes back.
    (should (equal (append (eprof-profile-wall-times profile) nil)
                   '(100 1100 3100 3100)))
    ;; It counts from when profiling started.
    (should (equal (eprof--full-range profile) '(0 . 4000)))
    (should (= (eprof-profile-interval profile) 0.001))
    (should (equal (append (eprof-profile-functions profile) nil)
                   '(("(anonymous)" "@x/y" :code) ("push" nil :foreign)
                     ("(garbage collector)" nil :gc))))
    (should (equal (aref (eprof-profile-locations profile) 0)
                   '(:file "/app/node_modules/@x/y/lib/a.js" :line 5)))))

(ert-deftest eprof-chrome-old-cpuprofile ()
  "Old CPU profiles have a tree of nodes."
  (should (equal (eprof-chrome-tests--leaves
                  (eprof-chrome-tests--read
                   "{\"head\": {\"functionName\": \"(root)\", \"id\": 1, \"url\": \"\",
  \"children\": [{\"functionName\": \"a\", \"id\": 2, \"url\": \"\", \"children\": [
    {\"functionName\": \"b\", \"id\": 3, \"url\": \"\", \"children\": []}]}]},
 \"samples\": [2, 3, 3], \"timestamps\": [10, 20, 30]}"))
                 '(("a" 0 1) ("a;b" 0 2)))))

(ert-deftest eprof-chrome-heapprofile ()
  "Heap profiles count bytes."
  (let ((profile
         (eprof-chrome-tests--read
          "{\"head\": {\"callFrame\": {\"functionName\": \"(root)\"}, \"selfSize\": 0,
  \"children\": [{\"callFrame\": {\"functionName\": \"a\"}, \"selfSize\": 100,
    \"children\": [{\"callFrame\": {\"functionName\": \"b\"}, \"selfSize\": 50,
                   \"children\": []}]}]}}")))
    (should (eq (eprof-profile-unit profile) 'bytes))
    (should (equal (eprof-chrome-tests--leaves profile)
                   '(("a" 0 100) ("a;b" 0 50))))))

(defun eprof-chrome-tests--trace (&rest events)
  "Return a trace with EVENTS, each the inside of a JSON object."
  (concat "[" (mapconcat (lambda (event) (format "{\"pid\": 1, %s}" event))
                         events ", ")
          "]"))

(ert-deftest eprof-chrome-trace-profiles ()
  "A trace's CPU profiles come in chunks, and its events are markers."
  (let* ((chunks
          (list
           "\"tid\": 7, \"ph\": \"M\", \"name\": \"thread_name\",
            \"args\": {\"name\": \"CrRendererMain\"}"
           "\"tid\": 7, \"ph\": \"M\", \"name\": \"process_name\",
            \"args\": {\"name\": \"Renderer\"}"
           "\"tid\": 7, \"ph\": \"P\", \"name\": \"Profile\", \"id\": \"0x1\",
            \"ts\": 5000, \"args\": {\"data\": {\"startTime\": 5000}}"
           (format "\"tid\": 9, \"ph\": \"P\", \"name\": \"ProfileChunk\",
            \"id\": \"0x1\", \"ts\": 5100, \"args\": {\"data\": {
            \"cpuProfile\": {\"nodes\": %s, \"samples\": [2]},
            \"timeDeltas\": [0]}}" eprof-chrome-tests--nodes)
           "\"tid\": 9, \"ph\": \"P\", \"name\": \"ProfileChunk\", \"id\": \"0x1\",
            \"ts\": 5200, \"args\": {\"data\": {\"cpuProfile\": {
            \"nodes\": [{\"id\": 6, \"parent\": 2,
                        \"callFrame\": {\"functionName\": \"late\"}}],
            \"samples\": [6, 6]}, \"timeDeltas\": [1000, 1000]}}"
           "\"tid\": 9, \"ph\": \"P\", \"name\": \"ProfileChunk\", \"id\": \"0x1\",
            \"ts\": 5300, \"args\": {}"
           "\"tid\": 7, \"ph\": \"X\", \"name\": \"Click\", \"ts\": 5500,
            \"dur\": 200, \"args\": {\"data\": {\"type\": \"mouse\"}}"
           "\"tid\": 8, \"ph\": \"X\", \"name\": \"Other\", \"ts\": 5500, \"dur\": 1"
           "\"tid\": 7, \"ph\": \"B\", \"name\": \"MinorGC\", \"ts\": 5800,
            \"args\": {\"usedHeapSizeBefore\": 3000}"
           "\"tid\": 7, \"ph\": \"E\", \"name\": \"MinorGC\", \"ts\": 5900,
            \"args\": {\"usedHeapSizeAfter\": 1000}"
           "\"tid\": 7, \"ph\": \"I\", \"name\": \"Mark\", \"ts\": 6000"))
         (profile (eprof-chrome-tests--read
                   (apply #'eprof-chrome-tests--trace chunks))))
    (should (equal (append (eprof-profile-threads profile) nil)
                   '("CrRendererMain")))
    ;; It is the main thread by its name.
    (should (equal (eprof-profile-thread-info profile)
                   [(:pid "1" :process "Renderer" :tid 7 :main t
                          :name "CrRendererMain")]))
    (should (equal (eprof-chrome-tests--leaves profile)
                   '(("(anonymous)" 0 1) ("(anonymous);late" 0 2))))
    (should (equal (mapcar (lambda (marker) (append marker nil))
                           (eprof-profile-markers profile))
                   '((:user 0 "Click" 500 700 (:details "mouse"))
                     (:gc nil "GC" 800 900 (:generation 0 :usage-before 3000
                                                        :usage-after 1000))
                     (:user 0 "Mark" 1000 1000 nil))))))

(ert-deftest eprof-chrome-trace-spans ()
  "Without CPU profiles, events with a duration are shown as calls."
  (let* ((text (eprof-chrome-tests--trace
                ;; Out of order, with times in strings.
                "\"tid\": 1, \"ph\": \"X\", \"name\": \"inner\", \"ts\": 2000,
                 \"dur\": 3000"
                "\"tid\": 1, \"ph\": \"X\", \"name\": \"outer\", \"ts\": \"1000\",
                 \"dur\": \"5000\", \"cat\": \"c\""
                "\"tid\": 1, \"ph\": \"b\", \"name\": \"load\", \"id\": 1, \"ts\": 1500"
                "\"tid\": 1, \"ph\": \"e\", \"name\": \"load\", \"id\": 1, \"ts\": 2500"
                ;; It ends after what it is in, and is cut.
                "\"tid\": 1, \"ph\": \"X\", \"name\": \"late\", \"ts\": 5500,
                 \"dur\": 9000"
                "\"tid\": 2, \"ph\": \"B\", \"name\": \"open\", \"ts\": 9000"
                "\"tid\": 2, \"ph\": \"E\", \"ts\": 10000"
                "\"tid\": 3, \"ph\": \"i\", \"name\": \"alone\", \"ts\": 1"
                ;; Counters, of the process, not markers.
                "\"tid\": 2, \"ph\": \"C\", \"name\": \"queue\", \"ts\": 3000,
                 \"args\": {\"size\": 1, \"waiting\": 2}"
                "\"tid\": 2, \"ph\": \"C\", \"name\": \"queue\", \"ts\": 2000,
                 \"args\": {\"size\": 3}"
                "\"tid\": 2, \"ph\": \"C\", \"name\": \"jobs\", \"ts\": 2000,
                 \"args\": {\"n\": 5}"
                "\"tid\": 1, \"ph\": \"I\", \"name\": \"UpdateCounters\",
                 \"ts\": 4000, \"args\": {\"data\": {\"jsHeapSizeUsed\": 4096}}"))
         (profile (eprof-chrome-tests--read text)))
    (should (equal (mapcar #'eprof-firefox-tests--counter
                           (eprof-profile-counters profile))
                   '((:name "queue size" :description nil :kind :accumulated
                            :unit :number :color nil :thread 0
                            :times [1999 2999] :counts [3 -2] :numbers nil)
                     (:name "queue waiting" :description nil
                            :kind :accumulated :unit :number :color nil
                            :thread 0 :times [2999] :counts [2] :numbers nil)
                     (:name "jobs" :description nil :kind :accumulated
                            :unit :number :color nil :thread 0
                            :times [1999] :counts [5] :numbers nil)
                     (:name "JS heap" :description nil :kind :accumulated
                            :unit :bytes :color nil :thread 0
                            :times [3999] :counts [4096] :numbers nil))))
    (should (= (eprof-profile-interval profile) 1e-06))
    ;; The main thread has the id of its process.
    (should (equal (eprof-profile-thread-info profile)
                   [(:pid "1" :tid 1 :main t) (:pid "1" :tid 2)]))
    (should (equal (eprof-chrome-tests--leaves profile)
                   '(("open" 1 1000) ("outer" 0 1500) ("outer;inner" 0 3000)
                     ("outer;late" 0 500))))
    (should (equal (cl-loop for marker across (eprof-profile-markers profile)
                            collect (seq-take (append marker nil) 4))
                   '((:user 0 "load" 1499))))
    ;; Programs that were stopped leave it unfinished.
    (should (equal (eprof-chrome-tests--leaves
                    (eprof-chrome-tests--read
                     (concat (substring text 0 -1) ",\n")))
                   (eprof-chrome-tests--leaves profile)))))

(ert-deftest eprof-chrome-trace-samples ()
  "Traces can have samples of their own."
  (let ((profile
         (eprof-chrome-tests--read
          "{\"traceEvents\": [{\"ph\": \"M\", \"name\": \"thread_name\", \"pid\": 1,
   \"tid\": \"2\", \"args\": {\"name\": \"js\"}}],
 \"samples\": [{\"pid\": 1, \"tid\": \"2\", \"ts\": \"100\", \"weight\": \"1\", \"sf\": 2},
              {\"pid\": 1, \"tid\": \"2\", \"ts\": \"300\", \"weight\": \"1\", \"sf\": 1}],
 \"stackFrames\": {\"1\": {\"name\": \"[root]\", \"category\": \"root\"},
   \"2\": {\"name\": \"f(/x/a.js:3:4)\", \"category\": \"js\", \"parent\": 1}}}")))
    (should (equal (eprof-chrome-tests--leaves profile)
                   '(("[root]" 0 1) ("[root];f" 0 1))))
    (should (equal (append (eprof-profile-wall-times profile) nil) '(0 200)))
    (should (equal (eprof-profile-thread-info profile)
                   [(:pid "1" :tid 2 :name "js")]))
    (should (cl-find '(:file "/x/a.js" :line 3) (eprof-profile-locations profile)
                     :test #'equal))))

(ert-deftest eprof-chrome-others ()
  "Other files in JSON are not taken for these."
  (dolist (text '("{}" "[]" "[1, 2]" "{\"a\": [1]}" "[{\"a\": 1}" "{" "[" "x"
                  "{\"head\": 1}" "{\"nodes\": []}"))
    (with-temp-buffer
      (insert text)
      (should-not (eprof-firefox-read-file "x"))
      (should-not (eprof-speedscope-read-file "x"))
      (should-not (eprof-chrome-read-file "x")))))

(provide 'eprof-chrome-tests)

;;; eprof-chrome-tests.el ends here
