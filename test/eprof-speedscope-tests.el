;;; eprof-speedscope-tests.el --- Tests of eprof-speedscope -*- lexical-binding: t; -*-

(require 'eprof-speedscope)
(require 'eprof-tests)

(defun eprof-speedscope-tests--read (text)
  "Return the profile that TEXT, a file, has."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((profile (run-hook-with-args-until-success 'eprof-file-readers "x")))
      (should (eprof-profile-p profile))
      profile)))

(defun eprof-speedscope-tests--file (unit &rest profiles)
  "Return a file with PROFILES, JSON objects without name, in UNIT."
  (format "{\"$schema\": \"https://www.speedscope.app/file-format-schema.json\",
 \"exporter\": \"test\",
 \"shared\": {\"frames\": [{\"name\": \"a\", \"file\": \"/src/x.py\", \"line\": 3},
   {\"name\": \"b\"}, {\"name\": \"a\", \"file\": \"lib\"}]},
 \"profiles\": [%s]}"
          (mapconcat (lambda (profile)
                       (format "{\"name\": \"t\", \"unit\": \"%s\", %s}"
                               unit profile))
                     profiles ", ")))

(defun eprof-speedscope-tests--named (profile)
  "Return the samples of PROFILE, with the names of functions."
  (mapcar (lambda (sample)
            (list (mapcar (lambda (f) (eprof--function-name profile f))
                          (aref sample 0))
                  (aref sample 1) (aref sample 2)))
          (eprof-profile-samples profile)))

(ert-deftest eprof-speedscope-read-sampled ()
  "Samples with regular weights are kept as they are."
  (let ((profile
         (eprof-speedscope-tests--read
          (eprof-speedscope-tests--file
           "milliseconds"
           "\"type\": \"sampled\", \"startValue\": 100, \"endValue\": 141,
            \"samples\": [[0, 1], [], [0, 1], [2]], \"weights\": [10, 10, 11, 10]"
           "\"type\": \"sampled\", \"startValue\": 120, \"endValue\": 130,
            \"samples\": [[1]], \"weights\": [10]"))))
    (should (equal (eprof-speedscope-tests--named profile)
                   '((("a" "b") 0 2) (("a (lib)") 0 1) (("b") 1 1))))
    (should (equal (append (eprof-profile-threads profile) nil)
                   '("t" "t <2>")))
    (should (equal (append (eprof-profile-wall-times profile) nil)
                   '(10000 31000 41000 30000)))
    (should (= (eprof-profile-interval profile) 0.01))
    (should (equal (append (eprof-profile-locations profile) nil)
                   '((:file "/src/x.py" :line 3) nil nil)))
    (should (equal (eprof--function-group profile 2) "lib"))))

(ert-deftest eprof-speedscope-read-evented ()
  "The times of calls become regular samples."
  (let ((profile
         (eprof-speedscope-tests--read
          (eprof-speedscope-tests--file
           "seconds"
           ;; The last call has no end, and one end has no call.
           "\"type\": \"evented\", \"startValue\": 0, \"endValue\": 10,
            \"events\": [{\"type\": \"O\", \"frame\": 0, \"at\": 0},
                        {\"type\": \"O\", \"frame\": 1, \"at\": 2},
                        {\"type\": \"C\", \"frame\": 2, \"at\": 2},
                        {\"type\": \"C\", \"frame\": 1, \"at\": 5},
                        {\"type\": \"C\", \"frame\": 0, \"at\": 6},
                        {\"type\": \"O\", \"frame\": 1, \"at\": 8}]"))))
    (should (eq (eprof-profile-mode profile) :time))
    (should (equal (eprof-speedscope-tests--named profile)
                   '((("a") 0 3000) (("a" "b") 0 3000) (("b") 0 2000))))
    (should (= (eprof-profile-interval profile) 0.001))))

(ert-deftest eprof-speedscope-read-untimed ()
  "Weights without a unit of time are counts or bytes."
  (let* ((text "\"type\": \"sampled\", \"startValue\": 0, \"endValue\": 12,
                \"samples\": [[0], [1], [0]], \"weights\": [5, 3, 4]")
         (profile (eprof-speedscope-tests--read
                   (eprof-speedscope-tests--file "none" text))))
    (should-not (eprof--times-known-p profile))
    (should (equal (eprof-speedscope-tests--named profile)
                   '((("a") 0 9) (("b") 0 3))))
    (setq profile (eprof-speedscope-tests--read
                   (eprof-speedscope-tests--file "bytes" text)))
    (should (eq (eprof-profile-unit profile) 'bytes))))

(ert-deftest eprof-speedscope-round-trip ()
  "What eprof saves for speedscope can be opened, with the same shares."
  (require 'eprof-demo)
  (let* ((eprof-downcase-names nil)
         (original (eprof-demo--profile))
         (copy (eprof-speedscope-tests--read
                (decode-coding-string
                 (eprof--speedscope-json (eprof--make-state original nil))
                 'utf-8))))
    (should (equal (eprof-profile-threads copy)
                   (eprof-profile-threads original)))
    (cl-flet ((share (profile name)
                ;; Of the main thread's time with NAME running.
                (let ((id (gethash name (eprof-profile-names profile)))
                      (all 0) (with 0))
                  (cl-loop for (stack start end)
                           in (eprof--thread-samples-between
                               profile 0 (eprof--full-range profile))
                           unless (eq (eprof--function-kind
                                       profile (aref stack 0))
                                      :gc)
                           do (cl-incf all (- end start))
                           (when (cl-find id stack)
                             (cl-incf with (- end start))))
                  (/ with (float all)))))
      (dolist (name '("SPROF-DEMO::FIB" "SPROF-DEMO::PHASE-2"
                      "SPROF-DEMO::SORT-STUFF"))
        (should (< (abs (- (share original name) (share copy name)))
                   0.02))))))

(provide 'eprof-speedscope-tests)

;;; eprof-speedscope-tests.el ends here
