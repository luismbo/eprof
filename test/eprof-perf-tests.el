;;; eprof-perf-tests.el --- Tests of eprof-perf -*- lexical-binding: t; -*-

(require 'eprof-perf)
(require 'eprof-tests)

(defconst eprof-perf-tests--output "# ========
# captured on    : Sat Dec 19 18:00:00 2026
# cmdline : /usr/bin/perf record -g ./app
# ========
#
perf-exec  100 [000]    10.000000:          1 cycles:P: 
\tffffffff81000010 native_write_msr+0x4 ([kernel.kallsyms])
\tffffffff81000020 do_syscall_64+0x5b ([kernel.kallsyms])

app one  100 [000]    10.001000:     250000 cycles:P: 
\t    7f0000000010 write+0x4f (/usr/lib/libc.so.6)
\t    550000000020 flush(int, char const*)+0x10 (/home/me/app (deleted))
\t    550000000030 main+0x1d (/home/me/app (deleted))

app one  100 [001]    10.002000:     250000 cycles:P: 
\t    550000000011 tiny (inlined)
\t    550000000011 main+0x2d (/home/me/app (deleted))

worker  100/101 [002]    10.001500:     250000 cycles:P: 
\tffffffffc0000010 nf_hook+0x1 ([nf_conntrack])
\t    7f0000000099 [unknown] (/usr/lib/libssl.so.3)
\t    7f0000000098 [unknown] ([unknown])
\t    7f0000000030 main+0x1d (/usr/lib/libssl.so.3)

swapper     0 [003]    10.002500:     250000 cycles:P: 
\tffffffff81000030 intel_idle+0x1 ([kernel.kallsyms])

"
  "What perf script prints for a few samples.")

(defun eprof-perf-tests--read (text)
  "Return the profile in TEXT, or nil."
  (with-temp-buffer
    (insert text)
    (eprof-perf-read-file "/tmp/out.perf")))

(defun eprof-perf-tests--samples (profile &optional timeline)
  "Return the (THREAD . NAMES) of PROFILE's samples, or of its TIMELINE."
  (mapcar (lambda (sample)
            (cons (aref (eprof-profile-threads profile) (aref sample 1))
                  (mapcar (lambda (f) (eprof--function-name profile f))
                          (aref sample 0))))
          (if timeline
              (eprof-profile-timeline profile)
            (eprof-profile-samples profile))))

(ert-deftest eprof-perf-samples ()
  "Threads, stacks and times are read."
  (let ((profile (eprof-perf-tests--read eprof-perf-tests--output)))
    (should (equal (eprof-perf-tests--samples profile)
                   '(("app one 100" "do_syscall_64" "native_write_msr")
                     ("app one 100" "main" "flush(int, char const*)" "write")
                     ("app one 100" "main" "tiny")
                     ("worker 101" "main (libssl.so.3)" "[unknown]"
                      "[libssl.so.3]" "nf_hook")
                     ("swapper, CPU 3" "intel_idle"))))
    ;; In order of time.
    (should (equal (mapcar #'car (eprof-perf-tests--samples profile t))
                   '("app one 100" "app one 100" "worker 101" "app one 100"
                     "swapper, CPU 3")))
    (should (equal (append (eprof-profile-wall-times profile) nil)
                   '(0 1000 1500 2000 2500)))
    (should (eq (eprof-profile-mode profile) :cpu))
    (should (= (eprof-profile-interval profile) 0.001))
    (pcase-dolist (`(,name ,group ,kind)
                   '(("do_syscall_64" "kernel" :foreign)
                     ("nf_hook" "[nf_conntrack]" :foreign)
                     ("write" "libc.so.6" :code)
                     ("main" "app" :code)
                     ("tiny" "app" :code)
                     ("[libssl.so.3]" "libssl.so.3" :unknown)
                     ("[unknown]" nil :unknown)))
      (let ((id (gethash name (eprof-profile-names profile))))
        (should (equal (eprof--function-group profile id) group))
        (should (eq (eprof--function-kind profile id) kind))))))

(ert-deftest eprof-perf-variants ()
  "Fields depend on perf's version and options."
  (pcase-dolist
      (`(,text . ,expected)
       '(;; No -g.
         ("     app    12 [001] 5.000001:   1 cycles:u:   5500 main+0x1 (/x/app)
     app    12 [001] 5.000002:   1 cycles:u:   5500 f(int)+0x1 (/x/app)"
          ("app 12" "main") ("app 12" "f(int)"))
         ;; No CPU, nor period.
         ("app 12 5.000001: cpu-clock:pppH: \n\t55 main (/x/app)\n\n"
          ("app 12" "main"))
         ;; No time.
         ("app 12 [001] 1 cycles: \r\n\t55 main (/x/app)\r\n\r\n"
          ("app 12" "main"))
         ;; Odd commands, and tracepoints without stacks.
         ("kworker/0:1 7 [000] 5.1: sched:sched_switch: prev_comm=a b ==> c
Web 2 Content 8 [000] 5.2: sched:sched_switch: prev_comm=d"
          ("kworker/0:1 7" "[no stack]") ("Web 2 Content 8" "[no stack]"))
         ;; Both kinds of core.
         ("a 1 [0] 5.1: 1 cpu_core/cycles/P: \n\t55 f (/x/a)

a 1 [1] 5.2: 1 cpu_atom/cycles/P: \n\t55 g (/x/a)\n"
          ("a 1" "f") ("a 1" "g"))))
    (should (equal (eprof-perf-tests--samples (eprof-perf-tests--read text))
                   expected)))
  (should-not (eprof-profile-timeline
               (eprof-perf-tests--read
                "app 12 [001] 1 cycles: \n\t55 main (/x/app)\n")))
  (dolist (text '("" "# only comments\n" "main;f 3\n" "hello world 3\n"
                  "(:format 2)"))
    (should-not (eprof-perf-tests--read text)))
  (should-error (eprof-perf-tests--read "PERFILE2xxx") :type 'user-error))

(ert-deftest eprof-perf-events ()
  "With many events, ask which to show, offering the most common."
  (let ((text "a 1 [0] 5.1: 1 page-faults: \n\t55 f (/x/a)

a 1 [0] 5.2: 1 cycles:ppp: \n\t55 g (/x/a)

a 1 [0] 5.3: 1 cycles:ppp: \n\t55 g (/x/a)\n")
        (noninteractive nil) (default nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt events &rest arguments)
                 (should (equal (mapcar #'car events)
                                '("cycles" "page-faults")))
                 (setq default (nth 4 arguments))
                 "page-faults")))
      (let ((profile (eprof-perf-tests--read text)))
        (should (equal default "cycles"))
        (should (eq (eprof-profile-mode profile) :samples))
        (should (equal (eprof-perf-tests--samples profile)
                       '(("a 1" "f"))))))))

(ert-deftest eprof-perf-files ()
  "Files open in the views, with their times, and source lines if any."
  (let ((file (make-temp-file "eprof" nil ".perf"
                              "a 1 [0] 5.1: 1 cycles: 
\t55 tiny+0x2
  code.c:3 (inlined)
\t55 f+0x2 (/x/a)
  code.c:12
\t66 main+0x2 (/x/a)
  code.c:30
\t77 [unknown] (/x/libc.so.6)
  libc.so.6[29ca8]
\t88 start+0x2 (/x/a)
  ??:0

a 1 [0] 5.2: 1 cycles: 
\t57 f+0x4 (/x/a)
  code.c:9
\t66 main+0x2 (/x/a)
  code.c:30

")))
    (save-window-excursion
      (unwind-protect
          (progn
            (eprof-find-file file)
            (let ((profile (eprof--profile)))
              (should (eprof--times-known-p profile))
              (should (= (length (eprof-profile-functions profile)) 5))
              (should (equal (eprof-backend-file-lines
                              (eprof--backend eprof--state) profile)
                             [nil nil ("code.c" . 30) ("code.c" . 9)
                               ("code.c" . 3)]))
              (should (equal (aref (eprof-profile-functions profile) 4)
                             '("tiny" "a" :code)))))
        (delete-file file)
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-perf-processes ()
  "With their ids, threads are of processes, whose main thread has theirs."
  (let* ((profile (eprof-perf-tests--read eprof-perf-tests--output))
         (threads (eprof-profile-threads profile)))
    (should (equal (cl-loop for i below (length threads)
                            collect (cons (aref threads i)
                                          (aref (eprof-profile-thread-info
                                                 profile)
                                                i)))
                   '(("app one 100" :pid 100 :process "app one" :tid 100
                      :main t)
                     ("worker 101" :pid 100 :process "app one" :tid 101)
                     ("swapper, CPU 3"))))))

(provide 'eprof-perf-tests)

;;; eprof-perf-tests.el ends here
