;;; eprof-tests.el --- Tests of eprof -*- lexical-binding: t; -*-
(require 'eprof)
(require 'eprof-export)

(defun eprof-tests--enlarge-frame ()
  "Make room for windows in batch mode, whose frame is tiny before Emacs 28."
  (when (and noninteractive (< (frame-height) 24))
    (set-frame-width nil 80)
    (set-frame-height nil 25)))

(eprof-tests--enlarge-frame)
(require 'ert)
(require 'let-alist)

(defvar eprof-flamegraph--top)

;;; A small profile, of a Lisp program.
;;;
;;;   0 main   1 a   2 b   3 c   4 malloc (foreign)
;;;
;;; Stacks, outermost first, with their sample counts:
;;;   main a b      3   (thread 0)
;;;   main a c      2   (thread 0)
;;;   main b        4   (thread 1)
;;;   main a b a b  1   (thread 0)
;;;   main malloc   1   (thread 1)
;;;
;;; The timeline, in the order the samples were taken:
;;;   thread 0: main a b x2, main a c x2, main a b, main a b a b
;;;   thread 1: main b x2, main malloc, main b x2

(defun eprof-tests--profile ()
  (eprof-parse-profile
   '(:group-label "package"
     :hideable ("Swank" . "swank")
     :case-folded t
     :mode :cpu
     :interval 0.01
     :threads ("main thread" "worker")
     :functions (("MAIN" "CL-USER" :lisp)
                 ("FOO::A" "FOO" :lisp)
                 ("FOO::B" "FOO" :lisp)
                 ("BAR::C" "BAR" :lisp)
                 ("malloc" nil :foreign))
     ;; (FUNCTION-ID PREFIX), indexed by stack id
     :stacks ((0 nil)                   ; 0: main
              (1 0)                     ; 1: main a
              (2 1)                     ; 2: main a b
              (3 1)                     ; 3: main a c
              (2 0)                     ; 4: main b
              (1 2)                     ; 5: main a b a
              (2 5)                     ; 6: main a b a b
              (4 0))                    ; 7: main malloc
     :samples ((2 0 3) (3 0 2) (4 1 4) (6 0 1) (7 1 1))
     :timeline ((2 0 2) (4 1 2) (3 0 2) (2 0 1) (7 1 1) (4 1 2) (6 0 1)))))

(defun eprof-tests--graph-buffer (view)
  "Return a scratch buffer for a flame graph or stack chart VIEW."
  (let ((buffer (get-buffer-create " *eprof-test*")))
    (with-current-buffer buffer
      (setq eprof--view view))
    buffer))

(defun eprof-tests--kill-buffers ()
  "Kill every profile buffer, and the help buffer."
  (dolist (buffer (buffer-list))
    (when (or (string-prefix-p "*eprof: " (buffer-name buffer))
              (equal (buffer-name buffer) (help-buffer)))
      (kill-buffer buffer))))

(defun eprof-tests--stacks (samples)
  "Return SAMPLES as a sorted list of (STACK-AS-LIST . COUNT)."
  (sort (mapcar (lambda (s) (cons (append (car s) nil) (cdr s))) samples)
        (lambda (a b) (string< (format "%S" a) (format "%S" b)))))

(defun eprof-tests--transform (&rest transforms)
  (eprof-tests--stacks
   (eprof--transform-samples (eprof-tests--profile)
                                   :transforms transforms)))

(defun eprof-tests--tree (node)
  "Return NODE's subtree as nested lists (FUNC TOTAL SELF CHILDREN...)."
  (cons (eprof-node-func node)
        (cons (eprof-node-total node)
              (cons (eprof-node-self node)
                    (mapcar #'eprof-tests--tree
                            (eprof-node-children node))))))

(ert-deftest eprof-parse-profile ()
  "Stacks are rebuilt from the prefix table, outermost frame first."
  (let ((profile (eprof-tests--profile)))
    (should (equal (aref (eprof-profile-samples profile) 3)
                   [[0 1 2 1 2] 0 1]))
    (should (equal (gethash "BAR::C" (eprof-profile-names profile)) 3))))

(ert-deftest eprof-transform-none ()
  (should (equal (eprof-tests--transform)
                 '(((0 1 2 1 2) . 1) ((0 1 2) . 3) ((0 1 3) . 2)
                   ((0 2) . 4) ((0 4) . 1)))))

(ert-deftest eprof-transform-focus-subtree ()
  (should (equal (eprof-tests--transform '(focus-subtree [0 1] nil))
                 '(((1 2 1 2) . 1) ((1 2) . 3) ((1 3) . 2)))))

(ert-deftest eprof-transform-focus-subtree-inverted ()
  "In the inverted tree, the path starts from the innermost frame."
  (should (equal (eprof-tests--transform '(focus-subtree [2 1] t))
                 '(((0 1 2 1) . 1) ((0 1) . 3)))))

(ert-deftest eprof-transform-focus-function ()
  "Focusing on a function starts stacks at its outermost frame."
  (should (equal (eprof-tests--transform '(focus-function 2))
                 '(((2 1 2) . 1) ((2) . 3) ((2) . 4)))))

(ert-deftest eprof-transform-merge-function ()
  (should (equal (eprof-tests--transform '(merge-function 1))
                 '(((0 2 2) . 1) ((0 2) . 3) ((0 2) . 4) ((0 3) . 2)
                   ((0 4) . 1)))))

(ert-deftest eprof-transform-merge-call-node ()
  "Merging a call node keeps other calls of its function."
  (should (equal (eprof-tests--transform '(merge-call-node [0 1]))
                 '(((0 2 1 2) . 1) ((0 2) . 3) ((0 2) . 4) ((0 3) . 2)
                   ((0 4) . 1)))))

(ert-deftest eprof-transform-drop-function ()
  (should (equal (eprof-tests--transform '(drop-function 1))
                 '(((0 2) . 4) ((0 4) . 1)))))

(ert-deftest eprof-transform-collapse-function-subtree ()
  (should (equal (eprof-tests--transform
                  '(collapse-function-subtree 1))
                 '(((0 1) . 1) ((0 1) . 2) ((0 1) . 3) ((0 2) . 4)
                   ((0 4) . 1)))))

(ert-deftest eprof-transform-collapse-recursion ()
  "Indirect recursion collapses to the outermost call."
  (should (equal (eprof-tests--transform '(collapse-recursion 1))
                 '(((0 1 2) . 1) ((0 1 2) . 3) ((0 1 3) . 2) ((0 2) . 4)
                   ((0 4) . 1)))))

(ert-deftest eprof-transform-collapse-direct-recursion ()
  (let ((profile (eprof-parse-profile
                  '(:functions (("F" nil :lisp) ("G" nil :lisp))
                    :threads ("t")
                    :stacks ((0 nil) (0 0) (0 1) (1 2) (0 3))
                    :samples ((4 0 1))))))
    (should (equal (eprof-tests--stacks
                    (eprof--transform-samples
                     profile :transforms '((collapse-direct-recursion 0))))
                   '(((0 1 0) . 1))))))

(ert-deftest eprof-transform-collapse-group ()
  "Consecutive frames of a package become one pseudo-function."
  (let* ((profile (eprof-tests--profile))
         (id (eprof--group-function profile "FOO")))
    (should (= id 5))
    (should (equal (eprof--function-name profile id) "FOO (package)"))
    (should (equal (eprof-tests--stacks
                    (eprof--transform-samples
                     profile :transforms `((collapse-group "FOO" ,id))))
                   '(((0 4) . 1) ((0 5 3) . 2) ((0 5) . 1) ((0 5) . 3)
                     ((0 5) . 4))))))

(ert-deftest eprof-transform-stack ()
  "Transforms apply in order."
  (should (equal (eprof-tests--transform '(focus-function 1)
                                               '(merge-function 2))
                 '(((1 1) . 1) ((1 3) . 2) ((1) . 3)))))

(ert-deftest eprof-thread-and-filter ()
  (let ((profile (eprof-tests--profile)))
    (should (equal (eprof-tests--stacks
                    (eprof--transform-samples profile :thread 1))
                   '(((0 2) . 4) ((0 4) . 1))))
    (should (equal (eprof-tests--stacks
                    (eprof--transform-samples profile
                                                    :filter "bar::, MALLOC"))
                   '(((0 1 3) . 2) ((0 4) . 1))))))

(ert-deftest eprof-build-tree ()
  (let ((samples (eprof--transform-samples (eprof-tests--profile))))
    (should (equal (eprof-tests--tree (eprof--build-tree samples))
                   '(nil 11 0
                         (0 11 0
                            (1 6 0
                               (2 4 3 (1 1 0 (2 1 1)))
                               (3 2 2))
                            (2 4 4)
                            (4 1 1)))))))

(ert-deftest eprof-build-inverted-tree ()
  "Only the roots of the inverted tree have self samples."
  (let ((samples (eprof--transform-samples (eprof-tests--profile))))
    (should (equal (eprof-tests--tree
                    (eprof--build-tree samples t))
                   '(nil 11 0
                         (2 8 8
                            (0 4 0)
                            (1 4 0 (0 3 0) (2 1 0 (1 1 0 (0 1 0)))))
                         (3 2 2 (1 2 0 (0 2 0)))
                         (4 1 1 (0 1 0)))))))

(ert-deftest eprof-callers-and-callees ()
  "The trees of callers and callees merge every call of a function, counting from its
outermost frame."
  (let ((samples (eprof--transform-samples (eprof-tests--profile))))
    (should (equal (eprof-tests--tree
                    (eprof--callees-tree samples 1))
                   '(nil 6 0 (1 6 0 (2 4 3 (1 1 0 (2 1 1))) (3 2 2)))))
    (should (equal (eprof-tests--tree
                    (eprof--callers-tree samples 2))
                   '(nil 8 0 (2 8 8 (0 4 0) (1 4 0 (0 4 0))))))))

(ert-deftest eprof-function-table ()
  "Total counts a sample once per function, however deep its recursion."
  (let* ((samples (eprof--transform-samples (eprof-tests--profile)))
         (table (eprof--function-table samples 5)))
    (should (equal (car table) [0 0 8 2 1]))
    (should (equal (cdr table) [11 6 8 2 1]))))

(ert-deftest eprof-breadcrumbs ()
  "Breadcrumbs elide the middle steps to fit, and lead back to a step."
  (let ((eprof--state (eprof--make-state
                             (eprof-tests--profile) nil)))
    (setf (eprof-state-transforms eprof--state)
          '((drop-function 3) (merge-function 2) (focus-function 1)))
    (should (equal (substring-no-properties
                    (eprof--breadcrumbs eprof--state))
                   "CPU · all threads › Focus: FOO::A › Merge: FOO::B › Drop: BAR::C"))
    (let ((short (eprof--breadcrumbs eprof--state 50)))
      (should (equal (substring-no-properties short)
                     "CPU · all threads › … 2 more › Drop: BAR::C"))
      (should (eq (get-text-property (string-match "…" short)
                                     'eprof-crumb short)
                  'menu)))
    (eprof--pop-to 1)
    (should (equal (eprof-state-transforms eprof--state)
                   '((focus-function 1))))
    (should (equal (eprof--abbreviate "(LAMBDA (X) :IN FOO::BAR)" 15)
                   "(LAMBDA…O::BAR)"))))

(ert-deftest eprof-export-folded ()
  "Folded stacks have one line per stack shown."
  (let ((eprof--state (eprof--make-state (eprof-tests--profile) nil))
        (folded (make-temp-file "eprof" nil ".folded")))
    (unwind-protect
        (progn
          ;; A collapsed package adds a pseudo-function to the profile.
          (setf (eprof-state-transforms eprof--state)
                (list (list 'collapse-group "FOO"
                            (eprof--group-function
                             (eprof--profile) "FOO"))))
          (eprof-export folded)
          (with-temp-buffer
            (insert-file-contents folded)
            (should (equal (sort (split-string (buffer-string) "\n" t) #'string<)
                           '("MAIN;FOO_(package) 1" "MAIN;FOO_(package) 3"
                             "MAIN;FOO_(package) 4"
                             "MAIN;FOO_(package);BAR::C 2" "MAIN;malloc 1")))))
      (delete-file folded)
      (eprof-tests--kill-buffers))))

(defun eprof-tests--firefox-stacks (profile thread)
  "Return the samples of THREAD of PROFILE, parsed from JSON, as lists of
function names, outermost first."
  (let-alist (aref (alist-get 'threads profile) thread)
    (let ((strings (let-alist profile .shared.stringArray)))
      (mapcar (lambda (stack)
                (let ((names '()))
                  (while stack
                    (push (aref strings
                                (aref .funcTable.name
                                      (aref .frameTable.func
                                            (aref .stackTable.frame stack))))
                          names)
                    (setq stack (aref .stackTable.prefix stack)))
                  names))
              .samples.stack))))

(defun eprof-tests--parse-json (json)
  (let ((json-null nil) (json-false nil) (json-array-type 'vector))
    (json-read-from-string (decode-coding-string json 'utf-8))))

(ert-deftest eprof-firefox-processes-known ()
  "When threads say their processes, the Firefox Profiler is told them.
Then the main thread is the one that says so, whatever its name."
  (skip-unless (featurep 'let-alist))
  (let ((profile (eprof-tests--profile)))
    (setf (eprof-profile-product profile) "SBCL"
          (eprof-profile-thread-info profile)
          [nil (:pid 7 :process "lisp" :tid 70 :main t)])
    (should (equal (mapcar (lambda (thread)
                             (let-alist thread
                               (list .name .processName .pid .tid
                                     .isMainThread)))
                           (alist-get 'threads
                                      (eprof--firefox-profile
                                       (eprof--make-state profile nil))))
                   '(("main thread" "SBCL" "1" 1 :false)
                     ("worker" "lisp" "7" 70 t))))))

(ert-deftest eprof-firefox-profile ()
  "The Firefox Profiler's format has every sample, in order, with its time."
  (skip-unless (featurep 'let-alist))
  (let* ((profile (eprof-tests--profile))
         (state (eprof--make-state profile nil)))
    (setf (eprof-profile-timeline profile)
          (vconcat (cl-sort (append (eprof-profile-timeline profile) nil)
                            #'< :key (lambda (sample) (aref sample 1)))))
    ;; Two samples of the first thread have the same time.
    (setf (eprof-profile-wall-times profile)
          [1000 2000 2000 4000 5000 6000 1500 2500 3500 4500 5500]
          (eprof-profile-cpu-times profile)
          [10 30 60 100 150 210 5 6 7 8 9]
          (eprof-profile-locations profile)
          (vector '(:file "/no/such/é.lisp" :line 3)
                  '(:error "none") '(:error "none") '(:error "none")
                  '(:error "none")))
    ;; What the views show makes no difference.
    (setf (eprof-state-filter state) "malloc")
    (let* ((json (eprof--firefox-json state))
           (parsed (eprof-tests--parse-json json)))
      (should-not (multibyte-string-p json))
      (should (equal (eprof-tests--firefox-stacks parsed 0)
                     '(("MAIN" "FOO::A" "FOO::B") ("MAIN" "FOO::A" "FOO::B")
                       ("MAIN" "FOO::A" "BAR::C") ("MAIN" "FOO::A" "BAR::C")
                       ("MAIN" "FOO::A" "FOO::B")
                       ("MAIN" "FOO::A" "FOO::B" "FOO::A" "FOO::B"))))
      (should (equal (nth 2 (eprof-tests--firefox-stacks parsed 1))
                     '("MAIN" "malloc")))
      (let* ((strings (let-alist parsed .shared.stringArray))
             (string (lambda (i) (and i (aref strings i)))))
        (let-alist (aref (alist-get 'threads parsed) 0)
          (should (equal .name "main thread"))
          (should .isMainThread)
          (should (apply #'< (append .samples.time nil)))
          (should (= (aref .samples.time 5) 6))
          (should (equal .samples.threadCPUDelta [nil 20 30 40 50 60]))
          (should (equal (mapcar string .resourceTable.name)
                         '("CL-USER" "FOO" "BAR")))
          (should (equal .funcTable.resource [0 1 1 2]))
          (should (equal (mapcar string .funcTable.fileName)
                         '("/no/such/é.lisp" nil nil nil))))
        (let-alist (aref (alist-get 'threads parsed) 1)
          ;; Foreign functions have no package.
          (should (equal .funcTable.resource [0 1 -1]))
          (should (equal .frameTable.category [0 0 1])))))))

(ert-deftest eprof-firefox-untimed ()
  "Without sample times, samples are exported at regular intervals."
  (skip-unless (featurep 'let-alist))
  (let* ((profile (eprof-tests--profile))
         (state (eprof--make-state profile nil)))
    (setf (eprof-profile-timeline profile) nil)
    (let ((parsed (eprof-tests--parse-json
                   (eprof--firefox-json state))))
      (let-alist (aref (alist-get 'threads parsed) 0)
        (should (= .samples.length 6))
        (should (= (aref .samples.time 1) 10))
        (should-not .samples.threadCPUDelta)))))

(ert-deftest eprof-firefox-server ()
  "The profile is served only at its own URL, to the profiler's pages."
  (let ((eprof--servers '())
        (viewer "https://example.org/profiler/"))
    (unwind-protect
        (let* ((url (eprof--serve "{\"a\":1}" viewer))
               (path (and (string-match "\\`http://127\\.0\\.0\\.1:[0-9]+\\(/.+\\)" url)
                          (match-string 1 url)))
               (port (process-contact (cdar eprof--servers) :service)))
          (cl-flet ((request (&rest chunks)
                      (let* ((reply "")
                             (client (make-network-process
                                      :name "eprof-test" :coding 'binary
                                      :host "127.0.0.1" :service port
                                      :sentinel #'ignore
                                      :filter (lambda (_ chunk)
                                                (setq reply
                                                      (concat reply chunk))))))
                        (dolist (chunk chunks)
                          (process-send-string client chunk)
                          (accept-process-output nil 0.05))
                        (with-timeout (5)
                          (while (process-live-p client)
                            (accept-process-output nil 0.05)))
                        reply)))
            ;; Requests may come in pieces, and more than once.
            (dotimes (_ 2)
              (let ((reply (request (format "GET %s HT" path)
                                    "TP/1.1\r\nHost: x\r\n\r\n")))
                (should (string-prefix-p "HTTP/1.1 200 " reply))
                (should (string-match-p
                         "^Access-Control-Allow-Origin: https://example.org\r$"
                         reply))
                (should (string-suffix-p "\r\n\r\n{\"a\":1}" reply))))
            (let ((reply (request "GET / HTTP/1.1\r\n\r\n")))
              (should (string-prefix-p "HTTP/1.1 404 " reply))
              (should-not (string-match-p "{" reply)))))
      (mapc (lambda (server) (delete-process (cdr server))) eprof--servers)
      ;; Waiting for the replies makes Emacs 27 shrink it again.
      (eprof-tests--enlarge-frame))))

(defun eprof-tests--speedscope (profile)
  "Return PROFILE in speedscope's format, parsed, after checking it."
  (let* ((eprof-downcase-names nil)
         (state (eprof--make-state profile nil))
         (json (progn (setf (eprof-state-name state) "x y")
                      (eprof--speedscope-json state)))
         (parsed (json-parse-string (decode-coding-string json 'utf-8)
                                    :object-type 'alist)))
    (let-alist parsed
      (cl-loop for thread across .profiles
               do (let-alist thread
                    (should (= (length .samples) (length .weights)))
                    (should (= (- .endValue .startValue)
                               (cl-reduce #'+ .weights)))
                    (cl-loop for stack across .samples
                             do (should (cl-every
                                         (lambda (f)
                                           (< f (length
                                                 (let-alist parsed
                                                   .shared.frames))))
                                         stack))))))
    parsed))

(ert-deftest eprof-speedscope-timed ()
  "speedscope gets each thread's time, with its waits and GC pauses."
  (let ((profile
         (eprof-parse-profile
          '(:mode :cpu :interval 0.01 :threads ("one" "idle" "two")
            :functions (("a" "lib" :lisp) ("é" nil :lisp))
            :locations ((:file "/x/a.lisp" :line 3) nil)
            :stacks ((0 nil) (1 0))
            :samples ((0 0 3) (1 0 2) (0 2 1))
            :timeline ((0 0 2) (1 0 1) (1 0 1) (0 0 1) (0 2 1))
            :wall-times (0 10000 20000 30000 100000 50000)
            :markers ((:gc nil "GC" 22000 25000 nil)
                      (:gc nil "GC" 60000 62000 nil))))))
    (let-alist (eprof-tests--speedscope profile)
      (should (equal .name "x y"))
      (should (= .activeProfileIndex 0))
      (should (equal .shared.frames
                     [((name . "a") (file . "/x/a.lisp") (line . 3))
                      ((name . "é")) ((name . "(garbage collection)"))]))
      (should (equal (mapcar (lambda (thread) (alist-get 'name thread))
                             .profiles)
                     '("one" "two")))
      (let-alist (aref .profiles 0)
        (should (equal .unit "microseconds"))
        (should (equal .samples [[0] [0 1] [2] [0 1] [] [2] [] [0]]))
        (should (equal .weights
                       [10000 12000 3000 5000 30000 2000 28000 10000])))
      (let-alist (aref .profiles 1)
        (should (= .endValue 100000))))))

(ert-deftest eprof-speedscope-untimed ()
  "Without times, speedscope gets counts."
  (let ((profile (eprof-tests--profile)))
    (let-alist (aref (alist-get 'profiles (eprof-tests--speedscope profile)) 0)
      (should (equal .unit "none"))
      (should (equal .endValue 6))
      (should (equal (aref .samples 0) [0 1 2])))
    (setf (eprof-profile-unit profile) 'bytes)
    (let-alist (aref (alist-get 'profiles (eprof-tests--speedscope profile)) 0)
      (should (equal .unit "bytes")))))

(ert-deftest eprof-speedscope-open ()
  "The page gets the profile's URL; files are told apart by their names."
  (let ((eprof--servers '()) (url nil)
        (eprof-speedscope-url "https://example.org/")
        (file (make-temp-file "eprof" nil ".speedscope.json")))
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'browse-url)
                     (lambda (u &rest _) (setq url u))))
            (eprof-show (eprof-tests--profile) :name "a b")
            (eprof-speedscope)
            (should (string-match
                     "\\`https://example.org/#profileURL=\\([^&]+\\)\
&view=left-heavy\\'"
                     url))
            (should (string-match-p
                     "\\`http://127\\.0\\.0\\.1:[0-9]+/[0-9a-f]+\\.json\\'"
                     (url-unhex-string (match-string 1 url))))
            ;; Another viewer has its own.
            (eprof--serve "{}" "https://example.com")
            (should (= (length eprof--servers) 2))
            (should (process-live-p (cdr (assoc eprof-speedscope-url
                                                eprof--servers))))
            (eprof-export file)
            (with-temp-buffer
              (insert-file-contents file)
              (should (search-forward "file-format-schema.json" nil t))
              ;; The link has no title, as it would replace these.
              (goto-char (point-min))
              (let ((json (json-parse-buffer :object-type 'alist)))
                (should (equal (alist-get 'name json) "a b"))
                (should (equal (mapcar (lambda (p) (alist-get 'name p))
                                       (alist-get 'profiles json))
                               (append (eprof-profile-threads
                                        (eprof-tests--profile))
                                       nil))))))
        (delete-file file)
        (mapc (lambda (server) (delete-process (cdr server))) eprof--servers)
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-demo ()
  "The recorded demo has something for every view, and its sources."
  (require 'eprof-demo)
  (let ((eprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (eprof-demo)
            (with-current-buffer "*eprof: demo*"
              (let ((profile (eprof--profile)))
                (should (eprof--times-known-p profile))
                (should (eql (eprof-state-thread eprof--state) 0))
                (should (equal (append (eprof-profile-threads profile) nil)
                               '("main" "server" "consumer")))
                (dolist (kind '(:gc :user :trace))
                  (should (cl-find kind (eprof-profile-markers profile)
                                   :key (lambda (m) (elt m 0)))))
                ;; Each of the program's functions has a source.
                (cl-loop for (name group) across (eprof-profile-functions
                                                  profile)
                         for location across (eprof-profile-locations profile)
                         do (should (eq (equal group "SPROF-DEMO")
                                        (and location t))))
                (eprof-backend-show-source
                 (eprof--backend eprof--state) profile
                 (gethash "SPROF-DEMO::FIB" (eprof-profile-names profile)))
                (should (looking-at-p "(defun fib ")))))
        (when (get-file-buffer "eprof-demo.lisp")
          (kill-buffer (get-file-buffer "eprof-demo.lisp")))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-menus ()
  "The transient menus can be defined."
  (skip-unless (require 'transient nil t))
  (eprof--define-menus)
  (dolist (menu '(eprof--menu eprof--transform-menu eprof--export-menu
                  eprof--display-menu))
    (should (commandp menu))))

(ert-deftest eprof-menu-keys ()
  "The menus' keys do the same without transient, and in the views."
  (should (eq (lookup-key eprof-view-common-map "E") 'eprof-export-menu))
  (should (eq (lookup-key eprof-view-common-map ",") 'eprof-display-menu))
  (should (eq (lookup-key eprof-view-common-map "L") 'eprof-find-file))
  (dolist (map (list eprof-export-map eprof-display-map eprof-transform-map
                     eprof-marker-transform-map))
    (map-keymap (lambda (_key command) (should (commandp command))) map))
  (dolist (key '("z" "|" "e"))
    (should (eq (lookup-key eprof-display-map key)
                (lookup-key eprof-view-common-map key))))
  (when (require 'transient nil t)
    (eprof--define-menus)
    (let ((eprof--state (eprof--make-state (eprof-tests--profile) nil)))
      (should (equal (eprof--menu-hide-text) "hide Swank frames"))
      (setf (eprof-state-hide eprof--state) t)
      (should (equal (eprof--menu-hide-text) "show Swank frames"))
      (let ((eprof-stripes t)
            (text (plist-get
                   (cddr (eprof--menu-option
                          (assoc "s" eprof--display-options)))
                   :description)))
        (should (string-match-p "stripes +\\[on\\]" (funcall text)))
        (setq eprof-stripes nil)
        (should (string-match-p "stripes +\\[off\\]" (funcall text)))))))

(ert-deftest eprof-tree-shift ()
  "A shifted tree drops the indentation of the levels shifted, and marks
the lines of shallower nodes."
  (let ((eprof--state (eprof--make-state
                             (eprof-tests--profile) nil))
        (buffer (get-buffer-create " *eprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (eprof-tree-mode)
          (setq eprof--view 'tree)
          (eprof--tree-refresh)
          (should (string-match-p "  ▾ MAIN\n +[0-9].*    ▾ FOO::A\n"
                                  (buffer-string)))
          (setq eprof--tree-shift 1)
          (eprof--tree-render)
          (should (string-match-p "shifted 1 levels" (eprof--header-line)))
          (should (string-match-p "  ‹▾ MAIN\n +[0-9].*  ▾ FOO::A\n"
                                  (buffer-string))))
      (kill-buffer buffer))))

(ert-deftest eprof-flame-graph ()
  "The flame graph and stack chart are drawn with lib/eprof-flamegraph.el,
and map their frames back to the profile's functions."
  (progn
    (let ((eprof--state (eprof-tests--timed-state)))
      (dolist (view '(flamegraph stack-chart))
        (let ((buffer (eprof-tests--graph-buffer view)))
          (unwind-protect
              (with-current-buffer buffer
                (eprof--flamegraph-refresh)
                (should (derived-mode-p 'eprof-flamegraph-mode))
                (should eprof-graph-mode)
                (should (eq eprof--view view))
                (should (equal (plist-get (eprof--context) :function)
                               0))
                (should (string-match-p "FOO::A" (buffer-string)))
                ;; The keys of the other views win over the flame graph's.
                (should (eq (key-binding "f") 'eprof-focus-function))
                (should (eq (key-binding "d") 'eprof-drop-function))
                (should (eq (key-binding "r") 'eprof-collapse-recursion))
                (should (eq (key-binding "v") 'eprof-view-source))
                (should (eq (key-binding "=") 'eprof-describe-function))
                (should (eq (key-binding "]") 'undefined)))
            (kill-buffer buffer)))))))

(ert-deftest eprof-tree-view ()
  "The call tree view expands the heaviest path and follows transforms."
  (let ((eprof--state (eprof--make-state
                             (eprof-tests--profile) nil))
        (buffer (get-buffer-create " *eprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (eprof-tree-mode)
          (setq eprof--view 'tree)
          (eprof--tree-refresh)
          (should (equal (eprof-node-func
                          (get-text-property (point) 'eprof-node))
                         2))
          (should (string-match-p "^ +1   9\\.1% +1 +FOO::B$"
                                  (buffer-string)))
          (eprof-merge-function)
          (should (equal (eprof-state-transforms eprof--state)
                         '((merge-function 2))))
          (should-not (string-match-p "FOO::B" (buffer-string)))
          (eprof-pop-transform)
          (should (string-match-p "FOO::B" (buffer-string)))
          (eprof-tree-toggle-inverted)
          (should (string-match-p "^ +8 +72\\.7% +8  ▾ FOO::B$"
                                  (buffer-string))))
      (kill-buffer buffer))))

(ert-deftest eprof-tree-cycle-global ()
  "S-TAB cycles the tree: collapsed, hot paths, all, and back."
  (let ((eprof--state (eprof--make-state
                             (eprof-tests--profile) nil))
        (buffer (get-buffer-create " *eprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (eprof-tree-mode)
          (setq eprof--view 'tree)
          (eprof--tree-refresh)
          (cl-flet ((cycle ()
                      (let ((this-command 'eprof-tree-cycle-global))
                        (eprof-tree-cycle-global)
                        (setq last-command this-command)))
                    (lines () (count-lines (point-min) (point-max))))
            ;; Point is at the end of the heaviest path, MAIN A B A B.
            (should (equal (eprof--tree-key-at-point) '(2 1 2 1 0)))
            (setq last-command nil)
            (cycle)
            (should (equal eprof--tree-cycle 'collapsed))
            (should (= (lines) 1))
            (should (equal (eprof--tree-key-at-point) '(0)))
            (cycle)
            (should (equal eprof--tree-cycle 'hot))
            (cycle)
            (should (equal eprof--tree-cycle 'all))
            ;; MAIN A B A B is the deepest node.
            (should (gethash '(1 2 1 0) eprof--expanded))
            (should (= (lines) 8))
            (cycle)
            (should (equal eprof--tree-cycle 'collapsed))
            ;; Another command in between starts over.
            (cycle)
            (setq last-command 'next-line)
            (cycle)
            (should (equal eprof--tree-cycle 'collapsed))))
      (kill-buffer buffer))))

(ert-deftest eprof-tree-point-after-transform ()
  "Point and the expanded nodes follow transforms, and undoing them."
  (let ((eprof--state (eprof--make-state
                             (eprof-tests--profile) nil))
        (buffer (get-buffer-create " *eprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (eprof-tree-mode)
          (setq eprof--view 'tree)
          (eprof--tree-refresh)
          ;; MAIN A B A B, the end of the heaviest path.
          (should (equal (eprof--tree-key-at-point) '(2 1 2 1 0)))
          ;; Focusing on B goes to the same B, under the new root B.
          (eprof-focus-function)
          (should (equal (eprof--tree-key-at-point) '(2 1 2)))
          ;; Merging B goes to what B became: B A B -> A.
          (eprof-merge-function)
          (should (equal (eprof--tree-key-at-point) '(1)))
          ;; Undoing goes back to where point was before each step.
          (eprof-pop-transform)
          (should (equal (eprof--tree-key-at-point) '(2 1 2)))
          (eprof-pop-transform)
          (should (equal (eprof--tree-key-at-point) '(2 1 2 1 0)))
          ;; Dropping A goes to its nearest caller left, MAIN.
          (eprof--tree-goto-key '(1 2 1 0))
          (eprof-drop-function)
          (should (equal (eprof--tree-key-at-point) '(0)))
          (eprof-pop-transform)
          (should (equal (eprof--tree-key-at-point) '(1 2 1 0)))
          ;; Merging the call node MAIN A keeps the expanded MAIN A C
          ;; as MAIN C, and point on MAIN A B as MAIN B.
          (eprof--tree-goto-key '(1 0))
          (eprof-tree-expand-all)
          (eprof--tree-goto-key '(2 1 0))
          (eprof--tree-goto-key '(1 0))
          (eprof-merge-call-node)
          (should (equal (eprof--tree-key-at-point) '(0)))
          (should (gethash '(2 0) eprof--expanded))
          (should (gethash '(1 2 0) eprof--expanded)))
      (kill-buffer buffer))))

(ert-deftest eprof-describe-callers-callees ()
  "The description's \"Callers and callees\" quits it and shows them,
from the profile view the description came from."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let* ((main (eprof--show 'tree state))
                   (origin (get-buffer-window main)))
              (select-window origin)
              (delete-other-windows)
              (with-current-buffer main
                (eprof-describe-function 1))
              (let ((help (get-buffer-window (help-buffer))))
                (should help)
                (select-window help)
                (with-current-buffer (help-buffer)
                  (goto-char (point-min))
                  (search-forward "Callers and callees")
                  (push-button (1- (point))))
                (should-not (get-buffer-window (help-buffer)))
                (should (eq (selected-window) origin))
                (should (eq (window-buffer origin) main))
                (should (eq (buffer-local-value 'eprof--view main)
                            'table))
                (should (get-buffer-window
                         (eprof--buffer-name state 'callers)))
                (should (eql (eprof-state-selected state) 1)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-column-titles ()
  "The column titles are in the header line, as wide as the profile needs."
  (let ((state (eprof--make-state (eprof-tests--profile) nil)))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (eprof--show 'tree state)
            ;; 11 samples: the columns fit "Total".
            (should (= (eprof--count-width) 5))
            (let ((header (substring-no-properties (eprof--header-line))))
              (should (string-match-p
                       "\\` Total      %%  Self  Call tree · CPU · all threads"
                       header)))
            ;; Each line starts with its node, under the titles.
            (goto-char (point-min))
            (should (looking-at "   11 100\\.0%     0  ▾ MAIN$"))
            (eprof--show 'table state)
            (let ((header (eprof--header-line)))
              (should (string-match-p "\\`  Self      %% Total      %%  Function list"
                                      (substring-no-properties header)))
              (should (eq (get-text-property (string-match "Total" header)
                                             'eprof-sort header)
                          'total))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-downcase-names ()
  "Names are downcased on request, but not |symbols|, C names or strings,
unless these are all in upper case."
  (should (equal (eprof--downcase-name
                  "(LAMBDA (X) :IN \"/Tmp/Foo.LISP\")")
                 "(lambda (x) :in \"/Tmp/Foo.LISP\")"))
  (should (equal (eprof--downcase-name "(FLET |Body| :IN FOO::BAR)")
                 "(flet |Body| :in foo::bar)"))
  (should (equal (eprof--downcase-name "(FLET |BODY| :IN FOO::BAR)")
                 "(flet |BODY| :in foo::bar)"))
  (should (equal (eprof--downcase-name
                  "(FLET \"WITHOUT-INTERRUPTS-BODY-\" :IN SB-THREAD::RUN)")
                 "(flet \"without-interrupts-body-\" :in sb-thread::run)"))
  (let ((profile (eprof-tests--profile)))
    (let ((eprof-downcase-names nil))
      (should (equal (eprof--display-name profile 1) "FOO::A")))
    (let ((eprof-downcase-names t))
      (should (equal (eprof--display-name profile 1) "foo::a"))
      (should (equal (eprof--display-name profile 4) "malloc"))
      (should (equal (eprof--function-name profile 1) "FOO::A")))))

(ert-deftest eprof-display-options ()
  "Downcased names, stripes and line highlighting in the call tree."
  (let ((eprof--state (eprof--make-state
                             (eprof-tests--profile) nil))
        (eprof-downcase-names t)
        (eprof-stripes t)
        (eprof-highlight-line t)
        ;; Batch mode does not know the colors.
        (frame-background-mode 'light)
        (buffer (get-buffer-create " *eprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (eprof-tree-mode)
          (setq eprof--view 'tree)
          (eprof--tree-refresh)
          (should hl-line-mode)
          (let ((case-fold-search nil))
            (should (string-match-p "foo::b" (buffer-string)))
            (should-not (string-match-p "FOO::B" (buffer-string))))
          ;; Point is still on function 2, whatever its displayed name.
          (should (equal (eprof-node-func
                          (get-text-property (point) 'eprof-node))
                         2))
          ;; Every other line has a background.
          (let ((backgrounds
                 (cl-loop for line from 1 to 4
                          collect (save-excursion
                                    (goto-char (point-min))
                                    (forward-line (1- line))
                                    (let ((face (get-text-property
                                                 (point) 'face)))
                                      (and (consp face)
                                           (cl-some (lambda (f)
                                                      (and (consp f)
                                                           (plist-get
                                                            f :background)))
                                                    (if (keywordp (car face))
                                                        (list face)
                                                      face))))))))
            (should-not (nth 0 backgrounds))
            (should (nth 1 backgrounds))
            (should-not (nth 2 backgrounds))
            (should (nth 3 backgrounds)))
          ;; Without knowing whether the background is dark, no stripes.
          (should (eprof--stripe-face))
          (let ((frame-background-mode nil))
            (should-not (eprof--stripe-face)))
          (let ((eprof-highlight-line nil)
                (eprof-stripes nil))
            (eprof--tree-refresh)
            (should-not hl-line-mode)))
      (kill-buffer buffer))))

(ert-deftest eprof-tree-keeps-scroll ()
  "Redrawing the call tree, as when it shifts or a node expands, keeps
its windows scrolled where they were."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (eprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (eprof--show 'tree state)
              (eprof-tree-expand-all)
              (goto-char (point-max))
              (forward-line -1)
              (set-window-start nil (line-beginning-position 0))
              (let ((start (line-number-at-pos (window-start))))
                (should (> start 1))
                (eprof--tree-render)
                (should (= (line-number-at-pos (window-start)) start)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-selection ()
  "The call tree and flame graph share the selected call node, which
follows transforms."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (eprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            ;; main → a → b, selected elsewhere, shown in the graph.
            (eprof--select state '(2 1 0))
            (with-current-buffer (eprof--show 'flamegraph state)
              (should (equal (eprof--calltree-key
                              (eprof-flamegraph-node-at-point))
                             '(2 1 0)))
              (should (= (length eprof--selection-overlays) 1))
              (should (eq (key-binding (kbd "RET")) 'eprof-graph-return))
              ;; Moving to main → a → c selects it.
              (goto-char (car (eprof--graph-selected-positions '(3 1 0))))
              (eprof--graph-select-at-point)
              (should (equal (eprof-state-selection state) '(3 1 0))))
            ;; The tree goes there, and moving in it selects too.
            (with-current-buffer (eprof--show 'tree state)
              (should (equal (eprof--tree-key-at-point) '(3 1 0)))
              (eprof--tree-goto-key '(1 0))
              (eprof--tree-select-at-point)
              (should (equal (eprof-state-selection state) '(1 0)))
              ;; Focusing on main → a, a is at the root, still selected.
              (eprof-focus-subtree)
              (should (equal (eprof-state-selection state) '(1)))
              (should (equal (eprof--tree-key-at-point) '(1)))
              (eprof-pop-transform)
              (should (equal (eprof-state-selection state) '(1 0)))
              (should (equal (eprof--tree-key-at-point) '(1 0)))
              (eprof-pop-transform)
              (should (equal (eprof-state-selection state) '(1 0)))
              (should (equal (eprof--tree-key-at-point) '(1 0)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-chart-selection ()
  "The stack chart marks every call of the selected call node."
  (let ((state (eprof-tests--chart-state
                :cpu '(10000 20000 30000 120000 130000 140000 150000)
                '(10000 20000 30000 40000 50000 60000 70000)))
        (eprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            ;; m → a ran three times.
            (eprof--select state '(1 0))
            (with-current-buffer (eprof--show 'stack-chart state)
              (should (= (length eprof--selection-overlays) 3))
              (should (equal (eprof--calltree-key
                              (eprof-flamegraph-node-at-point))
                             '(1 0)))
              (should (eq (key-binding (kbd "RET")) 'eprof-graph-return))
              (should (eq (key-binding "u") 'undefined))
              ;; Moving to m → a → b selects it.
              (goto-char (car (eprof--graph-selected-positions '(2 1 0))))
              (eprof--graph-select-at-point)
              (should (equal (eprof-state-selection state) '(2 1 0)))
              (should (= (length eprof--selection-overlays) 1))
              ;; RET focuses on it, and DEL undoes that.
              (eprof-graph-return)
              (should (equal (eprof-state-selection state) '(2)))
              (should (equal (eprof--calltree-key
                              (eprof-flamegraph-node-at-point))
                             '(2)))
              (eprof-pop-transform)
              (should (equal (eprof-state-selection state) '(2 1 0)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-flame-graph-orientation ()
  "The flame graph can be drawn bottom-up, with downcased names."
  (progn
    (let ((eprof--state (eprof--make-state
                               (eprof-tests--profile) nil))
          (eprof-downcase-names t)
          (buffer (eprof-tests--graph-buffer 'flamegraph)))
      (unwind-protect
          (with-current-buffer buffer
            (let ((eprof-flame-graph-orientation 'top-down))
              (eprof--flamegraph-refresh)
              (should (eq eprof-flamegraph-orientation 'top-down)))
            (let ((eprof-flame-graph-orientation 'bottom-up))
              (eprof--flamegraph-refresh)
              (should (eq eprof-flamegraph-orientation 'bottom-up)))
            (should (string-match-p "foo::a" (buffer-string)))
            ;; Frames still map back to functions.
            (goto-char (point-min))
            (should (search-forward "foo::a" nil t))
            (backward-char)
            (should (equal (plist-get (eprof--context) :function) 1)))
        (kill-buffer buffer)))))

(ert-deftest eprof-flame-graph-last-row ()
  "Moving down stops at the last row, which bottom-up is the root's."
  (let ((eprof--state (eprof--make-state (eprof-tests--profile) nil))
        (buffer (eprof-tests--graph-buffer 'flamegraph)))
    (save-window-excursion
      (unwind-protect
          (dolist (orientation '(bottom-up top-down))
            (let ((eprof-flame-graph-orientation orientation))
              (switch-to-buffer buffer)
              (eprof--flamegraph-refresh)
              (should (eq (eq (char-before (point-max)) ?\n)
                          (eq orientation 'top-down)))
              (goto-char (point-min))
              (eprof-flamegraph-next-line 100)
              (let ((last (line-number-at-pos)))
                (should (eprof-flamegraph-node-at-point))
                (should (= last (line-number-at-pos
                                 (aref eprof-flamegraph--frame-positions
                                       (1- (length
                                            eprof-flamegraph--frame-positions))))))
                (let ((point (point)))
                  (eprof-flamegraph-next-line)
                  (should (= (point) point))))))
        (kill-buffer buffer)))))

(ert-deftest eprof-view-from-callers ()
  "Switching views from the callers' window uses the profile's window,
and kills the buffers of callers and callees."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let ((main (eprof--show 'tree state)))
              (select-window (get-buffer-window main))
              (delete-other-windows)
              (with-current-buffer main
                (eprof-callers-and-callees))
              (let ((window (get-buffer-window main))
                    (callers (get-buffer (eprof--buffer-name
                                          state 'callers))))
                (should callers)
                (select-window (get-buffer-window callers))
                (with-current-buffer callers
                  (eprof-call-tree))
                (should (eq (selected-window) window))
                (should (eq (window-buffer) main))
                (should (eq (buffer-local-value 'eprof--view main)
                            'tree))
                (should-not (buffer-live-p callers))
                (should-not (get-buffer (eprof--buffer-name
                                         state 'callees)))
                (should (one-window-p)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-header-clear ()
  "The header line has buttons to clear the filter and the search."
  (let ((state (eprof--make-state (eprof-tests--profile) nil)))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (eprof--show 'tree state)
            (cl-flet ((click (text)
                        (let* ((header (eprof--header-line))
                               (pos (string-match (regexp-quote text) header)))
                          (should pos)
                          (should (lookup-key
                                   (get-text-property pos 'local-map header)
                                   [header-line mouse-1]))
                          (eprof-breadcrumb-click
                           (list 'mouse-1
                                 (list (selected-window) 'header-line
                                       '(0 . 0) 0 (cons header pos)))))))
              (should-not (string-match-p "clear" (eprof--header-line)))
              (eprof-filter "B")
              (eprof-search "A")
              (eprof-toggle-hidden-frames)
              ;; The filter comes first.
              (click "[clear]")
              (should-not (eprof-state-filter state))
              (should (eprof-state-search state))
              (click "[clear]")
              (should-not (eprof-state-search state))
              (click "[show]")
              (should-not (eprof-state-hide state))
              ;; Clicking the text asks for another.
              (eprof-filter "B")
              (cl-letf (((symbol-function 'read-string)
                         (lambda (_ initial &rest _) (concat initial "2"))))
                (click "filter:"))
              (should (equal (eprof-state-filter state) "B2"))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-hide-callers ()
  "The key that shows a function's callers and callees hides them too."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (eprof-show-timeline nil)
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (let ((main (progn (delete-other-windows)
                             (eprof--show 'table state))))
            (cl-flet ((press ()
                        (set-buffer (window-buffer))
                        (call-interactively (key-binding "S"))
                        (set-buffer (window-buffer)))
                      (shown ()
                        (and (get-buffer (eprof--buffer-name
                                          state 'callers))
                             (eprof-state-selected state))))
              (select-window (get-buffer-window main))
              (delete-other-windows)
              (let ((first (eprof--function-at-point)))
                (press)
                (should (eql (shown) first))
                ;; Another function's replace them.
                (forward-line 1)
                (let ((second (eprof--function-at-point)))
                  (should-not (eql first second))
                  (press)
                  (should (eql (shown) second))
                  (press)
                  (should-not (shown))
                  (should (one-window-p))
                  (should (eql (eprof--function-at-point) second))
                  ;; From the callers too.
                  (press)
                  (select-window (get-buffer-window
                                  (eprof--buffer-name state 'callers)))
                  (press)
                  (should-not (shown))
                  (should (eq (window-buffer) main))
                  (should (one-window-p))))))
        (eprof-tests--kill-buffers)))))

;; FOO::A calls FOO::B on 4 of its 9 samples, the last line of its callees.
(ert-deftest eprof-side-trees-start-at-top ()
  "The callers and callees of another function start at their first line."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (let* ((main (progn (delete-other-windows)
                              (eprof--show 'table state)))
                 (names (eprof-profile-names (eprof-state-profile state)))
                 (a (gethash "FOO::A" names))
                 (b (gethash "FOO::B" names)))
            (select-window (get-buffer-window main))
            (delete-other-windows)
            (with-current-buffer main
              (eprof--show-callers-callees a))
            (let ((callees (get-buffer (eprof--buffer-name state 'callees))))
              (with-current-buffer callees
                (should (= (line-number-at-pos) 1))
                (goto-char (point-max))
                (forward-line -1)
                (set-window-point (get-buffer-window callees) (point)))
              ;; Refreshing the same function keeps the line...
              (with-current-buffer main
                (eprof--show-callers-callees a))
              (with-current-buffer callees
                (should (> (line-number-at-pos) 1)))
              ;; ...and another function's tree starts at its root.
              (with-current-buffer main
                (eprof--show-callers-callees b))
              (dolist (part '(callers callees))
                (with-current-buffer (eprof--buffer-name state part)
                  (should (= (line-number-at-pos) 1))
                  (should (= eprof--tree-shift 0))
                  (should (= (window-start (get-buffer-window)) (point-min)))
                  (should (looking-at-p "FOO::B$"))))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-profile-buffers ()
  "Each profile has one buffer, whose name it keeps across views, and
loaded profiles get buffers of their own."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (file (make-temp-file "eprof" nil ".eprof"))
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (setf (eprof-state-name state) "test")
            (let ((main (eprof--show 'tree state)))
              (should (equal (buffer-name main) "*eprof: test*"))
              (with-current-buffer main
                (eprof-export file)
                (eprof-callers-and-callees))
              (should (= (length (eprof--buffers state)) 3))
              (with-current-buffer main
                (eprof--show 'tree state))
              (should (equal (eprof--buffers state) (list main)))
              ;; The tree's point survives other views.
              (with-current-buffer main
                (let ((key (eprof--tree-key-at-point)))
                  (should key)
                  (eprof--show 'table state)
                  (should (eq eprof--view 'table))
                  (eprof--show 'tree state)
                  (should (equal (eprof--tree-key-at-point) key))))
              ;; Loading the file twice makes two more profiles.
              (eprof-find-file file)
              (eprof-find-file file)
              (let* ((name (file-name-nondirectory file))
                     (one (get-buffer (format "*eprof: %s*" name)))
                     (two (get-buffer (format "*eprof: %s<2>*" name))))
                (should one)
                (should two)
                (should (= (length (eprof--buffers)) 3))
                ;; Transforms in one profile leave the others alone.
                (with-current-buffer one
                  (eprof-drop-function))
                (should (eprof-state-transforms
                         (buffer-local-value 'eprof--state one)))
                (should-not (eprof-state-transforms
                             (buffer-local-value 'eprof--state two)))
                (should-not (eprof-state-transforms state)))))
        (delete-file file)
        (eprof-tests--kill-buffers)))))

(defun eprof-tests--view-menu ()
  "Return the menu of views as Emacs shows it: (LABEL ENABLED MARKED)."
  (let ((items '()))
    (map-keymap
     (lambda (_key item)
       (when (eq (car-safe item) 'menu-item)
         (let* ((props (nthcdr 3 item))
                (enable (plist-member props :enable)))
           (when (nth 2 item)
             (push (list (nth 1 item)
                         (and (or (null enable)
                                  (eval (cadr enable) t))
                              t)
                         (and (eval (cdr (plist-get props :button)) t) t))
                   items)))))
     (easy-menu-create-menu "Views" (cdr (eprof--view-menu))))
    (nreverse items)))

(ert-deftest eprof-header-menus ()
  "The view and thread in the header line open menus when clicked."
  (let ((state (eprof--make-state (eprof-tests--profile) nil)))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (eprof--show 'tree state)
            (let ((header (eprof--header-line)))
              (should (eq (get-text-property (string-match "Call tree" header)
                                             'eprof-crumb header)
                          'view))
              (should (eq (get-text-property (string-match "all threads"
                                                           header)
                                             'eprof-crumb header)
                          'thread)))
            (should (equal (mapcar #'car (eprof-tests--view-menu))
                           '("Call tree" "Inverted call tree" "Flame graph"
                             "Function list" "Stack chart" "Marker chart"
                             "Marker table" "Timeline" "Full frame")))
            (pcase-dolist (`(,label ,enabled ,marked)
                           (eprof-tests--view-menu))
              (should (eq marked (equal label "Call tree")))
              ;; This profile has no sample times.
              (should (eq enabled
                          (pcase label
                            ((or "Stack chart" "Timeline") nil)
                            (_ t)))))
            ;; The call tree's entries show the keys that do the same.
            (cl-flet ((keys ()
                        (cl-loop for item in (cdr (eprof--view-menu))
                                 repeat 2
                                 collect (plist-get (cddr (append item nil))
                                                    :keys))))
              (should (equal (keys) '("1" "i")))
              (setf (eprof-state-inverted state) t)
              (should (equal (keys) '("i" "1")))
              (let ((eprof--view 'table))
                (should (equal (keys) '(nil "1"))))
              (setf (eprof-state-inverted state) nil))
            (should (equal (mapcar (lambda (item) (aref item 0))
                                   (cdr (eprof--thread-menu)))
                           '("All threads" "0: main thread (6 samples)"
                             "1: worker (5 samples)")))
            (eprof--set-thread 1)
            (should (eql (eprof-state-thread state) 1))
            (eprof--show-tree t)
            (should (eprof-state-inverted state))
            (should (string-match-p "Inverted call tree"
                                    (eprof--header-line))))
        (eprof-tests--kill-buffers)))))

;;; A profile with the time of each sample, in microseconds:
;;;
;;;   busy   main a b at 10, 20, 30 ms, main a c at 40, 50 ms, all CPU
;;;   idle   main b at 10, 50 ms, with 4 ms of CPU time in between

(defun eprof-tests--timed-state ()
  (let ((state (eprof--make-state
                (eprof-parse-profile
                 '(:mode :cpu
                   :interval 0.01
                   :threads ("idle" "busy")
                   :functions (("MAIN" "CL-USER" :lisp)
                               ("FOO::A" "FOO" :lisp)
                               ("FOO::B" "FOO" :lisp)
                               ("BAR::C" "BAR" :lisp))
                   :stacks ((0 nil) (1 0) (2 1) (3 1) (2 0))
                   :samples ((4 0 2) (2 1 3) (3 1 2))
                   :timeline ((4 0 2) (2 1 3) (3 1 2))
                   :wall-times (10000 50000 10000 20000 30000 40000 50000)
                   :cpu-times (70000 74000 10000 20000 30000 40000 50000)))
                nil)))
    (setf (eprof-state-name state) "timed")
    state))

(ert-deftest eprof-time-range ()
  "The views show only the samples taken in the time range selected."
  (let* ((state (eprof-tests--timed-state))
         (profile (eprof-state-profile state))
         (eprof--state state))
    (cl-flet ((stacks ()
                (eprof-tests--stacks (eprof--samples state)))
              (forget ()
                (setf (eprof-state-samples state) :none
                      (eprof-state-chart state) :none)))
      (should (equal (eprof--full-range profile) '(10000 . 50001)))
      (should (equal (stacks) '(((0 1 2) . 3) ((0 1 3) . 2) ((0 2) . 2))))
      ;; A sample stands for the time that led to it.
      (eprof--set-ranges '((20000 . 50000)))
      (should (equal (stacks) '(((0 1 2) . 1) ((0 1 3) . 2) ((0 2) . 1))))
      (should (equal (eprof--chart-samples state)
                     '(([0 1 2] 20000 30000 30000)
                       ([0 1 3] 30000 40000 40000)
                       ([0 1 3] 40000 50000 50000))))
      ;; The selection takes over from the zoomed range...
      (setf (eprof-state-preview state) '(40000 . 45000))
      (forget)
      (should (equal (stacks) '(((0 1 3) . 1) ((0 2) . 1))))
      ;; Between two samples there is still one, and only the thread that
      ;; was running has it.
      (setf (eprof-state-preview state) '(22000 . 23000))
      (forget)
      (should (equal (stacks) '(((0 1 2) . 1))))
      ;; ...and is undone first.
      (should (eprof--pop-range))
      (should (equal (eprof-state-ranges state) '((20000 . 50000))))
      (should (equal (stacks) '(((0 1 2) . 1) ((0 1 3) . 2) ((0 2) . 1))))
      (should (eprof--pop-range))
      (should-not (eprof--pop-range))
      (should (equal (stacks) '(((0 1 2) . 3) ((0 1 3) . 2) ((0 2) . 2))))
      (should (equal (eprof--range-label profile '(20000 . 50000))
                     "10–40 ms"))
      (should (equal (eprof--format-time 1250000 50000) "1.25 s")))))

(ert-deftest eprof-cpu-usage ()
  "CPU time is spread over the time between a thread's samples."
  (let ((usage (eprof--cpu-usage
                (eprof-state-profile (eprof-tests--timed-state))
                '(10000 . 50000) 4)))
    (cl-flet ((percent (thread)
                (mapcar (lambda (share) (round (* 100 share)))
                        (aref usage thread))))
      ;; The idle thread waited, and then used its 4 ms.
      (should (equal (percent 0) '(0 0 0 40)))
      (should (equal (percent 1) '(100 100 100 100))))))

(ert-deftest eprof-timeline-strip ()
  "The strip selects threads and time ranges for the view under it."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline t)
        (eprof--side-trees t)
        (file (make-temp-file "eprof" nil ".eprof")))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let* ((main (eprof--show 'tree state))
                   (strip (get-buffer (eprof--buffer-name state
                                                                'timeline))))
              (should strip)
              (should (get-buffer-window strip))
              (should (eq (current-buffer) main))
              ;; It toggles.
              (let ((height (window-total-height)))
                (eprof-timeline)
                (should-not (buffer-live-p strip))
                ;; The view gets the space back.
                (should (> (window-total-height) height)))
              (eprof-timeline)
              (setq strip (window-buffer))
              (set-buffer strip)
              (should (eq eprof--view 'timeline))
              ;; The thread with the most samples comes first.
              (goto-char (point-min))
              (forward-line 1)
              (should (looking-at-p "busy +▇+$"))
              (forward-line 1)
              (should (looking-at-p "idle +[▁-▇]+$"))
              (goto-char (point-min))
              (eprof--strip-post-command)
              (should (equal (line-number-at-pos) 2))
              (should (equal (eprof--strip-slice-at-point) 0))
              ;; Select a thread, and then all of them again.
              (eprof-timeline-select-thread)
              (should (eql (eprof-state-thread state) 1))
              (eprof-timeline-select-thread)
              (should-not (eprof-state-thread state))
              ;; Select the first half with the keyboard.
              (eprof-timeline-mark)
              (forward-char (1- (/ eprof--strip-columns 2)))
              (eprof--strip-post-command)
              (should (eprof-state-preview state))
              (should (= (length eprof--strip-overlays) 2))
              (eprof--strip-update-views strip)
              (should (= (eprof--samples-total
                          (eprof--samples state))
                         2))
              (eprof-timeline-zoom)
              (should-not (eprof-state-preview state))
              (should (= (length (eprof-state-ranges state)) 1))
              (with-current-buffer main
                (should (= (eprof-node-total eprof--root) 2))
                (should (string-match-p "all threads · only 0[.0]*–[0-9.]+ ms"
                                        (eprof--header-line))))
              ;; Everywhere, Backspace undoes only transforms, and `l'
              ;; only time ranges.
              (dolist (buffer (list main strip))
                (with-current-buffer buffer
                  (eprof--push-transform '(focus-function 1))
                  (eprof--set-ranges '((20000 . 30000) (20000 . 40000)))
                  (call-interactively (key-binding (kbd "DEL")))
                  (should-not (eprof-state-transforms state))
                  (call-interactively (key-binding (kbd "DEL")))
                  (should (= (length (eprof-state-ranges state)) 2))
                  (eprof--push-transform '(focus-function 1))
                  (call-interactively (key-binding "l"))
                  (should (equal (eprof-state-ranges state)
                                 '((20000 . 40000))))
                  (call-interactively (key-binding "l"))
                  (call-interactively (key-binding "l"))
                  (should-not (eprof-state-ranges state))
                  (should (= (length (eprof-state-transforms state)) 1))
                  ;; With a prefix argument, all of them.
                  (eprof--push-transform '(collapse-recursion 1))
                  (eprof--set-ranges '((20000 . 30000) (20000 . 40000)))
                  (eprof-timeline-zoom-out t)
                  (should-not (eprof-state-ranges state))
                  (should (= (length (eprof-state-transforms state)) 2))
                  (eprof-pop-transform t)
                  (should-not (eprof-state-transforms state))))
              ;; The strip spans the windows of callers and callees too.
              (eprof--strip-select-view)
              (eprof--show-callers-callees 1)
              (let ((edges (window-edges (get-buffer-window strip))))
                (should (= (nth 0 edges) 0))
                (should (= (nth 2 edges) (frame-width))))
              ;; It goes away with the views.
              (eprof--show 'tree state)
              (switch-to-buffer "*scratch*")
              (eprof--strip-check strip)
              (should-not (buffer-live-p strip))))
        (delete-file file)
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-counter-values ()
  "Counters' levels and rates, by slices of time and at moments."
  (let ((memory (eprof--make-counter :kind :accumulated :unit :bytes
                                     :times [10000 20000 30000]
                                     :counts [1000 500 -1200]))
        (rate (eprof--make-counter :kind :rate :unit :number
                                   :times [20000 30000] :counts [5 10])))
    ;; The most in each, and none before the first sample or long after
    ;; the last.
    (should (equal (eprof--counter-slices memory '(0 . 40000) 4 10000)
                   [nil 1000 1500 300]))
    (should (equal (eprof--counter-slices memory '(0 . 40000) 3 10000)
                   [1000 1500 1500]))
    (should (equal (eprof--counter-slices memory '(0 . 60000) 6 10000)
                   [nil 1000 1500 300 300 nil]))
    ;; The first sample is of an interval.
    (should (equal (eprof--counter-slices rate '(0 . 40000) 4 10000)
                   [nil 500.0 1000.0 nil]))
    (should (equal (eprof--counter-slices rate '(15000 . 25000) 1 10000)
                   [750.0]))
    (should (equal (eprof--counter-scale memory [nil 1000 1500 300])
                   '(300 . 1500)))
    (should (equal (eprof--counter-scale rate [nil 500.0 1000.0 nil])
                   '(0 . 1000.0)))
    (should (= (eprof--counter-value memory 25000 10000) 1500))
    (should-not (eprof--counter-value memory 5000 10000))
    (should (= (eprof--counter-value rate 25000 10000) 1000))
    (should (= (eprof--counter-change memory '(15000 . 30000)) -700))
    (should (equal (eprof--counter-text memory -700 t) "-700 B"))
    (should (equal (eprof--counter-text memory 2000000 t) "+2.0 MB"))
    (should (equal (eprof--counter-text rate 500.0) "500/s"))
    (should (equal (eprof--counter-text
                    (eprof--make-counter :kind :rate :unit :percent)
                    500.0 nil 1000.0)
                   "50%"))))

(ert-deftest eprof-timeline-counters ()
  "Counters have rows in the timeline, after the threads, which keys reach."
  (let* ((state (eprof-tests--timed-state))
         (profile (eprof-state-profile state))
         (eprof-show-timeline t))
    (setf (eprof-profile-counters profile)
          (vector (eprof--make-counter :name "Memory" :kind :accumulated
                                       :unit :bytes :thread 1
                                       :times [10000 30000 45000]
                                       :counts [1000000 1000000 -1500000])))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (eprof--show 'tree state)
            (with-current-buffer (eprof--buffer-name state 'timeline)
              (let ((lines (split-string (buffer-string) "\n")))
                (should (= (length lines) 4))
                (should (string-match-p
                         "\\`Memory +▃+▇+▁+\\'" (nth 3 lines))))
              (goto-char (point-min))
              (forward-line 3)
              (should-not (get-text-property (point) 'eprof-thread))
              (should (eql (get-text-property (point) 'eprof-counter) 0))
              (should (string-match-p
                       "\\`Memory\nup to 1.0 MB, at "
                       (eprof--strip-counter-echo
                        nil (current-buffer)
                        (+ (line-beginning-position)
                           eprof--strip-label-width 1))))
              (forward-line -1)
              ;; Threads tell what is known of them.
              (should (string-prefix-p
                       "idle\n\nmouse-1"
                       (get-text-property (point) 'help-echo)))
              ;; Down from the last thread is the counter, the last line.
              (move-to-column eprof--strip-label-width)
              (eprof--strip-follow (current-buffer))
              (let ((thread (car eprof--strip-spot))
                    (current nil)
                    (shown nil))
                (should thread)
                (eprof-timeline-next-line 5)
                (should (= (line-number-at-pos) 4))
                (should (= (current-column) eprof--strip-label-width))
                (forward-char 2)
                (cl-letf (((symbol-function 'message)
                           (lambda (_format text) (push text shown)))
                          ((symbol-function 'current-message)
                           (lambda () current)))
                  (eprof--strip-post-command)
                  (should (string-match-p "\\`Memory: up to 1\\.0 MB, at "
                                          (car shown)))
                  ;; Not over other messages.
                  (setq current "Something else")
                  (eprof--strip-post-command)
                  (should (= (length shown) 1)))
                ;; The mark moves along, in the same thread.
                (eprof--strip-follow (current-buffer))
                (should (equal eprof--strip-spot
                               (cons thread
                                     (eprof--strip-slices-range 2 2))))
                (eprof-timeline-previous-line)
                (should (= (line-number-at-pos) 3)))
              (eprof--set-preview '(20000 . 40000))
              (should (string-match-p "· Memory \\+1\\.0 MB"
                                      (eprof--strip-header-line)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-timeline-spot ()
  "The views go to what was running at the timeline's point."
  (let* ((state (eprof-tests--timed-state))
         (profile (eprof-state-profile state))
         (eprof-show-timeline t)
         (eprof--side-trees t))
    (should (equal (nth 1 (eprof--sample-at profile 1 '(28000 . 29000)))
                   30000))
    (should-not (eprof--sample-at profile 1 '(90000 . 91000)))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let* ((main (eprof--show 'tree state))
                   (strip (get-buffer (eprof--buffer-name state
                                                                'timeline))))
              (cl-flet ((spot (line slice)
                          (with-current-buffer strip
                            (goto-char (point-min))
                            (forward-line line)
                            (move-to-column (+ eprof--strip-label-width
                                               slice))
                            (eprof--strip-follow strip)
                            eprof--strip-spot-label))
                        (key ()
                          (with-current-buffer main
                            (eprof--tree-key-at-point))))
                (should (equal (spot 1 0) "FOO::B"))
                (should (equal (key) '(2 1 0)))
                (let ((end (1- (buffer-local-value 'eprof--strip-columns
                                                   strip))))
                  (should (equal (spot 1 end) "BAR::C"))
                  (should (equal (key) '(3 1 0)))
                  (should (equal (spot 2 end) "FOO::B"))
                  (should (equal (key) '(2 0)))
                  ;; Nothing was filtered.
                  (should (= (eprof--samples-total
                              (eprof--samples state))
                             7))
                  ;; If one thread is shown, moving along another marks
                  ;; the one shown, but clicking changes it.
                  (with-current-buffer main (eprof--set-thread 1))
                  (with-current-buffer strip
                    ;; The mark, of the other, moved with it.
                    (should (eql (car eprof--strip-spot) 1))
                    (should (equal eprof--strip-spot-label "BAR::C")))
                  (should (equal (spot 2 end) "BAR::C"))
                  (should (equal (key) '(3 1 0)))
                  ;; Selecting the thread at point takes the mark there.
                  (with-current-buffer strip
                    (eprof-timeline-select-thread)
                    (should (eql (car eprof--strip-spot) 0))
                    (should (equal eprof--strip-spot-label "FOO::B")))
                  (should (equal (key) '(2 0)))
                  (with-current-buffer main (eprof--set-thread 1))
                  ;; Redrawing moved point to that of the window.
                  (spot 2 end)
                  (should (eql (eprof-state-thread state) 1))
                  (with-current-buffer strip
                    (should (string-match-p "busy.*\\[all threads\\]"
                                            (eprof--strip-header-line)))
                    (eprof--strip-switch-thread))
                  (should (eql (eprof-state-thread state) 0))
                  (with-current-buffer main (eprof--set-thread nil))
                  ;; The function table goes to the function.
                  (with-current-buffer main (eprof--show 'table state))
                  (spot 1 end)
                  (with-current-buffer main
                    (should (eql (eprof--function-at-point) 3)))
                  ;; The stack may be filtered out.
                  (with-current-buffer main (eprof-filter "FOO::B"))
                  (should (equal (spot 1 end)
                                 "not among the samples shown"))))))
        (eprof-tests--kill-buffers)))))

(defun eprof-tests--chart (state)
  "Return what STATE's stack chart shows, as (nil START END CHILDREN...).
CHILDREN are calls, as (FUNCTION START END CHILDREN...), and the gaps
between them, whose FUNCTION is nil."
  (let ((rows (eprof-chart-rows (eprof--chart state))))
    (cl-labels
        ((inside (depth from to)
           (when (< depth (length rows))
             (let ((time from) (items '()))
               (cl-loop
                for start across (nth 0 (aref rows depth))
                for end across (nth 1 (aref rows depth))
                for f across (nth 2 (aref rows depth))
                when (and (< start to) (> end from))
                do (setq start (max start from) end (min end to))
                (when (< time start) (push (list nil time start) items))
                (push `(,f ,start ,end ,@(inside (1+ depth) start end)) items)
                (setq time end))
               ;; Only the calls, if they call nothing.
               (when (and (< time to) (or items (= depth 0)))
                 (push (list nil time to) items))
               (nreverse items)))))
      (pcase-let ((`(,from . ,to) (eprof--chart-range state)))
        `(nil ,from ,to ,@(inside 0 from to))))))

(defun eprof-tests--chart-state (mode wall-times cpu-times)
  "Return the state of a profile of one thread, sampled at WALL-TIMES.
Its stacks are m a b, m, m a, m a b, m b, m, m a."
  (eprof--make-state
   (eprof-parse-profile
    (list :mode mode :interval 1e-5 :threads '("t")
          :functions '(("M" nil :lisp) ("A" nil :lisp) ("B" nil :lisp))
          ;; m, m a, m a b, m b
          :stacks '((0 nil) (1 0) (2 1) (2 0))
          :samples '((0 0 2) (1 0 2) (2 0 2) (3 0 1))
          :timeline '((2 0 1) (0 0 1) (1 0 1) (2 0 1) (3 0 1) (0 0 1)
                      (1 0 1))
          :wall-times wall-times
          :cpu-times cpu-times))
   nil))

(ert-deftest eprof-stack-chart ()
  "Calls are placed by time, with gaps where there are no samples."
  (cl-flet ((chart (state) (eprof-tests--chart state)))
    ;; No time is lost, and m's own time is where it was: the first
    ;; sample's time is before the range.
    (should (equal (chart (eprof-tests--chart-state
                           :cpu '(10 20 30 40 50 60 70)
                           '(10 20 30 40 50 60 70)))
                   '(nil 10 71
                         (0 10 70
                            (nil 10 20)
                            (1 20 40 (nil 20 30) (2 30 40))
                            (2 40 50)
                            (nil 50 60)
                            (1 60 70))
                         (nil 70 71))))
    ;; After a wait of 90, with 12 of CPU time, calls are split.
    (let ((waited '(10 20 30 120 130 140 150)))
      (should (equal (chart (eprof-tests--chart-state
                             :cpu waited '(10 20 30 42 52 62 72)))
                     '(nil 10 151
                           (0 10 30 (nil 10 20) (1 20 30))
                           (nil 30 108)
                           (0 108 150
                              (1 108 120 (2 108 120))
                              (2 120 130)
                              (nil 130 140)
                              (1 140 150))
                           (nil 150 151))))
      ;; It was running, but could not be sampled: no gap.
      (should (equal (nth 3 (chart (eprof-tests--chart-state
                                    :cpu waited '(10 20 30 120 130 140 150))))
                     '(0 10 150
                         (nil 10 20)
                         (1 20 120 (nil 20 30) (2 30 120))
                         (2 120 130)
                         (nil 130 140)
                         (1 140 150)))))
    ;; When sampling by wall-clock time, waits have samples.
    (should (equal (length (chart (eprof-tests--chart-state
                                   :time '(10 20 30 120 130 140 150)
                                   '(10 20 30 42 52 62 72))))
                   5))
    ;; A range cuts calls, and samples filtered out leave gaps.
    (let ((state (eprof-tests--chart-state
                  :time '(10 20 30 40 50 60 70) '(0 0 0 0 0 0 0))))
      (setf (eprof-state-ranges state) '((25 . 55))
            (eprof-state-filter state) "B")
      (should (equal (chart state)
                     '(nil 25 55
                           (nil 25 30)
                           (0 30 50 (1 30 40 (2 30 40)) (2 40 50))
                           (nil 50 55))))
      (setf (eprof-state-filter state) "no such function"
            (eprof-state-chart state) :none)
      (should (equal (chart state) '(nil 25 55 (nil 25 55)))))))

(ert-deftest eprof-sample-at ()
  "A time belongs to the sample that the stack chart draws there."
  (let* ((state (eprof-tests--chart-state
                 :cpu '(10 20 30 120 130 140 150) '(10 20 30 42 52 62 72)))
         (profile (eprof-state-profile state)))
    (cl-flet ((at (start end)
                (nth 1 (eprof--sample-at profile 0 (cons start end)))))
      ;; Not the nearest, which is the one at 20.
      (should (eql (at 21 23) 30))
      (should (eql (at 27 29) 30))
      ;; It was idle from 30 to 108.
      (should-not (at 31 33))
      (should-not (at 60 70))
      (should (eql (at 110 112) 120))
      ;; The middle was idle, but not all of it.
      (should (eql (at 26 40) 30))
      ;; Every time that the chart shows belongs to the sample drawn.
      (dolist (sample (eprof--chart-samples state))
        (pcase-let ((`(,_ ,start ,end ,time) sample))
          (cl-loop for x from start below end
                   do (should (eql (at x (1+ x)) time))))))))

(ert-deftest eprof-thread-menu-mark ()
  "The thread menu marks the thread that the view shows."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline nil))
    (cl-flet ((marked ()
                (cl-loop for (_label . thread) in (eprof--thread-choices)
                         for item in (cdr (eprof--thread-menu))
                         when (plist-get (cddr (append item nil)) :selected)
                         collect thread)))
      (save-window-excursion
        (unwind-protect
            (let ((busiest (eprof--timeline-thread state)))
              (with-current-buffer (eprof--show 'stack-chart state)
                (should (equal (marked) (list busiest))))
              (with-current-buffer (eprof--show 'flamegraph state)
                (should (equal (marked) '(nil))))
              (let ((other (if (eql busiest 0) 1 0)))
                (setf (eprof-state-thread state) other)
                (with-current-buffer (eprof--show 'stack-chart state)
                  (should (equal (marked) (list other))))))
          (eprof-tests--kill-buffers))))))

(ert-deftest eprof-timeline-clear ()
  "The timeline's spot follows point, but not scrolling, and is cleared."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline t)
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (eprof--show 'tree state)
            (with-current-buffer (eprof--buffer-name state 'timeline)
              (cl-flet ((move (command line)
                          (goto-char (point-min))
                          (forward-line line)
                          (move-to-column eprof--strip-label-width)
                          (let ((this-command command))
                            (eprof--strip-post-command))
                          (when eprof--strip-follow-timer
                            (eprof--strip-follow (current-buffer))))
                        (header () (eprof--strip-header-line)))
                (move nil 1)
                (should-not eprof--strip-spot)
                (should-not (string-match-p "clear" (header)))
                (move 'next-line 2)
                (should (eql (car eprof--strip-spot) 0))
                (should (overlay-buffer eprof--strip-spot-overlay))
                (should (string-match-p "\\[clear\\] [0-9]+%% CPU, " (header)))
                (move 'mwheel-scroll 1)
                (should (eql (car eprof--strip-spot) 0))
                (condition-case nil (eprof-timeline-cancel) (quit nil))
                (should-not eprof--strip-spot)
                (should-not eprof--strip-spot-overlay)
                ;; Selecting a range clears it too.
                (move 'next-line 2)
                (eprof--set-preview
                 (eprof--strip-slices-range 0 3))
                (should-not eprof--strip-spot)
                (should (string-match-p "selected .*%% CPU" (header)))
                ;; `l' goes back to the previous range.
                (eprof-timeline-zoom)
                (should (eprof-state-ranges state))
                (call-interactively
                 (lookup-key eprof-timeline-mode-map "l"))
                (should-not (eprof-state-ranges state)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-timeline-line-motion ()
  "Moving between the timeline's threads stops quietly at either end.
Its menu is its own."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline t)
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (eprof--show 'tree state)
            (with-current-buffer (eprof--buffer-name state 'timeline)
              (should (eq (key-binding (kbd "C-n")) 'eprof-timeline-next-line))
              (should (eq (key-binding (kbd "<up>"))
                          'eprof-timeline-previous-line))
              ;; Its own menu, not the view's, and c as in the menu.
              (should (eq (key-binding "?") 'eprof-timeline-menu))
              (should (eq (key-binding "c") 'eprof-timeline-cancel))
              (should (eq (key-binding "q") 'eprof-timeline-run-in-view))
              (should (key-binding [menu-bar Profile]))
              ;; Its menu runs the views' commands in the view.
              (should (equal (eprof--menu-in-view
                              '(["Flame graph" eprof-flame-graph] "--"))
                             '(["Flame graph"
                                (eprof--strip-call-in-view
                                 'eprof-flame-graph)
                                :keys "2"]
                               "--")))
              (let* ((column (1+ eprof--strip-label-width))
                     (first (save-excursion
                              (goto-char (text-property-not-all
                                          (point-min) (point-max)
                                          'eprof-thread nil))
                              (line-number-at-pos)))
                     (last (save-excursion
                             (goto-char (previous-single-property-change
                                         (point-max) 'eprof-thread))
                             (line-number-at-pos))))
                (should (< first last))
                (goto-char (point-min))
                (forward-line (1- first))
                (move-to-column column)
                (eprof-timeline-previous-line)
                (should (= (line-number-at-pos) first))
                (eprof-timeline-next-line 100)
                (should (= (line-number-at-pos) last))
                (should (= (current-column) column))
                (eprof-timeline-next-line)
                (should (= (line-number-at-pos) last))
                (eprof-timeline-previous-line)
                (should (= (line-number-at-pos) (1- last))))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-thread-lifetime ()
  "The timeline tells idle threads from those that did not exist."
  (cl-flet ((row (mode)
              ;; Both threads are idle, and the second one exits early.
              (let ((state (eprof--make-state
                            (eprof-parse-profile
                             (list :mode mode :interval 0.01
                                   :threads '("all" "early")
                                   :functions '(("F" "FOO" :lisp))
                                   :stacks '((0 nil))
                                   :samples '((0 0 100) (0 1 30))
                                   :timeline '((0 0 100) (0 1 30))
                                   :wall-times
                                   (append
                                    (number-sequence 10000 1000000 10000)
                                    (number-sequence 10000 300000 10000))
                                   :cpu-times (make-list 130 0)))
                            nil)))
                (with-temp-buffer
                  (eprof-timeline-mode)
                  (setq eprof--state state
                        eprof--view 'timeline)
                  (eprof--strip-refresh)
                  (mapcar
                   (lambda (thread)
                     (let ((start (+ (text-property-any
                                      (point-min) (point-max)
                                      'eprof-thread thread)
                                     eprof--strip-label-width)))
                       (cl-loop for i below eprof--strip-columns
                                count (eq (get-text-property (+ start i) 'face)
                                          'eprof-timeline-absent))))
                   '(0 1))))))
    (cl-destructuring-bind (all early) (row :time)
      (should (= all 0))
      ;; The last 70% of about 70 columns.
      (should (< 45 early 55)))
    ;; CPU time says nothing of idle threads.
    (should (equal (row :cpu) '(0 0)))))

(ert-deftest eprof-timeline-other-view ()
  "`o' goes to the timeline, showing it, and back."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline nil)
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (eprof--show 'table state)
            (dotimes (_ 2)
              (call-interactively (key-binding "o"))
              (should (eq (buffer-local-value 'eprof--view
                                              (window-buffer))
                          'timeline))
              (set-buffer (window-buffer))
              (call-interactively (key-binding "o"))
              (set-buffer (window-buffer))
              (should (eq eprof--view 'table))))
        (eprof-tests--kill-buffers)))))

(defun eprof-tests--windows ()
  "Return the names of the buffers shown in the frame, sorted."
  (sort (mapcar (lambda (window)
                  (replace-regexp-in-string
                   "\\*eprof: timed\\(?: · \\)?\\(.*\\)\\*" "<\\1>"
                   (buffer-name (window-buffer window))))
                (window-list nil 'no-minibuffer))
        #'string<))

(ert-deftest eprof-full-frame ()
  "A profile fills the frame, and gives the windows back."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline nil)
        (eprof-full-frame nil)
        (eprof--side-trees t)
        (one (get-buffer-create "a-source"))
        (two (get-buffer-create "a-repl"))
        (split-width-threshold nil)
        (split-height-threshold nil))
    (cl-flet ((windows () (eprof-tests--windows))
              (setup ()
                (delete-other-windows)
                (switch-to-buffer one)
                (set-window-buffer (split-window nil nil 'right) two)))
      (save-window-excursion
        (unwind-protect
            (progn
              ;; Toggle it in a view.  Opening a profile tells how, once,
              ;; if there are other windows.
              (cl-letf* ((hints 0)
                         ((symbol-function 'message)
                          (lambda (format &rest args)
                            (when (and format
                                       (string-match-p
                                        "\\`z gives the profile"
                                        (apply #'format format args)))
                              (cl-incf hints)))))
                (setup)
                (let ((eprof-full-frame t))
                  (eprof--show 'tree (eprof-tests--timed-state)))
                (should (= hints 0))
                (eprof-tests--kill-buffers)
                (setup)
                (eprof--show 'tree state)
                (should (= hints 1))
                (eprof--show 'table state)
                (eprof--show 'tree state)
                (should (= hints 1)))
              (let ((before (windows)))
                (should (= (length before) 2))
                (should (member "<>" before))
                (eprof-toggle-full-frame)
                (should (equal (windows) '("<>")))
                (eprof-toggle-full-frame)
                (should (equal (windows) before))
                (should (equal (buffer-name) "*eprof: timed*"))
                ;; Side windows opened meanwhile stay, and so does point.
                (eprof-toggle-full-frame)
                (eprof-timeline)
                (eprof--strip-select-view)
                (should (equal (windows) '("<>" "<timeline>")))
                (goto-char (point-max))
                (let ((point (point)))
                  (eprof-toggle-full-frame)
                  (should (= (window-point) point)))
                (should (member "<>" (windows)))
                (should (cl-subsetp before (windows) :test #'equal))
                ;; Those closed meanwhile do not come back.
                (eprof-toggle-full-frame)
                (when (get-buffer "*eprof: timed · timeline*")
                  (eprof-timeline))
                (should (equal (windows) '("<>")))
                (eprof-toggle-full-frame)
                (should (equal (windows) before))
                ;; Quitting brings back the windows, without the view.
                (eprof-toggle-full-frame)
                (eprof-quit)
                (should (equal (windows) '("a-repl" "a-source"))))
              ;; Open it that way.
              (setup)
              (let ((eprof-full-frame t))
                (eprof--show 'tree state)
                (should (equal (windows) '("<>")))
                (eprof--show 'table state)
                (eprof-quit)
                (should (equal (windows) '("a-repl" "a-source")))
                (should (eq (window-buffer) one))
                ;; The toggle keeps the profile on screen.
                (eprof--show 'tree state)
                (eprof-toggle-full-frame)
                (should (member "<>" (windows)))
                (should (= (length (windows)) 2))
                ;; Leave windows alone if others were opened.
                (setup)
                (eprof--show 'tree state)
                (set-window-buffer (split-window) two)
                (should-not (eprof--full-frame-p state))
                (eprof-quit)
                (should (member "a-repl" (windows)))
                (should-not (member "<>" (windows))))
              ;; That layout is not for the next time.
              (eprof--show 'tree state)
              (delete-other-windows)
              (should-not (eprof--full-frame-p state)))
          (eprof-tests--kill-buffers)
          (kill-buffer one)
          (kill-buffer two))))))

(ert-deftest eprof-timeline-chart-thread ()
  "The timeline marks the single thread that the stack chart shows."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline t)
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (eprof--show 'tree state)
            (let ((strip (get-buffer (eprof--buffer-name state
                                                               'timeline))))
              (cl-flet ((marked ()
                          (with-current-buffer strip
                            (save-excursion
                              (goto-char (point-min))
                              (cl-loop while (and (= (forward-line 1) 0)
                                                  (not (eobp)))
                                       when (eq (get-text-property (point)
                                                                   'face)
                                                'bold)
                                       collect (get-text-property
                                                (point)
                                                'eprof-thread)))))
                        (select (line)
                          (with-current-buffer strip
                            (goto-char (point-min))
                            (forward-line line)
                            (eprof-timeline-select-thread))))
                (should-not (marked))
                ;; The busiest thread, without selecting it elsewhere.
                (eprof--show 'stack-chart state)
                (should (equal (marked) '(1)))
                (select 1)
                (should (equal (marked) '(1)))
                (should-not (eprof-state-thread state))
                (eprof--show 'tree state)
                (should-not (marked))
                ;; Another one; the chart cannot go back to all of them.
                (eprof--show 'stack-chart state)
                (select 2)
                (should (equal (marked) '(0)))
                (select 2)
                (should (equal (marked) '(0)))
                (eprof--show 'tree state)
                (should (equal (marked) '(0)))
                (select 2)
                (should-not (marked)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-chart-view ()
  "The chart has the timeline's width, and finds the calls of a sample."
  (let ((state (eprof-tests--chart-state
                :cpu '(10000 20000 30000 120000 130000 140000 150000)
                '(10000 20000 30000 40000 50000 60000 70000)))
        (eprof-show-timeline t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (eprof--show 'stack-chart state)
              (let* ((strip (get-buffer (eprof--buffer-name
                                         state 'timeline)))
                     (margin (buffer-local-value 'eprof--strip-label-width
                                                 strip))
                     (calls (cl-loop
                             for (depth index) in (eprof--chart-visible
                                                   (eprof--chart state)
                                                   (eprof--chart-range state)
                                                   1000)
                             when (= depth 0)
                             collect (eprof--chart-calltree depth index))))
                (should (string-match-p "· 140 ms" header-line-format))
                (should (string-match-p "gaps: no samples" header-line-format))
                (should (equal eprof--chart-layout
                               (cons margin
                                     (buffer-local-value
                                      'eprof--strip-columns strip))))
                (should (eql (car (window-margins)) margin))
                (should (equal (mapcar #'profiler-calltree-entry calls)
                               '("M" "M")))
                (cl-flet ((names (time)
                            (mapcar #'profiler-calltree-entry
                                    (eprof--chart-nodes time))))
                  (should (equal (names 20000) '("M")))
                  (should (equal (names 120000) '("M" "A" "B")))
                  (should (eq (car (eprof--chart-nodes 120000))
                              (nth 1 calls)))
                  (should (equal (names 150000) '("M" "A"))))
                ;; Gaps are not frames.
                (goto-char (point-min))
                (should (equal (eprof--function-at-point) 0))
                ;; Without the timeline, it takes the whole window.
                (eprof--strip-delete state)
                (should-not eprof--chart-layout)
                (should-not (car (window-margins)))
                (setq eprof-show-timeline t)
                (eprof--show 'stack-chart state)
                (should (car (window-margins)))
                (eprof--show 'flamegraph state)
                (should-not (car (window-margins)))
                (should (string-match-p "· 7 samples" header-line-format)))))
        (eprof-tests--kill-buffers)))))

(defun eprof-tests--graph-nodes ()
  "Return the nodes of the frames drawn in the current buffer's graph."
  (mapcar (lambda (pos)
            (eprof-flamegraph-frame-node
             (get-text-property pos 'eprof-flamegraph-frame)))
          eprof-flamegraph--frame-positions))

(ert-deftest eprof-graph-resize ()
  "Graphs follow the width of their window, keeping zoom and point."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (dolist (view '(flamegraph stack-chart))
              (with-current-buffer (eprof--show view state)
                (let ((window (get-buffer-window)))
                  (select-window window)
                  (delete-other-windows)
                  (eprof--graph-resized window)
                  (let* ((frames (eprof-tests--graph-nodes))
                         (main (cl-find eprof-flamegraph--top frames
                                        :key #'profiler-calltree-parent))
                         (node (cl-find main frames
                                        :key #'profiler-calltree-parent))
                         ;; The stack chart zooms in time instead.
                         (root (and (eq view 'flamegraph) main))
                         (text (buffer-string)))
                    (eprof-flamegraph--goto-root root)
                    (eprof--graph-show-node (list main node))
                    (goto-char (cl-find node eprof-flamegraph--frame-positions
                                        :key (lambda (pos)
                                               (goto-char pos)
                                               (eprof-flamegraph-node-at-point))))
                    (split-window-right)
                    (eprof--graph-resized window)
                    (should (eql eprof--graph-width
                                 (window-body-width window t)))
                    (should (eq eprof-flamegraph--root root))
                    (should (eq (eprof-flamegraph-node-at-point) node))
                    (should (= (window-point window) (point)))
                    (should (cl-some #'overlay-buffer
                                     eprof--spot-overlays))
                    ;; Nothing happens if the width is the same.
                    (let ((tick (buffer-chars-modified-tick)))
                      (eprof--graph-resized window)
                      (should (= tick (buffer-chars-modified-tick))))
                    (eprof-flamegraph--goto-root nil)
                    (delete-other-windows)
                    (eprof--graph-resized window)
                    (should (equal (buffer-string) text)))))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-chart-visible ()
  "The calls drawn are those with a pixel, which are found by searching."
  (cl-letf* ((random-state (cl-make-random-state 42))
             ((symbol-function 'any) (lambda (n) (cl-random n random-state))))
    (dotimes (_ 60)
      (let* ((time 0)
             (samples (cl-loop
                       repeat 300
                       for start = (+ time (if (= 0 (any 5)) (any 40) 0))
                       do (setq time (+ start 1 (any 9)))
                       collect (list (vconcat (cl-loop repeat (1+ (any 5))
                                                       collect (any 2)))
                                     start time time)))
             (chart (eprof--make-chart samples
                                       (eprof--chart-rows samples [])))
             (from (any 500))
             (range (cons from (+ from 1 (any time))))
             (width (1+ (any 200))))
        ;; The same as looking at all of them.
        (should
         (equal
          (mapcar (lambda (call) (seq-take call 2))
                  (eprof--chart-visible chart range width))
          (cl-loop
           with total = (float (- (cdr range) from))
           for (starts ends _) across (eprof-chart-rows chart)
           for depth from 0
           nconc (cl-loop
                  for i below (length starts)
                  for start = (/ (- (max from (aref starts i)) from) total)
                  for length = (/ (- (min (cdr range) (aref ends i))
                                     (max from (aref starts i)))
                                  total)
                  when (and (> length 0)
                            (< (round (* start width))
                               (round (* (+ start length) width))))
                  collect (list depth i)))))))))

(ert-deftest eprof-chart-kept ()
  "Another time range has the same `eprof-chart', and other calls do not."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (eprof--show 'stack-chart state)
            (let ((chart (eprof--chart state)))
              (eprof--set-ranges '((20000 . 30000)))
              (should (eq (eprof--chart state) chart))
              (eprof--set-ranges nil)
              (should (eq (eprof--chart state) chart))
              (eprof--push-transform '(focus-function 1))
              (should-not (eq (eprof--chart state) chart))
              (setq chart (eprof--chart state))
              (eprof--set-thread 0)
              (should-not (eq (eprof--chart state) chart))))
        (eprof-tests--kill-buffers)))))

(defun eprof-tests--crowded-state ()
  "Return the state of a profile with too many calls to draw them all.
Every other millisecond of its second, M calls A, which calls B, and
otherwise C.  Then M calls A for another second."
  (let ((samples (append (cl-loop for i below 1000
                                  collect (if (cl-evenp i) 2 3))
                         (make-list 1000 1))))
    (eprof--make-state
     (eprof-parse-profile
      (list :mode :time :interval 0.001 :threads '("t")
            :functions '(("M" nil :lisp) ("A" nil :lisp) ("B" nil :lisp)
                         ("C" nil :lisp))
            ;; m, m a, m a b, m c
            :stacks '((0 nil) (1 0) (2 1) (3 0))
            :samples '((1 0 1000) (2 0 500) (3 0 500))
            :timeline (mapcar (lambda (stack) (list stack 0 1)) samples)
            :wall-times (cl-loop for i from 1 to 2000 collect (* 1000 i))))
     nil)))

(ert-deftest eprof-chart-narrow-calls ()
  "The stack chart leaves out the calls that are too narrow to draw.
They are back when they fit, and marks go to the nearest caller drawn."
  (let ((state (eprof-tests--crowded-state))
        (eprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (eprof--show 'stack-chart state)
              (delete-other-windows)
              (let* ((text (buffer-string))
                     (before (eprof-tests--graph-nodes))
                     ;; A call that is not drawn.
                     (hidden (cl-loop
                              for (_ _ _ time) in (eprof--chart-samples state)
                              for nodes = (eprof--chart-nodes time)
                              unless (memq (car (last nodes)) before)
                              return nodes)))
                (should (< (length before) 500))
                (should (= eprof-flamegraph--grand-total
                           (let ((range (eprof--chart-range state)))
                             (- (cdr range) (car range)))))
                ;; It is known, and its caller is marked instead.
                (should (> (length hidden) 1))
                (should (equal (profiler-calltree-entry (car hidden)) "M"))
                (eprof--graph-show-node hidden)
                (should (eq (eprof-flamegraph-node-at-point) (car hidden)))
                (should (= (length eprof--spot-overlays) 1))
                ;; So it is if selected.  B is in A in M.
                (eprof--select state '(2 1 0))
                (should (eprof--graph-mark-selection))
                ;; Wider, the calls are there, with the marks.
                (let ((width eprof-flamegraph-width))
                  (setq-local eprof-flamegraph-width 5000)
                  (eprof--graph-redraw)
                  (let ((after (eprof-tests--graph-nodes)))
                    ;; The same nodes, and more.
                    (should (= (length after) 1500))
                    (should (cl-every (lambda (node) (memq node after)) before))
                    (should (memq (car (last hidden)) after)))
                  (should (= (length eprof--spot-overlays) (length hidden)))
                  ;; Narrow again, it is as it was.
                  (setq-local eprof-flamegraph-width width)
                  (eprof--graph-redraw)
                  (should (equal (eprof-tests--graph-nodes) before))
                  (should (equal (buffer-string) text)))
                ;; Zooming in time draws them.
                (eprof--set-ranges '((100000 . 110000)))
                (should (string-match-p "B" (buffer-string)))
                (should (= (length (eprof-tests--graph-nodes)) 16)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-less-gc ()
  "Views are drawn with less garbage collection, which is as before after."
  (let ((state (eprof-tests--timed-state))
        (gc-cons-percentage 0.1)
        (during nil))
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'eprof--tree-refresh)
                     (lambda () (setq during gc-cons-percentage))))
            (eprof--show 'tree state)
            (should (= during 1.0))
            (should (= gc-cons-percentage 0.1))
            ;; Not more than whoever wants even less.
            (let ((gc-cons-percentage 3.0))
              (eprof--show 'tree state)
              (should (= during 3.0))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-function-list ()
  "The function list shows callers and callees only when asked to."
  (let ((state (eprof--make-state (eprof-tests--profile) nil))
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (eprof--show 'tree state)
              (select-window (get-buffer-window))
              (delete-other-windows)
              (eprof--tree-goto-key '(3 1 0))
              (dotimes (_ 2)
                (eprof-function-list)
                (should (eq eprof--view 'table))
                (should (one-window-p))
                (should (= (length (eprof--buffers state)) 1))
                (should-not (eprof-state-selected state))
                ;; It goes to the function that was at point.
                (should (eql (eprof--function-at-point) 3))
                (eprof-table-select)
                (should (eql (eprof-state-selected state) 3))
                (should (= (length (window-list)) 3)))
              ;; On the same function, it hides them.
              (eprof-table-select)
              (should (one-window-p))
              (should (eq eprof--view 'table))
              (should-not (eprof-state-selected state))
              (should (eql (eprof--function-at-point) 3))
              ;; On another, it shows that one's.
              (eprof-table-select)
              (forward-line (if (eobp) -1 1))
              (unless (eprof--function-at-point) (forward-line -2))
              (let ((other (eprof--function-at-point)))
                (should-not (eql other 3))
                (eprof-table-select)
                (should (eql (eprof-state-selected state) other))
                (should (= (length (window-list)) 3)))
              ;; If their windows are gone, it shows them again.
              (delete-other-windows)
              (eprof-table-select)
              (should (= (length (window-list)) 3))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-quit ()
  "Quitting a view also removes the windows that came with it."
  (let ((state (eprof-tests--timed-state))
        (eprof-show-timeline nil)
        (eprof--side-trees t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (let ((main (eprof--show 'tree state)))
              (select-window (get-buffer-window main))
              (delete-other-windows)
              (eprof--show-callers-callees 1)
              (should (= (length (eprof--buffers state)) 3))
              ;; From the callers, back to the function list.
              (select-window (get-buffer-window
                              (eprof--buffer-name state 'callers)))
              (eprof-quit)
              (should (eq (window-buffer) main))
              (should (eq eprof--view 'table))
              (should (equal (eprof--buffers state) (list main)))
              ;; And from there, everything.
              (eprof-table-select)
              (eprof-describe-function 1)
              (select-window (get-buffer-window main))
              (eprof-quit)
              (should (equal (eprof--buffers state) (list main)))
              (should-not (get-buffer "*Help*"))
              (should-not (get-buffer-window main))
              (should (one-window-p))
              ;; The timeline too.
              (setq eprof-show-timeline t)
              (eprof--show 'tree state)
              (select-window (get-buffer-window main))
              (should (= (length (eprof--buffers state)) 2))
              (eprof-quit)
              (should (equal (eprof--buffers state) (list main)))
              (should-not (get-buffer-window main))
              ;; And q in the timeline quits the view too.
              (eprof--show 'tree state)
              (select-window (get-buffer-window
                              (eprof--buffer-name state 'timeline)))
              (execute-kbd-macro "q")
              (should (equal (eprof--buffers state) (list main)))
              (should-not (get-buffer-window main))))
        (eprof-tests--kill-buffers)))))

;;; Markers.  Thread 0 runs main for 100 ms, with a sample every 10 ms,
;;; but for a GC from 32 to 68 ms, which it runs, and which stops thread 1.

(defun eprof-tests--marked-profile (&rest properties)
  "Return a profile with markers, with PROPERTIES overriding its data."
  (eprof-parse-profile
   (append
    properties
    '(:mode :time
      :interval 0.01
      :threads ("main thread" "worker")
      :functions (("MAIN" "CL-USER" :lisp) ("WAIT" "CL-USER" :lisp))
      :stacks ((0 nil) (1 nil))
      :samples ((0 0 7) (1 1 7))
      :timeline ((0 0 7) (1 1 7))
      :wall-times (10000 20000 30000 70000 80000 90000 100000
                   10000 20000 30000 70000 80000 90000 100000)
      :cpu-times (10000 20000 30000 70000 80000 90000 100000
                  0 0 0 0 0 0 0)
      :records-markers t
      :markers ((:user 0 "phase" 5000 95000 nil)
                (:trace 0 "FOO" 12000 28000 nil)
                (:trace 0 "FOO" 14000 20000 (:non-local-exit t))
                (:gc 0 "GC" 32000 68000
                     (:thread "main thread" :generation 1
                      :usage-before 5000000 :usage-after 2000000))
                (:trace 1 "BAR" 75000 nil nil))))))

(ert-deftest eprof-time-origin ()
  "Time starts when profiling did, or with the first sample or marker."
  (cl-flet ((range (&rest properties)
              (eprof--full-range
               (apply #'eprof-tests--marked-profile properties))))
    (should (equal (range) '(5000 . 100001)))
    (should (equal (range :markers nil) '(10000 . 100001)))
    (should (equal (range :profiling-start 0) '(0 . 100001)))
    (should (equal (range :profiling-start 0 :profiling-end 120000)
                   '(0 . 120000)))
    ;; Never after the first sample, or before the last.
    (should (equal (range :profiling-start 50000 :profiling-end 60000)
                   '(10000 . 100001))))
  (let* ((profile (eprof-tests--marked-profile :profiling-start 0
                                               :profiling-end 120000))
         (meta (alist-get 'meta (eprof--firefox-profile
                                 (eprof--make-state profile nil)))))
    (should (= (alist-get 'profilingStartTime meta) 0))
    (should (= (alist-get 'profilingEndTime meta) 120))))

(ert-deftest eprof-gc-pauses ()
  "GC pauses are left out of samples' time, and not counted twice."
  (let ((profile (eprof-tests--marked-profile)))
    (should (equal (eprof--pauses-between profile 0 50000)
                   '((32000 . 50000))))
    (should (null (eprof--pauses-between profile 68000 90000)))
    (should (equal (eprof--running-ranges profile 30000 70000)
                   '((30000 . 32000) (68000 . 70000))))
    ;; The sample at 70 ms is there twice, but counts once.
    (should (equal (mapcar (lambda (sample) (cons (nth 1 sample) (nth 2 sample)))
                           (eprof--thread-samples-between
                            profile 0 '(30000 . 80000)))
                   '((30000 . 32000) (68000 . 70000) (70000 . 80000))))
    (should (equal (eprof--samples-between profile '(30000 . 80000))
                   [[[0] 0 2] [[1] 1 2]]))
    (should (null (eprof--sample-at profile 0 '(40000 . 42000))))
    (should (equal (nth 1 (eprof--sample-at profile 0 '(68000 . 69000)))
                   70000))
    ;; The thread that ran the GC used the CPU for it, and the other didn't.
    (let ((usage (eprof--cpu-usage profile '(32000 . 68000) 1)))
      (should (> (aref (aref usage 0) 0) 0.95))
      (should (= (aref (aref usage 1) 0) 0.0)))
    (should (equal (eprof--paused-shares profile '(0 . 100000) 4)
                   [0.0 0.72 0.72 0.0]))
    (should (string-match-p
             "GC 36.0 ms (38%)"
             (eprof--breadcrumbs
              (eprof--make-state profile nil))))))

(ert-deftest eprof-chart-gc ()
  "The stack chart has a box for a GC, which ends the calls before it."
  (let ((state (eprof--make-state (eprof-tests--marked-profile) nil)))
    (setf (eprof-state-thread state) 0
          (eprof-state-ranges state) '((0 . 120000)))
    (should (equal (mapcar (lambda (call) (seq-take call 3))
                           (nthcdr 3 (eprof-tests--chart state)))
                   '((0 0 32000) (:gc 32000 68000) (0 68000 100000)
                     (nil 100000 120000))))))

(ert-deftest eprof-marker-rows ()
  "Markers inside others go in rows below them."
  (let* ((profile (eprof-tests--marked-profile))
         (state (eprof--make-state profile nil)))
    (should (equal (mapcar (lambda (row) (mapcar #'cl-third (nth 2 row)))
                           (eprof--marker-rows
                            profile (eprof--markers state 0)))
                   '(("phase") ("FOO" "GC") ("FOO"))))
    ;; GCs are in every thread.
    (should (equal (mapcar #'cl-third (eprof--markers state 1))
                   '("GC" "BAR")))
    (setf (eprof-state-search state) "ba, ph")
    (should (equal (mapcar #'cl-third (eprof--markers state))
                   '("phase" "BAR")))
    (setf (eprof-state-search state) nil
          (eprof-state-ranges state) '((0 . 13000)))
    (should (equal (mapcar #'cl-third (eprof--markers state))
                   '("phase" "FOO")))
    (let ((line (eprof--marker-line
                 profile (car (eprof--marker-rows
                               profile (eprof--markers state)))
                 '(0 . 100000) 50)))
      (should (= (length line) 50))
      (should (equal (cl-third (get-text-property 20 'eprof-marker line))
                     "phase")))))

(ert-deftest eprof-marker-line-hidden ()
  "Only the markers that are seen are described."
  (let* ((profile (eprof-tests--marked-profile))
         (marker (lambda (name start end)
                   (list :user 0 name start end nil)))
         (long (funcall marker "long" 0 60000))
         (short (cl-loop for i below 100
                         collect (funcall marker (format "s%d" i)
                                          (+ 60000 i) (+ 60001 i))))
         (described '()))
    (cl-letf (((symbol-function 'eprof--marker-text)
               (lambda (_profile marker)
                 (push marker described)
                 (eprof-marker-name marker))))
      (let ((line (eprof--marker-line
                   profile (eprof--marker-row profile (cons long short))
                   '(0 . 100000) 10)))
        (should (equal (substring-no-properties line) "long      "))
        (should (eq (get-text-property 5 'eprof-marker line) long))
        ;; The last one drawn is the one seen.
        (should (eq (get-text-property 6 'eprof-marker line)
                    (car (last short))))
        (should-not (get-text-property 7 'eprof-marker line))
        (should (= (length described) 2))))))

(ert-deftest eprof-marker-line-search ()
  "The marker seen in each column is the last one drawn there."
  (cl-letf* ((random-state (cl-make-random-state 42))
             ((symbol-function 'any) (lambda (n) (cl-random n random-state)))
             (profile (eprof-tests--marked-profile)))
    (dotimes (_ 60)
      (let* ((time 0)
             (markers (cl-loop
                       for i below 200
                       for start = (+ time (if (= 0 (any 3)) (any 30) 0))
                       ;; Some are instants.
                       do (setq time (+ start (any 8)))
                       collect (list :user 0 (format "%d" i) start time nil)))
             (from (any 300))
             (range (cons from (+ from 1 (any time))))
             (columns (1+ (any 100)))
             (slice (/ (- (cdr range) from) (float columns)))
             (seen (make-vector columns nil)))
        (dolist (marker markers)
          (pcase-let ((`(,_ ,_ ,_ ,start ,end ,_) marker))
            (when (and (< start (cdr range)) (>= end from))
              (let ((left (min (1- columns)
                               (round (- (max start from) from) slice))))
                (cl-loop
                 for column from left
                 below (min columns
                            (max (1+ left)
                                 (round (- (min end (cdr range)) from) slice)))
                 do (aset seen column marker))))))
        (let ((line (eprof--marker-line
                     profile (eprof--marker-row profile markers)
                     range columns)))
          (should (= (length line) columns))
          (should (equal (cl-loop for i below columns
                                  collect (get-text-property
                                           i 'eprof-marker line))
                         (append seen nil))))))))

(ert-deftest eprof-marker-groups-order ()
  "The marker chart has GCs first, and then what starts first in view."
  (let* ((state (eprof--make-state
                 (eprof-tests--marked-profile
                  :markers '((:user 0 "a" 10000 11000 nil)
                             (:user 0 "b" 20000 21000 nil)
                             (:user 0 "a" 30000 31000 nil)
                             (:gc 0 "GC" 32000 33000 nil)
                             (:user 0 "c" 40000 41000 nil)))
                 nil))
         (groups (eprof--marker-chart-groups state)))
    (cl-flet ((names (from to)
                (mapcar #'car (eprof--marker-groups-between
                               groups (cons from to)))))
      (should (equal (names 0 50000) '("GC" "a" "b" "c")))
      (should (equal (names 15000 50000) '("GC" "b" "a" "c")))
      (should (equal (names 15000 25000) '("b")))
      (should-not (names 45000 50000)))))

(ert-deftest eprof-marker-rows-kept ()
  "Markers are arranged once for every time range, and again for others."
  (let ((state (eprof--make-state (eprof-tests--marked-profile) nil))
        (eprof-show-timeline nil)
        (arranged 0)
        (rows (symbol-function 'eprof--marker-rows)))
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'eprof--marker-rows)
                     (lambda (&rest args)
                       (cl-incf arranged)
                       (apply rows args))))
            (dolist (view '(stack-chart marker-chart))
              (with-current-buffer (eprof--show view state)
                (setq arranged 0)
                (eprof--set-ranges '((0 . 13000)))
                (eprof--set-ranges nil)
                (should (= arranged 0))
                (setf (eprof-state-search state) "phase")
                (eprof--refresh)
                (should (= arranged 1))
                (setf (eprof-state-search state) nil)
                (eprof--set-thread 1)
                (should (> arranged 1))
                (eprof--set-thread nil))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-chart-drawn-once ()
  "Showing the stack chart under the timeline draws it only once."
  (let ((state (eprof--make-state (eprof-tests--marked-profile) nil))
        (eprof-show-timeline t)
        (graphs 0)
        (markers 0))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (eprof--show 'tree state)
            (should (eprof--part-window state 'timeline))
            (let ((draw (symbol-function 'eprof-flamegraph--draw))
                  (draw-markers (symbol-function 'eprof--chart-draw-markers)))
              (cl-letf (((symbol-function 'eprof-flamegraph--draw)
                         (lambda (&rest args)
                           (cl-incf graphs)
                           (apply draw args)))
                        ((symbol-function 'eprof--chart-draw-markers)
                         (lambda ()
                           (cl-incf markers)
                           (funcall draw-markers))))
                (with-current-buffer (eprof--show 'stack-chart state)
                  (should eprof--chart-layout)
                  (should eprof--chart-marker-overlay))
                (should (= graphs 1))
                (should (= markers 1)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-marker-views ()
  "The marker chart and table show markers, and zoom into them."
  (let ((state (eprof--make-state (eprof-tests--marked-profile)
                                        nil))
        (eprof-show-timeline t)
        (eprof-downcase-names nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (eprof--show 'marker-chart state)
              (should (derived-mode-p 'eprof-marker-chart-mode))
              (should (equal (cl-loop for line in (split-string
                                                   (buffer-string) "\n" t)
                                      collect (car (split-string line)))
                             ;; The inner call of FOO has its own line.
                             '("╷0" "GC" "phase" "FOO" "FOO" "BAR")))
              (goto-char (point-min))
              (eprof-next-marker)
              (should (eq (car (eprof--marker-at-point)) :gc))
              (eprof-next-marker)
              (should (equal (nth 2 (eprof--marker-at-point)) "phase"))
              (eprof-previous-marker)
              (should (eq (car (eprof--marker-at-point)) :gc))
              (eprof-marker-zoom)
              (should (equal (eprof--range state) '(32000 . 68000)))
              (eprof-timeline-zoom-out)
              (should (null (eprof--range state))))
            (with-current-buffer (eprof--show 'marker-table state)
              (should (derived-mode-p 'eprof-marker-table-mode))
              (should (= (count-lines (point-min) (point-max)) 5))
              (goto-char (point-min))
              (should (search-forward "freed 3.0 MB (5.0 MB → 2.0 MB)" nil t))
              (should (search-forward "still going when profiling stopped"
                                      nil t))
              (eprof-marker-cycle-sort)
              (goto-char (point-min))
              (should (equal (nth 2 (eprof--marker-at-point)) "phase"))
              (should (string-match-p "Duration" (eprof--header-line))))
            ;; And back.
            (with-current-buffer (eprof--show 'table state)
              (should (derived-mode-p 'eprof-table-mode))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-marker-selection ()
  "Markers can tell where the selected time starts and ends."
  (let ((state (eprof--make-state (eprof-tests--marked-profile) nil))
        (eprof-show-timeline t)
        (kill-ring nil))
    (save-window-excursion
      (unwind-protect
          (dolist (view '(marker-chart marker-table))
            (delete-other-windows)
            (setf (eprof-state-thread state) 0
                  (eprof-state-ranges state) nil
                  (eprof-state-preview state) nil)
            (with-current-buffer (eprof--show view state)
              (cl-flet ((go (kind start)
                          (goto-char (point-min))
                          (while (let ((m (get-text-property
                                           (point) 'eprof-marker)))
                                   (not (and (eq (nth 0 m) kind)
                                             (eql (nth 3 m) start))))
                            (forward-char)))
                        (selected () (eprof-state-preview state)))
                (go :trace 12000)
                (eprof-marker-select)
                (should (equal (selected) '(12000 . 28000)))
                (should-not (eprof-state-ranges state))
                ;; Point stays on the marker, and the timeline follows.
                (should (eql (nth 3 (eprof--marker-at-point)) 12000))
                (should (= (eprof-node-total
                            (with-current-buffer (eprof--show 'tree state)
                              (prog1 eprof--root
                                (eprof--show view state))))
                           2))
                (eprof-timeline-zoom-out)
                (should-not (selected))
                ;; From one marker to another.
                (go :trace 14000)
                (eprof-marker-select-from-start)
                (should (equal (selected) '(14000 . 100001)))
                (go :gc 32000)
                (eprof-marker-select-to-end)
                (should (equal (selected) '(14000 . 68000)))
                (eprof-marker-select-to-start)
                (should (equal (selected) '(14000 . 32000)))
                ;; Nothing would be left.
                (go :trace 14000)
                (should-error (eprof-marker-select-to-start)
                              :type 'user-error)
                (should (equal (selected) '(14000 . 32000)))
                (eprof-marker-select-from-end)
                (should (equal (selected) '(20000 . 32000)))
                ;; The zoom limits it.
                (go :trace 12000)
                (eprof-marker-zoom)
                (should (equal (eprof-state-ranges state) '((12000 . 28000))))
                (should-not (selected))
                (go :user 5000)
                (eprof-marker-select)
                (should (equal (selected) '(12000 . 28000)))
                (eprof-timeline-zoom-out)
                (eprof-timeline-zoom-out)
                (should-not (eprof--range state))
                (go :gc 32000)
                (eprof-marker-copy-description)
                (should (string-match-p "\\`GC: 36.* freed 3.0 MB"
                                        (car kill-ring))))))
        (eprof-tests--kill-buffers)))
    ;; Instants take no time.
    (let ((state (eprof--make-state
                  (eprof-tests--marked-profile
                   :markers '((:user 0 "now" 20000 20000 nil)))
                  nil)))
      (unwind-protect
          (save-window-excursion
            (with-current-buffer (eprof--show 'marker-table state)
              (goto-char (point-min))
              (while (not (get-text-property (point) 'eprof-marker))
                (forward-char))
              (eprof-marker-select)
              (should (equal (eprof-state-preview state) '(20000 . 20001)))))
        (eprof-tests--kill-buffers)))))

;; In both threads, samples are at 10, 20, 30, 70, 80, 90 and 100 ms.
(ert-deftest eprof-inside-markers ()
  "Samples can be kept by the markers they were taken inside of."
  (let* ((profile (eprof-tests--marked-profile
                   :markers '((:user 0 "Request" 12000 20000 nil)
                              (:user 0 "Request" 15000 31000 nil)
                              (:gc 0 "GC" 32000 68000 nil)
                              (:user 0 "Request" 70000 80000 nil)
                              (:user 0 "Request2" 85000 nil nil)
                              (:user 0 "now" 90000 90000 nil)
                              (:user 1 "Request" 95000 100000 nil))))
         (state (eprof--make-state profile nil)))
    (cl-flet ((counts (range &rest transforms)
                (setf (eprof-state-transforms state) transforms
                      (eprof-state-ranges state) (and range (list range))
                      (eprof-state-samples state) :none
                      (eprof-state-chart state) :none)
                (mapcar (lambda (sample)
                          (cons (append (car sample) nil) (cdr sample)))
                        (eprof--samples state)))
              (chart ()
                (mapcar #'cdr (eprof--chart-samples state))))
      (should (equal (counts nil) '(((0) . 7) ((1) . 7))))
      ;; The overlapping ones count once; 70 is when one starts.
      (should (equal (counts nil '(inside-markers "Request" t))
                     '(((0) . 3) ((1) . 1))))
      (setf (eprof-state-thread state) 0)
      (should (equal (chart) '((12000 20000 20000) (20000 30000 30000)
                               (70000 80000 80000))))
      (should (eprof--sample-stack state '([0] 80000 nil) 0))
      (should-not (eprof--sample-stack state '([0] 90000 nil) 0))
      (setf (eprof-state-thread state) nil)
      ;; A search ignores case and finds parts of names.
      (should (equal (counts nil '(inside-markers "request" nil))
                     '(((0) . 5) ((1) . 1))))
      (should (equal (counts nil '(inside-markers "foo, request2" nil))
                     '(((0) . 2))))
      ;; With a time range, with others, and with one about stacks.
      (should (equal (counts '(70000 . 100001)
                             '(inside-markers "Request" t))
                     '(((0) . 1) ((1) . 1))))
      (should (equal (counts nil '(inside-markers "Request" t)
                             '(inside-markers "Request2" t))
                     nil))
      (should (equal (counts nil '(drop-function 1)
                             '(inside-markers "Request" t))
                     '(((0) . 3)))))))

(ert-deftest eprof-marker-keep-samples ()
  "The marker views can keep the samples inside markers."
  (let ((state (eprof--make-state (eprof-tests--marked-profile) nil))
        (eprof-show-timeline t))
    (save-window-excursion
      (unwind-protect
          (cl-flet ((total () (eprof--samples-total (eprof--samples state)))
                    (go (name)
                      (goto-char (point-min))
                      (while (not (equal (nth 2 (get-text-property
                                                 (point) 'eprof-marker))
                                         name))
                        (forward-char))))
            (delete-other-windows)
            (eprof--show 'tree state)
            (dolist (view '(marker-chart marker-table))
              (with-current-buffer (eprof--show view state)
                (should (= (total) 14))
                ;; Without a search, the name at point.
                (go "FOO")
                (eprof-marker-keep-samples)
                (should (= (total) 1))
                (should (equal (nth 2 (eprof--marker-at-point)) "FOO"))
                ;; It isn't a function, even if it is named like one.
                (should-error (eprof-focus-function) :type 'user-error)
                (should (string-match-p "› Inside markers: FOO"
                                        (eprof--breadcrumbs state)))
                (should-error (eprof-marker-keep-samples) :type 'user-error)
                (with-current-buffer (eprof--show 'stack-chart state)
                  (should (eprof--chart-samples state)))
                (eprof--show 'tree state)
                (with-current-buffer (eprof--show view state)
                  (eprof-pop-transform)
                  (should (= (total) 14))
                  (eprof-search "nothing")
                  (should-error (eprof-marker-keep-samples) :type 'user-error)
                  ;; The thread shown has none.
                  (eprof-search "bar")
                  (setf (eprof-state-thread state) 0)
                  (should-error (eprof-marker-keep-samples) :type 'user-error)
                  (should-not (eprof-state-transforms state))
                  (setf (eprof-state-thread state) nil)
                  (eprof-search "foo,bar")
                  (eprof-marker-keep-samples)
                  ;; BAR was still going at the end.
                  (should (= (total) 4))
                  (eprof-search "")
                  (should (= (total) 4))
                  (eprof-pop-transform)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-marker-highlight ()
  "The highlight of the marker chart's current line leaves its boxes alone."
  (let ((state (eprof--make-state (eprof-tests--marked-profile) nil))
        (eprof-highlight-line t))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (eprof--show 'marker-chart state)
            (goto-char (point-min))
            (dotimes (_ 3)
              (eprof-next-marker)
              (hl-line-highlight)
              (let ((boxes 0))
                (should (eq (get-char-property (line-beginning-position) 'face)
                            hl-line-face))
                (cl-loop for pos from (line-beginning-position)
                         below (line-end-position)
                         when (get-text-property pos 'eprof-marker)
                         do (cl-incf boxes)
                         (should (equal (get-char-property pos 'face)
                                        (get-text-property pos 'face))))
                (should (> boxes 0))))
            ;; Without markers, there are no names.
            (eprof-search "nothing")
            (should-not eprof--marker-label-width)
            (hl-line-highlight))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-marker-transform-keys ()
  "The marker views have the commands of markers, not those of functions."
  (with-temp-buffer
    (eprof-marker-table-mode)
    (should (eq (key-binding "k") 'eprof-marker-keep-samples))
    (should (eq (key-binding "x") 'eprof-transform-menu))
    (map-keymap
     (lambda (key command)
       (unless (memq command '(eprof-pop-transform eprof-pop-to-transform))
         (should (eq (key-binding (vector key)) 'undefined))))
     eprof-transform-map)
    (dolist (key '("=" "S" "v" "D" "M-."))
      (should (eq (key-binding (kbd key)) 'undefined)))
    (let ((used nil))
      (cl-letf (((symbol-function 'eprof--open-menu)
                 (lambda (_menu map _text) (setq used map))))
        (eprof-transform-menu)
        (should (eq used eprof-marker-transform-map))
        (eprof-tree-mode)
        (should (eq (key-binding "f") 'eprof-focus-function))
        (eprof-transform-menu)
        (should (eq used eprof-transform-map))))))

(ert-deftest eprof-no-markers ()
  "Profiles from a Lisp that records no markers say so, and otherwise work."
  (dolist (case '((nil "does not record markers")
                  (t "No markers were recorded")))
    (let* ((profile (eprof-tests--marked-profile
                     :markers nil :records-markers (car case)))
           (state (eprof--make-state profile nil)))
      (should (null (eprof--pauses-between profile 0 100000)))
      (should-not (string-match-p "GC" (eprof--breadcrumbs state)))
      (save-window-excursion
        (unwind-protect
            (dolist (view '(marker-chart marker-table))
              (with-current-buffer (eprof--show view state)
                (should (string-match-p (cadr case) (buffer-string)))
                (should-error (eprof-marker-zoom) :type 'user-error)))
          (eprof-tests--kill-buffers))))))

(ert-deftest eprof-marker-echo ()
  "The marker at point is described after every command, if the echo
area shows no other message."
  (let ((state (eprof--make-state (eprof-tests--marked-profile) nil))
        (shown nil)
        (current nil))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (eprof--show 'marker-chart state)
            (goto-char (text-property-not-all (point-min) (point-max)
                                              'eprof-marker nil))
            (cl-letf (((symbol-function 'message)
                       (lambda (_format text) (push text shown) text))
                      ((symbol-function 'current-message)
                       (lambda () current)))
              (eprof--marker-echo)
              (should (= (length shown) 1))
              ;; Moving within the marker, after the echo area was
              ;; cleared or while it still shows the description.
              (forward-char)
              (eprof--marker-echo)
              (setq current (car shown))
              (eprof--marker-echo)
              (should (= (length shown) 3))
              (should (equal (nth 0 shown) (nth 2 shown)))
              (setq current "Something else")
              (eprof--marker-echo)
              (should (= (length shown) 3))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-chart-markers ()
  "Traced calls and marked code are above the stack chart's stacks."
  (let ((state (eprof--make-state (eprof-tests--marked-profile)
                                        nil))
        (eprof-show-timeline nil)
        (eprof-chart-markers t))
    (cl-flet ((text ()
                (let ((overlay eprof--chart-marker-overlay))
                  (and overlay
                       (substring-no-properties
                        (overlay-get overlay 'before-string))))))
      (save-window-excursion
        (unwind-protect
            (with-current-buffer (eprof--show 'stack-chart state)
              (should (string-match-p "phase" (text)))
              (should (string-match-p "FOO" (text)))
              (should-not (string-match-p "GC" (text)))
              (should-not (string-match-p "BAR" (text)))
              (goto-char (point-min))
              (should (string-match-p "GC" (buffer-string)))
              (eprof-toggle-chart-markers)
              (should-not (text))
              (eprof-toggle-chart-markers)
              (should (text))
              (dolist (view '(flamegraph marker-chart table))
                (eprof--show 'stack-chart state)
                (should (text))
                (eprof--show view state)
                (should-not (text))
                ;; A bottom-up flame graph's spacer may be there.
                (should-not (cl-some (lambda (overlay)
                                       (and (overlay-get overlay 'before-string)
                                            (not (memq overlay
                                                       eprof-flamegraph--spacers))))
                                     (overlays-in (point-min) (point-max))))))
          (set-default 'eprof-chart-markers t)
          (eprof-tests--kill-buffers))))))

(ert-deftest eprof-no-samples ()
  "A view without samples says what leaves them out."
  (save-window-excursion
    (dolist (view '(flamegraph stack-chart tree table))
      (let ((state (eprof-tests--timed-state)))
        (unwind-protect
            (with-current-buffer (eprof--show view state)
              (should-not (string-match-p "No samples" (buffer-string)))
              ;; FOO::A only runs in the other thread.
              (setf (eprof-state-thread state) 0)
              (eprof--push-transform '(focus-function 1))
              (should (string-match-p "No samples with:" (buffer-string)))
              (should (string-match-p "only thread idle: T " (buffer-string)))
              (should (string-match-p "Focus: FOO::A: DEL undoes it"
                                      (buffer-string)))
              (eprof--set-ranges '((20000 . 30000)))
              (should (string-match-p "only .* ms: l goes back"
                                      (buffer-string)))
              ;; In every view, the keys are those.
              (should (eq (key-binding "l") 'eprof-timeline-zoom-out))
              (should (eq (key-binding (kbd "DEL")) 'eprof-pop-transform))
              ;; Redrawing, as when its window changes, keeps it.
              (when (memq view '(flamegraph stack-chart))
                (eprof-flamegraph-redraw)
                (should (string-match-p "No samples with:"
                                        (buffer-string))))
              (eprof-pop-transform t)
              (eprof-timeline-zoom-out t)
              (should-not (string-match-p "No samples" (buffer-string))))
          (eprof-tests--kill-buffers))))))

(ert-deftest eprof-graph-overlays ()
  "Switching from a graph to other views leaves no overlays behind."
  (let ((state (eprof-tests--timed-state)))
    (save-window-excursion
      (unwind-protect
          (cl-flet ((count-overlays ()
                      (length (overlays-in (point-min) (point-max)))))
            (delete-other-windows)
            (setf (eprof-state-selection state) '(1 0))
            (dolist (view '(flamegraph stack-chart))
              (with-current-buffer (eprof--show view state)
                (let ((before (count-overlays)))
                  (should (> before 0))
                  (dolist (other '(tree table marker-chart))
                    (eprof--show other state)
                    (should-not (cl-some (lambda (overlay)
                                           (overlay-get overlay 'before-string))
                                         (overlays-in (point-min)
                                                      (point-max))))
                    (eprof--show view state)
                    (should (= (count-overlays) before)))))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-flamegraph-spacer-face ()
  "The blank space above a bottom-up graph has no frame's color."
  (require 'eprof-flamegraph)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local eprof-flamegraph-orientation 'bottom-up)
      (insert (propertize "frame" 'face '(:background "red")))
      (setq eprof-flamegraph--frame-positions (vector (point-min)))
      (cl-letf (((symbol-function 'display-graphic-p) #'always))
        (eprof-flamegraph--align-bottom (selected-window)))
      (let ((spacer (overlay-get (car eprof-flamegraph--spacers)
                                 'before-string)))
        (should (eq (get-text-property 0 'face spacer) 'default))
        (should (eq (plist-get (get-text-property 1 'face spacer) :inherit)
                    'default))))))

(ert-deftest eprof-firefox-markers ()
  "The Firefox Profiler gets markers, and no stacks during GC."
  (let* ((state (eprof--make-state (eprof-tests--marked-profile)
                                         nil))
         (object (eprof--firefox-profile state))
         (strings (cdr (assq 'stringArray (cdr (assq 'shared object)))))
         (threads (cdr (assq 'threads object))))
    (cl-flet ((names (thread)
                (let ((markers (cdr (assq 'markers (aref threads thread)))))
                  (mapcar (lambda (i) (aref strings i))
                          (cdr (assq 'name markers))))))
      (should (equal (names 0) '("phase" "FOO" "FOO" "GC")))
      (should (equal (names 1) '("GC" "BAR"))))
    (let* ((markers (cdr (assq 'markers (aref threads 1))))
           (samples (cdr (assq 'samples (aref threads 0)))))
      (should (equal (cdr (assq 'phase markers)) [1 2]))
      (should (equal (cdr (assq 'endTime markers)) [68.0 :null]))
      (should (equal (cdr (assq 'type (aref (cdr (assq 'data markers)) 0)))
                     "GC"))
      (should (equal (cdr (assq 'time samples))
                     [10.0 20.0 30.0 32.0 70.0 80.0 90.0 100.0]))
      (should (eq (aref (cdr (assq 'stack samples)) 3) :null))
      ;; The GC's CPU time is in the sample after it.
      (should (equal (cdr (assq 'threadCPUDelta samples))
                     [:null 10000 10000 2000 38000 10000 10000 10000])))))

;;; Backends and profiles from elsewhere

(cl-defstruct (eprof-tests--backend (:constructor eprof-tests--make-backend))
  "A backend that fetches a new copy of the small profile."
  (fetches 0) (buffers 0))

(cl-defmethod eprof-backend-fetch ((backend eprof-tests--backend) continuation)
  (cl-incf (eprof-tests--backend-fetches backend))
  (funcall continuation (eprof-tests--profile)))

(cl-defmethod eprof-backend-setup-buffer ((backend eprof-tests--backend))
  (cl-incf (eprof-tests--backend-buffers backend)))

(ert-deftest eprof-add-profile ()
  "Outside the views, view commands show the profile added last, and
fetch it again from its backend when asked to."
  (let ((eprof--last-state nil)
        (backend (eprof-tests--make-backend)))
    (save-window-excursion
      (unwind-protect
          (progn
            (with-temp-buffer
              (should-error (eprof-call-tree) :type 'user-error))
            (eprof-add-profile (eprof-tests--profile) :name "test"
                               :backend backend)
            (with-temp-buffer
              (eprof-function-list))
            (let ((buffer (get-buffer "*eprof: test*")))
              (should buffer)
              (with-current-buffer buffer
                (should (eq eprof--view 'table))
                (should (> (eprof-tests--backend-buffers backend) 0))
                (let ((old eprof--state))
                  (eprof-reload)
                  (should (= (eprof-tests--backend-fetches backend) 1))
                  ;; The same buffer shows the new profile.
                  (should-not (eq eprof--state old))
                  (should (eq (eprof--backend eprof--state) backend))
                  (should (eq eprof--view 'table))))
              (with-temp-buffer
                (eprof-call-tree t))
              (should (= (eprof-tests--backend-fetches backend) 2))
              (should (eq (buffer-local-value 'eprof--view buffer) 'tree))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-default-backend ()
  "Profiles without a backend show the sources saved with them, and
can't be fetched again or disassembled."
  (let* ((profile (eprof-tests--profile))
         (state (eprof--make-state profile nil))
         (backend (eprof--backend state))
         (file (make-temp-file "eprof" nil ".el" "(a)\n(b)\n  (c)\n")))
    (unwind-protect
        (progn
          (should (eprof-backend-p backend))
          (setf (eprof-profile-locations profile)
                (vector `(:file ,file :line 3 :column 2)
                        '(:file "/no/such/file" :line 1)
                        nil nil nil))
          (should (equal (eprof-backend-file-lines backend profile)
                         (vector (cons file 3) (cons "/no/such/file" 1)
                                 nil nil nil)))
          (save-window-excursion
            (eprof-backend-show-source backend profile 0)
            (should (equal (buffer-file-name) file))
            (should (= (line-number-at-pos) 3))
            (should (= (current-column) 2))
            (kill-buffer))
          (should-error (eprof-backend-show-source backend profile 1)
                        :type 'user-error)
          (should-error (eprof-backend-show-source backend profile 2)
                        :type 'user-error)
          (should-error (eprof-backend-disassemble backend profile 0)
                        :type 'user-error)
          (should-error (eprof--refetch state #'ignore) :type 'user-error)
          (should (string-match-p "did not record"
                                  (eprof--no-times-text state "The view"))))
      (delete-file file))))

(ert-deftest eprof-source-backends ()
  "Profiles loaded from files get the backend of their source."
  (let* ((eprof-source-backends
          (list (cons :test (lambda (_) (eprof-tests--make-backend)))))
         (profile (eprof-tests--marked-profile :source :test)))
    (should (eprof-tests--backend-p
             (eprof--backend (eprof--make-state profile nil))))))

(provide 'eprof-tests)

;;; eprof-tests.el ends here
