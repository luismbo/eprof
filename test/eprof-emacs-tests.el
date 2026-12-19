;;; eprof-emacs-tests.el --- Tests of eprof-emacs -*- lexical-binding: t; -*-

(require 'eprof-emacs)
(require 'eprof-emacs-demo)
(require 'eprof-tests)

(defun eprof-emacs-tests--log (&rest entries)
  "Return a profiler log with ENTRIES, of the form (COUNT . BACKTRACE)."
  (let ((log (make-hash-table :test 'equal)))
    (pcase-dolist (`(,count . ,backtrace) entries)
      (puthash (vconcat backtrace) count log))
    log))

(defun eprof-emacs-tests--stacks (log &optional type)
  "Return the (COUNT . NAMES) of LOG's samples, outermost function first."
  (let ((profile (eprof-parse-profile
                  (eprof-emacs--profile-data log (or type 'cpu)))))
    (mapcar (lambda (sample)
              (cons (aref sample 2)
                    (mapcar (lambda (f) (eprof--function-name profile f))
                            (aref sample 0))))
            (eprof-profile-samples profile))))

(ert-deftest eprof-emacs-join-backtraces ()
  "The frames missing from full backtraces come from others."
  (should (equal (eprof-emacs-tests--stacks
                  (eprof-emacs-tests--log
                   '(3 c b a nil)
                   '(2 e d c b)         ; b is called by a
                   '(1 g f e d)         ; through the one above
                   '(4 z y x w)         ; nobody calls w
                   '(5 q r s normal-top-level)))
                 '((3 "a" "b" "c")
                   (2 "a" "b" "c" "d" "e")
                   (1 "a" "b" "c" "d" "e" "f" "g")
                   (4 "…" "w" "x" "y" "z")
                   (5 "normal-top-level" "s" "r" "q"))))
  ;; The parent that agrees on the most frames is the best one.
  (should (equal (eprof-emacs-tests--stacks
                  (eprof-emacs-tests--log
                   '(1 x apply one nil)
                   '(1 y apply two nil)
                   '(1 v u y apply)))
                 '((1 "one" "apply" "x")
                   (1 "two" "apply" "y")
                   (1 "two" "apply" "y" "u" "v"))))
  ;; Recursion does not make it go around in circles.
  (should (equal (eprof-emacs-tests--stacks
                  (eprof-emacs-tests--log '(1 f f f f) '(1 f g f g)
                                          '(1 g f g f)))
                 (eprof-emacs-tests--stacks
                  (eprof-emacs-tests--log '(1 f f f f) '(1 f g f g)
                                          '(1 g f g f))))))

(ert-deftest eprof-emacs-kinds ()
  "Functions are told apart by kind and library."
  (should (equal (eprof-emacs--describe 'car) '("car" nil :foreign)))
  (should (equal (eprof-emacs--describe 'eprof-show)
                 '("eprof-show" "eprof" :elisp)))
  (should (equal (eprof-emacs--describe (intern "Automatic GC"))
                 '("Automatic GC" nil :gc)))
  (should (stringp (car (eprof-emacs--describe (lambda (x) x))))))

(ert-deftest eprof-emacs-memory ()
  "Memory profiles count bytes, in the views and for the Firefox Profiler."
  (let ((profiler-memory-log (eprof-emacs-tests--log
                              '(2500000 cons eprof-show nil)
                              '(500 eprof-show nil nil)))
        (profiler-cpu-log nil))
    (save-window-excursion
      (unwind-protect
          ;; The only one recorded.
          (with-current-buffer (eprof-profiler-report)
            (should (equal (buffer-name) "*eprof: emacs memory*"))
            (should (string-match-p "2\\.5 MB 100\\.0% +500 B .*eprof-show"
                                    (buffer-string)))
            (should (string-match-p "2\\.5 MB shown"
                                    (eprof--report eprof--state)))
            (when (featurep 'let-alist)
              (let-alist (aref (alist-get 'threads (eprof--firefox-profile
                                                    eprof--state))
                               0)
                (should (equal .samples.weightType "bytes"))
                (should (equal .samples.weight [2500000 500]))
                (should (= .samples.length 2)))))
        (eprof-tests--kill-buffers)))))

(ert-deftest eprof-emacs-running ()
  "The log of a running profiler, which is emptied when read, is read once."
  (let ((profiler-cpu-log nil) (profiler-memory-log nil)
        (current-prefix-arg nil) (reads 0))
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'profiler-cpu-running-p)
                     (lambda () t))
                    ((symbol-function 'profiler-cpu-log)
                     (lambda ()
                       (cl-incf reads)
                       (eprof-emacs-tests--log (list reads 'car nil)))))
            (call-interactively #'eprof-profiler-report)
            (should (= reads 1))
            (should (get-buffer "*eprof: emacs cpu*"))
            (with-current-buffer "*eprof: emacs cpu*"
              (eprof-reload)
              (should (= reads 2))
              (should-error (eprof-stack-chart) :type 'user-error)))
        (eprof-tests--kill-buffers)))
    (cl-letf (((symbol-function 'profiler-cpu-running-p) #'ignore)
              ((symbol-function 'profiler-memory-running-p) #'ignore))
      (setq profiler-cpu-log nil)
      (should-error (eprof-profiler-report) :type 'user-error))))

(ert-deftest eprof-emacs-files ()
  "Profiles that Emacs's profiler saved can be opened, and sources shown."
  (let ((file (make-temp-file "eprof" nil ".prof"))
        (saved (make-temp-file "eprof" nil ".sprof"))
        (diff (make-temp-file "eprof" nil ".prof")))
    (save-window-excursion
      (unwind-protect
          (let ((profile (profiler-make-profile
                          :type 'cpu
                          :log (eprof-emacs-tests--log
                                (list 2 'eprof-show (lambda (x) x) nil)))))
            (profiler-write-profile profile file)
            (eprof-find-file file)
            (should (eq (eprof-profile-source (eprof--profile)) :emacs))
            (should-error (eprof-reload) :type 'user-error)
            ;; Saved again by eprof, it is still Emacs's.
            (eprof-export saved)
            (eprof-find-file saved)
            (let ((backend (eprof--backend eprof--state))
                  (id (gethash "eprof-show"
                               (eprof-profile-names (eprof--profile)))))
              (should (eprof-emacs-backend-p backend))
              (should (string-match-p
                       "eprof\\.el"
                       (car (aref (eprof-backend-file-lines
                                   backend (eprof--profile))
                                  id))))
              (eprof-backend-show-source backend (eprof--profile) id)
              (should (looking-at-p "(cl-defun eprof-show ")))
            (setf (profiler-profile-diff-p profile) t)
            (profiler-write-profile profile diff)
            (should-error (eprof-find-file diff) :type 'user-error))
        (mapc #'delete-file (list file saved diff))
        (eprof-tests--kill-buffers)))))

;;; The demo

(ert-deftest eprof-emacs-demo-same-index ()
  "The slow and fast versions of the demo program agree."
  (with-temp-buffer
    (insert "\n(defun foo (bar)\n  (foo bar) (baz))\n\n\nbaz foo")
    (with-syntax-table emacs-lisp-mode-syntax-table
      (let ((index (eprof-emacs-demo-slow-index)))
        (should (string-match-p "^baz +2 uses, first on line 3$" index))
        (should (string-match-p "^foo +3 uses, first on line 2$" index))
        (should (equal index (eprof-emacs-demo-fast-index)))))))

(ert-deftest eprof-emacs-demo ()
  "The demo shows both versions, and leaves the profiler stopped."
  (skip-unless (fboundp 'profiler-cpu-start))
  (let ((profiler-cpu-log nil) (profiler-memory-log nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (eprof-emacs-demo)
            (should-not (profiler-cpu-running-p))
            (should-not (profiler-memory-running-p))
            (with-current-buffer "*eprof: emacs cpu*"
              (dolist (name '("eprof-emacs-demo-slow-index" "eprof-emacs-demo-fontify"))
                (should (gethash name (eprof-profile-names
                                       (eprof--profile))))))
            (should profiler-memory-log)
            ;; It does not disturb a profile being made.
            (profiler-memory-start)
            (should-error (eprof-emacs-demo) :type 'user-error)
            (should (profiler-memory-running-p)))
        (when (profiler-memory-running-p) (profiler-memory-stop))
        (eprof-tests--kill-buffers)))))

(provide 'eprof-emacs-tests)

;;; eprof-emacs-tests.el ends here
