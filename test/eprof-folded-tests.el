;;; eprof-folded-tests.el --- Tests of eprof-folded -*- lexical-binding: t; -*-

(require 'eprof-folded)
(require 'eprof-tests)

(defun eprof-folded-tests--read (text &optional file)
  "Return the profile in TEXT, the contents of FILE, or nil."
  (with-temp-buffer
    (insert text)
    (eprof-folded-read-file (or file "perf.txt"))))

(defun eprof-folded-tests--stacks (profile)
  "Return the (COUNT . NAMES) of PROFILE's samples."
  (mapcar (lambda (sample)
            (cons (aref sample 2)
                  (mapcar (lambda (f) (eprof--function-name profile f))
                          (aref sample 0))))
          (eprof-profile-samples profile)))

(ert-deftest eprof-folded-stacks ()
  "Stacks and counts are read, whatever the line endings and spaces."
  (should (equal (eprof-folded-tests--stacks
                  (eprof-folded-tests--read
                   "# a comment 3\nmain;a b;c(int, char) 3\r\n\nmain 2.0
main;a b;c(int, char)\t4\nmain;;x 1\nmain;zero 0"))
                 '((7 "main" "a b" "c(int, char)") (2 "main")
                   (1 "main" "x")))))

(ert-deftest eprof-folded-detection ()
  "Other files are left for other readers, unless their name says folded."
  (dolist (text '("" "hello 3\nworld 4" "a;b 3\nsomething else"
                  ";; a;b 3\n(:format 2)" "[profiler-profile 1]"))
    (should-not (eprof-folded-tests--read text)))
  (should (equal (eprof-folded-tests--stacks
                  (eprof-folded-tests--read "main 3\njunk" "x.folded.gz"))
                 '((3 "main"))))
  (should-error (eprof-folded-tests--read "junk" "x.collapsed")
                :type 'user-error)
  ;; The output of difffolded.pl.
  (should-error (eprof-folded-tests--read "a;b 3 4\na;c 0 1")
                :type 'user-error)
  ;; A name that ends in a number is no comparison.
  (should (eprof-folded-tests--read "a;b 3 4\na;c 1")))

(ert-deftest eprof-folded-frames ()
  "What tools add to the names of frames is understood."
  (pcase-dolist (`(,frame . ,expected)
                 '(("vfs_read_[k]" "vfs_read_[k]" "kernel" :foreign)
                   ("small_[i]" "small" nil :code)
                   ("[unknown]" "[unknown]" nil :unknown)
                   ("[libc.so.6]" "[libc.so.6]" "libc.so.6" :unknown)
                   ("libc.so.1`read" "libc.so.1`read" "libc.so.1" :code)
                   ("std::map<int, (anonymous)>::at"
                    "std::map<int, (anonymous)>::at" nil :code)
                   ("load (a/b.py:12)" "load (a/b.py)" "a/b.py" :code
                    "a/b.py" 12)
                   ("block in run - /x/y.rb:7" "block in run - /x/y.rb"
                    "/x/y.rb" :code "/x/y.rb" 7)))
    (should (equal (eprof-folded--frame frame) expected))))

(ert-deftest eprof-folded-files ()
  "Files open in the views, with sources, and what eprof saves as well."
  (let* ((directory (make-temp-file "eprof" t))
         (default-directory (file-name-as-directory directory))
         (file (expand-file-name "py.txt"))
         (again (expand-file-name "again.folded")))
    (save-window-excursion
      (unwind-protect
          (progn
            (write-region "import x\n\ndef f():\n  pass\n" nil "a.py")
            (write-region "f (a.py:4);g (b.py:1) 2\nf (a.py:3) 5\n" nil file)
            (eprof-find-file file)
            (let* ((profile (eprof--profile))
                   (backend (eprof--backend eprof--state)))
              (should (string-match-p "Mode: SAMPLES, interval unknown, 7 samples"
                                      (eprof--report eprof--state)))
              (should (equal (eprof-folded-tests--stacks profile)
                             '((2 "f (a.py)" "g (b.py)") (5 "f (a.py)"))))
              (eprof-export again)
              (eprof-backend-show-source
               backend profile (gethash "f (a.py)"
                                        (eprof-profile-names profile)))
              (should (looking-at-p "def f"))
              (should-error (eprof-backend-show-source
                             backend profile
                             (gethash "g (b.py)"
                                      (eprof-profile-names profile)))
                            :type 'user-error))
            (eprof-find-file again)
            (should (equal (mapcar #'car (eprof-folded-tests--stacks
                                          (eprof--profile)))
                           '(2 5))))
        (let ((buffer (find-buffer-visiting (expand-file-name "a.py"))))
          (when buffer (kill-buffer buffer)))
        (delete-directory directory t)
        (eprof-tests--kill-buffers)))))

(provide 'eprof-folded-tests)

;;; eprof-folded-tests.el ends here
