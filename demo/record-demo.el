;;; record-demo.el --- Save the demo's profile as eprof-demo.eprof  -*- lexical-binding: t; -*-

;; Run by "make demo", after record-demo.lisp.  It reads the profile that
;; it wrote, in the file in the environment variable PROFILE, and saves it
;; as the .eprof file in OUT, as `eprof-export' would.

;;; Code:

(require 'eprof)
(require 'eprof-file)

(let* ((data (with-temp-buffer
               (insert-file-contents (getenv "PROFILE"))
               (read (current-buffer))))
       (profile (eprof-parse-profile data))
       (state (eprof--make-state profile nil)))
  (with-temp-file (getenv "OUT")
    (eprof-file-insert state)))

;;; record-demo.el ends here
