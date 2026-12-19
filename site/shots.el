;;; shots.el --- The web page's images of eprof  -*- lexical-binding: t; -*-

;; Run by "make site".  Writes stills as PNG files, and the frames of each
;; animation in a directory with a list of them for ffmpeg.  They are of
;; the profile of `eprof-demo', so they only change if eprof does.

(require 'cl-lib)
(require 'eprof)
(require 'eprof-demo)

(defvar shots-directory (file-name-as-directory (getenv "SHOTS"))
  "Where to write the images.")

(defun shots-setup ()
  "Make the frame plain, and of the size of the images."
  (menu-bar-mode -1)
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (blink-cursor-mode -1)
  (setq ring-bell-function #'ignore
        echo-keystrokes 0
        frame-resize-pixelwise t)
  (set-face-attribute 'default nil :family "DejaVu Sans Mono" :height 190)
  (shots-size 100 29))

(defun shots-size (columns lines)
  "Make the frame of COLUMNS and LINES."
  (set-frame-size nil columns lines)
  (sit-for 0.5))

(defun shots-write (file &optional caption)
  "Write the frame to FILE, with CAPTION in the echo area."
  (let ((message-log-max nil))
    (message "%s" (or caption "")))
  (redisplay t)
  (sit-for 0.05)
  (redisplay t)
  (with-temp-file (expand-file-name file shots-directory)
    (set-buffer-multibyte nil)
    (insert (x-export-frames nil 'png))))

(defun shots-keys (keys)
  "Press KEYS, as `kbd' takes them."
  (execute-kbd-macro (kbd keys)))

(defun shots-start ()
  "Show the demo from the start, alone in the frame."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*eprof" (buffer-name buffer))
      (kill-buffer buffer)))
  (delete-other-windows)
  (switch-to-buffer "*scratch*")
  (eprof-demo)
  (let ((window (get-buffer-window "*eprof: demo*")))
    (dolist (other (window-list))
      (unless (or (eq other window)
                  (string-prefix-p "*eprof" (buffer-name
                                             (window-buffer other))))
        (delete-window other)))
    (select-window window)
    (goto-char (point-min))
    (shots-keys "C-a")))

;;; Animations

(defvar shots--animation nil
  "The name of the animation being made, and its (FILE . SECONDS), reversed.")

(defun shots-hold (seconds caption)
  "Add the frame to the animation for SECONDS, with CAPTION."
  (let ((file (format "%s/%03d.png" (car shots--animation)
                      (length (cdr shots--animation)))))
    ;; The views follow a selection when one pauses.  Without input, idle
    ;; timers started now don't run, so do what this one would.
    (when (and (> seconds 0.5) (timerp (bound-and-true-p eprof--strip-timer)))
      (eprof--strip-update-views (current-buffer)))
    (shots-write file caption)
    (push (cons (file-name-nondirectory file) seconds)
          (cdr shots--animation))))

(defun shots-press (keys seconds caption &optional times)
  "Press KEYS, and hold the result for SECONDS, with CAPTION.
Do it TIMES times."
  (dotimes (_ (or times 1))
    (shots-keys keys)
    (shots-hold seconds caption)))

(defmacro shots-animation (name &rest body)
  "Make the animation NAME from what BODY shows."
  (declare (indent 1))
  `(progn
     (make-directory (expand-file-name ,name shots-directory) t)
     (setq shots--animation (list ,name))
     (shots-start)
     ,@body
     (with-temp-file (expand-file-name (concat ,name "/frames.txt")
                                       shots-directory)
       (cl-loop for ((file . seconds) . more) on (reverse
                                                  (cdr shots--animation))
                do (insert (format "file '%s'\nduration %s\n" file seconds))
                ;; ffmpeg ignores the duration of the last one.
                unless more do (insert (format "file '%s'\n" file))))))

;;; What to show

(defun shots-all ()
  "Make every image."
  (shots-setup)
  (shots-start)
  (shots-keys "4")
  (shots-write "stack-chart.png")
  (shots-animation "timeline"
    (shots-hold 1.8 "The call tree of the main thread, for the whole recording")
    (shots-keys "o")
    (goto-char (point-min))
    (shots-press "C-f" 0.03 "o  go to the timeline, and move" 36)
    (shots-keys "C-SPC")
    (dotimes (_ 3)
      (shots-press "C-f" 0.06 "C-SPC  select a range: the tree follows" 6)
      (shots-hold 1 "C-SPC  select a range: the tree follows"))
    (shots-press "RET" 1.8 "RET  zoom into it")
    (shots-press "4" 2.4 "4  stack chart")
    (shots-press "2" 2.4 "2  flame graph"))
  ;; The page shows these at half the size.
  (shots-size 72 22)
  (shots-start)
  ;; `eprof-demo' turns the timeline on.
  (setq eprof-show-timeline nil)
  (let ((timeline (get-buffer-window "*eprof: demo · timeline*")))
    (when timeline (delete-window timeline)))
  (setq-default cursor-type nil)
  (shots-write "call-tree.png")
  (shots-keys "2")
  (shots-write "flame-graph.png")
  (shots-keys "7")
  (shots-write "markers.png")
  (shots-keys "3")
  (goto-char (point-min))
  (search-forward "SPROF-DEMO::HASH-STUFF")
  (shots-keys "C-a S")
  (shots-write "functions.png"))

(condition-case err
    (progn (shots-all) (kill-emacs 0))
  (error (princ (format "shots.el: %S\n" err) #'external-debugging-output)
         (kill-emacs 1)))
