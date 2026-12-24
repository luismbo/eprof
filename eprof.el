;;; eprof.el --- Views of statistical profiles -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Luís Oliveira

;; Author: Luís Oliveira
;; Version: 0.1
;; Package-Requires: ((emacs "27.1") (compat "30.1"))
;; Keywords: tools, lisp
;; URL: https://github.com/luismbo/eprof

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Views of statistical profiles, modeled on the Firefox Profiler and
;; speedscope: a call tree, a flame graph, a function list with the
;; callers and callees of a function, a stack chart, a timeline of each
;; thread's CPU usage, and charts and tables of markers, such as garbage
;; collections.  Transforms (focus, merge, drop, collapse), filters,
;; searches and time ranges apply to every view at once.
;;
;; Profiles come from elsewhere: from a Lisp, through SLIME's
;; slime-sprof contrib, from Emacs's native profiler (see
;; `eprof-profiler-report'), or from files.  A program that makes
;; profiles calls `eprof-show' with one, made by `eprof-parse-profile'
;; from a plist, and a backend (see `eprof-backend') that knows how to
;; show the sources of its functions, fetch it again, and so on.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'compat)
(require 'hl-line)
(require 'subr-x)

;;;; Overview
;;;
;;; These views are modeled on the Firefox Profiler (call tree, flame
;;; graph, call tree transforms and the stack filter) and on
;;; speedscope's sandwich view (function list).  They work from every
;;; sampled stack, which the profile holds (see `eprof-parse-profile').
;;; Trees, transforms and filters are computed as needed, by
;;; eprof-profile.el.  Exports are in eprof-export.el.
;;;
;;; The data flow is:
;;;
;;;   samples --(thread, hidden frames, transforms, filter)--> stacks
;;;     --> call tree (top-down or inverted), flame graph, or
;;;         function table plus callers and callees of one function
;;;
;;; Each profile is shown in one buffer, whose view changes in place,
;;; plus the callers and callees of a function, on demand.  Those buffers
;;; share the profile's state (`eprof--state'): a transform pushed
;;; in one is reflected in the others, as in the Firefox Profiler.
;;; Profiles loaded from files have buffers of their own.
;;;
;;; Flame graphs and stack charts are drawn by eprof-flamegraph.el,
;;; a copy of emacs-flamegraph's flamegraph.el with its definitions
;;; renamed.
;;;
;;; TODO: Use the flamegraph package from NonGNU ELPA instead of the
;;; copy, once it has the extension API this file needs (proposed to
;;; emacs-flamegraph): `flamegraph-show', with its :orientation,
;;; :sort, :color-function, :describe-function and :find-source-function
;;; arguments, and `flamegraph-node-at-point'.  That means renaming
;;; `eprof-flamegraph-' back to `flamegraph-' here, and changing
;;; the `require' of it.

(require 'eprof-flamegraph)
(require 'eprof-profile)

(defgroup eprof nil
  "Views of statistical profiles."
  :prefix "eprof-"
  :group 'tools)

(defcustom eprof-breadcrumb-name-width 30
  "Longest function name in a breadcrumb.
Longer names are shortened by eliding their middle."
  :type 'integer
  :group 'eprof)

(defun eprof--set-and-refresh (symbol value)
  "Set SYMBOL to VALUE and redisplay the profile views.
This is the :set function of the options that change how they look."
  (set-default symbol value)
  (when (fboundp 'eprof--refresh-all)
    (eprof--refresh-all t)))

(defcustom eprof-downcase-names nil
  "Whether to show the names of Lisp functions in lower case.
This is for profiles of Common Lisp, whose names are in upper case: see
`eprof-profile-case-folded'.  Symbols between bars and strings in names
keep their case, unless the string is all in upper case, as do the names
of foreign functions."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-flame-graph-orientation 'bottom-up
  "How the flame graph is drawn.
`bottom-up' puts the outermost frame on the bottom row, as classic flame
graphs do; `top-down' puts it on the top row, as the Firefox Profiler
does (an icicle graph).  In the function list, callers always grow
upward and callees downward from the selected function."
  :type '(choice (const :tag "Bottom-up (flames)" bottom-up)
                 (const :tag "Top-down (icicle)" top-down))
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-highlight-line t
  "Whether to highlight the line at point in call trees and the function
table, to make it easier to read the numbers of a deeply nested node."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-stripes t
  "Whether to draw every other line of call trees and the function table
with a different background, from face `eprof-stripe-face'.
If that face has no background, and the terminal does not tell Emacs
its colors, there are stripes only if `frame-background-mode' is set
or the terminal says whether its background is dark."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defcustom eprof-search-reveal-limit 500
  "How many matching call tree nodes a search expands the tree to reveal."
  :type 'integer
  :group 'eprof)

(defcustom eprof-show-timeline nil
  "Whether to show a timeline of each thread's CPU usage above the views.
\\<eprof-view-common-map>\\[eprof-timeline] in a view toggles it.
It needs a profile whose samples' times were recorded: see
`eprof-stack-chart'."
  :type 'boolean
  :group 'eprof)

(defcustom eprof-full-frame nil
  "Whether a profile takes up the whole frame when it is opened.
\\<eprof-view-common-map>\\[eprof-toggle-full-frame] in a view turns this on or off for that profile.
\\[eprof-quit] brings the other windows back."
  :type 'boolean
  :group 'eprof)

(defcustom eprof-timeline-max-threads 6
  "The most threads that the timeline shows at once.
It scrolls if there are more."
  :type 'integer
  :group 'eprof)

(defcustom eprof-firefox-profiler-url "https://profiler.firefox.com"
  "Where `eprof-firefox-profiler' finds the Firefox Profiler.
The profiler runs in the browser: it reads the profile from Emacs, and
sends it nowhere unless told to upload it."
  :type 'string
  :group 'eprof)

(defcustom eprof-speedscope-url "https://www.speedscope.app"
  "Where `eprof-speedscope' finds speedscope.
It runs in the browser: it reads the profile from Emacs, and sends it
nowhere."
  :type 'string
  :group 'eprof)

(defface eprof-timeline-face
  '((((background dark)) :foreground "#d7af00")
    (t :foreground "#b58900"))
  "Face for CPU usage in the timeline."
  :group 'eprof)

(defface eprof-gc-face
  '((((background dark)) :background "#7a3b1e")
    (t :background "#ffc9a3"))
  "Face for garbage collections, in the timeline and the marker views."
  :group 'eprof)

(defface eprof-counter-face
  '((((background dark)) :foreground "#6c9ef8")
    (t :foreground "#268bd2"))
  "Face for counters in the timeline, such as memory, without a color."
  :group 'eprof)

(defface eprof-timeline-absent
  '((((background dark)) :background "#333333")
    (t :background "#e4e4e4"))
  "Face for the time when a thread did not exist, in the timeline."
  :group 'eprof)

(defface eprof-timeline-selection
  '((((background dark)) :background "#2f4f7f")
    (t :background "#b4d5fe"))
  "Face for the time range selected in the timeline.
The header lines of the views have it too, when they show only a range."
  :group 'eprof)

(defface eprof-selection-face
  '((t :background "black" :foreground "white" :weight bold))
  "Face for the selected frame of a flame graph.
The views share the selected call node: see `eprof--select'."
  :group 'eprof)

(defface eprof-spot-face
  '((t :background "#1a56c4" :foreground "white" :weight bold))
  "Face for the frames of a flame graph that were running at the time at
point in the timeline."
  :group 'eprof)

(defface eprof-number-face
  '((t :inherit shadow))
  "Face for sample counts and percentages."
  :group 'eprof)

(defface eprof-foreign-face
  '((t :inherit font-lock-constant-face))
  "Face for foreign and assembly functions."
  :group 'eprof)

(defface eprof-group-face
  '((t :inherit font-lock-type-face))
  "Face for collapsed packages and other groups."
  :group 'eprof)

(defface eprof-match-face
  '((t :inherit match))
  "Face for functions that match the current search."
  :group 'eprof)

(defface eprof-selected-face
  '((t :inherit highlight))
  "Face for the function whose callers and callees are shown."
  :group 'eprof)

(defface eprof-stripe-face
  '((t))
  "Face for every other line, when `eprof-stripes' is on.
If it has no background, which is the default, the background is the
default face's, a little closer to its foreground, which suits light and
dark themes alike."
  :group 'eprof)

(defface eprof-column-title-face
  '((t :inherit bold))
  "Face for column titles."
  :group 'eprof)

(eval-when-compile (require 'profiler))
(declare-function profiler-make-calltree "profiler")
(defvar eprof-flamegraph-mode-map)
(defvar eprof-flamegraph-orientation)

;;;;; Backends
;;;
;;; A backend knows where a profile came from: it can fetch the profile
;;; again, show the sources of its functions and disassemble them.  The
;;; generic functions below have methods for each kind of backend, and
;;; default ones that do what they can without one.  Profiles loaded from
;;; files get the backend that `eprof-source-backends' makes for
;;; their source, if any, or a plain `eprof-backend'.

(cl-defstruct (eprof-backend
               (:constructor eprof-make-backend)
               (:copier nil))
  "Where a profile came from.
This type can only show source locations of the form (:file FILE :line
LINE :column COLUMN) saved with the profile.  Programs that make profiles
define types of their own, which may include it, with methods for some
of the generic functions `eprof-backend-fetch',
`eprof-backend-show-source', `eprof-backend-disassemble',
`eprof-backend-setup-buffer', `eprof-backend-locations',
`eprof-backend-file-lines' and `eprof-backend-help'.  The default
methods work for any type.")

(autoload 'eprof-chrome-read-file "eprof-chrome")
(autoload 'eprof-demo "eprof-demo" nil t)
(autoload 'eprof-emacs-demo "eprof-emacs-demo" nil t)
(autoload 'eprof-emacs-file-backend "eprof-emacs")
(autoload 'eprof-emacs-read-file "eprof-emacs")
(autoload 'eprof-export "eprof-export" nil t)
(autoload 'eprof-file-insert "eprof-file")
(autoload 'eprof-file-read-file "eprof-file")
(autoload 'eprof-firefox-read-file "eprof-firefox")
(autoload 'eprof-firefox-profiler "eprof-export" nil t)
(autoload 'eprof-folded-read-file "eprof-folded")
(autoload 'eprof-perf-read-file "eprof-perf")
(autoload 'eprof-speedscope "eprof-export" nil t)
(autoload 'eprof-speedscope-read-file "eprof-speedscope")
(autoload 'eprof-profiler-report "eprof-emacs" nil t)

(defvar eprof-source-backends '((:emacs . eprof-emacs-file-backend))
  "Alist of (SOURCE . FUNCTION), to find the backends of saved profiles.
SOURCE is the keyword in a profile's source slot, and FUNCTION is called
with a profile loaded from a file to return its backend.")

(defun eprof--backend (state)
  "Return the backend of STATE's profile, making it if needed."
  (or (eprof-state-backend state)
      (setf (eprof-state-backend state)
            (let* ((profile (eprof-state-profile state))
                   (entry (assq (eprof-profile-source profile)
                                eprof-source-backends)))
              (if entry
                  (funcall (cdr entry) profile)
                (eprof-make-backend))))))

(cl-defgeneric eprof-backend-fetch (backend continuation)
  "Fetch BACKEND's profile again, and call CONTINUATION with the new one.
CONTINUATION takes a profile, made by `eprof-parse-profile'.
The default method signals that it can't be done."
  (ignore backend continuation)
  (user-error "This profile can't be fetched again"))

(cl-defgeneric eprof-backend-show-source (backend profile id)
  "Show the source of function ID of PROFILE, which came from BACKEND.
The default method shows the location saved with PROFILE, if it is of
the form (:file FILE :line LINE :column COLUMN), with LINE and COLUMN
optional."
  (ignore backend)
  (let* ((locations (eprof-profile-locations profile))
         (location (and locations (< id (length locations))
                        (aref locations id)))
         (file (and (eq (car-safe location) :file) (cadr location))))
    (cond ((null file)
           (user-error "No source location is known for this function"))
          ((not (file-exists-p file))
           (user-error "Source file not found: %s" file))
          (t
           (let ((line (plist-get location :line))
                 (column (plist-get location :column)))
             (pop-to-buffer (find-file-noselect file))
             (when line
               (goto-char (point-min))
               (forward-line (1- line))
               (when column (move-to-column column))))))))

(cl-defgeneric eprof-backend-disassemble (backend profile id)
  "Show the disassembly of function ID of PROFILE, from BACKEND.
The default method signals that it can't be done."
  (ignore backend profile id)
  (user-error "Disassembly is not available for this profile"))

(cl-defgeneric eprof-backend-setup-buffer (backend)
  "Prepare the current buffer, a view of a profile from BACKEND.
The default method does nothing."
  (ignore backend)
  nil)

(cl-defgeneric eprof-backend-locations (backend profile)
  "Return the source locations of PROFILE's functions, or nil.
They are fetched from BACKEND, to be saved with exports of PROFILE, if
it has none: see `eprof-profile-locations'.  The default method
returns nil."
  (ignore backend profile)
  nil)

(cl-defgeneric eprof-backend-file-lines (backend profile)
  "Return the (FILE . LINE) of the source of each of PROFILE's functions.
The result is a vector indexed by function id, or nil.  FILE and LINE
are nil if unknown, and LINE is only known for files on this machine.
The default method uses the locations saved with PROFILE of the form
\(:file FILE :line LINE)."
  (ignore backend)
  (let ((locations (eprof-profile-locations profile)))
    (and locations
         (vconcat (mapcar (lambda (location)
                            (and (eq (car-safe location) :file)
                                 (cons (cadr location)
                                       (plist-get location :line))))
                          locations)))))

(cl-defgeneric eprof-backend-help (backend topic)
  "Return text that explains TOPIC for profiles from BACKEND, or nil.
TOPIC is `no-times', when the profile has no sample times, `no-markers',
when its profiler can't record markers, or `markers', when it recorded
none.  The text says how to get them.  The default method returns nil,
for a generic explanation."
  (ignore backend topic)
  nil)

(defun eprof--no-times-text (state view)
  "Say why VIEW, a string, can't show STATE's profile, as it has no times."
  (let ((help (eprof-backend-help (eprof--backend state) 'no-times)))
    (concat view " needs to know when samples were taken, which this \
profiler did not record"
            (if help (concat ".  " help) ""))))

(defun eprof--setup-buffer (state)
  "Prepare the current buffer to show STATE's profile."
  (eprof-backend-setup-buffer (eprof--backend state)))

(defun eprof--fetch-locations (state)
  "Fetch the source locations of STATE's profile, unless they are known,
so that exports keep them."
  (let ((profile (eprof-state-profile state)))
    (unless (eprof-profile-locations profile)
      (condition-case err
          (let ((locations (eprof-backend-locations
                            (eprof--backend state) profile)))
            (when locations
              (setf (eprof-profile-locations profile)
                    (vconcat locations))))
        (error
         (message "Saving the profile without source locations: %s"
                  (error-message-string err)))))))

(defvar eprof--last-state nil
  "The state of the profile shown last.
The view commands show it when called from outside the profile views.")

(defun eprof--current-state ()
  "Return the state of the current buffer's profile, or else the last one's."
  (or (and eprof--view eprof--state)
      eprof--last-state
      (user-error "No profile: open one with \\[eprof-find-file]")))

(defun eprof--refetch (state continuation)
  "Fetch STATE's profile again, and call CONTINUATION with a new state.
The new state has STATE's name and backend, so its buffers are STATE's,
and nothing else of it."
  (let ((backend (eprof--backend state)))
    (eprof-backend-fetch
     backend
     (lambda (profile)
       (let ((new (eprof--make-state profile backend)))
         (setf (eprof-state-name new) (eprof-state-name state))
         (funcall continuation new))))))

(defun eprof--call-with-profile (reload continuation)
  "Call CONTINUATION with the state of a profile.
Use the current buffer's, or from outside a profile view, the profile
shown last; fetch it again first if RELOAD."
  (let ((state (eprof--current-state)))
    (if reload
        (eprof--refetch state continuation)
      (funcall continuation state))))

;;;;; Profile buffers
;;;
;;; A profile is shown in one buffer, whose view (call tree, function
;;; table, flame graph or stack chart) changes in place, as tabs would.
;;; Beside the function table, two more buffers show the callers and
;;; callees of a function when asked to; showing a view again kills them.
;;; One more buffer, above the others, shows the timeline.

(defun eprof--buffer-name (state &optional part)
  "Return the name of STATE's main buffer, or of its PART buffer.
PART is `callers', `callees' or `timeline'."
  (if part
      (format "*eprof: %s · %s*" (eprof-state-name state) part)
    (format "*eprof: %s*" (eprof-state-name state))))

(defun eprof--part-buffer (state &optional part)
  "Return STATE's main buffer, or its PART buffer, or nil if it has none.
PART is as for `eprof--buffer-name'."
  (get-buffer (eprof--buffer-name state part)))

(defun eprof--part-window (state &optional part all-frames)
  "Return a window that shows STATE's main buffer, or its PART buffer, or nil.
PART is as for `eprof--buffer-name', and ALL-FRAMES as for
`get-buffer-window'."
  (get-buffer-window (eprof--buffer-name state part) all-frames))

(defun eprof--unique-name (name)
  "Return NAME, or NAME<N>, so that no profile buffer has that name."
  (let ((unique name) (n 1))
    (while (get-buffer (format "*eprof: %s*" unique))
      (setq n (1+ n)
            unique (format "%s<%d>" name n)))
    unique))

(defun eprof--buffers (&optional state)
  "Return the live profile view buffers, only STATE's if given."
  (cl-loop for buffer in (buffer-list)
           when (and (buffer-local-value 'eprof--view buffer)
                     (or (null state)
                         (eq (buffer-local-value 'eprof--state buffer)
                             state)))
           collect buffer))

(defun eprof--state-buffer (state &optional part)
  "Return STATE's main buffer, or its PART buffer, creating it if needed.
A buffer of the same name that showed another profile, such as the one
fetched last time from the same program, now shows STATE, from scratch."
  (let* ((buffer (get-buffer-create (eprof--buffer-name state part)))
         (old (buffer-local-value 'eprof--state buffer)))
    (with-current-buffer buffer
      (unless (eq old state)
        (when (and old (null part))
          (eprof--strip-delete old)
          (eprof--kill-sides old))
        ;; Forget the old profile's tree, zoom and so on.
        (unless (eq major-mode 'fundamental-mode)
          (let ((inhibit-read-only t))
            (fundamental-mode)
            (erase-buffer)))
        (setq eprof--state state))
      (eprof--setup-buffer state))
    buffer))

(defun eprof--kill-side (buffer)
  "Kill BUFFER, a function's callers or callees, and its windows."
  (dolist (window (get-buffer-window-list buffer nil t))
    (unless (one-window-p nil (window-frame window))
      (delete-window window)))
  (kill-buffer buffer))

(defun eprof--kill-sides (state)
  "Kill STATE's buffers of callers and callees, if any, and their windows."
  (dolist (part '(callers callees))
    (let ((side (eprof--part-buffer state part)))
      (when side (eprof--kill-side side)))))

(defvar eprof--expanded)
(defvar eprof--tree-target)
(defvar eprof--chart-layout)
(defvar eprof--strip-columns)
(defvar eprof--strip-label-width)

(defun eprof--set-view (view)
  "Make the current buffer show VIEW, changing its major mode if needed.
VIEW is one of `tree', `table', `flamegraph', `stack-chart',
`marker-chart' or `marker-table', or for the buffers beside the table,
`callers' or `callees'.  The call tree's expanded nodes and point are
kept in the state while other views are shown, and restored unless
transforms changed in between."
  (let ((state (eprof--state)))
    (when (and (eq eprof--view 'tree) (not (eq view 'tree))
               eprof--expanded)
      (setf (eprof-state-tree state)
            (list (eprof-state-transforms state)
                  (eprof-state-inverted state)
                  (copy-hash-table eprof--expanded)
                  (eprof--tree-key-at-point))))
    (when (and (not (eq view 'stack-chart)) eprof--chart-layout)
      (eprof--chart-set-layout nil))
    (eprof--chart-delete-markers)
    (pcase view
      ((or `tree `callers `callees)
       (unless (and (derived-mode-p 'eprof-tree-mode)
                    (eq eprof--view view))
         (eprof-tree-mode)
         (when (eq view 'tree)
           (let ((saved (eprof-state-tree state)))
             (when (and saved
                        (eq (nth 0 saved) (eprof-state-transforms state))
                        (eq (nth 1 saved) (eprof-state-inverted state)))
               (setq eprof--expanded (nth 2 saved)
                     eprof--tree-target (nth 3 saved))))
           ;; Show the node selected in the other views.
           (when (and (eprof-state-selection state)
                      (not (eprof-state-inverted state)))
             (setq eprof--tree-target (eprof-state-selection state))))))
      (`table
       (unless (derived-mode-p 'eprof-table-mode)
         (eprof-table-mode)))
      (`marker-chart
       (unless (derived-mode-p 'eprof-marker-chart-mode)
         (eprof-marker-chart-mode)))
      (`marker-table
       (unless (derived-mode-p 'eprof-marker-table-mode)
         (eprof-marker-table-mode)))
      ;; `eprof--flamegraph-refresh' sets the mode of graphs.
      (_ (when (derived-mode-p 'eprof-view-mode)
           (let ((inhibit-read-only t))
             (fundamental-mode)
             (erase-buffer)))))
    (setq eprof--view view)
    (eprof--setup-buffer state)))

(defun eprof--show (view state)
  "Show STATE's profile in VIEW, in its main buffer, and return the buffer.
From one of STATE's buffers, use the window of the main buffer, after
removing the buffers of callers and callees; from elsewhere, pop to
the main buffer.  The first time, tell how to fill the frame with it."
  (let* ((old (eprof--part-buffer state))
         (new (not (and old (eq (buffer-local-value 'eprof--state old)
                                state))))
         (buffer (eprof--state-buffer state))
         (here (and eprof--view (eq eprof--state state)))
         (window (get-buffer-window buffer))
         (layout (eprof--window-layout state)))
    (dolist (part '(callers callees))
      (let ((side (eprof--part-buffer state part)))
        (when side
          (when (and here (eq (window-buffer) side) window)
            (select-window window))
          (when (and here (eq (window-buffer) side))
            (switch-to-buffer buffer))
          (eprof--kill-side side))))
    (if here
        (switch-to-buffer buffer)
      (pop-to-buffer buffer)
      (when (and eprof-full-frame
                 (not (eprof--full-frame-p state)))
        (eprof--fill-frame state layout)))
    (eprof--with-less-gc
      (with-current-buffer buffer
        (eprof--set-view view)
        (eprof--refresh))
      (eprof--strip-show state))
    (setq eprof--last-state state)
    (when (and new (eprof--other-windows state))
      (message "%s" (substitute-command-keys "\
\\<eprof-view-common-map>\\[eprof-toggle-full-frame] gives the profile the \
whole frame, \\[eprof-menu] shows the other commands")))
    buffer))

(cl-defun eprof-add-profile (profile &key name backend)
  "Make PROFILE the one that the view commands show from elsewhere.
PROFILE is made by `eprof-parse-profile'.  NAME names its buffers: if a
profile already has them, PROFILE replaces it there; if nil, a new name
is made.  BACKEND is where PROFILE came from, an object for which the
`eprof-backend-' generic functions have methods, or nil to make one
from PROFILE's source.  Call a view command, such as `eprof-call-tree',
from outside the profile views to show PROFILE."
  (let ((state (eprof--make-state profile backend)))
    (setf (eprof-state-name state) (or name (eprof--unique-name "profile")))
    (setq eprof--last-state state)
    nil))

(cl-defun eprof-show (profile &key name backend)
  "Show PROFILE in the call tree, and return its buffer.
NAME and BACKEND are as for `eprof-add-profile'."
  (eprof-add-profile profile :name name :backend backend)
  (eprof--show 'tree eprof--last-state))

;;;;; Tables of commands
;;;
;;; The keymaps, the transient menus, the menu bar and the menu of views in
;;; the header line are all made from these tables.  Each entry is (KEY
;;; COMMAND TEXT . PROPERTIES), where TEXT describes the command in the
;;; transient menus.  The properties are:
;;;
;;;   :menu-text  the text in the menu bar, if not just TEXT capitalized
;;;   :selected   for options, a form that says whether it is on
;;;   :views      for views, the values of `eprof--view' it stands for
;;;   :timed      for views, whether it needs the times of samples

(defconst eprof--views
  '(("1" eprof-call-tree "call tree" :views (tree))
    ("2" eprof-flame-graph "flame graph" :views (flamegraph))
    ("3" eprof-function-list "function list" :views (table callers callees))
    ("4" eprof-stack-chart "stack chart" :views (stack-chart) :timed t)
    ("5" eprof-marker-chart "marker chart" :views (marker-chart))
    ("6" eprof-marker-table "marker table" :views (marker-table)))
  "The views.")

(defconst eprof--focus-transforms
  '(("f" eprof-focus-function "focus function"
     :menu-text "Focus on function")
    ("F" eprof-focus-subtree "focus call node"
     :menu-text "Focus on call node")
    ("m" eprof-merge-function "merge function")
    ("M" eprof-merge-call-node "merge call node"))
  "The transforms that focus on functions or merge them.
Their keys are the Firefox Profiler's, as in `eprof--drop-transforms'.")

(defconst eprof--drop-transforms
  '(("d" eprof-drop-function "drop samples with function")
    ("c" eprof-collapse-function-subtree "collapse subtree"
     :menu-text "Collapse function's subtree")
    ("r" eprof-collapse-recursion "collapse recursion")
    ("R" eprof-collapse-direct-recursion "collapse direct recursion")
    ("C" eprof-collapse-group "collapse group"))
  "The transforms that drop samples or collapse functions.")

(defconst eprof--transforms
  (append eprof--focus-transforms eprof--drop-transforms)
  "The transforms of the function or call node at point.")

(defconst eprof--function-commands
  '(("=" eprof-describe-function "describe" :menu-text "Describe function")
    ("S" eprof-callers-and-callees "callers and callees")
    ("v" eprof-view-source "source")
    ("D" eprof-disassemble "disassemble")
    ("w" eprof-copy-function-name "copy name"))
  "The other commands about the function at point.")

(defconst eprof--exports
  '(("e" eprof-export "to a file...")
    ("f" eprof-firefox-profiler "open in Firefox Profiler")
    ("s" eprof-speedscope "open in speedscope"))
  "The ways to export a profile.")

(defconst eprof--full-frame-option
  '("z" eprof-toggle-full-frame "full frame"
    :selected (and eprof--state (eprof--full-frame-p eprof--state)))
  "The option to show a profile in the full frame.")

(defconst eprof--display-options
  '(("|" eprof-toggle-callers-callees-graphs
     "callers and callees as flame graphs"
     :selected (eprof--side-graphs-p))
    ("e" eprof-toggle-chart-markers "markers above the stack chart"
     :selected eprof-chart-markers)
    ("i" eprof-flame-graph-toggle-orientation "flame graph bottom-up"
     :selected (eq eprof-flame-graph-orientation 'bottom-up))
    ("l" eprof-toggle-downcase-names "lower-case names"
     :selected eprof-downcase-names)
    ("h" eprof-toggle-highlight-line "highlight line"
     :selected eprof-highlight-line)
    ("s" eprof-toggle-stripes "stripes"
     :selected eprof-stripes))
  "The other options of how profiles are displayed.")

(defun eprof--define-keys (map entries &optional command)
  "Bind in MAP the keys of ENTRIES to their commands, or all to COMMAND.
ENTRIES are from one of the tables of commands."
  (pcase-dolist (`(,key ,own-command . ,_) entries)
    (define-key map key (or command own-command))))

(defun eprof--menu-text (entry)
  "Return the text of ENTRY, from a table of commands, in the menu bar."
  (let ((text (nth 2 entry)))
    (or (plist-get (nthcdr 3 entry) :menu-text)
        (concat (upcase (substring text 0 1)) (substring text 1)))))

(defun eprof--menu-items (entries &rest properties)
  "Return the items of ENTRIES for `easy-menu-define'.
ENTRIES are from one of the tables of commands.  PROPERTIES are added to
each item."
  (mapcar (lambda (entry)
            (let ((selected (plist-get (nthcdr 3 entry) :selected)))
              (vconcat (list (eprof--menu-text entry) (nth 1 entry))
                       (and selected
                            (list :style 'toggle :selected selected))
                       properties)))
          entries))

(defun eprof--menu-suffixes (entries &optional command)
  "Return the suffixes of ENTRIES for `transient-define-prefix'.
ENTRIES are from one of the tables of commands.  They run COMMAND, if
given, instead of their own."
  (mapcar (lambda (entry)
            (list (nth 0 entry) (nth 2 entry) (or command (nth 1 entry))))
          entries))

;;;;; Common view commands

(defun eprof--escape (string)
  ;; Keep the text properties.
  (replace-regexp-in-string "%" (lambda (match) (concat match match))
                            string t t))

(defun eprof--header-map (command)
  "Return a keymap for buttons in header lines that run COMMAND."
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] command)
    (define-key map [header-line mouse-2] command)
    map))

(defun eprof--header-button (label map property value help &optional face)
  "Return LABEL as a button for header lines, with the keymap MAP.
Its text PROPERTY has VALUE, to tell the command of MAP what to do: see
`eprof--clicked-property'.  HELP says what a click does."
  (apply #'propertize label
         property value
         'mouse-face 'highlight
         'help-echo (concat "mouse-1: " help)
         'local-map map
         (and face (list 'face face))))

(defun eprof--clicked-property (event property)
  "Return the PROPERTY of the text that EVENT clicked in a header line."
  (let ((string (posn-string (event-start event))))
    (and string (get-text-property (cdr string) property (car string)))))

(defvar eprof-breadcrumb-map
  (eprof--header-map 'eprof-breadcrumb-click)
  "Keymap of the breadcrumbs in header lines.")

(defun eprof--header-menu (label menu)
  "Return LABEL, for the header line, as a button for MENU when clicked.
MENU is `view', `thread' or `range'."
  (eprof--header-button label eprof-breadcrumb-map 'eprof-crumb menu
                        (pcase menu
                          (`view "switch views")
                          (`thread "choose a thread")
                          (`range "choose a time range"))))

(defun eprof--view-menu ()
  "Return the menu of views, for the header line.
The current one is marked."
  (let* ((state (eprof--state))
         (inverted (eprof-state-inverted state))
         (timed (eprof--times-known-p
                 (eprof-state-profile state))))
    (cl-labels ((item (label command current &optional (active t))
                  (vector label command
                          :style 'radio
                          :selected (and current t)
                          :active (and active t)))
                (tree (label inverted-p)
                  ;; Emacs finds no keys for these, as they aren't
                  ;; commands.  `eprof-call-tree' shows the tree in
                  ;; its last direction.
                  (let* ((last (eq inverted-p (and inverted t)))
                         (shown (eq eprof--view 'tree))
                         (command
                          (cond (last 'eprof-call-tree)
                                (shown 'eprof-tree-toggle-inverted)))
                         (key (and command (where-is-internal command nil t))))
                    (vconcat (item label `(eprof--show-tree ,inverted-p)
                                   (and shown last))
                             (and key (list :keys (key-description key)))))))
      `("Views"
        ,(tree "Call tree" nil)
        ,(tree "Inverted call tree" t)
        ,@(cl-loop for entry in (cdr eprof--views)
                   for (_ command _ . properties) = entry
                   collect (item (eprof--menu-text entry) command
                                 (memq eprof--view
                                       (plist-get properties :views))
                                 (or timed
                                     (not (plist-get properties :timed)))))
        "--"
        ,(vector "Timeline" 'eprof-timeline
                 :style 'toggle
                 :selected (and (eprof--part-window state 'timeline) t)
                 :active (and timed t))
        ,(vector "Full frame" 'eprof-toggle-full-frame
                 :style 'toggle
                 :selected (and (eprof--full-frame-p state) t))))))

(defun eprof--show-tree (inverted)
  "Show the call tree, INVERTED or not."
  (let ((state (eprof--state)))
    (if (and (eq eprof--view 'tree)
             (not (eq inverted (eprof-state-inverted state))))
        (eprof-tree-toggle-inverted)
      (unless (eq inverted (eprof-state-inverted state))
        (setf (eprof-state-inverted state) inverted))
      (eprof--show 'tree state))))

(defun eprof--thread-choices ()
  "Return the choices of threads, as (LABEL . THREAD) pairs.
THREAD is nil for all of them."
  (let* ((profile (eprof--profile))
         (threads (eprof-profile-threads profile))
         (counts (eprof--thread-counts profile)))
    (cons (cons "All threads" nil)
          (cl-loop for i below (length threads)
                   collect (cons (format "%d: %s (%s)" i
                                         (aref threads i)
                                         (eprof--count-text
                                          profile (aref counts i)))
                                 i)))))

(defun eprof--set-thread (thread)
  "Show THREAD's samples, or all threads' if THREAD is nil."
  (setf (eprof-state-thread (eprof--state)) thread)
  (eprof--invalidate))

(defun eprof--thread-menu ()
  "Return the menu of threads, for the header line.
The one shown is marked; a stack chart always shows a single thread."
  (let* ((state (eprof--state))
         (current (if (eq eprof--view 'stack-chart)
                      (eprof--timeline-thread state)
                    (eprof-state-thread state))))
    (cons "Threads"
          (mapcar (lambda (choice)
                    (vector (car choice)
                            `(eprof--set-thread ,(cdr choice))
                            :style 'radio
                            :selected (eql (cdr choice) current)))
                  (eprof--thread-choices)))))

(defun eprof--range-menu ()
  "Return the menu of time ranges to go back to, for the header line."
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (ranges (eprof-state-ranges state)))
    `("Time range"
      ["Whole profile" (eprof--set-ranges nil)]
      ,@(reverse
         (cl-loop for tail on ranges
                  collect (vector (eprof--range-label profile (car tail))
                                  `(eprof--set-ranges ',tail))))
      ,@(and (eprof-state-preview state)
             (list (vector (concat "Zoom into "
                                   (eprof--range-label
                                    profile (eprof-state-preview state)))
                           `(eprof--set-ranges
                             ',(cons (eprof-state-preview state)
                                     ranges))))))))

(defun eprof--set-ranges (ranges)
  "Show only the samples in the first of RANGES, or all if it is nil.
See `eprof-state-ranges'."
  (let ((state (eprof--state)))
    (setf (eprof-state-preview state) nil
          (eprof-state-ranges state) ranges)
    (eprof--invalidate t)))

(defun eprof--pop-range ()
  "Undo the timeline's selection, or else its last zoom.
Return nil if there was neither."
  (let ((state (eprof--state)))
    (cond ((eprof-state-preview state)
           (eprof--set-ranges (eprof-state-ranges state))
           t)
          ((eprof-state-ranges state)
           (eprof--set-ranges (cdr (eprof-state-ranges state)))
           t))))

(defun eprof--header-setting (label change clear verb)
  "Return LABEL, a setting, for the header line, followed by a button.
Clicking LABEL does CHANGE, if not nil, and the button, which says VERB,
does CLEAR.  These are actions of `eprof-breadcrumb-click'."
  (cl-flet ((button (text action help &optional face)
              (eprof--header-button text eprof-breadcrumb-map
                                    'eprof-crumb action help face)))
    (concat (if change (button label change "change it") label)
            " "
            (button (format "[%s]" verb) clear (concat verb " it") 'link))))

(defun eprof--crumb (label keep)
  "Return LABEL as a breadcrumb that goes back to its step when clicked.
KEEP is the number of transforms to keep, or `menu' to choose one."
  (eprof--header-button label eprof-breadcrumb-map 'eprof-crumb keep
                        (if (eq keep 'menu)
                            "choose a step to go back to"
                          "go back to this step")))

(defun eprof--breadcrumb-root (state thread)
  "Return the start of STATE's breadcrumbs: what the samples are of.
THREAD is the thread to name, or nil for all of them."
  (let ((profile (eprof-state-profile state))
        (range (eprof--range state)))
    (concat
     (eprof--crumb (upcase (substring (symbol-name
                                       (or (eprof-profile-mode profile) :cpu))
                                      1))
                   0)
     " · "
     (eprof--header-menu (if thread
                             (aref (eprof-profile-threads profile) thread)
                           "all threads")
                         'thread)
     (and range " · ")
     (and range
          (propertize (eprof--header-menu
                       (concat "only " (eprof--range-label profile range))
                       'range)
                      'face 'eprof-timeline-selection))
     (eprof--gc-label state))))

(defun eprof--breadcrumb-settings (state)
  "Return the description of what STATE hides, filters and searches."
  (cl-flet ((text (name string change clear)
              (and string
                   (eprof--header-setting
                    (format "%s: %S" name (eprof--abbreviate string 24))
                    change clear "clear"))))
    (mapconcat (lambda (setting) (concat "  " setting))
               (delq nil
                     (list (and (eprof-state-hide state)
                                (eprof--header-setting
                                 (format "%s hidden"
                                         (eprof--hideable-label
                                          (eprof-state-profile state)))
                                 nil 'hidden "show"))
                           (text "filter" (eprof-state-filter state)
                                 'filter 'clear-filter)
                           (text "search" (eprof-state-search state)
                                 'search 'clear-search)))
               "")))

(defun eprof--join-breadcrumbs (root crumbs width)
  "Return ROOT followed by CRUMBS, in at most WIDTH columns if not nil.
If they don't fit, replace the first of CRUMBS by an ellipsis that offers
them in a menu, but always keep the last one."
  (let* ((separator " › ")
         (hidden 0)
         (ellipsis nil)
         (size (lambda (strings)
                 (cl-loop for string in strings
                          sum (+ (length separator) (length string)))))
         (left (and width (- width (length root) (funcall size crumbs)))))
    (while (and width (cdr crumbs)
                (< left (funcall size ellipsis)))
      (cl-incf left (funcall size (list (pop crumbs))))
      (cl-incf hidden)
      (setq ellipsis (list (format "… %d more" hidden))))
    (mapconcat #'identity
               `(,root
                 ,@(and ellipsis (list (eprof--crumb (car ellipsis) 'menu)))
                 ,@crumbs)
               separator)))

(defun eprof--breadcrumbs (state &optional width thread)
  "Return the description of STATE's thread, time range, transforms and filters.
Each transform is a breadcrumb that can be clicked to go back to it.
If WIDTH is given and the breadcrumbs are longer, the middle ones are
replaced by an ellipsis that offers them in a menu, as in the Firefox
Profiler.  THREAD, if given, is the thread to name instead of STATE's."
  (let ((settings (eprof--breadcrumb-settings state)))
    (concat (eprof--join-breadcrumbs
             (eprof--breadcrumb-root state
                                     (or thread (eprof-state-thread state)))
             (cl-loop for transform in (reverse (eprof-state-transforms state))
                      for keep from 1
                      collect (eprof--crumb
                               (eprof--transform-label
                                transform (eprof-state-profile state))
                               keep))
             (and width (- width (length settings))))
            settings)))

(defvar eprof--table-sort)
(defvar eprof--marker-sort)
(defvar eprof--marker-table-columns)
(defvar eprof--tree-shift)

(defvar eprof-column-title-map
  (eprof--header-map 'eprof-table-header-click)
  "Keymap of the function table's column titles, which sort it.")

(defun eprof--column-titles ()
  "Return the column titles of the call tree or function table.
They are in the header line, so that they stay in view when scrolling."
  (cl-flet ((title (label) (propertize label 'face
                                       'eprof-column-title-face))
            (sort-title (label sort)
              (eprof--header-button
               label eprof-column-title-map 'eprof-sort sort
               "sort by this column"
               (if (eq sort (if (eq eprof--view 'marker-table)
                                eprof--marker-sort
                              eprof--table-sort))
                   '(eprof-column-title-face underline)
                 'eprof-column-title-face))))
    (pcase eprof--view
      (`table
       (format (eprof--table-columns)
               (sort-title "Self" 'self) (title "%")
               (sort-title "Total" 'total) (title "%")))
      (`marker-chart "")
      (`marker-table
       (format eprof--marker-table-columns
               (sort-title "Start" 'start) (sort-title "Duration" 'duration)))
      (_
       (format (eprof--tree-columns)
               (title "Total") (title "%")
               (if (eq eprof--view 'callers) "" (title "Self")))))))

(defun eprof--header-line ()
  "Return the header line of a call tree or function table.
It holds the column titles, then over the names, the view and the
breadcrumbs.  In the function table, it scrolls horizontally with the
text, as `tabulated-list-mode''s does."
  (if eprof--state
      (let* ((label
              (pcase eprof--view
                (`tree (concat
                        (eprof--header-menu
                         (if (eprof-state-inverted eprof--state)
                             "Inverted call tree"
                           "Call tree")
                         'view)
                        (if (> eprof--tree-shift 0)
                            (propertize (format " (shifted %d levels)"
                                                eprof--tree-shift)
                                        'face 'shadow)
                          "")
                        " · "))
                (`table (concat (eprof--header-menu "Function list" 'view)
                                " · "))
                (`marker-chart
                 (concat (eprof--header-menu "Marker chart" 'view) " · "))
                (`marker-table
                 (concat (eprof--header-menu "Marker table" 'view) " · "))
                (`callers (eprof--selected-label "Callers"))
                (`callees (eprof--selected-label "Callees"))
                (_ "")))
             (titles (eprof--column-titles))
             (header (concat titles label
                             (eprof--breadcrumbs
                              eprof--state
                              (- (window-body-width) (length titles)
                                 (length label) 1))))
             (hscroll (window-hscroll)))
        (concat (propertize " " 'display '(space :align-to 0))
                (eprof--escape
                 (substring header (min hscroll (length header))))))
    ""))

(defun eprof-table-header-click (event)
  "Sort the function table by the column whose title was clicked."
  (interactive "e")
  (let ((sort (eprof--clicked-property event 'eprof-sort)))
    (when sort
      (with-selected-window (posn-window (event-start event))
        (if (eq eprof--view 'marker-table)
            (setq eprof--marker-sort sort)
          (setq eprof--table-sort sort))
        (eprof--refresh)))))

(defun eprof--select (state key)
  "Select the call node with KEY in STATE's views.
KEY is that of a node of the top-down call tree: the functions of the
stacks through it, innermost first.  As in the Firefox Profiler, the
call tree and flame graph share the selected call node: moving point
to a node in one selects it, and the other shows it."
  (setf (eprof-state-selection state) key))

(defun eprof--selection-remap (state transform)
  "Make STATE's selection follow TRANSFORM, about to be applied.
It goes where its node goes, or if TRANSFORM drops it, to the nearest
caller it keeps.  Remember it, for undoing TRANSFORM."
  (let ((key (eprof-state-selection state)))
    (push (cons (length (eprof-state-transforms state)) key)
          (eprof-state-selection-history state))
    (eprof--select state (eprof--tree-remap-nearest transform key nil))))

(defun eprof--selection-restore (state step)
  "Restore STATE's selection from before transform STEP + 1."
  (let ((entry nil))
    (while (and (eprof-state-selection-history state)
                (>= (car (car (eprof-state-selection-history state))) step))
      (setq entry (pop (eprof-state-selection-history state))))
    (when (and entry (= (car entry) step))
      (eprof--select state (cdr entry)))))

(defvar-local eprof--selection-point nil
  "Where the current view last put point to show the selection, or
where point was when it last selected.  Until point moves from there,
the view does not select what is at point: that may be just the
nearest caller of the selected node that it shows.")

(defun eprof--pop-to (keep)
  "Go back to the step of the transforms where only KEEP were applied."
  (let* ((state (eprof--state))
         (transforms (eprof-state-transforms state)))
    (when (< keep (length transforms))
      (setf (eprof-state-transforms state)
            (nthcdr (- (length transforms) keep) transforms))
      (eprof--selection-restore state keep)
      (dolist (buffer (eprof--buffers state))
        (when (eq (buffer-local-value 'eprof--view buffer) 'tree)
          (with-current-buffer buffer
            (eprof--tree-restore keep))))
      (eprof--invalidate))))

(defun eprof-pop-to-transform (keep)
  "Go back to a step of the transforms, chosen in the minibuffer.
The steps are the breadcrumbs of the header line, which can be clicked
too."
  (interactive
   (let* ((state (eprof--state))
          (profile (eprof-state-profile state))
          (choices (cons (cons "0: no transforms" 0)
                         (cl-loop for transform
                                  in (reverse (eprof-state-transforms
                                               state))
                                  for keep from 1
                                  collect (cons (format "%d: %s" keep
                                                        (eprof--transform-label
                                                         transform profile))
                                                keep)))))
     (when (null (cdr choices))
       (user-error "No transforms"))
     (list (cdr (assoc (completing-read "Go back to: " (reverse choices) nil t
                                        nil nil (car (car (last choices 2))))
                       choices)))))
  (eprof--pop-to keep))

(defun eprof-breadcrumb-click (event)
  "Do what was clicked on in the header line.
Go back to the step of a breadcrumb, open a menu, or change or clear the
filter or the search."
  (interactive "e")
  (let ((action (eprof--clicked-property event 'eprof-crumb)))
    (with-selected-window (posn-window (event-start event))
      (pcase action
        (`menu (call-interactively 'eprof-pop-to-transform))
        (`view (popup-menu (eprof--view-menu) event))
        (`thread (popup-menu (eprof--thread-menu) event))
        (`range (popup-menu (eprof--range-menu) event))
        (`filter (call-interactively 'eprof-filter))
        (`clear-filter (eprof-filter ""))
        (`search (call-interactively 'eprof-search))
        (`clear-search (eprof-search ""))
        (`hidden (eprof-toggle-hidden-frames))
        ((pred integerp) (eprof--pop-to action))))))

(defun eprof--no-samples-text (state &optional thread)
  "Return text that says why STATE's views show no samples.
It lists what is left out, and the keys that change that.  THREAD, if
given, is the thread shown instead of STATE's."
  (let* ((profile (eprof-state-profile state))
         (thread (or thread (eprof-state-thread state)))
         (range (eprof--range state))
         (transforms (eprof-state-transforms state))
         (filter (eprof-state-filter state))
         (reasons
          (delq
           nil
           (list
            (and thread (> (length (eprof-profile-threads profile)) 1)
                 (format "only thread %s: \\[eprof-select-thread] chooses another"
                         (aref (eprof-profile-threads profile) thread)))
            (and range
                 (format "only %s: \\[eprof-timeline-zoom-out] goes back"
                         (eprof--range-label profile range)))
            (and transforms
                 (format "%s%s: \\[eprof-pop-transform] undoes it"
                         (eprof--transform-label (car transforms) profile)
                         (if (cdr transforms)
                             (format ", after %d more" (length (cdr transforms)))
                           "")))
            (and filter
                 (format "filter %S: \\[eprof-filter] changes it" filter))
            (and (eprof-state-hide state)
                 (eprof--hideable-label profile)
                 (format "%s frames hidden: \\[eprof-toggle-hidden-frames] \
shows them"
                         (eprof--hideable-label profile)))))))
    (concat "  No samples" (if reasons " with:" "") "\n"
            (mapconcat (lambda (reason)
                         (concat "    "
                                 (substitute-command-keys
                                  (concat "\\<eprof-view-common-map>" reason))
                                 "\n"))
                       reasons ""))))

(defun eprof--selected-label (label)
  (let ((selected (eprof-state-selected eprof--state)))
    (if selected
        (format "%s of %s · " label
                (eprof--display-name
                 (eprof-state-profile eprof--state) selected))
      (format "%s · " label))))

(defun eprof--invalidate (&optional keep-chart)
  "Forget the cached samples and update every profile view.
If KEEP-CHART, only the time range changed, which the `eprof-chart' does
not depend on."
  (let ((state (eprof--state)))
    (setf (eprof-state-samples state) :none)
    (unless keep-chart
      (setf (eprof-state-chart state) :none)))
  (eprof--refresh-all))

(defun eprof--refresh-all (&optional all)
  "Redisplay the buffers of the current profile, or with ALL, of every one."
  (eprof--with-less-gc
    (dolist (buffer (eprof--buffers (unless all (eprof--state))))
      (with-current-buffer buffer
        (eprof--refresh)))))

(defun eprof--refresh ()
  "Redisplay the profile view in the current buffer."
  (eprof--with-less-gc
    (pcase eprof--view
      (`tree (eprof--tree-refresh))
      ((or `callers `callees) (eprof--side-refresh))
      (`table (eprof--table-refresh))
      (`timeline (eprof--strip-refresh))
      (`marker-chart (eprof--marker-chart-refresh))
      (`marker-table (eprof--marker-table-refresh))
      ((or `flamegraph `stack-chart) (eprof--flamegraph-refresh)))))

(defun eprof--context ()
  "Return what is at point in a profile view, as a plist.
:function is the function id, and :path the vector of function ids from
the root of the main call tree to the node at point, when there is one;
:inverted tells if that tree is inverted."
  (cond
   ((derived-mode-p 'eprof-tree-mode)
    (let ((node (get-text-property (point) 'eprof-node)))
      (when node
        (list :function (eprof-node-func node)
              :path (and (eq eprof--view 'tree)
                         (vconcat (reverse (eprof--node-key node))))
              :inverted (and (eq eprof--view 'tree)
                             (eprof-state-inverted (eprof--state)))))))
   ((derived-mode-p 'eprof-table-mode)
    (let ((f (get-text-property (point) 'eprof-function)))
      (when f (list :function f))))
   ((memq eprof--view '(flamegraph stack-chart))
    (let ((node (eprof-flamegraph-node-at-point)))
      (when node
        (let ((path '()))
          (while (and node (profiler-calltree-entry node))
            (push (eprof--calltree-function node) path)
            (setq node (profiler-calltree-parent node)))
          ;; There is nothing to do with a GC.
          (unless (memq nil path)
            (list :function (car (last path)) :path (vconcat path)))))))
   (t
    (let ((node (eprof-flamegraph-node-at-point)))
      (when node
        (list :function (eprof--calltree-function node)))))))

(defun eprof--function-at-point ()
  (or (plist-get (eprof--context) :function)
      (user-error "No function at point")))

(defun eprof--path-at-point ()
  (let ((context (eprof--context)))
    (unless (plist-get context :path)
      (user-error "No call node at point; use the call tree or a graph"))
    context))

(defun eprof--push-transform (transform)
  (let ((state (eprof--state)))
    (eprof--selection-remap state transform)
    (push transform (eprof-state-transforms state))
    ;; Keep the call trees' point and expanded nodes where they went.
    (dolist (buffer (eprof--buffers state))
      (when (eq (buffer-local-value 'eprof--view buffer) 'tree)
        (with-current-buffer buffer
          (eprof--tree-remap transform))))
    (eprof--invalidate)
    (let ((label (eprof--transform-label transform
                                               (eprof--profile))))
      (if (eprof--samples state)
          (message "%s" label)
        (message "%s left no samples; %s goes back"
                 label
                 (substitute-command-keys
                  "\\<eprof-view-common-map>\\[eprof-pop-transform]"))))))

(defun eprof-focus-subtree ()
  "Show only the call node at point and what it calls (\"Focus on subtree\").
In the inverted tree, show only the samples whose stacks end with the
node's path, from that node's function out."
  (interactive)
  (let ((context (eprof--path-at-point)))
    (eprof--push-transform
     (list 'focus-subtree (plist-get context :path)
           (and (plist-get context :inverted) t)))))

(defun eprof-focus-function ()
  "Show only the function at point and its callees, merging all its calls."
  (interactive)
  (eprof--push-transform
   (list 'focus-function (eprof--function-at-point))))

(defun eprof-merge-function ()
  "Remove the function at point from every stack, charging its self
time to its callers."
  (interactive)
  (eprof--push-transform
   (list 'merge-function (eprof--function-at-point))))

(defun eprof-merge-call-node ()
  "Remove the call node at point, charging its self time to its caller.
Other calls of the same function are kept."
  (interactive)
  (let ((context (eprof--path-at-point)))
    (when (plist-get context :inverted)
      (user-error "Cannot merge a call node of the inverted tree"))
    (eprof--push-transform
     (list 'merge-call-node (plist-get context :path)))))

(defun eprof-drop-function ()
  "Drop every sample with the function at point on its stack."
  (interactive)
  (eprof--push-transform
   (list 'drop-function (eprof--function-at-point))))

(defun eprof-collapse-function-subtree ()
  "Charge everything the function at point calls to the function itself."
  (interactive)
  (eprof--push-transform
   (list 'collapse-function-subtree (eprof--function-at-point))))

(defun eprof-collapse-recursion ()
  "Collapse recursive calls of the function at point into one, even
through other functions."
  (interactive)
  (eprof--push-transform
   (list 'collapse-recursion (eprof--function-at-point))))

(defun eprof-collapse-direct-recursion ()
  "Collapse direct recursive calls of the function at point into one."
  (interactive)
  (eprof--push-transform
   (list 'collapse-direct-recursion (eprof--function-at-point))))

(defun eprof-collapse-group ()
  "Collapse consecutive frames from the group of the function at point.
Groups are packages, libraries, modules or files, depending on where
the profile came from."
  (interactive)
  (let* ((profile (eprof--profile))
         (group (eprof--function-group
                 profile (eprof--function-at-point))))
    (unless group
      (user-error "This function belongs to no %s"
                  (eprof-profile-group-label profile)))
    (eprof--push-transform
     (list 'collapse-group group
           (eprof--group-function profile group)))))

(defun eprof-pop-transform (&optional all)
  "Undo the last call tree transform.
With prefix argument ALL, undo all of them.  Time ranges are undone by
\\<eprof-view-common-map>\\[eprof-timeline-zoom-out] instead."
  (interactive "P")
  (let* ((state (eprof--state))
         (n (length (eprof-state-transforms state))))
    (cond ((> n 0) (eprof--pop-to (if all 0 (1- n))))
          ((eprof--range state)
           (message "No transforms; %s undoes the time range"
                    (substitute-command-keys
                     "\\<eprof-view-common-map>\\[eprof-timeline-zoom-out]")))
          (t (message "No transforms")))))

(defun eprof-filter (string)
  "Show only the samples whose stack has a function matching STRING.
STRING holds comma-separated terms, matched ignoring case against the
function names.  An empty STRING removes the filter."
  (interactive
   (list (read-string "Filter stacks (empty to clear): "
                      (eprof-state-filter (eprof--state)))))
  (setf (eprof-state-filter (eprof--state))
        (if (equal string "") nil string))
  (eprof--invalidate))

(defun eprof-search (string)
  "Highlight the functions matching STRING in every profile view.
The call tree expands to reveal them, the flame graph dims other frames,
and the function table lists only matching functions.  STRING holds
comma-separated terms, matched ignoring case.  An empty STRING ends the
search."
  (interactive
   (list (read-string "Search functions (empty to clear): "
                      (eprof-state-search (eprof--state)))))
  (setf (eprof-state-search (eprof--state))
        (if (equal string "") nil string))
  (eprof--refresh-all)
  (when (and (derived-mode-p 'eprof-tree-mode)
             (eprof-state-search (eprof--state))
             (not (get-text-property (point) 'eprof-match)))
    (eprof-next-match)))

(defun eprof--search-flags ()
  (let ((search (eprof-state-search (eprof--state))))
    (and search (eprof--name-matcher (eprof--profile) search))))

(defun eprof-toggle-hidden-frames ()
  "Toggle whether stacks include the frames that the profile can hide.
These are those of the profiler itself, for example: for profiles
fetched from a Lisp through SLIME, those of Swank."
  (interactive)
  (let* ((state (eprof--state))
         (label (or (eprof--hideable-label
                     (eprof-state-profile state))
                    (user-error "This profile has no frames to hide"))))
    (setf (eprof-state-hide state)
          (not (eprof-state-hide state)))
    (message "%s frames %s" label
             (if (eprof-state-hide state) "hidden" "shown"))
    (eprof--invalidate)))

(defun eprof-select-thread ()
  "Choose the thread whose samples the views show.
Clicking the thread in the header line does too."
  (interactive)
  (let* ((choices (eprof--thread-choices))
         (choice (completing-read "Thread: " choices nil t)))
    (eprof--set-thread (cdr (assoc choice choices)))))

(defun eprof-reload ()
  "Fetch the profile again, dropping transforms and filters.
Show it in the current view, or from the callers and callees, the
function list.  This works for profiles whose backend can fetch them
again, such as those from a Lisp, which fetch its latest profile."
  (interactive)
  (let ((view (pcase eprof--view
                ((or `callers `callees `nil) 'table)
                (view view))))
    (eprof--refetch
     (eprof--current-state)
     (lambda (state)
       (eprof--show
        (if (and (eq view 'stack-chart)
                 (not (eprof--times-known-p
                       (eprof-state-profile state))))
            'tree
          view)
        state)))))

;;; A profile can take up the whole frame, and give it back.

(defvar eprof--window-layouts (make-hash-table :test 'eq :weakness 'key)
  "The window layouts from before a profile filled a frame, by frame.
They are (BUFFER CONFIGURATION . SIDE-WINDOWS), with the profile's main
buffer and the rest from `eprof--window-layout'.")

(defun eprof--side-windows (state)
  "Return the windows beside STATE's main one in the selected frame.
They are those of the timeline, the callers and the callees."
  (delq nil (mapcar (lambda (part) (eprof--part-window state part))
                    '(timeline callers callees))))

(defun eprof--window-layout (state)
  "Return the selected frame's windows, for `eprof--restore-layout'.
The result is (FRAME CONFIGURATION . SIDE-WINDOWS), with STATE's side
windows, whose buffers may be gone by the time it is restored."
  (cons (selected-frame)
        (cons (current-window-configuration)
              (eprof--side-windows state))))

(defun eprof--help-buffer (state)
  "Return the help buffer if it describes a function of STATE's profile.
It may be of the profile fetched before it from the same program."
  (let* ((help (get-buffer "*Help*"))
         (other (and help (buffer-local-value 'eprof--state help))))
    (and other
         (equal (eprof-state-name other) (eprof-state-name state))
         help)))

(defun eprof--other-windows (state)
  "Return the selected frame's windows that aren't of STATE's profile.
Leave out those that \\[delete-other-windows] would keep too."
  (let* ((buffer (eprof--part-buffer state))
         (help (eprof--help-buffer state))
         (main (if (eq (window-buffer) buffer)
                   (selected-window)
                 (get-buffer-window buffer)))
         (ours (cons main (eprof--side-windows state))))
    (when help
      (push (get-buffer-window help) ours))
    (cl-remove-if (lambda (window)
                    (or (memq window ours)
                        (equal (buffer-name (window-buffer window))
                               " *transient*")
                        (window-parameter window 'no-delete-other-windows)))
                  (window-list nil 'no-minibuffer))))

(defun eprof--full-frame-p (state)
  "Return true if STATE's profile was made to fill the selected frame.
It is not if other windows were opened since."
  (let ((buffer (eprof--part-buffer state)))
    (and buffer
         (eq buffer (car (gethash (selected-frame)
                                  eprof--window-layouts)))
         (get-buffer-window buffer)
         (null (eprof--other-windows state)))))

(defun eprof--fill-frame (state layout)
  "Delete the selected frame's windows that aren't of STATE's profile.
Keep LAYOUT, a `eprof--window-layout', to go back to."
  (puthash (selected-frame)
           ;; The profile may have been shown in another frame.
           (cons (eprof--part-buffer state)
                 (cdr (if (eq (car layout) (selected-frame))
                          layout
                        (eprof--window-layout state))))
           eprof--window-layouts)
  (dolist (window (eprof--other-windows state))
    (ignore-errors (delete-window window))))

(defun eprof--restore-layout ()
  "Bring back the windows from before a profile filled the selected frame.
Leave out the profile's side windows, as they may have changed."
  (let ((layout (cdr (gethash (selected-frame) eprof--window-layouts))))
    (remhash (selected-frame) eprof--window-layouts)
    (when layout
      (set-window-configuration (car layout))
      (dolist (window (cdr layout))
        (when (window-live-p window)
          (set-window-dedicated-p window nil)
          (ignore-errors (delete-window window)))))))

(defun eprof-toggle-full-frame ()
  "Make the profile take up the whole frame, or bring the other windows back.
The timeline and a function's callers and callees stay.  See
`eprof-full-frame' to always open profiles that way."
  (interactive)
  (let* ((state (eprof--state))
         (buffer (eprof--part-buffer state))
         (window (eprof--part-window state))
         (full (eprof--full-frame-p state)))
    (unless window
      (user-error "The profile's view is not shown"))
    (if (not (or full (eprof--other-windows state)))
        (message "The profile already takes up the whole frame")
      (let ((point (window-point window))
            (layout (eprof--window-layout state))
            (selected (and (eprof--part-buffer state 'callers)
                           (eprof-state-selected state))))
        (if full
            (progn
              (eprof--restore-layout)
              ;; It wasn't shown there if it opened in the whole frame.
              (pop-to-buffer buffer))
          (select-window window)
          ;; Lay them out again, to share the new space evenly.
          (dolist (part '(callers callees))
            (let ((side (eprof--part-window state part)))
              (when side (delete-window side))))
          (eprof--fill-frame state layout))
        (if selected
            (eprof--show-callers-callees selected)
          (eprof--strip-show state))
        (with-current-buffer buffer
          (goto-char point)
          (set-window-point (get-buffer-window buffer) point))
        (unless full
          (message "%s" (substitute-command-keys "\
\\<eprof-view-common-map>\\[eprof-toggle-full-frame] \
brings the other windows back")))))))

(defun eprof-quit (&optional kill)
  "Quit the profile view, and the windows that came with it.
Those are its timeline, a function's callers and callees, and the last
function description; their buffers are killed.  With prefix argument
KILL, kill the view's buffer too.  If the profile took up the whole
frame, bring back the windows from before.

From the callers or callees, quit just those, for the function list."
  (interactive "P")
  (let* ((state (eprof--state))
         (help (eprof--help-buffer state))
         (buffer (current-buffer))
         (full (eprof--full-frame-p state)))
    (if (memq eprof--view '(callers callees))
        (progn
          (setf (eprof-state-selected state) nil)
          (eprof--show 'table state))
      ;; First, as it may have taken the window of the callers or callees.
      (when help
        (dolist (window (get-buffer-window-list help nil t))
          (quit-window nil window))
        (kill-buffer help))
      (eprof--kill-sides state)
      (when (eprof-state-selected state)
        (setf (eprof-state-selected state) nil)
        (eprof--refresh))
      (eprof--strip-delete state)
      (if (not full)
          (progn
            ;; Other windows were opened since, if it ever was.
            (remhash (selected-frame) eprof--window-layouts)
            (quit-window kill))
        (eprof--restore-layout)
        (let ((window (get-buffer-window buffer)))
          (cond (window (quit-window kill window))
                (kill (kill-buffer buffer))
                (t (bury-buffer buffer))))))))

(defun eprof-copy-function-name ()
  "Copy the name of the function at point to the kill ring."
  (interactive)
  (let ((name (eprof--function-name (eprof--profile)
                                          (eprof--function-at-point))))
    (kill-new name)
    (message "Copied %s" name)))

(defun eprof-view-source ()
  "Show the source of the function at point.
How depends on where the profile came from: for one fetched from a
Lisp, ask the Lisp where the function is defined.  For a profile loaded
from a file, use the location saved with it, if its file is on this
machine."
  (interactive)
  (eprof--show-source (eprof--function-at-point)))

(defun eprof--show-source (id)
  (let ((state (eprof--state)))
    (eprof-backend-show-source (eprof--backend state)
                                     (eprof-state-profile state)
                                     id)))

(defun eprof-disassemble ()
  "Disassemble the function at point.
Only profiles fetched from a program that is still running, such as a
Lisp, can do this."
  (interactive)
  (let ((state (eprof--state)))
    (eprof-backend-disassemble (eprof--backend state)
                                     (eprof-state-profile state)
                                     (eprof--function-at-point))))

;;;;; Menus
;;;
;;; With transient (built into Emacs 28 and later), `?' opens a menu of
;;; the profile views' commands, and `x', `E' and `,' others that it leads
;;; to.  The menus are defined the
;;; first time they are used, so that this file compiles and loads
;;; without transient.

(defvar eprof-chart-markers)
(defvar eprof-display-map)
(defvar eprof-export-map)
(defvar eprof-transform-map)
(defvar eprof-marker-transform-map)

(defun eprof--menu-buffer ()
  "Return the buffer a menu was opened from."
  (or (bound-and-true-p transient--original-buffer) (current-buffer)))

(defun eprof--menu-tree-p ()
  (with-current-buffer (eprof--menu-buffer)
    (derived-mode-p 'eprof-tree-mode)))

(defun eprof--menu-table-p ()
  (with-current-buffer (eprof--menu-buffer)
    (derived-mode-p 'eprof-table-mode)))

(defun eprof--menu-flamegraph-p ()
  (with-current-buffer (eprof--menu-buffer)
    (bound-and-true-p eprof-graph-mode)))

(defun eprof--menu-marker-p ()
  (with-current-buffer (eprof--menu-buffer)
    (derived-mode-p 'eprof-marker-mode)))

(defun eprof--menu-graph-zooms-p ()
  "Whether the menu was opened from a graph of callers or callees."
  (with-current-buffer (eprof--menu-buffer)
    (memq eprof--view '(callers callees))))

(defun eprof--menu-view-p (view)
  "Whether the menu was opened from VIEW."
  (with-current-buffer (eprof--menu-buffer)
    (eq eprof--view view)))

(defun eprof--menu-inverted-text ()
  (if (with-current-buffer (eprof--menu-buffer)
        (eprof-state-inverted (eprof--state)))
      "top-down tree"
    "inverted tree"))

(defun eprof--menu-hideable ()
  "Return what the profile can hide, or nil."
  (with-current-buffer (eprof--menu-buffer)
    (and eprof--state
         (eprof--hideable-label (eprof--profile)))))

(defun eprof--menu-hide-text ()
  (format "%s %s frames"
          (if (with-current-buffer (eprof--menu-buffer)
                (eprof-state-hide (eprof--state)))
              "show"
            "hide")
          (eprof--menu-hideable)))

(defun eprof--menu-option (entry)
  "Return the suffix of ENTRY, an option, for `transient-define-prefix'.
ENTRY is from a table of commands.  Its description says whether it is on
in the view that the menu was opened from."
  (pcase-let ((`(,key ,command ,text . ,properties) entry))
    (list key command
          :description
          (lambda ()
            (let ((on (with-current-buffer (eprof--menu-buffer)
                        (eval (plist-get properties :selected) t))))
              (concat (format "%-38s" text)
                      (propertize (if on "[on]" "[off]")
                                  'face (if on 'transient-value
                                          'transient-inactive-value)))))
          :transient t)))

(defun eprof--define-menus ()
  "Define the transient menus, if they are not defined yet.
Signal an error if transient is not available."
  (unless (fboundp 'eprof--menu)
    (require 'transient nil t)
    (unless (fboundp 'transient-define-prefix)
      (user-error "The menus need the transient package"))
    (eval
     `(progn
        (transient-define-prefix eprof--transform-menu ()
          "Transform the stacks shown by the profile views."
          [["Focus and merge"
            :if-not eprof--menu-marker-p
            ,@(eprof--menu-suffixes eprof--focus-transforms)]
           ["Drop and collapse"
            :if-not eprof--menu-marker-p
            ,@(eprof--menu-suffixes eprof--drop-transforms)]
           ["Markers"
            :if eprof--menu-marker-p
            ("k" eprof-marker-keep-samples
             :description eprof--marker-keep-text)]])
        (transient-define-prefix eprof--export-menu ()
          "Save the profile, or open it in other programs."
          ["Export"
           ,@(eprof--menu-suffixes eprof--exports)])
        (transient-define-prefix eprof--display-menu ()
          "Change how profiles are displayed."
          ["Display"
           ,@(mapcar #'eprof--menu-option
                     (cons eprof--full-frame-option eprof--display-options))
           ("C" "customize..." eprof-customize)])
        (transient-define-prefix eprof--timeline-menu ()
          "Commands of the timeline."
          [["Time"
            ("C-SPC" "start selecting" eprof-timeline-mark)
            ("S-<left>" "select back" eprof-timeline-extend-backward)
            ("S-<right>" "select forward" eprof-timeline-extend-forward)
            ("RET" "zoom in" eprof-timeline-zoom)
            ("l" "undo selection or zoom" eprof-timeline-zoom-out)
            ("c" "clear" eprof-timeline-cancel)]
           ["Threads"
            ("SPC" "this one or all" eprof-timeline-select-thread)
            ("t" "choose..." eprof-select-thread)]]
          [["Views"
            ,@(eprof--menu-suffixes eprof--views 'eprof-timeline-run-in-view)
            ("o" "go to view" eprof-other-view)
            ("0" "hide timeline" eprof-timeline)]
           ["Samples"
            ("/" "filter..." eprof-filter)
            ("s" "search..." eprof-search)
            ("H" eprof-toggle-hidden-frames
             :if eprof--menu-hideable
             :description eprof--menu-hide-text)
            ("DEL" "undo transform" eprof-pop-transform)]
           ["Profile"
            ("G" "fetch again" eprof-timeline-run-in-view)
            ("L" "load..." eprof-timeline-run-in-view)
            ("E" "export..." eprof-timeline-run-in-view)
            ("," "display..." eprof-timeline-run-in-view)
            ("h" "all keys" describe-mode)
            ("q" "quit" eprof-timeline-run-in-view)]])
        (transient-define-prefix eprof--menu ()
          "Commands of the profile views."
          [["Views"
            ,@(eprof--menu-suffixes eprof--views)
            ("0" "timeline" eprof-timeline)]
           ["Samples"
            ("/" "filter..." eprof-filter)
            ("s" "search..." eprof-search)
            ("t" "thread..." eprof-select-thread)
            ("H" eprof-toggle-hidden-frames
             :if eprof--menu-hideable
             :description eprof--menu-hide-text)
            ("l" "undo time range" eprof-timeline-zoom-out)
            ("DEL" "undo transform" eprof-pop-transform)
            ("B" "undo several..." eprof-pop-to-transform)]
           ["Function at point"
            :if-not eprof--menu-marker-p
            ("x" "transform..." eprof--transform-menu)
            ,@(eprof--menu-suffixes eprof--function-commands)]]
          [["Call tree"
            :if eprof--menu-tree-p
            ("TAB" "expand or collapse" eprof-tree-toggle)
            ("<backtab>" "cycle whole tree" eprof-tree-cycle-global)
            ("*" "expand all below" eprof-tree-expand-all)
            ("i" eprof-tree-toggle-inverted
             :if ,(lambda () (eprof--menu-view-p 'tree))
             :description eprof--menu-inverted-text)]
           ["Function list"
            :if eprof--menu-table-p
            ("RET" "callers and callees" eprof-table-select)
            ("O" "sort by next column" eprof-table-cycle-sort)]
           ["Graph"
            :if eprof--menu-flamegraph-p
            ("RET" eprof-graph-return
             :description
             ,(lambda ()
                (if (eprof--menu-graph-zooms-p)
                    "zoom in"
                  "focus on call node")))
            ("u" "zoom out" eprof-flamegraph-zoom-out
             :if eprof--menu-graph-zooms-p)
            ("U" "reset zoom" eprof-flamegraph-zoom-reset
             :if eprof--menu-graph-zooms-p)
            ("i" "flip" eprof-flame-graph-toggle-orientation
             :if ,(lambda () (eprof--menu-view-p 'flamegraph)))]
           ["Marker at point"
            :if eprof--menu-marker-p
            ("RET" "zoom into its time" eprof-marker-zoom)
            ("SPC" "select its time" eprof-marker-select)
            ("[" "select from its start" eprof-marker-select-from-start)
            ("}" "select from its end" eprof-marker-select-from-end)
            ("{" "select up to its start" eprof-marker-select-to-start)
            ("]" "select up to its end" eprof-marker-select-to-end)
            ("x" "transform..." eprof--transform-menu)
            ("w" "copy description" eprof-marker-copy-description)
            ("O" "sort by next column" eprof-marker-cycle-sort
             :if ,(lambda () (eprof--menu-view-p 'marker-table)))]
           ["Profile"
            ("G" "fetch again" eprof-reload)
            ("L" "load..." eprof-find-file)
            ("E" "export..." eprof--export-menu)
            ("," "display..." eprof--display-menu)
            ("h" "all keys" describe-mode)]]))
     t)))

(defun eprof--open-menu (menu map text)
  "Open MENU, a transient one.
Without transient, show TEXT and read one key of MAP instead."
  (if (require 'transient nil t)
      (progn (eprof--define-menus)
             (call-interactively menu))
    (message "%s" text)
    (set-transient-map map)))

(defun eprof-menu ()
  "Show a menu of the commands of the profile views.
Without transient, which Emacs 27 lacks, describe the mode instead."
  (interactive)
  (if (require 'transient nil t)
      (progn (eprof--define-menus)
             (call-interactively 'eprof--menu))
    (describe-mode)))

(defun eprof-timeline-menu ()
  "Show a menu of the timeline's commands.
Without transient, which Emacs 27 lacks, describe the mode instead."
  (interactive)
  (if (require 'transient nil t)
      (progn (eprof--define-menus)
             (call-interactively 'eprof--timeline-menu))
    (describe-mode)))

(defun eprof-transform-menu ()
  "Choose a transform to apply to the function or call node at point.
In the marker views, offer the one about markers instead.
Use a transient menu if available, otherwise read one key of
`eprof-transform-map', or `eprof-marker-transform-map'."
  (interactive)
  (if (derived-mode-p 'eprof-marker-mode)
      (eprof--open-menu
       'eprof--transform-menu eprof-marker-transform-map
       "Transform: k keep samples inside markers, DEL undo, b back")
    (eprof--open-menu
     'eprof--transform-menu eprof-transform-map
     "Transform: f/F focus, m/M merge, d drop, c/r/R/C collapse, \
DEL undo, b back")))

(defun eprof-export-menu ()
  "Choose how to export the profile: to a file, or to another program.
Use a transient menu if available, otherwise read one key of
`eprof-export-map'."
  (interactive)
  (eprof--open-menu
   'eprof--export-menu eprof-export-map
   "Export: e to a file, f Firefox Profiler, s speedscope"))

(defun eprof-display-menu ()
  "Choose how profiles are displayed.
Use a transient menu if available, otherwise read one key of
`eprof-display-map'."
  (interactive)
  (eprof--open-menu
   'eprof--display-menu eprof-display-map
   "Toggle: z full frame, | side graphs, e markers, i orientation, \
l lower case, h highlight, s stripes; C customize"))

(defun eprof-customize ()
  "Customize the options of the profile views."
  (interactive)
  (customize-group 'eprof))

(defvar eprof-export-map
  (let ((map (make-sparse-keymap)))
    (eprof--define-keys map eprof--exports)
    map)
  "Keymap of the ways to export a profile.")

(defvar eprof-display-map
  (let ((map (make-sparse-keymap)))
    (eprof--define-keys map (cons eprof--full-frame-option
                                  eprof--display-options))
    (define-key map "C" 'eprof-customize)
    map)
  "Keymap of the display options.")

(defvar eprof-transform-map
  (let ((map (make-sparse-keymap)))
    (eprof--define-keys map eprof--transforms)
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map "b" 'eprof-pop-to-transform)
    map)
  "Keymap of the call tree transforms, with the Firefox Profiler's keys.")

(defvar eprof-marker-transform-map
  (let ((map (make-sparse-keymap)))
    (define-key map "k" 'eprof-marker-keep-samples)
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map "b" 'eprof-pop-to-transform)
    map)
  "Keymap of the transforms of the marker views.")

(defvar eprof-view-common-map
  (let ((map (make-sparse-keymap)))
    (define-key map "x" 'eprof-transform-menu)
    (define-key map "?" 'eprof-menu)
    ;; Backspace undoes a transform, as in the Firefox Profiler.  Bind
    ;; the Delete key too, lest it try to delete text.
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map [backspace] 'eprof-pop-transform)
    (define-key map [delete] 'eprof-pop-transform)
    (define-key map [deletechar] 'eprof-pop-transform)
    (define-key map "l" 'eprof-timeline-zoom-out)
    (define-key map "B" 'eprof-pop-to-transform)
    (eprof--define-keys map eprof--views)
    (define-key map "0" 'eprof-timeline)
    (define-key map "e" 'eprof-toggle-chart-markers)
    (define-key map "o" 'eprof-other-view)
    (define-key map "z" 'eprof-toggle-full-frame)
    (define-key map "|" 'eprof-toggle-callers-callees-graphs)
    (define-key map "E" 'eprof-export-menu)
    (define-key map "," 'eprof-display-menu)
    (define-key map "L" 'eprof-find-file)
    (define-key map "/" 'eprof-filter)
    (define-key map "s" 'eprof-search)
    (define-key map "t" 'eprof-select-thread)
    (define-key map "H" 'eprof-toggle-hidden-frames)
    (define-key map (kbd "M-.") 'eprof-view-source)
    (define-key map "G" 'eprof-reload)
    (define-key map "q" 'eprof-quit)
    (define-key map "h" 'describe-mode)
    (eprof--define-keys map eprof--function-commands)
    (eprof--define-keys map eprof--transforms)
    map)
  "Keys shared by every profile view, flame graphs and stack charts included.
In flame graphs, they take precedence over `eprof-flamegraph-mode''s:
source is on \\`v' and \\`M-.', and descriptions on \\`=', as in the
other views, while zooming forward moves to \\`]'.")

(defvar eprof-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap eprof-view-common-map
                                                 special-mode-map))
    (define-key map "n" 'next-line)
    (define-key map "p" 'previous-line)
    map))

(define-derived-mode eprof-view-mode special-mode "eprof"
  "Parent mode of the profile views."
  (setq truncate-lines t
        buffer-undo-list t
        header-line-format '(:eval (eprof--header-line)))
  ;; A flame graph that the buffer showed took its windows' left fringe.
  (dolist (window (get-buffer-window-list nil nil t))
    (when (eql (car (window-fringes window)) 0)
      (set-window-fringes window nil nil))))

(defun eprof--stripe-face ()
  "Return the face of every other line, or nil if there are no stripes.
See `eprof-stripes' and `eprof-stripe-face'."
  (when eprof-stripes
    (let ((extend '(:extend t)))
      (if (face-background 'eprof-stripe-face nil t)
          (append '(:inherit eprof-stripe-face) extend)
        ;; Move the default background 6% of the way to the foreground.
        (let* ((bg (color-name-to-rgb (face-background 'default nil t)))
               (fg (color-name-to-rgb (face-foreground 'default nil t)))
               (mode (frame-terminal-default-bg-mode (selected-frame)))
               (background
                (cond ((and bg fg)
                       (apply #'color-rgb-to-hex
                              (append (cl-mapcar (lambda (b f)
                                                   (+ b (* 0.06 (- f b))))
                                                 bg fg)
                                      '(2))))
                      ;; The colors are unknown, as in some terminals.
                      ;; Unless the user or the terminal said whether
                      ;; the background is dark, Emacs guesses that it
                      ;; is light, and a light stripe on a dark
                      ;; terminal would hide the text.
                      ((eq mode 'dark) "gray15")
                      ((eq mode 'light) "gray93"))))
          (and background
               (append (list :background background) extend)))))))

(defun eprof--setup-lines ()
  "Turn line highlighting on or off, as `eprof-highlight-line' says."
  (hl-line-mode (if eprof-highlight-line 1 -1)))

(defun eprof--name-face (profile id)
  (pcase (eprof--function-kind profile id)
    ((or `:foreign `:assembly) 'eprof-foreign-face)
    (`:unknown 'shadow)
    (`:group 'eprof-group-face)
    (_ nil)))

(defun eprof--percent (count total)
  (if (zerop total) 0.0 (/ (* 100.0 count) total)))

;;;;; Call tree view

(defvar-local eprof--root nil
  "Root of the call tree shown in the buffer.")

(defvar-local eprof--expanded nil
  "Hash table whose keys are the keys of the expanded nodes.
See `eprof--node-key'.")

(defvar-local eprof--positions nil
  "Hash table mapping node keys to the positions of their lines.")

(defun eprof--count-width (&optional profile)
  "Return the width of the sample count columns for PROFILE.
It fits its total sample count, and the column titles."
  (let ((profile (or profile (eprof--profile))))
    (eprof--cached profile count-width
      (if (eq (eprof-profile-unit profile) 'bytes)
          (length "999.9 MB")
        (max 5 (length (number-to-string
                        (cl-loop for sample across (eprof-profile-samples
                                                    profile)
                                 sum (aref sample 2)))))))))

(defun eprof--tree-columns ()
  "Return the format of the call tree's columns: total, %, self."
  (let ((w (eprof--count-width)))
    (format "%%%ds %%6s %%%ds  " w w)))

(defvar-local eprof--tree-target nil
  "Key of the node to put point on at the next refresh, if any.")

(defvar-local eprof--tree-history nil
  "The tree's state before each transform, for undoing them.
A list of (STEP INVERTED KEY EXPANDED), most recent first: before the
transform that made STEP transforms STEP + 1, the tree was inverted or
not, point was on the node with KEY, and EXPANDED was the table of
expanded nodes.")

(defvar-local eprof--tree-shift 0
  "Number of tree levels whose indentation is not shown.
Rather than scrolling deep trees horizontally, which would hide the
numbers, the tree is shifted left to keep the node at point in view.
Lines of nodes shallower than the shift begin with `‹'.")

(defvar eprof-tree-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") 'eprof-tree-toggle)
    (define-key map (kbd "RET") 'eprof-tree-toggle)
    (define-key map [mouse-2] 'eprof-tree-mouse-toggle)
    (define-key map "*" 'eprof-tree-expand-all)
    (define-key map [backtab] 'eprof-tree-cycle-global)
    (define-key map (kbd "S-TAB") 'eprof-tree-cycle-global)
    (define-key map "+" 'eprof-tree-expand)
    (define-key map "-" 'eprof-tree-collapse)
    (define-key map [right] 'eprof-tree-expand-or-next)
    (define-key map [left] 'eprof-tree-collapse-or-parent)
    (define-key map "u" 'eprof-tree-parent)
    (define-key map "^" 'eprof-tree-parent)
    (define-key map "i" 'eprof-tree-toggle-inverted)
    (define-key map (kbd "M-n") 'eprof-next-match)
    (define-key map (kbd "M-p") 'eprof-previous-match)
    (define-key map "g" 'eprof-tree-redisplay)
    map))

(define-derived-mode eprof-tree-mode eprof-view-mode
  "eprof-tree"
  "Mode for a profile's call tree, as in the Firefox Profiler.

Each line shows the samples with a function on the stack (Total, also
as a percentage of every sample shown), the samples where it was the
innermost frame (Self), and the function, indented under its caller.
The column titles are in the header line, followed by the view and the
transforms.  \\[eprof-tree-toggle-inverted] inverts the tree, showing first the functions that
were running, then their callers.

Transforms (Firefox Profiler keys) rewrite the stacks shown by all
views, and stack up; \\[eprof-pop-transform] undoes the last one:
  \\[eprof-focus-subtree]  focus on the call node at point
  \\[eprof-focus-function]  focus on the function at point
  \\[eprof-merge-function]  merge the function at point into its callers
  \\[eprof-merge-call-node]  merge just the call node at point
  \\[eprof-drop-function]  drop samples with the function at point
  \\[eprof-collapse-function-subtree]  collapse the function's subtree into it
  \\[eprof-collapse-recursion]  collapse recursion
  \\[eprof-collapse-direct-recursion]  collapse direct recursion only
  \\[eprof-collapse-group]  collapse the function's package or other group

\\{eprof-tree-mode-map}"
  (setq eprof--expanded (make-hash-table :test 'equal)
        eprof--positions (make-hash-table :test 'equal))
  (add-hook 'post-command-hook #'eprof--tree-follow-point nil t)
  (add-hook 'post-command-hook #'eprof--tree-select-at-point nil t))

(defun eprof--tree-select-at-point ()
  "Select the node at point, if point moved since the tree showed the
selection.  This is for `post-command-hook', in the top-down tree."
  (when (and (eq eprof--view 'tree)
             (not (eprof-state-inverted (eprof--state)))
             (not (eql (point) eprof--selection-point)))
    (setq eprof--selection-point (point))
    (let ((key (eprof--tree-key-at-point)))
      (when key
        (eprof--select (eprof--state) key)))))

(defun eprof--tree-node-at-point ()
  (get-text-property (point) 'eprof-node))

(defun eprof--tree-key-at-point ()
  (get-text-property (point) 'eprof-key))

(defun eprof--tree-build ()
  "Build the tree for the buffer's view, a call tree or flame graph."
  (let* ((state (eprof--state))
         (samples (eprof--samples state))
         (selected (eprof-state-selected state)))
    (cl-flet ((selected-tree (function)
                (if selected
                    (funcall function samples selected)
                  (eprof--make-node nil nil))))
      (pcase eprof--view
        (`tree (eprof--build-tree samples (eprof-state-inverted state)))
        (`flamegraph (eprof--build-tree samples))
        (`callers (selected-tree #'eprof--callers-tree))
        (`callees (selected-tree #'eprof--callees-tree))))))

(defun eprof--tree-refresh ()
  "Rebuild and redisplay the call tree."
  ;; `eprof--tree-follow-point' shifts the new tree if needed.
  (setq eprof--root (eprof--tree-build)
        eprof--tree-shift 0)
  (eprof--tree-expand-callers eprof--tree-target eprof--expanded)
  (let* ((matches (eprof--tree-reveal-matches))
         (heaviest (unless (eprof--tree-any-expanded-p)
                     (eprof--tree-expand-heaviest)))
         (target eprof--tree-target))
    (setq eprof--tree-target nil)
    (eprof--tree-render)
    ;; Go to the target, or if it is gone, its nearest caller shown.
    (while (and target (not (gethash target eprof--positions)))
      (setq target (cdr target)))
    (let ((pos (gethash (or target heaviest (car matches))
                        eprof--positions)))
      (when pos
        (goto-char pos)
        (eprof--tree-goto-name))
      (setq eprof--selection-point (point))
      (let ((windows (get-buffer-window-list nil nil t)))
        (when windows
          (eprof--tree-follow-point (car windows)))
        (dolist (window windows)
          ;; The tree shifts rather than scroll horizontally.
          (set-window-hscroll window 0)
          (set-window-point window (point)))))))

(defun eprof--tree-remap-key (transform key inverted)
  "Return KEY, a node key of the tree, after TRANSFORM, or nil.
The key of a node of the top-down tree is the beginning of the stacks
through it, reversed; that of the inverted tree, their end.  Either
way, TRANSFORM applies to the stack fragment as to whole stacks.  In
the inverted tree, a fragment without a function that TRANSFORM looks
for may still be part of a stack with it, and is kept."
  (let* ((fragment (vconcat (if inverted key (reverse key))))
         (result (if (and inverted
                          (memq (car transform)
                                '(focus-function drop-function))
                          (not (cl-position (cadr transform) fragment)))
                     fragment
                   (eprof--apply-transform transform fragment
                                                 (eprof--profile)))))
    (when (and result (> (length result) 0))
      (if inverted
          (append result nil)
        (nreverse (append result nil))))))

(defun eprof--tree-remap-nearest (transform key inverted)
  "Return KEY after TRANSFORM, or if that drops it, its nearest caller kept.
Return nil if there is none.  See `eprof--tree-remap-key'."
  (cl-loop for caller on key
           thereis (eprof--tree-remap-key transform caller inverted)))

(defun eprof--tree-expand-callers (key expanded)
  "Add the callers of the node with KEY to EXPANDED, to show the node.
EXPANDED is a table like `eprof--expanded'."
  (cl-loop for caller on (cdr key) do (puthash caller t expanded)))

(defun eprof--tree-remap (transform)
  "Make the tree's expanded nodes and point follow TRANSFORM.
Map each through it, as the Firefox Profiler does with its selected
call node.  Point goes to where its node went, or if TRANSFORM drops
it, to the nearest caller it keeps."
  (when (and eprof--expanded eprof--root)
    (let* ((inverted (and (eq eprof--view 'tree)
                          (eprof-state-inverted (eprof--state))))
           (key (eprof--tree-key-at-point))
           (target (eprof--tree-remap-nearest transform key inverted))
           (expanded (make-hash-table :test 'equal)))
      (maphash (lambda (k _)
                 (let ((new (eprof--tree-remap-key transform k inverted)))
                   (when new (puthash new t expanded))))
               eprof--expanded)
      (eprof--tree-expand-callers target expanded)
      (push (list (1- (length (eprof-state-transforms
                               (eprof--state))))
                  inverted
                  key
                  eprof--expanded)
            eprof--tree-history)
      (setq eprof--expanded expanded
            eprof--tree-target target))))

(defun eprof--tree-restore (step)
  "Restore point and the expanded nodes from before transform STEP + 1.
See `eprof--tree-history'."
  (let ((inverted (eprof-state-inverted (eprof--state)))
        (entry nil))
    (while (and eprof--tree-history
                (>= (car (car eprof--tree-history)) step))
      (setq entry (pop eprof--tree-history)))
    (when (and entry
               (= (nth 0 entry) step)
               (eq (nth 1 entry) inverted))
      (setq eprof--expanded (nth 3 entry)
            eprof--tree-target (nth 2 entry)))))

(defun eprof--tree-any-expanded-p ()
  "Whether any top-level node of the tree is expanded."
  (cl-some (lambda (child)
             (gethash (list (eprof-node-func child)) eprof--expanded))
           (eprof-node-children eprof--root)))

(defun eprof--tree-expand-heaviest ()
  "Expand the heaviest path of the tree, as the Firefox Profiler does.
Stop at nodes with less than 1% of the samples.  Return the key of the
last node of the path."
  (let* ((root eprof--root)
         (limit (* 0.01 (eprof-node-total root)))
         (node (car (eprof-node-children root)))
         (key nil))
    (while node
      (setq key (cons (eprof-node-func node) key))
      (let ((child (car (eprof-node-children node))))
        (if (and child (>= (eprof-node-total child) limit))
            (progn (puthash key t eprof--expanded)
                   (setq node child))
          (setq node nil))))
    key))

(defun eprof--tree-reveal-matches ()
  "Expand the tree to show the nodes of functions matching the search.
Return their keys, in tree order."
  (let ((flags (eprof--search-flags))
        (matches '())
        (count 0))
    (when flags
      (let ((todo (mapcar (lambda (child)
                            (cons child (list (eprof-node-func child))))
                          (eprof-node-children eprof--root))))
        (while (and todo (< count eprof-search-reveal-limit))
          (let* ((item (pop todo)) (node (car item)) (key (cdr item)))
            (when (eprof--flag flags (eprof-node-func node))
              (setq count (1+ count))
              (push key matches)
              (eprof--tree-expand-callers key eprof--expanded))
            (dolist (child (reverse (eprof-node-children node)))
              (push (cons child (cons (eprof-node-func child) key))
                    todo))))))
    (nreverse matches)))

(defun eprof--tree-render ()
  "Redisplay the tree, keeping point on the same node if possible."
  (let* ((inhibit-read-only t)
         (old-key (eprof--tree-key-at-point))
         (old-line (line-number-at-pos))
         (old-column (current-column))
         (profile (eprof--profile))
         (root eprof--root)
         (total (eprof-node-total root))
         (show-self (not (eq eprof--view 'callers)))
         (flags (eprof--search-flags))
         (stripe (eprof--stripe-face))
         (columns (eprof--tree-columns))
         (line 0)
         (todo (mapcar (lambda (child)
                         (list child 0 (list (eprof-node-func child))))
                       (eprof-node-children root)))
         ;; Erasing the buffer would scroll its windows to the top.
         (starts (mapcar (lambda (window)
                           (cons window (line-number-at-pos
                                         (window-start window))))
                         (get-buffer-window-list nil nil t))))
    (eprof--setup-lines)
    (clrhash eprof--positions)
    (erase-buffer)
    ;; The column titles are in the header line.
    (when (null todo)
      (insert (if (eprof--samples (eprof--state))
                  "  No samples\n"
                (eprof--no-samples-text (eprof--state)))))
    (while todo
      (let* ((item (pop todo))
             (node (nth 0 item))
             (depth (nth 1 item))
             (key (nth 2 item))
             (children (eprof-node-children node))
             (expanded (and children (gethash key eprof--expanded))))
        (puthash key (point) eprof--positions)
        (eprof--tree-insert-line profile node depth key expanded total
                                       show-self flags columns)
        (setq line (1+ line))
        (when (and stripe (cl-evenp line))
          (add-face-text-property (gethash key eprof--positions) (point)
                                  stripe t))
        (when expanded
          (dolist (child (reverse children))
            (push (list child (1+ depth)
                        (cons (eprof-node-func child) key))
                  todo)))))
    (let ((pos (and old-key (gethash old-key eprof--positions))))
      (if pos
          (progn (goto-char pos) (move-to-column old-column))
        (goto-char (point-min))
        (forward-line (1- old-line))
        (eprof--tree-goto-name)))
    (pcase-dolist (`(,window . ,start-line) starts)
      (set-window-start window
                        (save-excursion
                          (goto-char (point-min))
                          (forward-line (1- start-line))
                          (point))
                        t))))

(defun eprof--tree-insert-line (profile node depth key expanded total
                                              show-self flags columns)
  (let* ((start (point))
         (f (eprof-node-func node))
         (count (eprof-node-total node))
         (match (and flags (eprof--flag flags f)))
         (face (eprof--name-face profile f)))
    (insert (propertize
             (format columns
                     (eprof--format-count profile count)
                     (format "%5.1f%%" (eprof--percent count total))
                     (if show-self
                         (eprof--format-count profile (eprof-node-self node))
                       ""))
             'face 'eprof-number-face)
            (if (< depth eprof--tree-shift)
                (propertize "‹" 'face 'shadow)
              (make-string (* 2 (- depth eprof--tree-shift)) ?\s))
            (cond ((null (eprof-node-children node)) "  ")
                  (expanded "▾ ")
                  (t "▸ "))
            (propertize (eprof--display-name profile f)
                        'face (if match
                                  (if face
                                      (list 'eprof-match-face face)
                                    'eprof-match-face)
                                face)
                        'mouse-face 'highlight
                        'help-echo "mouse-2: expand or collapse"
                        'eprof-name t)
            "\n")
    (add-text-properties start (point)
                         (list 'eprof-node node
                               'eprof-key key
                               'eprof-match match))))

(defun eprof--tree-follow-point (&optional window)
  "Shift the tree so that the name of the node at point is in view.
Use the width of WINDOW, by default the selected one if it shows the
buffer.  See `eprof--tree-shift'."
  (let ((key (eprof--tree-key-at-point))
        (window (or window
                    (and (eq (window-buffer) (current-buffer))
                         (selected-window)))))
    (when (and key window)
      (let* ((depth (1- (length key)))
             (name (eprof--display-name (eprof--profile) (car key)))
             (width (- (window-body-width window)
                       (length (format (eprof--tree-columns) "" "" ""))
                       4))
             (end (+ (* 2 (- depth eprof--tree-shift)) (length name))))
        (when (or (< depth eprof--tree-shift)
                  (> end width))
          ;; Put the node a third of the way into the tree's width.
          (let ((shift (max 0 (- depth (/ (max 0 (min (/ width 3)
                                                      (- width (length name))))
                                          2)))))
            (unless (= shift eprof--tree-shift)
              (setq eprof--tree-shift shift)
              (eprof--tree-render)
              (eprof--tree-goto-name))))))))

(defun eprof--tree-goto-name ()
  "Move point to the function name on the current line."
  (let ((pos (next-single-property-change (line-beginning-position)
                                          'eprof-name nil
                                          (line-end-position))))
    (goto-char pos)))

(defun eprof--tree-goto-key (key)
  (let ((pos (gethash key eprof--positions)))
    (when pos
      (goto-char pos)
      (eprof--tree-goto-name))))

(defun eprof-tree-redisplay ()
  "Redisplay the call tree."
  (interactive)
  (eprof--tree-render))

(defun eprof--tree-set-expanded (expanded)
  (let ((node (eprof--tree-node-at-point))
        (key (eprof--tree-key-at-point)))
    (when (and node (eprof-node-children node))
      (if expanded
          (puthash key t eprof--expanded)
        (remhash key eprof--expanded))
      (eprof--tree-render))))

(defun eprof-tree-toggle ()
  "Expand or collapse the node at point."
  (interactive)
  (let ((key (eprof--tree-key-at-point)))
    (when key
      (eprof--tree-set-expanded
       (not (gethash key eprof--expanded))))))

(defun eprof-tree-mouse-toggle (event)
  "Expand or collapse the node clicked on."
  (interactive "e")
  (mouse-set-point event)
  (eprof-tree-toggle))

(defun eprof-tree-expand ()
  "Expand the node at point."
  (interactive)
  (eprof--tree-set-expanded t))

(defun eprof-tree-collapse ()
  "Collapse the node at point."
  (interactive)
  (eprof--tree-set-expanded nil))

(defconst eprof--expand-limit 10000
  "Most nodes that expanding a whole tree or subtree expands.")

(defun eprof--tree-expand-below (items &optional limit)
  "Expand the nodes of ITEMS, (NODE . KEY) pairs, and their descendants.
With LIMIT, a sample count, expand only nodes with a child that has at
least LIMIT samples.  Expand at most `eprof--expand-limit' nodes,
saying so if there were more."
  (let ((todo items) (count 0))
    (while (and todo (< count eprof--expand-limit))
      (let* ((item (pop todo)) (node (car item)) (key (cdr item))
             (children (eprof-node-children node)))
        (when (and children
                   (or (null limit)
                       (cl-some (lambda (child)
                                  (>= (eprof-node-total child) limit))
                                children)))
          (setq count (1+ count))
          (puthash key t eprof--expanded)
          (dolist (child children)
            (push (cons child (cons (eprof-node-func child) key))
                  todo)))))
    (when todo
      (message "Expanded the first %d nodes" count))))

(defun eprof-tree-expand-all ()
  "Expand the node at point and all its descendants."
  (interactive)
  (let ((node (eprof--tree-node-at-point)))
    (when node
      (eprof--tree-expand-below
       (list (cons node (eprof--tree-key-at-point))))
      (eprof--tree-render))))

(defvar-local eprof--tree-cycle nil
  "The tree's state after the last \\[eprof-tree-cycle-global].
One of `collapsed', `hot' or `all'.")

(defun eprof-tree-cycle-global ()
  "Cycle the whole tree's visibility, as \\`S-TAB' does in Org mode.
Collapse it to the top-level nodes; then show its hot paths, expanding
every node with a child that has at least 1% of the samples; then
expand all of it.  Point stays on its node, or else moves to the
nearest of its callers still shown."
  (interactive)
  (let* ((key (eprof--tree-key-at-point))
         (state (if (eq last-command this-command)
                    (pcase eprof--tree-cycle
                      (`collapsed 'hot)
                      (`hot 'all)
                      (_ 'collapsed))
                  'collapsed))
         (root eprof--root)
         (top (mapcar (lambda (child)
                        (cons child (list (eprof-node-func child))))
                      (eprof-node-children root))))
    (clrhash eprof--expanded)
    (pcase state
      (`hot (eprof--tree-expand-below
             top (* 0.01 (eprof-node-total root))))
      (`all (eprof--tree-expand-below top)))
    (setq eprof--tree-cycle state)
    ;; Move to the node at point or its nearest shown caller.
    (when key
      (let ((shown key))
        (let ((ancestor (cdr key)))
          (while ancestor
            (unless (gethash ancestor eprof--expanded)
              (setq shown ancestor))
            (setq ancestor (cdr ancestor))))
        (eprof--tree-render)
        (eprof--tree-goto-key shown)))
    (unless key
      (eprof--tree-render))
    (message "%s" (pcase state
                    (`collapsed "Collapsed")
                    (`hot "Hot paths (callees with 1% or more)")
                    (`all "Expanded all")))))

(defun eprof-tree-parent ()
  "Move to the caller of the node at point."
  (interactive)
  (let ((key (eprof--tree-key-at-point)))
    (when (cdr key)
      (eprof--tree-goto-key (cdr key)))))

(defun eprof-tree-expand-or-next ()
  "Expand the node at point, or if it is expanded, move to its first child."
  (interactive)
  (let ((node (eprof--tree-node-at-point))
        (key (eprof--tree-key-at-point)))
    (cond ((null node) (forward-line 1) (eprof--tree-goto-name))
          ((null (eprof-node-children node)))
          ((gethash key eprof--expanded)
           (forward-line 1)
           (eprof--tree-goto-name))
          (t (eprof-tree-expand)))))

(defun eprof-tree-collapse-or-parent ()
  "Collapse the node at point, or if it is collapsed, move to its caller."
  (interactive)
  (let ((node (eprof--tree-node-at-point))
        (key (eprof--tree-key-at-point)))
    (if (and node (eprof-node-children node)
             (gethash key eprof--expanded))
        (eprof-tree-collapse)
      (eprof-tree-parent))))

(defun eprof-tree-toggle-inverted ()
  "Invert the call tree, or turn it back to top-down."
  (interactive)
  (unless (eq eprof--view 'tree)
    (user-error "Only the main call tree can be inverted"))
  (let ((state (eprof--state)))
    (setf (eprof-state-inverted state)
          (not (eprof-state-inverted state)))
    (clrhash eprof--expanded)
    ;; The top-down tree shows the selected node.
    (unless (eprof-state-inverted state)
      (setq eprof--tree-target (eprof-state-selection state)))
    (eprof--tree-refresh)))

(defun eprof-next-match ()
  "Move to the next function that matches the search."
  (interactive)
  (let ((pos (point)))
    (when (get-text-property pos 'eprof-match)
      (setq pos (or (next-single-property-change pos 'eprof-match)
                    (point-max))))
    (setq pos (text-property-any pos (point-max) 'eprof-match t))
    (if pos
        (progn (goto-char pos) (eprof--tree-goto-name))
      (message "No more matches"))))

(defun eprof-previous-match ()
  "Move to the previous function that matches the search."
  (interactive)
  (let ((pos (line-beginning-position))
        (found nil))
    (while (and (not found) (> pos (point-min)))
      (setq pos (previous-single-property-change pos 'eprof-match nil
                                                 (point-min)))
      (when (get-text-property pos 'eprof-match)
        (setq found pos)))
    (if found
        (progn (goto-char found) (eprof--tree-goto-name))
      (message "No previous match"))))

(defun eprof-call-tree (&optional reload)
  "Show the call tree of the last profile.
Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'tree state))))

;;;;; Flame graph view

(defvar eprof-graph-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map eprof-view-common-map)
    ;; `eprof-flamegraph-mode' has `r' for this, which is a transform
    ;; here.
    (define-key map (kbd "RET") 'eprof-graph-return)
    (define-key map [mouse-1] 'eprof-graph-click)
    ;; Only the graphs of callers and callees zoom: the others have
    ;; transforms instead.
    (pcase-dolist (`(,key . ,command)
                   '(("[" . eprof-flamegraph-back)
                     ("]" . eprof-flamegraph-forward)
                     ("^" . eprof-flamegraph-zoom-out)
                     ("u" . eprof-flamegraph-zoom-out)
                     ("U" . eprof-flamegraph-zoom-reset)))
      (define-key map key `(menu-item "" ,command
                                      :filter eprof--graph-zoom-filter)))
    (define-key map "i" 'eprof-flame-graph-toggle-orientation)
    map)
  "Keymap of `eprof-graph-mode'.
It adds the keys shared by the profile views to flame graphs and stack
charts, overriding some of `eprof-flamegraph-mode''s.")

(define-minor-mode eprof-graph-mode
  "Minor mode for the flame graphs and stack charts of the profile views.
The keys of the other views apply, transforms included.

In the flame graph and stack chart, the frame at point is selected, and
the other views show it too: click a frame, or move to it.  The stack
chart marks every frame of the selected call node.  \\`RET' focuses on
it, a transform that \\[eprof-pop-transform] undoes.  \\`n' and \\`p' move
between frames.

In the graphs of callers and callees, \\`RET' or \\`mouse-1' zooms into a
frame, \\`u' or \\`^' zooms out, \\`U' resets the zoom, and \\`['
and \\`]' go back and forward through zooms.

\\{eprof-graph-mode-map}"
  :lighter " eprof"
  :keymap eprof-graph-mode-map
  (if eprof-graph-mode
      (progn
        (add-hook 'eprof-flamegraph-draw-hook #'eprof--chart-draw-markers
                  nil t)
        (add-hook 'eprof-flamegraph-draw-hook #'eprof--graph-mark-selection
                  nil t)
        (add-hook 'eprof-flamegraph-draw-hook #'eprof--graph-explain-empty
                  nil t)
        (add-hook 'post-command-hook #'eprof--graph-select-at-point nil t))
    (remove-hook 'eprof-flamegraph-draw-hook #'eprof--chart-draw-markers t)
    (remove-hook 'eprof-flamegraph-draw-hook #'eprof--graph-mark-selection t)
    (remove-hook 'eprof-flamegraph-draw-hook #'eprof--graph-explain-empty t)
    (remove-hook 'post-command-hook #'eprof--graph-select-at-point t))
  (dolist (hook '(window-size-change-functions window-buffer-change-functions))
    (if eprof-graph-mode
        (add-hook hook #'eprof--graph-resized nil t)
      (remove-hook hook #'eprof--graph-resized t))))

(defvar eprof-flamegraph--frame-positions)
(defvar eprof--chart-layout)
(defvar eprof--spot-nodes)

(defun eprof--graph-explain-empty ()
  "If the flame graph or stack chart has no frames, say why."
  (when (and (memq eprof--view '(flamegraph stack-chart))
             (length= eprof-flamegraph--frame-positions 0))
    (let ((state (eprof--state))
          (inhibit-read-only t))
      (erase-buffer)
      (insert (eprof--no-samples-text
               state (and (eq eprof--view 'stack-chart)
                          (eprof--timeline-thread state))))
      (goto-char (point-min)))))

(defun eprof--graph-zoom-filter (command)
  "Return COMMAND in the graphs of callers and callees, which zoom.
Elsewhere, the key is undefined: the flame graph and stack chart focus
with transforms instead."
  (if (memq eprof--view '(callers callees)) command 'undefined))

(defun eprof-graph-return ()
  "In the flame graph or stack chart, focus on the call node at point.
In the graphs of callers and callees, zoom into the frame at point."
  (interactive)
  (if (memq eprof--view '(flamegraph stack-chart))
      (call-interactively #'eprof-focus-subtree)
    (call-interactively #'eprof-flamegraph-zoom)))

(defun eprof-graph-click (event)
  "In the flame graph or stack chart, select the frame clicked.
In the graphs of callers and callees, zoom into it."
  (interactive "e")
  (if (memq eprof--view '(flamegraph stack-chart))
      (mouse-set-point event)
    (eprof-flamegraph-zoom event)))
(declare-function eprof-flamegraph--draw "eprof-flamegraph"
                  (&optional point))
(declare-function eprof-flamegraph--frame "eprof-flamegraph" t t)

(defvar-local eprof--graph-width nil
  "The width, in pixels, of the window that the graph was drawn for.")

(defun eprof--graph-window-width ()
  "Return the width of the window that graphs are drawn for, or nil."
  (let ((window (get-buffer-window nil t)))
    (and window (window-body-width window t))))

(defun eprof--graph-redraw ()
  "Draw the current buffer's graph again, to fit its window.
Keep its zoom, point, scrolling and highlighted frames."
  (let ((node (eprof-flamegraph-node-at-point))
        (starts (mapcar (lambda (window)
                          (cons window (line-number-at-pos
                                        (window-start window))))
                        (get-buffer-window-list nil nil t))))
    (eprof--with-less-gc
      (eprof-flamegraph--draw (point)))
    (setq eprof--graph-width (eprof--graph-window-width))
    (when eprof--spot-nodes
      (eprof--graph-show-node eprof--spot-nodes))
    ;; Narrow frames are not drawn, so positions change.  If the one at
    ;; point is gone, go to its nearest caller.
    (let ((pos nil))
      (while (and node (not pos))
        (setq pos (cl-find node eprof-flamegraph--frame-positions
                           :key (lambda (pos)
                                  (save-excursion
                                    (goto-char pos)
                                    (eprof-flamegraph-node-at-point))))
              node (profiler-calltree-parent node)))
      (when pos (goto-char pos)))
    (setq eprof--selection-point (point))
    (cl-loop for (window . line) in starts
             do (set-window-point window (point))
                (set-window-start window
                                  (save-excursion
                                    (goto-char (point-min))
                                    (forward-line (1- line))
                                    (point))
                                  t)
                (eprof-flamegraph--align-bottom window))))

(defun eprof--graph-resized (window)
  "Redraw the graph in WINDOW if the window's width changed."
  (when (windowp window)
    (with-current-buffer (window-buffer window)
      (when (and eprof-graph-mode
                 (eq window (get-buffer-window nil t)))
        ;; Under the timeline, a chart is as wide as it.
        (when (eq eprof--view 'stack-chart)
          (eprof--chart-align eprof--state))
        (unless (or eprof--chart-layout
                    (eql eprof--graph-width
                         (eprof--graph-window-width)))
          (eprof--graph-redraw))))))

(defun eprof--calltree-function (node)
  "Return the function id of NODE, a `profiler-calltree' node."
  (eprof--entry-function (profiler-calltree-entry node)))

(defun eprof--entry-function (entry)
  "Return the function id of ENTRY, the name of a `profiler-calltree' node.
`eprof--calltree' records it in a text property, as the names
shown may not be the functions' own.  Return nil for a GC pause."
  (or (get-text-property 0 'eprof-function entry)
      (unless (get-text-property 0 'eprof-gc entry)
        (gethash entry (eprof-profile-names (eprof--profile))))))

(defun eprof--calltree-entry (profile f names)
  "Return the entry of a node of function F of PROFILE, for flame graphs.
It is nil for a gap, whose F is nil.  Many nodes can have the same
function: NAMES is a hash table for them to share its name."
  (cond ((null f) nil)
        ((gethash f names))
        (t (puthash f (if (eq f :gc)
                          (propertize "GC" 'eprof-gc t)
                        (propertize (eprof--display-name profile f)
                                    'eprof-function f))
                    names))))

(defun eprof--calltree (root)
  "Convert the call tree ROOT into a `profiler-calltree', for flame graphs."
  (require 'profiler)
  (let* ((profile (eprof--profile))
         (top (profiler-make-calltree))
         (names (make-hash-table :test 'eql))
         (todo (list (cons root top))))
    (while todo
      (let* ((item (pop todo)) (node (car item)) (calltree (cdr item))
             (children '()))
        (dolist (child (eprof-node-children node))
          (let ((c (profiler-make-calltree
                    :entry (eprof--calltree-entry
                            profile (eprof-node-func child) names)
                    :count (eprof-node-total child)
                    :parent calltree)))
            (push c children)
            (push (cons child c) todo)))
        (setf (profiler-calltree-children calltree) (nreverse children))))
    top))

(defun eprof--hash-color (name low high)
  "Return a color for NAME, with each channel between LOW and HIGH.
LOW and HIGH are lists of red, green and blue values."
  (let ((h (abs (sxhash name))))
    (apply #'format "#%02x%02x%02x"
           (cl-mapcar (lambda (lo hi)
                        (prog1 (+ lo (% h (1+ (- hi lo))))
                          (setq h (/ h 7))))
                      low high))))

(defun eprof--flamegraph-color-function ()
  "Return a `eprof-flamegraph-color-function' for the profile views.
Foreign and assembly frames are purple, as in the Firefox Profiler, and
frames that do not match the search, if any, are grey."
  (let ((profile (eprof--profile))
        (flags (eprof--search-flags)))
    (lambda (_node name)
      (let ((f (eprof--entry-function name)))
        (cond ((get-text-property 0 'eprof-gc name) "#ff9f66")
              ((null f) nil)
              ((and flags (not (eprof--flag flags f)))
               "#d0d0d0")
              ((memq (eprof--function-kind profile f)
                     '(:foreign :assembly))
               (eprof--hash-color name '(170 140 225) '(200 175 255)))
              ((eq (eprof--function-kind profile f) :group)
               (eprof--hash-color name '(120 190 230) '(160 220 255)))
              ((eq (eprof--function-kind profile f) :unknown)
               "#b8b8b8"))))))

(defun eprof--graph-title (state)
  "Return the title of the graph of STATE in the current buffer."
  (let* ((window (get-buffer-window (current-buffer)))
         ;; Leave room for what eprof-flamegraph adds to the title.
         (width (and window (- (window-total-width window) 36))))
    (cl-flet ((selected-name ()
                (let ((selected (eprof-state-selected state)))
                  (and selected
                       (eprof--display-name (eprof-state-profile state)
                                            selected)))))
      (pcase eprof--view
        (`flamegraph
         (concat (eprof--header-menu "Flame graph" 'view) " · "
                 (eprof--breadcrumbs state (and width (- width 14)))))
        (`stack-chart
         (concat (eprof--header-menu "Stack chart" 'view) " · "
                 (eprof--breadcrumbs state (and width (- width 34))
                                     (eprof--timeline-thread state))
                 (and (eprof--chart-gaps-p state)
                      (propertize " · gaps: no samples" 'face 'shadow))))
        (`callers (format "Callers of %s" (selected-name)))
        (`callees (format "Callees of %s" (selected-name)))))))

(defun eprof--graph-function (node)
  "Return the function of NODE, of a graph, or signal an error."
  (or (eprof--calltree-function node)
      (user-error "This is a garbage collection")))

(defun eprof--graph-go-to-selection ()
  "Mark the selected call node in the current graph, and show it."
  (let ((selected (and (memq eprof--view '(flamegraph stack-chart))
                       (eprof--graph-mark-selection))))
    (when selected
      (goto-char selected))
    (setq eprof--selection-point (point))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point))
      (eprof-flamegraph--align-bottom window)
      ;; Rather the selection than the root row in view.
      (unless (pos-visible-in-window-p (point) window)
        (with-selected-window window
          (recenter))))))

(defun eprof--flamegraph-refresh ()
  "Rebuild and redraw the flame graph or stack chart in the current buffer."
  (let* ((state (eprof--state))
         (view eprof--view)
         (profile (eprof-state-profile state))
         (chart (eq view 'stack-chart)))
    ;; Before drawing, so that the hook that draws the rest runs, and the
    ;; chart lines up with the timeline at once.  Setting the major mode
    ;; kills local variables.
    (unless (derived-mode-p 'eprof-flamegraph-mode)
      (eprof-flamegraph-mode)
      (setq eprof--view view)
      (eprof--setup-buffer state))
    (eprof-graph-mode 1)
    (when (and chart (eprof--part-window state nil t))
      (let ((layout (eprof--strip-layout state)))
        (unless (equal layout eprof--chart-layout)
          (eprof--chart-set-layout layout))))
    (eprof-flamegraph-show
     (if chart
         (eprof--chart-graph-start state)
       (eprof--calltree (eprof--tree-build)))
     :buffer (current-buffer)
     :display nil
     :sort (not chart)
     :unit (cond (chart #'eprof--format-time)
                 ((eq (eprof-profile-unit profile) 'bytes)
                  #'eprof--format-bytes)
                 (t "samples"))
     :title (eprof--graph-title state)
     :orientation (pcase view
                    (`callers 'bottom-up)
                    (`flamegraph eprof-flame-graph-orientation)
                    (_ 'top-down))
     :frames-function (and chart #'eprof--chart-frames)
     :color-function (eprof--flamegraph-color-function)
     :describe-function
     (lambda (node) (eprof-describe-function (eprof--graph-function node)))
     :find-source-function
     (lambda (node) (eprof--show-source (eprof--graph-function node))))
    (setq eprof--spot-nodes nil
          eprof--graph-width (eprof--graph-window-width))
    (when (memq view '(flamegraph stack-chart))
      (eprof--graph-show-node (eprof--graph-spot-nodes state) t))
    (eprof--graph-go-to-selection)))

(defun eprof-flame-graph-toggle-orientation ()
  "Draw the flame graph top-down or bottom-up.
See `eprof-flame-graph-orientation'."
  (interactive)
  (setq eprof-flame-graph-orientation
        (if (eq eprof-flame-graph-orientation 'bottom-up)
            'top-down
          'bottom-up))
  (message "Flame graph drawn %s" eprof-flame-graph-orientation)
  (dolist (buffer (eprof--buffers))
    (when (eq (buffer-local-value 'eprof--view buffer) 'flamegraph)
      (with-current-buffer buffer
        (eprof--flamegraph-refresh)))))

(defun eprof-flame-graph (&optional reload)
  "Show the flame graph of the last profile.
Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'flamegraph state))))

;;;;; Stack chart view

(cl-defstruct (eprof-chart-graph
               (:constructor eprof--make-chart-graph (chart range top))
               (:copier nil))
  "The stack chart in a buffer: the time RANGE of the `eprof-chart' CHART.
TOP is its root, as a `profiler-calltree'.  The calls drawn, or looked
for, are in the hash table CALLS, by depth and index, so that point and
what is highlighted can be found after drawing again.  NAMES is as for
`eprof--calltree-entry'."
  chart range top
  (calls (make-hash-table :test 'equal))
  (names (make-hash-table :test 'eql)))

(defvar-local eprof--chart-graph nil
  "The `eprof-chart-graph' of the stack chart in the current buffer.")

(defun eprof--chart-graph-start (state)
  "Make the current buffer's graph one of STATE's stack chart.
Return its root, a `profiler-calltree' with just the time shown."
  (require 'profiler)
  (let ((top (profiler-make-calltree))
        (range (eprof--chart-range state)))
    (setf (profiler-calltree-children top)
          (list (profiler-make-calltree :count (- (cdr range) (car range))
                                        :parent top)))
    (setq eprof--chart-graph
          (eprof--make-chart-graph (eprof--chart state) range top))
    top))

(defun eprof--chart-calltree (depth index)
  "Return the `profiler-calltree' of a call of the stack chart.
It is number INDEX of those at DEPTH."
  (let* ((graph eprof--chart-graph)
         (calls (eprof-chart-graph-calls graph))
         (key (cons depth index)))
    (or (gethash key calls)
        (pcase-let* ((chart (eprof-chart-graph-chart graph))
                     (`(,from . ,to) (eprof-chart-graph-range graph))
                     (`(,starts ,ends ,functions)
                      (aref (eprof-chart-rows chart) depth))
                     (start (aref starts index)))
          (puthash key
                   (profiler-make-calltree
                    :entry (eprof--calltree-entry
                            (eprof--profile) (aref functions index)
                            (eprof-chart-graph-names graph))
                    :count (- (min to (aref ends index)) (max from start))
                    :parent (if (= depth 0)
                                (eprof-chart-graph-top graph)
                              (eprof--chart-calltree
                               (1- depth)
                               (eprof--chart-call-at chart (1- depth)
                                                     start))))
                   calls)))))

(defun eprof--chart-frames (width)
  "Return the frames of the stack chart to draw in WIDTH pixels.
This is an `eprof-flamegraph-frames-function'."
  (cl-loop for (depth index start length)
           in (eprof--chart-visible (eprof-chart-graph-chart
                                     eprof--chart-graph)
                                    (eprof-chart-graph-range
                                     eprof--chart-graph)
                                    width)
           collect (eprof-flamegraph--frame
                    :node (eprof--chart-calltree depth index)
                    :depth depth :start start :width length)))

(defvar-local eprof--chart-layout nil
  "The (MARGIN . COLUMNS) that the stack chart is drawn with, or nil.
See `eprof--chart-align'.")

(defvar eprof-flamegraph-width)

(defun eprof--chart-gaps-p (state)
  "Whether STATE's stack chart has gaps worth mentioning."
  (let ((range (eprof--chart-range state)))
    (> (eprof--chart-idle-time (eprof--chart state) range)
       (* 0.01 (- (cdr range) (car range))))))

(defun eprof--chart-set-layout (layout)
  "Give the current buffer's stack chart the LAYOUT (MARGIN . COLUMNS).
MARGIN is the width of its left margin.  If LAYOUT is nil, the chart has
no margin and is as wide as its window."
  (setq eprof--chart-layout layout)
  (setq-local left-margin-width (or (car layout) 0))
  (dolist (window (get-buffer-window-list nil nil t))
    (set-window-margins window (car layout) (cdr (window-margins window))))
  (if layout
      (setq-local eprof-flamegraph-width (cdr layout))
    (kill-local-variable 'eprof-flamegraph-width)))

(defun eprof--strip-layout (state)
  "Return the (LABEL-WIDTH . COLUMNS) of the timeline above STATE's main window.
Charts there use them, to line up with it.  Return nil if it isn't
shown, or is not as wide as that window."
  (let ((window (eprof--part-window state nil t))
        (above (eprof--part-window state 'timeline t)))
    (when (and window above
               (= (window-total-width window) (window-total-width above)))
      (with-current-buffer (window-buffer above)
        (and (> eprof--strip-columns 0)
             (cons eprof--strip-label-width eprof--strip-columns))))))

(defun eprof--chart-align (state)
  "Line up STATE's stack chart, if it is shown, with the timeline above."
  (let ((chart (eprof--part-buffer state)))
    (when (and (eprof--part-window state nil t)
               (eq (buffer-local-value 'eprof--view chart) 'stack-chart)
               (with-current-buffer chart
                 (derived-mode-p 'eprof-flamegraph-mode)))
      (let ((layout (eprof--strip-layout state)))
        (with-current-buffer chart
          (unless (equal layout eprof--chart-layout)
            (eprof--chart-set-layout layout)
            (eprof--graph-redraw)))))))

(defun eprof-stack-chart (&optional reload)
  "Show the stack chart of the last profile, as in the Firefox Profiler.
The stack chart is a timeline of one thread: each box is a call, as wide
as the time it lasted, under its caller.  It shows the selected thread
(see `eprof-select-thread'), or else the busiest one.  Under the
timeline (\\<eprof-view-common-map>\\[eprof-timeline]), it lines up with it.

A sample stands for the time since the one before.  But when profiling
CPU time, a thread has no samples while it waits, and there the chart is
blank.  Profile wall-clock time to see what it was waiting for.  It is
also blank where samples were filtered out.

The stack chart needs to know when each sample was taken, which not
every profiler records.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload
   (lambda (state)
     (unless (eprof--times-known-p (eprof-state-profile state))
       (user-error "%s" (eprof--no-times-text state "The stack chart")))
     (eprof--show 'stack-chart state))))

;;;;; Function descriptions

(defvar eprof--describe-origin nil
  "The window of the profile view from which a function was last described.")

(defun eprof--describe-callers-callees (f)
  "Leave the description of F for its callers and callees.
Quit the help window, and show them from the profile view
that the description came from, as \\[eprof-callers-and-callees] would there."
  (let* ((state (eprof--state))
         (help (get-buffer-window (help-buffer)))
         (ours (lambda (window)
                 (and (window-live-p window)
                      (buffer-local-value 'eprof--view
                                          (window-buffer window))
                      (eq (buffer-local-value 'eprof--state
                                              (window-buffer window))
                          state)))))
    (when help
      (quit-window nil help))
    (let ((window (if (funcall ours eprof--describe-origin)
                      eprof--describe-origin
                    (cl-find-if ours (window-list)))))
      (if window
          (select-window window)
        (pop-to-buffer (eprof--state-buffer state)))
      (with-current-buffer (window-buffer)
        (eprof--show-callers-callees f)))))

(defun eprof-describe-function (f)
  "Describe function F of the profile: where it is and what it costs.
Interactively, describe the function at point."
  (interactive (list (eprof--function-at-point)))
  ;; Links in the description describe other functions from the help
  ;; window: remember the profile view they all came from.
  (when eprof--view
    (setq eprof--describe-origin (selected-window)))
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (samples (eprof--samples state))
         (grand-total (eprof--samples-total samples))
         (table (eprof--function-table
                 samples (length (eprof-profile-functions profile))))
         (self (aref (car table) f))
         (total (aref (cdr table) f)))
    (cl-flet ((top (tree)
                ;; The top-level node of TREE is F itself.
                (cl-loop for child in (let ((node (car (eprof-node-children
                                                        tree))))
                                        (and node
                                             (eprof-node-children node)))
                         repeat 10
                         do (insert (format "  %9s %6.1f%%  "
                                            (eprof--format-count
                                             profile (eprof-node-total child))
                                            (eprof--percent
                                             (eprof-node-total child)
                                             (max 1 total))))
                            (insert-text-button
                             (eprof--display-name
                              profile (eprof-node-func child))
                             'action (let ((g (eprof-node-func child)))
                                       (lambda (_)
                                         (eprof-describe-function g)))
                             'follow-link t)
                            (insert "\n"))))
      (with-help-window (help-buffer)
        (with-current-buffer standard-output
          (insert (propertize (eprof--display-name profile f)
                              'face 'bold)
                  "\n\n")
          (insert (format "%-8s %s\nKind:    %s\n\n"
                          (concat (capitalize
                                   (eprof-profile-group-label profile))
                                  ":")
                          (or (eprof--function-group profile f) "none")
                          (substring (symbol-name
                                      (eprof--function-kind profile f))
                                     1)))
          (insert (format "Total: %s (%.1f%%)\nSelf:  %s (%.1f%%)\n"
                          (eprof--count-text profile total)
                          (eprof--percent total grand-total)
                          (eprof--count-text profile self)
                          (eprof--percent self grand-total)))
          (when (or (eprof-state-transforms state)
                    (eprof--range state))
            (insert (if (eprof-state-transforms state)
                        "\nThese counts are after the transforms: "
                      "\nThese counts are for a time range: ")
                    (eprof--breadcrumbs state) "\n"))
          (insert "\nCallers, as a share of its total samples:\n")
          (top (eprof--callers-tree samples f))
          (insert "\nCallees:\n")
          (top (eprof--callees-tree samples f))
          (insert "\n")
          (insert-text-button "Callers and callees"
                              'action (lambda (_) (eprof--describe-callers-callees f))
                              'follow-link t)
          (insert "   ")
          (insert-text-button "Source"
                              'action (lambda (_) (eprof--show-source f))
                              'follow-link t)
          (insert "\n")))
      ;; Its buttons need the profile.
      (with-current-buffer (help-buffer)
        (setq eprof--state state)))))

;;;;; Function list view

(defvar-local eprof--table-sort 'self
  "Column the function table is sorted by: `self', `total' or `name'.")

(defvar eprof-table-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'eprof-table-select)
    (define-key map (kbd "SPC") 'eprof-table-select)
    (define-key map [mouse-2] 'eprof-table-mouse-select)
    (define-key map "O" 'eprof-table-cycle-sort)
    (define-key map (kbd "TAB") 'next-line)
    (define-key map [backtab] 'previous-line)
    (define-key map "g" 'eprof-table-redisplay)
    map))

(define-derived-mode eprof-table-mode eprof-view-mode
  "eprof-functions"
  "Mode for the function list, as in speedscope's sandwich view.

Each line shows a function's self samples, where it was the innermost
frame, and its total samples, with it anywhere on the stack.
\\[eprof-table-select] shows a function's callers above its callees, all calls
merged, or hides them if they are shown already.  These are flame graphs,
or call trees after \\[eprof-toggle-callers-callees-graphs]; in either, \\[eprof-callers-and-callees] selects the function at
point in turn.

The transforms of the call tree apply to the function at point too.

\\{eprof-table-mode-map}")

(defun eprof--table-columns ()
  "Return the format of the function table's columns: self, %, total, %."
  (let ((w (eprof--count-width)))
    (format "%%%ds %%6s %%%ds %%6s  " w w)))

(defun eprof--table-refresh ()
  "Redisplay the function table, keeping point on the same function."
  (let* ((inhibit-read-only t)
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (samples (eprof--samples state))
         (grand-total (eprof--samples-total samples))
         (nfunctions (length (eprof-profile-functions profile)))
         (table (eprof--function-table samples nfunctions))
         (self (car table))
         (total (cdr table))
         (flags (eprof--search-flags))
         (selected (eprof-state-selected state))
         (stripe (eprof--stripe-face))
         (columns (eprof--table-columns))
         (old-function (get-text-property (point) 'eprof-function))
         (old-line (line-number-at-pos))
         (ids '()))
    (dotimes (f nfunctions)
      (when (and (> (aref total f) 0)
                 (or (null flags) (eprof--flag flags f)))
        (push f ids)))
    (setq ids
          (sort ids
                (pcase eprof--table-sort
                  (`self (lambda (a b)
                           (or (> (aref self a) (aref self b))
                               (and (= (aref self a) (aref self b))
                                    (> (aref total a) (aref total b))))))
                  (`total (lambda (a b) (> (aref total a) (aref total b))))
                  (`name (lambda (a b)
                           (string< (eprof--function-name profile a)
                                    (eprof--function-name profile b)))))))
    (erase-buffer)
    ;; The column titles are in the header line.
    (when (null ids)
      (insert (if samples
                  "  No samples\n"
                (eprof--no-samples-text state))))
    (eprof--setup-lines)
    (cl-loop
     for f in ids
     for line from 1
     do
      (let ((start (point))
            (face (eprof--name-face profile f)))
        (insert (propertize
                 (format columns
                         (eprof--format-count profile (aref self f))
                         (format "%5.1f%%" (eprof--percent (aref self f)
                                                                 grand-total))
                         (eprof--format-count profile (aref total f))
                         (format "%5.1f%%" (eprof--percent (aref total f)
                                                                 grand-total)))
                 'face 'eprof-number-face)
                (propertize (eprof--display-name profile f)
                            'face face
                            'mouse-face 'highlight
                            'help-echo "mouse-2: show callers and callees")
                "\n")
        (add-text-properties start (point) (list 'eprof-function f))
        (when (and stripe (cl-evenp line))
          (add-face-text-property start (point) stripe t))
        (when (eql f selected)
          (let ((overlay (make-overlay start (point))))
            (overlay-put overlay 'face 'eprof-selected-face)
            (overlay-put overlay 'evaporate t)))))
    (let ((pos (and old-function
                    (text-property-any (point-min) (point-max)
                                       'eprof-function old-function))))
      (goto-char (point-min))
      (if pos
          (goto-char pos)
        (forward-line (1- old-line))))))

(defun eprof--show-point ()
  "Show point in the current buffer's windows, in the middle."
  (when (bound-and-true-p hl-line-mode)
    (hl-line-highlight))
  (let ((pos (point)))
    (dolist (window (get-buffer-window-list nil nil t))
      (with-selected-window window
        (goto-char pos)
        (recenter)))))

(defun eprof--table-goto-function (f)
  "Go to function F's line in the function table, if it has one."
  (let ((pos (text-property-any (point-min) (point-max)
                                'eprof-function f)))
    (when pos
      (goto-char pos)
      (eprof--show-point))))

(defun eprof-table-redisplay ()
  "Redisplay the function table."
  (interactive)
  (eprof--table-refresh))

(defun eprof-table-cycle-sort ()
  "Sort the function table by the next column."
  (interactive)
  (setq eprof--table-sort
        (pcase eprof--table-sort
          (`self 'total) (`total 'name) (_ 'self)))
  (message "Sorted by %s" eprof--table-sort)
  (eprof--table-refresh))

(defun eprof--callers-callees-shown (state)
  "Return the function of STATE whose callers and callees are on screen."
  (and (eprof--part-window state 'callers)
       (eprof-state-selected state)))

(defun eprof--hide-callers-callees (state)
  "Show just STATE's function list, without any callers and callees."
  (setf (eprof-state-selected state) nil)
  (eprof--show 'table state))

(defun eprof-table-select ()
  "Show the callers and callees of the function at point, or hide them.
Hide them if they are already those of that function."
  (interactive)
  (let ((state (eprof--state))
        (f (eprof--function-at-point)))
    (if (and f (eql f (eprof--callers-callees-shown state)))
        (eprof--hide-callers-callees state)
      (eprof--show-callers-callees f))))

(defun eprof-table-mouse-select (event)
  "Show the callers and callees of the function clicked on."
  (interactive "e")
  (mouse-set-point event)
  (eprof--show-callers-callees (eprof--function-at-point)))

(defvar eprof--side-trees nil
  "Whether to show callers and callees as call trees, not flame graphs.")

(defun eprof--callers-callees-buffers (state)
  "Return STATE's buffers for a function's callers and callees.
They are (TABLE CALLERS CALLEES).
TABLE is STATE's main buffer, which this makes show the function table."
  (let ((table (eprof--state-buffer state)))
    (with-current-buffer table
      (eprof--set-view 'table))
    (cons table
          (mapcar (lambda (part)
                    (let ((buffer (eprof--state-buffer state part)))
                      (with-current-buffer buffer
                        (setq eprof--view part))
                      buffer))
                  '(callers callees)))))

(defun eprof--callers-callees-layout (table callers callees)
  "Show the TABLE buffer next to the CALLERS buffer above CALLEES.
Use the selected window for TABLE, splitting it as needed, unless the
three are already displayed.  Return TABLE's window."
  (let ((table-window (get-buffer-window table)))
    (unless (and table-window
                 (get-buffer-window callers)
                 (get-buffer-window callees))
      (setq table-window (selected-window))
      (dolist (buffer (list callers callees))
        (let ((window (get-buffer-window buffer)))
          (when (and window (not (eq window table-window)))
            (delete-window window))))
      (switch-to-buffer table)
      (condition-case nil
          (let* ((side (if (>= (window-total-width table-window) 160)
                           'right
                         'below))
                 (graphs (split-window table-window nil side))
                 (below (split-window graphs nil 'below)))
            (set-window-buffer graphs callers)
            (set-window-buffer below callees))
        (error
         (display-buffer callers)
         (display-buffer callees))))
    table-window))

(defun eprof--show-callers-callees (f)
  "Show the callers and callees of function F beside the function list.
From the callers or callees, or another view of the profile, use the
main buffer's window."
  (when f
    (let* ((state (eprof--state))
           (main (get-buffer-window (eprof--state-buffer state))))
      (setf (eprof-state-selected state) f)
      (when (and main (eq eprof--state state)
                 (memq eprof--view '(callers callees timeline)))
        (select-window main)))
    (cl-destructuring-bind (table callers callees)
        (eprof--callers-callees-buffers (eprof--state))
      (let ((window (eprof--callers-callees-layout table callers callees)))
        (dolist (buffer (list table callers callees))
          (with-current-buffer buffer
            (eprof--refresh)))
        (with-current-buffer table
          (let ((pos (text-property-any (point-min) (point-max)
                                        'eprof-function f)))
            (when pos
              (goto-char pos)
              (set-window-point window pos)))))
      (eprof--strip-show (buffer-local-value 'eprof--state
                                                   table)))))

(defun eprof--side-graphs-p ()
  "Whether callers and callees are shown as flame graphs."
  (not eprof--side-trees))

(defvar-local eprof--side-shown nil
  "The function whose callers or callees the buffer's tree shows.")

(defun eprof--side-refresh ()
  "Redisplay the callers or callees in the current buffer.
Draw them as `eprof--side-graphs-p' says, changing the
buffer's mode if needed.  A tree of another function, or one replacing
a flame graph, starts at its first line."
  (let ((view eprof--view)
        (selected (eprof-state-selected (eprof--state))))
    (if (eprof--side-graphs-p)
        (eprof--flamegraph-refresh)
      (unless (derived-mode-p 'eprof-tree-mode)
        (eprof-tree-mode)
        (setq eprof--view view)
        (eprof--setup-buffer (eprof--state)))
      (unless (eq selected eprof--side-shown)
        (goto-char (point-min)))
      (eprof--tree-refresh)
      (unless (eq selected eprof--side-shown)
        (setq eprof--side-shown selected)
        (goto-char (point-min))
        (when (get-text-property (point) 'eprof-key)
          (eprof--tree-goto-name)
          ;; Undo the shift to the hot path's end that refreshing made.
          (let ((window (get-buffer-window nil t)))
            (when window
              (eprof--tree-follow-point window))))
        (dolist (window (get-buffer-window-list nil nil t))
          (set-window-start window (point-min))
          (set-window-point window (point)))))))

(defun eprof-toggle-callers-callees-graphs ()
  "Show the callers and callees of functions as trees or flame graphs."
  (interactive)
  (setq eprof--side-trees (not eprof--side-trees))
  (message "Callers and callees are shown as %s"
           (if eprof--side-trees "call trees" "flame graphs"))
  (dolist (state (delete-dups
                  (mapcar (lambda (buffer)
                            (buffer-local-value 'eprof--state buffer))
                          (eprof--buffers))))
    (let ((selected (eprof-state-selected state))
          (table (eprof--part-buffer state))
          (callers (eprof--part-buffer state 'callers)))
      (when (and selected table callers (get-buffer-window table))
        (with-selected-window (get-buffer-window table)
          (with-current-buffer table
            (eprof--show-callers-callees selected)))))))

(defun eprof-callers-and-callees ()
  "Show the callers and callees of the function at point, or hide them.
They appear beside the function list.  Hide them if they are already
those of the function at point, or if there is none there."
  (interactive)
  (let* ((state (eprof--state))
         (shown (eprof--callers-callees-shown state))
         (f (plist-get (eprof--context) :function)))
    (if (and shown (or (null f) (eql f shown)))
        (eprof--hide-callers-callees state)
      (eprof--show-callers-callees (eprof--function-at-point)))))

(defun eprof-function-list (&optional reload)
  "Show the functions of the last profile, with their self and total samples.
\\<eprof-table-mode-map>\\[eprof-table-select] there shows or hides a function's callers and callees, and
this command hides them.  From another view, go to the function at point.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (let ((f (and eprof--view eprof--state (not reload)
                (let ((context (eprof--context)))
                  ;; Graphs start with point on the outermost frame.
                  (unless (equal (length (plist-get context :path)) 1)
                    (plist-get context :function))))))
    (eprof--call-with-profile
     reload
     (lambda (state)
       (setf (eprof-state-selected state) nil)
       (with-current-buffer (eprof--show 'table state)
         (when f
           (eprof--table-goto-function f)))))))

;;;;; Timeline
;;;
;;; As in the Firefox Profiler, a strip above the other views shows each
;;; thread's CPU usage over time, if the profiler recorded when samples were
;;; taken.  Selecting a time range in it previews the range: the views
;;; show only its samples.  Zooming into the selection commits it, and
;;; the strip shows just that range, where one can select again.
;;;
;;; Each thread is a line, and each column of it a slice of time, so
;;; that point is always at a thread and a time.  Moving it, by clicking
;;; or with the usual keys, marks that spot: this filters nothing, but
;;; moves the views to what the thread was doing then.  Scrolling moves
;;; point too, but not the spot.

(defvar-local eprof--strip-columns 0
  "The number of columns, that is slices of time, in the timeline.")

(defvar-local eprof--strip-label-width 0
  "The column where the timeline's slices start, after the thread names.")

(defvar-local eprof--strip-usage nil
  "Cache of the timeline's CPU usage: (KEY . USAGE).
KEY is the arguments of `eprof--cpu-usage', whose value USAGE is.")

(defvar-local eprof--strip-anchor nil
  "The slice where the selection being made with the keyboard starts.")

(defvar-local eprof--strip-overlays nil
  "The overlays that show the timeline's selection.")

(defvar-local eprof--strip-position nil
  "Where point was after the last command, as (THREAD SLICE).")

(defvar-local eprof--strip-spot nil
  "The spot marked in the timeline, as (THREAD . TIME-RANGE), or nil.")

(defvar-local eprof--strip-spot-overlay nil
  "The overlay that shows the spot.")

(defvar-local eprof--strip-spot-label nil
  "What the spot's thread was doing then, for the header line.")

(defvar-local eprof--strip-spot-usage nil
  "The share of a CPU that the spot's thread used then.")

(defvar-local eprof--strip-preview-usage nil
  "Cache of the CPU usage in the selected time range: (KEY . USAGE).
KEY is the arguments of `eprof--average-usage'.")

(defvar-local eprof--strip-extend-anchor nil
  "The slice where the selection made with shifted arrow keys starts.")

(defvar eprof--strip-timer nil
  "Timer that updates the views after the timeline's selection changes.")

(defconst eprof--strip-bars " ▁▂▃▄▅▆▇"
  "Characters for CPU usage, from none to all of a CPU.
The full block is not one, to keep the lines of two busy threads apart.")

(defun eprof--cpu-usage (profile range columns)
  "Return how busy PROFILE's threads were in RANGE, split in COLUMNS slices.
The result is a vector, indexed by thread, of vectors with the share of
each slice that the thread spent running, from 0.0 to 1.0.

The CPU time between two samples of a thread is spread evenly over the
time that the second one stands for: see `eprof--sample-start'.
But if it includes GC, what doesn't fit in the rest was used by the GC.
A thread's first sample stands for one sampling interval."
  (let* ((threads (eprof--thread-samples profile))
         (interval (* 1e6 (or (eprof-profile-interval profile) 0.01)))
         (start (float (car range)))
         (slice (/ (- (cdr range) start) columns))
         (usage (make-vector (length threads) nil)))
    (dotimes (thread (length threads))
      (let ((slices (make-vector columns 0.0))
            (last-time nil) (last-cpu nil))
        (cl-loop
         for (nil time cpu) across (aref threads thread)
         do (let* ((from (float (if last-time
                                        (eprof--sample-start
                                         profile time cpu last-time last-cpu)
                                      (- time interval))))
                   (elapsed (- time from))
                   (ran (if (and cpu last-cpu)
                            (max 0 (- cpu last-cpu))
                          (min elapsed interval))))
              (when (and (> elapsed 0) (> time start) (< from (cdr range)))
                (let* ((pauses (eprof--pauses-between profile from time))
                       (paused (cl-loop for (a . b) in pauses sum (- b a)))
                       (running (- elapsed paused)))
                  (cl-flet ((spread (from to ran length)
                              (let ((share (min 1.0 (/ ran (float length)))))
                                (cl-loop
                                 for i from (max 0 (floor (- from start) slice))
                                 to (min (1- columns)
                                         (floor (- to start) slice))
                                 for left = (+ start (* i slice))
                                 for overlap = (- (min to (+ left slice))
                                                  (max from left))
                                 when (> overlap 0)
                                 do (aset slices i
                                          (min 1.0 (+ (aref slices i)
                                                      (* share
                                                         (/ overlap
                                                            slice)))))))))
                    (if (null pauses)
                        (spread from time ran elapsed)
                      (cl-loop for (a . b) in (eprof--running-ranges
                                               profile from time)
                               do (spread a b (min ran running) running))
                      (when (> ran running)
                        (cl-loop for (a . b) in pauses
                                 do (spread a b (- ran running) paused)))))))
              (setq last-time time
                    last-cpu cpu)))
        (aset usage thread slices)))
    usage))

(defconst eprof--strip-gc-share 0.25
  "The share of a slice of time spent in GC from which to mark it.")

(defun eprof--paused-shares (profile range columns)
  "Return the share of each of COLUMNS slices of RANGE spent in GC."
  (let ((slice (/ (- (cdr range) (car range)) (float columns))))
    (vconcat (cl-loop for i below columns
                      for start = (+ (car range) (* i slice))
                      collect (/ (eprof--paused-time profile start
                                                           (+ start slice))
                                 slice)))))

(defun eprof--gc-label (state)
  "Return how much of the time that STATE's views show was spent in GC.
It is for the header line, and is empty if that was nothing, or unknown."
  (let* ((profile (eprof-state-profile state)))
    (if (zerop (length (eprof--pauses profile)))
        ""
      (let* ((range (eprof--chart-range state))
             (paused (eprof--paused-time profile (car range)
                                               (cdr range))))
        (if (zerop paused)
            ""
          (propertize
           (format " · GC %s (%d%%)" (eprof--format-time paused)
                   (round (* 100.0 paused) (- (cdr range) (car range))))
           'help-echo "Time in garbage collection, when there are no \
samples"))))))

(defun eprof--average-usage (profile range thread)
  "Return the average CPU usage of THREAD of PROFILE in the time RANGE.
It is 1.0 for a whole CPU.  If THREAD is nil, add up every thread's."
  (let ((usage (eprof--cpu-usage profile range 1)))
    (if thread
        (aref (aref usage thread) 0)
      (cl-loop for slices across usage sum (aref slices 0)))))

(defun eprof--strip-shown-range ()
  "Return the time range that the timeline shows."
  (let ((state (eprof--state)))
    (or (car (eprof-state-ranges state))
        (eprof--full-range (eprof-state-profile state)))))

;;; Modes and keys

(defvar eprof-timeline-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [down-mouse-1] 'eprof-timeline-mouse-select)
    (define-key map [mouse-1] 'ignore)
    (define-key map [drag-mouse-1] 'ignore)
    (define-key map [double-mouse-1] 'ignore)
    (define-key map [triple-mouse-1] 'ignore)
    (define-key map (kbd "C-SPC") 'eprof-timeline-mark)
    (define-key map (kbd "C-@") 'eprof-timeline-mark)
    (define-key map (kbd "C-g") 'eprof-timeline-cancel)
    (define-key map "c" 'eprof-timeline-cancel)
    (define-key map (kbd "RET") 'eprof-timeline-zoom)
    (define-key map "u" 'eprof-timeline-zoom-out)
    (define-key map "l" 'eprof-timeline-zoom-out)
    (define-key map "^" 'eprof-timeline-zoom-out)
    (define-key map (kbd "DEL") 'eprof-pop-transform)
    (define-key map [backspace] 'eprof-pop-transform)
    (define-key map [delete] 'eprof-pop-transform)
    (define-key map [deletechar] 'eprof-pop-transform)
    (define-key map (kbd "SPC") 'eprof-timeline-select-thread)
    (define-key map [S-left] 'eprof-timeline-extend-backward)
    (define-key map [S-right] 'eprof-timeline-extend-forward)
    (define-key map "n" 'eprof-timeline-next-line)
    (define-key map "p" 'eprof-timeline-previous-line)
    (define-key map [remap next-line] 'eprof-timeline-next-line)
    (define-key map [remap previous-line] 'eprof-timeline-previous-line)
    (define-key map "t" 'eprof-select-thread)
    (define-key map "/" 'eprof-filter)
    (define-key map "s" 'eprof-search)
    (define-key map "H" 'eprof-toggle-hidden-frames)
    (define-key map "0" 'eprof-timeline)
    (define-key map "o" 'eprof-other-view)
    (define-key map "?" 'eprof-timeline-menu)
    (eprof--define-keys map eprof--views 'eprof-timeline-run-in-view)
    (dolist (key '("e" "z" "|" "," "E" "L" "G" "B" "q"))
      (define-key map key 'eprof-timeline-run-in-view))
    map)
  "Keymap of `eprof-timeline-mode'.")

(define-derived-mode eprof-timeline-mode special-mode "eprof-timeline"
  "Mode for the timeline: the CPU usage of each thread over time.

A thread's line is blank when it was idle, and has another background
when the thread did not exist, if the profile is of wall-clock time.

Click a time, or move point to it, to see what the thread was doing
then: the call tree, function table or graph below moves to it, without
filtering anything.  The header line tells how much CPU the thread used.
\\`C-g' or \\`c' clears this mark, and so does [clear] in the header line.

Drag with \\`mouse-1' to select a time range, or use \\`S-<left>' and
\\`S-<right>', or press \\`C-SPC' and move: the profile views then show
only the samples taken in it, and their header lines say so.  \\`RET'
zooms into the selection, \\`l' undoes it or goes back to the previous
range, in the views too, and \\`C-g' cancels it.  As in the views, \\`DEL'
undoes the last transform.  The zooms in the header
line can be clicked to go back to them.

Click a thread's name, or press \\`SPC' on it, to show only its samples.
[all threads] in the header line, or \\`SPC' again, shows those of every
thread.  The stack chart shows a single thread, which is then the one
marked here, and clicking a time of another thread shows that one.

Counters, such as of memory, have lines after the threads: moving point
or the mouse to one tells its value, and the header line tells their
values at the mark and what they did in the selection.

If a single thread is shown, moving point along any line marks the time
in that thread.  Otherwise it marks the thread at point, or on a
counter, the one that was marked.

The views' keys \\`1' to \\`6' also work here, \\`o' goes to the view and back, and
\\`0' hides the timeline, and \\`q' quits the view along with it.  \\`?' shows
a menu of these commands.

\\{eprof-timeline-mode-map}"
  (setq truncate-lines t
        buffer-undo-list t
        mode-line-format nil
        window-size-fixed 'height
        header-line-format '(:eval (eprof--strip-header-line)))
  (setq-local auto-hscroll-mode nil)
  (add-hook 'post-command-hook #'eprof--strip-post-command nil t)
  (add-hook 'window-size-change-functions #'eprof--strip-resized nil t)
  (add-hook 'window-configuration-change-hook
            #'eprof--strip-check-later nil t))

(defvar eprof-timeline-header-map
  (eprof--header-map 'eprof-timeline-header-click)
  "Keymap of the buttons in the timeline's header line.")

(defun eprof--strip-button (label action help &optional face)
  "Return LABEL as a button of the timeline's header line.
ACTION is `zoom', `all-threads', `clear-spot', or the number of zooms to
keep, undoing the selection."
  (eprof--header-button label eprof-timeline-header-map
                        'eprof-timeline-action action help face))

(defun eprof-timeline-header-click (event)
  "Do what the button clicked on in the timeline's header line says."
  (interactive "e")
  (let ((action (eprof--clicked-property event 'eprof-timeline-action)))
    (with-selected-window (posn-window (event-start event))
      (setq eprof--strip-anchor nil)
      (cond ((eq action 'zoom) (eprof-timeline-zoom))
            ((eq action 'all-threads) (eprof--set-thread nil))
            ((eq action 'clear-spot) (eprof--strip-clear-spot))
            ((integerp action)
             (eprof--set-ranges
              (last (eprof-state-ranges (eprof--state))
                    action)))))))

(defun eprof--strip-header-line ()
  "Return the timeline's header line: zooms, thread, selection and spot."
  (if (null eprof--state)
      ""
    (let* ((state eprof--state)
           (profile (eprof-state-profile state))
           (full (eprof--full-range profile))
           (ranges (eprof-state-ranges state))
           (preview (eprof-state-preview state))
           (thread (eprof-state-thread state))
           (spot eprof--strip-spot))
      (concat
       (propertize " " 'display '(space :align-to 0))
       (eprof--escape
        (concat
         (propertize "Timeline" 'face 'eprof-column-title-face)
         " · "
         (eprof--strip-button
          (eprof--format-time (- (cdr full) (car full)))
          0 "show the whole profile")
         (cl-loop for range in (reverse ranges)
                  for keep from 1
                  concat " › "
                  concat (eprof--strip-button
                          (eprof--range-label profile range)
                          keep "go back to this range"))
         (and (or ranges preview)
              (concat " "
                      (eprof--strip-button
                       "[reset]" 0 "undo the zooms and the selection"
                       'link)))
         ;; The stack chart cannot show them all.
         (and thread (not (eprof--strip-chart-p state))
              (concat
               "  "
               (propertize (eprof--abbreviate
                            (aref (eprof-profile-threads profile) thread)
                            20)
                           'face 'bold)
               " "
               (eprof--strip-button "[all threads]" 'all-threads
                                          "show the samples of every thread"
                                          'link)))
         (and preview
              (concat
               "  "
               (propertize (format "selected %s (%s), %s"
                                   (eprof--range-label profile preview)
                                   (eprof--format-time
                                    (- (cdr preview) (car preview)))
                                   (eprof--format-usage
                                    (eprof--strip-preview-usage)))
                           'face 'eprof-timeline-selection)
               (eprof--counters-text profile preview)
               " "
               (eprof--strip-button "[zoom]" 'zoom
                                          "zoom into the selection" 'link)
               " "
               (eprof--strip-button "[clear]" (length ranges)
                                          "undo the selection" 'link)))
         (and spot
              (concat
               "  at "
               (eprof--range-label profile (cdr spot))
               " "
               (eprof--strip-button "[clear]" 'clear-spot
                                          "clear this mark" 'link)
               " "
               (eprof--format-usage eprof--strip-spot-usage)
               ", "
               eprof--strip-spot-label
               (let ((middle (/ (+ (cadr spot) (cddr spot)) 2.0)))
                 (eprof--counters-text profile (cons middle middle)))))))))))

;;; Counters

(defun eprof--counter-interval (profile)
  "Return the time before the first sample of a counter of PROFILE.
It is the sampling interval, in microseconds."
  (* 1e6 (or (eprof-profile-interval profile) 0.001)))

(defun eprof--counter-levels (counter)
  "Return the level of COUNTER after each of its samples, from 0."
  (let ((level 0))
    (cl-map 'vector (lambda (count) (setq level (+ level count)))
            (eprof-counter-counts counter))))

(defun eprof--counter-sample-start (counter i interval)
  "Return the start of the time that sample I of COUNTER is of.
INTERVAL is that of the first."
  (let ((times (eprof-counter-times counter)))
    (if (= i 0) (- (aref times 0) interval) (aref times (1- i)))))

(defun eprof--counter-slices (counter range columns interval)
  "Return the values of COUNTER in RANGE, split in COLUMNS slices.
The result is a vector with a number or nil for each slice.  For a
level, it is the most there was in the slice; for a rate, the average,
per second, over the part of the slice that its samples are of.  It is
nil where there is nothing to tell: before the first sample, more than
INTERVAL after the last, or for a rate, where no sample is of."
  (let* ((times (eprof-counter-times counter))
         (n (length times))
         (start (float (car range)))
         (slice (/ (- (cdr range) start) columns))
         (slices (make-vector columns nil)))
    (if (eq (eprof-counter-kind counter) :accumulated)
        (let ((levels (eprof--counter-levels counter))
              (i 0) (last nil))
          (while (and (< i n) (< (aref times i) start))
            (setq last (aref levels i))
            (cl-incf i))
          (dotimes (column columns)
            (let* ((from (+ start (* column slice)))
                   (end (+ start (* (1+ column) slice)))
                   ;; The level before, unless it changed right then.
                   (most (and (not (and (< i n) (<= (aref times i) from)))
                              last)))
              (while (and (< i n) (< (aref times i) end))
                (setq most (if most (max most (aref levels i))
                             (aref levels i))
                      last (aref levels i))
                (cl-incf i))
              (when (and most (or (< i n)
                                  (<= from (+ (aref times (1- n)) interval))))
                (aset slices column most)))))
      (let ((sums (make-vector columns 0.0))
            (covered (make-vector columns 0.0)))
        (dotimes (i n)
          (let* ((a (eprof--counter-sample-start counter i interval))
                 (b (aref times i))
                 (duration (max 1 (- b a)))
                 (count (aref (eprof-counter-counts counter) i)))
            (when (and (< a (cdr range)) (> b start))
              (cl-loop
               for column from (max 0 (floor (- a start) slice))
               below (min columns (1+ (floor (- b start) slice)))
               for from = (+ start (* column slice))
               for overlap = (- (min b (+ from slice)) (max a from))
               when (> overlap 0)
               do (cl-incf (aref sums column)
                           (/ (* count overlap) duration))
               (cl-incf (aref covered column) overlap)))))
        (dotimes (column columns)
          (when (> (aref covered column) 0)
            (aset slices column (/ (* 1e6 (aref sums column))
                                   (aref covered column)))))))
    slices))

(defun eprof--counter-scale (counter values)
  "Return the bottom and top of COUNTER's graph of VALUES, as a cons.
VALUES are numbers or nil.  A level goes from the least to the most, and
a rate from 0."
  (let ((known (delq nil (append values nil))))
    (cons (if (and known (eq (eprof-counter-kind counter) :accumulated))
              (apply #'min known)
            0)
          (if known (apply #'max known) 0))))

(defun eprof--counter-value (counter time interval)
  "Return the value of COUNTER at TIME, or nil if unknown.
That of a level is after the last sample before TIME, and that of a
rate, per second, of the sample whose time TIME is in."
  (let* ((times (eprof-counter-times counter))
         (n (length times))
         (i (cl-loop for i below n
                     while (<= (aref times i) time)
                     finally return i)))
    (if (eq (eprof-counter-kind counter) :accumulated)
        (and (> i 0) (<= time (+ (aref times (1- n)) interval))
             (aref (eprof--counter-levels counter) (1- i)))
      (when (and (< i n)
                 (> time (eprof--counter-sample-start counter i interval)))
        (/ (* 1e6 (aref (eprof-counter-counts counter) i))
           (max 1 (- (aref times i)
                     (eprof--counter-sample-start counter i interval))))))))

(defun eprof--counter-change (counter range)
  "Return how much COUNTER changed in the time RANGE: its counts there."
  (cl-loop for time across (eprof-counter-times counter)
           for count across (eprof-counter-counts counter)
           when (and (> time (car range)) (<= time (cdr range)))
           sum count))

(defun eprof--counter-most-rate (counter interval)
  "Return the most per second that COUNTER, a rate, ever had."
  (or (eprof-counter-most-rate counter)
      (setf (eprof-counter-most-rate counter)
            (cl-loop for i below (length (eprof-counter-times counter))
                     maximize (/ (* 1e6 (aref (eprof-counter-counts counter)
                                              i))
                                 (max 1 (- (aref (eprof-counter-times counter)
                                                 i)
                                           (eprof--counter-sample-start
                                            counter i interval))))))))

(defun eprof--counter-text (counter value &optional signed most)
  "Return VALUE, of COUNTER, as text.
If SIGNED, it is a change, which has a sign.  MOST is the most per
second that a counter of percents had, which is its 100%."
  (let* ((rate (eq (eprof-counter-kind counter) :rate))
         (sign (if (and signed (> value 0)) "+" ""))
         (text
          (pcase (eprof-counter-unit counter)
            (:bytes (concat (if (< value 0) "-" sign)
                            (eprof--format-bytes (round (abs value)))))
            (:percent (if (and rate most (> most 0))
                          (format "%s%d%%" sign (round (* 100 value) most))
                        (format "%s%.3g" sign value)))
            (_ (format "%s%.4g" sign value)))))
    (if (and rate (not (eq (eprof-counter-unit counter) :percent)))
        (concat text "/s")
      text)))

(defun eprof--counter-summary (profile counter range)
  "Return what COUNTER of PROFILE did in RANGE, or at it if it is a moment.
That is its value then, or how much it changed, or its average rate."
  (let ((interval (eprof--counter-interval profile))
        (moment (< (- (cdr range) (car range)) 1)))
    (if (or moment (eq (eprof-counter-kind counter) :rate))
        (let ((value (if moment
                         (eprof--counter-value counter (car range) interval)
                       (aref (eprof--counter-slices counter range 1 interval)
                             0))))
          (and value
               (eprof--counter-text
                counter value nil
                (and (eq (eprof-counter-unit counter) :percent)
                     (eprof--counter-most-rate counter interval)))))
      (eprof--counter-text counter (eprof--counter-change counter range) t))))

(defun eprof--counter-label (profile counter)
  "Return the name of COUNTER of PROFILE, as the timeline shows it.
If others have the same, it has that of its process, or of its thread."
  (let ((name (eprof-counter-name counter))
        (thread (eprof-counter-thread counter)))
    (if (and thread
             (cl-find-if (lambda (other)
                           (and (not (eq other counter))
                                (equal (eprof-counter-name other) name)))
                         (eprof-profile-counters profile)))
        (format "%s (%s)" name
                (or (eprof--thread-info profile thread :process)
                    (eprof--thread-info profile thread :pid)
                    (aref (eprof-profile-threads profile) thread)))
      name)))

(defvar-local eprof--counters-text nil
  "The last text of `eprof--counters-text', as (PROFILE RANGE TEXT).
The header line is redrawn often.")

(defun eprof--counters-text (profile range)
  "Return what PROFILE's counters did in RANGE, for the header line."
  (if (and (eq (car eprof--counters-text) profile)
           (equal (cadr eprof--counters-text) range))
      (nth 2 eprof--counters-text)
    (let ((text (mapconcat
                 (lambda (counter)
                   (let ((summary (eprof--counter-summary profile counter
                                                          range)))
                     (if summary
                         (format " · %s %s"
                                 (eprof--counter-label profile counter)
                                 summary)
                       "")))
                 (eprof-profile-counters profile) "")))
      (setq eprof--counters-text (list profile range text))
      text)))

(defun eprof--format-usage (usage)
  "Return USAGE, a share of a CPU, for the header line."
  (format "%d%% CPU" (round (* 100 usage))))

(defun eprof--strip-preview-usage ()
  "Return the average CPU usage in the selected time range.
It is that of the thread shown, or of all threads together."
  (let* ((state (eprof--state))
         (key (list (eprof-state-profile state)
                    (eprof-state-preview state)
                    (eprof--strip-thread state))))
    (unless (equal key (car eprof--strip-preview-usage))
      (setq eprof--strip-preview-usage
            (cons key (apply #'eprof--average-usage key))))
    (cdr eprof--strip-preview-usage)))

;;; Drawing

(defun eprof--strip-threads (profile)
  "Return PROFILE's threads in the order the timeline shows them:
the busiest ones first."
  (let ((counts (eprof--thread-loads profile)))
    (sort (number-sequence 0 (1- (length counts)))
          (lambda (a b) (> (aref counts a) (aref counts b))))))

(defun eprof--strip-chart-p (state)
  "Return true if one of STATE's views is the stack chart."
  (cl-some (lambda (buffer)
             (eq (buffer-local-value 'eprof--view buffer) 'stack-chart))
           (eprof--buffers state)))

(defun eprof--strip-thread (state)
  "Return the thread that STATE's views show, or nil if they show all.
The stack chart always shows a single one, even if none was selected."
  (if (eprof--strip-chart-p state)
      (eprof--timeline-thread state)
    (eprof-state-thread state)))

(defun eprof--strip-ruler (profile range columns)
  "Return a ruler for RANGE of PROFILE, split in COLUMNS slices."
  (let* ((origin (car (eprof--full-range profile)))
         (start (- (car range) origin))
         (length (- (cdr range) (car range)))
         (slice (/ length (float columns)))
         ;; The first of 1, 2, 5, 10... µs at least 12 columns wide.
         (step (cl-loop for unit = 1 then (* unit 10)
                        thereis (cl-loop for n in '(1 2 5)
                                         when (>= (* n unit) (* 12 slice))
                                         return (* n unit))))
         (ruler ""))
    (cl-loop for time from (* step (ceiling start step)) by step
             for column = (floor (- time start) slice)
             while (< column columns)
             do (let ((label (concat "╷" (eprof--format-time time step))))
                  (when (<= (+ column (length label)) columns)
                    (setq ruler (concat ruler
                                        (make-string (- column (length ruler))
                                                     ?\s)
                                        label)))))
    ruler))

(defun eprof--window-columns (window)
  "Return how many characters fit in a line of WINDOW."
  (window-max-chars-per-line window))

(defun eprof--strip-names-width (profile)
  "Return the width of the names of PROFILE's threads and counters."
  (min 20 (1+ (apply #'max 0
                     (mapcar #'string-width
                             (append (eprof-profile-threads profile)
                                     (mapcar (lambda (counter)
                                               (eprof--counter-label profile
                                                                     counter))
                                             (eprof-profile-counters
                                              profile))))))))

(defun eprof--strip-name (name face)
  "Return NAME, with FACE, as the start of a line of the timeline."
  (let ((width eprof--strip-label-width))
    (propertize (truncate-string-to-width
                 (concat (truncate-string-to-width name (1- width) nil nil "…")
                         " ")
                 width nil ?\s)
                'face face)))

(defun eprof--strip-thread-bars (life usage paused range face)
  "Return the bars of a thread's CPU USAGE in each slice of RANGE.
LIFE is when it existed, or nil if unknown.  PAUSED is the share of each
slice that GCs took: see `eprof--paused-shares'.  FACE is the bars'."
  (cl-loop
   with slice = (/ (- (cdr range) (car range)) (float eprof--strip-columns))
   for share across usage
   for time from (car range) by slice
   for paused across paused
   for gc = (and (>= paused eprof--strip-gc-share) '(eprof-gc-face))
   concat
   (cond ((>= share 0.01)
          (propertize (string (aref eprof--strip-bars
                                    (max 1 (round (* 7 share)))))
                      'face (cons face gc)))
         (gc (propertize " " 'face gc))
         ((and life (or (<= (+ time slice) (car life))
                        (>= time (cdr life))))
          (propertize " " 'face 'eprof-timeline-absent))
         (t " "))))

(defun eprof--strip-insert-thread (state thread range paused)
  "Insert the line of THREAD in the timeline of STATE, which shows RANGE.
PAUSED is as for `eprof--strip-thread-bars'."
  (let* ((profile (eprof-state-profile state))
         (selected (eprof--strip-thread state))
         (shown (or (null selected) (eql selected thread)))
         (from (1+ (point))))
    (insert "\n"
            (eprof--strip-name (aref (eprof-profile-threads profile) thread)
                               (cond ((eql selected thread) 'bold)
                                     ((not shown) 'shadow)))
            (eprof--strip-thread-bars
             (eprof--thread-lifetime profile thread)
             (aref (cdr eprof--strip-usage) thread)
             paused range
             (if shown 'eprof-timeline-face 'shadow)))
    (add-text-properties
     from (point)
     (list 'eprof-thread thread
           'help-echo (format "%s\n\n\
mouse-1: on the name, show only this thread\n\
mouse-1: on a time, show what was running\n\
drag mouse-1: select a time range"
                              (eprof--thread-description profile thread))))))

(defun eprof--strip-counter-bar (value scale level)
  "Return the index in `eprof--strip-bars' of VALUE, or nil for no bar.
SCALE is as `eprof--counter-scale' returns it.  LEVEL says whether the
counter is a level: as in the Firefox Profiler, those are drawn from the
least one shown."
  (let ((span (- (cdr scale) (car scale))))
    ;; Halves up, whatever the rounding errors.
    (cl-flet ((bar (highest value)
                (floor (+ 0.5 1e-9 (/ (* highest value) span)))))
      (cond ((null value) nil)
            (level (if (> span 0)
                       (1+ (bar 6.0 (- value (car scale))))
                     4))
            ((and (> value 0) (> span 0))
             (max 1 (bar 7.0 value)))))))

(defun eprof--strip-insert-counter (profile index range)
  "Insert the line of PROFILE's counter INDEX in the timeline, over RANGE."
  (let* ((counter (aref (eprof-profile-counters profile) index))
         (values (eprof--counter-slices counter range eprof--strip-columns
                                        (eprof--counter-interval profile)))
         (scale (eprof--counter-scale counter values))
         (level (eq (eprof-counter-kind counter) :accumulated))
         (color (eprof-counter-color counter))
         (face (if (and (stringp color) (color-defined-p color))
                   (list :foreground color)
                 'eprof-counter-face))
         (from (1+ (point))))
    (insert "\n"
            (eprof--strip-name (eprof--counter-label profile counter) 'italic)
            (mapconcat (lambda (value)
                         (let ((bar (eprof--strip-counter-bar value scale
                                                              level)))
                           (if bar
                               (propertize (string (aref eprof--strip-bars bar))
                                           'face face)
                             " ")))
                       values ""))
    (add-text-properties from (point)
                         (list 'eprof-counter index
                               'help-echo #'eprof--strip-counter-echo))))

(defun eprof--strip-insert (state range)
  "Insert the timeline of STATE, which shows RANGE, in the current buffer."
  (let ((profile (eprof-state-profile state)))
    (insert (propertize (concat (make-string eprof--strip-label-width ?\s)
                                (eprof--strip-ruler profile range
                                                    eprof--strip-columns))
                        'face 'shadow))
    (cl-loop with paused = (eprof--paused-shares profile range
                                                 eprof--strip-columns)
             for thread in (eprof--strip-threads profile)
             do (eprof--strip-insert-thread state thread range paused))
    (dotimes (index (length (eprof-profile-counters profile)))
      (eprof--strip-insert-counter profile index range))))

(defun eprof--strip-refresh ()
  "Redraw the timeline in the current buffer."
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (range (eprof--strip-shown-range))
         (window (get-buffer-window nil t))
         (label-width (eprof--strip-names-width profile))
         (columns (max 10 (- (if window
                                 (eprof--window-columns window)
                               80)
                             label-width 1)))
         (key (list profile range columns))
         (line (line-number-at-pos))
         (column (current-column))
         (new (= (buffer-size) 0))
         (inhibit-read-only t)
         ;; Drawing is not editing: leave the region alone.
         (deactivate-mark nil))
    (unless (equal key (car eprof--strip-usage))
      (setq eprof--strip-usage
            (cons key (eprof--cpu-usage profile range columns))))
    (setq eprof--strip-columns columns
          eprof--strip-label-width label-width)
    (erase-buffer)
    (eprof--strip-insert state range)
    (goto-char (point-min))
    (forward-line (if new 1 (1- line)))
    (move-to-column (if new label-width column))
    (eprof--strip-clamp-point)
    (when eprof--strip-position
      (setq eprof--strip-position (eprof--strip-position)))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-hscroll window 0)
      (set-window-point window (point)))
    (eprof--strip-draw-selection)
    (eprof--strip-update-spot)
    (eprof--chart-align state)
    (eprof--marker-chart-align state)))

(defun eprof--strip-counter-value-text (counter slice)
  "Return what COUNTER's value was in SLICE of the timeline, as text."
  (let* ((profile (eprof-state-profile (eprof--state)))
         (range (eprof--strip-slices-range slice slice))
         (interval (eprof--counter-interval profile))
         (value (aref (eprof--counter-slices counter range 1 interval) 0)))
    (if value
        (format "%s %s, at %s"
                (if (eq (eprof-counter-kind counter) :rate)
                    "averaging" "up to")
                (eprof--counter-text
                 counter value nil
                 (and (eq (eprof-counter-unit counter) :percent)
                      (eprof--counter-most-rate counter interval)))
                (eprof--range-label profile range))
      "unknown then")))

(defun eprof--strip-counter-echo (_window object position)
  "Return the help of the counter at POSITION in OBJECT, the timeline.
That is its name and, on a time, its value then."
  (when (bufferp object)
    (with-current-buffer object
      (save-excursion
        (goto-char position)
        (let* ((profile (eprof-state-profile (eprof--state)))
               (counter (aref (eprof-profile-counters profile)
                              (get-text-property position 'eprof-counter)))
               (description (eprof-counter-description counter))
               (slice (eprof--strip-slice-at-point)))
          (concat (eprof--counter-label profile counter)
                  (and description (concat ": " description))
                  (and slice
                       (concat "\n" (eprof--strip-counter-value-text
                                     counter slice)))
                  "\n\nmouse-1: on a time, show what was running\n\
drag mouse-1: select a time range"))))))

(defvar-local eprof--strip-echoed nil
  "The text that `eprof--strip-echo' last showed.")

(defun eprof--strip-echo ()
  "Tell the value of the counter at point, if any, in the echo area.
Do nothing when the echo area shows another message, as each command
clears the echo area."
  (let ((index (get-text-property (point) 'eprof-counter))
        (slice (eprof--strip-slice-at-point))
        (current (current-message)))
    (when (and index slice
               (or (null current) (equal current eprof--strip-echoed)))
      (let* ((profile (eprof-state-profile (eprof--state)))
             (counter (aref (eprof-profile-counters profile) index))
             (text (format "%s: %s" (eprof--counter-label profile counter)
                           (eprof--strip-counter-value-text counter slice)))
             (message-log-max nil))
        (setq eprof--strip-echoed text)
        (message "%s" text)))))

(defun eprof--strip-range-slices (range)
  "Return the slices of the time RANGE, as (FIRST . END)."
  (let* ((shown (eprof--strip-shown-range))
         (slice (/ (- (cdr shown) (car shown))
                   (float eprof--strip-columns)))
         (first (round (- (car range) (car shown)) slice)))
    (cons first (max (1+ first)
                     (round (- (cdr range) (car shown)) slice)))))

(defun eprof--strip-draw-selection ()
  "Highlight the selected time range in the timeline."
  (mapc #'delete-overlay eprof--strip-overlays)
  (setq eprof--strip-overlays nil)
  (let ((preview (eprof-state-preview (eprof--state))))
    (when preview
      (cl-destructuring-bind (first . end)
          (eprof--strip-range-slices preview)
        (save-excursion
          (goto-char (point-min))
          (while (and (= (forward-line 1) 0) (not (eobp)))
            (let* ((start (+ (point) eprof--strip-label-width))
                   (overlay (make-overlay
                             (+ start first)
                             (min (line-end-position) (+ start end)))))
              (overlay-put overlay 'face 'eprof-timeline-selection)
              (push overlay eprof--strip-overlays))))))))

(defun eprof--strip-resized (window)
  "Redraw the timeline if WINDOW, which shows it, changed width."
  (when (windowp window)
    (with-current-buffer (window-buffer window)
      (when (and (eq eprof--view 'timeline)
                 (/= (max 10 (- (eprof--window-columns window)
                                eprof--strip-label-width 1))
                     eprof--strip-columns))
        (eprof--strip-refresh)))))

;;; Windows

(defun eprof--strip-window-target (state)
  "Return the window above which to show STATE's timeline, or nil.
It is the smallest one that holds every other window showing STATE's
profile: with callers and callees, the parent of all three."
  (let* ((main (eprof--part-window state))
         (windows (delq nil (mapcar (lambda (part)
                                      (eprof--part-window state part))
                                    '(callers callees))))
         (target main))
    (cl-flet ((inside-p (window)
                (while (and window (not (eq window target)))
                  (setq window (window-parent window)))
                window))
      (while (and target (not (cl-every #'inside-p windows)))
        (setq target (window-parent target))))
    (or target main)))

(defun eprof--strip-show (state)
  "Show STATE's timeline above its other views, if it should be shown.
Do nothing if there is no room."
  (when (and eprof-show-timeline
             (eprof--times-known-p
                  (eprof-state-profile state)))
    (let* ((buffer (eprof--state-buffer state 'timeline))
           (window (get-buffer-window buffer))
           (target (eprof--strip-window-target state))
           (nthreads (length (eprof-profile-threads
                              (eprof-state-profile state))))
           ;; The header line and the ruler take one line each.
           (height (+ 2 (min nthreads eprof-timeline-max-threads)
                      (length (eprof-profile-counters
                               (eprof-state-profile state))))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'eprof-timeline-mode)
          (eprof-timeline-mode))
        (setq eprof--view 'timeline)
        (eprof--setup-buffer state))
      (when (and (null window) target
                 (>= (window-total-height target) (+ height 6)))
        (setq window (let ((window-min-height 2)
                           ;; So that TARGET gets the space back later.
                           (window-combination-limit t))
                       (ignore-errors
                         (split-window target (- height) 'above))))
        (when window
          (set-window-buffer window buffer)
          ;; Like the graphs, to line up with them.
          (set-window-fringes window 0 nil)
          (set-window-dedicated-p window t)))
      (with-current-buffer buffer
        (eprof--strip-refresh))
      window)))

(defun eprof--strip-delete (state)
  "Remove STATE's timeline from the screen."
  (let ((buffer (eprof--part-buffer state 'timeline)))
    (when buffer
      (with-current-buffer buffer
        (eprof--strip-clear-spot))
      (dolist (window (get-buffer-window-list buffer nil t))
        (if (window-deletable-p window)
            (ignore-errors (delete-window window))
          (set-window-dedicated-p window nil)
          (switch-to-prev-buffer window 'kill)))
      (kill-buffer buffer)
      (eprof--chart-align state)
      (eprof--marker-chart-align state))))

(defun eprof--strip-check-later ()
  "Remove the current buffer's timeline soon if it is left on its own."
  ;; Not now: this may be in the middle of a change of windows.
  (run-with-timer 0 nil #'eprof--strip-check (current-buffer)))

(defun eprof--strip-check (buffer)
  "Remove the timeline in BUFFER unless its profile's view is shown too."
  (when (buffer-live-p buffer)
    (let ((state (buffer-local-value 'eprof--state buffer)))
      (when (and state
                 (get-buffer-window buffer t)
                 (not (cl-some (lambda (other)
                                 (and (not (eq other buffer))
                                      (get-buffer-window other t)))
                               (eprof--buffers state))))
        (eprof--strip-delete state)))))

(defun eprof-timeline ()
  "Show or hide the timeline, a strip above the profile view.
It shows each thread's CPU usage over time.  See
`eprof-timeline-mode' for what it does, and
`eprof-show-timeline' to show it by default."
  (interactive)
  (let* ((state (eprof--state))
         (strip (eprof--part-buffer state 'timeline)))
    (if (and strip (get-buffer-window strip))
        (progn
          (setq eprof-show-timeline nil)
          (when (eq (current-buffer) strip)
            (eprof--strip-select-view))
          (eprof--strip-delete state)
          ;; Without the timeline, a selection would be hard to undo.
          (when (eprof-state-preview state)
            (eprof--set-ranges (eprof-state-ranges state))))
      (unless (eprof--times-known-p
                  (eprof-state-profile state))
        (user-error "%s" (eprof--no-times-text state "The timeline")))
      (setq eprof-show-timeline t)
      (select-window (or (eprof--strip-show state)
                         (user-error "No room for the timeline"))))))

(defun eprof--strip-select-view ()
  "Select the window of the view under the timeline."
  (let ((window (eprof--part-window (eprof--state))))
    (unless window
      (user-error "The profile's view is not shown"))
    (select-window window)
    (set-buffer (window-buffer window))))

(defun eprof-other-view ()
  "Select the timeline, or in the timeline, the view under it.
Show the timeline if it is not."
  (interactive)
  (if (eq eprof--view 'timeline)
      (eprof--strip-select-view)
    (let ((window (eprof--part-window (eprof--state) 'timeline)))
      (if window
          (select-window window)
        (eprof-timeline)))))

(defun eprof-timeline-run-in-view ()
  "Run this key's command in the view under the timeline."
  (interactive)
  (let ((keys (this-command-keys-vector)))
    (eprof--strip-select-view)
    (let ((command (key-binding keys)))
      (when command
        (setq this-command command)
        (call-interactively command)))))

(defun eprof--strip-call-in-view (command)
  "Call COMMAND in the view under the timeline, as from a menu."
  (eprof--strip-select-view)
  (setq this-command command)
  (call-interactively command))

;;; Selecting time and threads

(defun eprof--strip-clamp-point ()
  "Move point to the nearest slice of a thread or counter."
  (let ((column (min (max (current-column) eprof--strip-label-width)
                     (+ eprof--strip-label-width
                        eprof--strip-columns -1))))
    (when (= (line-number-at-pos) 1)
      (forward-line 1))
    (move-to-column column)))

(defun eprof-timeline-next-line (&optional n)
  "Move down N threads or counters, or up if N is negative.
Stop at the first and last lines without complaining."
  (interactive "^p")
  (let ((n (or n 1))
        (column (current-column)))
    (while (and (/= n 0)
                (let ((line (save-excursion
                              (and (zerop (forward-line (if (> n 0) 1 -1)))
                                   ;; Not the ruler, nor the buffer's end.
                                   (or (get-text-property (point)
                                                          'eprof-thread)
                                       (get-text-property (point)
                                                          'eprof-counter))
                                   (point)))))
                  (when line
                    (goto-char line)
                    (move-to-column column)
                    t)))
      (setq n (if (> n 0) (1- n) (1+ n))))))

(defun eprof-timeline-previous-line (&optional n)
  "Move up N threads or counters, or down if N is negative.
Stop at the first and last lines without complaining."
  (interactive "^p")
  (eprof-timeline-next-line (- (or n 1))))

(defun eprof--strip-slice-at-point ()
  "Return the index of the slice of time at point."
  (let ((slice (- (current-column) eprof--strip-label-width)))
    (and (<= 0 slice) (< slice eprof--strip-columns)
         slice)))

(defun eprof--strip-position ()
  "Return the thread and the slice at point, as (THREAD SLICE)."
  (list (get-text-property (point) 'eprof-thread)
        (eprof--strip-slice-at-point)))

(defun eprof--strip-slices-range (a b)
  "Return the time range from slice A to slice B, in either order."
  (let* ((range (eprof--strip-shown-range))
         (slice (/ (- (cdr range) (car range))
                   (float eprof--strip-columns))))
    (cons (+ (car range) (* (min a b) slice))
          (+ (car range) (* (1+ (max a b)) slice)))))

(defun eprof--set-preview (range)
  "Select the time RANGE in the timeline, or nothing if it is nil.
The views follow after a short pause."
  (let ((state (eprof--state)))
    (unless (equal range (eprof-state-preview state))
      (setf (eprof-state-preview state) range)
      (eprof--strip-clear-spot)
      (eprof--strip-draw-selection)
      (force-mode-line-update)
      (eprof--strip-cancel-update)
      (setq eprof--strip-timer
            (run-with-idle-timer 0.15 nil #'eprof--strip-update-views
                                 (current-buffer))))))

(defun eprof--strip-cancel-update ()
  (when eprof--strip-timer
    (cancel-timer eprof--strip-timer)
    (setq eprof--strip-timer nil)))

(defun eprof--strip-update-views (buffer)
  "Make the views show the time range selected in BUFFER's timeline."
  (eprof--strip-cancel-update)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((deactivate-mark nil))
        (eprof--invalidate t)))))

(defun eprof--strip-post-command ()
  "Keep point on the threads and counters, and mark the spot it moved to.
If a selection is being made, extend it instead.  Scrolling may move
point, but is not to mark anything.  Tell the value of a counter."
  (when (eq eprof--view 'timeline)
    (eprof--strip-clamp-point)
    (let ((position (eprof--strip-position)))
      (unless (equal position eprof--strip-position)
        (cond ((and (symbolp this-command)
                    (string-match-p "scroll" (symbol-name this-command))))
              (eprof--strip-anchor
               (eprof--set-preview
                (eprof--strip-slices-range eprof--strip-anchor
                                                 (nth 1 position))))
              ((memq this-command '(eprof-timeline-extend-forward
                                    eprof-timeline-extend-backward)))
              ;; Not when the timeline was just shown.
              (eprof--strip-position
               (eprof--strip-follow-later)))
        (setq eprof--strip-position position)))
    (eprof--strip-echo)))

;;; Moving the views to what was running at point

(defvar eprof--strip-follow-timer nil
  "Timer that moves the views to what was running at the timeline's point.")

(defun eprof--strip-follow-later ()
  "Call `eprof--strip-follow' after a short pause."
  (eprof--strip-cancel-follow)
  (setq eprof--strip-follow-timer
        (run-with-idle-timer 0.05 nil #'eprof--strip-follow
                             (current-buffer))))

(defun eprof--strip-cancel-follow ()
  (when eprof--strip-follow-timer
    (cancel-timer eprof--strip-follow-timer)
    (setq eprof--strip-follow-timer nil)))

(defun eprof--paused-at-p (profile range)
  "Whether PROFILE's program was stopped for GC in the middle of RANGE."
  (let ((middle (/ (+ (car range) (cdr range)) 2.0)))
    (eprof--pauses-between profile middle (+ middle 0.001))))

(defun eprof--sample-at (profile thread range)
  "Return the sample of THREAD that tells what it did in the time RANGE.
As in the stack chart, a sample stands for the time that led to it, from
`eprof--sample-start'.  Return the one that stands for the middle
of RANGE, or else for most of it, or nil if the thread was idle, or
stopped for GC.  The
sample is (STACK TIME CPU-TIME)."
  (let ((middle (/ (+ (car range) (cdr range)) 2.0))
        (last nil) (last-cpu nil)
        (best nil) (most 0))
    (unless (eprof--paused-at-p profile range)
     (cl-loop for sample across (aref (eprof--thread-samples profile)
                                     thread)
             for (nil time cpu) = sample
             for start = (eprof--sample-start profile time cpu
                                                    last last-cpu)
             for overlap = (- (min time (cdr range)) (max start (car range)))
             do (setq last time last-cpu cpu)
             when (and (< start middle) (<= middle time)) return sample
             do (when (> overlap most)
                  (setq best sample most overlap))
             finally return best))))

(defun eprof--strip-switch-thread ()
  "If the views show just one thread, make it the one at point."
  (let* ((state (eprof--state))
         (thread (get-text-property (point) 'eprof-thread))
         (shown (eprof--strip-thread state)))
    (when (and thread shown (not (eql thread shown)))
      (eprof--set-thread thread))))

(defun eprof--stack-label (profile stack)
  "Return the name of the function running in STACK, for the header line.
If it is not the program's own code, or belongs to the runtime or to
the frames that can be hidden, name the innermost other one too: see
`eprof-profile-internal-groups' and `eprof-profile-hideable'."
  (let* ((internal (eprof-profile-internal-groups profile))
         (own-p (lambda (f)
                  (and (eprof--own-kind-p
                        (eprof--function-kind profile f))
                       (let ((group (eprof--function-group profile f)))
                         (and group
                              (not (member group internal))
                              (not (eprof--hideable-group-p
                                    profile group)))))))
         (leaf (aref stack (1- (length stack))))
         (own (cl-find-if own-p stack :from-end t)))
    (concat (eprof--display-name profile leaf)
            (and own (not (eql own leaf))
                 (concat ", in " (eprof--display-name profile own))))))

(defun eprof--strip-thread-to-mark (state)
  "Return the thread of STATE's profile to mark at point, or nil if none.
If the views show a single thread, that is the one, wherever point is,
as they cannot show what others did.  Otherwise it is the one at point,
or on a counter, the one already marked, or else the busiest."
  (or (eprof--strip-thread state)
      (get-text-property (point) 'eprof-thread)
      (and (get-text-property (point) 'eprof-counter)
           (or (car eprof--strip-spot)
               (eprof--timeline-thread state)))))

(defun eprof--current-spot (state)
  "Return the spot of STATE's timeline, as (THREAD . RANGE), or nil.
If the views now show another thread only, move the spot to that one."
  (let ((strip (eprof--part-buffer state 'timeline))
        (shown (eprof--strip-thread state)))
    (when strip
      (with-current-buffer strip
        (when (and eprof--strip-spot shown)
          (setq eprof--strip-spot (cons shown (cdr eprof--strip-spot))))
        eprof--strip-spot))))

(defun eprof--strip-show-spot (state)
  "Move STATE's views to what was running at its timeline's spot."
  (let* ((sample (eprof--spot-sample state))
         (stack (and sample
                     (eprof--shown-stack
                      state sample (car (eprof--current-spot state))))))
    (dolist (view (eprof--buffers state))
      (with-current-buffer view
        (pcase eprof--view
          (`tree (when stack (eprof--tree-show-stack stack)))
          (`table (when stack (eprof--table-show-stack stack)))
          ((or `flamegraph `stack-chart)
           (eprof--graph-show-node (eprof--graph-spot-nodes state))))))))

(defun eprof--strip-follow (buffer)
  "Mark the spot at point in BUFFER, a timeline.
Move the views to what was running there."
  (eprof--strip-cancel-follow)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((state (eprof--state))
             (thread (eprof--strip-thread-to-mark state))
             (slice (eprof--strip-slice-at-point))
             (deactivate-mark nil))
        (when (and thread slice)
          (setq eprof--strip-spot
                (cons thread (eprof--strip-slices-range slice slice)))
          (eprof--strip-update-spot)
          (eprof--strip-show-spot state))
        (force-mode-line-update t)))))

(defun eprof--strip-clear-spot ()
  "Unmark the timeline's spot, here and in the graphs."
  (eprof--strip-cancel-follow)
  (when eprof--strip-spot
    (setq eprof--strip-spot nil)
    (eprof--strip-update-spot)
    (dolist (buffer (eprof--buffers (eprof--state)))
      (with-current-buffer buffer
        (when (memq eprof--view '(flamegraph stack-chart))
          (eprof--graph-show-node nil))))
    (force-mode-line-update t)))

(defun eprof--strip-update-spot ()
  "Draw the spot in the timeline, and find what to say about it."
  (when eprof--strip-spot-overlay
    (delete-overlay eprof--strip-spot-overlay)
    (setq eprof--strip-spot-overlay nil))
  (when eprof--strip-spot
    (cl-destructuring-bind (thread . range)
        (eprof--current-spot (eprof--state))
      (let* ((state (eprof--state))
             (profile (eprof-state-profile state))
             (sample (eprof--sample-at profile thread range))
             (stack (and sample
                         (eprof--sample-stack state sample thread)))
             (slices (eprof--strip-range-slices range))
             (first (max 0 (car slices)))
             (end (min eprof--strip-columns (cdr slices)))
             (line (text-property-any (point-min) (point-max)
                                      'eprof-thread thread)))
        (setq eprof--strip-spot-usage
              (eprof--average-usage profile range thread)
              eprof--strip-spot-label
              (cond ((eprof--paused-at-p profile range)
                     "garbage collection")
                    ((null sample)
                     (if (eprof--thread-lifetime profile thread)
                         "thread not running"
                       "idle, no samples"))
                    ((null stack) "not among the samples shown")
                    (t (eprof--stack-label profile stack))))
        (when (and line (< first end))
          (let ((start (+ line eprof--strip-label-width))
                (color (face-background 'eprof-spot-face nil t)))
            (setq eprof--strip-spot-overlay
                  (make-overlay (+ start first) (+ start end)))
            (overlay-put eprof--strip-spot-overlay
                         ;; A solid block, whatever the CPU usage.
                         'face (if color
                                   (list :background color :foreground color)
                                 'eprof-spot-face))
            (overlay-put eprof--strip-spot-overlay 'priority 1)))))))

(defun eprof--spot-sample (state)
  "Return the sample at the spot of STATE's timeline, or nil.
See `eprof--sample-at'."
  (let ((spot (eprof--current-spot state)))
    (and spot
         (eprof--sample-at (eprof-state-profile state)
                                 (car spot) (cdr spot)))))

(defun eprof--graph-spot-nodes (state)
  "Return the current graph's nodes that ran at the spot of STATE's timeline."
  (let ((sample (eprof--spot-sample state)))
    (when sample
      (if (eq eprof--view 'stack-chart)
          (eprof--chart-nodes (nth 1 sample))
        (eprof--graph-stack-nodes
         (eprof--shown-stack state sample
                             (car (eprof--current-spot state))))))))

(defun eprof--sample-stack (state sample thread)
  "Return the stack of SAMPLE, of THREAD, with STATE's transforms.
Return nil if they or the filter leave it out."
  (let ((kept (eprof--kept-times state)))
    (and (or (null kept)
             (eprof--kept-range kept thread (nth 1 sample)))
         (car (car (eprof--view-samples
                    state (vector (vector (nth 0 sample) thread 1))))))))

(defun eprof--shown-stack (state sample thread)
  "Return the stack of SAMPLE, of THREAD, as STATE's views show it.
Return nil if they don't, because of a transform, filter or time range."
  (let ((range (eprof--range state)))
    (and (or (null range)
             (cl-find (nth 1 sample)
                      (eprof--thread-samples-between
                       (eprof-state-profile state) thread range)
                      :key (lambda (other) (nth 3 other))))
         (eprof--sample-stack state sample thread))))

(defvar-local eprof--tree-followed nil
  "Keys of the nodes expanded only to show what was running at some time.")

(defun eprof--tree-show-stack (stack)
  "Go to the node of STACK in the call tree, expanding its callers.
Collapse those that this expanded the last time.  In the inverted tree,
go to the function that was running."
  (dolist (key eprof--tree-followed)
    (remhash key eprof--expanded))
  (setq eprof--tree-followed nil)
  (let ((key (if (eprof-state-inverted (eprof--state))
                 (list (aref stack (1- (length stack))))
               (reverse (append stack nil)))))
    (cl-loop for caller on (cdr key)
             do (unless (gethash caller eprof--expanded)
                  (puthash caller t eprof--expanded)
                  (push caller eprof--tree-followed)))
    (eprof--tree-render)
    (when (eprof--tree-goto-key key)
      (let ((window (get-buffer-window nil t)))
        (when window
          (eprof--tree-follow-point window)))
      (eprof--show-point))))

(defun eprof--table-show-stack (stack)
  "Go to the line of the function that was running in STACK."
  (eprof--table-goto-function (aref stack (1- (length stack)))))

(defvar eprof-flamegraph--top)

(defun eprof--graph-stack-nodes (stack)
  "Return the nodes of STACK in the flame graph, outermost first."
  (let ((node eprof-flamegraph--top))
    (cl-loop for f across stack
             do (setq node (cl-find f (profiler-calltree-children node)
                                    :key #'eprof--calltree-function))
             while node collect node)))

(defun eprof--chart-nodes (time)
  "Return the nodes of the stack chart's sample at TIME, outermost first.
Return nil if the chart doesn't show that sample."
  (let ((sample (cl-find time (eprof--chart-samples (eprof--state))
                         :key #'cl-fourth)))
    (when sample
      (cl-loop for depth below (length (car sample))
               collect (eprof--chart-calltree
                        depth
                        (eprof--chart-call-at
                         (eprof-chart-graph-chart eprof--chart-graph)
                         depth (nth 1 sample)))))))

(defun eprof--calltree-key (node)
  "Return the key of NODE, a node of a flame graph, as in the call tree.
That is its function and those of its callers, innermost first.  Return
nil if one is a garbage collection, which the call tree does not show."
  (let ((key '()) (ok t))
    (while (and ok node (profiler-calltree-entry node))
      (let ((f (eprof--calltree-function node)))
        (if f (push f key) (setq ok nil)))
      (setq node (profiler-calltree-parent node)))
    (and ok (nreverse key))))

(defvar-local eprof--selection-overlays nil
  "The overlays on the frames of the selected call node.")

(defun eprof--graph-key-p (node key)
  "Whether NODE, a node of a graph, has KEY in the call tree.
See `eprof--calltree-key'."
  (while (and key node (profiler-calltree-entry node)
              (eql (eprof--calltree-function node) (car key)))
    (setq key (cdr key)
          node (profiler-calltree-parent node)))
  (and (null key) (or (null node) (null (profiler-calltree-entry node)))))

(defun eprof--graph-selected-positions (key)
  "Return the positions of the drawn frames of the call node with KEY.
If it has none, return those of its nearest caller that has some."
  (let ((positions nil))
    (while (and key (not positions))
      (setq positions
            (cl-loop for pos across eprof-flamegraph--frame-positions
                     for frame = (get-text-property
                                  pos 'eprof-flamegraph-frame)
                     when (and frame
                               (eprof--graph-key-p
                                (eprof-flamegraph-frame-node frame) key))
                     collect pos)
            key (cdr key)))
    (sort positions #'<)))

(defun eprof--graph-mark-selection ()
  "Mark the frames of the selected call node, and return the first one.
In the flame graph it has one frame, in the stack chart one for each
call.  If none is drawn, mark those of its nearest caller that has
some.  Return nil if there is no selection, or it is not in the graph."
  (mapc #'delete-overlay eprof--selection-overlays)
  (setq eprof--selection-overlays nil)
  (let ((key (and (memq eprof--view '(flamegraph stack-chart))
                  (eprof-state-selection (eprof--state)))))
    (when key
      (let ((positions (eprof--graph-selected-positions key)))
        (dolist (pos positions)
          (let ((frame (get-text-property pos 'eprof-flamegraph-frame))
                (start pos)
                (end (next-single-property-change
                      pos 'eprof-flamegraph-frame nil (point-max))))
            ;; Its border and padding before the label.
            (while (and (> start (point-min))
                        (eq (get-text-property (1- start)
                                               'eprof-flamegraph-frame)
                            frame))
              (setq start (1- start)))
            (let ((overlay (make-overlay start end)))
              (overlay-put overlay 'face 'eprof-selection-face)
              (overlay-put overlay 'priority 10)
              (push overlay eprof--selection-overlays))))
        (car positions)))))

(defun eprof--graph-select-at-point ()
  "Select the frame at point, if point moved since the flame graph
showed the selection.  This is for `post-command-hook'."
  (when (and (memq eprof--view '(flamegraph stack-chart))
             (not (eql (point) eprof--selection-point)))
    (setq eprof--selection-point (point))
    ;; Point may be on a gap, about to move to the frame beside it.
    (let* ((pos (if (get-text-property (point) 'eprof-flamegraph-frame)
                    (point)
                  (and (bound-and-true-p cursor-intangible-mode)
                       (ignore-errors
                         (cursor-sensor-tangible-pos (point)
                                                     (selected-window))))))
           (frame (and pos (get-text-property pos 'eprof-flamegraph-frame)))
           (key (and frame (eprof--calltree-key
                            (eprof-flamegraph-frame-node frame)))))
      (when key
        (eprof--select (eprof--state) key)
        (eprof--graph-mark-selection)))))

(defvar-local eprof--spot-nodes nil
  "The nodes that were running at the timeline's point, if any.")

(defvar-local eprof--spot-overlays nil
  "Overlays on the frames that were running at the timeline's point.")

(defun eprof--graph-show-node (nodes &optional stay)
  "Highlight NODES in the graph, and go to the innermost one drawn.
NODES are those of a stack, outermost first.  If nil, highlight none.
If STAY, do not move point."
  (mapc #'delete-overlay eprof--spot-overlays)
  (setq eprof--spot-overlays nil
        eprof--spot-nodes nodes)
  (let ((found -1) (target nil) (pos (point-min)))
    (while (and nodes (< pos (point-max)))
      (let* ((end (next-single-property-change pos 'eprof-flamegraph-frame
                                               nil (point-max)))
             (node (save-excursion
                     (goto-char pos)
                     (eprof-flamegraph-node-at-point)))
             (depth (and node (cl-position node nodes :test #'eq))))
        (when depth
          (let ((overlay (make-overlay pos end)))
            (overlay-put overlay 'face 'eprof-spot-face)
            (overlay-put overlay 'evaporate t)
            (push overlay eprof--spot-overlays))
          (when (> depth found)
            ;; The end of a frame is where the cursor can be.
            (setq found depth
                  target (1- end))))
        (setq pos end)))
    (when (and target (not stay))
      (goto-char target)
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-point window target)
        (unless (pos-visible-in-window-p target window)
          (with-selected-window window
            (goto-char target)
            (recenter)))))))

;;; Selecting

(defun eprof-timeline-mark ()
  "Start selecting a time range at point, or finish the selection."
  (interactive)
  (if eprof--strip-anchor
      (setq eprof--strip-anchor nil)
    (setq eprof--strip-anchor (eprof--strip-slice-at-point))
    (message "%s" (substitute-command-keys "Move to select a time range; \
\\<eprof-timeline-mode-map>\\[eprof-timeline-zoom] zooms into it"))))

(defun eprof-timeline-extend-forward (n)
  "Extend the selected time range to the next slice, or N slices on.
Start selecting at point if the last command did not select either."
  (interactive "p")
  (let ((here (eprof--strip-slice-at-point)))
    (setq eprof--strip-anchor nil)
    (unless (and eprof--strip-extend-anchor
                 (memq last-command '(eprof-timeline-extend-forward
                                      eprof-timeline-extend-backward)))
      (setq eprof--strip-extend-anchor here))
    (let ((slice (min (max 0 (+ here n)) (1- eprof--strip-columns))))
      (move-to-column (+ eprof--strip-label-width slice))
      (eprof--set-preview
       (eprof--strip-slices-range eprof--strip-extend-anchor
                                        slice)))))

(defun eprof-timeline-extend-backward (n)
  "Extend the selected time range to the previous slice, or N slices back.
See `eprof-timeline-extend-forward'."
  (interactive "p")
  (eprof-timeline-extend-forward (- n)))

(defun eprof-timeline-cancel ()
  "Cancel the selection of a time range, and unmark the spot."
  (interactive)
  (setq eprof--strip-anchor nil)
  (eprof--strip-clear-spot)
  (eprof--set-preview nil)
  (keyboard-quit))

(defun eprof-timeline-zoom ()
  "Zoom into the selected time range.
The views keep showing only its samples until zooming out."
  (interactive)
  (let* ((state (eprof--state))
         (preview (eprof-state-preview state)))
    (unless preview
      (user-error "Select a time range first: drag the mouse, \
or use the arrow keys with Shift"))
    (setq eprof--strip-anchor nil)
    (setf (eprof-state-preview state) nil)
    (push preview (eprof-state-ranges state))
    (eprof--strip-update-views (current-buffer))))

(defun eprof-timeline-zoom-out (&optional all)
  "Undo the selection of a time range, or else the last zoom.
With prefix argument ALL, undo all of them.  This works in every view.
Transforms are undone by \\<eprof-view-common-map>\
\\[eprof-pop-transform] instead."
  (interactive "P")
  (let ((state (eprof--state)))
    (dolist (buffer (eprof--buffers state))
      (when (eq (buffer-local-value 'eprof--view buffer) 'timeline)
        (with-current-buffer buffer
          (setq eprof--strip-anchor nil))))
    (cond ((and all (eprof--range state)) (eprof--set-ranges nil))
          ((eprof--pop-range))
          ((eprof-state-transforms state)
           (message "No time range; %s undoes the last transform"
                    (substitute-command-keys
                     "\\<eprof-view-common-map>\\[eprof-pop-transform]")))
          (t (message "No time range")))))

(defun eprof-timeline-select-thread ()
  "Show only the samples of the thread at point, or if it is, of all.
The stack chart cannot show all threads, so there just show this one.
If a time is marked, mark it in this thread."
  (interactive)
  (let* ((state (eprof--state))
         (thread (get-text-property (point) 'eprof-thread))
         (shown-p (eql thread (eprof--strip-thread state))))
    (when (and thread
               (not (and shown-p (eprof--strip-chart-p state))))
      (eprof--set-thread (unless shown-p thread))
      (when (and eprof--strip-spot (not shown-p))
        (eprof--strip-show-spot state)))))

(defun eprof-timeline-mouse-select (event)
  "Select the time range that the mouse is dragged over.
If EVENT is just a click on a thread's name, show only its samples.  If
it is a click on a time, undo the selection, and move the views to what
the thread was doing then, switching to it if they show just another."
  (interactive "e")
  (let* ((start (event-start event))
         (window (posn-window start)))
    (select-window window)
    (set-buffer (window-buffer window))
    (setq eprof--strip-anchor nil)
    (when (posn-point start)
      (goto-char (posn-point start))
      (eprof--strip-clamp-point)
      (let ((anchor (eprof--strip-slice-at-point))
            (name (< (car (posn-col-row start))
                     eprof--strip-label-width))
            (dragged nil)
            (next nil))
        (track-mouse
          (while (progn
                   (setq next (read-event))
                   (or (mouse-movement-p next)
                       (memq (car-safe next)
                             '(switch-frame select-window focus-in focus-out))))
            (when (mouse-movement-p next)
              (let ((slice (eprof--strip-mouse-slice next window)))
                (when (and slice (or dragged (/= slice anchor)))
                  (setq dragged t)
                  (move-to-column (+ eprof--strip-label-width slice))
                  (eprof--set-preview
                   (eprof--strip-slices-range anchor slice)))))))
        (unless (memq (event-basic-type next) '(mouse-1))
          (push next unread-command-events))
        (cond (dragged
               ;; Point moved, but to select.
               (setq eprof--strip-position
                     (eprof--strip-position)))
              (name
               (setq eprof--strip-position
                     (eprof--strip-position))
               (unless (eql (car eprof--strip-position)
                            (eprof--strip-thread (eprof--state)))
                 (eprof-timeline-select-thread)))
              (t
               (when (eprof-state-preview (eprof--state))
                 (eprof--set-preview nil)
                 (eprof--strip-update-views (current-buffer)))
               (eprof--strip-switch-thread)
               (eprof--strip-follow-later)))))))

(defun eprof--strip-mouse-slice (event window)
  "Return the slice of time under the mouse in EVENT, or the nearest one.
WINDOW is the timeline's; the mouse may be in another."
  (let* ((posn (event-start event))
         (column (car (posn-col-row posn)))
         (other (posn-window posn)))
    (when column
      (when (and (windowp other) (not (eq other window)))
        (setq column (+ column (- (window-left-column other)
                                  (window-left-column window)))))
      (min (max 0 (- column eprof--strip-label-width))
           (1- eprof--strip-columns)))))

;;;;; Markers
;;;
;;; Markers are intervals that the profiler recorded, rather than
;;; sampled: GCs (kind :gc), calls to traced functions (:trace) and
;;; intervals that the program marked (:user), such as those of SBCL's
;;; WITH-MARKER.  As in the Firefox Profiler, they have a chart and a
;;; table, and the stack chart shows those of programs above its stacks.
;;; Not every profiler records them.

(defun eprof--marker-label (profile marker)
  "Return MARKER's name, as the views of PROFILE show it."
  (let ((name (eprof-marker-name marker)))
    (if (and eprof-downcase-names (eq (eprof-marker-kind marker) :trace)
             (eprof-profile-case-folded profile))
        (eprof--downcase-name name)
      name)))

(defun eprof--marker-short-label (profile marker width)
  "Return MARKER's name, without its package if WIDTH is too little.
Only the names of traced Common Lisp functions have packages: see
`eprof-profile-case-folded'."
  (let ((label (eprof--marker-label profile marker)))
    (if (and (eq (eprof-marker-kind marker) :trace)
             (eprof-profile-case-folded profile)
             (> (string-width label) width)
             (string-match "\\`[^][ ()|\":]+::?" label))
        (substring label (match-end 0))
      label)))

(defun eprof--marker-details (marker)
  "Return what is known of MARKER besides its name and time, as text."
  (cl-destructuring-bind (kind _thread _name _start end data) marker
    (mapconcat
     #'identity
     (delq nil
           (append
            (pcase kind
              (:gc
               (let ((before (plist-get data :usage-before))
                     (after (plist-get data :usage-after))
                     (generation (plist-get data :generation)))
                 (list (and before after
                            (format "freed %s (%s → %s)"
                                    (eprof--format-bytes
                                     (max 0 (- before after)))
                                    (eprof--format-bytes before)
                                    (eprof--format-bytes after)))
                       (and generation (format "generation %d" generation))
                       (and (plist-get data :thread)
                            (format "ran in %s" (plist-get data :thread))))))
              (:trace
               (list "traced call"
                     (and (plist-get data :non-local-exit) "non-local exit")))
              (_ (list (or (plist-get data :details) "marker"))))
            (list (and (null end) "still going when profiling stopped"))))
     ", ")))

(defun eprof--marker-text (profile marker)
  "Return a description of MARKER of PROFILE, for the echo area."
  (let ((start (eprof-marker-start marker))
        (end (eprof--marker-end-time profile marker)))
    (format "%s: %s, %s, %s"
            (eprof--marker-label profile marker)
            (eprof--format-time (- end start))
            (eprof--range-label profile (cons start (max end (1+ start))))
            (eprof--marker-details marker))))

(defun eprof--markers (state &optional thread whole)
  "Return the markers that STATE's views show, in order.
They are those in its time range, or of any time if WHOLE, and in its
thread, or THREAD if given, that match the search, if any.  GCs are in
every thread, as they stop them all."
  (let* ((profile (eprof-state-profile state))
         (range (and (not whole) (eprof--range state)))
         (thread (or thread (eprof-state-thread state)))
         (search (eprof-state-search state))
         (matcher (and search (eprof--marker-matcher search))))
    (cl-loop for marker across (eprof-profile-markers profile)
             for start = (eprof-marker-start marker)
             when (and (or (null thread)
                           (eprof--marker-in-thread-p marker thread))
                       (or (null range)
                           (and (< start (cdr range))
                                (>= (eprof--marker-end-time profile marker)
                                    (car range))))
                       (or (null matcher) (funcall matcher marker)))
             collect marker)))

(defun eprof--no-markers-text (state)
  "Say why STATE's marker views are empty."
  (let ((profile (eprof-state-profile state)))
    (cond ((not (eprof-profile-records-markers profile))
           (or (eprof-backend-help (eprof--backend state) 'no-markers)
               "This profiler does not record markers \
(GCs, traced calls and such)."))
          ((> (length (eprof-profile-markers profile)) 0)
           "No markers here: see the thread, time range and search above.")
          ((not (eprof--times-known-p profile))
           "No markers: they need to know when samples were taken.")
          (t
           (or (eprof-backend-help (eprof--backend state) 'markers)
               "No markers were recorded.")))))

;;; Drawing intervals

(defun eprof--marker-row (profile markers)
  "Return the row of MARKERS of PROFILE, a list in order, not overlapping.
It is (STARTS ENDS MARKERS), all vectors, as those of
`eprof--chart-rows'."
  (let ((markers (vconcat markers)))
    (list (cl-map 'vector #'eprof-marker-start markers)
          (cl-map 'vector (lambda (marker)
                            (eprof--marker-end-time profile marker))
                  markers)
          markers)))

(defun eprof--marker-rows (profile markers)
  "Arrange MARKERS of PROFILE in rows where they do not overlap.
Those inside others go below them.  Return a list of `eprof--marker-row's."
  (let ((rows '()))                     ; (END . MARKERS), in order
    (dolist (marker (sort (copy-sequence markers)
                          (lambda (a b)
                            (or (< (eprof-marker-start a)
                                   (eprof-marker-start b))
                                (and (= (eprof-marker-start a)
                                        (eprof-marker-start b))
                                     (> (eprof--marker-end-time profile a)
                                        (eprof--marker-end-time profile b)))))))
      (let* ((depth (or (cl-position-if (lambda (row)
                                          (<= (car row)
                                              (eprof-marker-start marker)))
                                        rows)
                        (length rows)))
             (row (nth depth rows)))
        (unless row
          (setq row (list 0)
                rows (append rows (list row))))
        (setcar row (eprof--marker-end-time profile marker))
        (push marker (cdr row))))
    (mapcar (lambda (row) (eprof--marker-row profile (reverse (cdr row))))
            rows)))

(defun eprof--marker-row-part (row range)
  "Return which markers of ROW are in the time RANGE, as (FIRST . END).
These are indices, and END is that after the last.  Return nil if none
is.  See `eprof--marker-row'."
  (pcase-let* ((`(,starts ,ends ,_) row)
               ;; Those at the very start are in it, even if instants,
               ;; and those at its end are not.  Times are in µs.
               (first (eprof--row-index ends (- (car range) 0.001)))
               (end (eprof--row-index starts (- (cdr range) 0.001) first)))
    (and (< first end) (cons first end))))

(defun eprof--marker-rows-between (rows range)
  "Return those of ROWS that have markers in the time RANGE."
  (cl-remove-if-not (lambda (row) (eprof--marker-row-part row range)) rows))

(defun eprof--cached-marker-rows (state key function)
  "Return what FUNCTION returns, the rows of STATE's markers for a view.
They have the markers of any time, so that showing another does not need
to arrange them again.  KEY is a list that starts with the view, and has
what else they depend on besides the profile.  Only the last ones of
each view are kept."
  (let ((cached (assq (car key) (eprof-state-marker-rows state))))
    (unless cached
      (setq cached (list (car key)))
      (push cached (eprof-state-marker-rows state)))
    (unless (and (cdr cached) (equal (cadr cached) key))
      (setcdr cached (cons key (funcall function))))
    (cddr cached)))

(defun eprof--marker-face (marker alternate)
  "Return the face of the box of MARKER.
If ALTERNATE, it is a little darker, to tell it from the last one."
  (if (eprof--marker-gc-p marker)
      'eprof-gc-face
    (let ((name (eprof-marker-name marker)))
      (list :background (if alternate
                            (eprof--hash-color name '(120 180 140)
                                                     '(160 205 180))
                          (eprof--hash-color name '(145 205 165)
                                                   '(185 230 205)))
            :foreground "black"))))

(defun eprof--marker-line (profile row range columns)
  "Draw the markers of ROW, an `eprof--marker-row' of PROFILE, as text.
The line is RANGE, split in COLUMNS slices of time.  Every marker takes up
at least one, so short ones may hide others.  There can be many more
markers than columns, so only look for those that are seen."
  (pcase-let* ((`(,starts ,ends ,markers) row)
               (`(,from . ,to) range)
               (`(,first . ,end) (or (eprof--marker-row-part row range)
                                     '(0 . 0)))
               (slice (/ (- to from) (float columns)))
               ;; The box seen in each column: (MARKER FROM LABEL ALTERNATE).
               (boxes (make-vector columns nil))
               (next first)
               (last nil) (box nil) (left 0) (right 0))
    ;; Round both, so that one that starts as another ends does not cover
    ;; its end.
    (cl-flet ((left (i)
                (min (1- columns)
                     (max 0 (round (- (max (aref starts i) from) from)
                                   slice)))))
      (dotimes (column columns)
        ;; The last one that starts by this column hides those before.
        (setq next (if (= column (1- columns))
                       end
                     (min end (eprof--row-index
                               ;; A little after the middle, for rounding
                               ;; errors.
                               starts (+ from (* slice (+ column 0.500001)))
                               next))))
        (let ((i (1- next)))
          (while (and (>= i first) (> (left i) column))
            (setq i (1- i)))
          (when (>= i first)
            (unless (eql i last)
              (setq last i
                    left (left i)
                    right (min columns
                               (max (1+ left)
                                    (round (- (min (aref ends i) to) from)
                                           slice)))
                    box (let* ((marker (aref markers i))
                               (width (- right left))
                               (label
                                (and (>= width 3)
                                     (truncate-string-to-width
                                      (eprof--marker-short-label
                                       profile marker width)
                                      width nil ?\s "…"))))
                          ;; Wide characters could make it longer.
                          (when (or (null label) (= (length label) width))
                            (list marker left label
                                  (cl-oddp (- i first)))))))
            (when (< column right)
              (aset boxes column box))))))
    (cl-loop
     with column = 0
     while (< column columns)
     concat
     (let* ((box (aref boxes column))
            (start column)
            (end (or (cl-position box boxes :start start :test-not #'eq)
                     columns)))
       (setq column end)
       (if (null box)
           (propertize (make-string (- end start) ?\s) 'face 'default)
         (cl-destructuring-bind (marker from label alternate) box
           (propertize (if label
                           (substring label (- start from) (- end from))
                         (make-string (- end start) ?\s))
                       'face (eprof--marker-face marker alternate)
                       'eprof-marker marker
                       'mouse-face 'highlight
                       'help-echo (eprof--marker-text profile marker))))))))

;;; Above the stack chart

(defcustom eprof-chart-markers t
  "Whether the stack chart shows markers above its stacks.
These are the calls to traced functions, and the intervals that the
program marked, such as with SBCL's WITH-MARKER: all but GCs."
  :type 'boolean
  :set #'eprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'eprof)

(defconst eprof--chart-marker-rows 6
  "The most rows of markers above the stack chart.")

(defvar-local eprof--chart-marker-overlay nil
  "The overlay that holds the markers above the stack chart.")

(put 'eprof--chart-marker-overlay 'permanent-local t)

(defvar eprof-flamegraph-width)

(defun eprof--chart-delete-markers ()
  "Remove the markers above the stack chart, if it has any."
  (when eprof--chart-marker-overlay
    (delete-overlay eprof--chart-marker-overlay)
    (setq eprof--chart-marker-overlay nil)))

(defun eprof--chart-draw-markers ()
  "Show markers above the stack chart in the current buffer.
This is for `eprof-flamegraph-draw-hook'."
  (eprof--chart-delete-markers)
  (when (and eprof-chart-markers (eq eprof--view 'stack-chart))
    (let* ((state (eprof--state))
           (profile (eprof-state-profile state))
           (range (eprof--chart-range state))
           (window (get-buffer-window nil t))
           (columns (max 10 (or eprof-flamegraph-width
                                (and window
                                     (1- (eprof--window-columns window)))
                                80)))
           (thread (eprof--timeline-thread state))
           (rows (eprof--marker-rows-between
                  (eprof--cached-marker-rows
                   state (list 'stack-chart thread (eprof-state-search state))
                   (lambda ()
                     (eprof--marker-rows
                      profile (cl-remove-if #'eprof--marker-gc-p
                                            (eprof--markers state thread t)))))
                  range))
           (more (- (length rows) eprof--chart-marker-rows)))
      (when rows
        (setq eprof--chart-marker-overlay
              (make-overlay (point-min) (point-min)))
        (overlay-put
         eprof--chart-marker-overlay 'before-string
         (concat
          (cl-loop for row in rows
                   repeat eprof--chart-marker-rows
                   concat (eprof--marker-line profile row range columns)
                   ;; Otherwise, it has the face of the box below.  In
                   ;; Emacs 27, so does the rest of the line, unless the
                   ;; background is given here, not inherited.
                   concat (propertize
                           "\n" 'face `(:background
                                        ,(face-background 'default nil t)
                                        :extend t :inherit default)))
          (if (> more 0)
              (propertize (format "… %d more rows of markers\n" more)
                          'face 'shadow)
            "")))))))

(defun eprof-toggle-chart-markers ()
  "Toggle `eprof-chart-markers'."
  (interactive)
  (eprof--toggle-option 'eprof-chart-markers))

;;; Marker chart and table

(defvar eprof-marker-mode-map
  (let ((map (make-sparse-keymap)))
    ;; There are only markers here, not functions.
    (eprof--define-keys map eprof--transforms 'undefined)
    (eprof--define-keys map eprof--function-commands 'undefined)
    (define-key map (kbd "M-.") 'undefined)
    (define-key map (kbd "RET") 'eprof-marker-zoom)
    (define-key map [double-mouse-1] 'eprof-marker-mouse-zoom)
    (define-key map [mouse-2] 'eprof-marker-mouse-zoom)
    (define-key map "^" 'eprof-timeline-zoom-out)
    (define-key map "u" 'eprof-timeline-zoom-out)
    (define-key map "g" 'eprof-marker-redisplay)
    (define-key map (kbd "SPC") 'eprof-marker-select)
    (define-key map "[" 'eprof-marker-select-from-start)
    (define-key map "]" 'eprof-marker-select-to-end)
    (define-key map "{" 'eprof-marker-select-to-start)
    (define-key map "}" 'eprof-marker-select-from-end)
    (define-key map "k" 'eprof-marker-keep-samples)
    (define-key map "w" 'eprof-marker-copy-description)
    (define-key map [mouse-3] 'eprof-marker-context-menu)
    map)
  "Keys shared by the marker chart and the marker table.")

(define-derived-mode eprof-marker-mode eprof-view-mode
  "eprof-markers"
  "Parent mode of the marker chart and the marker table."
  (add-hook 'post-command-hook #'eprof--marker-echo nil t))

(defvar eprof-marker-chart-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") 'eprof-next-marker)
    (define-key map [backtab] 'eprof-previous-marker)
    map))

(define-derived-mode eprof-marker-chart-mode eprof-marker-mode
  "eprof-marker-chart"
  "Mode for the marker chart: what happened when, by name.

Each line is a name, and each box a garbage collection, a call to a
traced function, or an interval that the program marked.  Boxes of
the same name that overlap, as when a traced function calls itself, take
up several lines.  Unlike samples, these times are exact.

\\`RET' on a box shows only the time that it took, in every view, and \\`l'
undoes that.  \\`SPC' selects that time instead, as in the
timeline, and \\`[' and \\`]' just where the selection starts and ends.
\\`k' shows only the samples taken inside the boxes that match the
search, or have the same name.  \\`TAB' moves to the next box.

\\{eprof-marker-chart-mode-map}"
  (setq-local hl-line-range-function #'eprof--marker-highlight-range)
  (add-hook 'window-size-change-functions #'eprof--marker-resized nil t))

(defvar-local eprof--marker-label-width nil
  "The width of the names on the left of the marker chart, if it has any.")

(defun eprof--marker-highlight-range ()
  "Return the part of the marker chart's current line to highlight.
That is the name on the left.  The boxes are just backgrounds, which the
highlight would hide, or be hard to tell from."
  (cons (line-beginning-position)
        (if eprof--marker-label-width
            (min (line-end-position)
                 (+ (line-beginning-position) eprof--marker-label-width))
          (line-beginning-position 2))))

(defvar eprof-marker-table-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "O" 'eprof-marker-cycle-sort)
    (define-key map (kbd "TAB") 'next-line)
    (define-key map [backtab] 'previous-line)
    map))

(define-derived-mode eprof-marker-table-mode eprof-marker-mode
  "eprof-marker-table"
  "Mode for the marker table: a line for each marker.

These are garbage collections, calls to traced functions, and intervals
that the program marked.  \\`RET' shows only the time that the
one at point took, in every view, and \\`l' undoes that.
\\`SPC' selects that time instead, as in the timeline, and \\`[' and \\`]'
just where the selection starts and ends.  \\`k' shows only the samples
taken inside the markers that match the search, or have the same name.
\\`O', or clicking a column's title, sorts them.

\\{eprof-marker-table-mode-map}")

(defvar-local eprof--marker-sort 'start
  "Column the marker table is sorted by: `start', `duration' or `name'.")

(defvar-local eprof--marker-echoed nil
  "The text that `eprof--marker-echo' last showed.")

(defconst eprof--marker-table-limit 2000
  "The most lines of the marker table, as drawing many is slow.")

(defun eprof--marker-at-point ()
  (or (get-text-property (point) 'eprof-marker)
      (user-error "No marker at point")))

(defun eprof--marker-echo ()
  "Describe the box at point in the echo area.
Do nothing when the echo area shows another message, as each command
clears the echo area."
  (when (eq eprof--view 'marker-chart)
    (let ((marker (get-text-property (point) 'eprof-marker))
          (current (current-message)))
      (when (and marker
                 (or (null current) (equal current eprof--marker-echoed)))
        (let ((text (eprof--marker-text (eprof--profile) marker))
              (message-log-max nil))
          (setq eprof--marker-echoed text)
          (message "%s" text))))))

(defun eprof-marker-zoom ()
  "Show only the time that the marker at point took, in every view."
  (interactive)
  (let* ((marker (eprof--marker-at-point))
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (start (eprof-marker-start marker))
         (range (cons start (max (1+ start)
                                 (eprof--marker-end-time profile marker)))))
    (unless (equal range (car (eprof-state-ranges state)))
      (eprof--set-ranges (cons range (eprof-state-ranges state))))
    (message "Showing only %s; %s goes back"
             (eprof--marker-text profile marker)
             (substitute-command-keys
              "\\<eprof-view-common-map>\\[eprof-timeline-zoom-out]"))))

(defun eprof-marker-mouse-zoom (event)
  "Show only the time that the marker clicked on took."
  (interactive "e")
  (mouse-set-point event)
  (eprof-marker-zoom))

;; As in the Firefox Profiler's menu of markers.

(defun eprof--marker-select (start end)
  "Select the time from START to END, as dragging in the timeline does.
If either is nil, it stays where it is.  What the views were zoomed into
is the most that can be selected."
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (zoomed (or (car (eprof-state-ranges state))
                     (eprof--full-range profile)))
         (selected (or (eprof-state-preview state) zoomed))
         (from (max (car zoomed) (or start (car selected))))
         (to (min (cdr zoomed) (or end (cdr selected)))))
    ;; An instant takes no time, but something must be selected.
    (when (and start end (= start end))
      (setq to (1+ from)))
    (unless (< from to)
      (user-error (if start "That is after the end of the selection"
                    "That is before the start of the selection")))
    (eprof--strip-cancel-update)
    (setf (eprof-state-preview state) (cons from to))
    (eprof--invalidate t)
    (message "Selected %s, %s; %s undoes it"
             (eprof--format-time (- to from))
             (eprof--range-label profile (cons from to))
             (substitute-command-keys
              "\\<eprof-view-common-map>\\[eprof-timeline-zoom-out]"))))

(defun eprof-marker-select ()
  "Select the time that the marker at point took, as in the timeline."
  (interactive)
  (let ((marker (eprof--marker-at-point)))
    (eprof--marker-select (eprof-marker-start marker)
                          (eprof--marker-end-time (eprof--profile) marker))))

(defun eprof-marker-select-from-start ()
  "Start the selection of time where the marker at point starts."
  (interactive)
  (eprof--marker-select (eprof-marker-start (eprof--marker-at-point)) nil))

(defun eprof-marker-select-from-end ()
  "Start the selection of time where the marker at point ends."
  (interactive)
  (eprof--marker-select (eprof--marker-end-time (eprof--profile)
                                                (eprof--marker-at-point))
                        nil))

(defun eprof-marker-select-to-start ()
  "End the selection of time where the marker at point starts."
  (interactive)
  (eprof--marker-select nil (eprof-marker-start (eprof--marker-at-point))))

(defun eprof-marker-select-to-end ()
  "End the selection of time where the marker at point ends."
  (interactive)
  (eprof--marker-select nil (eprof--marker-end-time (eprof--profile)
                                                    (eprof--marker-at-point))))

(defun eprof-marker-keep-samples ()
  "Show only the samples taken inside some markers, in every view.
They are the markers that match the search, or without one, those with
the same name as the marker at point.  Each thread keeps the samples
inside its own markers.  This is a transform, and is undone like them."
  (interactive)
  (let* ((state (eprof--state))
         (profile (eprof-state-profile state))
         (search (eprof-state-search state))
         (text (or search (eprof-marker-name (eprof--marker-at-point))))
         (transform (list 'inside-markers text (not search))))
    (unless (eprof--times-known-p profile)
      (user-error "%s" (eprof--no-times-text state "This")))
    (let ((times (eprof--marker-times profile text (not search)))
          (thread (eprof-state-thread state)))
      (when (cl-every (lambda (ranges) (= (length ranges) 0)) times)
        (user-error "No time was spent inside markers matching %s" text))
      (when (and thread (= (length (aref times thread)) 0))
        (user-error "Thread %s has no markers matching %s; %s shows others"
                    (aref (eprof-profile-threads profile) thread) text
                    (substitute-command-keys "\\[eprof-select-thread]"))))
    (when (member transform (eprof-state-transforms state))
      (user-error "Already showing only samples inside %s" text))
    (eprof--push-transform transform)))

(defun eprof-marker-copy-description ()
  "Copy the description of the marker at point to the kill ring."
  (interactive)
  (let ((text (substring-no-properties
               (eprof--marker-text (eprof--profile)
                                   (eprof--marker-at-point)))))
    (kill-new text)
    (message "Copied %s" text)))

(defun eprof--marker-keep-text ()
  "Say what `eprof-marker-keep-samples' would do, for menus."
  (with-current-buffer (eprof--menu-buffer)
    (let ((text (or (and eprof--state (eprof-state-search eprof--state))
                    (eprof-marker-name
                     (get-text-property (point) 'eprof-marker)))))
      (if text
          (format "keep samples inside \"%s\"" (eprof--abbreviate text 16))
        "keep samples inside markers"))))

(defconst eprof--marker-menu
  '("Marker"
    ["Zoom into its time" eprof-marker-zoom]
    ["Select its time" eprof-marker-select]
    "--"
    ["Select from its start" eprof-marker-select-from-start]
    ["Select from its end" eprof-marker-select-from-end]
    ["Select up to its start" eprof-marker-select-to-start]
    ["Select up to its end" eprof-marker-select-to-end]
    "--"
    ["Keep samples inside markers" eprof-marker-keep-samples
     :label (concat "K" (substring (eprof--marker-keep-text) 1))
     :active (and eprof--state
                  (eprof--times-known-p (eprof--profile)))]
    "--"
    ["Undo selection or zoom" eprof-timeline-zoom-out
     :active (and eprof--state (eprof--range eprof--state))]
    ["Copy description" eprof-marker-copy-description])
  "Menu of what to do with the marker at point.")

(defun eprof-marker-context-menu (event)
  "Show a menu of what to do with the marker clicked on."
  (interactive "e")
  (mouse-set-point event)
  (eprof--marker-at-point)
  (popup-menu eprof--marker-menu event))

(defun eprof-marker-redisplay ()
  "Redisplay the marker chart or table."
  (interactive)
  (eprof--refresh))

(defun eprof-next-marker (&optional backward)
  "Move to the next box of the marker chart.
If BACKWARD, move to the previous one."
  (interactive)
  (let ((pos (point)) (found nil)
        (here (get-text-property (point) 'eprof-marker)))
    (while (and pos (not found))
      (setq pos (if backward
                    (and (> pos (point-min))
                         (previous-single-property-change
                          pos 'eprof-marker nil (point-min)))
                  (next-single-property-change pos 'eprof-marker)))
      (let ((marker (and pos (get-text-property pos 'eprof-marker))))
        (if (and marker (not (eq marker here)))
            (setq found pos)
          (when (and backward (eql pos (point-min)))
            (setq pos nil)))))
    (if found
        (goto-char found)
      (user-error "No more markers"))))

(defun eprof-previous-marker ()
  "Move to the previous box of the marker chart."
  (interactive)
  (eprof-next-marker t))

(defun eprof--insert-no-markers (state)
  (insert (replace-regexp-in-string
           "^" "  " (eprof--no-markers-text state))
          "\n"))

(defun eprof--marker-goto (marker line column)
  "Go to MARKER, if it is drawn, or else to LINE and COLUMN."
  (let ((pos (and marker (text-property-any (point-min) (point-max)
                                            'eprof-marker marker))))
    (if pos
        (goto-char pos)
      (goto-char (point-min))
      (forward-line (1- line))
      (move-to-column column))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point)))))

(defvar-local eprof--marker-layout nil
  "The `eprof--marker-chart-layout' of the marker chart drawn.")

(defun eprof--marker-chart-layout (state)
  "Return (LABEL-WIDTH COLUMNS) for the marker chart of STATE.
They are those of the timeline, if it is above.  Otherwise, LABEL-WIDTH is
nil, and COLUMNS is the width of the window."
  (let ((window (eprof--part-window state nil t))
        (aligned (eprof--strip-layout state)))
    (if aligned
        (list (car aligned) (cdr aligned))
      (list nil (if window (eprof--window-columns window) 80)))))

(defun eprof--marker-chart-groups (state)
  "Return the rows of STATE's marker chart, for each name.
The result is a list of (NAME . ROWS), with GCs first."
  (eprof--cached-marker-rows
   state (list 'marker-chart (eprof-state-thread state)
               (eprof-state-search state) eprof-downcase-names)
   (lambda ()
     (let ((profile (eprof-state-profile state))
           (names '())
           (groups (make-hash-table :test 'equal)))
       (dolist (marker (eprof--markers state nil t))
         (let ((key (list (eprof--marker-gc-p marker)
                          (eprof--marker-label profile marker))))
           (unless (gethash key groups) (push key names))
           (push marker (gethash key groups))))
       (mapcar (lambda (key)
                 (cons (nth 1 key)
                       (eprof--marker-rows
                        profile (nreverse (gethash key groups)))))
               (cl-stable-sort (nreverse names)
                               (lambda (a b)
                                 (and (car a) (not (car b))))))))))

(defun eprof--marker-groups-between (groups range)
  "Return those of GROUPS with markers in the time RANGE, and their rows there.
GCs are first, and then those that start first there.  See
`eprof--marker-chart-groups'."
  (mapcar
   #'cdr
   (cl-stable-sort
    (cl-loop for (name . rows) in groups
             for shown = (eprof--marker-rows-between rows range)
             when shown
             collect (cl-list*
                      (if (eprof--marker-gc-p (aref (nth 2 (car shown)) 0))
                          -1.0e+INF
                        (cl-loop
                         for row in shown
                         minimize (aref (car row)
                                        (car (eprof--marker-row-part
                                              row range)))))
                      name shown))
    #'< :key #'car)))

(defun eprof--marker-group-help (name rows range)
  "Describe the markers called NAME in ROWS that are in the time RANGE."
  (let ((count 0) (total 0))
    (pcase-dolist ((and row `(,starts ,ends ,_)) rows)
      (pcase-let ((`(,first . ,end) (eprof--marker-row-part row range)))
        (cl-incf count (- end first))
        (cl-loop for i from first below end
                 do (cl-incf total (- (aref ends i) (aref starts i))))))
    (format "%s: %d, %s in all" name count (eprof--format-time total))))

(defun eprof--marker-chart-refresh ()
  "Redraw the marker chart.
Line it up with the timeline, if that is above."
  (let* ((inhibit-read-only t)
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (range (eprof--chart-range state))
         (groups (eprof--marker-groups-between
                  (eprof--marker-chart-groups state) range))
         (old (get-text-property (point) 'eprof-marker))
         (line (line-number-at-pos))
         (column (current-column)))
    (erase-buffer)
    (eprof--setup-lines)
    (setq eprof--marker-label-width nil)
    (if (null groups)
        (eprof--insert-no-markers state)
      (let* ((layout (eprof--marker-chart-layout state))
             (aligned (nth 0 layout))
             (window (get-buffer-window nil t))
             (width (or aligned
                        (min 30 (1+ (cl-loop for (name) in groups
                                             maximize (string-width name))))))
             (columns (if aligned (nth 1 layout)
                        (max 10 (- (nth 1 layout) width 1)))))
        ;; The graphs and the timeline have no left fringe.
        (when aligned (set-window-fringes window 0 nil))
        (setq eprof--marker-layout layout
              eprof--marker-label-width width)
        (insert (propertize (concat (make-string width ?\s)
                                    (eprof--strip-ruler profile range
                                                              columns))
                            'face 'shadow)
                "\n")
        (pcase-dolist (`(,name . ,rows) groups)
          (cl-loop
           with help = (eprof--marker-group-help name rows range)
           for row in rows
           for first = t then nil
           do (insert (propertize
                       (truncate-string-to-width
                        (if first
                            (concat (truncate-string-to-width
                                     name (1- width) nil nil "…")
                                    " ")
                          "")
                        width nil ?\s)
                       'help-echo help)
                      (eprof--marker-line profile row range columns)
                      "\n")))))
    (eprof--marker-goto old line column)))

(defconst eprof--marker-table-columns "%10s %10s  "
  "The format of the marker table's columns: start and duration.")

(defun eprof--marker-table-refresh ()
  "Redisplay the marker table, keeping point on the same marker."
  (let* ((inhibit-read-only t)
         (state (eprof--state))
         (profile (eprof-state-profile state))
         (markers (eprof--markers state))
         (old (get-text-property (point) 'eprof-marker))
         (line (line-number-at-pos))
         (column (current-column))
         (stripe (eprof--stripe-face))
         (threads (eprof-profile-threads profile))
         (left-out (- (length markers) eprof--marker-table-limit))
         (origin (and markers (car (eprof--full-range profile)))))
    (cl-flet ((duration (marker)
                (- (eprof--marker-end-time profile marker)
                   (eprof-marker-start marker))))
      (pcase eprof--marker-sort
        (`duration (setq markers (cl-stable-sort markers #'> :key #'duration)))
        (`name (setq markers (cl-stable-sort
                              markers #'string<
                              :key (lambda (marker)
                                     (eprof--marker-label profile marker))))))
      (erase-buffer)
      (eprof--setup-lines)
      (when (null markers)
        (eprof--insert-no-markers state))
      (let ((width (cl-loop with width = 0
                            for marker in markers
                            repeat eprof--marker-table-limit
                            do (setq width (max width
                                                (string-width
                                                 (eprof--marker-label
                                                  profile marker))))
                            finally return (min 50 width))))
        (cl-loop
         for marker in markers
         for n from 1 to eprof--marker-table-limit
         do (let ((start (point))
                  (label (eprof--marker-label profile marker))
                  (thread (and (not (eprof--marker-gc-p marker))
                               (null (eprof-state-thread state))
                               (eprof-marker-thread marker))))
              (insert (propertize
                       (format eprof--marker-table-columns
                               ;; It may begin before profiling did.
                               (let ((time (- (eprof-marker-start marker)
                                              origin)))
                                 (concat (if (< time 0) "-" "")
                                         (eprof--format-time (abs time))))
                               (eprof--format-time (duration marker)))
                       'face 'eprof-number-face)
                      (propertize
                       (truncate-string-to-width label width nil ?\s "…")
                       'face (and (eprof--marker-gc-p marker)
                                  'eprof-foreign-face)
                       'mouse-face 'highlight
                       'help-echo (concat (eprof--marker-text profile
                                                                    marker)
                                          "\nmouse-2: show only this time"))
                      "  "
                      (propertize
                       (concat (eprof--marker-details marker)
                               (and thread
                                    (format ", in %s" (aref threads thread))))
                       'face 'shadow)
                      "\n")
              (put-text-property start (point) 'eprof-marker marker)
              (when (and stripe (cl-evenp n))
                (add-face-text-property start (point) stripe t)))))
      (when (> left-out 0)
        (insert (propertize (format "  … %d more: choose a time range, a \
thread or a search\n" left-out)
                            'face 'shadow))))
    (eprof--marker-goto old line column)))

(defun eprof-marker-cycle-sort ()
  "Sort the marker table by the next column."
  (interactive)
  (setq eprof--marker-sort
        (pcase eprof--marker-sort
          (`start 'duration) (`duration 'name) (_ 'start)))
  (message "Sorted by %s" eprof--marker-sort)
  (eprof--marker-table-refresh))

(defun eprof--marker-resized (window)
  "Redraw the marker chart in WINDOW if the window's width changed."
  (when (windowp window)
    (with-current-buffer (window-buffer window)
      (when (eq eprof--view 'marker-chart)
        (eprof--marker-chart-align (eprof--state))))))

(defun eprof--marker-chart-align (state)
  "Redraw STATE's marker chart, if it is shown and its layout changed."
  (let ((buffer (eprof--part-buffer state)))
    (when (and buffer
               (eq (buffer-local-value 'eprof--view buffer) 'marker-chart)
               (get-buffer-window buffer t))
      (with-current-buffer buffer
        (unless (equal eprof--marker-layout
                       (eprof--marker-chart-layout state))
          (eprof--marker-chart-refresh))))))

(defun eprof-marker-chart (&optional reload)
  "Show the marker chart of the last profile, as in the Firefox Profiler.
It is a timeline of garbage collections, of calls to traced functions,
and of the intervals that the program marked, for profilers that record
them, such as SBCL's sb-sprof.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'marker-chart state))))

(defun eprof-marker-table (&optional reload)
  "Show the markers of the last profile in a table.
See `eprof-marker-chart' for what they are.

Called from outside the profile views, show the profile shown last.
With prefix argument RELOAD, fetch it again first: see `eprof-reload'."
  (interactive "P")
  (eprof--call-with-profile
   reload (lambda (state) (eprof--show 'marker-table state))))

;;;;; Menu bar

(defun eprof--toggle-option (symbol)
  "Toggle the boolean option SYMBOL, redisplaying the profile views."
  (eprof--set-and-refresh symbol (not (symbol-value symbol)))
  (message "%s %s" symbol (if (symbol-value symbol) "on" "off")))

(defun eprof-toggle-downcase-names ()
  "Toggle `eprof-downcase-names'."
  (interactive)
  (eprof--toggle-option 'eprof-downcase-names))

(defun eprof-toggle-highlight-line ()
  "Toggle `eprof-highlight-line'."
  (interactive)
  (eprof--toggle-option 'eprof-highlight-line))

(defun eprof-toggle-stripes ()
  "Toggle `eprof-stripes'."
  (interactive)
  (eprof--toggle-option 'eprof-stripes))

(defun eprof--menu-transforms-p ()
  (and eprof--state (eprof-state-transforms eprof--state) t))

(defconst eprof--menu-display
  `("Display"
    ,@(eprof--menu-items eprof--display-options)
    "--"
    ["Customize..." eprof-customize])
  "The Display submenu of the Profile menu.")

(defconst eprof--menu-hide-frames
  ["Hide frames" eprof-toggle-hidden-frames
   :label (format "Hide %s frames"
                  (or (and eprof--state
                           (eprof--hideable-label
                            (eprof--profile)))
                      "profiler"))
   :style toggle
   :active (and eprof--state
                (eprof--hideable-label (eprof--profile)))
   :selected (and eprof--state
                  (eprof-state-hide eprof--state))]
  "The option to hide frames, in the Profile menu.")

(defconst eprof--menu-profile
  `(["Fetch again" eprof-reload]
    ["Load..." eprof-find-file]
    ("Export" ,@(eprof--menu-items eprof--exports)))
  "The commands about the whole profile, in the Profile menu.")

(easy-menu-define eprof-view-menu
  (list eprof-view-mode-map eprof-graph-mode-map)
  "Menu of the profile views."
  `("Profile"
    ,@(eprof--menu-items eprof--views)
    ["Timeline" eprof-timeline
     :style toggle
     :selected eprof-show-timeline
     :active (and eprof--state
                  (eprof--times-known-p (eprof--profile)))]
    ["Go to timeline" eprof-other-view
     :active (and eprof--state
                  (eprof--times-known-p (eprof--profile)))]
    ,@(eprof--menu-items (list eprof--full-frame-option))
    "--"
    ("Transform"
     ,@(eprof--menu-items
        eprof--transforms
        :active '(not (derived-mode-p 'eprof-marker-mode)))
     "--"
     ["Keep samples inside markers" eprof-marker-keep-samples
      :active (derived-mode-p 'eprof-marker-mode)])
    ["Undo last transform" eprof-pop-transform
     :active (eprof--menu-transforms-p)]
    ["Undo time range" eprof-timeline-zoom-out
     :active (and eprof--state (eprof--range eprof--state))]
    ["Go back to a step..." eprof-pop-to-transform
     :active (eprof--menu-transforms-p)]
    "--"
    ["Filter stacks..." eprof-filter]
    ["Search..." eprof-search]
    ["Thread..." eprof-select-thread]
    ,eprof--menu-hide-frames
    "--"
    ,@(eprof--menu-items
       eprof--function-commands
       :active '(not (derived-mode-p 'eprof-marker-mode)))
    "--"
    ("Call tree"
     :visible (derived-mode-p 'eprof-tree-mode)
     ["Expand or collapse" eprof-tree-toggle]
     ["Expand all below" eprof-tree-expand-all]
     ["Collapse, hot paths, expand all" eprof-tree-cycle-global]
     ["Go to caller" eprof-tree-parent]
     ["Inverted" eprof-tree-toggle-inverted
      :style toggle
      :active (eq eprof--view 'tree)
      :selected (and eprof--state
                     (eprof-state-inverted eprof--state))]
     ["Next match" eprof-next-match]
     ["Previous match" eprof-previous-match])
    ("Function list"
     :visible (derived-mode-p 'eprof-table-mode)
     ["Callers and callees" eprof-table-select]
     ["Sort by next column" eprof-table-cycle-sort])
    ("Flame graph"
     :visible (and (bound-and-true-p eprof-graph-mode)
                   (memq eprof--view '(callers callees)))
     ["Zoom into frame" eprof-flamegraph-zoom]
     ["Zoom out" eprof-flamegraph-zoom-out]
     ["Reset zoom" eprof-flamegraph-zoom-reset]
     ["Back" eprof-flamegraph-back]
     ["Forward" eprof-flamegraph-forward])
    (,(car eprof--marker-menu)
     :visible (derived-mode-p 'eprof-marker-mode)
     ,@(cdr eprof--marker-menu)
     "--"
     ["Sort table by next column" eprof-marker-cycle-sort
      :active (eq eprof--view 'marker-table)])
    ,eprof--menu-display
    "--"
    ,@eprof--menu-profile
    ["All commands..." eprof-menu]
    "--"
    ["Quit" eprof-quit]))

(defun eprof--menu-in-view (item)
  "Return the menu ITEM, a submenu or a list of items, made to run its
commands in the view under the timeline.
Show the key of a command if the timeline passes it on to the view: the
menu cannot find it, as the key runs `eprof-timeline-run-in-view'."
  (cond ((vectorp item)
         (let ((command (aref item 1)))
           (if (not (and command (symbolp command)))
               item
             (let ((key (where-is-internal command eprof-view-mode-map t)))
               (vconcat
                (list (aref item 0)
                      `(eprof--strip-call-in-view ',command))
                (and key
                     (eq (lookup-key eprof-timeline-mode-map key)
                         'eprof-timeline-run-in-view)
                     (list :keys (key-description key)))
                (substring item 2))))))
        ((consp item) (mapcar #'eprof--menu-in-view item))
        (t item)))

(easy-menu-define eprof--timeline-menu-bar eprof-timeline-mode-map
  "Menu of the timeline."
  `("Profile"
    ,@(eprof--menu-in-view (eprof--menu-items eprof--views))
    ["Hide timeline" eprof-timeline]
    ["Go to view" eprof-other-view]
    ,@(eprof--menu-in-view
       (eprof--menu-items (list eprof--full-frame-option)))
    "--"
    ["Start selecting" eprof-timeline-mark]
    ["Zoom into selection" eprof-timeline-zoom]
    ["Undo selection or zoom" eprof-timeline-zoom-out]
    ["Undo last transform" eprof-pop-transform
     :active (eprof--menu-transforms-p)]
    ["Clear mark or selection" eprof-timeline-cancel]
    "--"
    ["Only this thread, or all" eprof-timeline-select-thread]
    ["Thread..." eprof-select-thread]
    ["Filter stacks..." eprof-filter]
    ["Search..." eprof-search]
    ,eprof--menu-hide-frames
    "--"
    ,(eprof--menu-in-view eprof--menu-display)
    "--"
    ,@(eprof--menu-in-view eprof--menu-profile)
    ["All commands..." eprof-timeline-menu]
    "--"
    ,(eprof--menu-in-view ["Quit" eprof-quit])))

;;;;; Loading files

(defvar eprof-file-readers
  '(eprof-file-read-file eprof-emacs-read-file eprof-firefox-read-file
    eprof-speedscope-read-file eprof-chrome-read-file eprof-perf-read-file eprof-folded-read-file)
  "Functions that read profiles in files, for `eprof-find-file'.
Each is called with the name of the file, in a buffer with its
contents, and returns a profile made by `eprof-parse-profile', or nil
if the file is not in its format.")

(defun eprof-find-file (file)
  "Load a profile from FILE, and show it.
FILE may have been written by `eprof-export' or by another program that
writes .eprof files, or be in one of the other formats of
`eprof-file-readers': the profiles that `profiler-report-write-profile'
saves, those of the Firefox Profiler and speedscope, those and the traces
of Chrome and Node.js, the output of `perf script', and folded stacks.
As it is not in a running program, the disassembly of its functions is
not available, but their sources may be: see `eprof-view-source'."
  (interactive (list (read-file-name "Load profile: " nil nil t)))
  (message nil)
  (let* ((profile (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (eprof--with-less-gc
                      (run-hook-with-args-until-success 'eprof-file-readers
                                                        file))))
         ;; Such as that part of the file was skipped.
         (warning (current-message)))
    (unless profile
      (user-error "%s is not a profile that eprof can read" file))
    (prog1 (eprof-show profile :name (eprof--unique-name
                                      (file-name-nondirectory file)))
      (when warning
        (message "%s" warning)))))

(provide 'eprof)

;;; eprof.el ends here
