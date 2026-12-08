;;; monk-cli.el --- Terminal progress for batch Monk  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov

;; Author: Teodor Zlatanov <tzz@lifelogs.com>
;; Keywords: tools, unix

;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;;; Commentary:

;; What `emacs --batch' shows on a terminal while a run is in progress.
;; `monk-ui.el' is for a live Emacs; this is for the agent and the
;; batch entry points, where output is a byte stream.
;;
;; When standard error is a terminal, one status line at the bottom is
;; rewritten in place: a spinner, the pass, how far through the nodes,
;; and the machine, type, and name of the resource in progress.  Every
;; result that changed or failed is printed above it as a permanent
;; line the moment it finishes.  Kept and skipped results only move the
;; counter.  At run end the status line is replaced by the summary.
;;
;;   ⠹ pass 1  7/11  kamen     rsync        home files
;;
;; Columns are sized once per run from the longest machine name and
;; type name in the run, so the line does not jump between resources.
;; Every line rewritten in place stops one column short of the
;; terminal's width (`monk-cli-fit'): a line that reaches the last
;; column leaves the cursor at the edge, where the next redraw or a
;; resize scatters copies of it down the screen.
;; When standard error is not a terminal (a pipe, a log file, launchd),
;; nothing is rewritten: the permanent lines and the summary print as
;; before, and no spinner bytes reach the log.
;;
;; Color is on when the terminal claims to support it; `monk-cli-color'
;; overrides.  `NO_COLOR' in the environment turns it off, as the
;; convention says.

;;; Code:

(require 'cl-lib)
(require 'monk)

(defgroup monk-cli nil
  "Terminal output of batch Monk."
  :group 'monk
  :prefix "monk-cli-")

(defcustom monk-cli-color 'auto
  "Whether to color terminal output: `auto', t, or nil."
  :type '(choice (const auto) (const t) (const nil)))

(defcustom monk-cli-spinner-interval 0.1
  "Seconds between spinner frames while a resource runs."
  :type 'number)

(defconst monk-cli-spinner-frames ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"]
  "Spinner frames for a UTF-8 terminal: the 2x3 braille roll.")

(defcustom monk-cli-idle-interval 0.25
  "Seconds between frames of the watching line, shown between runs.
Slower than the run spinner: nothing is happening, it only says the
agent is alive.  Nil turns the idle line off."
  :type '(choice (const nil) number))

(defcustom monk-cli-columns-refresh-interval 60
  "Seconds the terminal width is trusted before `stty size' is asked again.
A resize is missed for at most this long; the lines rewritten in
place are fitted to the new width at the next redraw after it."
  :type 'number)

(defconst monk-cli-ascii-spinner-frames ["|" "/" "-" "\\"]
  "Spinner frames for a terminal without UTF-8.")

(defconst monk-cli-status-glyphs
  `((,monk-status-kept . "✓") (,monk-status-repaired . "●") (,monk-status-would-repair . "◐")
    (,monk-status-partial . "◔") (,monk-status-failed . "✗") (,monk-status-skipped . "–")
    (,monk-status-unreachable . "⊘"))
  "One glyph per status, as in `monk-ui'.")

(defconst monk-cli-status-ascii
  `((,monk-status-kept . "ok") (,monk-status-repaired . "**") (,monk-status-would-repair . "~~")
    (,monk-status-partial . "~!") (,monk-status-failed . "!!") (,monk-status-skipped . "--")
    (,monk-status-unreachable . "xx"))
  "ASCII stand-ins for the glyphs.")

(defconst monk-cli-status-colors
  `((,monk-status-kept . "32") (,monk-status-repaired . "34") (,monk-status-would-repair . "35")
    (,monk-status-partial . "33") (,monk-status-failed . "31") (,monk-status-skipped . "90")
    (,monk-status-unreachable . "35"))
  "SGR color per status: green, blue, magenta, yellow, red, grey.")

(defconst monk-cli-max-name-width 60
  "Longest resource name shown before the middle is elided.")

(defconst monk-cli-min-machine-width 6
  "Machine column never narrower than this.")

;;;; Terminal facts

(defvar monk-cli--tty nil
  "Non-nil when standard error is a terminal.  Set by `monk-cli-enable'.")

(defvar monk-cli--utf8 nil
  "Non-nil when the terminal takes UTF-8.")

(defun monk-cli-stderr-tty-p ()
  "Return non-nil when standard error of this Emacs is a terminal.
Emacs has no `isatty', and a subprocess started by `call-process'
does not inherit our stderr in batch, so `test -t 2' cannot answer.
What can: the file that /dev/fd/2 resolves to is a character device
on a terminal (`c' in its mode string) and a pipe or a regular file
otherwise.  The device name is not used, because macOS spells it
/dev/ttysNNN and Linux /dev/pts/N, and macOS makes /dev/stderr a
link to /dev/fd/2.  In a live Emacs this is always nil."
  (and noninteractive
       (let ((modes (condition-case nil
                        (file-attribute-modes
                         (file-attributes
                          (file-truename (if (file-exists-p "/dev/fd/2") "/dev/fd/2" "/dev/stderr"))))
                      (error nil))))
         (and (stringp modes) (eq (aref modes 0) ?c)))))

(defun monk-cli-utf8-p ()
  "Return non-nil when the locale says UTF-8."
  (let ((lang (or (getenv "LC_ALL") (getenv "LC_CTYPE") (getenv "LANG") "")))
    (and (string-match-p "[Uu][Tt][Ff]-?8" lang) t)))

(defun monk-cli-color-p ()
  "Return non-nil when output may carry SGR sequences."
  (pcase monk-cli-color
    ('nil nil)
    ('t t)
    (_ (and monk-cli--tty
            (null (getenv "NO_COLOR"))
            (let ((term (or (getenv "TERM") "")))
              (and (not (equal term "dumb")) (not (string-empty-p term))))))))

(defvar monk-cli--columns nil
  "Terminal width last found, or nil.")

(defvar monk-cli--columns-time 0
  "When `monk-cli--columns' was found, as `float-time'.")

(defun monk-cli--terminal-size-columns ()
  "Return the width `stty size' reports for the terminal, or nil.
The terminal is the device standard error sits on, the one the key
reader uses; /dev/tty is the fallback, which a process without a
controlling terminal does not have."
  (let* ((device (or (monk-cli-stderr-device) "/dev/tty"))
         (out (with-output-to-string
                (with-current-buffer standard-output
                  (call-process "sh" nil t nil "-c"
                                (format "stty size 2>/dev/null <%s" (shell-quote-argument device)))))))
    (save-match-data
      (and (string-match "[0-9]+ \\([0-9]+\\)" out)
           (let ((n (string-to-number (match-string 1 out))))
             (and (> n 0) n))))))

(defun monk-cli-columns ()
  "Return the terminal width: `stty size' on the tty, else $COLUMNS, else 80.
The shell keeps $COLUMNS current only for its own children and rarely
exports it, so the terminal is asked first, and asked again after
`monk-cli-columns-refresh-interval' seconds: a resize during a long
run or a long watch is picked up at the next redraw after that."
  (when (or (null monk-cli--columns)
            (> (- (float-time) monk-cli--columns-time) monk-cli-columns-refresh-interval))
    (setq monk-cli--columns
          (or (and monk-cli--tty (monk-cli--terminal-size-columns))
              (let ((c (getenv "COLUMNS")))
                (and c (> (string-to-number c) 0) (string-to-number c)))
              80)
          monk-cli--columns-time (float-time)))
  monk-cli--columns)

(defun monk-cli-fit-width ()
  "Return the columns a line rewritten in place may use: the width less one.
A line that reaches the last column leaves the cursor at the edge;
the terminal then wraps it or holds it there, and the next redraw or
a resize scatters copies of the line down the screen."
  (max 1 (1- (monk-cli-columns))))

;;;; Formatting

(defun monk-cli--color (code text)
  "Wrap TEXT in SGR CODE when color is on."
  (if (and code (monk-cli-color-p))
      (format "\e[%sm%s\e[0m" code text)
    text))

(defun monk-cli-glyph (status)
  "Return the glyph for STATUS, colored when possible."
  (monk-cli--color (alist-get status monk-cli-status-colors)
                   (or (alist-get status (if monk-cli--utf8 monk-cli-status-glyphs monk-cli-status-ascii))
                       (format "%s" status))))

(defun monk-cli-elide (text width)
  "Return TEXT at most WIDTH wide, with the middle replaced by an ellipsis."
  (let ((w (string-width text)))
    (if (<= w width)
        text
      (let* ((mark (if monk-cli--utf8 "…" "..."))
             (keep (- width (string-width mark)))
             (head (/ (1+ keep) 2))
             (tail (- keep head)))
        (concat (truncate-string-to-width text head)
                mark
                (substring text (- (length text) tail)))))))

(defun monk-cli-pad (text width)
  "Return TEXT padded with spaces to WIDTH display columns."
  (let ((w (string-width text)))
    (if (>= w width) text (concat text (make-string (- width w) ?\s)))))

(defconst monk-cli-sgr-regexp "\e\\[[0-9;]*m"
  "One SGR sequence, as `monk-cli--color' writes them: zero columns wide.")

(defconst monk-cli-sgr-reset "\e[0m"
  "The SGR sequence that ends a colored span.")

(defun monk-cli-visible-width (text)
  "Return the display width of TEXT with its SGR sequences not counted."
  (string-width (replace-regexp-in-string monk-cli-sgr-regexp "" text t t)))

(defun monk-cli--cut-visible (text width)
  "Return the longest prefix of TEXT at most WIDTH columns wide, SGR kept.
A cut inside a colored span gets the reset appended, so the color
does not run on into what follows."
  (let ((pos 0) (used 0) (end (length text)) (open nil) (done nil))
    (while (and (< pos end) (not done))
      (if (and (eq (aref text pos) ?\e)
               (eq (string-match monk-cli-sgr-regexp text pos) pos))
          (setq open (not (equal (match-string 0 text) monk-cli-sgr-reset))
                pos (match-end 0))
        (let ((w (char-width (aref text pos))))
          (if (> (+ used w) width)
              (setq done t)
            (setq used (+ used w)
                  pos (1+ pos))))))
    (concat (substring text 0 pos) (if open monk-cli-sgr-reset ""))))

(defun monk-cli-fit (text width)
  "Return TEXT at most WIDTH columns wide, as the terminal counts them.
SGR sequences are free.  A line too wide first loses the second space
of each double-space separator; one still too wide loses its tail
under an ellipsis."
  (save-match-data
    (if (<= (monk-cli-visible-width text) width)
        text
      (let ((tight (replace-regexp-in-string "  +" " " text t t)))
        (if (<= (monk-cli-visible-width tight) width)
            tight
          (let ((mark (if monk-cli--utf8 "…" "...")))
            (concat (monk-cli--cut-visible tight (max 0 (- width (string-width mark)))) mark)))))))

;;;; State of the run in progress

(defvar monk-cli--machine-width monk-cli-min-machine-width
  "Width of the machine column for the current run.")

(defvar monk-cli--type-width 8
  "Width of the type column for the current run.")

(defvar monk-cli--total 0
  "Nodes in the current run.")

(defvar monk-cli--done 0
  "Nodes finished in the current pass.")

(defvar monk-cli--pass 1
  "Current pass number.")

(defvar monk-cli--frame 0
  "Spinner frame index.")

(defvar monk-cli--current nil
  "The node in progress, or nil.")

(defvar monk-cli--timer nil
  "Timer that advances the spinner between progress events.")

(defvar monk-cli--idle-timer nil
  "Timer that animates the watching line between runs.")

(defvar monk-cli--idle-text-function nil
  "Function that returns the text after the spinner on the watching line.")

(defvar monk-cli--dry-run nil
  "Non-nil while the run in progress is a dry run; the status line marks it.")

(defvar monk-cli--status-shown nil
  "Non-nil when a status line is on the terminal and must be erased first.")

(defun monk-cli--write (text)
  "Write TEXT to the terminal, bypassing `message' and its newline."
  (send-string-to-terminal text))

(defun monk-cli--erase-status ()
  "Clear the status line, when one is shown."
  (when monk-cli--status-shown
    (monk-cli--write "\r\e[2K")
    (setq monk-cli--status-shown nil)))

(defun monk-cli--status-text ()
  "Return the status line for the node in progress."
  (let* ((spinner (monk-cli-spinner-frame))
         (width (length (number-to-string monk-cli--total)))
         (counter (format (format "%%spass %%d  %%%dd/%%d" width)
                          (if monk-cli--dry-run (concat (monk-cli-plan-mark) " ") "")
                          monk-cli--pass monk-cli--done monk-cli--total))
         (node monk-cli--current)
         (fixed (+ 2 (string-width counter) 2 monk-cli--machine-width 2 monk-cli--type-width 2))
         (name-width (max 10 (min monk-cli-max-name-width (- (monk-cli-columns) fixed 1)))))
    (if (null node)
        (format "%s %s" spinner counter)
      (format "%s %s  %s  %s  %s"
              spinner counter
              (monk-cli-pad (oref (monk-node-machine node) name) monk-cli--machine-width)
              (monk-cli--color "90" (monk-cli-pad (monk-resource-type (monk-node-resource node))
                                                  monk-cli--type-width))
              (monk-cli-elide (oref (monk-node-resource node) name) name-width)))))

(defun monk-cli--draw-status ()
  "Rewrite the status line in place, fitted to the terminal."
  (when monk-cli--tty
    (monk-cli--write (concat "\r\e[2K" (monk-cli-fit (monk-cli--status-text) (monk-cli-fit-width))))
    (setq monk-cli--status-shown t)))

(defun monk-cli--tick ()
  "Advance the spinner and redraw."
  (cl-incf monk-cli--frame)
  (monk-cli--draw-status))

(defconst monk-cli-plan-glyph "◌"
  "Marks a dry run on a UTF-8 terminal: a dotted circle, nothing filled in.
Next to the result glyphs it reads as the outline of a run that did
not touch anything.  Purple, like would-repair.")

(defconst monk-cli-plan-ascii "PLAN"
  "Marks a dry run on a terminal without UTF-8.")

(defun monk-cli-plan-mark ()
  "Return the dry-run mark, colored, for the terminal in use."
  (monk-cli--color "35" (if monk-cli--utf8 monk-cli-plan-glyph monk-cli-plan-ascii)))

(defun monk-cli-spinner-frame ()
  "Return the current spinner frame, colored, for the terminal in use."
  (let ((frames (if monk-cli--utf8 monk-cli-spinner-frames monk-cli-ascii-spinner-frames)))
    (monk-cli--color "36" (aref frames (% monk-cli--frame (length frames))))))

;;;; The watching line
;;
;; Between runs the agent sits in `accept-process-output'.  On a tty
;; the last line shows the same braille roll, slower, with what the
;; watch is doing, rewritten in place like the run status line, so a
;; glance at the terminal says the agent is alive and since when.
;; Permanent lines go above it as before.

(defun monk-cli--draw-idle ()
  "Rewrite the watching line in place, fitted to the terminal."
  (when (and monk-cli--tty (not monk-cli--current))
    (cl-incf monk-cli--frame)
    (monk-cli--write
     (concat "\r\e[2K"
             (monk-cli-fit (concat (monk-cli-spinner-frame) " "
                                   (monk-cli--color "90" (or (and monk-cli--idle-text-function
                                                                  (funcall monk-cli--idle-text-function))
                                                             "watching")))
                           (monk-cli-fit-width))))
    (setq monk-cli--status-shown t)))

(defun monk-cli-idle-start (text-function)
  "Show the watching line, with TEXT-FUNCTION giving its text, until a run starts.
Does nothing off a tty or with `monk-cli-idle-interval' nil."
  (monk-cli-idle-stop)
  (setq monk-cli--idle-text-function text-function)
  (when (and monk-cli--tty monk-cli-idle-interval)
    (setq monk-cli--idle-timer
          (run-at-time 0 monk-cli-idle-interval #'monk-cli--draw-idle))))

(defun monk-cli-idle-stop ()
  "Take the watching line down."
  (when monk-cli--idle-timer
    (cancel-timer monk-cli--idle-timer)
    (setq monk-cli--idle-timer nil))
  (monk-cli--erase-status))

(defun monk-cli-print-result (result)
  "Print RESULT as one permanent line above the status line."
  (monk-cli--erase-status)
  (let* ((status (monk-result-status result))
         (name (monk-cli-elide (monk-result-name result) monk-cli-max-name-width))
         (comment (monk-result-comment result))
         (line (format "%s %s  %s  %s%s"
                       (monk-cli-glyph status)
                       (monk-cli-pad (monk-result-machine result) monk-cli--machine-width)
                       (monk-cli--color "90" (monk-cli-pad (monk-result-type result) monk-cli--type-width))
                       name
                       (if comment (monk-cli--color "90" (concat "  " comment)) ""))))
    (if monk-cli--tty
        (monk-cli--write (concat line "\n"))
      (message "%s" line))))

(defun monk-cli-print-line (text)
  "Print TEXT as a permanent line, keeping the status line below it."
  (monk-cli--erase-status)
  (if monk-cli--tty
      (monk-cli--write (concat text "\n"))
    (message "%s" text))
  (cond (monk-cli--current (monk-cli--draw-status))
        (monk-cli--idle-timer (monk-cli--draw-idle))))

;;;; Progress hook

(defun monk-cli--size-columns (nodes)
  "Set the machine and type widths from NODES, once per run."
  (setq monk-cli--machine-width
        (max monk-cli-min-machine-width
             (apply #'max 0 (mapcar (lambda (n) (string-width (oref (monk-node-machine n) name))) nodes)))
        monk-cli--type-width
        (max 6 (apply #'max 0 (mapcar (lambda (n) (string-width (monk-resource-type (monk-node-resource n))))
                                      nodes)))))

(defun monk-cli--progress (event data)
  "Handle progress EVENT with DATA on the terminal."
  (pcase event
    ('run-start
     (let ((nodes (plist-get data :nodes)))
       (when monk-cli--idle-timer
         (cancel-timer monk-cli--idle-timer)
         (setq monk-cli--idle-timer nil)
         (monk-cli--erase-status))
       (monk-cli--size-columns nodes)
       (setq monk-cli--total (length nodes)
             monk-cli--done 0
             monk-cli--pass 1
             monk-cli--frame 0
             monk-cli--current nil
             monk-cli--dry-run (and (plist-get data :run) (monk-run-dry-run (plist-get data :run))))
       (when monk-cli--tty
         (setq monk-cli--timer
               (run-at-time monk-cli-spinner-interval monk-cli-spinner-interval #'monk-cli--tick)))))
    ('node-start
     (setq monk-cli--current (plist-get data :node))
     (monk-cli--draw-status))
    ('node-end
     (cl-incf monk-cli--done)
     (setq monk-cli--current nil)
     (let ((result (plist-get data :result)))
       (when (or (monk-result-changed-p result) (monk-result-failed-p result)
                 (eq (monk-result-status result) monk-status-unreachable))
         (monk-cli-print-result result)))
     (monk-cli--draw-status))
    ('pass-end
     (setq monk-cli--pass (1+ (plist-get data :pass))
           monk-cli--done 0))
    ('run-end
     (when monk-cli--timer
       (cancel-timer monk-cli--timer)
       (setq monk-cli--timer nil))
     (monk-cli--erase-status)
     (setq monk-cli--current nil)
     ;; back to the watching line; the summary line the caller prints
     ;; next goes above it, as `monk-cli-print-line' redraws it
     (when (and monk-cli--idle-text-function monk-cli-idle-interval monk-cli--tty)
       (setq monk-cli--idle-timer
             (run-at-time monk-cli-idle-interval monk-cli-idle-interval #'monk-cli--draw-idle))))))

(defun monk-cli-summary-line (run)
  "Return the one-line summary of RUN with colored counts.
A partial run, one a watch or :only restricted, says how many
resources it left out instead of counting them as skipped: those are
not a verdict on anything."
  (let* ((parts nil)
         (unselected (monk-run-unselected-count run))
         (offline (monk-run-offline-count run))
         (refused (monk-run-refused-count run))
         (updates (monk-run-pending-updates-count run)))
    ;; a dry run says so first: on a clean host its counts are all
    ;; kept and read exactly like an apply otherwise
    (when (monk-run-dry-run run)
      (push (concat (monk-cli-plan-mark) " dry run") parts))
    (dolist (status (list monk-status-repaired monk-status-would-repair monk-status-partial
                          monk-status-failed monk-status-unreachable monk-status-kept monk-status-skipped))
      (let ((n (- (monk-run-count run status) (if (eq status monk-status-skipped) unselected 0))))
        (when (> n 0)
          (push (format "%s %d %s" (monk-cli-glyph status) n status) parts))))
    (concat (string-join (nreverse parts) "  ")
            (if (> offline 0) (monk-cli--color "90" (format "  offline: %d" offline)) "")
            (if (> refused 0) (monk-cli--color "33" (format "  refused: %d" refused)) "")
            (if (> updates 0) (monk-cli--color "36" (format "  updates: %d" updates)) "")
            (if (> unselected 0)
                (monk-cli--color "90" (format "  partial: %d of %d" (- (length (monk-run-results run)) unselected)
                                              (length (monk-run-results run))))
              "")
            (monk-cli--color "90" (format "  %d pass%s" (monk-run-passes run)
                                          (if (= 1 (monk-run-passes run)) "" "es")))
            (if (monk-run-flapping-p run)
                (monk-cli--color "33" (format "  flapping: %s"
                                              (mapconcat #'cdr (monk-run-flapping run) ", ")))
              ""))))

;;;; Keys from the terminal
;;
;; A batch Emacs never reads its keyboard: `read-event' in batch reads
;; stdin a line at a time, and the agent's stdin may be a pipe or
;; closed.  The terminal itself is still there: the character device
;; that standard error resolves to.  A small `sh' puts that device in
;; raw mode and `cat's it into a pipe, so every key press arrives as
;; process output inside the agent's `accept-process-output' wait.
;; `stty' is restored when the reader stops and when Emacs exits.

(defvar monk-cli--keys-process nil
  "The reader process behind `monk-cli-keys-start', or nil.")

(defvar monk-cli--keys-device nil
  "The terminal device the key reader put in raw mode, or nil.")

(defvar monk-cli--keys-bindings nil
  "Alist of (CHAR FUNCTION DESCRIPTION) in effect while keys are read.")

(defvar monk-cli--keys-note nil
  "Text `monk-cli-keys-help' appends after the bindings, or nil.
For keys the reader does not see, such as C-c, which the terminal
turns into SIGINT before any process reads it.")

(defconst monk-cli-keys-default-label "keys"
  "What `monk-cli-keys-help' starts with when the caller named no label.")

(defvar monk-cli--keys-label nil
  "What `monk-cli-keys-help' starts with, or nil for the default.
A caller names what the keys drive, \"autopilot keys\" say, so the
items after it can stay short.")

(defun monk-cli-stderr-device ()
  "Return the path of the terminal device this Emacs writes standard error to.
Nil when standard error is not a terminal.  The name comes from the
process's own `ttname' attribute, which the kernel supplies (procfs on
Linux, `devname' on macOS), with the device file resolved from
/dev/fd/2 as the fallback.  That fallback is Linux-only in practice:
on macOS /dev/fd/2 is not a symlink, `file-truename' returns it
unchanged, and a child process that opens \"/dev/fd/2\" gets its own
standard error, which `call-process' points at /dev/null."
  (when (monk-cli-stderr-tty-p)
    (let ((named (alist-get 'ttname (process-attributes (emacs-pid))))
          (resolved (file-truename (if (file-exists-p "/dev/fd/2") "/dev/fd/2" "/dev/stderr"))))
      (cond
       ((and (stringp named) (not (string-empty-p named))
             (file-exists-p (if (string-prefix-p "/" named) named (concat "/dev/" named))))
        (if (string-prefix-p "/" named) named (concat "/dev/" named)))
       ((and (stringp named) (not (string-empty-p named))
             ;; Linux spells pts/0 as "/dev/pts0" in the attribute; try the slash form
             (string-match "\\`/dev/pts\\([0-9]+\\)\\'" named)
             (file-exists-p (format "/dev/pts/%s" (match-string 1 named))))
        (format "/dev/pts/%s" (match-string 1 named)))
       ((not (string-prefix-p "/dev/fd/" resolved)) resolved)))))

(defun monk-cli--keys-filter (_process keys)
  "Dispatch each character of KEYS through `monk-cli--keys-bindings'.
A key that is not bound is ignored; `?' and `h' print the bindings.
An error in a handler is printed, not raised, so a bad key cannot
take the agent down."
  (dolist (char (string-to-list keys))
    (let ((binding (assq char monk-cli--keys-bindings)))
      (cond
       (binding
        (condition-case err
            (funcall (nth 1 binding))
          (error (monk-cli-print-line (format "key `%s': %s" (single-key-description char)
                                              (error-message-string err))))))
       ((memq char '(?? ?h))
        (monk-cli-print-line (monk-cli-keys-help)))))))

(defconst monk-cli-keys-help-text "help"
  "What the key help says for `?' on any terminal.")

(defun monk-cli-text (utf8 ascii)
  "Return UTF8 on a UTF-8 terminal, else ASCII."
  (if monk-cli--utf8 utf8 ascii))

(defcustom monk-cli-keys-help-width 80
  "Columns the key help may use before it continues on the next line.
A continuation line is indented to the first key."
  :type 'integer)

(defun monk-cli-keys-help-lines ()
  "Return the lines that name every bound key, then `monk-cli--keys-note'.
The first starts with `monk-cli--keys-label'; items are separated by
`; ' and a line that would pass `monk-cli-keys-help-width' breaks
before the item, which then starts a line indented under the first.
Keys are quoted the way Emacs quotes them in documentation: `g',
`C-p'."
  (let* ((label (concat (or monk-cli--keys-label monk-cli-keys-default-label) ": "))
         (items (append (mapcar (lambda (b) (format "`%s' %s" (single-key-description (nth 0 b)) (nth 2 b)))
                                monk-cli--keys-bindings)
                        (list (concat "`?' " monk-cli-keys-help-text))
                        (and monk-cli--keys-note (list monk-cli--keys-note))))
         (indent (make-string (string-width label) ?\s))
         (lines nil)
         (line label)
         (first t))
    (dolist (item items)
      (cond
       (first (setq line (concat line item) first nil))
       ((> (string-width (concat line "; " item)) monk-cli-keys-help-width)
        (push line lines)
        (setq line (concat indent item)))
       (t (setq line (concat line "; " item)))))
    (push line lines)
    (nreverse lines)))

(defun monk-cli-keys-help ()
  "Return `monk-cli-keys-help-lines' as one string, a newline between lines."
  (string-join (monk-cli-keys-help-lines) "\n"))

(defun monk-cli--keys-stty (device mode)
  "Run `stty MODE' on terminal DEVICE; nil when stty is not there."
  (eql 0 (ignore-errors
           (call-process "sh" nil nil nil "-c"
                         (format "stty %s <%s 2>/dev/null" mode (shell-quote-argument device))))))

(defvar monk-cli--keys-failure nil
  "Why the last `monk-cli-keys-start' did not start a reader, or nil.")

(defun monk-cli-keys-start (bindings &optional note label)
  "Read single keys from the terminal and act on them per BINDINGS.
BINDINGS is a list of (CHAR FUNCTION DESCRIPTION); NOTE is text the
help line ends with; LABEL is what it starts with, see
`monk-cli-keys-help'.  Return the reader process, or nil off a
terminal or when the device cannot be read; the reason is then in
`monk-cli--keys-failure'.  Safe to call again: the old reader is
stopped first."
  (monk-cli-keys-stop)
  (setq monk-cli--keys-failure nil)
  (let ((device (monk-cli-stderr-device)))
    (cond
     ((null device)
      (setq monk-cli--keys-failure "no terminal device found for standard error")
      nil)
     ((not (file-readable-p device))
      (setq monk-cli--keys-failure (format "%s is not readable" device))
      nil)
     ((not (monk-cli--keys-stty device "-icanon -echo min 1"))
      (setq monk-cli--keys-failure (format "stty failed on %s" device))
      nil)
     (t
      (setq monk-cli--keys-device device
            monk-cli--keys-bindings bindings
            monk-cli--keys-note note
            monk-cli--keys-label label
            monk-cli--keys-process
            (make-process :name "monk-keys"
                          :command (list "sh" "-c" (format "exec cat <%s" (shell-quote-argument device)))
                          :connection-type 'pipe :noquery t
                          :filter #'monk-cli--keys-filter
                          :sentinel #'ignore))
      (add-hook 'kill-emacs-hook #'monk-cli-keys-stop)
      monk-cli--keys-process))))

(defun monk-cli-keys-stop ()
  "Stop reading keys and give the terminal its line discipline back."
  (when monk-cli--keys-process
    (ignore-errors (delete-process monk-cli--keys-process))
    (setq monk-cli--keys-process nil))
  (when monk-cli--keys-device
    (monk-cli--keys-stty monk-cli--keys-device "sane")
    (setq monk-cli--keys-device nil))
  (setq monk-cli--keys-bindings nil
        monk-cli--keys-note nil
        monk-cli--keys-label nil)
  (remove-hook 'kill-emacs-hook #'monk-cli-keys-stop))

;;;; A command with the terminal
;;
;; A package upgrade may ask: sudo for a password, apt about a
;; configuration file.  Such a command gets the terminal itself, as the
;; user's shell would give it: the key reader is stopped, so the line
;; discipline is back to normal and no `cat' competes for the keys, the
;; status line is cleared, and `sh' opens the terminal device on the
;; command's standard streams.  The reader comes back after, with the
;; same bindings.

(defun monk-cli-run-on-terminal (command)
  "Run shell COMMAND with the terminal as its input and output.
Return its exit code.  Blocks until it ends; the user is at the
keyboard, having asked for it.  Return nil, and run nothing, when
standard error is not a terminal."
  (let ((device (monk-cli-stderr-device))
        (bindings monk-cli--keys-bindings)
        (note monk-cli--keys-note)
        (label monk-cli--keys-label))
    (when device
      (monk-cli-keys-stop)
      (monk-cli--erase-status)
      (unwind-protect
          ;; the subshell takes the redirections for the whole of
          ;; COMMAND, which may be a list; appended bare they would
          ;; bind to its last simple command only
          (call-process "sh" nil nil nil "-c"
                        (format "( %s ) <%s >%s 2>&1" command
                                (shell-quote-argument device) (shell-quote-argument device)))
        (when bindings
          (monk-cli-keys-start bindings note label))))))

;;;; Enable

(defun monk-cli-enable ()
  "Turn on terminal progress for this batch Emacs.
Detects the terminal once.  Safe to call more than once."
  (setq monk-cli--tty (monk-cli-stderr-tty-p)
        monk-cli--utf8 (monk-cli-utf8-p)
        monk-cli--columns nil
        monk-cli--columns-time 0
        monk-batch-print-function #'monk-cli-print-line)
  (add-hook 'monk-progress-functions #'monk-cli--progress)
  monk-cli--tty)

(defun monk-cli-disable ()
  "Turn terminal progress off."
  (remove-hook 'monk-progress-functions #'monk-cli--progress)
  (monk-cli-keys-stop)
  (monk-cli-idle-stop)
  (setq monk-cli--idle-text-function nil)
  (when monk-cli--timer (cancel-timer monk-cli--timer))
  (setq monk-cli--timer nil monk-cli--tty nil
        monk-batch-print-function (lambda (line) (message "%s" line))))

(monk-note-load 'monk-cli)
(provide 'monk-cli)
;;; monk-cli.el ends here
