;;; monk-agent.el --- Standalone agent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov

;; Author: Teodor Zlatanov <tzz@lifelogs.com>
;; Keywords: tools, unix, processes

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

;; The standalone execution mode.  An agent is `emacs --batch' on the
;; host it manages.  It converges the local policy on start, then
;; watches for drift in autopilot mode, and converges in full again
;; every `monk-agent-full-interval'.  It needs no controller.
;;
;; Every outcome goes to a ledger as JSON Lines (`monk-event'), and to
;; journald when `systemd-cat' exists.  A central Monk observes by
;; tailing the ledger over TRAMP (`monk-agent-observe'); it does not
;; control the agent.  A controller that wants control runs the same
;; policy in supervised or autopilot mode over TRAMP; the two do not
;; fight, because both apply the same policy and the watch settle
;; window drops the events the other side produced.
;;
;; Two systemd units, both generated here and installed by the policy
;; through `monk-agent-units', or from a controller through
;; `monk-agent-install':
;;
;; - monk-agent.service: the long-lived loop above.  A watcher must
;;   stay resident, so this one is not socket activated.
;; - monk-agent.socket + monk-agent@.service: an on-demand query
;;   endpoint on a Unix socket, `Accept=yes'.  systemd accepts each
;;   connection and starts one `emacs --batch -f monk-agent-serve'
;;   with the connection on stdin and stdout.  Emacs cannot adopt an
;;   inherited listening socket, but it reads and writes stdio well,
;;   so the inetd shape is the right one.  Idle cost is zero.
;;
;; The endpoint speaks one JSON object per line.  Requests:
;;   {"op":"status"}            -> last run-end event, agent liveness
;;   {"op":"tail","n":50}       -> last N ledger lines
;;   {"op":"history-runs","since":"7d","limit":20}
;;   {"op":"history-results","name":"~/.zshrc","changed":true}
;;                              -> rows from the history database
;;   {"op":"plan"}              -> dry run now, events streamed back
;;   {"op":"run"}               -> converge now, events streamed back
;; Every response line is a `monk-event' record or {"op":..., "ok":...}.
;; A client must keep its write side open until it has the last line:
;; Emacs has no half-close, so a client that shuts down its write side
;; (Apple's nc does that at EOF on stdin) is a hang-up, and the rest of
;; the stream is dropped.  `socat -t' and a held-open stdin both work.
;; From the controller, `monk-agent-query' sends a request through
;; `systemd-run' or `socat' over TRAMP, so no port is opened.
;;
;; The policy file sets `monk-batch-policy'.

;;; Code:

(require 'monk)
(require 'monk-file)
(require 'monk-system)
(require 'monk-watch)
(require 'monk-event)
(require 'monk-cli)
(require 'monk-updates)
(require 'monk-status-file)
(defvar monk-reload-last-failures)
(require 'timer)
;; Every agent run goes to the history database when this Emacs has
;; SQLite; the ledger is written in any case.
(when (and (fboundp 'sqlite-available-p) (sqlite-available-p))
  (require 'monk-history))

(defgroup monk-agent nil
  "Standalone Monk agent."
  :group 'monk
  :prefix "monk-agent-")

(defconst monk-agent-journal-program "systemd-cat"
  "Program that writes to journald.")

(defconst monk-agent-journal-identifier "monk"
  "SYSLOG_IDENTIFIER for journald lines.")

(defconst monk-agent-loop-interval 1.0
  "Seconds between wakeups of the batch loop.")

(defcustom monk-agent-ledger-file nil
  "Where the agent appends its events.
Nil means events.ndjson under `monk-home-directory', next to the
history database."
  :type '(choice (const nil) file))

(defun monk-agent-ledger-path ()
  "Return the ledger path."
  (expand-file-name (or monk-agent-ledger-file
                        (concat (monk-home-directory) "events.ndjson"))))

(defcustom monk-agent-log-level 'warn
  "`monk-log-level' while the agent loop runs.
The agent prints its own lines per change and per run, so `info'
logging repeats them.  Set to `info' to see passes and probes."
  :type '(choice (const debug) (const info) (const warn) (const nil)))

(defcustom monk-agent-full-interval 3600
  "Seconds between full converges.
Drift watching covers owned paths; a full converge covers the rest:
packages, cron, services, and paths whose parent did not exist yet."
  :type 'number)

(defcustom monk-agent-splay 0
  "Maximum random delay in seconds before the first and each full converge.
Spreads a fleet's runs out so a shared server does not see them all
at once.  Ansible's `ansible-pull --sleep'.  Zero means no delay."
  :type 'natnum)

(defcustom monk-agent-policy-repo nil
  "Directory of the git checkout the policy is loaded from, or nil.
When set, the agent fetches and fast-forwards it before each full
converge.  When the checkout did not move and
`monk-agent-only-if-changed' is non-nil, the full converge is skipped;
the drift watch still runs.  Ansible's `ansible-pull -o'."
  :type '(choice (const nil) directory))

(defcustom monk-agent-policy-submodule nil
  "Path in `monk-agent-policy-repo' of the submodule holding the policy, or nil.
A policy kept as a submodule cannot be pulled where it is (a
submodule checks out a commit, not a branch): the agent pulls the
repo and then updates this submodule to the commit the repo pins.
The revision the agent reports and compares is the submodule's."
  :type '(choice (const nil) string))

(defcustom monk-agent-only-if-changed nil
  "When non-nil, a timed full converge runs only after the policy repo moved.
The first converge on start always runs.  See `monk-agent-policy-repo'."
  :type 'boolean)

(defvar monk-agent--policy-revision nil
  "The revision of `monk-agent-policy-repo' at the last converge.")

(defconst monk-agent-socket-path "/run/monk/agent.sock"
  "Unix socket the query endpoint listens on.")

(defconst monk-agent-user-socket-path "%t/monk/agent.sock"
  "Unix socket for a user instance.  %t is XDG_RUNTIME_DIR under systemd.")

(defconst monk-agent-service-name "monk-agent.service")
(defconst monk-agent-launchd-label "org.monk.agent"
  "Label of the launchd job that runs the agent loop on macOS.")
(defconst monk-agent-socket-name "monk-agent.socket")
(defconst monk-agent-template-name "monk-agent@.service")

(defconst monk-agent-ops '("status" "tail" "plan" "run" "history-runs" "history-results"
                           "subscribe" "watch-mode" "watch-log" "machine" "accept")
  "Operations the query endpoint accepts.")

(defcustom monk-agent-unknown-host 'probation
  "What the agent does on a host the inventory does not name.
`probation': enroll the host into the inventory file under the group
`monk-enroll' proposes, marked `(probation . t)', and run with every
converge a dry run and the watch assisted, so the first runs show
what the policy would do here and change nothing; a person accepts
the host (`monk-enroll-accept', `A' in the editor, or the `accept'
op) and the agent switches to real runs without a restart.  `abort':
print why and exit 3.  `run': treat it as a bare local machine, as
Monk did before 0.9.1; the policy runs for real with no inventory
vars, which on a dotfile policy means symlinks, packages, and jobs
on a machine nobody looked at.  With no inventory loaded at all the
agent runs the bare machine whatever this says: there is nothing to
enroll into."
  :type '(choice (const probation) (const abort) (const run)))

(defconst monk-agent-probation-var 'probation
  "The inventory variable that marks a host as enrolled but not accepted.")

(defconst monk-agent-unknown-host-exit 3
  "Exit code when `monk-agent-unknown-host' is `abort' and the host is unknown.")

(defvar monk-agent--probation nil
  "Non-nil while this agent runs on probation: dry runs, assisted watch.")

(defconst monk-agent-local-socket-name "agent.sock"
  "Socket file under the Monk state directory for a local, same-user agent.")

(defconst monk-agent-pid-file-name "agent.pid"
  "File under the Monk state directory with the agent's pid and socket path.")

(defconst monk-agent-tail-default 50
  "Lines a tail request returns when it gives no count.")

(defcustom monk-agent-emacs "/usr/bin/emacs"
  "Emacs binary the units run."
  :type 'file)

(defcustom monk-agent-load-path nil
  "Directory with the Monk Lisp files on the target.
Nil means the directory of this file at install time."
  :type '(choice (const nil) directory))

(defcustom monk-agent-policy-file nil
  "Policy file the units load.  Nil means `load-file-name' at install time."
  :type '(choice (const nil) file))

(defcustom monk-agent-policy-directories nil
  "Directories besides the policy file's own that hold policy-side files.
A policy that reads its data from somewhere else, a site directory
the policy file names, adds that directory here when it loads, so an
edit there is seen by the source watch and reloaded before the next
converge, as an edit beside the policy file is."
  :type '(repeat directory))

(defcustom monk-agent-etcd nil
  "When non-nil, also publish runs and presence to etcd at `monk-etcd-url'.
The ledger stays the source of truth; etcd is for a fleet view.  A
failed etcd call is logged and does not fail the run."
  :type 'boolean)

(defvar monk-agent--full-timer nil
  "Timer for the periodic full converge.")

(defvar monk-agent--etcd-lease nil
  "Lease that keeps the presence key alive.")

(defvar monk-agent--etcd-timer nil
  "Timer that refreshes the presence lease.")

(defvar monk-agent--server nil
  "The local socket server process, while the agent runs.")

(defvar monk-agent--running t
  "Nil makes `monk-agent-main' return.")

;;;; Ledger

(defun monk-agent--journal (line)
  "Send LINE to journald when `systemd-cat' is on the path."
  (when (executable-find monk-agent-journal-program)
    (with-temp-buffer
      (setq default-directory (file-name-as-directory (expand-file-name temporary-file-directory)))
      (insert line)
      (call-process-region (point-min) (point-max) monk-agent-journal-program
                           nil nil nil "-t" monk-agent-journal-identifier))))

(defun monk-agent-record (run)
  "Append the events of RUN to the ledger and journald."
  (let ((file (monk-agent-ledger-path)))
    (make-directory (file-name-directory file) t)
    (monk-run-write-events run file)
    (dolist (event (monk-run-events run))
      (monk-agent--journal (monk-event--json event)))))

(declare-function monk-etcd-publish-run "monk-etcd")
(declare-function monk-etcd-announce "monk-etcd")
(declare-function monk-etcd-keepalive "monk-etcd")
(defvar monk-etcd-agent-ttl)

(defun monk-agent--etcd (thunk)
  "Call THUNK when etcd publishing is on; log instead of failing."
  (when monk-agent-etcd
    (require 'monk-etcd)
    (condition-case err
        (funcall thunk)
      (error (monk-log 'warn "etcd: %s" (error-message-string err)) nil))))

(defun monk-agent--announce (run)
  "Refresh presence in etcd with the summary of RUN, or a heartbeat."
  (monk-agent--etcd
   (lambda ()
     (setq monk-agent--etcd-lease
           (monk-etcd-announce (system-name)
                               `((mode . "standalone")
                                 (last_summary . ,(and run (monk-run-summary run)))
                                 (ok . ,(if (or (null run) (monk-run-ok-p run)) t :false)))
                               monk-agent--etcd-lease)))))

(defcustom monk-agent-print-changes t
  "When non-nil, the agent prints one line per changed or failed result.
The summary line is printed in any case."
  :type 'boolean)

(defvar monk-agent--run-origin nil
  "Why the run in progress runs: a short string for the summary line.
`timed', `start', `drift', `source edit', `poke from X', or `plan for
pid N' / `apply for pid N' when a connected session asked.  Bound
around each run by its starter; nil means the run came from the watch.")

(defvar monk-agent--updates nil
  "What the last converge found pending: (TIME . GROUPS), or nil before one.
GROUPS are `monk-update-group's; see `monk-updates-collect'.  Set from
every run that looked, so a run with nothing to report clears an
older list.")

(defvar monk-agent--queued-key-actions nil
  "Key actions that wait: (CHAR LABEL FUNCTION READY-P), oldest first.
A key pressed during a run goes here until the run ends; a key that
needs what a converge finds (READY-P false) until one found it.  `p',
`P' and a library's keys use it; the agent loop serves them.")

(defun monk-agent-key-after-run (char label function &optional ready-p)
  "Run FUNCTION now, or once it can; CHAR and LABEL name the key on the terminal.
It waits while a run is in progress: a key must not act in the
middle of one, the package managers hold one lock each, a push would
race the rebase, and the handler runs inside the run's own wait.
With READY-P, a function of no arguments, it also waits until that
returns non-nil: the list `p' prints exists only after a converge
looked.  A second press of CHAR while the first waits is one action."
  (let ((running (monk-agent--run-in-progress-p)))
    (if (or running (and ready-p (not (funcall ready-p))))
        (progn
          (unless (assq char monk-agent--queued-key-actions)
            (setq monk-agent--queued-key-actions
                  (append monk-agent--queued-key-actions (list (list char label function ready-p)))))
          (monk-cli-print-line (format "%s `%s': %s queued %s"
                                       (monk-cli--color "1" "monk-agent") (single-key-description char) label
                                       (if running "after this run" "for the first converge that looks"))))
      (funcall function))))

(defun monk-agent--serve-queued-key-actions ()
  "Run the queued key actions that can run now, oldest first, while no run is on.
One whose READY-P still says no stays queued.  An error in one is
printed, not raised, as the key reader does."
  (let ((next t))
    (while (and next (not (monk-agent--run-in-progress-p)))
      (setq next (seq-find (lambda (action) (or (null (nth 3 action)) (funcall (nth 3 action))))
                           monk-agent--queued-key-actions))
      (when next
        (setq monk-agent--queued-key-actions (delq next monk-agent--queued-key-actions))
        (condition-case err
            (funcall (nth 2 next))
          (error (monk-cli-print-line (format "key `%s': %s" (single-key-description (car next))
                                              (error-message-string err)))))))))

(defun monk-agent--report (run &optional _verbose)
  "The agent's report function: record RUN, publish it, print the summary.
The line names the run's origin, so a run a session asked for over the
socket does not read like a timer run.  Changed and failed results were
printed as they finished by `monk-cli'; on a terminal they scrolled
above the status line."
  (setf (monk-run-origin run) monk-agent--run-origin)
  (monk-agent-record run)
  (monk-agent--etcd (lambda () (monk-etcd-publish-run run)))
  (monk-agent--announce run)
  (when (monk-run-pending-updates-checked-p run)
    (setq monk-agent--updates (cons (current-time) (monk-run-pending-updates run))))
  (unless (and monk-agent-print-changes (memq #'monk-cli--progress monk-progress-functions))
    (when monk-agent-print-changes
      (dolist (r (monk-run-results run))
        (when (or (monk-result-changed-p r) (monk-result-failed-p r))
          (monk-cli-print-result r)))))
  (monk-cli-print-line (format "%s %s  %s%s%s" (monk-cli--color "1" "monk-agent")
                               (format-time-string "%T")
                               (monk-cli-summary-line run)
                               (monk-cli--color "90" (format "  (%s)" (or monk-agent--run-origin
                                                                          (if (monk-run-reasons run) "drift" "run"))))
                               (monk-agent--stale-note))))

(defvar monk-agent--reload-failed nil
  "Non-nil after a reload attempt failed; cleared by one that succeeds.
The stale note says \"reload failed\" only when this is set: source
newer than the process is otherwise just an edit the next converge
will pick up (an edit seconds after start once read as a failure).")

(defun monk-agent--stale-note ()
  "Return a note when this agent runs code older than its source.
Says whether a reload failed, or whether the edit is simply pending."
  (let ((stale (monk-stale-libraries)))
    (cond
     ((null stale) "")
     (monk-agent--reload-failed
      (monk-cli--color "31" (format "  STALE CODE: %s (reload failed; see above)"
                                    (mapconcat (lambda (c) (symbol-name (car c))) stale ", "))))
     (t (monk-cli--color "90" (format "  source edited: %s (reload at the next converge)"
                                      (mapconcat (lambda (c) (symbol-name (car c))) stale ", ")))))))

;;;; Following the source
;;
;; Two ways to make the agent pick up a change before the hourly
;; converge.  (a) A source watch: filenotify on the Monk lisp directory
;; and on the policy file's directory; an edit there, debounced,
;; runs the same reload-and-converge as the timer.  (b) A `converge'
;; request on the agent's local socket, on demand: `monk-agent-poke'
;; from a session, or one JSON line from a shell (see its docstring).
;; Both are the timed path, so the run line says what was reloaded.  Not a
;; signal: a batch Emacs delivers `special-event-map' events from its
;; command loop, and the agent has none, it waits in
;; `accept-process-output'; a SIGUSR1 sat in the queue for ever.

(defcustom monk-agent-source-watch t
  "When non-nil, the agent watches its own source and reloads on edits.
The Monk Lisp directory and the policy file's directory are watched;
a change there runs the timed converge after `monk-agent-source-debounce'."
  :type 'boolean)

(defcustom monk-agent-source-debounce 2.0
  "Seconds of quiet after a source edit before the agent reloads.
An editor saves several files in a burst; one reload covers them."
  :type 'number)

(defvar monk-agent--source-descriptors nil
  "Filenotify descriptors of the source watch, when that backend is used.")

(defvar monk-agent--source-process nil
  "The fswatch process of the source watch, when that backend is used.")

(defvar monk-agent--source-dirs nil
  "The real directories the source watch was started on.")

(defvar monk-agent--source-repath-timer nil
  "Timer that re-resolves the source directories; see `monk-watch-repath-interval'.")

(defvar monk-agent--source-backend nil
  "Which backend watches the source.
`fswatch', `filenotify-files', `filenotify', or nil for none.")

(defvar monk-agent--source-timer nil
  "The debounce timer of the source watch, while pending.")

(defvar monk-agent--policy nil
  "The policy the agent runs.
For a converge started by a signal or a source edit.")

(defun monk-agent-source-directories ()
  "Return the directories the source watch covers.
Monk's Lisp directory, the policy file's directory, and
`monk-agent-policy-directories'."
  ;; Real paths: the tree is often reached through a symlink
  ;; (~/source/emacs/monk -> ~/ai_workspace/source/monk), and FSEvents
  ;; reports under the real directory while kqueue watches the inode.
  (delete-dups
   (mapcar #'file-truename
           (delq nil (append (list (let ((f (locate-library "monk"))) (and f (file-name-directory f)))
                                   (and monk-agent-policy-file (file-name-directory monk-agent-policy-file)))
                             (seq-filter #'file-directory-p monk-agent-policy-directories))))))

(defun monk-agent--source-event (event)
  "Handle filenotify EVENT under a source directory.
A changed .el file schedules a reload after the debounce."
  (let ((file (nth 2 event)))
    (when (and (stringp file) (string-suffix-p ".el" file)
               (memq (nth 1 event) '(changed created renamed attribute-changed)))
      (when monk-agent--source-timer (cancel-timer monk-agent--source-timer))
      (setq monk-agent--source-timer
            (run-at-time monk-agent-source-debounce nil #'monk-agent--source-fire file)))))

(defun monk-agent--source-fire (file)
  "The debounce ended after an edit to FILE: reload and converge.
The same path as the hourly timer."
  (setq monk-agent--source-timer nil)
  (monk-log 'info "source edit: %s" (abbreviate-file-name file))
  (monk-cli-print-line (format "%s source edit %s" (monk-cli--color "1" "monk-agent")
                               (abbreviate-file-name file)))
  (let ((monk-agent--run-origin "source edit"))
    (monk-agent--full-converge monk-agent--policy t)))

(defun monk-agent--source-fswatch-filter (proc chunk)
  "Feed NUL-separated paths in CHUNK from fswatch PROC to the event handler."
  (let ((buffer (concat (or (process-get proc 'monk-partial) "") chunk)))
    (while (string-match "\0" buffer)
      (let ((path (substring buffer 0 (match-beginning 0))))
        (setq buffer (substring buffer (match-end 0)))
        (unless (string-empty-p path)
          (monk-agent--source-event (list proc 'changed path)))))
    (process-put proc 'monk-partial buffer)))

(defun monk-agent-source-watch-start ()
  "Watch the source directories with the same backend the drift watch uses.
fswatch on macOS when present: FSEvents reports writes, which kqueue
through filenotify does not for files under a watched directory; on
kqueue every .el file is watched by name as well.  Return the backend
in use, nil when nothing could be watched."
  (monk-agent-source-watch-stop)
  (let ((dirs (monk-agent-source-directories))
        (backend (monk-watch--choose-backend)))
    (setq monk-agent--source-dirs dirs)
    ;; the kernel watches where the symlinks pointed at start; look
    ;; again now and then, as the drift watch does
    (when monk-watch-repath-interval
      (setq monk-agent--source-repath-timer
            (run-at-time monk-watch-repath-interval monk-watch-repath-interval
                         #'monk-agent--source-repath)))
    (pcase backend
      ('fswatch
       (let ((proc (apply #'start-process "monk-source-fswatch" nil monk-watch-fswatch-program
                          (append monk-watch-fswatch-args
                                  (mapcan (lambda (re) (list "--exclude" re)) monk-watch-fswatch-excludes)
                                  (mapcar #'directory-file-name dirs)))))
         (set-process-filter proc #'monk-agent--source-fswatch-filter)
         (set-process-query-on-exit-flag proc nil)
         (setq monk-agent--source-process proc
               monk-agent--source-backend 'fswatch)))
      ('filenotify
       (require 'filenotify)
       (let ((files (and (monk-watch-file-watch-needed-p)
                         (mapcan (lambda (dir) (directory-files dir t "\\.el\\'")) dirs))))
         (dolist (path (append dirs files))
           (condition-case err
               (push (file-notify-add-watch path '(change attribute-change) #'monk-agent--source-event)
                     monk-agent--source-descriptors)
             (file-notify-error (monk-log 'warn "source watch on %s: %s" path (error-message-string err)))))
         (when monk-agent--source-descriptors
           (setq monk-agent--source-backend (if files 'filenotify-files 'filenotify)))))
      (_ nil))
    (when monk-agent--source-backend
      (monk-log 'info "source watch (%s) on %s" monk-agent--source-backend
                (mapconcat #'abbreviate-file-name dirs ", ")))
    monk-agent--source-backend))

(defun monk-agent--source-repath ()
  "Resolve the source directories again; when they moved, watch the new ones."
  (unless (equal (monk-agent-source-directories) monk-agent--source-dirs)
    (monk-cli-print-line (format "%s source tree moved to %s; watching again"
                                 (monk-cli--color "1" "monk-agent")
                                 (mapconcat #'abbreviate-file-name (monk-agent-source-directories) ", ")))
    (monk-agent-source-watch-start)))

(defun monk-agent-source-watch-stop ()
  "Stop the source watch."
  (when monk-agent--source-repath-timer
    (cancel-timer monk-agent--source-repath-timer)
    (setq monk-agent--source-repath-timer nil))
  (dolist (desc monk-agent--source-descriptors)
    (ignore-errors (file-notify-rm-watch desc)))
  (setq monk-agent--source-descriptors nil)
  (when monk-agent--source-process
    (ignore-errors (delete-process monk-agent--source-process))
    (setq monk-agent--source-process nil))
  (setq monk-agent--source-backend nil)
  (when monk-agent--source-timer
    (cancel-timer monk-agent--source-timer)
    (setq monk-agent--source-timer nil)))

(defun monk-agent--converge-now (asker)
  "ASKER wants a converge: reload what changed and run now, as the timer would.
ASKER names who, for the line and the run's origin."
  (monk-cli-print-line (format "%s converge asked by %s" (monk-cli--color "1" "monk-agent") asker))
  (let ((monk-agent--run-origin (format "poke from %s" asker)))
    (monk-agent--full-converge monk-agent--policy t)))

;;;; Keys on the terminal
;;
;; `make monk' leaves the agent in the foreground of a terminal, and
;; the natural thing to do there is press a key: g to run the policy
;; again without waiting for the timer, q to stop.  The keys arrive
;; through `monk-cli-keys-start', which reads the terminal device
;; standard error sits on, so they work whatever stdin is.  Under
;; launchd or systemd there is no terminal and nothing is read.

(defcustom monk-agent-terminal-keys t
  "When non-nil, the agent in a terminal answers single keys.
g converges now (reload first, as the timer does), p lists the
pending package updates, P upgrades them on this terminal, q stops
the agent, ? prints the list.  Off a terminal nothing is read."
  :type 'boolean)

(defun monk-agent--updates-known-p ()
  "Return non-nil once a converge looked for pending updates."
  (and monk-agent--updates t))

(defun monk-agent--updates-now ()
  "Print the pending package updates the last converge found."
  (dolist (line (monk-updates-lines (cdr monk-agent--updates) (car monk-agent--updates)
                                    (lambda (text) (monk-cli--color "1" text))))
    (monk-cli-print-line (format "%s %s" (monk-cli--color "1" "monk-agent") line))))

(defun monk-agent--key-updates ()
  "The p key: list the pending package updates the last converge found.
The last snapshot prints at once, during a run too.  Before any
converge looked, the key waits for the first that does."
  (if (monk-agent--updates-known-p)
      (monk-agent--updates-now)
    (monk-agent-key-after-run ?p "pending updates" #'monk-agent--updates-now #'monk-agent--updates-known-p)))

(defun monk-agent--key-upgrade ()
  "The P key: upgrade the pending packages, on this terminal.
During a run the upgrade waits for the run to end, as a converge
would; the package managers hold one lock each.  Before any converge
looked, it waits for the first that does.  With nothing pending the
key says so and does nothing."
  (cond
   ((not (monk-agent--updates-known-p))
    (monk-agent-key-after-run ?P "upgrade" #'monk-agent--upgrade-now #'monk-agent--updates-known-p))
   ((null (cdr monk-agent--updates))
    (monk-cli-print-line (format "%s `P': nothing pending" (monk-cli--color "1" "monk-agent"))))
   (t (monk-agent-key-after-run ?P "upgrade" #'monk-agent--upgrade-now))))

(defun monk-agent--upgrade-now ()
  "Upgrade every pending group on the terminal, record each, then converge.
Each group's command runs with the terminal attached, so sudo and the
managers can ask; a group that fails does not stop the next.  The
converge after re-reads what is pending and applies the policy to
whatever the upgrades changed.  Nothing pending, as after a run that
served the queue and found the list empty, says so and stops."
  (let ((groups (cdr monk-agent--updates))
        (bold (monk-cli--color "1" "monk-agent")))
    (setq monk-agent--updates nil)
    ;; the converge after must look again, whatever the interval
    (monk-updates-forget)
    (if (null groups)
        (monk-cli-print-line (format "%s `P': nothing pending" bold))
    (monk-cli-print-line (format "%s `P': upgrading %d package%s in %d group%s; answer any prompts here"
                                 bold (monk-updates-count groups) (if (= 1 (monk-updates-count groups)) "" "s")
                                 (length groups) (if (= 1 (length groups)) "" "s")))
    (dolist (group groups)
      (let* ((host (oref (monk-update-group-machine group) name))
             (label (monk-update-group-label group))
             (names (monk-update-group-names group))
             (command (condition-case err
                          (monk-updates-upgrade-command group)
                        (error (monk-cli-print-line (format "%s %s %s: %s" bold host label (error-message-string err)))
                               nil))))
        (when command
          (monk-cli-print-line (format "%s %s %s: %s" bold host label (string-join names " ")))
          (let ((note (monk-updates-command-note command)))
            (when note
              (monk-cli-print-line (format "%s %s %s: %s" bold host label note))))
          (let ((exit (monk-cli-run-on-terminal command)))
            (monk-agent--append-event (monk-event-upgrade host label names exit))
            (monk-cli-print-line
             (format "%s %s %s: %s" bold host label
                     (cond ((null exit) (monk-cli--color "33" "no terminal; nothing ran"))
                           ((eql exit 0) "done")
                           (t (monk-cli--color "31" (format "exit %s" exit))))))))))
    (let ((monk-agent--run-origin "key P"))
      (monk-agent--full-converge monk-agent--policy)))))

(defun monk-agent--append-event (event)
  "Append EVENT, an alist, to the ledger and send it to subscribers."
  (let ((file (monk-agent-ledger-path)))
    (make-directory (file-name-directory file) t)
    (with-temp-buffer
      (insert (monk-event-line event))
      (let ((coding-system-for-write 'utf-8-unix))
        (append-to-file (point-min) (point-max) file))))
  (monk-agent--broadcast event))

(defun monk-agent--key-converge ()
  "The g key: reload what changed and converge now.
During a run the request is queued, as a poke would be."
  (monk-cli-print-line
   (format "%s `g': %s" (monk-cli--color "1" "monk-agent")
           (if (monk-agent--run-in-progress-p) "converge queued after this run" "converging now")))
  (let ((monk-agent--run-origin "key g"))
    (monk-agent--full-converge monk-agent--policy t)))

(defun monk-agent--key-stop ()
  "The q key: stop the agent after this run.
Between runs that is now.  During a run the key is read inside the
run's own wait, so the stop takes effect when the run ends; the line
says so.  C-c interrupts a run at once, as before."
  (monk-cli-print-line
   (format "%s `q': %s" (monk-cli--color "1" "monk-agent")
           (if (monk-agent--run-in-progress-p) "stopping after this run; `C-c' interrupts it now" "stopping")))
  (monk-agent-stop))

(defconst monk-agent-keys-label "autopilot keys"
  "What the agent's key help line starts with.
It names the autopilot once, so the stop items after it can say
\"after\" and \"now\" and no more.")

(defvar monk-agent-key-binding-functions nil
  "Functions that add keys to the agent's terminal, each returning bindings.
A binding is (CHAR FUNCTION DESCRIPTION) as in `monk-agent-key-bindings';
the keys come after the agent's own and before `q'.  A library the
policy loads adds its function here, so an agent without it keeps a
short help line.  A handler runs inside the agent's wait: keep it
short, or check `monk-agent--run-in-progress-p' first.")

(defun monk-agent-key-bindings ()
  "Return the (CHAR FUNCTION DESCRIPTION) list the agent reads on a terminal.
On a UTF-8 terminal a description is a glyph, see `monk-cli-text'.
`monk-agent-key-binding-functions' add theirs before `q'."
  (append (list (list ?g #'monk-agent--key-converge (monk-cli-text "🔄" "converge now"))
                (list ?p #'monk-agent--key-updates (monk-cli-text "pending 📦" "pending updates"))
                (list ?P #'monk-agent--key-upgrade "upgrade"))
          (mapcan (lambda (function) (copy-sequence (funcall function)))
                  monk-agent-key-binding-functions)
          (list (list ?q #'monk-agent--key-stop (monk-cli-text "🛑 after" "stop after this run")))))

(defun monk-agent-keys-note ()
  "What the key help says about C-c, which is SIGINT, not a key the reader sees."
  (monk-cli-text "`C-c' 🛑 now" "`C-c' interrupts now"))

(defun monk-agent--keys-start ()
  "Start reading keys when `monk-agent-terminal-keys' and a terminal allow it.
Return the reader process or nil."
  (and monk-agent-terminal-keys
       monk-cli--tty
       (monk-cli-keys-start (monk-agent-key-bindings) (monk-agent-keys-note) monk-agent-keys-label)))

(defcustom monk-agent-request-timeout 3
  "Seconds `monk-agent-request' waits for the agent's answer."
  :type 'number)

(defun monk-agent-request (socket request)
  "Send REQUEST, an alist, to the agent at SOCKET and return its reply alist.
One connection for one request: the agent prints nothing for a
client that never subscribes.  Nil when nothing came back within
`monk-agent-request-timeout'; signals `file-error' when SOCKET does
not answer at all."
  (let ((proc (make-network-process :name "monk-agent-request" :family 'local :service socket
                                    :noquery t :coding 'utf-8-unix))
        (reply nil))
    (unwind-protect
        (progn
          (set-process-sentinel proc #'ignore)
          (set-process-filter proc (lambda (_p chunk)
                                     (unless reply
                                       (setq reply (monk-event-parse (car (split-string chunk "\n" t)))))))
          (process-send-string proc (monk-event-line request))
          (let ((deadline (+ (float-time) monk-agent-request-timeout)))
            (while (and (null reply) (< (float-time) deadline) (process-live-p proc))
              (accept-process-output proc 0.1)))
          reply)
      (ignore-errors (delete-process proc)))))

;;;###autoload
(defun monk-agent-poke ()
  "Make the agent of this user converge now, with a reload first.
A `converge' request on the socket the pid file names.  From a shell
the same is one line to that socket, with nc or python:
  printf \\='{\"op\":\"converge\",\"client\":\"shell\"}\\n\\=' | nc -U -q 1 SOCKET
Return the agent's reply alist."
  (interactive)
  (let* ((info (or (monk-agent-read-pid-file)
                   (user-error "No Monk agent is running for %s on this host (no pid file under %s)"
                               (user-login-name) (abbreviate-file-name (monk-home-directory)))))
         (socket (alist-get 'socket info))
         (reply (monk-agent-request socket `((op . "converge") (client . ,(format "%s@%s" (user-login-name) (system-name)))))))
    (unless (eq t (alist-get 'ok reply))
      (user-error "The agent at %s did not take the converge request: %S" (abbreviate-file-name socket) reply))
    (message "Agent %s (pid %s) reloads and converges now" (alist-get 'host info) (alist-get 'pid info))
    reply))

(defvar monk-agent--policy-file-mtimes nil
  "Alist of (FILE . MTIME) for every policy-side file, as last loaded.
FILE is a `.el' under the policy file's directory that `load-history'
knows and that is not a Monk library: the policy file and whatever
it required, such as a site file with the resource lists.  Filled by
`monk-agent--note-policy-files' and kept current by
`monk-agent--reload-if-stale'.")

(defun monk-agent--policy-directory ()
  "Return the real directory of `monk-agent-policy-file', or nil."
  (and monk-agent-policy-file
       (file-name-as-directory (file-truename (file-name-directory monk-agent-policy-file)))))

(defun monk-agent--policy-directories ()
  "Return the real directories policy-side files live under.
The policy file's own and `monk-agent-policy-directories', those that
exist."
  (delete-dups
   (delq nil (cons (monk-agent--policy-directory)
                   (mapcar (lambda (dir) (and (file-directory-p dir)
                                              (file-name-as-directory (file-truename dir))))
                           monk-agent-policy-directories)))))

(defun monk-agent-policy-files ()
  "Return every loaded policy-side file, in the order they first loaded.
A file counts when `load-history' has it, it is a `.el' (or the `.el'
beside the `.elc' that loaded), it sits under the policy file's
directory or one of `monk-agent-policy-directories', and it is not
one of `monk-libraries'.  The order is the reload order: a site file
the policy `require's finished loading before the policy file did,
so it comes first and the policy sees its new definitions."
  (let* ((directories (monk-agent--policy-directories))
         (library-names (mapcar #'symbol-name monk-libraries))
         (found nil))
    (when directories
      (dolist (entry load-history)
        (let ((file (car entry)))
          (when (stringp file)
            (let* ((source (concat (file-name-sans-extension file) ".el"))
                   (real (and (file-exists-p source) (file-truename source))))
              (when (and real
                         (seq-some (lambda (dir) (string-prefix-p dir real)) directories)
                         (not (member (file-name-base real) library-names))
                         (not (member real found)))
                (push real found))))))
      ;; load-history is newest first, and each push put an older
      ;; entry in front: FOUND is already oldest first
      found)))

(defun monk-agent--note-policy-files ()
  "Record the mtimes of every policy-side file as of now.
Called when the agent starts, after the policy loaded, so the first
stale check compares against the loaded state and not against nil."
  (setq monk-agent--policy-file-mtimes
        (mapcar (lambda (file)
                  (cons file (file-attribute-modification-time (file-attributes file))))
                (monk-agent-policy-files))))

(defun monk-agent--stale-policy-files ()
  "Return the policy-side files edited since they were last loaded, in load order.
A file the agent has no mtime for (it was `require'd by a later
reload) is recorded now and not counted: it loaded moments ago."
  (let ((stale nil))
    (dolist (file (monk-agent-policy-files))
      (let ((mtime (file-attribute-modification-time (file-attributes file)))
            (known (assoc file monk-agent--policy-file-mtimes)))
        (cond
         ((null known) (push (cons file mtime) monk-agent--policy-file-mtimes))
         ((time-less-p (cdr known) mtime) (push file stale)))))
    (nreverse stale)))

(declare-function monk-reload "monk-reload" (&optional verbose))

(defun monk-agent--load-new-libraries ()
  "Load Monk libraries that exist on disk but were never loaded here.
A library added to the tree after the agent started, such as
`monk-connect', is not stale: it is absent.  `monk-reload' does not
know it; this does.  Return the features loaded."
  (let (loaded)
    (dolist (feature monk-libraries)
      (when (and (not (featurep feature))
                 (not (memq feature '(monk-testdrive monk-tutorial monk-etcd monk-translate monk-embark)))
                 (locate-library (symbol-name feature)))
        (condition-case err
            (progn (require feature) (push feature loaded))
          (error (monk-cli-print-line (format "%s loading %s failed: %s" (monk-cli--color "31" "monk-agent")
                                              feature (error-message-string err)))))))
    (nreverse loaded)))

(defun monk-agent--reload-if-stale ()
  "Reload Monk and the policy file when their source changed since they loaded.
The agent is a long-lived Emacs and must follow its own source: an
edit to a library or to the policy applies at the next timed
converge, with no restart.  `monk-reload' restarts the watch on the
new code and clears the caches.  Return a short note for the run
line, or nil when nothing was stale."
  (let* ((stale (monk-stale-libraries))
         (policy-stale (monk-agent--stale-policy-files))
         (notes nil))
    (when stale
      (require 'monk-reload)
      (condition-case err
          (progn
            ;; `monk-reload' logs its summary (which the CLI prints as a
            ;; line) and also `message's it.  In batch that message goes
            ;; to stderr behind the terminal's back and lands after the
            ;; idle line, so it is dropped here; the format is "%s", so
            ;; the test is on the text.  Errors must stay visible, so
            ;; the message is caught, not inhibited (an `inhibit-message'
            ;; here swallowed the reason for a failed reload, 2026-10-11).
            (cl-letf* ((real (symbol-function 'message))
                       ((symbol-function 'message)
                        (lambda (fmt &rest args)
                          (if (and fmt (string-prefix-p "monk: " (apply #'format-message fmt args)))
                              nil
                            (apply real fmt args)))))
              (monk-reload))
            (if monk-reload-last-failures
                (progn
                  (setq monk-agent--reload-failed t)
                  (monk-cli-print-line
                   (format "%s reload: %s" (monk-cli--color "31" "monk-agent")
                           (mapconcat (lambda (f) (format "%s: %s" (car f) (cdr f)))
                                      monk-reload-last-failures "; ")))
                  (push (format "reload FAILED for %s" (mapconcat (lambda (f) (symbol-name (car f)))
                                                                  monk-reload-last-failures ", "))
                        notes))
              (setq monk-agent--reload-failed nil)
              ;; the snapshot holds group structs of the old
              ;; monk-updates; the load dropped its own look, and the
              ;; run that follows this reload takes a new one
              (when (assq 'monk-updates stale)
                (setq monk-agent--updates nil))
              (push (format "reloaded %s" (mapconcat (lambda (c) (symbol-name (car c))) stale ", ")) notes)))
        (error
         (setq monk-agent--reload-failed t)
         (monk-cli-print-line (format "%s reload failed: %s" (monk-cli--color "31" "monk-agent")
                                      (error-message-string err)))
         (push "reload FAILED" notes))))
    (let ((new (monk-agent--load-new-libraries)))
      (when new
        (push (format "loaded new %s" (mapconcat #'symbol-name new ", ")) notes)))
    ;; The source watch runs on the code it was started with; after a
    ;; reload of this file its filter is the old closure, so restart it.
    (when (and stale monk-agent-source-watch (fboundp 'monk-agent-source-watch-start))
      (monk-agent-source-watch-start))
    ;; An agent that started before the socket existed, or whose reload
    ;; redefined the server without restarting it, serves from now on.
    (when (and (null monk-agent--server) (fboundp 'monk-agent-serve-local))
      (when (monk-agent-serve-local)
        (push "socket started" notes)))
    ;; Policy-side files, in the order they first loaded: a site file
    ;; before the policy file that requires it, so the policy sees the
    ;; new definitions.  `load' of the file, not `require': the
    ;; feature is already provided.
    (dolist (file policy-stale)
      (condition-case err
          (progn (load file nil t)
                 (setf (alist-get file monk-agent--policy-file-mtimes nil nil #'equal)
                       (file-attribute-modification-time (file-attributes file)))
                 (push (format "reloaded policy %s" (file-name-nondirectory file)) notes))
        (error (monk-cli-print-line (format "%s policy reload of %s failed: %s" (monk-cli--color "31" "monk-agent")
                                            (file-name-nondirectory file) (error-message-string err)))
               (push (format "policy reload of %s FAILED" (file-name-nondirectory file)) notes))))
    (and notes (string-join (nreverse notes) ", "))))

;;;; Loop

(defvar monk-inventory)
(declare-function monk-inventory-find "monk-inventory" (name))

(defun monk-agent-inventory-machine ()
  "Return this host's entry in the loaded inventory, or nil."
  (and (bound-and-true-p monk-inventory)
       (fboundp 'monk-inventory-find)
       (monk-inventory-find (car (split-string (system-name) "\\.")))))

(defun monk-agent-machine ()
  "Return the machine the agent manages: this host.
When an inventory is loaded and names this host, that entry is used,
so inventory variables, groups, and their classes apply, as they do
from a controller.  Otherwise a bare local machine; what the agent
loop does with one is `monk-agent-unknown-host'."
  (or (monk-agent-inventory-machine)
      (monk-local-machine)))

(declare-function monk-enroll-propose-group "monk-enroll" (machine))
(declare-function monk-inventory-tree-put-host "monk-inventory" (tree group host &rest plist))
(declare-function monk-inventory-update "monk-inventory" (tree &optional save))
(declare-function monk-inventory-load "monk-inventory" (&optional file))
(declare-function monk-inventory-file "monk-inventory")
(declare-function monk-inventory-find "monk-inventory" (name))
(declare-function monk-inventory-define "monk-inventory" (tree &optional file))
(declare-function monk-inventory-tree-set-host-var "monk-inventory" (tree host var value))
(defvar monk-inventory-tree)
(defvar monk-inventory-tree-file)
(defvar monk-inventory)
(defvar monk-agent--machine)

(defun monk-agent-probation-p (&optional machine)
  "Return non-nil when MACHINE, default the agent's, is enrolled on probation."
  (let ((m (or machine monk-agent--machine (monk-agent-machine))))
    (and m (cdr (assq monk-agent-probation-var (oref m vars))) t)))

(defun monk-agent--empty-inventory-directory-p ()
  "Return non-nil when `monk-inventory-path' is a directory with no fragments.
A fresh checkout (bootstrap.sh writes `inventory.d/' empty) is an
inventory that exists and lacks this host, not the absence of one: the
first agent there must enroll on probation, not run bare."
  (and (bound-and-true-p monk-inventory-path)
       (not (bound-and-true-p monk-inventory-tree))
       (file-directory-p monk-inventory-path)))

(defun monk-agent--settle-unknown-host (m)
  "Apply `monk-agent-unknown-host' to M, a bare local machine.
Return the machine the agent runs with.
`probation' enrolls it and returns the inventory machine; `abort'
exits; `run' returns M.  With no tree loaded (an empty inventory
directory), probation defines the root group `world' first."
  (when (and (eq monk-agent-unknown-host 'probation)
             (not (bound-and-true-p monk-inventory-tree)))
    (require 'monk-inventory)
    (monk-inventory-define '(world) (monk-inventory-file)))
  (pcase monk-agent-unknown-host
    ('run m)
    ('abort
     (monk-cli-print-line
      (format "%s %s is not in the inventory (%s); monk-agent-unknown-host is abort"
              (monk-cli--color "31" "monk-agent") (oref m name)
              (if (bound-and-true-p monk-inventory-tree)
                  (abbreviate-file-name (or (bound-and-true-p monk-inventory-tree-file) "code"))
                "no inventory loaded")))
     (kill-emacs monk-agent-unknown-host-exit))
    (_
     (require 'monk-enroll)
     (monk-gather-facts m)
     (let* ((name (intern (downcase (car (split-string (oref m name) "\\.")))))
            (group (monk-enroll-propose-group m)))
       (monk-inventory-update
        (monk-inventory-tree-put-host monk-inventory-tree group name
                                      :vars (list (cons monk-agent-probation-var t)))
        t)
       (let ((in (monk-inventory-find name)))
         (oset in facts (oref m facts))
         (oset in gathered (oref m gathered))
         (oset in facts-source 'live)
         (oset in classes (monk-hard-classes in))
         (monk-cli-print-line
          (format "%s %s was not in the inventory: enrolled under %s ON PROBATION in %s; every run is a dry run until accepted (M-x monk-enroll-accept, A in the inventory editor)"
                  (monk-cli--color "33" "monk-agent") name group
                  (abbreviate-file-name (monk-inventory-file))))
         in)))))

(defun monk-agent--refresh-probation ()
  "Re-read the inventory; set `monk-agent--probation' from this host's entry.
Called before every converge, so an accept written by the editor or
the socket takes effect at the next run with no restart."
  (when (and (bound-and-true-p monk-inventory-tree-file)
             (file-readable-p monk-inventory-tree-file))
    (condition-case err
        (let ((was monk-agent--machine))
          (monk-inventory-load monk-inventory-tree-file)
          (let ((now (monk-agent-inventory-machine)))
            (when (and now was (oref was facts) (not (oref now facts)))
              (oset now facts (oref was facts))
              (oset now gathered (oref was gathered))
              (oset now facts-source (oref was facts-source))
              (oset now classes (monk-hard-classes now)))
            (when now (setq monk-agent--machine now))))
      (error (monk-log 'warn "inventory reload: %s" (error-message-string err)))))
  (let ((before monk-agent--probation))
    (setq monk-agent--probation (monk-agent-probation-p))
    (when (and before (not monk-agent--probation))
      (monk-cli-print-line (format "%s accepted: runs are real from now on" (monk-cli--color "32" "monk-agent")))
      (setq monk-watch-mode 'autopilot))
    (when (and (not before) monk-agent--probation)
      (setq monk-watch-mode 'assisted))))

(defvar monk-agent--machine nil
  "The machine of the running agent.")

(defun monk-agent-splay-seconds ()
  "Return a random delay in [0, `monk-agent-splay'] seconds, or 0."
  (if (> monk-agent-splay 0) (random (1+ monk-agent-splay)) 0))

(defun monk-agent-policy-checkout ()
  "Return the directory whose HEAD is the policy's revision, or nil.
The submodule under `monk-agent-policy-repo' when
`monk-agent-policy-submodule' names one, else the repo itself."
  (and monk-agent-policy-repo
       (if monk-agent-policy-submodule
           (expand-file-name monk-agent-policy-submodule monk-agent-policy-repo)
         monk-agent-policy-repo)))

(defun monk-agent-policy-revision ()
  "Return the HEAD revision of the policy's checkout, or nil without one.
See `monk-agent-policy-checkout'."
  (let ((checkout (monk-agent-policy-checkout)))
    (and checkout
         (file-directory-p checkout)
         (condition-case err
             (monk--git-in checkout "rev-parse" "HEAD")
           (error (monk-log 'warn "policy repo: %s" (error-message-string err)) nil)))))

(defun monk-agent--policy-repo-git (&rest arguments)
  "Run git ARGUMENTS in `monk-agent-policy-repo' under `monk-git-remote-timeout'.
Signal `monk-exec-error' on failure, a stall past the bound included:
a forge that does not answer must not hold the converge."
  (let ((exec (apply #'monk-exec (or monk-agent--machine (monk-local-machine)) vc-git-program
                     (append arguments (list :directory monk-agent-policy-repo
                                             :timeout monk-git-remote-timeout)))))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list monk-agent-policy-repo (monk-exec-command exec) (monk-exec-exit-code exec)
                    (string-trim (monk-exec-output exec)))))
    exec))

(defun monk-agent-update-policy-repo ()
  "Fast-forward `monk-agent-policy-repo', then `monk-agent-policy-submodule' in it.
Return `changed' when the policy's revision moved, `same' when it
did not, and nil when there is no repo or the update failed.  A
failed pull is logged; the converge then runs with the policy already
on disk."
  (when monk-agent-policy-repo
    (let ((before (monk-agent-policy-revision)))
      (condition-case err
          (progn
            (monk-agent--policy-repo-git "pull" "--ff-only" "--quiet")
            (when monk-agent-policy-submodule
              (monk-agent--policy-repo-git "submodule" "update" "--init" "--quiet"
                                           "--" monk-agent-policy-submodule))
            (let ((after (monk-agent-policy-revision)))
              (setq monk-agent--policy-revision after)
              (if (equal before after) 'same 'changed)))
        (error (monk-log 'warn "policy repo update: %s" (error-message-string err)) nil)))))

(defvar monk-agent--converging nil
  "Non-nil while a full converge runs.
A signal or edit meanwhile is queued, not nested.")

(defvar monk-agent--converge-again nil
  "Non-nil when a converge was asked for during one; it runs after.
The askers' origins joined with ` + ' when they had one, else t.")

(defvar monk-agent--respond-to)
(defvar monk-agent--machine)
(defvar monk-agent--queued-requests nil
  "Plan and run requests that arrived while a run was in progress, oldest last.
Each is (REQUEST . CONNECTION).  Served in order once the run ends;
read-only requests never queue, they answer in the middle of a run.")

(defun monk-agent--run-in-progress-p ()
  "Return non-nil while a converge of any kind runs in this agent."
  (or monk-agent--converging monk--current-run))

(defun monk-agent--serve-queued-requests ()
  "Serve the plan and run requests that waited for the run to end."
  (while (and monk-agent--queued-requests (not (monk-agent--run-in-progress-p)))
    (pcase-let ((`(,request . ,connection) (pop monk-agent--queued-requests)))
      (when (or (null connection) (process-live-p connection))
        (let ((monk-agent--respond-to connection))
          (condition-case err
              (monk-agent-handle request)
            (error (monk-agent--respond `((ok . :false) (error . ,(error-message-string err)))))))))))

(defun monk-agent--full-converge (policy &optional timed)
  "Converge the whole local POLICY and record it.
With TIMED, this is a scheduled converge: wait a splay first, update
the policy repo, and when `monk-agent-only-if-changed' is set and the
repo did not move, skip the converge.  A second request while one
runs is remembered and served right after."
  (if (monk-agent--run-in-progress-p)
      ;; also when a socket plan or run is on: `monk--current-run' is
      ;; set for the whole of any run, and timers fire inside monk-exec
      ;; every asker is named on the one run that serves them all
      (setq monk-agent--converge-again
            (let ((earlier (and (stringp monk-agent--converge-again) monk-agent--converge-again))
                  (asker monk-agent--run-origin))
              (cond ((and earlier asker (not (string-match-p (regexp-quote asker) earlier)))
                     (concat earlier " + " asker))
                    (earlier earlier)
                    (asker asker)
                    (t t))))
    (let ((monk-agent--converging t))
      (monk-agent--full-converge-1 policy timed))
    (monk-agent--serve-after-run)))

(defun monk-agent--serve-after-run ()
  "Serve what waited for the run that just ended.
A converge asked for meanwhile (a poke, a source edit), on the timed
path, then the queued plan and run requests.  Called after a full
converge, after a socket plan or run, and after a drift run of the
watch: a poke that lands during a drift run was lost until the hour
before the watch called this too."
  (when monk-agent--converge-again
    ;; the asker's own origin, not the one of the run that just ended,
    ;; which may still be bound around this call
    (let ((monk-agent--run-origin (and (stringp monk-agent--converge-again) monk-agent--converge-again)))
      (setq monk-agent--converge-again nil)
      (monk-agent--full-converge monk-agent--policy t)))
  (monk-agent--serve-queued-requests))

(defun monk-agent--watch-run-done (kind _data)
  "Watch hook: after a drift run, serve what waited for it."
  (when (eq kind 'run)
    (monk-agent--serve-after-run)))

(defvar monk-agent--ssh-agent nil
  "The (PATH . SOURCE) of the ssh agent as of the last converge, for change notes.")

(defun monk-agent--note-ssh-agent ()
  "Adopt a live ssh agent and print a line when it changed since last time.
A launchd agent under KeepAlive comes back on a new socket after it
dies; a shell's value goes stale.  Asked before every converge, so
the first ssh of the run finds the agent that is there now."
  (let ((now (monk-ssh-agent-adopt)))
    (unless (equal (car now) (car monk-agent--ssh-agent))
      (when monk-agent--ssh-agent
        (monk-cli-print-line (format "%s %s" (monk-cli--color "1" "monk-agent")
                                     (if now (monk-ssh-agent-description)
                                       (monk-cli--color "33" (monk-ssh-agent-description))))))
      (setq monk-agent--ssh-agent now))))

(defun monk-agent--full-converge-1 (policy &optional timed)
  "The body of `monk-agent--full-converge'; POLICY and TIMED as there."
  (monk-agent--note-ssh-agent)
  (when timed
    (let ((delay (monk-agent-splay-seconds)))
      (when (> delay 0)
        (monk-log 'info "splay: %ds" delay)
        (sleep-for delay)))
    ;; Follow the source: an edited library or policy is picked up
    ;; here, in place.  The watch comes back on the new code.
    (let ((note (monk-agent--reload-if-stale)))
      (when note
        (monk-cli-print-line (format "%s %s build %s: %s" (monk-cli--color "1" "monk-agent")
                                     monk-version monk-build note)))))
  (let ((update (monk-agent-update-policy-repo)))
    (when (eq update 'changed)
      (monk-cli-print-line (format "policy repo moved to %s" (substring monk-agent--policy-revision 0 12)))
      (when monk-agent-policy-file
        (load monk-agent-policy-file nil t)))
    (if (and timed monk-agent-only-if-changed monk-agent-policy-repo (not (eq update 'changed)))
        (monk-log 'info "policy repo unchanged; full converge skipped")
      (monk-agent--refresh-probation)
      (let ((monk-watch--running t)
            (monk-agent--run-origin (or monk-agent--run-origin (if timed "timed" "start"))))
        (monk-run-report (monk-converge (or monk-agent--machine (monk-agent-machine)) policy
                                        :dry-run monk-agent--probation))))))

(defun monk-agent--updates-note ()
  "Return `  updates: N' for the watching line, or the empty string when none."
  (let ((n (monk-updates-count (cdr monk-agent--updates))))
    (if (> n 0) (monk-cli--color "36" (format "  updates: %d" n)) "")))

(defun monk-agent--idle-text ()
  "Text of the watching line: paths, runs, uptime, next full converge, updates."
  (let ((w monk-watch--current)
        (next (and monk-agent--full-timer
                   (max 0 (round (float-time (time-subtract (timer--time monk-agent--full-timer)
                                                             (current-time))))))))
    (if (null w)
        "watching"
      (format "%s%s %d dir(s) %d link(s)  %d run(s)  up %s%s  source: %s%s"
              (if monk-agent--probation (monk-cli--color "33" "PROBATION ") "")
              (if (monk-watch-backend-alive-p w)
                  "watching"
                (monk-cli--color "31" "WATCH DOWN, restart pending;"))
              (length (monk-watch-watched w))
              (length (monk-watch-link-targets (monk-watch-nodes w)))
              (monk-watch-runs w)
              (monk-format-duration (float-time (time-since (monk-watch-started w))) t)
              (if next (format "  full in %s" (monk-format-duration next)) "")
              (or monk-agent--source-backend "off")
              (monk-agent--updates-note)))))

(defun monk-agent-stop ()
  "Make the agent loop return after the current iteration."
  (setq monk-agent--running nil))

;;;###autoload
(defun monk-agent-main (&optional policy)
  "Run the standalone agent until `monk-agent-stop', SIGTERM, or SIGINT.
POLICY defaults to `monk-batch-policy', set by the policy file loaded
before this.  Callable as `emacs --batch -l POLICY-FILE -f monk-agent-main'
or from a wrapper that picks the policy itself.  Converges on start,
then watches for drift in autopilot, then converges in full every
`monk-agent-full-interval' seconds.  An interrupt (SIGINT) in a
terminal stops it cleanly: the watch is torn down and the last run
is already recorded."
  (let ((policy (or policy monk-batch-policy
                    (signal 'monk-policy-error (list "monk-batch-policy is not set"))))
        (monk-report-function #'monk-agent--report)
        (monk-log-level monk-agent-log-level)
        (monk-watch-mode 'autopilot)
        ;; a host missing from a loaded inventory is the unknown-host
        ;; case; with no inventory at all there is nothing to enroll
        ;; into or abort against, and the bare machine runs as before
        (m (or (monk-agent-inventory-machine)
               (if (or (bound-and-true-p monk-inventory-tree)
                       (monk-agent--empty-inventory-directory-p))
                   (monk-agent--settle-unknown-host (monk-local-machine))
                 (monk-local-machine)))))
    (monk-agent--refuse-second-agent)
    (setq monk-agent--probation (monk-agent-probation-p m))
    (when monk-agent--probation (setq monk-watch-mode 'assisted))
    ;; The policy file is what defined the policy, unless told otherwise;
    ;; the agent reloads it when it changes.
    (unless monk-agent-policy-file
      (let ((file (monk-definition-file policy)))
        (when file
          (setq monk-agent-policy-file (concat (file-name-sans-extension file) ".el")))))
    (setq monk-agent--running t
          monk-agent--machine m)
    (monk-agent--note-policy-files)
    (monk-cli-enable)
    ;; In batch, SIGINT (C-c) raises `quit' out of `accept-process-output',
    ;; and SIGTERM runs `kill-emacs-hook'.  Both must end the loop, not
    ;; leave a half-torn watch.
    (add-hook 'kill-emacs-hook #'monk-agent-stop)
    (let ((keys (monk-agent--keys-start))
          (agent (monk-ssh-agent-adopt)))
      (monk-cli-print-line
       (format "%s %s build %s start on %s%s as %s, ledger %s, socket %s, full converge every %ss%s"
               (monk-cli--color "1" "monk-agent") monk-version monk-build (oref m name)
               (if monk-agent--probation (monk-cli--color "33" " ON PROBATION (dry runs)") "")
               (monk-owner-string (monk-owner))
               (abbreviate-file-name (monk-agent-ledger-path))
               (abbreviate-file-name (monk-agent-local-socket-path)) monk-agent-full-interval
               (if monk-cli--tty "" "  (no terminal: progress off)")))
      ;; the keys on a line of their own: the start line already wraps
      ;; on an ordinary terminal
      (cond (keys (monk-cli-print-line
                   (format "%s %s" (monk-cli--color "1" "monk-agent")
                           (monk-cli--color "90" (monk-cli-keys-help)))))
            ((and monk-cli--tty monk-agent-terminal-keys)
             (monk-cli-print-line
              (format "%s %s" (monk-cli--color "1" "monk-agent")
                      (monk-cli--color "33" (format "keys off: %s" monk-cli--keys-failure))))))
      ;; the ssh agent decides whether any remote resource can work; a
      ;; stale SSH_AUTH_SOCK is the quiet cause of a wall of failures
      (monk-cli-print-line
       (format "%s %s" (monk-cli--color "1" "monk-agent")
               (if agent (monk-ssh-agent-description) (monk-cli--color "33" (monk-ssh-agent-description))))))
    (let ((delay (monk-agent-splay-seconds)))
      (when (> delay 0)
        (monk-cli-print-line (format "splay: first converge in %ds" delay))
        (sleep-for delay)))
    (setq monk-agent--policy policy)
    (monk-agent-serve-local)
    (monk-agent--full-converge policy)
    (add-hook 'monk-watch-functions #'monk-agent--watch-run-done)
    (monk-watch-start m policy)
    (when monk-agent-source-watch (monk-agent-source-watch-start))
    (monk-cli-idle-start #'monk-agent--idle-text)
    (setq monk-agent--full-timer
          (run-at-time monk-agent-full-interval monk-agent-full-interval
                       #'monk-agent--full-converge policy t))
    (when monk-agent-etcd
      (require 'monk-etcd)
      (setq monk-agent--etcd-timer
            (run-at-time 0 (/ monk-etcd-agent-ttl 3.0)
                         (lambda ()
                           (monk-agent--etcd
                            (lambda ()
                              (unless (and monk-agent--etcd-lease
                                           (monk-etcd-keepalive monk-agent--etcd-lease))
                                (setq monk-agent--etcd-lease nil)
                                (monk-agent--announce nil))))))))
    (unwind-protect
        (condition-case nil
            (while monk-agent--running
              ;; Timers and file notifications fire inside this wait.
              (accept-process-output nil monk-agent-loop-interval)
              ;; a key pressed during a run waits here for the run to end
              (monk-agent--serve-queued-key-actions))
          (quit (monk-cli-print-line "monk-agent: interrupted")))
      (remove-hook 'kill-emacs-hook #'monk-agent-stop)
      (dolist (timer (list monk-agent--full-timer monk-agent--etcd-timer))
        (when timer (cancel-timer timer)))
      (setq monk-agent--full-timer nil
            monk-agent--etcd-timer nil)
      (monk-watch-stop)
      (remove-hook 'monk-watch-functions #'monk-agent--watch-run-done)
      (monk-agent-source-watch-stop)
      (monk-agent-stop-local)
      (monk-cli-idle-stop)
      (monk-cli-keys-stop)
      (monk-cli-disable)
      (monk-cli-print-line "monk-agent: stop"))))

;;;; systemd units

(defun monk-agent--exec-start (function)
  "Return the ExecStart line that runs FUNCTION in batch Emacs.
No site file: a distribution's site-start.d is for sessions, loads
what packages it finds, and prints or fails in batch (Debian's
50a2ps.el does both); the agent needs Monk and the policy alone."
  (format "%s --batch --no-site-file -L %s -l %s -f %s"
          monk-agent-emacs
          (shell-quote-argument (directory-file-name
                                 (or monk-agent-load-path
                                     (file-name-directory (or load-file-name buffer-file-name
                                                              default-directory)))))
          (shell-quote-argument (or monk-agent-policy-file load-file-name ""))
          function))

(defun monk-agent--environment-lines (environment)
  "Return systemd `Environment=' lines for ENVIRONMENT, an alist of (NAME . VALUE)."
  (mapconcat (lambda (pair) (format "Environment=%s=%s\n" (car pair) (cdr pair))) environment ""))

(defun monk-agent-service-unit (&optional user function environment)
  "Return the text of monk-agent.service.  With USER, a user instance.
FUNCTION is the batch entry the loop runs, default `monk-agent-main'.
ENVIRONMENT is an alist of (NAME . VALUE) the service gets, after HOME."
  (concat "[Unit]\n"
          "Description=Monk standalone agent\n"
          "Documentation=https://github.com/tzz/monk\n"
          (if user "" "After=network-online.target\nWants=network-online.target\n")
          "\n[Service]\n"
          "Type=simple\n"
          "ExecStart=" (monk-agent--exec-start (or function "monk-agent-main")) "\n"
          "Restart=on-failure\n"
          "RestartSec=10\n"
          (if user "" "StateDirectory=monk\nRuntimeDirectory=monk\n")
          "Environment=HOME=" (if user "%h" "/root") "\n"
          (monk-agent--environment-lines environment)
          "KillSignal=SIGTERM\n"
          ;; A batch Emacs that gets SIGTERM runs `kill-emacs-hook' and
          ;; exits with the signal number, not by the signal, so systemd
          ;; would record every stop as failed.
          "SuccessExitStatus=15\n"
          "TimeoutStopSec=30\n"
          "\n[Install]\n"
          "WantedBy=" (if user "default.target" "multi-user.target") "\n"))

(defun monk-agent-socket-unit (&optional user)
  "Return the text of monk-agent.socket.  With USER, a user instance."
  (concat "[Unit]\n"
          "Description=Monk agent query socket\n"
          "\n[Socket]\n"
          "ListenStream=" (if user monk-agent-user-socket-path monk-agent-socket-path) "\n"
          "Accept=yes\n"
          "SocketMode=0600\n"
          "MaxConnections=4\n"
          "\n[Install]\n"
          "WantedBy=sockets.target\n"))

(defun monk-agent-template-unit ()
  "Return the text of monk-agent@.service, one instance per connection."
  (concat "[Unit]\n"
          "Description=Monk agent query %i\n"
          "CollectMode=inactive-or-failed\n"
          "\n[Service]\n"
          "Type=simple\n"
          "ExecStart=" (monk-agent--exec-start "monk-agent-serve") "\n"
          "StandardInput=socket\n"
          "StandardOutput=socket\n"
          "StandardError=journal\n"
          "TimeoutStartSec=600\n"))

(defun monk-agent-launchd-job (&optional policy-file function environment)
  "Return the launchd job alist that runs FUNCTION from POLICY-FILE.
FUNCTION defaults to `monk-agent-main'; a policy file can offer its
own batch entry (one that picks the policy by host).  ENVIRONMENT, an
alist of (NAME . VALUE), joins PATH in the job's environment.
KeepAlive restarts the loop when it exits; ThrottleInterval keeps a
crash loop from spinning.  Output goes under the Monk state directory."
  (let* ((policy (or policy-file monk-agent-policy-file load-file-name ""))
         (function (if function (format "%s" function) "monk-agent-main"))
         (log (expand-file-name "agent.log" (if (fboundp 'monk-home-directory)
                                                (funcall 'monk-home-directory)
                                              "~/.local/share/monk/"))))
    (list (cons 'ProgramArguments
                (list monk-agent-emacs "--batch"
                      "-L" (directory-file-name
                            (or monk-agent-load-path
                                (file-name-directory (or load-file-name buffer-file-name default-directory))))
                      "-l" policy
                      "-f" function))
          (cons 'RunAtLoad t)
          (cons 'KeepAlive t)
          (cons 'ThrottleInterval 30)
          (cons 'StandardOutPath log)
          (cons 'StandardErrorPath log)
          (cons 'EnvironmentVariables
                (cons (cons 'PATH "/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin")
                      (mapcar (lambda (pair) (cons (intern (format "%s" (car pair))) (cdr pair)))
                              environment))))))

(defun monk-agent-launchd-units (&rest args)
  "Policy fragment: install and load the agent as a launchd user agent.
The macOS counterpart of `monk-agent-units'.  ARGS: :policy-file,
:function (the batch entry, default `monk-agent-main'), :environment
(an alist of (NAME . VALUE) for the job), and common keys.  Call
inside a policy.  The agent serves its local socket from inside the
loop, so `monk-connect' works on launchd too."
  (apply #'monk-launchd monk-agent-launchd-label
         :plist (monk-agent-launchd-job (plist-get args :policy-file) (plist-get args :function)
                                        (plist-get args :environment))
         :loaded t
         (monk--common-initargs args)))

(defun monk-agent-units (&rest args)
  "Policy fragment: install and enable the agent units on this machine.
ARGS: :user t for a user instance, :socket nil to skip the query
endpoint, :function (the batch entry the loop runs, default
`monk-agent-main'), :environment (an alist of (NAME . VALUE) the
service gets), and common keys.  Call inside a policy."
  (let* ((user (plist-get args :user))
         (socket (if (plist-member args :socket) (plist-get args :socket) t))
         (dir (if user monk-systemd-user-unit-directory monk-systemd-unit-directory))
         (sudo (not user))
         (common (monk--common-initargs args)))
    (apply #'monk-systemd-unit monk-agent-service-name
           :content (monk-agent-service-unit user (plist-get args :function)
                                             (plist-get args :environment))
           :enabled t :started t :user-unit user :sudo sudo
           common)
    (when socket
      (apply #'monk-file (concat dir monk-agent-template-name)
             :content (monk-agent-template-unit) :sudo sudo
             common)
      (apply #'monk-systemd-unit monk-agent-socket-name
             :content (monk-agent-socket-unit user)
             :enabled t :started t :user-unit user :sudo sudo
             :watch (list (concat dir monk-agent-template-name))
             :watch-action 'daemon-reload
             common))))

;;;; Query endpoint (socket activated, one process per connection)

(defvar monk-agent--respond-to nil
  "Where responses go: nil for stdout, else a process to send to.
Bound per connection by the socket server.")

(defun monk-agent--respond (object)
  "Write OBJECT as one JSON line to the connection being served, or to stdout.
Stdout is the endpoint shape, where the connection is stdio.  A socket
client that hung up gets nothing: its lines must not land on the
agent's terminal (2026-12-09: a client that half-closed right after
its request painted every result over the progress line)."
  (cond ((null monk-agent--respond-to)
         (princ (monk-event-line object)))
        ((process-live-p monk-agent--respond-to)
         (process-send-string monk-agent--respond-to (monk-event-line object)))))

(defun monk-agent--ledger-tail (n)
  "Return the last N lines of the ledger as strings, oldest first."
  (let ((file (monk-agent-ledger-path)))
    (if (not (file-exists-p file))
        nil
      (with-temp-buffer
        (insert-file-contents file)
        (let ((lines (split-string (buffer-string) "\n" t)))
          (last lines n))))))

(defun monk-agent--last-run-end ()
  "Return the most recent run-end event alist from the ledger, or nil."
  (seq-find (lambda (e) (equal (alist-get 'event e) "run-end"))
            (mapcar #'monk-event-parse (reverse (monk-agent--ledger-tail 500)))))

(defun monk-agent--service-active-p ()
  "Return non-nil when monk-agent.service is active, per systemctl."
  (let ((default-directory (file-name-as-directory (expand-file-name temporary-file-directory))))
    (and (executable-find "systemctl")
         (zerop (call-process "systemctl" nil nil nil "is-active" "--quiet"
                              monk-agent-service-name)))))

(defun monk-agent-status-alist ()
  "Return what an agent says about itself.
Host, owner, build, watch state, sudo state, last run."
  (let ((w (and (boundp 'monk-watch--current) monk-watch--current)))
    `((host . ,(system-name))
      (owner . ,(monk-owner-string (monk-owner)))
      (scope . ,(if (monk-root-p) "root" "user"))
      (probation . ,(if monk-agent--probation t :false))
      (pid . ,(emacs-pid))
      (version . ,monk-version)
      (build . ,monk-build)
      (agent_active . ,(if (or monk-agent--server (monk-agent--service-active-p)) t :false))
      (watching . ,(if w t :false))
      (watch_mode . ,(and w (symbol-name monk-watch-mode)))
      (watch_dirs . ,(and w (length (monk-watch-watched w))))
      (watch_runs . ,(and w (monk-watch-runs w)))
      (watch_started . ,(and w (monk-event--time (monk-watch-started w))))
      (next_full . ,(and monk-agent--full-timer
                         (monk-event--time (timer--time monk-agent--full-timer))))
      (sudo . ,(monk-agent--sudo-state))
      (stale . ,(vconcat (mapcar (lambda (c) (symbol-name (car c))) (monk-stale-libraries))))
      (source_watch . ,(and monk-agent--source-backend (symbol-name monk-agent--source-backend)))
      (load_path . ,(let ((f (locate-library "monk"))) (and f (file-name-directory f))))
      (ledger . ,(monk-agent-ledger-path))
      (last_run . ,(monk-agent--last-run-end)))))

(defun monk-agent--sudo-state ()
  "Return what a sudo resource would meet here: `root', `cached', or `password'.
`sudo -n true' succeeds under NOPASSWD or while the timestamp is
fresh; otherwise it fails at once instead of prompting."
  (let ((default-directory temporary-file-directory))
    (cond ((monk-root-p) "root")
          ((not (executable-find "sudo")) "none")
          ((zerop (call-process "sudo" nil nil nil "-n" "true")) "cached")
          (t "password"))))

(defvar monk-agent--subscribers nil
  "Connections that asked for every event of this agent.")

(defun monk-agent--broadcast (event)
  "Send EVENT, an alist, to every live subscriber; drop the dead ones."
  (when monk-agent--subscribers
    (let ((line (monk-event-line event)))
      (setq monk-agent--subscribers
            (seq-filter (lambda (proc)
                          (when (process-live-p proc)
                            (condition-case nil
                                (progn (process-send-string proc line) t)
                              (error nil))))
                        monk-agent--subscribers)))))

(defun monk-agent--broadcast-progress (event data)
  "Progress hook: turn EVENT with DATA into a record for subscribers."
  (when monk-agent--subscribers
    (pcase event
      ;; the origin rides on run-start so a session can tell a run it
      ;; asked for from one the agent started on its own (and not pop
      ;; its window for the latter, 2026-10-12)
      ('run-start (monk-agent--broadcast
                   (append (monk-event-run 'run-start (plist-get data :run))
                           (and monk-agent--run-origin (list (cons 'origin monk-agent--run-origin))))))
      ('node-end (when monk--current-run
                   (monk-agent--broadcast
                    (monk-event-result (plist-get data :result) monk--current-run
                                       (plist-get data :pass)))))
      ('run-end (monk-agent--broadcast (monk-event-run 'run-end (plist-get data :run)))))))

;;;; Local socket server (same user, same host)
;;
;; The systemd endpoint spawns one Emacs per connection through socket
;; activation.  A plain agent, `make monk' in a terminal or a launchd
;; job, serves its own socket from inside the loop: a Unix socket under
;; the Monk state directory, mode 0600, so only the owner (or root)
;; can connect.  That is the scope rule made concrete: a user connects
;; to their own agent, a root agent's socket lives under /etc/monk.

(defun monk-agent-local-socket-path ()
  "Return the path of the local agent socket for this owner."
  (expand-file-name monk-agent-local-socket-name (monk-home-directory)))

(defun monk-agent-pid-file ()
  "Return the path of the pid file for this owner."
  (expand-file-name monk-agent-pid-file-name (monk-home-directory)))

(defun monk-agent--write-pid-file ()
  "Write pid, socket, owner, and build so a session can find this agent."
  (with-temp-file (monk-agent-pid-file)
    (insert (monk-event-line `((pid . ,(emacs-pid))
                               (socket . ,(monk-agent-local-socket-path))
                               (owner . ,(monk-owner-string (monk-owner)))
                               (host . ,(system-name))
                               (version . ,monk-version)
                               (build . ,monk-build)
                               (started . ,(monk-event--time)))))))

(defun monk-agent--pid-is-an-emacs-p (pid)
  "Return non-nil when PID is a live process whose command is an Emacs.
A pid file outlives a reboot, and the number can come back as any
process; only an Emacs counts as the agent the file names."
  (let ((comm (alist-get 'comm (process-attributes pid))))
    (and comm (string-match-p "emacs" (downcase comm)) t)))

(defun monk-agent-read-pid-file ()
  "Return the pid file as an alist when the agent it names is alive, else nil.
A stale file from a crashed agent, or from before a reboot, is removed."
  (let ((file (monk-agent-pid-file)))
    (when (file-readable-p file)
      (let* ((info (with-temp-buffer (insert-file-contents file)
                                     (monk-event-parse (string-trim (buffer-string)))))
             (pid (alist-get 'pid info)))
        (if (and pid (monk-agent--pid-is-an-emacs-p pid))
            info
          (ignore-errors (delete-file file))
          nil)))))

(defun monk-agent--refuse-second-agent ()
  "Signal when another agent of this owner already runs on this state directory.
Two agents would converge twice an hour each, and the second would
take the socket and the pid file from the first, leaving it
unreachable.  The message says how to reach or stop the one that
runs.  The agent's own pid, as after a reload, is not another."
  (let ((info (monk-agent-read-pid-file)))
    (when (and info (not (eql (alist-get 'pid info) (emacs-pid))))
      (signal 'monk-agent-error
              (list (format (concat "an agent already runs here: pid %s, build %s, started %s, socket %s; "
                                    "connect to it (M-x monk-connect), poke it (M-x monk-agent-poke), "
                                    "or stop it first (its launchd job or systemd unit, or C-c in its terminal)")
                            (alist-get 'pid info) (alist-get 'build info)
                            (alist-get 'started info) (alist-get 'socket info)))))))

(defun monk-agent--connection-filter (proc chunk)
  "Handle CHUNK from PROC; each complete line in it is one JSON request."
  (let ((buffer (concat (or (process-get proc 'monk-partial) "") chunk)))
    (while (string-match "\n" buffer)
      (let ((line (substring buffer 0 (match-beginning 0))))
        (setq buffer (substring buffer (match-end 0)))
        (let ((monk-agent--respond-to proc))
          (condition-case err
              (let ((request (monk-event-parse line)))
                (if request
                    (monk-agent-handle request)
                  (monk-agent--respond '((ok . :false) (error . "expected one JSON object")))))
            (error (monk-agent--respond `((ok . :false) (error . ,(error-message-string err)))))))))
    (process-put proc 'monk-partial buffer)))

(defun monk-agent--connection-sentinel (proc event)
  "Forget PROC when it closes; say who left and why.
A subscriber that drops without `monk-disconnect' is worth a line: it
tells whether the agent closed it (a reload, a restart) or the other
side went away (2026-10-12: sessions lost their agent at every reload
and nothing said which end hung up)."
  (unless (process-live-p proc)
    (when (memq proc monk-agent--subscribers)
      (setq monk-agent--subscribers (delq proc monk-agent--subscribers))
      (monk-cli-print-line (format "%s subscriber %s left: %s (%d remain)"
                                   (monk-cli--color "90" "monk-agent")
                                   (or (process-get proc 'monk-client) "unnamed")
                                   (string-trim event) (length monk-agent--subscribers))))))

(defun monk-agent-serve-local ()
  "Start serving the local socket.  Return the server process, or nil.
Nil when this Emacs has no local sockets.  A stale socket file from
an earlier agent is replaced."
  (let ((path (monk-agent-local-socket-path)))
    (make-directory (file-name-directory path) t)
    (when (file-exists-p path) (delete-file path))
    (condition-case err
        (let ((server (make-network-process
                       :name "monk-agent-local" :server t :family 'local :service path
                       :noquery t :coding 'utf-8-unix
                       :filter #'monk-agent--connection-filter
                       :sentinel #'monk-agent--connection-sentinel)))
          (set-file-modes path #o600)
          (setq monk-agent--server server)
          (add-hook 'monk-progress-functions #'monk-agent--broadcast-progress)
          (add-hook 'monk-watch-functions #'monk-agent--broadcast-watch)
          (add-hook 'monk-facts-ready-functions #'monk-agent--broadcast-facts)
          (monk-agent--write-pid-file)
          (monk-log 'info "agent socket %s" path)
          server)
      (error (monk-log 'warn "agent socket: %s" (error-message-string err)) nil))))

(defun monk-agent-machine-alist (&optional m)
  "Return M, default the agent's machine, as the `machine' message body.
Facts, classes, groups, vars, where the facts came from and when."
  (let* ((m (or m monk-agent--machine (monk-agent-machine)))
         (description (monk-machine-describe m)))
    `((name . ,(oref m name))
      (classes . ,(vconcat (mapcar #'symbol-name (alist-get 'classes description))))
      (groups . ,(vconcat (mapcar #'symbol-name (alist-get 'groups description))))
      (facts . ,(monk-event--jsonable (alist-get 'facts description)))
      (vars . ,(monk-event--jsonable (alist-get 'vars description)))
      (facts_source . ,(if (oref m facts-source) (symbol-name (oref m facts-source)) "none"))
      (gathered . ,(and (oref m gathered) (monk-event--time (oref m gathered)))))))

(defun monk-agent--broadcast-facts (m)
  "Facts hook: tell subscribers the facts of M changed, with the new facts.
Runs after a live gather and after a cache load; only the agent's own
machine is of interest to a session."
  (when (and monk-agent--subscribers
             (or (eq m monk-agent--machine)
                 (and monk-agent--machine (equal (oref m name) (oref monk-agent--machine name)))))
    (monk-agent--broadcast (append '((event . "machine")) (monk-agent-machine-alist m)))))

(defun monk-agent--broadcast-watch (kind data)
  "Watch hook: forward a drift KIND with DATA to subscribers."
  (when monk-agent--subscribers
    (pcase kind
      ('drift (monk-agent--broadcast (monk-event-drift (plist-get data :key) (plist-get data :path)
                                                       (plist-get data :action))))
      (_ nil))))

(defun monk-agent-stop-local ()
  "Stop the local socket server and remove its files."
  (remove-hook 'monk-progress-functions #'monk-agent--broadcast-progress)
  (remove-hook 'monk-facts-ready-functions #'monk-agent--broadcast-facts)
  (remove-hook 'monk-watch-functions #'monk-agent--broadcast-watch)
  (dolist (proc monk-agent--subscribers) (ignore-errors (delete-process proc)))
  (setq monk-agent--subscribers nil)
  (when monk-agent--server
    (ignore-errors (delete-process monk-agent--server))
    (setq monk-agent--server nil))
  (ignore-errors (delete-file (monk-agent-local-socket-path)))
  (ignore-errors (delete-file (monk-agent-pid-file))))

(defun monk-agent-handle (request)
  "Handle REQUEST, an alist from one JSON line.  Write the response to stdout."
  (let ((op (alist-get 'op request)))
    (pcase op
      ("status"
       (monk-agent--respond (append '((op . "status") (ok . t)) (monk-agent-status-alist))))
      ("tail"
       (dolist (line (monk-agent--ledger-tail (or (alist-get 'n request) monk-agent-tail-default)))
         (princ line) (princ "\n"))
       (monk-agent--respond `((op . "tail") (ok . t))))
      ((or "history-runs" "history-results")
       (require 'monk-history)
       (let* ((filters (monk-history-filters-from-json request))
              (rows (if (equal op "history-runs")
                        (apply #'monk-history-runs filters)
                      (apply #'monk-history-results filters))))
         (monk-agent--respond `((op . ,op) (ok . t)
                                (count . ,(length rows))
                                (rows . ,(monk-history-rows-json rows))))))
      ("subscribe"
       ;; From now on every event of this agent goes to the connection,
       ;; until it closes.  The reply says who the agent is, so the
       ;; subscriber can show it.
       (when monk-agent--respond-to
         (process-put monk-agent--respond-to 'monk-client (alist-get 'client request))
         (cl-pushnew monk-agent--respond-to monk-agent--subscribers)
         (monk-cli-print-line (format "%s subscriber %s joined (%d now)"
                                      (monk-cli--color "90" "monk-agent")
                                      (or (alist-get 'client request) "unnamed")
                                      (length monk-agent--subscribers))))
       ;; the machine rides along; a failure to describe it must not
       ;; cost the subscription, so it is logged and left out
       (monk-agent--respond (append '((op . "subscribe") (ok . t))
                                    (monk-agent-status-alist)
                                    (condition-case err
                                        (list (cons 'machine (monk-agent-machine-alist)))
                                      (error (monk-log 'warn "subscribe: machine not described: %s"
                                                       (error-message-string err))
                                             nil)))))
      ("watch-mode"
       (let ((mode (alist-get 'mode request)))
         (if (and (fboundp 'monk-watch-active-p) (monk-watch-active-p))
             (progn
               (if (member mode '("assisted" "autopilot"))
                   (setq monk-watch-mode (intern mode))
                 (monk-watch-toggle-mode))
               (monk-agent--respond `((op . "watch-mode") (ok . t) (mode . ,(symbol-name monk-watch-mode)))))
           (monk-agent--respond '((op . "watch-mode") (ok . :false) (error . "no watch is active"))))))
      ("machine"
       ;; what guards can see on the agent's machine; also sent with
       ;; the subscribe reply and whenever facts are gathered, so a
       ;; session never has to ask a busy agent (2026-10-12)
       (monk-agent--respond (append '((op . "machine") (ok . t)) (monk-agent-machine-alist))))
      ("accept"
       ;; a session, or monk-enroll-accept from anywhere, lifts the
       ;; probation: the var goes, the file is written, the next run
       ;; is real
       (require 'monk-enroll)
       (let ((name (intern (downcase (car (split-string (system-name) "\\."))))))
         (if (not (monk-agent-probation-p))
             (monk-agent--respond '((op . "accept") (ok . t) (note . "not on probation")))
           (monk-inventory-update
            (monk-inventory-tree-set-host-var monk-inventory-tree name monk-agent-probation-var :unset)
            t)
           (monk-agent--refresh-probation)
           (monk-agent--respond '((op . "accept") (ok . t)))
           (monk-agent--full-converge monk-agent--policy))))
      ("converge"
       ;; the answer first: the converge holds this loop until it ends,
       ;; and a run in progress takes it as a request for one more.  A
       ;; one-shot asker (nc in a script) waits for the close.
       (monk-agent--respond '((op . "converge") (ok . t)))
       (when (and monk-agent--respond-to (not (memq monk-agent--respond-to monk-agent--subscribers)))
         (delete-process monk-agent--respond-to))
       (monk-agent--converge-now (or (alist-get 'client request) "a client")))
      ("watch-log"
       (let ((lines (and (get-buffer monk-watch-log-buffer-name)
                         (with-current-buffer monk-watch-log-buffer-name
                           (split-string (buffer-string) "\n" t)))))
         (monk-agent--respond `((op . "watch-log") (ok . t)
                                (lines . ,(vconcat (last lines (or (alist-get 'n request) monk-agent-tail-default))))))))
      ((and (or "plan" "run") (guard (monk-agent--run-in-progress-p)))
       ;; The socket is served from inside `monk-exec' while a run is
       ;; on, so this request arrived mid-run.  A run inside a run is
       ;; not allowed; it goes to the queue and starts when this one
       ;; ends.  The asker sees the run in progress through the
       ;; broadcast meanwhile.
       (setq monk-agent--queued-requests
             (append monk-agent--queued-requests (list (cons request monk-agent--respond-to))))
       (monk-cli-print-line (format "%s %s from %s queued behind the run in progress"
                                    (monk-cli--color "90" "monk-agent") op
                                    (or (alist-get 'client request) "a client"))))
      ((or "plan" "run")
       ;; A subscriber already receives every event through the
       ;; broadcast; streaming them again on the request would double
       ;; each result (108 for a 55-resource policy, 2026-10-11).  Only
       ;; a one-shot connection, the systemd endpoint or a script, gets
       ;; the stream on the request itself.
       (let* ((policy (or monk-batch-policy
                          (signal 'monk-policy-error (list "monk-batch-policy is not set"))))
              (subscribed (and monk-agent--respond-to
                               (memq monk-agent--respond-to monk-agent--subscribers)))
              (monk-agent--run-origin
               (format "%s for %s" op
                       (or (and (alist-get 'client request) (format "%s" (alist-get 'client request)))
                           (and monk-agent--respond-to "a socket client")
                           "the endpoint")))
              (monk-report-function #'monk-agent--report)
              (live nil)
              (monk-progress-functions
               (if subscribed
                   monk-progress-functions
                 (cons (lambda (event data)
                         (pcase event
                           ('run-start (setq live (plist-get data :run)))
                           ('node-end
                            (monk-agent--respond
                             (monk-event-result (plist-get data :result) live nil)))))
                       monk-progress-functions)))
              (run (progn (monk-agent--refresh-probation)
                          (monk-converge (monk-agent-machine) policy
                                         :dry-run (or (equal op "plan") monk-agent--probation)))))
         (monk-run-report run)
         (unless subscribed
           (monk-agent--respond (monk-event-run 'run-end run)))
         (monk-agent--serve-after-run)))
      (_
       (monk-agent--respond `((op . ,(or op "")) (ok . :false)
                              (error . ,(format "unknown op; expected one of %s"
                                                (string-join monk-agent-ops ", ")))))))))

(defun monk-agent-serve ()
  "Serve one connection on stdin and stdout, then exit.
This is the ExecStart of monk-agent@.service.  One request line in,
JSON lines out.  Errors become a response with ok false and exit 0,
so systemd does not mark the instance failed for a bad request."
  (let ((line (condition-case nil (read-string "") (error nil))))
    (condition-case err
        (let ((request (and line (monk-event-parse line))))
          (if request
              (monk-agent-handle request)
            (monk-agent--respond `((ok . :false) (error . "expected one JSON object")))))
      (error
       (monk-agent--respond `((ok . :false) (error . ,(error-message-string err))))))
    (kill-emacs 0)))

;;;; Observation from a controller

(defvar monk-agent-observe-functions nil
  "Functions called with one parsed event alist per ledger line.")

(defun monk-agent--observe-filter (proc chunk)
  "Filter for PROC: split CHUNK into lines and dispatch complete ones."
  (let ((buffer (concat (or (process-get proc 'monk-partial) "") chunk))
        (lines nil))
    (while (string-match "\n" buffer)
      (push (substring buffer 0 (match-beginning 0)) lines)
      (setq buffer (substring buffer (match-end 0))))
    (process-put proc 'monk-partial buffer)
    (dolist (line (nreverse lines))
      (let ((event (monk-event-parse line)))
        (when event
          (run-hook-with-args 'monk-agent-observe-functions event))))))

(cl-defmethod monk-agent-observe ((m monk-machine) &optional ledger)
  "Tail the ledger of the agent on M and dispatch its events.
LEDGER defaults to `monk-agent-ledger-file' on M.  Return the process;
kill it to stop.  Runs `tail -F' through TRAMP, so it needs no port
and no daemon beyond SSH."
  (let* ((default-directory (monk-machine-default-directory m))
         (file (or ledger monk-agent-ledger-file))
         (proc (start-file-process (format "monk-observe-%s" (oref m name))
                                   (generate-new-buffer
                                    (format " *monk-observe-%s*" (oref m name)))
                                   "tail" "-n" "0" "-F" file)))
    (set-process-filter proc #'monk-agent--observe-filter)
    (set-process-query-on-exit-flag proc nil)
    (monk-log 'info "observing %s:%s" (oref m name) file)
    proc))

(cl-defmethod monk-agent-query ((m monk-machine) request &optional user)
  "Send REQUEST, an alist, to the agent socket on M.  Return the response events.
Uses `socat' on M through TRAMP, so no port is opened.  With USER,
talk to the user instance socket."
  (let* ((socket (if user
                     (concat (or (monk-machine-fact m 'runtime-dir)
                                 (format "/run/user/%s" (monk-exec-string m "id" "-u")))
                             "/monk/agent.sock")
                   monk-agent-socket-path))
         (exec (monk-exec m "socat" "-t" "600" "-" (concat "UNIX-CONNECT:" socket)
                          :input (monk-event-line request)
                          :sudo (not user))))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error (list (oref m name) "socat" (monk-exec-exit-code exec)
                                     (string-trim (monk-exec-output exec)))))
    (delq nil (mapcar #'monk-event-parse
                      (split-string (monk-exec-output exec) "\n" t)))))

(cl-defmethod monk-agent-status ((m monk-machine) &optional user)
  "Return the status alist of the agent on M, or signal.
With USER, ask the user instance."
  (let ((response (car (last (monk-agent-query m '((op . "status")) user)))))
    (unless (eq t (alist-get 'ok response))
      (signal 'monk-error (list "agent status failed" response)))
    response))

(declare-function monk-history-runs "monk-history")
(declare-function monk-history-results "monk-history")
(declare-function monk-history-filters-from-json "monk-history")
(declare-function monk-history-rows-json "monk-history")

(cl-defmethod monk-agent-history ((m monk-machine) what &optional filters user)
  "Return history rows from the agent on M.
WHAT is `runs' or `results'.  FILTERS is a plist as for
`monk-history-runs', sent as JSON with underscores.  With USER, ask
the user instance.  Each row is an alist with symbol keys."
  (let* ((request (append `((op . ,(format "history-%s" what)))
                          (cl-loop for (key value) on filters by #'cddr
                                   collect (cons (intern (string-replace
                                                          "-" "_" (substring (symbol-name key) 1)))
                                                 (if (null value) :false value)))))
         (response (car (last (monk-agent-query m request user)))))
    (unless (eq t (alist-get 'ok response))
      (signal 'monk-error (list "agent history failed" response)))
    (append (alist-get 'rows response) nil)))

(cl-defmethod monk-agent-remote-run ((m monk-machine) &optional dry-run user)
  "Ask the agent on M to converge, or to plan with DRY-RUN.  Return a `monk-run'.
With USER, ask the user instance."
  (monk-events-to-run
   (monk-agent-query m `((op . ,(if dry-run "plan" "run"))) user)))

(monk-note-load 'monk-agent)
(provide 'monk-agent)
;;; monk-agent.el ends here
