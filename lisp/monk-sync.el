;;; monk-sync.el --- rsync resource for Monk  -*- lexical-binding: t; -*-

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

;; `monk-rsync' keeps a destination in step with sources through rsync.
;; The check is `rsync --dry-run --itemize-changes': every line rsync
;; would act on is a change, and the degree is the share of files
;; that already match.  The repair is the same command without
;; `--dry-run'.  Emacs has no transfer primitive that does what rsync
;; does over ssh (delta transfer, --delete, one connection for a
;; tree), so this is a justified shell call.
;;
;;   (monk-rsync "dotfiles to work" '("~/.zshrc" "~/.zshenv") "work:"
;;               :follow-links t :perms t)
;;   (monk-rsync "tmux plugins" '("~/.tmux/plugins/") "work:.tmux/plugins/"
;;               :archive t :delete t)
;;
;; The destination is an rsync destination string: `host:path' or a
;; local path.  A trailing slash on a source means its contents, as
;; in rsync.  Sources with `~' expand on the machine that runs rsync.
;;
;; A destination host that does not answer makes rsync exit 255.
;; `:reachable HOST' turns that into a skip with the reason "HOST is
;; not reachable" instead of a failure: a laptop that is at home is
;; not a broken policy.  The probe is one TCP connect to the ssh port
;; through `make-network-process', cached per run.

;;; Code:

(require 'monk)
(require 'monk-system)

(defconst monk-rsync-program "rsync"
  "The rsync binary.")

(defconst monk-rsync-check-args '("--dry-run" "--itemize-changes" "--out-format=%i %n" "--stats")
  "Arguments that make rsync report what it would do, one line per item.
`--stats' adds the file count, which gives the degree.")

(defconst monk-rsync-stats-files-regexp "^Number of files: \\([0-9,]+\\)"
  "The `--stats' line that counts every file rsync looked at.")

(defconst monk-rsync-suspect-item-regexp "\\`[<>ch.*][fdLDS]"
  "A line that starts like an itemize entry.  Used to spot parser gaps.")

(defconst monk-rsync-not-a-change-regexp
  (concat "\\`\\(?:"
          "\\.d\\.\\.[tT]\\.*"          ; directory, mtime only
          "\\|[<>.][fdLDS]\\.\\.T\\.*"  ; anything, time would be stamped only
          "\\|\\.L\\.\\.\\.p\\.*"     ; symlink, permission bits only
          "\\)\\'")
  "Itemize entries that are not drift.
`.d..t......': a directory whose only difference is its mtime; rsync
sets it as a side effect of touching the content.  `..T.......' on
anything: the item is identical and rsync would only stamp the time
because times are not preserved; without this a sync without `-t'
reports the same files on every run and the run flaps.
`.L...p.....': a symlink whose only difference is its mode; Linux
gives every symlink 0777 and cannot change it, macOS keeps a mode on
links, so a Mac to Linux sync reports these forever.  A mode (`p') or
owner (`o', `g') difference on a file or directory keeps the line.")

(defconst monk-rsync-unreachable-exit 255
  "Exit code rsync gives when ssh could not connect.")

(defconst monk-rsync-transport-failure-exits '(124 127 255)
  "Exit codes that mean the transport, not rsync, failed.
255 is ssh could not connect; 124 and 127 come from a ProxyCommand or
Match exec in the ssh config whose helper timed out or does not exist
on this host (2026-10-12: a jump-host lookup tool on a Mac).  All
read as unreachable: the peer was never spoken to, and the rest of
the policy must go on.")

(defun monk-rsync--last-lines (exec n)
  "Return the last N lines of EXEC's output as one string.
Monk's own notes are left out."
  (let ((lines (seq-remove (lambda (l) (string-prefix-p "monk: " l))
                           (split-string (monk-exec-output exec) "\n" t))))
    (if lines
        (string-join (last lines n) " | ")
      "(none)")))

(defun monk-rsync--transport-message (exec)
  "Return the line of EXEC's output that explains a transport failure.
The ssh or helper message, not rsync's generic trailer and not the
command line: a \"failed to run command\" from a ProxyCommand says
what to fix, the 14-path argv does not."
  (let* ((lines (split-string (monk-exec-output exec) "\n" t))
         (telling (seq-remove (lambda (l) (string-match-p "\\`rsync\\(:\\| error\\)\\|\\`client_loop" l)) lines)))
    (string-trim (string-join (or telling lines) "\n"))))

(defconst monk-rsync-item-regexp "\\`\\([<>ch.][fdLDS][^ ]\\{9,10\\}\\|\\*deleting\\) +\\(.*\\)\\'"
  "One `--itemize-changes' line: the flags, then the path.
The flag field is 11 characters up to protocol 30 and 12 from
protocol 31 on, which is why the middle run is 9 or 10 wide.  rsync
3.2 on Linux printed 11 in the sandbox; rsync on macOS printed 12.")


(defconst monk-rsync-default-timeout 60
  "Default for the `:timeout' of `monk-rsync': seconds without data before
rsync gives up (`--timeout').  A peer that answers the TCP connect and
then goes silent held one converge for 1835 s on 2026-10-12, and the
agent with it.")

(defcustom monk-rsync-default-transport
  '("ssh" "-o" "ConnectTimeout=15" "-o" "ServerAliveInterval=15" "-o" "ServerAliveCountMax=2"
    "-o" "BatchMode=yes")
  "The remote shell rsync runs for a remote side (`-e'), unless the
resource gives its own `:transport'.  A string is passed as is; a list
is the program and its arguments.  Connect in 15 s or fail; two missed
keepalives (30 s) end a session whose peer went away; `BatchMode=yes'
fails instead of asking for a password the agent cannot type.  Nil
passes no `-e' and rsync uses its own default."
  :type '(choice (const nil) string (repeat string))
  :group 'monk)

(defun monk-rsync-transport-words (transport)
  "Return TRANSPORT, a string or a list of words, as a list of words.
Nil, no transport given, is plain `ssh'."
  (cond ((null transport) (list "ssh"))
        ((stringp transport) (split-string transport))
        (t transport)))

(defun monk-rsync-transport-string (transport)
  "Return TRANSPORT, a string or a list of words, as the one string rsync wants.
rsync splits the `-e' value on spaces itself, so a word that holds a
space cannot be passed; signal `monk-resource-error' for one."
  (cond
   ((or (null transport) (eq transport 'none)) nil)
   ((stringp transport) transport)
   ((listp transport)
    (dolist (word transport)
      (when (string-match-p "[[:space:]]" word)
        (signal 'monk-resource-error
                (list (format ":transport word %S holds a space; rsync cannot pass it" word)))))
    (string-join transport " "))
   (t (signal 'monk-resource-error (list (format ":transport must be a string or a list, not %S" transport))))))

(defcustom monk-rsync-reach-port 22
  "TCP port a `:reachable' probe connects to."
  :type 'natnum
  :group 'monk)

(defcustom monk-rsync-reach-timeout 2.0
  "Seconds a `:reachable' probe waits for the connect."
  :type 'number
  :group 'monk)

;;;; Reachability

(defun monk-host-reachable-p (host &optional port timeout)
  "Return non-nil when HOST accepts a TCP connect on PORT within TIMEOUT.
PORT defaults to `monk-rsync-reach-port', TIMEOUT to
`monk-rsync-reach-timeout'.  Uses `make-network-process', not ping:
ping needs raw sockets on some systems and a host can answer ping
while sshd is down.  Cached per run under (reachable HOST PORT)."
  (let* ((port (or port monk-rsync-reach-port))
         (timeout (or timeout monk-rsync-reach-timeout))
         (key (list 'reachable host port))
         (cached (monk-run-context-get key)))
    (if cached
        (eq cached 'yes)
      (let ((answer
             (condition-case nil
                 ;; the host ssh would connect to: an alias of
                 ;; ~/.ssh/config, or a short name that only ssh's
                 ;; HostName spells out, does not resolve by itself
                 (let ((proc (make-network-process
                              :name (format "monk-reach-%s" host)
                              :host (monk-network-ssh-hostname host) :service port :nowait t :noquery t)))
                   (unwind-protect
                       (let ((deadline (+ (float-time) timeout)))
                         (while (and (eq (process-status proc) 'connect)
                                     (< (float-time) deadline))
                           (accept-process-output nil 0.05))
                         (eq (process-status proc) 'open))
                     (delete-process proc)))
               (error nil))))
        (monk-run-context-put key (if answer 'yes 'no))
        answer))))

;;;; Resource

(defclass monk-rsync-resource (monk-resource)
  ((sources :initarg :sources
            :type list
            :documentation "Source paths.  `~' expands on the running machine.")
   (destination :initarg :destination
                :type string
                :documentation "rsync destination: `host:path' or a local path.")
   (archive :initarg :archive
            :initform nil
            :documentation "Recursive, links kept, perms, times, devices: rsync's -a
without -o and -g.  A sync as an ordinary user cannot set owner or
group, and the remote group is often not the local one, so -a
itself re-reports every file on every run.  Add \"-o\" \"-g\" in
:options for a root sync that must carry ownership.")
   (recursive :initarg :recursive
              :initform nil
              :documentation "Pass -r.  Implied by :archive.")
   (follow-links :initarg :follow-links
                 :initform nil
                 :documentation "Pass -L: copy what links point to.")
   (perms :initarg :perms
          :initform nil
          :documentation "Pass -p and -t: carry permissions and times.  Implied by :archive.
Without -p a directory created on the destination gets the remote
umask.  Without -t rsync re-stamps identical files on every run.")
   (delete :initarg :delete
           :initform nil
           :documentation "Pass --delete: remove destination files absent from the source.")
   (excludes :initarg :excludes
             :initform nil
             :documentation "Patterns for --exclude.")
   (options :initarg :options
            :initform nil
            :documentation "Extra rsync arguments, verbatim.")
   (reachable :initarg :reachable
              :initform nil
              :documentation "Host name to probe first.  Unreachable means skipped, not failed.")
   (timeout :initarg :timeout
            :initform 60
            :documentation "Seconds without data before rsync gives up (`--timeout').
0 or nil passes no limit (rsync's own meaning of 0); `monk-exec-timeout' still applies.")
   (transport :initarg :transport
              :initform 'default
              :documentation "The remote shell for `-e': a string, a list of words, or
the symbol `none' for rsync's own.  The symbol `default' (what a
policy gets without `:transport') means `monk-rsync-default-transport'."))
  "A destination kept in step with sources through rsync.")

(cl-defmethod monk-resource-network-hosts ((r monk-rsync-resource))
  "Endpoints of the remote sides: `host:path' is ssh (22), `rsync://host/' is 873."
  (delete-dups
   (append (cl-call-next-method)
           (delq nil (mapcar (lambda (path)
                               (and (or (string-prefix-p "rsync://" path)
                                        (string-match-p "\\`[^/]+:" path))
                                    (monk-url-endpoint path)))
                             (cons (oref r destination) (oref r sources)))))))

(cl-defmethod monk-resource-available-p ((r monk-rsync-resource) (m monk-machine))
  "Return nil when R can run on M: rsync exists and the :reachable host answers.
Both are availability, not policy: a mock run asks neither."
  (or (monk-program-available-p m monk-rsync-program)
      (and (oref r reachable)
           (not (monk-host-reachable-p (oref r reachable)))
           (format "%s is not reachable" (oref r reachable)))))

(defun monk--rsync-remote-side-p (r)
  "Return non-nil when a source or the destination of R is HOST:PATH or rsync://."
  (seq-some (lambda (path)
              (or (string-prefix-p "rsync://" path)
                  (string-match-p "\\`[^/]+:" path)))
            (cons (oref r destination) (oref r sources))))

(defun monk--rsync-timeout-arguments (r)
  "Return the timeout arguments for R: `--timeout' and `-e ssh ...' when remote."
  (let ((transport (monk-rsync-transport-string
                    (if (eq (oref r transport) 'default) monk-rsync-default-transport (oref r transport)))))
    (append (and (oref r timeout) (> (oref r timeout) 0)
                 (list (format "--timeout=%d" (oref r timeout))))
            (and transport (monk--rsync-remote-side-p r)
                 (list "-e" transport)))))

(defun monk--rsync-arguments (r m)
  "Return the rsync argument list for R on M, without the dry-run flags."
  (append (monk--rsync-timeout-arguments r)
          (and (oref r archive) '("-rlptD"))
          (and (oref r recursive) (not (oref r archive)) '("-r"))
          (and (oref r follow-links) '("-L"))
          (and (oref r perms) (not (oref r archive)) '("-p" "-t"))
          (and (oref r delete) '("--delete"))
          (mapcar (lambda (p) (concat "--exclude=" p)) (oref r excludes))
          (oref r options)
          (mapcar (lambda (s) (monk-machine-expand m s)) (oref r sources))
          (list (monk-machine-expand m (oref r destination)))))

(defun monk-rsync-parse-itemize (output)
  "Return (CHANGED . TOTAL) from rsync OUTPUT with itemize and stats.
CHANGED is the list of \"FLAGS PATH\" lines for items rsync would
touch.  rsync itemizes changed items only, so TOTAL comes from the
`--stats' file count, for the degree; it is nil without stats.
Entries that `monk-rsync-not-a-change-regexp' names are not counted."
  (let ((changed nil) (total nil) (unparsed nil)
        ;; t and T mean different things in itemize flags.
        (case-fold-search nil))
    (dolist (line (split-string output "\n" t))
      (cond
       ((string-match monk-rsync-stats-files-regexp line)
        (setq total (string-to-number (string-replace "," "" (match-string 1 line)))))
       ((string-match monk-rsync-item-regexp line)
        (unless (string-match-p monk-rsync-not-a-change-regexp (match-string 1 line))
          (push line changed)))
       ((string-match-p monk-rsync-suspect-item-regexp line)
        (push line unparsed))))
    ;; A line that looks like an itemize entry but did not parse is a
    ;; parser gap, and a gap reads as "nothing to do".  Say so.
    (when unparsed
      (monk-log 'warn "rsync: %d itemize line(s) not understood, first: %S"
                (length unparsed) (car (last unparsed))))
    (cons (nreverse changed) total)))

(defconst monk-rsync-repair-args '("--itemize-changes" "--out-format=%i %n")
  "Arguments that make the real transfer name what it did, line by line.")

(defun monk--rsync-command (r m dry-run)
  "Return the rsync command for R on M, (PROGRAM . ARGS) for `monk-exec'.
With DRY-RUN, itemize only.  The real run itemizes too, so the repair
comment can name the items."
  (append (list monk-rsync-program)
          (if dry-run monk-rsync-check-args monk-rsync-repair-args)
          (monk--rsync-arguments r m)
          (list :sudo (oref r sudo))))

(defun monk--rsync-run (r m dry-run)
  "Run rsync for R on M.  With DRY-RUN, itemize only.  Return the `monk-exec'."
  (let ((command (monk--rsync-command r m dry-run)))
    (apply #'monk-exec m (car command) (cdr command))))

(defconst monk-rsync-comment-items 3
  "How many synced items the repair comment names before it counts the rest.")

(defun monk-rsync--item-name (line)
  "Return the path part of itemize LINE, with a symlink arrow kept."
  (if (string-match monk-rsync-item-regexp line) (match-string 2 line) line))

(cl-defmethod monk-check ((r monk-rsync-resource) (m monk-machine))
  (monk-rsync--changes r m (monk--rsync-run r m t)))

;; The check is one rsync dry run with no shared state, so the syncs
;; to one host overlap: the batch runs the dry runs together
;; (`monk-resource-parallel-p' holds by default) and each reads its
;; own back.  Without this, a run with a dozen syncs paid them one
;; after another.

(cl-defmethod monk-check-prepare-p ((_r monk-rsync-resource))
  t)

(cl-defmethod monk-check-prepare ((r monk-rsync-resource) (m monk-machine))
  "The dry run of R on M, unless R cannot run there: no rsync, host unreachable.
The node reports the reason itself, from its plain path."
  (and (not (monk-resource-available-p r m))
       (monk--rsync-command r m t)))

(cl-defmethod monk-check-finish ((r monk-rsync-resource) (m monk-machine) exec)
  (monk-rsync--changes r m exec))

(defun monk-rsync--changes (r m exec)
  "Return the changes of R on M from EXEC, its dry run.
Signals as `monk-check' does."
  (cond
     ;; the machine slept while rsync ran: interrupted, not failed; the
     ;; next converge does the sync
     ((and (not (monk-exec-ok-p exec)) (monk-exec-slept-p exec))
      (signal 'monk-interrupted-error
              (list (format "the machine slept during the transfer to %s%s; next run"
                            (oref r destination)
                            (if (monk-exec-timed-out-p exec)
                                (format " (stopped after %ds)" monk-exec-timeout)
                              "")))))
     ;; Monk's own wall-clock kill, not ssh.  rsync's --timeout only
     ;; counts once the protocol runs and ssh keepalives only once the
     ;; session is up, so a stall before either (DNS, a LocalCommand,
     ;; a ProxyCommand, a VPN that dropped) reaches this limit with no
     ;; message of its own (2026-10-13, 600 s, machine awake).  The
     ;; last lines of output say how far ssh got.
     ((monk-exec-timed-out-p exec)
      (signal 'monk-resource-error
              (list (format "rsync to %s hung for %ds before any transfer and was stopped; last output: %s"
                            (oref r destination) monk-exec-timeout
                            (monk-rsync--last-lines exec 3)))))
     ((memq (monk-exec-exit-code exec) monk-rsync-transport-failure-exits)
      (signal 'monk-resource-error
              (list (format "rsync could not reach %s (ssh exit %d%s): %s"
                            (oref r destination) (monk-exec-exit-code exec)
                            (pcase (monk-exec-exit-code exec)
                              (124 ", a ProxyCommand or Match exec timed out")
                              (127 ", a ProxyCommand or Match exec helper is missing on this host")
                              (_ ""))
                            (monk-rsync--transport-message exec)))))
     ((not (monk-exec-ok-p exec))
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (string-trim (monk-exec-output exec)))))
     (t
      (pcase-let ((`(,changed . ,total) (monk-rsync-parse-itemize (monk-exec-output exec))))
        ;; What rsync said, kept with the result either way: a `kept'
        ;; that turns out wrong (2026-10-09, .zshrc) can then be read
        ;; back from the history instead of guessed at.
        (monk-check-note :rsync (string-join (cdr (monk-exec-command exec)) " ")
                         :exit (monk-exec-exit-code exec)
                         :files total
                         :itemized (length changed)
                         :lines (length (split-string (monk-exec-output exec) "\n" t)))
        (when changed
          (list :sync changed
                :degree (if (and total (> total 0))
                            (max 0.0 (/ (float (- total (length changed))) total))
                          0.0)))))))

(cl-defmethod monk-repair ((r monk-rsync-resource) (m monk-machine) changes)
  "Transfer R to its destination on M.  The comment names what rsync moved.
That is the real run's itemize output, not the dry run's list in
CHANGES: the two can differ when the source moved in between."
  (let ((exec (monk--rsync-run r m nil)))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (string-trim (monk-exec-output exec)))))
    (let* ((moved (car (monk-rsync-parse-itemize (monk-exec-output exec))))
           (names (mapcar #'monk-rsync--item-name moved))
           (shown (seq-take names monk-rsync-comment-items))
           (rest (- (length names) (length shown))))
      (cond
       ((null moved)
        ;; The dry run saw a change and the real run moved nothing: the
        ;; source changed back, or rsync decided differently.  Say so,
        ;; and keep the dry run's view for the record.
        (format "rsync moved nothing; the check had %d item%s: %s"
                (length (plist-get changes :sync))
                (if (= 1 (length (plist-get changes :sync))) "" "s")
                (string-join (mapcar #'monk-rsync--item-name (plist-get changes :sync)) ", ")))
       (t (format "%s -> %s%s" (string-join shown ", ") (oref r destination)
                  (if (> rest 0) (format " (+%d more)" rest) "")))))))

(cl-defmethod monk-resource-paths ((r monk-rsync-resource))
  "The sources of R: a change under one of them is drift for the sync."
  (oref r sources))

(cl-defmethod monk-resource-owns-subtree-p ((_r monk-rsync-resource))
  t)


(monk-define-resource monk-rsync monk-rsync-resource
  "Ensure DESTINATION mirrors SOURCES through rsync."
  ((name :type string :doc "Identifies the sync.")
   (sources :type list :doc "Source paths; a trailing / means the contents, as in rsync.")
   (destination :type string :doc "rsync destination: host:path or a local path."))
  ((archive :type boolean :doc "-rlptD: recursive, links kept, perms, times, devices; never -o -g.")
   (recursive :type boolean :doc "-r.  Implied by :archive.")
   (follow-links :type boolean :doc "-L: copy what links point to.")
   (perms :type boolean :doc "-p -t: carry permissions and times.  Implied by :archive.")
   (delete :type boolean :doc "--delete: remove destination files absent from the source.")
   (excludes :type list :doc "Patterns for --exclude.")
   (options :type list :doc "Extra rsync arguments, verbatim.")
   (reachable :type string :doc "Host to probe on the ssh port first; unreachable means skipped.")
   (timeout :type integer :doc "Seconds without data before rsync gives up (--timeout).  60 unless given; 0 for no limit.")
   (transport :type any :doc "Remote shell for -e: a string, a list of words, or the symbol `none' for rsync's own.  `monk-rsync-default-transport' unless given.")))

;;;; git push: a checkout on a host that cannot pull
;;
;; `monk-git-push' keeps a checkout on another host at the tip of a
;; local branch by pushing to it.  For a host that has no way to fetch
;; the remote itself: no key, no route to the forge, a git whose https
;; helper is broken.  The receiving repository is made on first
;; contact with `receive.denyCurrentBranch updateInstead', so a push
;; to its checked-out branch updates the working tree.  The check asks
;; the host, in one ssh command, where its HEAD is, which branch it is
;; on, and whether the tree is clean; a dirty tree or a diverged
;; history is a skip with the reason, never a force.  The push itself
;; is git's, with the same ssh transport rsync uses.
;;
;;   (monk-git-push "monk to work" "~/source/monk" "work:source/emacs/monk"
;;                  :reachable "work")

(defclass monk-git-push-resource (monk-resource)
  ((checkout :initarg :checkout
             :type string
             :documentation "The local checkout pushed from.  `~' expands on the running machine.")
   (destination :initarg :destination
                :type string
                :documentation "`host:path', path relative to the remote home unless absolute.")
   (branch :initarg :branch
           :initform nil
           :documentation "The local branch pushed.  Nil means the checkout's current branch.")
   (remote-branch :initarg :remote-branch
                  :initform nil
                  :documentation "The branch the host checks out.  Nil means the same name as the local one.")
   (reachable :initarg :reachable
              :initform nil
              :documentation "Host name to probe first.  Unreachable means skipped, not failed.")
   (transport :initarg :transport
              :initform 'default
              :documentation "The ssh command, as `monk-rsync' takes it; `default' means `monk-rsync-default-transport'.")
   (timeout :initarg :timeout
            :initform nil
            :documentation "Seconds the push may take; nil means `monk-exec-timeout'.
A first push of a large history goes past the limit meant for stuck transfers.")
   (project :initarg :project
            :initform nil
            :documentation "The project of a push `monk-dev-push-resources' made, or nil."))
  "A checkout on a host kept at a local branch's tip by pushing.")

(defun monk-git-push--destination (r)
  "Return (HOST . PATH) from the destination of R, or signal."
  (let ((destination (oref r destination)))
    (if (string-match "\\`\\([^/:]+\\):\\(.+\\)\\'" destination)
        (cons (match-string 1 destination) (match-string 2 destination))
      (signal 'monk-resource-error (list (format "%s: destination %s is not host:path" (oref r name) destination))))))

(defun monk-git-push--transport (r)
  "Return the ssh command of R as a list of words."
  (monk-rsync-transport-words
   (if (eq (oref r transport) 'default) monk-rsync-default-transport (oref r transport))))

(defconst monk-git-push-inspect-script
  "if [ -e %s/.git ]; then cd %s && printf 'head %%s\\nbranch %%s\\n' \"$(git rev-parse HEAD 2>/dev/null)\" \"$(git rev-parse --abbrev-ref HEAD 2>/dev/null)\" && git status --porcelain --untracked-files=no | head -20 | sed 's/^/dirty /'; elif [ -e %s ]; then echo exists; else echo absent; fi"
  "The shell the host runs for the check: HEAD, branch, dirty files, or absent.
Each %s is the quoted path.  A repository with no commits yet prints
an empty head.")

(defun monk-git-push--inspect-command (r)
  "Return the ssh command that asks the host of R about the destination checkout."
  (pcase-let* ((`(,host . ,path) (monk-git-push--destination r))
               (quoted (shell-quote-argument path))
               (transport (monk-git-push--transport r)))
    (append transport (list host (format monk-git-push-inspect-script quoted quoted quoted)))))

(defun monk-git-push--remote-state (r m &optional exec)
  "Ask the host of R, from M, about the destination checkout.
With EXEC, the result of `monk-git-push--inspect-command' already run,
read that instead of asking.  Return a plist: :absent t, :exists t
\(something there that is not a repository), or :head SHA (nil when
unborn), :branch NAME, :dirty FILES."
  (pcase-let* ((`(,host . ,path) (monk-git-push--destination r))
               (exec (or exec
                         (let ((command (monk-git-push--inspect-command r)))
                           (apply #'monk-exec m (car command) (cdr command))))))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-resource-error
              (list (format "%s: could not ask %s about %s (ssh exit %d): %s"
                            (oref r name) host path (monk-exec-exit-code exec)
                            (monk-rsync--transport-message exec)))))
    (let ((state nil))
      (dolist (line (split-string (monk-exec-output exec) "\n" t))
        (cond
         ((equal line "absent") (setq state (plist-put state :absent t)))
         ((equal line "exists") (setq state (plist-put state :exists t)))
         ((string-match "\\`head \\([0-9a-f]*\\)\\'" line)
          (setq state (plist-put state :head (let ((sha (match-string 1 line)))
                                               (and (not (string-empty-p sha)) sha)))))
         ((string-match "\\`branch \\(.+\\)\\'" line)
          (setq state (plist-put state :branch (match-string 1 line))))
         ((string-match "\\`dirty \\(.+\\)\\'" line)
          (setq state (plist-put state :dirty (append (plist-get state :dirty)
                                                      (list (string-trim (match-string 1 line)))))))))
      state)))

(defun monk-git-push--local (r m)
  "Return (TIP BRANCH REMOTE-BRANCH) for R on M: what is pushed, where to.
Signal when the local checkout is missing."
  (let ((checkout (monk-machine-path m (oref r checkout))))
    (unless (monk-git-checkout-p checkout)
      (signal 'monk-resource-error (list (format "%s: no checkout at %s to push from" (oref r name) (oref r checkout)))))
    (let* ((branch (or (oref r branch) (monk--git-in checkout "rev-parse" "--abbrev-ref" "HEAD")))
           (tip (monk--git-in checkout "rev-parse" branch)))
      (list tip branch (or (oref r remote-branch) branch)))))

(defun monk-git-push--ancestor-p (r m commit tip)
  "Return non-nil when COMMIT is an ancestor of TIP in R's checkout on M.
An unknown COMMIT (made on the host, never here) is not."
  (condition-case nil
      (progn (monk--git-in (monk-machine-path m (oref r checkout)) "merge-base" "--is-ancestor" commit tip) t)
    (monk-exec-error nil)))

(cl-defmethod monk-resource-network-hosts ((r monk-git-push-resource))
  "The destination host, on the ssh port."
  (delete-dups (append (cl-call-next-method)
                       (delq nil (list (monk-url-endpoint (oref r destination)))))))

(cl-defmethod monk-resource-available-p ((r monk-git-push-resource) (m monk-machine))
  "Nil when R can run on M: git exists and the :reachable host answers."
  (or (monk-program-available-p m vc-git-program)
      (and (oref r reachable)
           (not (monk-host-reachable-p (oref r reachable)))
           (format "%s is not reachable" (oref r reachable)))))

(cl-defmethod monk-check ((r monk-git-push-resource) (m monk-machine))
  (monk-git-push--changes r m nil))

;; One ssh asks the host; the local git calls are cheap.  So the pushes
;; to one host ask together, as the syncs do.

(cl-defmethod monk-check-prepare-p ((_r monk-git-push-resource))
  t)

(cl-defmethod monk-check-prepare ((r monk-git-push-resource) (m monk-machine))
  "The inspection of R's destination, unless R cannot run on M."
  (and (not (monk-resource-available-p r m))
       (monk-git-push--inspect-command r)))

(cl-defmethod monk-check-finish ((r monk-git-push-resource) (m monk-machine) exec)
  (monk-git-push--changes r m exec))

(defun monk-git-push--changes (r m exec)
  "Return the changes of R on M.
EXEC is the inspection's result, or nil to ask the host now."
  (pcase-let* ((`(,tip ,_branch ,remote-branch) (monk-git-push--local r m))
               (`(,host . ,path) (monk-git-push--destination r))
               (state (monk-git-push--remote-state r m exec))
               (changes nil))
    (cond
     ((plist-get state :exists)
      (signal 'monk-resource-error
              (list (format "%s: %s on %s exists and is not a git checkout" (oref r name) path host))))
     ((plist-get state :absent)
      (list :create (list host path)))
     (t
      (let ((head (plist-get state :head)))
        (unless (equal head tip)
          (setq changes (plist-put changes :push (list (or head "unborn") tip)))
          (when (and head (not (monk-git-push--ancestor-p r m head tip)))
            (setq changes (plist-put changes :diverged head))))
        (unless (equal (plist-get state :branch) remote-branch)
          (setq changes (plist-put changes :checkout (list (plist-get state :branch) remote-branch))))
        (when (and changes (plist-get state :dirty))
          (setq changes (plist-put changes :dirty (plist-get state :dirty))))
        changes)))))

(defun monk-git-push--run (r m host path &rest args)
  "Run git ARGS in the local checkout of R on M, with ssh set up for HOST.
Signal on failure; PATH names the destination in the message."
  ;; the environment, not `core.sshCommand': a GIT_SSH_COMMAND already in
  ;; the environment wins over the config, and the push must use this
  ;; transport whatever the shell around the agent set
  (let ((exec (let ((process-environment
                     (cons (concat "GIT_SSH_COMMAND=" (monk-rsync-transport-string (monk-git-push--transport r)))
                           process-environment)))
                (apply #'monk-exec m vc-git-program
                       "-C" (monk-machine-expand m (oref r checkout))
                       (append args (and (oref r timeout) (list :timeout (oref r timeout))))))))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (format "%s:%s: %s" host path (string-trim (monk-exec-output exec))))))
    exec))

(defun monk-git-push--remote (r m host command)
  "Run shell COMMAND on HOST for R from M; signal on failure."
  (let* ((transport (monk-git-push--transport r))
         (exec (apply #'monk-exec m (car transport) (append (cdr transport) (list host command)))))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (format "%s: %s" host (string-trim (monk-exec-output exec))))))
    exec))

(cl-defmethod monk-repair ((r monk-git-push-resource) (m monk-machine) changes)
  (pcase-let* ((`(,tip ,branch ,remote-branch) (monk-git-push--local r m))
               (`(,host . ,path) (monk-git-push--destination r))
               (quoted (shell-quote-argument path))
               (notes nil))
    (when (plist-get changes :dirty)
      (signal 'monk-deferred-error
              (list (format "%d uncommitted on %s (%s); not pushed"
                            (length (plist-get changes :dirty)) host
                            (truncate-string-to-width (string-join (plist-get changes :dirty) ", ") 60 nil nil "…")))))
    (when (plist-get changes :diverged)
      (signal 'monk-deferred-error
              (list (format "%s is at %s, not in this history; not pushed"
                            host (substring (plist-get changes :diverged) 0 8)))))
    (when (plist-get changes :create)
      ;; updateInstead: a push to the checked-out branch moves the tree
      (monk-git-push--remote r m host
                             (format "mkdir -p %s && git -C %s init -q -b %s && git -C %s config receive.denyCurrentBranch updateInstead"
                                     quoted quoted (shell-quote-argument remote-branch) quoted))
      (push (format "created %s:%s" host path) notes))
    ;; a branch switch pushes too: the branch the host must check out
    ;; exists there only once something was pushed to it
    (when (or (plist-get changes :create) (plist-get changes :push) (plist-get changes :checkout))
      ;; a repository that was there before this resource (a clone the
      ;; host made itself) refuses a push to its checked-out branch
      ;; until it has updateInstead too
      (unless (plist-get changes :create)
        (monk-git-push--remote r m host (format "git -C %s config receive.denyCurrentBranch updateInstead" quoted)))
      (monk-git-push--run r m host path "push" "--quiet" (concat host ":" path)
                          (format "%s:refs/heads/%s" branch remote-branch))
      (push (format "pushed %s" (monk--git-describe-commit-in (monk-machine-path m (oref r checkout)) tip)) notes))
    (when (plist-get changes :checkout)
      (monk-git-push--remote r m host (format "git -C %s checkout -q %s" quoted (shell-quote-argument remote-branch)))
      (push (format "%s checked out %s" host remote-branch) notes))
    (string-join (nreverse notes) ", ")))

(cl-defmethod monk-resource-paths ((r monk-git-push-resource))
  "The local checkout's .git: a commit here is drift for the push."
  (list (concat (file-name-as-directory (oref r checkout)) ".git")))

(monk-define-resource monk-git-push monk-git-push-resource
  "Ensure the checkout at DESTINATION is at the tip of CHECKOUT's branch."
  ((name :type string :doc "Identifies the push.")
   (checkout :type path :doc "The local checkout pushed from.")
   (destination :type string :doc "host:path on the receiving host."))
  ((branch :type string :doc "The local branch pushed; the current one unless given.")
   (remote-branch :type string :doc "The branch the host keeps checked out; the local name unless given.")
   (reachable :type string :doc "Host to probe on the ssh port first; unreachable means skipped.")
   (transport :type any :doc "The ssh command, a string or a list of words; `monk-rsync-default-transport' unless given.")
   (timeout :type integer :doc "Seconds the push may take; `monk-exec-timeout' unless given.")
   (project :type string :doc "The project this push belongs to, when a project map made it.")))

(monk-note-load 'monk-sync)
(provide 'monk-sync)
;;; monk-sync.el ends here
