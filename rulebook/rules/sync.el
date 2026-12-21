;;; sync.el --- Rule: files and checkouts pushed to hosts that have no checkout  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; A machine that cannot hold your dotfiles checkout (a work box, a
;; host where the repository must not go) gets copies instead: a set
;; of rsyncs from this machine, each a `monk-rsync' resource, so a run
;; says what changed instead of copying everything every time, and a
;; destination that does not answer is `skipped' with the reason.
;; Local symlinks the copies depend on come first, and an rsync that
;; copies a link, or a directory holding one, `:require's it, so the
;; link is fixed before it is copied.
;;
;; A destination can be more than a copy target.  When it is a machine
;; of the inventory and `monastery-sync-enroll-guard' is true for it,
;; this machine also keeps it enrolled: it pushes the monastery and
;; every project checkout the machine has (`monk-git-push', from this
;; machine's checkout of the same project), then, when no agent runs
;; there, starts one over ssh with the system Emacs: the destination's
;; own agent then converges the user policy for itself, with the
;; checkouts it received.  For a host that has no route to the forges
;; and no key: it never pulls, it is pushed to.
;;
;; Data: `monastery-sync-destinations' names the hosts;
;; `monastery-sync-directories' and `monastery-sync-links' the local
;; directories and links; `monastery-sync-transfers' the rsyncs, with
;; the destination's home as the implied prefix; `monastery-sync-pushes'
;; extra checkouts to push; `monastery-sync-source' is a checkout with
;; host-specific files, the links' targets.
;;
;; `rulebook-policy/sync-for' compiles the sync to one destination,
;; `rulebook-policy/sync-to' to several; `rulebook-policy/agent-for' is
;; the user policy and then the sync, as one graph.  `rulebook-agent'
;; is the batch entry that loops with both: the user policy for this
;; machine, then the sync to the destinations named on the command
;; line, in $RULEBOOK_SYNC_DEST (comma-separated), or
;; `monastery-sync-default'.

;;; Code:

(require 'rulebook)
(require 'monk-sync)
(require 'monk-dev)

(defvar monastery-sync-source nil
  "A checkout with host-specific files, the targets of `monastery-sync-links'.
Nil when there are no such links.")

(defvar monastery-sync-destinations nil
  "Named rsync destinations: (NAME . HOST), HOST as ~/.ssh/config knows it.
A HOST that is also a machine of the inventory, by name, can be
enrolled; see `monastery-sync-enroll-guard'.")

(defvar monastery-sync-default nil
  "Which of `monastery-sync-destinations' a bare call syncs to.
A name, or a list of names.")

(defvar monastery-sync-directories nil
  "Local directories the links go into: (NAME . MODE), NAME under `~/'.")

(defvar monastery-sync-links nil
  "Local symlinks the copies depend on: (DEST SRC . PLIST).
DEST is under `~/', SRC under `monastery-sync-source'.  PLIST as
`monk-symlink' takes it; every link is skipped where the source
checkout is absent, so none dangles.  A link inside one of
`monastery-sync-directories' needs a `:require' of that directory.")

(defvar monastery-sync-transfers nil
  "The rsyncs: (NAME SOURCES DEST . PLIST).
SOURCES are local paths, `~/' allowed; DEST is relative to the
destination's home (\"\" for the home itself).  PLIST as `monk-rsync'
takes it: :recursive, :follow-links, :perms, :archive, :delete,
:excludes.  Every transfer gets :reachable HOST, and `:require' of
every link among its sources or under one of them.")

(defvar monastery-sync-pushes nil
  "Checkouts pushed to every destination besides the projects.
Entries are (NAME CHECKOUT DEST . PLIST).
CHECKOUT is a local checkout, DEST its path on the destination
relative to the home.  PLIST as `monk-git-push' takes it: :branch,
:remote-branch.")

(defvar monastery-sync-transport-arguments nil
  "Arguments added to `monk-rsync-default-transport' for every transfer.
For instance (\"-v\"), so a transfer that hangs leaves a trace of
the stage it stalled at.")

(defvar monastery-sync-enroll-guard nil
  "A CELL guard over a destination's inventory machine: enrolled where true.
Enrolled means the destination received the monastery and its project
checkouts by push and runs its own agent, started over ssh when it is
not running.  Nil, the default, enrolls nothing.  For instance
\\=(class pushed), with `pushed: true' on those hosts in the inventory,
and `monastery-dev-pull-guard' set to (not (class pushed)).")

(defvar monastery-sync-pusher-guard nil
  "A CELL guard over this machine: the sync runs from here where true.
`rulebook-agent' on a machine where it is false runs the local policy
alone, as `rulebook-local-agent' does, and says so: a home machine
that has no route to the destinations would otherwise probe them and
skip every transfer each hour.  Nil, the default, syncs from
everywhere.  For instance \=(class development).")

(defvar monastery-sync-push-seconds 3600
  "How long one push to a destination may take.
The first push of a history the size of Emacs's is the case; a later
one moves a few commits.")

(defvar monastery-sync-monastery-path ".config/monk/monastery"
  "Where an enrolled destination keeps its copy of the monastery.
Relative to its home.
The rulebook's default location, so the agent there needs no setting
to find it.")

(defvar monk-watch-mode)
(declare-function monk-watch-start "monk-watch" (machines policy &rest options))
(declare-function monk-agent-main "monk-agent" (&optional policy))

(defconst rulebook-sync-destination-environment-variable "RULEBOOK_SYNC_DEST"
  "The environment variable that names the destinations for `rulebook-agent'.
Several are comma-separated.")

(defconst rulebook-sync-project-monk "monk"
  "The project name of Monk itself in `monastery-projects'.
An enrolled destination must have a checkout line of it: the agent
there runs from that checkout.")

(defconst rulebook-sync-agent-service "monk-agent"
  "The systemd user service the enrollment checks for on a destination.")

(defconst rulebook-sync-enroll-batch-function "rulebook-enroll-batch"
  "The batch entry the bootstrap runs on a destination.")

;;;; Destinations

(defun rulebook-sync-destinations (&optional names)
  "Return ((NAME . HOST)...) for NAMES, default `monastery-sync-default'.
NAMES is a name, a list of names, or nil.  A name not in
`monastery-sync-destinations' is taken as a bare host."
  (let ((names (ensure-list (or names monastery-sync-default))))
    (unless names
      (user-error "Rulebook: no sync destination named, and no default"))
    (mapcar (lambda (name)
              (cons name (or (cdr (assoc name monastery-sync-destinations)) name)))
            names)))

(defun rulebook-sync-host (&optional name)
  "Return the host for destination NAME.
Default the first of `monastery-sync-default'."
  (cdr (car (rulebook-sync-destinations name))))

(defun rulebook-sync-machine (host)
  "Return the inventory machine named HOST, or nil when it is only a host.
Its classes are those the inventory alone gives (groups, variables)
when no facts were gathered for it here: this machine compiles the
destination's checkout lines without connecting to it."
  (let ((machine (and (boundp 'monk-inventory)
                      (seq-find (lambda (m) (equal (oref m name) host)) (symbol-value 'monk-inventory)))))
    (when (and machine (null (oref machine classes)))
      (oset machine classes (monk-hard-classes machine)))
    machine))

(defun rulebook-sync-pusher-p (machine)
  "Return non-nil when MACHINE is one the sync runs from.
True without `monastery-sync-pusher-guard'.  The classes the
inventory alone gives decide when no facts were gathered yet."
  (or (null monastery-sync-pusher-guard)
      (progn
        (when (null (oref machine classes))
          (oset machine classes (monk-hard-classes machine)))
        (and (monk-cell-eval machine (monk-cell-guard monastery-sync-pusher-guard)) t))))

(defun rulebook-sync-enroll-guard-p (machine)
  "Return non-nil when `monastery-sync-enroll-guard' holds for MACHINE."
  (and monastery-sync-enroll-guard
       (monk-cell-eval machine (monk-cell-guard monastery-sync-enroll-guard))
       t))

(defun rulebook-sync-enrolled-p (host)
  "Return the inventory machine of HOST when this machine keeps it enrolled."
  (let ((machine (rulebook-sync-machine host)))
    (and machine (rulebook-sync-enroll-guard-p machine) machine)))

(defun rulebook-sync-source-p (machine)
  "Return non-nil when `monastery-sync-source' exists on MACHINE."
  (and monastery-sync-source
       (file-directory-p (monk-machine-path machine monastery-sync-source))))

(defun rulebook-sync-links-among (sources)
  "Return the links of `monastery-sync-links' that SOURCES copy.
As resource names.
A link is copied when it is one of SOURCES or lies under one of them."
  (seq-filter (lambda (link)
                (seq-some (lambda (source)
                            (or (equal source link)
                                (string-prefix-p (file-name-as-directory source) link)))
                          sources))
              (mapcar (lambda (entry) (concat "~/" (car entry))) monastery-sync-links)))

(defun rulebook-sync-name (name label)
  "Return the resource name for NAME at destination LABEL."
  (format "%s → %s" name label))

;;;; The resources

(defun rulebook-sync--local-resources ()
  "Add the local directories and links the copies depend on, once per compile."
  (pcase-dolist (`(,dir . ,mode) monastery-sync-directories)
    (unless (seq-find (lambda (r) (equal (oref r name) (concat "~/" dir))) monk--compile-resources)
      (monk-directory (concat "~/" dir) :mode mode)))
  (pcase-dolist (`(,dest ,src . ,plist) monastery-sync-links)
    (unless (seq-find (lambda (r) (equal (oref r name) (concat "~/" dest))) monk--compile-resources)
      (apply #'monk-symlink (concat "~/" dest) (concat monastery-sync-source "/" src)
             :only-if #'rulebook-sync-source-p plist))))

(defun rulebook-sync--transfers (host label)
  "Add the rsyncs to HOST, named for LABEL."
  (let ((transport (append monk-rsync-default-transport monastery-sync-transport-arguments)))
    (pcase-dolist (`(,name ,sources ,dest . ,plist) monastery-sync-transfers)
      (apply #'monk-rsync (rulebook-sync-name name label) sources (concat host ":" dest)
             :reachable host :require (rulebook-sync-links-among sources)
             :transport transport plist))))

(defun rulebook-sync--pushes (m host label)
  "Add the pushes to HOST from M, named for LABEL.
The explicit ones of `monastery-sync-pushes', and for an enrolled
destination the monastery and every project checkout it has.  Return
the names of the pushes the agent there cannot start without: the
monastery and Monk itself.  The rest arrive in their own time; the
agent on the destination skips a checkout that is not there yet."
  (let ((essential nil))
    (pcase-dolist (`(,name ,checkout ,dest . ,plist) monastery-sync-pushes)
      (apply #'monk-git-push (rulebook-sync-name name label) checkout (concat host ":" dest)
             :reachable host :timeout monastery-sync-push-seconds :tags '(sync push) plist))
    (let ((machine (rulebook-sync-enrolled-p host)))
      (when machine
        (let ((monastery (rulebook-sync-name "monastery" label)))
          (monk-git-push monastery (directory-file-name (rulebook-monastery-directory))
                         (concat host ":" monastery-sync-monastery-path)
                         :reachable host :timeout monastery-sync-push-seconds :tags '(sync push enroll))
          (push monastery essential))
        (dolist (r (monk-dev-push-resources monastery-projects m machine host
                     :reachable host :timeout monastery-sync-push-seconds))
          (when (equal (oref r project) rulebook-sync-project-monk)
            (push (oref r name) essential)))))
    (nreverse essential)))

(defun rulebook-sync-bootstrap-script (monk-path machine)
  "Return the shell MACHINE, an enrolled destination, runs once for its agent.
MONK-PATH is its Monk checkout, `~/' allowed.  The system Emacs runs
`rulebook-enroll-batch' from that checkout with the pushed monastery,
and with the state directory `monastery-state-directory' names for
MACHINE when it names one; the units it installs name the same Emacs,
the same paths and the same environment."
  ;; a `~/' path becomes "$HOME/..." for the remote shell to expand; an
  ;; absolute one is quoted as it is
  (let ((monk (if (string-prefix-p "~/" monk-path)
                  (concat "\"$HOME/" (substring monk-path 2) "\"")
                (shell-quote-argument monk-path)))
        (state (rulebook-state-directory-for machine)))
    (format "set -e
export MONASTERY=\"$HOME/%s\"
%sMONK=%s
EMACS=$(command -v emacs) || { echo 'no emacs on PATH' >&2; exit 2; }
\"$EMACS\" --batch --no-site-file -L \"$MONK/lisp\" -L \"$MONK/rulebook\" -l rulebook -f %s
"
            monastery-sync-monastery-path
            (if state (format "export %s=%s\n" monk-home-environment-variable (shell-quote-argument state)) "")
            monk rulebook-sync-enroll-batch-function)))

(defun rulebook-sync--enroll (host label pushes)
  "Add the enrollment command for HOST, named for LABEL, after PUSHES.
Skipped while the agent service is active there; off the network it
is offline, not failed."
  (let* ((machine (rulebook-sync-enrolled-p host))
         (monk-path (and machine (rulebook-project-path machine rulebook-sync-project-monk))))
    (when machine
      (unless monk-path
        (signal 'monk-policy-error
                (list (format "sync: %s is enrolled but has no checkout line of project %s"
                              host rulebook-sync-project-monk))))
      (let ((ssh (append (monk-rsync-transport-words monk-rsync-default-transport) (list host))))
        (monk-command (rulebook-sync-name "agent" label) (car ssh)
                      :args (append (cdr ssh) (list (rulebook-sync-bootstrap-script monk-path machine)))
                      :unless (append ssh (list (format "systemctl --user is-active --quiet %s" rulebook-sync-agent-service)))
                      :network host
                      :require pushes
                      :tags '(sync enroll))))))

(defun rulebook-sync-resources (m host label)
  "Add everything the sync to HOST needs, named for LABEL, from M."
  (rulebook-sync--local-resources)
  (rulebook-sync--transfers host label)
  (rulebook-sync--enroll host label (rulebook-sync--pushes m host label)))

;;;; Policies

(defun rulebook-policy/sync-to (destinations)
  "Return a policy function that syncs to DESTINATIONS, ((NAME . HOST)...)."
  (lambda (m)
    (pcase-dolist (`(,label . ,host) destinations)
      (rulebook-sync-resources m host label))))

(defun rulebook-policy/sync-for (host &optional label)
  "Return a policy function that syncs to HOST, its resources named for LABEL.
LABEL defaults to the destination name HOST has, else HOST."
  (rulebook-policy/sync-to
   (list (cons (or label (car (rassoc host monastery-sync-destinations)) host) host))))

(defun rulebook-policy/sync (m)
  "The sync policy for the default destinations.  M is the local machine."
  (funcall (rulebook-policy/sync-to (rulebook-sync-destinations)) m))

(defun rulebook-policy/agent-for (destinations)
  "Return the full agent policy: the user policy, then the sync to DESTINATIONS.
The sync resources require the local links, so a link fixed by the
first part is copied by the second in the same run."
  (let ((sync (rulebook-policy/sync-to destinations)))
    (lambda (m)
      (rulebook-policy/user m)
      (funcall sync m))))

(defun rulebook-policy/agent (m)
  "Local policy plus sync to the default destinations, for M."
  (funcall (rulebook-policy/agent-for (rulebook-sync-destinations)) m))

(defun rule-sync (m)
  "On an enrolled machine, its own agent units; elsewhere nothing.
The sync itself is its own policy, around the user policy
\(`rulebook-policy/agent-for'); the rule is in the list so the sync
commands and entries load with the monastery.

A machine `monastery-sync-enroll-guard' holds for got its agent from
the bootstrap the pushing machine ran, and that runs again only when
no agent answers.  So the agent on M keeps the units itself: the
resources of `rulebook-policy/local-agent' for the Emacs that runs
it, first in the run.  A changed unit text, or a unit file another
machine wrote into a shared home, is written, loaded and restarted
into from inside the run, and the new agent converges the rest."
  (when (rulebook-sync-enroll-guard-p m)
    (rulebook-local-agent-resources m :order 'first :tags '(sync enroll))))

;;;; Commands

;;;###autoload
(defun rulebook-sync-plan (&optional name)
  "Plan the sync to destination NAME, default `monastery-sync-default'.
Opens *monk*; `a' there applies."
  (interactive (list (completing-read "Destination: " (mapcar #'car monastery-sync-destinations)
                                      nil nil nil nil (car (ensure-list monastery-sync-default)))))
  (require 'monk-ui)
  (monk-run-report (monk-plan (monk-local-machine) (rulebook-policy/sync-to (rulebook-sync-destinations name)))))

;;;###autoload
(defun rulebook-sync-watch (&optional name)
  "Watch the synced files and push changes to destination NAME in autopilot."
  (interactive)
  (require 'monk-watch)
  (let ((monk-watch-mode 'autopilot))
    (monk-watch-start (list (monk-local-machine)) (rulebook-policy/sync-to (rulebook-sync-destinations name)))))

;;;; Batch entries

(defun rulebook-sync--agent-destinations ()
  "Return ((NAME . HOST)...) for the agent.
From argv, else the environment, else the default."
  (let ((names (or (and command-line-args-left (list (pop command-line-args-left)))
                   (let ((env (getenv rulebook-sync-destination-environment-variable)))
                     (and env (not (string-empty-p env)) (split-string env "," t)))
                   nil)))
    (rulebook-sync-destinations (and names (mapcan (lambda (n) (split-string n "," t)) names)))))

(defun rulebook-agent ()
  "Batch entry point: loop forever with the local policy and the sync.
The destinations are the first command-line argument, else
$RULEBOOK_SYNC_DEST, else `monastery-sync-default'; several are
comma-separated.  On a machine `monastery-sync-pusher-guard' rules
out, the local policy alone."
  (rulebook-agent-prepare)
  (if (not (rulebook-sync-pusher-p (rulebook-self)))
      (progn
        (message "rulebook: local policy only, this machine does not sync (monastery-sync-pusher-guard); C-c stops")
        (monk-agent-main #'rulebook-policy/user))
    (let ((destinations (rulebook-sync--agent-destinations)))
      (message "rulebook: local policy, then sync to %s; C-c stops"
               (mapconcat (lambda (d) (format "%s (%s)" (car d) (cdr d))) destinations ", "))
      (monk-agent-main (rulebook-policy/agent-for destinations)))))

(defun rulebook-sync-agent ()
  "Batch entry point: loop forever syncing to the destinations, nothing else.
Destinations as for `rulebook-agent'."
  (rulebook-agent-prepare)
  (let ((destinations (rulebook-sync--agent-destinations)))
    (message "rulebook: sync to %s; C-c stops"
             (mapconcat (lambda (d) (format "%s (%s)" (car d) (cdr d))) destinations ", "))
    (monk-agent-main (rulebook-policy/sync-to destinations))))

(provide 'rule-sync)
;;; sync.el ends here
