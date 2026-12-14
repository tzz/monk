;;; sync.el --- Rule: files pushed by rsync to hosts that have no checkout  -*- lexical-binding: t; -*-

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
;; Data: `monastery-sync-destinations' names the hosts;
;; `monastery-sync-directories' and `monastery-sync-links' the local
;; directories and links; `monastery-sync-transfers' the rsyncs, with
;; the destination's home as the implied prefix.  `monastery-sync-source'
;; is a checkout with host-specific files, the links' targets.
;;
;; `rulebook-policy/sync-for' compiles the sync to one host;
;; `rulebook-policy/agent-for' is the user policy and then the sync, as
;; one graph.  `rulebook-agent' is the batch entry that loops with
;; both: the user policy for this machine, then the sync to the
;; destination named on the command line, in $RULEBOOK_SYNC_DEST, or
;; `monastery-sync-default'.

;;; Code:

(require 'rulebook)
(require 'monk-sync)

(defvar monastery-sync-source nil
  "A checkout with host-specific files, the targets of `monastery-sync-links'.
Nil when there are no such links.")

(defvar monastery-sync-destinations nil
  "Named rsync destinations: (NAME . HOST), HOST as ~/.ssh/config knows it.")

(defvar monastery-sync-default nil
  "Which of `monastery-sync-destinations' a bare call syncs to.")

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

(defvar monastery-sync-transport-arguments nil
  "Arguments added to `monk-rsync-default-transport' for every transfer.
For instance (\"-v\"), so a transfer that hangs leaves a trace of
the stage it stalled at.")

(defvar monk-watch-mode)
(declare-function monk-watch-start "monk-watch" (machines policy &rest options))
(declare-function monk-agent-main "monk-agent" (&optional policy))

(defconst rulebook-sync-destination-environment-variable "RULEBOOK_SYNC_DEST"
  "The environment variable that names the destination for `rulebook-agent'.")

(defun rulebook-sync-host (&optional name)
  "Return the host for destination NAME, default `monastery-sync-default'.
A bare host name works too."
  (let ((name (or name monastery-sync-default)))
    (or (cdr (assoc name monastery-sync-destinations))
        name
        (user-error "Rulebook: no sync destination named, and no default"))))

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

(defun rulebook-policy/sync-for (host)
  "Return a policy function that syncs to HOST."
  (lambda (_m)
    (let ((transport (append monk-rsync-default-transport monastery-sync-transport-arguments)))
      (pcase-dolist (`(,dir . ,mode) monastery-sync-directories)
        (monk-directory (concat "~/" dir) :mode mode))
      (pcase-dolist (`(,dest ,src . ,plist) monastery-sync-links)
        (apply #'monk-symlink (concat "~/" dest) (concat monastery-sync-source "/" src)
               :only-if #'rulebook-sync-source-p plist))
      (pcase-dolist (`(,name ,sources ,dest . ,plist) monastery-sync-transfers)
        (apply #'monk-rsync name sources (concat host ":" dest)
               :reachable host :require (rulebook-sync-links-among sources)
               :transport transport plist)))))

(defun rulebook-policy/sync (m)
  "The sync policy for the default destination.  M is the local machine."
  (funcall (rulebook-policy/sync-for (rulebook-sync-host)) m))

(defun rulebook-policy/agent-for (host)
  "Return the full agent policy: `rulebook-policy/user', then the sync to HOST.
The sync resources require the local links, so a link fixed by the
first part is copied by the second in the same run."
  (let ((sync (rulebook-policy/sync-for host)))
    (lambda (m)
      (rulebook-policy/user m)
      (funcall sync m))))

(defun rulebook-policy/agent (m)
  "Local policy plus sync to the default destination, for M."
  (funcall (rulebook-policy/agent-for (rulebook-sync-host)) m))

(defun rule-sync (_m)
  "Nothing in the user policy itself: the sync is its own policy, around it.
The rule exists so the sync commands and entries load with the monastery."
  nil)

;;;###autoload
(defun rulebook-sync-plan (&optional name)
  "Plan the sync to destination NAME, default `monastery-sync-default'.
Opens *monk*; `a' there applies."
  (interactive (list (completing-read "Destination: " (mapcar #'car monastery-sync-destinations)
                                      nil nil nil nil monastery-sync-default)))
  (require 'monk-ui)
  (monk-run-report (monk-plan (monk-local-machine) (rulebook-policy/sync-for (rulebook-sync-host name)))))

;;;###autoload
(defun rulebook-sync-watch (&optional name)
  "Watch the synced files and push changes to destination NAME in autopilot."
  (interactive)
  (require 'monk-watch)
  (let ((monk-watch-mode 'autopilot))
    (monk-watch-start (list (monk-local-machine)) (rulebook-policy/sync-for (rulebook-sync-host name)))))

(defun rulebook-sync--agent-destination ()
  "Return (NAME . HOST) for the agent.
From argv, else the environment, else the default."
  (let ((name (or (pop command-line-args-left)
                  (getenv rulebook-sync-destination-environment-variable)
                  monastery-sync-default)))
    (cons name (rulebook-sync-host name))))

(defun rulebook-agent ()
  "Batch entry point: loop forever with the local policy and the sync.
The destination is the first command-line argument, else
$RULEBOOK_SYNC_DEST, else `monastery-sync-default'."
  (rulebook-agent-prepare)
  (pcase-let ((`(,name . ,host) (rulebook-sync--agent-destination)))
    (message "rulebook: local policy, then sync to %s (%s); C-c stops" name host)
    (monk-agent-main (rulebook-policy/agent-for host))))

(defun rulebook-sync-agent ()
  "Batch entry point: loop forever syncing to a destination, nothing else.
Destination as for `rulebook-agent'."
  (rulebook-agent-prepare)
  (pcase-let ((`(,name . ,host) (rulebook-sync--agent-destination)))
    (message "rulebook: sync to %s (%s); C-c stops" name host)
    (monk-agent-main (rulebook-policy/sync-for host))))

(provide 'rule-sync)
;;; sync.el ends here
