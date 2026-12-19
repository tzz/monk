;;; monk-updates.el --- What the package managers could upgrade  -*- lexical-binding: t; -*-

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

;; A policy names the packages a machine must have; the package
;; managers also know about updates nobody asked for.  Monk does not
;; apply those on its own.  Once per run, after the policy acted, this
;; library asks every manager a package resource drove in that run
;; what it could upgrade, asks Emacs the same about its packages, and
;; leaves the answer on the run.  The summary line counts it, the
;; agent shows the count on its watching line, `p' on the agent's
;; terminal lists it, and `P' upgrades it there, with the terminal
;; attached so a password prompt or a question can be answered.
;;
;; Sources are functions of a machine, a run, and its nodes, returning
;; `monk-update-group's.  The package manager source reuses the
;; resources of the run: their class-init refreshed the index (brew
;; update, apt-get update) moments earlier, so `brew outdated' and the
;; apt simulation are cheap and current.  The Emacs source runs a child
;; `emacs --batch' on the machine, because package state lives there,
;; and reads one marked line back.

;;; Code:

(require 'monk)
(require 'monk-package)

(defcustom monk-updates-exclude nil
  "Regexps; a package whose name matches one is never reported or upgraded.
For packages another mechanism owns: a formula the policy builds from
source, for example, which a `brew upgrade' would build again under the
agent."
  :type '(repeat regexp)
  :group 'monk)

(defcustom monk-updates-emacs t
  "When non-nil, ask Emacs on each machine about its package updates.
The question goes to a child `monk-updates-emacs-program' in batch,
with `monk-updates-emacs-setup-file' loaded first.  Packages from the
archives are compared with the archive contents after a refresh; a
package installed from version control is fetched and counts the
commits it is behind its upstream."
  :type 'boolean
  :group 'monk)

(defcustom monk-updates-emacs-timeout 120
  "Seconds the child Emacs may take to list the pending packages.
It refreshes the archives first; one that does not answer held a
run for five minutes before this bound, and the answer is the same
an hour later."
  :type 'natnum
  :group 'monk)

(defcustom monk-updates-emacs-program "emacs"
  "The Emacs that answers about packages on a machine, found on its PATH."
  :type 'string
  :group 'monk)

(defcustom monk-updates-emacsclient-program "emacsclient"
  "The emacsclient that reaches the user's Emacs session on a machine.
An upgrade of Emacs packages runs in that session when one answers,
because that is where the review of incoming code lives:
`package-review' with `package-review-policy', whatever advises it,
and `use-package-vc' for packages from version control.  A child Emacs
in batch has none of that, so without a session it upgrades only the
packages the review policy does not cover."
  :type 'string
  :group 'monk)

(defcustom monk-updates-emacsclient-arguments nil
  "Arguments before `--eval' when `monk-updates-emacsclient-program' runs.
For a server under another name: (\"--socket-name\" \"NAME\")."
  :type '(repeat string)
  :group 'monk)

(defcustom monk-updates-emacs-setup-file nil
  "A file the child Emacs loads before it reads the package state, or nil.
The child runs in batch with no init file, so it knows only the
default archives and `package-user-dir'.  Point this at the file that
sets `package-archives', `package-archive-priorities', and
`package-user-dir' for the user: an early-init file does.  The path is
as the machine sees it; `~' expands there."
  :type '(choice (const nil) file)
  :group 'monk)

(defcustom monk-updates-sources
  '(monk-updates-from-package-managers monk-updates-from-emacs)
  "Functions that find pending updates on a machine.
Each takes the machine, the run, and the run's nodes, and returns a
list of `monk-update-group'.  A function that signals is logged and
skipped; the others still answer."
  :type '(repeat function)
  :group 'monk)

(defconst monk-updates-emacs-marker "MONK-UPDATES"
  "The word that starts the line the child Emacs prints its answer on.
Monk merges the child's output streams, and package.el talks on
standard error, so the answer is found by this marker, not by position.")

(defconst monk-updates-emacs-archive-label "emacs"
  "Group label for Emacs packages installed from an archive.")

(defconst monk-updates-emacs-vc-label "emacs vc"
  "Group label for Emacs packages installed from version control.")

(defconst monk-updates-ran-statuses
  (list monk-status-kept monk-status-repaired monk-status-partial
        monk-status-failed monk-status-would-repair)
  "Result statuses that mean a resource's check ran against the machine.
A package resource in one of these refreshed its manager's index in
the class-init, so the manager's answer about updates is current.")

(cl-defstruct (monk-update-group (:constructor monk-update-group-create)
                                 (:copier nil))
  "Pending updates of one manager on one machine."
  machine     ; the `monk-machine'
  label       ; "brew", "brew cask", "apt", "emacs", "emacs vc"
  entries     ; list of (NAME . DETAIL); DETAIL is a string or nil
  upgrader    ; function of the machine and a name list; returns the shell command that upgrades them there
  (key nil)     ; `monk-updates--manager-key' of the manager; nil for the Emacs groups
  (managed nil)) ; the names among the entries that a package set of the policy holds

(defun monk-update-group-names (group)
  "Return the package names of GROUP."
  (mapcar #'car (monk-update-group-entries group)))

(defun monk-updates-count (groups)
  "Return how many updates GROUPS hold in all."
  (apply #'+ 0 (mapcar (lambda (g) (length (monk-update-group-entries g))) groups)))

(defun monk-updates-managed-count (groups)
  "Return how many updates of GROUPS are for packages the policy holds."
  (apply #'+ 0 (mapcar (lambda (g) (length (monk-update-group-managed g))) groups)))

(defun monk-updates-excluded-p (name)
  "Return non-nil when NAME matches one of `monk-updates-exclude'."
  (seq-some (lambda (regexp) (string-match-p regexp name)) monk-updates-exclude))

(defun monk-updates-filter (entries &optional held)
  "Return ENTRIES without the HELD names and the `monk-updates-exclude' matches."
  (seq-remove (lambda (entry)
                (or (member (car entry) held)
                    (monk-updates-excluded-p (car entry))))
              entries))

;;;; Collecting, once per run

(defcustom monk-updates-interval 86400
  "Seconds between two looks for pending updates by one process.
A look asks every package manager the run drove and a child Emacs
about its archives: 13 to 16 s after the resources of a laptop run,
five minutes when a forge limps.  Within the interval a full run
reuses the last answer, so the `p' list and the status file stay
filled.  A run that repaired a package resource looks again at once,
and so does the converge after an upgrade (`monk-updates-forget'):
both changed the answer.  Zero looks on every full run."
  :type 'natnum
  :group 'monk)

(defvar monk-updates--last nil
  "(TIME . GROUPS) of the last look by this process; see `monk-updates-interval'.")

(defun monk-updates-forget ()
  "Make the next full run look for pending updates whatever the interval."
  (setq monk-updates--last nil))

;; The agent reloads this file in place when it changes.  The groups
;; of the last look are instances of the struct above; after a reload
;; that added a slot, writing it to an old instance is an out-of-range
;; error.  So a load of this file drops the look and the next full run
;; builds new groups.
(monk-updates-forget)

(defun monk-updates-pending-p (machine name)
  "Return non-nil when the last look found NAME pending on MACHINE.
`unknown' before any look in this process: the caller asks the
manager itself then."
  (if (null monk-updates--last)
      'unknown
    (seq-some (lambda (group)
                (and (equal (oref (monk-update-group-machine group) name) (oref machine name))
                     (assoc name (monk-update-group-entries group))
                     t))
              (cdr monk-updates--last))))

(defun monk-updates--package-repaired-p (nodes)
  "Return non-nil when a package resource among NODES repaired this run."
  (seq-some (lambda (node)
              (let ((result (monk-node-result node)))
                (and result
                     (cl-typep (monk-node-resource node) 'monk-package-resource)
                     (memq (monk-result-status result) (list monk-status-repaired monk-status-partial)))))
            nodes))

(defun monk-updates--look (run nodes)
  "Ask every source about every reachable machine of RUN; return the groups.
NODES are the run's nodes."
  (let ((groups nil))
    (dolist (m (monk-run-machines run))
      (unless (assoc (oref m name) (monk-run-unreachable run))
        (dolist (source monk-updates-sources)
          (condition-case err
              (setq groups (append groups (funcall source m run nodes)))
            (error (monk-log 'warn "%s: updates source %s: %s"
                             (oref m name) source (error-message-string err)))))))
    groups))

(defun monk-updates-collect (run nodes)
  "Find the pending updates on every reachable machine of RUN and record them.
NODES are the run's nodes.  Runs from `monk-run-finish-functions'.
Leaves the groups under `monk-run-pending-updates-key', their count,
and the mark that the check ran, in the run's context.

Only a full apply looks: a dry run and a partial run (a watch's drift
run, `:only', tags) leave the context alone, so a plan from a session
or a drift run every few seconds does not refresh archives and fetch
repositories each time.  Within `monk-updates-interval' of the last
look the answer is the last one, less the packages removed since,
unless a package resource repaired."
  (when (and (not (monk-run-dry-run run))
             (zerop (monk-run-unselected-count run)))
    (let* ((age (and monk-updates--last (float-time (time-since (car monk-updates--last)))))
           (reuse (and age (> monk-updates-interval 0) (< age monk-updates-interval)
                       (not (monk-updates--package-repaired-p nodes))))
           (groups (monk-updates-mark-managed
                    (if reuse
                        (monk-updates-prune-removed (cdr monk-updates--last) run nodes)
                      (monk-updates--look run nodes))
                    nodes)))
      (if reuse
          (progn
            (setcdr monk-updates--last groups)
            (monk-log 'info "pending updates: the look of %s ago reused" (monk-format-duration age)))
        (setq monk-updates--last (cons (current-time) groups)))
      (monk-run-context-put monk-run-pending-updates-key groups run)
      (monk-run-context-put 'pending-updates-count (monk-updates-count groups) run)
      (monk-run-context-put 'pending-updates-checked t run)
      groups)))

(add-hook 'monk-run-finish-functions #'monk-updates-collect)

;;;; Source: the package managers the run drove

(defun monk-updates--ran-p (node)
  "Return non-nil when NODE's resource ran its check this run."
  (let ((result (monk-node-result node)))
    (and result (memq (monk-result-status result) monk-updates-ran-statuses))))

(defun monk-updates--manager-key (resource)
  "Return what tells RESOURCE's manager from the others.
Its class; for brew, whether it is about casks."
  (cons (eieio-object-class-name resource)
        (and (cl-typep resource 'monk-brew-resource) (oref resource cask))))

(defun monk-updates--manager-label (resource)
  "Return the group label for RESOURCE's manager."
  (concat (monk-resource-type resource)
          (if (and (cl-typep resource 'monk-brew-resource) (oref resource cask)) " cask" "")))

(defun monk-updates--managed-names (m nodes key)
  "Return the package names the policy's sets under manager KEY hold on M.
Every set of NODES on M with that key, except the ones that want their
packages absent."
  (let (names)
    (dolist (node nodes)
      (let ((resource (monk-node-resource node)))
        (when (and (equal (oref (monk-node-machine node) name) (oref m name))
                   (cl-typep resource 'monk-package-resource)
                   (not (eq (oref resource state) 'absent))
                   (equal (monk-updates--manager-key resource) key))
          (dolist (name (oref resource packages))
            (cl-pushnew name names :test #'equal)))))
    names))

(defun monk-updates--manager-node (m nodes key)
  "Return the first of NODES on M whose resource is a set under manager KEY."
  (seq-find (lambda (node)
              (let ((resource (monk-node-resource node)))
                (and (equal (oref (monk-node-machine node) name) (oref m name))
                     (cl-typep resource 'monk-package-resource)
                     (equal (monk-updates--manager-key resource) key))))
            nodes))

(defun monk-updates-prune-removed (groups run nodes)
  "Drop from GROUPS the packages no longer installed; return the groups left.
A reused look predates whatever was removed by hand since.  The
installed names are the ones the run's package checks read, so this
asks no manager again.  A group on a machine RUN could not reach, or
without a package set of NODES to ask through, stays as it was; so do
the Emacs groups, which have no manager key."
  (seq-filter
   (lambda (group)
     (let* ((m (monk-update-group-machine group))
            (node (and (monk-update-group-key group)
                       (not (monk-run-unreachable-p run (oref m name)))
                       (monk-updates--manager-node m nodes (monk-update-group-key group)))))
       (when node
         (let* ((resource (monk-node-resource node))
                (installed (monk-package-run-installed-names resource (monk-node-machine node))))
           (setf (monk-update-group-entries group)
                 (seq-filter (lambda (entry) (monk-package-name-matches-p resource (car entry) installed))
                             (monk-update-group-entries group)))))
       (monk-update-group-entries group)))
   groups))

(defun monk-updates-mark-managed (groups nodes)
  "Mark in each of GROUPS the packages the policy's sets hold; return GROUPS.
NODES are the run's.  The marks follow the policy of this run, also on
a reused look, so an edited package set shows at the next full run
without another look.  An Emacs group has no manager key and gets no
marks: no set names its packages."
  (dolist (group groups groups)
    (setf (monk-update-group-managed group)
          (and (monk-update-group-key group)
               (let ((names (monk-updates--managed-names (monk-update-group-machine group) nodes
                                                         (monk-update-group-key group))))
                 (seq-filter (lambda (name) (member name names))
                             (monk-update-group-names group)))))))

(defun monk-updates-from-package-managers (m _run nodes)
  "Return a group per package manager a resource of NODES drove on M this run."
  (let ((seen nil) (groups nil))
    (dolist (node nodes)
      (let ((resource (monk-node-resource node)))
        (when (and (eq (monk-node-machine node) m)
                   (cl-typep resource 'monk-package-resource)
                   (monk-updates--ran-p node))
          (let ((key (monk-updates--manager-key resource)))
            (unless (member key seen)
              (push key seen)
              (let ((group (monk-updates-manager-group resource m)))
                (when group (push group groups))))))))
    (nreverse groups)))

(defun monk-updates-manager-group (resource m)
  "Return the pending updates of RESOURCE's manager on M as a group, nil when none.
A probe copy of RESOURCE asks the manager about everything it
installed, not only the policy's packages; held packages and
`monk-updates-exclude' matches are left out.  The group's `managed'
is empty until `monk-updates-mark-managed' saw the run's nodes."
  (let* ((probe (clone resource :name (format "updates %s" (monk-updates--manager-label resource))
                       :packages nil :state 'latest))
         (held (monk-package-held-names probe m))
         (entries (monk-updates-filter (monk-package-updates probe m)
                                       (if (eq held 'unsupported) nil held))))
    (and entries
         (monk-update-group-create
          :machine m :label (monk-updates--manager-label probe) :entries entries
          :key (monk-updates--manager-key resource)
          :upgrader (lambda (machine names) (monk-updates-package-command probe machine names))))))

(defun monk-updates-shell-command (program args &optional sudo environment)
  "Return PROGRAM with ARGS as one shell command line.
With SUDO, under sudo; ENVIRONMENT entries, VAR=VALUE strings, go
through env, after sudo so they reach the command itself."
  (concat (if sudo "sudo " "")
          (if environment (concat "env " (mapconcat #'shell-quote-argument environment " ") " ") "")
          (mapconcat #'shell-quote-argument (cons program args) " ")))

(defun monk-updates-package-command (resource machine names)
  "Return the shell command that upgrades NAMES with RESOURCE's manager on MACHINE.
The same command the resource would run for state `latest', as a line
for a terminal: the :sudo keyword becomes sudo, :timeout is dropped,
the manager's environment goes through env."
  (let ((command (monk-package-command resource machine 'upgrade names)))
    (unless command
      (signal 'monk-resource-error
              (list (format "%s cannot upgrade packages" (monk-resource-type resource)))))
    (pcase-let ((`(,args ,sudo ,_input ,_directory ,_timeout) (monk-exec--split-args (cdr command))))
      (monk-updates-shell-command (car command) args sudo (monk-package-environment resource)))))

;;;; Source: Emacs packages

(defconst monk-updates-emacs-review-message
  "monk-updates: %d package(s) need review and no Emacs session answers: %s.  Start a server in Emacs (M-x server-start) and press P again, or upgrade them there."
  "What the batch child says about packages it left for a review it cannot hold.")

(defconst monk-updates-emacs-vc-review-message
  "monk-updates: VC package(s) need review, which takes `use-package-vc-upgrade' in this session: %s"
  "What the session says about VC packages it left alone.
`package-vc-upgrade' pulls without a review; the review step for VC
packages is use-package-vc's, so without that command a package the
policy covers is not pulled.")

(defun monk-updates-emacs-form (operation &optional names vc-names)
  "Return the form, as a string, an Emacs evaluates for OPERATION.
`pending' prints the updates found on one `monk-updates-emacs-marker'
line: a list of (LABEL NAME DETAIL).  `upgrade' and `session-upgrade'
upgrade NAMES from the archives and VC-NAMES from their repositories,
both lists of symbols.

`upgrade' is for a child Emacs in batch: it loads
`monk-updates-emacs-setup-file', and it leaves alone every package
`package-review-policy' covers, since `package-review' needs a person
in front of a frame, and prints which.  `session-upgrade' is for the
user's own session through emacsclient, with that session's own
archives and reviewers: `package-upgrade' reviews as the policy says,
and a VC package goes through `use-package-vc-upgrade' when that is
defined, else is pulled only when the policy does not cover it."
  (let ((setup (and monk-updates-emacs-setup-file
                    `((load ,monk-updates-emacs-setup-file nil t))))
        (reviewed '(lambda (desc)
                     (and desc
                          (boundp 'package-review-policy) package-review-policy
                          (fboundp 'package-matches-selector-p)
                          (package-matches-selector-p package-review-policy desc)))))
    (prin1-to-string
     (pcase operation
       ('pending
        `(progn
           (require 'package)
           (require 'vc-git)
           ,@setup
           (package-initialize)
           (condition-case err
               (package-refresh-contents)
             (error (message "monk-updates: refresh failed: %s" (error-message-string err))))
           (let ((found nil))
             (dolist (name (package--upgradeable-packages))
               (let ((installed (cadr (assq name package-alist)))
                     (available (cadr (assq name package-archive-contents))))
                 (when (and installed available (not (package-vc-p installed)))
                   (push (list ,monk-updates-emacs-archive-label (symbol-name name)
                               (format "%s -> %s"
                                       (package-version-join (package-desc-version installed))
                                       (package-version-join (package-desc-version available))))
                         found))))
             (dolist (entry package-alist)
               (let* ((desc (cadr entry))
                      (dir (and (package-vc-p desc) (package-desc-dir desc))))
                 (when (and dir (file-directory-p dir) (eq (vc-responsible-backend dir t) 'Git))
                   (let ((default-directory dir))
                     (with-temp-buffer
                       (vc-git-command (current-buffer) t nil "fetch" "--quiet")
                       (erase-buffer)
                       (when (eql 0 (vc-git-command (current-buffer) t nil
                                                    "rev-list" "--count" "HEAD..@{upstream}"))
                         (let ((behind (string-to-number (buffer-string))))
                           (when (> behind 0)
                             (push (list ,monk-updates-emacs-vc-label (symbol-name (car entry))
                                         (format "%d commit%s behind" behind (if (= behind 1) "" "s")))
                                   found)))))))))
             (princ (format "\n%s %S\n" ,monk-updates-emacs-marker (nreverse found))))))
       ('upgrade
        `(progn
           (require 'package)
           ,@setup
           (package-initialize)
           (package-refresh-contents)
           (let ((reviewed ,reviewed) (held nil))
             (dolist (name ',names)
               (if (funcall reviewed (cadr (assq name package-archive-contents)))
                   (push name held)
                 (package-upgrade name)))
             (dolist (name ',vc-names)
               (let ((desc (cadr (assq name package-alist))))
                 (cond ((null desc))
                       ((funcall reviewed desc) (push name held))
                       (t (package-vc-upgrade desc)))))
             ;; `package-vc-upgrade' pulls through `vc-pull', which is
             ;; asynchronous, and rebuilds the package when the pull
             ;; ends; a batch Emacs must not exit under it
             (let ((deadline (+ (float-time) 600)))
               (while (and (seq-some #'process-live-p (process-list))
                           (< (float-time) deadline))
                 (accept-process-output nil 0.2)))
             (when held
               (message ,monk-updates-emacs-review-message (length held)
                        (mapconcat #'symbol-name (nreverse held) " ")))
             (princ (format "\n%s done\n" ,monk-updates-emacs-marker)))))
       ('session-upgrade
        `(progn
           (require 'package)
           (package-refresh-contents)
           (let ((reviewed ,reviewed) (held nil) (failed nil))
             (dolist (name ',names)
               (condition-case err
                   (package-upgrade name)
                 (error (push (format "%s: %s" name (error-message-string err)) failed))))
             (dolist (name ',vc-names)
               (let ((desc (cadr (assq name package-alist))))
                 (condition-case err
                     (cond ((null desc))
                           ((fboundp 'use-package-vc-upgrade)
                            (when (eq (use-package-vc-upgrade name) 'failed)
                              (push (format "%s: use-package-vc-upgrade failed" name) failed)))
                           ((funcall reviewed desc) (push name held))
                           (t (package-vc-upgrade desc)))
                   (error (push (format "%s: %s" name (error-message-string err)) failed)))))
             (setq held (nreverse held))
             (when held
               (message ,monk-updates-emacs-vc-review-message
                        (mapconcat #'symbol-name held " ")))
             (when failed
               (error "monk-updates: %s" (string-join (nreverse failed) "; ")))
             (format "%s done%s" ,monk-updates-emacs-marker
                     (if held (format "; left for review: %s" (mapconcat #'symbol-name held " ")) "")))))
       (_ (signal 'monk-argument-error (list "monk-updates-emacs-form: unknown operation" operation)))))))

(defun monk-updates-emacs-read (output)
  "Return the list the child Emacs printed after the marker in OUTPUT, or nil."
  (when (string-match (concat "^" (regexp-quote monk-updates-emacs-marker) " \\(.*\\)$") output)
    (car (read-from-string (match-string 1 output)))))

(defun monk-updates-emacs-command (operation &optional names vc-names)
  "Return the shell command that runs the child Emacs for OPERATION.
NAMES and VC-NAMES are as in `monk-updates-emacs-form'."
  (monk-updates-shell-command monk-updates-emacs-program
                              (list "--batch" "--eval" (monk-updates-emacs-form operation names vc-names))))

(defun monk-updates-command-note (command)
  "Return what the user must know before shell COMMAND runs, or nil.
An upgrade through emacsclient asks its questions in the Emacs frame."
  (and (string-match-p (regexp-quote (file-name-nondirectory monk-updates-emacsclient-program)) command)
       "runs in the Emacs session; a review prompt appears there, not here"))

(defun monk-updates-emacs-session-p (m)
  "Return non-nil when an Emacs session on M answers emacsclient."
  (monk-exec-ok-p (apply #'monk-exec m monk-updates-emacsclient-program
                         (append monk-updates-emacsclient-arguments
                                 (list "--eval" "t" :timeout monk-tramp-probe-timeout)))))

(defun monk-updates-emacs-upgrade-command (m names vc-names)
  "Return the shell command that upgrades NAMES and VC-NAMES on M.
Through emacsclient into the session when one answers on M, so the
review of incoming code happens where it is set up; else through a
child Emacs in batch, which leaves the reviewed packages alone.  The
session's prompts appear in its own frame, not on the terminal the
command runs on."
  (if (monk-updates-emacs-session-p m)
      (monk-updates-shell-command monk-updates-emacsclient-program
                                  (append monk-updates-emacsclient-arguments
                                          (list "--eval" (monk-updates-emacs-form 'session-upgrade names vc-names))))
    (monk-updates-emacs-command 'upgrade names vc-names)))

(defun monk-updates-from-emacs (m _run _nodes)
  "Return the pending Emacs package updates on M, as up to two groups.
Nothing when `monk-updates-emacs' is off or M has no
`monk-updates-emacs-program'."
  (when (and monk-updates-emacs
             (null (monk-program-available-p m monk-updates-emacs-program)))
    (let* ((setup monk-updates-emacs-setup-file)
           (exec (and (or (null setup)
                          (file-exists-p (monk-machine-path m setup))
                          (progn (monk-log 'warn "%s: emacs package check skipped: %s is not there"
                                           (oref m name) setup)
                                 nil))
                      (monk-exec m monk-updates-emacs-program "--batch" "--eval"
                                 (monk-updates-emacs-form 'pending)
                                 :timeout monk-updates-emacs-timeout)))
           (found (and exec (monk-updates-emacs-read (monk-exec-output exec)))))
      (cond
       ((null exec) nil)
       ((not (monk-exec-ok-p exec))
        (monk-log 'warn "%s: emacs package check exited %d: %s" (oref m name)
                  (monk-exec-exit-code exec)
                  (car (last (split-string (string-trim (monk-exec-output exec)) "\n"))))
        nil)
       (t
        (let ((archive (monk-updates-filter
                        (mapcar #'cdr (seq-filter (lambda (e) (equal (car e) monk-updates-emacs-archive-label)) found))))
              (vc (monk-updates-filter
                   (mapcar #'cdr (seq-filter (lambda (e) (equal (car e) monk-updates-emacs-vc-label)) found)))))
          (delq nil
                (list (and archive
                           (monk-update-group-create
                            :machine m :label monk-updates-emacs-archive-label
                            :entries (mapcar (lambda (e) (cons (car e) (cadr e))) archive)
                            :upgrader (lambda (machine names)
                                        (monk-updates-emacs-upgrade-command machine (mapcar #'intern names) nil))))
                      (and vc
                           (monk-update-group-create
                            :machine m :label monk-updates-emacs-vc-label
                            :entries (mapcar (lambda (e) (cons (car e) (cadr e))) vc)
                            :upgrader (lambda (machine names)
                                        (monk-updates-emacs-upgrade-command machine nil (mapcar #'intern names)))))))))))))

;;;; Upgrading on a terminal

(defun monk-updates-upgrade-command (group)
  "Return the shell command that upgrades everything in GROUP on its machine.
For a remote machine the command is wrapped in `ssh -t', so the
terminal that runs it reaches the far side: sudo can ask its password
there, and a package manager its questions."
  (let* ((m (monk-update-group-machine group))
         (command (funcall (monk-update-group-upgrader group) m (monk-update-group-names group))))
    (monk-updates-terminal-command m command)))

(defun monk-updates-terminal-command (m command)
  "Return COMMAND, a shell line, as the terminal must run it to reach M.
On the local host that is COMMAND itself; a remote machine gets
`ssh -t [-p PORT] [USER@]ADDRESS -- COMMAND'."
  (if (monk-machine-local-p m)
      command
    (mapconcat #'shell-quote-argument
               (append (list monk-network-ssh-program "-t")
                       (and (oref m port) (list "-p" (format "%s" (oref m port))))
                       (list (concat (if (oref m user) (concat (oref m user) "@") "") (oref m address))
                             "--" command))
               " ")))

;;;; Text

(defun monk-updates--entry-text (entry managed emphasize)
  "Return ENTRY as text; MANAGED marks it with `*' and passes it through EMPHASIZE."
  (let ((text (format "%s%s%s" (car entry) (if managed "*" "")
                      (if (cdr entry) (concat " " (cdr entry)) ""))))
    (if managed (funcall emphasize text) text)))

(defun monk-updates-lines (groups &optional time emphasize)
  "Return GROUPS as text lines: a heading, then one line per group.
TIME, when given, is when the groups were found; the heading says how
long ago that was.  On a line the packages the policy holds come
first, each with `*' after its name and through EMPHASIZE, a function
from text to text (bold on a terminal); the rest follow plain."
  (if (null groups)
      (list (format "no pending updates%s"
                    (if time (format " as of %s" (format-time-string "%H:%M" time)) "")))
    (let ((machine-width (apply #'max 0 (mapcar (lambda (g) (string-width (oref (monk-update-group-machine g) name))) groups)))
          (label-width (apply #'max 0 (mapcar (lambda (g) (string-width (monk-update-group-label g))) groups)))
          (emphasize (or emphasize #'identity)))
      (cons (format "%d pending update%s, %s in the policy (*)%s"
                    (monk-updates-count groups) (if (= 1 (monk-updates-count groups)) "" "s")
                    (if (zerop (monk-updates-managed-count groups)) "none" (monk-updates-managed-count groups))
                    (if time
                        (format ", as of %s (%s ago)" (format-time-string "%H:%M" time)
                                (monk-format-duration (float-time (time-since time))))
                      ""))
            (mapcar (lambda (g)
                      (let* ((managed (monk-update-group-managed g))
                             (managed-p (lambda (e) (member (car e) managed)))
                             (entries (monk-update-group-entries g)))
                        (format "  %s  %s  %3d  %s"
                                (string-pad (oref (monk-update-group-machine g) name) machine-width)
                                (string-pad (monk-update-group-label g) label-width)
                                (length entries)
                                (mapconcat (lambda (e) (monk-updates--entry-text e (funcall managed-p e) emphasize))
                                           (append (seq-filter managed-p entries) (seq-remove managed-p entries))
                                           ", "))))
                    groups)))))

(monk-note-load 'monk-updates)
(provide 'monk-updates)
;;; monk-updates.el ends here
