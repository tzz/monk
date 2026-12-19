;;; monk-system.el --- Cron, git, user, sysctl, systemd resources  -*- lexical-binding: t; -*-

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

;; Resources: `monk-cron', `monk-git', `monk-user-group',
;; `monk-sysctl', `monk-systemd-unit', `monk-launchd', `monk-app',
;; `monk-command'.  Fact helper: `monk-process-running-p'.

;;; Code:

(require 'monk)
(require 'monk-cell)
(require 'vc-git)
(require 'monk-file)
(require 'format-spec)

(defconst monk-cron-marker-format "#Monk: %s"
  "Comment line that precedes a Monk-managed cron entry.")

(defconst monk-git-default-branch "master"
  "The branch a git resource falls back on when nothing else names one.
A resource without `:branch' follows the remote's default branch, read
from the remote when the check reaches it and from the checkout's
`origin/HEAD' when not; this is the answer when neither says.")

(defconst monk-systemd-unit-directory "/etc/systemd/system/"
  "Directory for system-level unit files.")

(defconst monk-systemd-user-unit-directory "~/.config/systemd/user/"
  "Directory for user-level unit files.")

(defconst monk-launchd-agent-directory "~/Library/LaunchAgents/"
  "Directory for per-user launchd agents.")

(defconst monk-launchd-daemon-directory "/Library/LaunchDaemons/"
  "Directory for system launchd daemons.")

(defcustom monk-launchd-bootout-timeout 5.0
  "Seconds to wait for launchd to forget a job after `launchctl bootout'.
`bootout' returns before launchd removes the job.  A `bootstrap' of
the same label in that window fails with \"Bootstrap failed: 5:
Input/output error\".  The repair polls `launchctl print' until the
job is gone, up to this long, then bootstraps."
  :type 'number
  :group 'monk)

(defconst monk-launchd-bootout-poll 0.25
  "Seconds between two `launchctl print' polls after a bootout.")

(defconst monk-sysctl-config-file "/etc/sysctl.d/90-monk.conf"
  "File that stores persistent sysctl settings.")

(defconst monk-systemd-enabled-states
  '("enabled" "enabled-runtime" "static" "indirect" "alias" "generated" "transient")
  "Outputs of `systemctl is-enabled' that count as enabled.
Units that are static or aliased cannot be enabled by hand, so
treating them as disabled would repair forever.")

(defconst monk-systemd-user-environment
  '("XDG_RUNTIME_DIR=/run/user/%u" "DBUS_SESSION_BUS_ADDRESS=unix:path=/run/user/%u/bus")
  "Environment for `systemctl --user' over a non-login session.
%u is replaced by the numeric uid on the target.")

;;;; cron

(defclass monk-cron-resource (monk-resource)
  ((job :initarg :job
        :type string
        :documentation "The command to run.")
   (schedule :initarg :schedule
             :type string
             :documentation "The five cron time fields as one string.")
   (user :initarg :user
         :initform nil
         :documentation "Crontab owner.  Nil means the login user.  Non-nil implies sudo.")
   (state :initarg :state
          :initform 'present))
  "One entry in a crontab, identified by a marker comment holding NAME.")

(cl-defmethod monk--cron-read ((r monk-cron-resource) (m monk-machine))
  "Return the current crontab text for R on M, or the empty string."
  (let ((exec (if (oref r user)
                  (monk-exec m "crontab" "-u" (oref r user) "-l" :sudo t)
                (monk-exec m "crontab" "-l"))))
    (if (monk-exec-ok-p exec)
        (monk-exec-output exec)
      ;; "no crontab for user" exits 1.
      "")))

(cl-defmethod monk--cron-compute ((r monk-cron-resource) current)
  "Return the crontab text after applying R to CURRENT."
  (let ((marker (format monk-cron-marker-format (oref r name)))
        (entry (format "%s %s" (oref r schedule) (oref r job))))
    (with-temp-buffer
      (insert current)
      (goto-char (point-min))
      (when (re-search-forward (concat "^" (regexp-quote marker) "$") nil t)
        (goto-char (line-beginning-position))
        (let ((start (point)))
          (forward-line 1)
          ;; Remove the job line only when it is not another marker or
          ;; a comment.  A hand-deleted job leaves the marker alone.
          (unless (or (eobp) (looking-at "#"))
            (forward-line 1))
          (delete-region start (point))))
      (when (eq (oref r state) 'present)
        (goto-char (point-max))
        (unless (or (bobp) (bolp)) (insert "\n"))
        (insert marker "\n" entry "\n"))
      (buffer-string))))

(cl-defmethod monk-check ((r monk-cron-resource) (m monk-machine))
  (let* ((current (monk--cron-read r m))
         (new (monk--cron-compute r current)))
    (unless (equal current new)
      (list :crontab t))))

(cl-defmethod monk-diff ((r monk-cron-resource) (m monk-machine) _changes)
  (let ((current (monk--cron-read r m)))
    (list (monk-diff-content current (monk--cron-compute r current)
                             (format "crontab:%s" (or (oref r user) "self"))))))

(cl-defmethod monk-repair ((r monk-cron-resource) (m monk-machine) _changes)
  (let ((new (monk--cron-compute r (monk--cron-read r m))))
    (if (oref r user)
        (monk-exec-string m "crontab" "-u" (oref r user) "-" :sudo t :input new)
      (monk-exec-string m "crontab" "-" :input new))
    (format "%s entry" (if (eq (oref r state) 'absent) "removed" "set"))))

(monk-define-resource monk-cron monk-cron-resource
  "Ensure the crontab has entry NAME running JOB on SCHEDULE."
  ((name :type string :doc "Identifies the entry; written as a comment above it.")
   (schedule :type string :doc "The five time fields as one string.")
   (job :type string :doc "The command."))
  ((user :type string :doc "Whose crontab; nil means the login user.  Needs sudo for others.")
   (state :type symbol :default present :choices (present absent))))

;;;; git

(defclass monk-git-resource (monk-resource)
  ((repo :initarg :repo
         :type string
         :documentation "Remote URL.")
   (branch :initarg :branch
           :initform nil
           :documentation "Branch to check out.  Nil means the remote's default branch.")
   (update :initarg :update
           :initform t
           :documentation "When non-nil, fast-forward an existing checkout on each run.")
   (submodules :initarg :submodules
               :initform nil
               :documentation "When non-nil, keep the submodules checked out at the recorded commits."))
  "A git checkout at NAME from REPO.")

(defun monk-git-call (infile buffer command &rest args)
  "Run git COMMAND with ARGS in `default-directory'; return the exit status.
INFILE and BUFFER as `process-file' takes them.  What `vc-git--call'
does, with `vc-git-program' and VC's coding settings, through
`process-file' so remote and sudo hops work.  Not that function
itself: it is internal to VC and its argument list changed between
Emacs 30 and 31, and a resource must run on both."
  (let ((inhibit-null-byte-detection t)
        (coding-system-for-read (or coding-system-for-read vc-git-log-output-coding-system))
        (coding-system-for-write (or coding-system-for-write vc-git-commits-coding-system)))
    (apply #'process-file vc-git-program infile buffer nil "--no-pager" command args)))

(defun monk--git-in (directory &rest args)
  "Run git with ARGS in DIRECTORY and return trimmed output.
DIRECTORY can be a TRAMP path; see `monk-git-call'.  Signal
`monk-exec-error' on a non-zero exit."
  (let ((default-directory (file-name-as-directory directory)))
    (with-temp-buffer
      (let ((code (apply #'monk-git-call nil '(t t) (car args) (cdr args))))
        (unless (eql 0 code)
          (signal 'monk-exec-error
                  (list default-directory (cons vc-git-program args) code
                        (string-trim (buffer-string)))))
        (string-trim (buffer-string))))))

(defun monk--git-remote-head (output branch)
  "Return the commit id for BRANCH in OUTPUT of `git ls-remote', or nil.
Only a line of the form `SHA<TAB>refs/heads/BRANCH' counts.  A server
banner or an ssh warning in the same stream (Savannah prints one) is
not a commit; one such banner once became `:behind \"**\"'."
  (let ((case-fold-search nil))
    (and (string-match (format "^\\([0-9a-f]\\{40\\}\\)\t%s$"
                               (regexp-quote (concat "refs/heads/" branch)))
                       output)
         (match-string 1 output))))

(defun monk--git-remote-default (output)
  "Return (BRANCH . COMMIT) from OUTPUT of `git ls-remote --symref origin HEAD'.
The remote names the branch its HEAD points at, `ref: refs/heads/BRANCH
HEAD', and its commit, `SHA HEAD', tab-separated.  Nil when either line
is missing: an old server prints no symref line, a banner is neither."
  (let ((case-fold-search nil) branch commit)
    (when (string-match "^ref: refs/heads/\\([^\t\n]+\\)\tHEAD$" output)
      (setq branch (match-string 1 output)))
    (when (string-match "^\\([0-9a-f]\\{40\\}\\)\tHEAD$" output)
      (setq commit (match-string 1 output)))
    (and branch commit (cons branch commit))))

(cl-defgeneric monk--git (resource machine &rest args)
  "Run git with ARGS inside the checkout of RESOURCE on MACHINE.")

(defun monk--git-describe-commit-in (directory commit)
  "Return COMMIT of the checkout at DIRECTORY as `abcdef12 (title)'.
The title is the commit's subject line when the object is there;
without it, the short id alone."
  (let ((title (condition-case nil
                   (monk--git-in directory "log" "-1" "--format=%s" commit)
                 (error nil))))
    (if (and title (not (string-empty-p title)))
        (format "%s (%s)" (substring commit 0 8) (truncate-string-to-width title 60 nil nil "…"))
      (substring commit 0 8))))

(defun monk--git-describe-commit (resource machine commit)
  "Return COMMIT of RESOURCE on MACHINE as `abcdef12 (title)'.
The title is the commit's subject line, after a fetch brought the
object in; without it, the short id alone."
  (monk--git-describe-commit-in (monk-machine-path machine (oref resource name) (oref resource sudo)) commit))

(cl-defmethod monk--git ((r monk-git-resource) (m monk-machine) &rest args)
  (apply #'monk--git-in (monk-machine-path m (oref r name) (oref r sudo)) args))

(defconst monk-git-stale-ref-regexp
  "cannot lock ref\\|some local refs could not be updated"
  "What `git fetch' says when a remote branch became a namespace, or the reverse.
Emacs renamed `scratch/igc' to `scratch/igc/...' on 2026-11-25; the old
tracking ref blocks the new ones until `git remote prune origin'.")

(cl-defmethod monk--git-fetch ((r monk-git-resource) (m monk-machine))
  "Fetch origin for R on M.
When stale tracking refs block the fetch, prune origin and fetch once more."
  (condition-case err
      (monk--git r m "fetch" "--quiet" "origin")
    (monk-exec-error
     (unless (string-match-p monk-git-stale-ref-regexp (format "%s" (car (last err))))
       (signal (car err) (cdr err)))
     (monk--git r m "remote" "prune" "origin")
     (monk--git r m "fetch" "--quiet" "origin"))))

(cl-defmethod monk-resource-network-hosts ((r monk-git-resource))
  "The remote's endpoint, with whatever the policy listed.
https and git URLs carry their scheme's port; `user@host:path' and
`ssh://' are port 22."
  (delete-dups (append (cl-call-next-method)
                       (delq nil (list (monk-url-endpoint (oref r repo)))))))

(defun monk-git-url-parts (url)
  "Return (HOST OWNER NAME) for repository URL, or nil when it has no host.
Understands https://HOST/OWNER/NAME[.git], git@HOST:OWNER/NAME[.git],
and ssh://git@HOST/OWNER/NAME[.git].  Local paths and file:// URLs
have no host."
  (let ((case-fold-search nil))
    (cond
     ((string-match "\\`\\(?:https?\\|ssh\\|git\\)://\\(?:[^@/]+@\\)?\\([^/:]+\\)\\(?::[0-9]+\\)?/\\(.+?\\)\\(?:\\.git\\)?/?\\'" url)
      (let ((host (match-string 1 url)) (path (match-string 2 url)))
        (and (string-match "\\`\\(.+\\)/\\([^/]+\\)\\'" path)
             (list host (match-string 1 path) (match-string 2 path)))))
     ;; scp-like: HOST:PATH, where PATH does not start with a slash (that
     ;; would be a URL scheme such as file:///, which has no host)
     ((string-match "\\`\\(?:[^@/]+@\\)?\\([^/:]+\\):\\([^/].*?\\)\\(?:\\.git\\)?/?\\'" url)
      (let ((host (match-string 1 url)) (path (match-string 2 url)))
        (and (string-match "\\`\\(.+\\)/\\([^/]+\\)\\'" path)
             (list host (match-string 1 path) (match-string 2 path)))))
     (t nil))))

(defun monk-git-same-repository-p (url other)
  "Return non-nil when URL and OTHER name the same repository.
The spelling may differ: https against ssh, with or without `.git',
case in the host and the path.  Two URLs without a host compare as
strings."
  (let ((a (monk-git-url-parts url))
        (b (monk-git-url-parts other)))
    (if (and a b)
        (equal (mapcar #'downcase a) (mapcar #'downcase b))
      (equal url other))))

(defun monk-git-checkout-p (full)
  "Return non-nil when FULL is a git checkout.
A clone has a `.git' directory; a worktree has a `.git' file that
names its repository.  Both answer to git."
  (file-exists-p (expand-file-name ".git" full)))

(defun monk--git-recorded-default (resource machine)
  "Return the branch the checkout of RESOURCE on MACHINE recorded as origin/HEAD.
Git writes it at clone time; `git remote set-head' moves it.  Nil when
the checkout has none."
  (let ((ref (condition-case nil
                 (monk--git resource machine "symbolic-ref" "-q" "refs/remotes/origin/HEAD")
               (monk-exec-error nil))))
    (and ref (string-prefix-p "refs/remotes/origin/" ref)
         (substring ref (length "refs/remotes/origin/")))))

(defun monk--git-wanted-branch (resource machine &optional remote-default)
  "Return the branch RESOURCE wants on MACHINE.
Its own `:branch'; else REMOTE-DEFAULT, what the remote's HEAD names;
else the branch the checkout recorded at clone time; else
`monk-git-default-branch'.  The recorded answer needs the checkout."
  (or (oref resource branch)
      remote-default
      (and (monk-git-checkout-p (monk-machine-path machine (oref resource name) (oref resource sudo)))
           (monk--git-recorded-default resource machine))
      monk-git-default-branch))

(defun monk--git-ls-remote-arguments (resource)
  "Return the `ls-remote' arguments that tell RESOURCE where its remote branch is.
With a `:branch', that branch's commit; without, the remote's HEAD and
the branch it points at, in one round trip."
  (if (oref resource branch)
      (list "ls-remote" "origin" (format "refs/heads/%s" (oref resource branch)))
    (list "ls-remote" "--symref" "origin" "HEAD")))

(defun monk--git-remote-state (resource output)
  "Return (BRANCH . COMMIT) for RESOURCE from OUTPUT of its `ls-remote'.
COMMIT is nil when the remote has no such branch, or only a banner
came back; the whole answer is nil when a remote without `:branch' did
not say which branch its HEAD names."
  (if (oref resource branch)
      (cons (oref resource branch) (monk--git-remote-head output (oref resource branch)))
    (monk--git-remote-default output)))

(defun monk--git-changes (resource machine current-branch local-head remote)
  "Return the changes of RESOURCE's checkout on MACHINE.
CURRENT-BRANCH and LOCAL-HEAD are the checkout's; REMOTE is what
`monk--git-remote-state' returned, or nil when the check did not ask.
A branch the resource did not name goes into the changes as :branch,
so the repair knows it without another round trip."
  (let* ((branch (monk--git-wanted-branch resource machine (car remote)))
         (changes nil))
    (unless (equal current-branch branch)
      (setq changes (plist-put changes :checkout (list current-branch branch))))
    ;; no such branch on the remote, or only a banner came back:
    ;; nothing to compare, leave the checkout alone
    (when (and (cdr remote) (not (equal (cdr remote) local-head)))
      (setq changes (plist-put changes :behind (cdr remote))))
    (when (and changes (not (oref resource branch)))
      (setq changes (plist-put changes :branch branch)))
    (monk--git-submodule-changes resource machine changes)))

(defun monk--git-switch-branch (resource machine changes)
  "Check out the branch CHANGES name for RESOURCE on MACHINE; return the note.
When the resource follows the remote's default, the checkout's
recorded `origin/HEAD' moves too, so an offline check agrees with the
remote from then on."
  (let ((branch (monk--git-repair-branch resource changes)))
    (monk--git resource machine "checkout" "--quiet" branch)
    (unless (oref resource branch)
      (monk--git resource machine "remote" "set-head" "origin" branch))
    (format "checked out %s" branch)))

(defun monk--git-repair-branch (resource changes)
  "Return the branch a repair of RESOURCE for CHANGES checks out and merges.
Signal when nothing names one: a repair of a checkout always follows a
check that did."
  (or (oref resource branch)
      (plist-get changes :branch)
      (signal 'monk-resource-error
              (list (format "%s: the check did not say which branch to follow" (oref resource name))))))

(defconst monk-git-submodule-stale-regexp "\\`[-+U]"
  "The first column of a `git submodule status' line off its pointer.
`-' is not initialized, `+' is at another commit, `U' has conflicts.")

(defun monk--git-stale-submodules (resource machine)
  "Return the submodule paths of RESOURCE on MACHINE that left their pointer.
Nil when every one is at the recorded commit, or the checkout has none."
  (delq nil
        (mapcar (lambda (line)
                  (and (string-match-p monk-git-submodule-stale-regexp line)
                       (string-match "\\`.[0-9a-f]+ \\([^ ]+\\)" line)
                       (match-string 1 line)))
                (split-string (monk--git resource machine "submodule" "status" "--recursive") "\n" t))))

(defun monk--git-update-submodules (resource machine)
  "Check the submodules of RESOURCE on MACHINE out at the recorded commits.
Initializes the ones that are not yet.  Return a note naming what
moved, or nil when nothing did."
  (let ((moved nil))
    (dolist (line (split-string (monk--git resource machine "submodule" "update" "--init" "--recursive") "\n" t))
      (when (string-match "\\`Submodule path '\\([^']+\\)': checked out '\\([0-9a-f]+\\)'" line)
        (push (format "%s at %s" (match-string 1 line) (substring (match-string 2 line) 0 8)) moved)))
    (and moved (concat "submodules " (string-join (nreverse moved) ", ")))))

(defun monk--git-submodule-changes (resource machine changes)
  "Add :submodules to CHANGES when RESOURCE keeps them and some are stale.
Stale as `monk--git-stale-submodules' sees them on MACHINE."
  (if (oref resource submodules)
      (let ((stale (monk--git-stale-submodules resource machine)))
        (if stale (plist-put changes :submodules stale) changes))
    changes))

(defun monk--git-repair-submodules (resource machine changes notes)
  "Update the submodules of RESOURCE on MACHINE after a repair for CHANGES.
Any step that can move the recorded pointers, or stale submodules
seen by the check, brings them to the pointers.  Return NOTES with the
submodule note added."
  (if (and (oref resource submodules)
           (or (plist-get changes :clone) (plist-get changes :checkout)
               (plist-get changes :behind) (plist-get changes :submodules)))
      (let ((note (monk--git-update-submodules resource machine)))
        (if note (cons note notes) notes))
    notes))

(defconst monk-git-default-branch-label "the remote's default branch"
  "What a plan calls the branch of a clone that names none.")

(defcustom monk-git-remote-timeout 60
  "Seconds a `ls-remote' of a checkout's check may take.
One round trip that answers in a second; a forge that stalls held a
run for five minutes per checkout before this bound, and the next run
asks again anyway.  The fetch of a repair keeps `monk-exec-timeout'."
  :type 'natnum :group 'monk)

(defun monk--git-ls-remote-command (full arguments)
  "Return the `ls-remote' command for the checkout at FULL, for `monk-exec'.
ARGUMENTS follow `ls-remote'.  Bounded by `monk-git-remote-timeout'."
  (append (list vc-git-program) arguments
          (list :directory (monk-machine-local-path full)
                :timeout monk-git-remote-timeout)))

(defun monk--git-ls-remote-output (machine full arguments)
  "Run the `ls-remote' of the checkout at FULL on MACHINE; return its output.
ARGUMENTS as for `monk--git-ls-remote-command'.  Signal
`monk-exec-error' on failure, a stall past the bound included."
  (let* ((command (monk--git-ls-remote-command full arguments))
         (exec (apply #'monk-exec machine (car command) (cdr command))))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list (oref machine name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (string-trim (monk-exec-output exec)))))
    (string-trim (monk-exec-output exec))))

(cl-defmethod monk-check ((r monk-git-resource) (m monk-machine))
  (let ((full (monk-machine-path m (oref r name) (oref r sudo))))
    (cond
     ((not (monk-git-checkout-p full))
      (when (and (file-exists-p full)
                 (directory-files full nil directory-files-no-dot-files-regexp))
        (signal 'monk-resource-error
                (list (format "%s exists, is not empty, and is not a git checkout"
                              (oref r name)))))
      (list :clone (list (oref r repo) (or (oref r branch) monk-git-default-branch-label))))
     (t
      ;; ls-remote reads the remote without touching the checkout, so
      ;; check stays side-effect free
      (monk--git-changes r m
                         (monk--git r m "rev-parse" "--abbrev-ref" "HEAD")
                         (monk--git r m "rev-parse" "HEAD")
                         (and (oref r update)
                              (monk--git-remote-state
                               r (monk--git-ls-remote-output
                                  m (monk-machine-path m (oref r name) (oref r sudo))
                                  (monk--git-ls-remote-arguments r)))))))))

(cl-defmethod monk-repair ((r monk-git-resource) (m monk-machine) changes)
  (let ((full (monk-machine-path m (oref r name) (oref r sudo)))
        (notes nil))
    (when (plist-get changes :clone)
      (dolist (dir (monk--parent-directories-to-create full))
        (make-directory dir))
      ;; `vc-git-clone' runs in `default-directory', so the parent of
      ;; the checkout on M decides where, and with what rights, it runs.
      ;; A nil branch clones the remote's default.
      (let ((default-directory (file-name-directory (directory-file-name full))))
        (unless (with-temp-buffer
                  (vc-git-clone (oref r repo) (monk-machine-local-path full) (oref r branch)))
          (signal 'monk-exec-error
                  (list (oref m name) (list vc-git-program "clone" (oref r repo)) 1
                        (format "clone of %s failed" (oref r repo))))))
      (push "cloned" notes))
    ;; fetch before a branch switch: a branch the remote gained since
    ;; the clone exists locally only after the fetch, and git makes
    ;; the tracking branch from it on checkout
    (when (or (plist-get changes :behind) (plist-get changes :checkout))
      (monk--git-fetch r m))
    (when (plist-get changes :checkout)
      (push (monk--git-switch-branch r m changes) notes))
    (when (plist-get changes :behind)
      (monk--git r m "merge" "--quiet" "--ff-only"
                 (format "origin/%s" (monk--git-repair-branch r changes)))
      (push (format "fast-forwarded to %s"
                    (monk--git-describe-commit r m (plist-get changes :behind)))
            notes))
    (string-join (nreverse (monk--git-repair-submodules r m changes notes)) ", ")))

;; Parallel checkouts.  The slow part of a git resource is the network:
;; `ls-remote' in the check, `fetch' in the repair.  Both are one
;; command with no shared state, so independent checkouts on one
;; machine run them together (`monk-resource-parallel-p').  The local
;; parts (rev-parse, the merge) stay in the finish methods.

(cl-defmethod monk-resource-parallel-p ((_r monk-git-resource))
  t)

(cl-defmethod monk-check-prepare-p ((_r monk-git-resource))
  t)

(cl-defgeneric monk--git-local-state (resource machine)
  "Return the local facts of RESOURCE's checkout on MACHINE; see the git method.")

(cl-defmethod monk--git-local-state ((r monk-git-resource) (m monk-machine))
  "Return (FULL BRANCH CURRENT-BRANCH LOCAL-HEAD) for R on M.
BRANCH is the one R wants as far as the machine alone can tell: its
own, else the checkout's recorded `origin/HEAD', else the fallback
\(`monk--git-wanted-branch' without the remote's answer).  Without a
checkout, (FULL BRANCH).  Signal when the directory is not empty and
not a checkout."
  (let ((full (monk-machine-path m (oref r name) (oref r sudo))))
    (if (monk-git-checkout-p full)
        (list full
              (monk--git-wanted-branch r m)
              (monk--git r m "rev-parse" "--abbrev-ref" "HEAD")
              (monk--git r m "rev-parse" "HEAD"))
      (when (and (file-exists-p full)
                 (directory-files full nil directory-files-no-dot-files-regexp))
        (signal 'monk-resource-error
                (list (format "%s exists, is not empty, and is not a git checkout"
                              (oref r name)))))
      (list full (monk--git-wanted-branch r m)))))

(cl-defmethod monk-check-prepare ((r monk-git-resource) (m monk-machine))
  "The `ls-remote' for R on M when the checkout exists and has :update."
  (pcase-let ((`(,full ,_branch . ,cloned) (monk--git-local-state r m)))
    (and cloned (oref r update)
         (monk--git-ls-remote-command full (monk--git-ls-remote-arguments r)))))

(cl-defmethod monk-check-finish ((r monk-git-resource) (m monk-machine) exec)
  "Changes of R on M from EXEC, its `ls-remote'.
The local state is read again here, after the batch."
  (pcase-let ((`(,_full ,_branch ,current-branch ,local-head) (monk--git-local-state r m)))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (string-trim (monk-exec-output exec)))))
    (monk--git-changes r m current-branch local-head
                       (monk--git-remote-state r (monk-exec-output exec)))))

(cl-defmethod monk-repair-prepare ((r monk-git-resource) (m monk-machine) changes)
  "The `fetch' of R on M when CHANGES say it is behind or on another branch.
Nil for a clone, which `monk-repair' does."
  (and (or (plist-get changes :behind) (plist-get changes :checkout))
       (not (plist-get changes :clone))
       (list vc-git-program "fetch" "--quiet" "origin"
             :directory (monk-machine-local-path
                         (monk-machine-path m (oref r name) (oref r sudo))))))

(cl-defmethod monk-repair-finish ((r monk-git-resource) (m monk-machine) changes exec)
  "Merge for R on M after EXEC, the `fetch', with CHANGES from the check.
When stale tracking refs blocked the fetch, prune origin and fetch
again first."
  (let ((branch (monk--git-repair-branch r changes))
        (notes nil))
    (unless (monk-exec-ok-p exec)
      (if (string-match-p monk-git-stale-ref-regexp (monk-exec-output exec))
          (progn (monk--git r m "remote" "prune" "origin")
                 (monk--git r m "fetch" "--quiet" "origin"))
        (signal 'monk-exec-error
                (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                      (string-trim (monk-exec-output exec))))))
    (when (plist-get changes :checkout)
      (push (monk--git-switch-branch r m changes) notes))
    (when (plist-get changes :behind)
      (monk--git r m "merge" "--quiet" "--ff-only" (format "origin/%s" branch))
      (push (format "fast-forwarded to %s" (monk--git-describe-commit r m (plist-get changes :behind))) notes))
    (string-join (nreverse (monk--git-repair-submodules r m changes notes)) ", ")))

(cl-defmethod monk-resource-paths ((r monk-git-resource))
  "Return the .git directory of R only.
Watching the whole checkout would fire on every edit inside it."
  (list (concat (file-name-as-directory (oref r name)) ".git")))

(monk-define-resource monk-git monk-git-resource
  "Ensure a git checkout of REPO at PATH."
  ((path :type path :doc "The checkout directory.")
   (repo :type string :doc "Remote URL."))
  ((branch :type string :doc "Branch to check out; without it, the remote's default branch.")
   (update :type boolean :default t :doc "Fast-forward an existing checkout on each run.")
   (submodules :type boolean :doc "Keep the submodules initialized and at the recorded commits.")))

;;;; user-group

(defclass monk-user-group-resource (monk-resource)
  ((user :initarg :user :type string)
   (group :initarg :group :type string))
  "Membership of USER in supplementary GROUP.  Linux only.")

(cl-defmethod monk-check ((r monk-user-group-resource) (m monk-machine))
  (let ((groups (split-string (monk-exec-string m "id" "-Gn" (oref r user)))))
    (unless (member (oref r group) groups)
      (list :add-to-group (oref r group)))))

(cl-defmethod monk-repair ((r monk-user-group-resource) (m monk-machine) _changes)
  (monk-exec-string m "usermod" "-aG" (oref r group) (oref r user) :sudo t)
  (format "added %s to %s" (oref r user) (oref r group)))

(monk-define-resource monk-user-group monk-user-group-resource
  "Ensure USER is a member of GROUP."
  ((user :type string :doc "Login name.")
   (group :type string :doc "Group name."))
  ()
  :sudo t
  :name-form (format "%s:%s" user group))

;;;; sysctl

(defclass monk-sysctl-resource (monk-resource)
  ((value :initarg :value :type string))
  "A kernel parameter NAME with VALUE, live and persisted.  Linux only.")

(cl-defmethod monk-check ((r monk-sysctl-resource) (m monk-machine))
  (let ((live (string-trim (monk-exec-string m "sysctl" "-n" (oref r name))))
        (changes nil))
    ;; sysctl prints tab-separated values for some keys.
    (unless (equal (replace-regexp-in-string "[ \t]+" " " live) (oref r value))
      (setq changes (plist-put changes :live (list live (oref r value)))))
    (let* ((persisted (monk-file-read m monk-sysctl-config-file t))
           (want (format "%s = %s" (oref r name) (oref r value))))
      (unless (and persisted (string-match-p (concat "^" (regexp-quote want) "$") persisted))
        (setq changes (plist-put changes :persist want))))
    changes))

(cl-defmethod monk-repair ((r monk-sysctl-resource) (m monk-machine) changes)
  (let ((notes nil))
    (when (plist-get changes :live)
      (monk-exec-string m "sysctl" "-w" (format "%s=%s" (oref r name) (oref r value))
                        :sudo t)
      (push "set live" notes))
    (when (plist-get changes :persist)
      (let ((current (monk-file-read m monk-sysctl-config-file t)))
        (monk-file-write m monk-sysctl-config-file
                         (monk-edit-line current (plist-get changes :persist)
                                         :regexp (concat "^" (regexp-quote (oref r name))
                                                         "\\s-*="))
                         t monk-file-default-mode))
      (push "persisted" notes))
    (string-join (nreverse notes) ", ")))

(cl-defmethod monk-resource-paths ((_r monk-sysctl-resource))
  (list monk-sysctl-config-file))

(monk-define-resource monk-sysctl monk-sysctl-resource
  "Ensure kernel parameter NAME is VALUE, live and in the sysctl config."
  ((name :type string :doc "The parameter, for example net.core.somaxconn.")
   (value :type any :doc "The value; printed with %s."))
  ()
  :sudo t
  :init ((setq args (plist-put args :value (format "%s" value)))))

;;;; systemd-unit

(defclass monk-systemd-unit-resource (monk-resource)
  ((content :initarg :content
            :initform nil
            :documentation "Unit file content.  Nil means do not manage the file.")
   (enabled :initarg :enabled
            :initform t)
   (started :initarg :started
            :initform t)
   (user-unit :initarg :user-unit
              :initform nil
              :documentation "Manage a user unit with systemctl --user."))
  "A systemd unit NAME: its file, its enablement, and its active state.")

(cl-defmethod monk-resource-available-p ((_r monk-systemd-unit-resource) (m monk-machine))
  "Systemd units need systemctl on M."
  (unless (monk-run-context-get (list 'systemctl (oref m name)))
    (monk-run-context-put (list 'systemctl (oref m name))
                          (if (monk-exec-ok-p (monk-exec m "sh" "-c" "command -v systemctl"))
                              'yes 'no)))
  (and (eq 'no (monk-run-context-get (list 'systemctl (oref m name))))
       "systemctl is not on this machine"))

(cl-defgeneric monk--systemctl (resource machine &rest args)
  "Run systemctl with ARGS for RESOURCE on MACHINE.  Return a `monk-exec'.")

(cl-defmethod monk--systemctl ((r monk-systemd-unit-resource) (m monk-machine) &rest args)
  (if (oref r user-unit)
      (let* ((uid (monk-exec-string m "id" "-u"))
             (env (mapcar (lambda (spec) (format-spec spec (list (cons ?u uid))))
                          monk-systemd-user-environment)))
        (apply #'monk-exec m "env" (append env (list "systemctl" "--user") args)))
    (apply #'monk-exec m "systemctl" (append args (list :sudo t)))))

(cl-defmethod monk--systemd-unit-path ((r monk-systemd-unit-resource))
  "Return the unit file path for R."
  (concat (if (oref r user-unit)
              monk-systemd-user-unit-directory
            monk-systemd-unit-directory)
          (oref r name)))

(cl-defmethod monk-check ((r monk-systemd-unit-resource) (m monk-machine))
  (let ((changes nil)
        (sudo (not (oref r user-unit))))
    (when (oref r content)
      (unless (equal (oref r content)
                     (monk-file-read m (monk--systemd-unit-path r) sudo))
        (setq changes (plist-put changes :content t))))
    (let ((enabled (string-trim
                    (monk-exec-output (monk--systemctl r m "is-enabled" (oref r name)))))
          (active (string-trim
                   (monk-exec-output (monk--systemctl r m "is-active" (oref r name)))))
          (stale (string-trim
                  (monk-exec-output (monk--systemctl r m "show" "-p" "NeedDaemonReload" "--value"
                                                     (oref r name))))))
      (unless (eq (oref r enabled)
                  (and (member enabled monk-systemd-enabled-states) t))
        (setq changes (plist-put changes :enabled (list enabled (oref r enabled)))))
      (unless (eq (oref r started) (equal active "active"))
        (setq changes (plist-put changes :started (list active (oref r started)))))
      ;; The file on disk is not what the manager loaded: written by
      ;; something else, or by this resource from another machine that
      ;; shares the home.  A start would run the stale definition.
      (when (and (equal stale "yes") (not (plist-get changes :content)))
        (setq changes (plist-put changes :reload t))))
    changes))

(cl-defmethod monk-diff ((r monk-systemd-unit-resource) (m monk-machine) changes)
  (when (plist-get changes :content)
    (list (monk-diff-content (monk-file-read m (monk--systemd-unit-path r)
                                             (not (oref r user-unit)))
                             (oref r content)
                             (monk--systemd-unit-path r)))))

(cl-defmethod monk-repair ((r monk-systemd-unit-resource) (m monk-machine) changes)
  (let ((notes nil))
    (when (plist-get changes :content)
      (monk-file-write m (monk--systemd-unit-path r) (oref r content)
                       (not (oref r user-unit)) monk-file-default-mode)
      (monk--systemctl r m "daemon-reload")
      (push "unit file" notes))
    (when (plist-get changes :reload)
      (monk--systemctl r m "daemon-reload")
      (push "daemon-reload" notes))
    (when (plist-get changes :enabled)
      (monk--systemctl r m (if (oref r enabled) "enable" "disable") (oref r name))
      (push (if (oref r enabled) "enabled" "disabled") notes))
    (when (or (plist-get changes :started)
              (and (or (plist-get changes :content) (plist-get changes :reload))
                   (oref r started)))
      (monk--systemctl r m (if (oref r started) "restart" "stop") (oref r name))
      (push (if (oref r started) "restarted" "stopped") notes))
    (string-join (nreverse notes) ", ")))

(cl-defmethod monk-default-watch-action ((_r monk-systemd-unit-resource))
  'restart)

(cl-defmethod monk-action ((r monk-systemd-unit-resource) (m monk-machine) action)
  (pcase action
    ((or 'restart 'reload 'stop 'start)
     (let ((exec (monk--systemctl r m (symbol-name action) (oref r name))))
       (unless (monk-exec-ok-p exec)
         (signal 'monk-exec-error (list (oref r name) action (monk-exec-output exec))))
       (format "%s %s" action (oref r name))))
    ('daemon-reload
     (monk--systemctl r m "daemon-reload")
     "daemon-reload")
    (_ (cl-call-next-method))))

(cl-defmethod monk-resource-paths ((r monk-systemd-unit-resource))
  (and (oref r content) (list (monk--systemd-unit-path r))))

(monk-define-resource monk-systemd-unit monk-systemd-unit-resource
  "Ensure systemd unit NAME: its file, its enablement, and its active state."
  ((name :type string :doc "Unit name with suffix, for example foo.service."))
  ((content :type string :doc "Unit file content.  Nil leaves the file alone.")
   (enabled :type boolean :default t)
   (started :type boolean :default t)
   (user-unit :type boolean :doc "A user unit, managed with systemctl --user.")))

;;;; launchd

(defclass monk-launchd-resource (monk-resource)
  ((plist :initarg :plist
          :initform nil
          :documentation "The job as an alist; see `monk-launchd-plist'.  Nil: do not manage the file.")
   (loaded :initarg :loaded
           :initform t
           :documentation "Whether the job must be loaded in launchd.")
   (daemon :initarg :daemon
           :initform nil
           :documentation "A system daemon under /Library/LaunchDaemons, else a user agent."))
  "A launchd job NAME (its label): its plist file and its loaded state.
The macOS counterpart of `monk-systemd-unit-resource'.")

(cl-defmethod monk-resource-available-p ((_r monk-launchd-resource) (m monk-machine))
  (monk-program-available-p m "launchctl"))

(defun monk-launchd-plist (label alist)
  "Return the XML property list for job LABEL from ALIST.
ALIST keys are launchd keys as symbols or strings; values are strings,
numbers, t, nil (false), lists of strings (arrays), or alists (dicts)."
  (cl-labels ((value (v)
                (cond
                 ((eq v t) "<true/>")
                 ((null v) "<false/>")
                 ((numberp v) (format "<integer>%s</integer>" v))
                 ((stringp v) (format "<string>%s</string>" (monk-launchd--escape v)))
                 ((and (consp v) (consp (car v)))
                  (concat "<dict>" (mapconcat (lambda (c) (concat (key (car c)) (value (cdr c)))) v "") "</dict>"))
                 ((listp v) (concat "<array>" (mapconcat #'value v "") "</array>"))
                 (t (format "<string>%s</string>" (monk-launchd--escape (format "%s" v))))))
              (key (k) (format "<key>%s</key>" (monk-launchd--escape (format "%s" k)))))
    (concat "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
            "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" "
            "\"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n"
            "<plist version=\"1.0\">\n<dict>\n"
            (key "Label") (value label) "\n"
            (mapconcat (lambda (c) (concat (key (car c)) (value (cdr c)) "\n")) alist "")
            "</dict>\n</plist>\n")))

(defun monk-launchd--escape (text)
  "Return TEXT with XML special characters escaped."
  (replace-regexp-in-string
   "[&<>]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (">" "&gt;"))) text t t))

(cl-defmethod monk--launchd-path ((r monk-launchd-resource))
  "Return the plist file path for R."
  (concat (if (oref r daemon) monk-launchd-daemon-directory monk-launchd-agent-directory)
          (oref r name) ".plist"))

(cl-defmethod monk--launchd-domain ((r monk-launchd-resource) (m monk-machine))
  "Return the launchctl domain target for R on M: system or gui/UID."
  (if (oref r daemon) "system"
    (format "gui/%s" (monk-with-run-cache (list 'uid (oref m name))
                       (monk-exec-string m "id" "-u")))))

(cl-defmethod monk--launchd-loaded-p ((r monk-launchd-resource) (m monk-machine))
  (monk-exec-ok-p (monk-exec m "launchctl" "print"
                             (format "%s/%s" (monk--launchd-domain r m) (oref r name))
                             :sudo (oref r daemon))))

(cl-defmethod monk--launchd-own-job-p ((r monk-launchd-resource) (m monk-machine))
  "Return non-nil when job R on M is the Emacs that runs this code.
`launchctl print' lists the job's pid.  A local job whose pid is
`emacs-pid' is the agent itself, and it must not boot itself out."
  (and (monk-machine-local-p m)
       (let ((exec (monk-exec m "launchctl" "print"
                              (format "%s/%s" (monk--launchd-domain r m) (oref r name))
                              :sudo (oref r daemon))))
         (and (monk-exec-ok-p exec)
              (string-match "^[ \t]*pid = \\([0-9]+\\)" (monk-exec-output exec))
              (= (string-to-number (match-string 1 (monk-exec-output exec)))
                 (emacs-pid))))))

(cl-defmethod monk--launchd-bootout ((r monk-launchd-resource) (m monk-machine))
  "Boot job R out of launchd on M and wait until launchd no longer lists it.
`bootout' is asynchronous; see `monk-launchd-bootout-timeout'.  Signals
`monk-resource-error' when the job is still listed after the wait."
  (let ((target (format "%s/%s" (monk--launchd-domain r m) (oref r name)))
        (deadline (+ (float-time) monk-launchd-bootout-timeout))
        (listed t))
    (monk-exec-string m "launchctl" "bootout" target :sudo (oref r daemon))
    (while (and (setq listed (monk--launchd-loaded-p r m))
                (< (float-time) deadline))
      ;; `sit-for' rather than `sleep-for': C-g works.
      (sit-for monk-launchd-bootout-poll))
    (when listed
      (signal 'monk-resource-error
              (list (format "launchd still lists %s %ss after bootout"
                            target monk-launchd-bootout-timeout))))))

(cl-defmethod monk-check ((r monk-launchd-resource) (m monk-machine))
  (let ((changes nil)
        (sudo (oref r daemon)))
    (when (oref r plist)
      (unless (equal (monk-launchd-plist (oref r name) (oref r plist))
                     (monk-file-read m (monk--launchd-path r) sudo))
        (setq changes (plist-put changes :content t))))
    (let ((loaded (monk--launchd-loaded-p r m)))
      (unless (eq (and loaded t) (and (oref r loaded) t))
        (setq changes (plist-put changes :loaded (list loaded (oref r loaded))))))
    changes))

(cl-defmethod monk-diff ((r monk-launchd-resource) (m monk-machine) changes)
  (when (plist-get changes :content)
    (list (monk-diff-content (monk-file-read m (monk--launchd-path r) (oref r daemon))
                             (monk-launchd-plist (oref r name) (oref r plist))
                             (monk--launchd-path r)))))

(cl-defmethod monk-repair ((r monk-launchd-resource) (m monk-machine) changes)
  (let* ((sudo (oref r daemon))
         (domain (monk--launchd-domain r m))
         (path (monk-machine-local-path (monk-machine-path m (monk--launchd-path r) sudo)))
         (notes nil))
    (when (plist-get changes :content)
      ;; launchd reads the file at load: write, then reload below.
      (monk-file-write m (monk--launchd-path r) (monk-launchd-plist (oref r name) (oref r plist)) sudo)
      (push "wrote plist" notes)
      (cond
       ((monk--launchd-own-job-p r m)
        ;; booting out this job would kill the agent that runs the repair
        (push "this agent's own job: the new plist applies at its next start" notes)
        (setf (plist-get changes :loaded) nil))
       ((monk--launchd-loaded-p r m)
        (monk--launchd-bootout r m)
        (setf (plist-get changes :loaded) (list nil (oref r loaded))))))
    (when (plist-get changes :loaded)
      (if (oref r loaded)
          (progn (monk-exec-string m "launchctl" "bootstrap" domain path :sudo sudo)
                 (push "loaded" notes))
        (monk--launchd-bootout r m)
        (push "unloaded" notes)))
    (string-join (nreverse notes) ", ")))

(cl-defmethod monk-resource-paths ((r monk-launchd-resource))
  (list (monk--launchd-path r)))

(monk-define-resource monk-launchd monk-launchd-resource
  "Ensure launchd job LABEL: its plist file and its loaded state."
  ((label :type string :doc "The job label, for example org.monk.agent."))
  ((plist :type alist :doc "The job as an alist; see `monk-launchd-plist'.  Nil: file not managed.")
   (loaded :type boolean :default t)
   (daemon :type boolean :doc "A system daemon under /Library/LaunchDaemons, else a user agent.")))

;;;; service: generic over the machine's service manager

(defun monk-service (name &rest args)
  "Ensure service NAME through the machine's service manager.
Dispatches on the `service-mgr' fact: systemd gives `monk-systemd-unit'
\(NAME gets .service when it has no suffix), launchd gives
`monk-launchd' (NAME is the label).  ARGS: :enabled :started for
systemd, :loaded :plist for launchd, :user-unit or :daemon, and common
keys; keys the other manager does not take are dropped.  Ansible's
`service'."
  (let ((manager (monk-machine-fact (monk-current-machine) 'service-mgr))
        (rest (copy-sequence args)))
    (pcase manager
      ("systemd"
       (cl-remf rest :loaded) (cl-remf rest :plist) (cl-remf rest :daemon)
       (apply #'monk-systemd-unit
              (if (string-match-p "\\." name) name (concat name ".service"))
              rest))
      ("launchd"
       (cl-remf rest :enabled) (cl-remf rest :started) (cl-remf rest :user-unit) (cl-remf rest :content)
       (when (plist-member rest :started)
         (setq rest (plist-put rest :loaded (plist-get rest :started))))
       (apply #'monk-launchd name rest))
      (_ (apply #'monk-unsupported name
                (format "service: no supported service manager (service-mgr is %s)" manager)
                (monk--common-initargs args))))))

;;;; processes

(defconst monk-pgrep-program "pgrep"
  "The process finder.  procps on Linux, BSD pgrep on macOS; the flags
used here (-x, -f, -u) mean the same on both.")

(cl-defun monk-process-running-p (m pattern &key exact user)
  "Return non-nil when a process matching PATTERN runs on M.
PATTERN is a regexp over the full command line (`pgrep -f'), so a
path or an argument selects one program among several with the same
name.  With EXACT, PATTERN must equal the process name (`pgrep -x').
USER limits the search to that user's processes.  Salt's `ps.pgrep'."
  (let ((args (append (and exact '("-x"))
                      (and (not exact) '("-f"))
                      (and user (list "-u" user))
                      (list "--" pattern))))
    (monk-exec-ok-p (apply #'monk-exec m monk-pgrep-program args))))

;;;; app: a macOS application bundle, running or not

(defconst monk-app-directory "/Applications/"
  "Where a bundle named NAME.app is looked for when no path is given.")

(defclass monk-app-resource (monk-resource)
  ((state :initarg :state
          :initform 'running
          :documentation "`running' or `stopped'.")
   (path :initarg :path
         :initform nil
         :documentation "The bundle; nil means `monk-app-directory'/NAME.app.")
   (background :initarg :background
               :initform t
               :documentation "Open without taking focus (`open -g')."))
  "A macOS application NAME, running or stopped.
Running is decided by a process whose command line starts inside the
bundle, so helpers of another app with the same binary name do not
count.  Repair opens the bundle with `open' or quits it with
`osascript', which lets the app save its state.")

(defun monk-app-bundle (r)
  "Return the bundle path of app R."
  (or (oref r path) (format "%s%s.app" monk-app-directory (oref r name))))

(defun monk-app-running-p (r m)
  "Non-nil when a process of app R's bundle runs on M."
  (monk-process-running-p m (concat "^" (regexp-quote (monk-app-bundle r)) "/")))

(cl-defmethod monk-resource-skip-reason ((r monk-app-resource) (m monk-machine))
  "An app that is not installed is skipped, not failed: brew may bring
it later in the same run, and the next pass finds it."
  (or (cl-call-next-method)
      (and (not (file-directory-p (monk-machine-path m (monk-app-bundle r))))
           (format "%s is not installed" (monk-app-bundle r)))))

(cl-defmethod monk-check ((r monk-app-resource) (m monk-machine))
  (let ((running (monk-app-running-p r m)))
    (pcase (oref r state)
      ('running (and (not running) (list :open (monk-app-bundle r))))
      ('stopped (and running (list :quit (oref r name))))
      (other (signal 'monk-resource-error
                     (list (format "app %s: :state must be running or stopped, not %S"
                                   (oref r name) other)))))))

(cl-defmethod monk-repair ((r monk-app-resource) (m monk-machine) changes)
  (cond
   ((plist-get changes :open)
    (let ((exec (apply #'monk-exec m "open"
                       (append (and (oref r background) '("-g"))
                               (list (plist-get changes :open))))))
      (unless (monk-exec-ok-p exec)
        (signal 'monk-exec-error
                (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                      (string-trim (monk-exec-output exec)))))
      (format "opened %s" (plist-get changes :open))))
   ((plist-get changes :quit)
    (let ((exec (monk-exec m "osascript" "-e"
                           (format "quit app %S" (plist-get changes :quit)))))
      (unless (monk-exec-ok-p exec)
        (signal 'monk-exec-error
                (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                      (string-trim (monk-exec-output exec)))))
      (format "quit %s" (plist-get changes :quit))))))

(monk-define-resource monk-app monk-app-resource
  "Ensure the macOS application NAME is running or stopped."
  ((name :type string :doc "The application, as in NAME.app."))
  ((state :type symbol :default running :choices (running stopped))
   (path :type path :doc "The bundle, when it is not /Applications/NAME.app.")
   (background :type boolean :default t :doc "Open without taking focus."))
  :classes (darwin))

;;;; command

(defclass monk-command-resource (monk-resource)
  ((program :initarg :program :type string)
   (args :initarg :args :initform nil)
   (creates :initarg :creates
            :initform nil
            :documentation "Path.  When it exists, the command is kept.")
   (unless-command :initarg :unless-command
                   :initform nil
                   :documentation "List (PROGRAM . ARGS).  Zero exit means kept.")
   (verify :initarg :verify
           :initform nil
           :documentation "After the command ran: a list (PROGRAM . ARGS) that must exit
zero, or a function of the machine that returns nil when all is well
and a reason string otherwise.  Salt's check_cmd.  A non-zero exit or
a reason fails the resource, with the output as the comment.")
   (changed-when :initarg :changed-when
                 :initform nil
                 :documentation "Decides `repaired' against `kept' from the command's own output.
A function of the `monk-exec', or a CELL form over (rc), (stdout),
(stderr).  The command then runs on every pass, as a query, and its
result is what the predicate says.  Ansible's changed_when.")
   (failed-when :initarg :failed-when
                :initform nil
                :documentation "Decides failure instead of the exit code.  Same forms as
`changed-when'.  Ansible's failed_when.")
   (timeout :initarg :timeout
            :initform nil
            :documentation "Seconds the command may run; nil means `monk-exec-timeout'.
For a build that takes longer than the limit meant for stuck transfers."))
  "A command that runs unless CREATES exists or UNLESS-COMMAND succeeds.
Without either guard the command is always kept and runs only as a
watch action, so `:watch' makes it a handler in the Ansible sense.
With CHANGED-WHEN it runs every pass and reports what the predicate
decides.")

(defun monk-command-predicate (predicate exec)
  "Evaluate PREDICATE against EXEC, a `monk-exec'.  Return non-nil when it holds.
PREDICATE is a function of EXEC, or a CELL form where (rc) is the exit
code, (stdout) the output, and (stderr) the same output, because
Monk merges the streams."
  (cond
   ((functionp predicate) (funcall predicate exec))
   (t (let ((rc (monk-exec-exit-code exec))
            (out (string-trim (monk-exec-output exec))))
        (monk-cell-eval-with predicate
                             `((rc . ,rc) (stdout . ,out) (stderr . ,out)))))))

(cl-defmethod monk-check ((r monk-command-resource) (m monk-machine))
  (cond
   ;; A query command runs every pass; the predicate decides after.
   ((oref r changed-when)
    (list :run (cons (oref r program) (oref r args)) :query t))
   ((and (null (oref r creates)) (null (oref r unless-command)))
    nil)
   ((and (oref r creates)
         (file-exists-p (monk-machine-path m (oref r creates) (oref r sudo))))
    nil)
   ((and (oref r unless-command)
         (monk-exec-ok-p (apply #'monk-exec m (car (oref r unless-command))
                                (append (cdr (oref r unless-command))
                                        (list :sudo (oref r sudo))))))
    nil)
   (t (list :run (cons (oref r program) (oref r args))))))

(cl-defmethod monk-repair ((r monk-command-resource) (m monk-machine) _changes)
  (let* ((exec (apply #'monk-exec m (oref r program)
                      (append (oref r args)
                              (list :sudo (oref r sudo))
                              (and (oref r timeout) (list :timeout (oref r timeout))))))
         (output (string-trim (monk-exec-output exec)))
         (failed (if (oref r failed-when)
                     (monk-command-predicate (oref r failed-when) exec)
                   (not (monk-exec-ok-p exec)))))
    (when failed
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (if (oref r failed-when)
                        (format "failed-when held: %s" (truncate-string-to-width output 200))
                      output))))
    (when (and (oref r changed-when)
               (not (monk-command-predicate (oref r changed-when) exec)))
      ;; Ran, nothing changed: tell the runner to record kept.
      (signal 'monk-command-unchanged
              (list (if (string-empty-p output) "ran, unchanged"
                      (truncate-string-to-width output 200)))))
    (if (string-empty-p output) "ran" (truncate-string-to-width output 200))))

(cl-defmethod monk-default-watch-action ((_r monk-command-resource))
  'run)

(cl-defmethod monk-action ((r monk-command-resource) (m monk-machine) action)
  (pcase action
    ('run (monk-repair r m nil))
    (_ (cl-call-next-method))))

(cl-defmethod monk-resource-paths ((r monk-command-resource))
  (and (oref r creates) (list (oref r creates))))

(cl-defmethod monk-resource-verify ((r monk-command-resource) (m monk-machine))
  "Run the :verify of R on M after a repair.  Return nil or a reason."
  (pcase (oref r verify)
    ('nil nil)
    ((and (pred functionp) fn) (funcall fn m))
    (`(,program . ,arguments)
     (let ((exec (apply #'monk-exec m program
                        (append arguments (list :sudo (oref r sudo))))))
       (unless (monk-exec-ok-p exec)
         (format "%s exited %d: %s" program (monk-exec-exit-code exec)
                 (string-trim (monk-exec-output exec))))))
    (other (format ":verify must be a function or (PROGRAM . ARGS), not %S" other))))

(monk-define-resource monk-command monk-command-resource
  "Ensure the effect of PROGRAM.
Without :creates, :unless, or :changed-when the command is always kept
and runs only as a watch action, so with :watch it is a handler."
  ((name :type string :doc "Identifies the resource.")
   (program :type string :doc "The program."))
  ((args :type list :doc "Arguments.")
   (creates :type path :doc "When this path exists, the command is kept.")
   (unless :type list :slot unless-command :doc "(PROGRAM . ARGS); zero exit means kept.")
   (verify :type any :doc "(PROGRAM . ARGS) that must exit zero after the command, or a function of the machine that returns nil or a reason.")
   (changed-when :type any :doc "Function of the exec, or CELL over (rc) (stdout) (stderr): the command runs every pass and is repaired only when this holds.")
   (failed-when :type any :doc "Function of the exec, or CELL over (rc) (stdout) (stderr): replaces the exit-code rule.")
   (timeout :type integer :doc "Seconds the command may run; `monk-exec-timeout' unless given."))
  :exclusive ((changed-when creates) (changed-when unless)))

(monk-note-load 'monk-system)
(provide 'monk-system)
;;; monk-system.el ends here
