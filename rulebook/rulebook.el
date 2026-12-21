;;; rulebook.el --- A complete Monk policy for a fleet of personal machines  -*- lexical-binding: t; -*-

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

;; The monk follows the rulebook in its monastery.
;;
;; The rulebook is this directory: a policy for the machines one person
;; uses, laptops and servers, Macs and Linux boxes, written as rules.
;; A rule is one file under rules/ that prescribes one thing: the
;; dotfiles, the packages, the system files, the checkouts, the Emacs
;; build, the ssh agent, the sync of files to hosts that have no
;; checkout.  Every rule reads what it needs from `monastery-*'
;; variables and does nothing when they are empty.
;;
;; The monastery is a directory of your own, outside this repository
;; and private: the data the rules apply on your machines.  It holds
;; `monastery.el' (the rules in force and site-wide settings), the
;; inventory, the projects, the dotfile table, the package lists, and
;; any rules of your own under its rules/.  `monastery.example/' beside
;; this directory is a small complete one to copy.  The rulebook finds
;; the monastery through `$MONASTERY', else `rulebook-monastery-directory',
;; else ~/.config/monk/monastery.
;;
;; Three policies, two scopes (see Scopes in monk.el):
;;
;;   `rulebook-policy/user'  what runs as the login user: every rule's
;;                           `rule-NAME' function
;;   `rulebook-policy/sudo'  what escalates: every rule's `rule-NAME-sudo'
;;   `rulebook-policy/all'   both, for the agent
;;
;; A rule file defines one or both of `rule-NAME' and `rule-NAME-sudo',
;; each a function of the machine that adds resources, and provides
;; the feature `rule-NAME'.  `monastery-rules' names the rules in
;; force, in the order they run; a name is looked up first under the
;; monastery's rules/, then under the rulebook's, so a private rule
;; can replace a shipped one.
;;
;; In a session:
;;
;;   (rulebook-plan)             ; dry run of the user policy on this host, opens *monk*
;;   (rulebook-plan-sudo)        ; the sudo policy
;;   (rulebook-check)            ; compile only, no connection; *monk-check*
;;   (rulebook-plan-tags '(zsh)) ; the resources tagged zsh and their requisites
;;   (rulebook-watch)            ; enforce this host; drift plans appear in *monk*
;;   (rulebook-plan 'home)       ; plan a whole inventory group as one graph
;;   (rulebook-reload)           ; reload the rulebook, the monastery, and Monk
;;
;; From a shell:
;;
;;   MONASTERY=~/monastery `emacs --batch' -L monk/lisp -L monk/rulebook \
;;       -l rulebook -f rulebook-batch         # converge this host once
;;       ... -f rulebook-local-agent           # loop: converge, watch, converge hourly
;;
;; `rulebook-install-local-agent' plans the launchd job or the systemd
;; user units that run `rulebook-local-agent' at login.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'monk)
(require 'monk-file)
(require 'monk-system)
(require 'monk-package)
(require 'monk-inventory)
(require 'monk-dev)
(require 'monk-detach)
(require 'monk-cell)
(require 'vc-git)

(defgroup rulebook nil
  "A complete Monk policy, parameterized by a monastery."
  :group 'monk
  :prefix "rulebook-")

;; libraries the commands load on demand
(declare-function monk-ui-check-policy "monk-ui" (machines policy &rest options))
(declare-function monk-ui-query "monk-ui" (text &optional machines))
(declare-function monk-watch-start "monk-watch" (machines policy &rest options))
(declare-function monk-reload "monk-reload" (&optional verbose))
(declare-function monk-dev-edit "monk-dev-edit" (variable file))
(declare-function monk-agent-main "monk-agent" (&optional policy))
(declare-function monk-agent-launchd-units "monk-agent" (&rest args))
(declare-function monk-agent-units "monk-agent" (&rest args))
(defvar monk-ui-query-history)
(defvar monk-agent-policy-file)
(defvar monk-agent-policy-directories)
(defvar monk-agent-policy-repo)
(defvar monk-agent-policy-submodule)
(defvar monk-agent-emacs)
(defvar monk-agent-load-path)
(defvar monk-agent-full-interval)

;;;; Where things are

(defconst rulebook-directory
  (file-name-as-directory
   (file-name-directory (or load-file-name buffer-file-name (locate-library "rulebook"))))
  "The directory of this file: rules/ and files/ are under it.")

(defconst rulebook-monastery-environment-variable "MONASTERY"
  "The environment variable that names the monastery directory.")

(defconst rulebook-monastery-default-directory "~/.config/monk/monastery"
  "Where the monastery is when nothing names it.")

(defconst rulebook-monastery-file "monastery.el"
  "The file every monastery has: the rules in force and site-wide settings.")

(defconst rulebook-monastery-data-files
  '("dotfiles.el" "packages.el" "system.el" "repos.el" "sync.el" "macos.el" "projects.el")
  "Files a monastery may hold beside `rulebook-monastery-file'.
Each is a `setq' of data.  Loaded in this order after it, those that
exist.")

(defconst rulebook-inventory-subdirectory "inventory.d"
  "The inventory, under the monastery: JSON fragments Monk merges by group.")

(defconst rulebook-rules-subdirectory "rules"
  "Where rule files live, under the rulebook and under a monastery.")

(defconst rulebook-files-subdirectory "files"
  "Where files installed by content live.
Under the rulebook and under a monastery alike.")

(defvar rulebook-monastery-directory nil
  "The monastery directory, when the environment does not name one.
Set it in the init file before the rulebook loads.")

(defun rulebook-monastery-directory ()
  "Return the monastery directory, with a trailing slash.
`$MONASTERY' wins, then `rulebook-monastery-directory', then
`rulebook-monastery-default-directory'."
  (file-name-as-directory
   (expand-file-name
    (or (let ((env (getenv rulebook-monastery-environment-variable)))
          (and env (not (string-empty-p env)) env))
        rulebook-monastery-directory
        rulebook-monastery-default-directory))))

(defun rulebook-monastery-file (name)
  "Return the path of NAME under the monastery."
  (concat (rulebook-monastery-directory) name))

(defun rulebook-file (name)
  "Return the path of file NAME under files/.
The monastery's when it has it, else the rulebook's.
Nil when neither has it.  Read on the controller: a resource that
installs it by content (`monk-file :source') works on any machine."
  (seq-find #'file-exists-p
            (list (concat (rulebook-monastery-directory) rulebook-files-subdirectory "/" name)
                  (concat rulebook-directory rulebook-files-subdirectory "/" name))))

;;;; Site-wide settings every rule may read
;;
;; `monastery.el' sets these; the defaults are for a monastery that
;; says nothing.  Data the rules own (the dotfile table, the package
;; lists) is declared in the rule that reads it, with the same shape:
;; a `defvar' here, a `setq' in the monastery's data file.

(defvar monastery-rules nil
  "The rules in force, in the order they run.
Each entry is a symbol, naming rules/NAME.el under the monastery or
the rulebook, or (NAME :when GUARD) to run the rule on the machines
where GUARD, a CELL form or a CEL string, is true: a dotfiles rule
that stays off a machine fed by rsync, a build rule for one class.")

(defvar monastery-leader-class 'leader
  "The inventory class of the one machine that keeps the reference copies.
Repositories with no `:all' and no `:only' are cloned there alone;
rsync sources live there.  The inventory gives a machine the class with
a variable of that name set to t.")

(defvar monastery-ssh-class 'mine
  "The class of machines that hold the ssh key for the remotes.
Elsewhere a git URL over ssh is rewritten to https for cloning, see
`rulebook-https-repo'.")

(defvar monastery-dotfiles-root "~/dotfiles"
  "The checkout the dotfile table points into, on every machine.
`~' is each machine's home.")

(defvar monastery-emacs-setup-file "~/.emacs.d/early-init.el"
  "The file the child Emacs loads before it reads the package state.
See `monk-updates-emacs-setup-file'.")

(defvar monastery-updates-exclude nil
  "Package names, as regexps, that pending-update checks leave out.
See `monk-updates-exclude'.")

(defvar monastery-state-directory nil
  "Where a machine's agent keeps Monk's state: (GUARD . DIRECTORY) entries.
The first GUARD, a CELL form or a CEL string, that holds for the
machine names its directory; it goes into the agent's environment as
$MONK_HOME.  Nil, or no match, leaves Monk's default under the home.
For a home on a network share that several machines mount, a
directory on local disk, the same string on each, keeps their
agents' pids, sockets, ledgers and load-path files apart.")

(defun rulebook-state-directory-for (machine)
  "Return the state directory `monastery-state-directory' names for MACHINE.
Nil when no entry holds."
  (cdr (seq-find (lambda (entry) (monk-cell-eval machine (monk-cell-guard (car entry))))
                 monastery-state-directory)))

;;;; Loading the monastery

(defvar rulebook--monastery-loaded nil
  "The monastery directory the last `rulebook-load-monastery' read, or nil.")

(defun rulebook-load-monastery ()
  "Load the monastery: `monastery.el', the data files, the inventory.
Signal when the directory or its `monastery.el' is missing: a rulebook
without a monastery has nothing to apply.  Every file is loaded by
path, so the agent's stale check and `rulebook-reload' see edits."
  (let* ((directory (rulebook-monastery-directory))
         (main (concat directory rulebook-monastery-file)))
    (unless (file-directory-p directory)
      (error "Rulebook: no monastery at %s (set %s or `rulebook-monastery-directory')"
             (abbreviate-file-name directory) rulebook-monastery-environment-variable))
    (unless (file-exists-p main)
      (error "Rulebook: %s has no %s" (abbreviate-file-name directory) rulebook-monastery-file))
    ;; children of this process (a detached build, a child Emacs the
    ;; package check runs) find the same monastery, and so does a
    ;; detached job's script run again from a shell
    (setenv rulebook-monastery-environment-variable (directory-file-name directory))
    (add-to-list 'monk-detach-environment-variables rulebook-monastery-environment-variable)
    (load main nil t)
    (dolist (name rulebook-monastery-data-files)
      (let ((file (concat directory name)))
        (when (file-exists-p file)
          (load file nil t))))
    ;; the inventory lives with the data
    (let ((inventory (concat directory rulebook-inventory-subdirectory "/")))
      (setq monk-inventory-path inventory)
      (unless (monk-inventory-load inventory)
        (error "Rulebook: no inventory at %s" (abbreviate-file-name inventory))))
    ;; what the rules told Monk about packages
    (setq monk-updates-emacs-setup-file monastery-emacs-setup-file
          monk-updates-exclude monastery-updates-exclude)
    ;; the agent reloads the monastery's files when they change, as it
    ;; does the rulebook's: both are policy-side directories
    (when (boundp 'monk-agent-policy-directories)
      (add-to-list 'monk-agent-policy-directories directory))
    (setq rulebook--monastery-loaded directory)))

;;;; Rules

(defun rulebook-rule-file (name)
  "Return the file of rule NAME.
The monastery's rules/ is searched first, then the rulebook's.
Nil when neither has it."
  (let ((file (format "%s/%s.el" rulebook-rules-subdirectory name)))
    (seq-find #'file-exists-p
              (list (concat (rulebook-monastery-directory) file)
                    (concat rulebook-directory file)))))

(defun rulebook-rule-function (name scope)
  "Return the function of rule NAME for SCOPE, `user' or `sudo'.
Nil when the rule has none for SCOPE."
  (let ((symbol (intern (format "rule-%s%s" name (if (eq scope 'sudo) "-sudo" "")))))
    (and (fboundp symbol) symbol)))

(defun rulebook-load-rule (name)
  "Load the file of rule NAME by path; signal when there is none.
By path and not by feature: the monastery's rules/ is not on
`load-path', and an edited rule must win over a stale compiled copy.
Return the file."
  (let ((file (rulebook-rule-file name)))
    (unless file
      (error "Rulebook: no rule called %s under %s or %s" name
             (abbreviate-file-name (rulebook-monastery-directory)) (abbreviate-file-name rulebook-directory)))
    (load file nil t)
    (unless (rulebook-rule-loaded-p name)
      (error "Rulebook: %s defines neither rule-%s nor rule-%s-sudo" (abbreviate-file-name file) name name))
    file))

(defun rulebook-rule-name (entry)
  "Return the rule name of ENTRY of `monastery-rules'.
ENTRY is a symbol or (NAME . PLIST)."
  (if (consp entry) (car entry) entry))

(defun rulebook-rule-guard (entry)
  "Return the :when guard of ENTRY of `monastery-rules', or nil for none."
  (and (consp entry) (plist-get (cdr entry) :when)))

(defun rulebook-rule-names ()
  "Return the names of the rules in force, in order."
  (mapcar #'rulebook-rule-name monastery-rules))

(defun rulebook-rule-in-force-p (name)
  "Return non-nil when a rule called NAME is in `monastery-rules'.
Guarded or not."
  (and (memq name (rulebook-rule-names)) t))

(defun rulebook-rule-applies-p (entry machine)
  "Return non-nil when ENTRY of `monastery-rules' runs on MACHINE.
No guard, or a true one."
  (let ((guard (rulebook-rule-guard entry)))
    (or (null guard)
        (and (monk-cell-eval machine (monk-cell-guard guard)) t))))

(defun rulebook-load-rules ()
  "Load every rule in `monastery-rules'.  Return their files, in order."
  (mapcar #'rulebook-load-rule (rulebook-rule-names)))

(defun rulebook-rule-loaded-p (name)
  "Return non-nil when rule NAME has a function for either scope."
  (or (rulebook-rule-function name 'user) (rulebook-rule-function name 'sudo)))

(defun rulebook-run-rules (machine scope)
  "Call the SCOPE function of every rule in force for MACHINE, in order.
Inside a policy.  A rule with no function for SCOPE is passed over, and
so is one whose :when guard is false on MACHINE.
A rule with no function at all is loaded first: `monastery-rules' can
gain a name while the agent runs, and the agent's stale check reloads
only files it saw load before, so the first compile that meets the
name loads the file, which puts it under that check from then on."
  (dolist (entry monastery-rules)
    (let ((name (rulebook-rule-name entry)))
      (unless (rulebook-rule-loaded-p name)
        (rulebook-load-rule name))
      (when (rulebook-rule-applies-p entry machine)
        (let ((function (rulebook-rule-function name scope)))
          (when function
            (funcall function machine)))))))

;;;; Helpers rules share

(defun rulebook-state-directory ()
  "Return Monk's state directory on this machine, as a resource name.
`monk-home-directory', so $MONK_HOME moves it: the agent's ledger, the
load-path file, and what rules install (a wrapper, an install script)
go together.  `~/' form where it is under the home, so a name reads
the same on every machine without a setting."
  (abbreviate-file-name (directory-file-name (monk-home-directory))))

(defvar monk--compile-resources)

(defun rulebook-state-directory-resource ()
  "Add the `monk-directory' for `rulebook-state-directory' once per compile.
Return its name, for a `:require'.  Several rules install files there;
a second resource of the same name would fail the compile."
  (let ((directory (rulebook-state-directory)))
    (unless (seq-find (lambda (r) (equal (oref r name) directory)) monk--compile-resources)
      (monk-directory directory :tags '(monk)))
    directory))

(defun rulebook-state-file (name)
  "Return the path of NAME under `rulebook-state-directory'.
The form a resource name takes."
  (concat (rulebook-state-directory) "/" name))

(defun rulebook-https-repo (repo)
  "Rewrite ssh REPO to https, for hosts without the deploy key.
GitHub and GitLab: `git@HOST:PATH.git' is `https://HOST/PATH.git'.
Savannah: `USER@git.sv.gnu.org:/srv/git/PATH.git' is anonymous at
`https://git.savannah.gnu.org/git/PATH.git'."
  (cond
   ((string-match "\\`[^@]+@git\\.sv\\.gnu\\.org:/srv/git/\\(.+\\.git\\)\\'" repo)
    (format "https://git.savannah.gnu.org/git/%s" (match-string 1 repo)))
   ((string-match "\\`git@\\([^:]+\\):\\(.+\\.git\\)\\'" repo)
    (format "https://%s/%s" (match-string 1 repo) (match-string 2 repo)))
   (t repo)))

(defun rulebook-repo-url (machine repo)
  "Return REPO as MACHINE can clone it.
As given where the ssh key is, else over https."
  (if (monk-class-p machine monastery-ssh-class) repo (rulebook-https-repo repo)))

(defun rulebook-classes (machine)
  "Return the class flags the rules branch on for MACHINE, as a plist.
:leader, :ssh (holds the key), :darwin, :linux, :debian, :ubuntu, :raspbian."
  (list :leader (monk-class-p machine monastery-leader-class)
        :ssh (monk-class-p machine monastery-ssh-class)
        :darwin (monk-class-p machine 'darwin)
        :linux (monk-class-p machine 'linux)
        :debian (monk-class-p machine 'debian)
        :ubuntu (monk-class-p machine 'ubuntu)
        :raspbian (monk-class-p machine 'raspbian)))

(defvar monastery-projects nil
  "The projects: (NAME REMOTE CHECKOUT...) entries.
See the Projects section of monk-dev.el.
Set by projects.el in the monastery, which `rulebook-projects-edit' writes.")

(defun rulebook-project-checkout (machine path)
  "Return the checkout plist of `monastery-projects' at PATH on MACHINE.
Nil when there is none."
  (seq-find (lambda (c) (equal (plist-get c :path) path))
            (monk-dev-checkouts monastery-projects machine)))

(defun rulebook-project-path (machine project)
  "Return the path of the first checkout of PROJECT on MACHINE, or nil."
  (plist-get (seq-find (lambda (c) (equal (plist-get c :project) project))
                       (monk-dev-checkouts monastery-projects machine))
             :path))

(defun rulebook-self ()
  "Return this host's machine from the inventory."
  (car (monk-inventory-select monk-inventory-self)))

;;;; Policies

(defun rulebook-policy/user (m)
  "Everything that runs as the login user on M.
Every rule's user part, in order."
  (rulebook-run-rules m 'user))

(defun rulebook-policy/sudo (m)
  "Everything that escalates with sudo on M: every rule's sudo part, in order.
Kept apart from the user policy so a plan of it never opens a sudo
connection, and a machine where you are not in sudoers is never
asked for a password."
  (rulebook-run-rules m 'sudo))

(defun rulebook-policy/all (m)
  "Both policies for M: the sudo part first, then the user part.
For the agent, which runs as you and takes the sudo hop where needed."
  (rulebook-policy/sudo m)
  (rulebook-policy/user m))

(defvar monk-batch-policy #'rulebook-policy/all
  "The agent applies both policies: the sudo part through the hop, as you.")

;;;; Commands

;;;###autoload
(defun rulebook-plan (&optional selector)
  "Plan the user policy on SELECTOR, default this host, and show it in *monk*.
Press a in *monk* to apply.  No sudo hop is opened."
  (interactive)
  (monk-run-report
   (monk-plan (monk-inventory-select (or selector monk-inventory-self)) #'rulebook-policy/user)))

;;;###autoload
(defun rulebook-plan-sudo (&optional selector)
  "Plan the sudo policy on SELECTOR, default this host, and show it in *monk*.
Every resource here goes through the sudo hop; on a machine without
NOPASSWD, TRAMP asks for the password once."
  (interactive)
  (monk-run-report
   (monk-plan (monk-inventory-select (or selector monk-inventory-self)) #'rulebook-policy/sudo)))

;;;###autoload
(defun rulebook-check (&optional selector)
  "Compile both policies for SELECTOR, default this host, with no connection.
Shows *monk-check*: every resource with its tags, compile errors, and
requisites that resolve to nothing.  Run it after an edit and before
a plan; it never touches a machine."
  (interactive)
  (require 'monk-ui)
  (monk-ui-check-policy (monk-inventory-select (or selector monk-inventory-self)) #'rulebook-policy/all))

;;;###autoload
(defun rulebook-plan-tags (tags)
  "Plan the user policy on this host for the resources tagged TAGS only.
TAGS is read as a space-separated list.  Requisites of a selected
resource still run; everything else reports skipped."
  (interactive (list (mapcar #'intern (split-string (read-string "Tags: ") nil t))))
  (monk-run-report
   (monk-plan (monk-inventory-select monk-inventory-self) #'rulebook-policy/user :tags tags)))

;;;###autoload
(defun rulebook-watch (&optional selector)
  "Watch the managed paths on SELECTOR, default this host, and react to drift.
Assisted by default: a drift plan opens in *monk* and waits for a.
W in *monk* switches to autopilot."
  (interactive)
  (require 'monk-watch)
  (monk-watch-start (monk-inventory-select (or selector monk-inventory-self)) #'rulebook-policy/user))

;;;###autoload
(defun rulebook-query (guard)
  "Show which inventory machines match GUARD, a CEL string or CELL form.
Machines other than this host have no facts until g gathers them
over ssh, so a guard on facts shows `?' for them at first."
  (interactive
   (list (read-string "Guard (CEL, or CELL in parentheses): "
                      "'darwin' in classes" 'monk-ui-query-history)))
  (require 'monk-ui)
  (monk-gather-facts (rulebook-self))
  (monk-ui-query guard))

;;;###autoload
(defun rulebook-projects-edit ()
  "Edit the monastery's projects in *monk-projects*; `s' writes projects.el."
  (interactive)
  (require 'monk-dev-edit)
  (monk-dev-edit 'monastery-projects (rulebook-monastery-file "projects.el")))

;;;###autoload
(defun rulebook-reload (&optional verbose)
  "Reload the rulebook, the rules in force, the monastery, and Monk.
Files are loaded by path, so a stale compiled copy never wins.
VERBOSE as in `monk-reload'.  Then say how many resources the user
policy compiles to on this host."
  (interactive "P")
  (require 'monk-reload)
  (monk-reload verbose)
  (load (concat rulebook-directory "rulebook.el") nil t)
  (rulebook-load-monastery)
  (rulebook-load-rules)
  (let* ((m (rulebook-self))
         (count (length (monk-compile m #'rulebook-policy/user))))
    (message "rulebook: reloaded; %d rules, %s compiles to %d resources on %s"
             (length monastery-rules) 'rulebook-policy/user count (oref m name))))

;;;; Batch entries

(defun rulebook-batch ()
  "Converge this host from the inventory once.  Exit non-zero on failure."
  (let ((runs (monk-converge-all monk-inventory-self #'rulebook-policy/all)))
    (unless (cl-every #'monk-run-ok-p runs)
      (kill-emacs 1))))

(defun rulebook-monastery-checkout ()
  "Return (REPO . SUBMODULE) for the git checkout that holds the monastery, or nil.
REPO is the work tree to pull: the superproject when the monastery is
a submodule, else the monastery's own.  SUBMODULE is then the
monastery's path inside REPO, else nil.  Nil when the monastery is
not inside a git work tree (a copy that arrived by rsync, say)."
  (condition-case nil
      (let* ((directory (rulebook-monastery-directory))
             (toplevel (monk--git-in directory "rev-parse" "--show-toplevel"))
             (super (monk--git-in directory "rev-parse" "--show-superproject-working-tree")))
        (cond ((string-empty-p toplevel) nil)
              ((string-empty-p super) (cons toplevel nil))
              (t (cons super (directory-file-name (file-relative-name toplevel super))))))
    (error nil)))

(defun rulebook-agent-prepare ()
  "Load the agent library and tell it where the monastery is.
Every batch entry that starts the agent calls this first: the
monastery loaded before the agent library did, so the directory could
not be registered then, and an agent that does not watch it would
run stale data after an edit there.  The checkout that holds the
monastery becomes `monk-agent-policy-repo', pulled before each full
converge, so a run never applies a policy its own repos rule is about
to replace; a repo the user named already stays."
  (require 'monk-agent)
  (add-to-list 'monk-agent-policy-directories (rulebook-monastery-directory))
  (unless monk-agent-policy-repo
    (pcase (rulebook-monastery-checkout)
      (`(,repo . ,submodule)
       (setq monk-agent-policy-repo repo
             monk-agent-policy-submodule submodule)))))

(defun rulebook-local-agent ()
  "Batch entry point: loop forever with the local user policy only.
No remote host, no sudo: `rulebook-policy/user' as compiled for this
host from the inventory.  Converges on start, watches for drift in
autopilot, converges in full every hour; `C-c' stops.
`rulebook-install-local-agent' makes launchd or systemd run it."
  (rulebook-agent-prepare)
  (message "rulebook: local policy only; C-c stops")
  (monk-agent-main #'rulebook-policy/user))

(defun rulebook-enroll-batch ()
  "Batch entry point: install this machine's agent as a job.
Converges `rulebook-policy/local-agent' for this machine under the
Emacs that runs this, with Monk's own directory as the load path, and
exits non-zero when that failed.  The sync rule of the machine that
pushes runs it over ssh once on a destination, when no agent answers
there; a Makefile target runs it by hand on any machine (a launchd
job on a Mac, systemd user units elsewhere)."
  (require 'monk-agent)
  ;; the inventory's machine for this host, not a bare local one: the
  ;; state directory and the classes come from the inventory
  (let* ((monk-agent-full-interval 3600)
         (run (monk-converge (rulebook-self) #'rulebook-local-agent-resources)))
    (monk-run-report run)
    (unless (monk-run-ok-p run)
      (kill-emacs 1))))

(defun rulebook-agent-environment (&optional machine)
  "Return the environment an agent job on MACHINE needs, an alist.
Where the monastery is, and the state directory when
`monastery-state-directory' names one for MACHINE."
  (let ((state (and machine (rulebook-state-directory-for machine))))
    (append (list (cons rulebook-monastery-environment-variable
                        (directory-file-name (rulebook-monastery-directory))))
            (and state (list (cons monk-home-environment-variable state))))))

(defun rulebook-policy/local-agent (m &rest keys)
  "Policy that installs the agent running `rulebook-local-agent' on M.
A launchd user agent on macOS, systemd user units elsewhere; both get
the monastery, and the state directory when M has one, in their
environment.  KEYS are common keys for the resources, such as :order."
  (require 'monk-agent)
  ;; the real path: the agent reloads this file by its real path, which
  ;; then becomes `rulebook-directory', and a unit named through a
  ;; symlink or a mount alias would differ from the one it computes
  ;; after that reload, and be rewritten once per start
  (let ((monk-agent-policy-file (file-truename (concat rulebook-directory "rulebook.el"))))
    (if (monk-class-p m 'darwin)
        ;; the library, not `load-file-name': this runs from a plan, not a load
        (apply #'monk-agent-launchd-units :policy-file monk-agent-policy-file
               :function "rulebook-local-agent"
               :environment (rulebook-agent-environment m)
               keys)
      (apply #'monk-agent-units :user t
             :function "rulebook-local-agent"
             :environment (rulebook-agent-environment m)
             keys))))

(defun rulebook-local-agent-resources (m &rest keys)
  "Add the resources of `rulebook-policy/local-agent' for M under this Emacs.
The units name the Emacs that runs this and the Monk it loaded.  The
bootstrap of an enrolled machine installs them so, and the agent they
then start, the same Emacs on the same Monk, computes the same text
from inside: the unit is rewritten only when it changed.  KEYS as
for `rulebook-policy/local-agent'."
  (let ((monk-agent-emacs (expand-file-name invocation-name invocation-directory))
        (monk-agent-load-path (file-truename (file-name-directory (locate-library "monk")))))
    (apply #'rulebook-policy/local-agent m keys)))

;;;###autoload
(defun rulebook-install-local-agent ()
  "Plan the agent for the local-only policy; `a' in *monk* installs it.
The job runs `rulebook-local-agent' at login and keeps it alive, with
the monastery named in its environment."
  (interactive)
  (require 'monk-ui)
  (require 'monk-agent)
  (let ((monk-agent-emacs (or (executable-find "emacs") monk-agent-emacs))
        (monk-agent-load-path (file-name-directory (locate-library "monk")))
        (monk-agent-full-interval 3600))
    (monk-run-report (monk-plan (rulebook-self) #'rulebook-policy/local-agent))))

;;;; Load

(provide 'rulebook)

;; The monastery and its rules load with this file, so a `-l rulebook'
;; is a complete policy and the first plan needs nothing more.  In a
;; session the variables set before the load decide where to look.
;; After the `provide': every rule `require's this file, and a require
;; of a feature still loading would load it again.
(rulebook-load-monastery)
(rulebook-load-rules)

;;; rulebook.el ends here
