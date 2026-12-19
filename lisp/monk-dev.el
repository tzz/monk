;;; monk-dev.el --- Development and testbed checkouts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov

;; Author: Teodor Zlatanov <tzz@lifelogs.com>
;; Keywords: tools, vc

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

;; The checkouts you work in.  One machine is where the code is
;; written (development); others run it (testbeds).  Both hold the
;; same projects, on branches that may differ, and the work flows both
;; ways: the development machine pushes, the testbeds pull, and a fix
;; made on a testbed goes back the same road.
;;
;; A project is a remote and its checkouts, one per machine class:
;;
;;   ("efrit" "git@github.com:steveyegge/efrit.git"
;;    (development "~/ai_workspace/source/efrit" "tzz/pr" :load-path "lisp")
;;    (testbed "~/source/emacs/efrit" "tzz/pr" :load-path "lisp"
;;             :after ("make compile")))
;;
;; `monk-dev-checkouts' picks the checkouts a machine has by its
;; classes, and `monk-dev-resources' turns them into `monk-checkout'
;; resources in a policy.  The resource is a `monk-git' that knows
;; the checkout is somebody's working copy:
;;
;;   - a tree with uncommitted changes is never touched: the resource
;;     is skipped with the file names in its comment;
;;   - a checkout on another branch than its own is left there, noted;
;;   - local commits are rebased onto the branch's upstream (the
;;     branch's own `remote' and `merge' configuration, else origin);
;;     a conflict aborts the rebase, the tree is as it was, and the
;;     comment says which files; a clean tree with nothing local
;;     fast-forwards;
;;   - commands in :after run in the checkout when HEAD moved: a clone,
;;     a fast-forward, a rebase, a new worktree;
;;   - :worktree-of makes the checkout with `git worktree add' from
;;     another checkout of the same project instead of a clone;
;;   - :load-path names the directories Emacs loads the project from.
;;
;; `monk-dev-load-path-file' writes those directories, for the
;; machine's own checkouts, to one Emacs Lisp file the init loads, so
;; Emacs follows the same map as Monk.
;;
;; `monk-dev-status' reads every checkout at once (one fetch each,
;; batched): branch, upstream, commits ahead and behind, uncommitted
;; files.  `monk-dev-summary-lines' says what a push would send and
;; where, UNCOMMITTED in red; `monk-dev-diff-text' is the full diff of
;; that; `monk-dev-push' pushes every checkout that is ahead and not
;; behind, and names the uncommitted files it leaves.  The agent binds
;; them to `d', `D' and `U' on its terminal; `d' in *monk* opens the
;; same in a buffer, where `D' and `U' do the rest.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'monk)
(require 'monk-system)
(require 'monk-file)
(require 'monk-sync)
;; the emacsclient that reaches the user's session, as the upgrades use it
(require 'monk-updates)

(defgroup monk-dev nil
  "Development and testbed checkouts."
  :group 'monk
  :prefix "monk-dev-")

(defcustom monk-dev-load-path-file
  (abbreviate-file-name (expand-file-name "load-path.el" (monk-home-directory)))
  "Where `monk-dev-load-path-file' writes the directories Emacs loads.
Under `monk-home-directory', so $MONK_HOME moves it with the rest of
the state; `~/.local/share/monk/load-path.el' without one.  The init
file loads it when it exists; see `monk-dev-load-path-content'."
  :type 'string)

(defcustom monk-dev-fetch-timeout 30
  "Seconds one fetch may take when `monk-dev-status' fetches first.
The d, D and U keys of the agent and the summary in *monk-dev* fetch
every checkout before they count; a forge that does not answer would
otherwise hold the agent's terminal for `monk-exec-timeout' per
checkout, with nothing on the screen.  A fetch cut short reads as
`fetch failed' in the summary."
  :type 'natnum)

(defconst monk-dev-remote "origin"
  "The remote a clone gets, and the one a branch with no configuration follows.
A branch's own `branch.NAME.remote' wins, and a push goes where
`@{push}' says: a fork that pulls from `upstream' and pushes to
`origin' is followed as git would.")

(defconst monk-dev-buffer-name "*monk-dev*"
  "The buffer `monk-dev-show' draws the checkouts in.")

(defconst monk-dev-diff-buffer-name "*monk-dev-diff*"
  "The buffer `monk-dev-show-diff' puts the diff in.")

(defconst monk-dev-uncommitted-label "UNCOMMITTED"
  "What the summary says before the files a push would leave behind.")

;;;; Projects
;;
;; A project list is data the policy owns; this is its shape:
;;
;;   (NAME REMOTE CHECKOUT...)
;;   CHECKOUT = (CLASSES PATH BRANCH . PLIST)
;;
;; CLASSES is a class symbol, a list of them, or t for every machine.
;; PATH is where the checkout lives on the machine, `~/' allowed.
;; BRANCH is the branch this checkout follows.  PLIST keys:
;;
;;   :load-path  a subdirectory or a list of them, "" for the checkout
;;               itself, that Emacs loads this project from
;;   :after      shell commands run in the checkout after HEAD moved
;;   :worktree-of PATH of another checkout of the project on the same
;;               machine; this one is made with `git worktree add'
;;   :pull       nil leaves the checkout alone on a converge; status and
;;               push still see it.  Default t.
;;   :push       nil keeps `U' off it.  Default t.
;;
;; Among a project's checkout lines, `:note TEXT' is a word about the
;; project; `monk-dev-edit' (monk-dev-edit.el) shows and keeps it.

(defun monk-dev--classes-p (classes machine)
  "Return non-nil when MACHINE has one of CLASSES, or CLASSES is t."
  (or (eq classes t)
      (seq-some (lambda (class) (monk-class-p machine class)) (ensure-list classes))))

(defun monk-dev--checkout-plist (name remote checkout)
  "Return CHECKOUT of project NAME at REMOTE as a plist, validated."
  (pcase checkout
    (`(,classes ,path ,branch . ,plist)
     (unless (and (stringp path) (not (string-empty-p path)))
       (signal 'monk-policy-error (list (format "Project %s: a checkout needs a path, got %S" name path))))
     (unless (and (stringp branch) (not (string-empty-p branch)))
       (signal 'monk-policy-error (list (format "Project %s: checkout %s needs a branch, got %S" name path branch))))
     (unless (zerop (% (length plist) 2))
       (signal 'monk-policy-error (list (format "Project %s: checkout %s has an odd property list" name path))))
     (let ((unknown (seq-remove (lambda (key) (memq key '(:load-path :after :worktree-of :pull :push)))
                                (cl-loop for (key _value) on plist by #'cddr collect key))))
       (when unknown
         (signal 'monk-policy-error (list (format "Project %s: checkout %s has unknown keys %S" name path unknown)))))
     (list :project name :remote remote :classes classes :path path :branch branch
           :load-path (ensure-list (plist-get plist :load-path))
           :after (plist-get plist :after)
           :worktree-of (plist-get plist :worktree-of)
           :pull (if (plist-member plist :pull) (plist-get plist :pull) t)
           :push (if (plist-member plist :push) (plist-get plist :push) t)))
    (_ (signal 'monk-policy-error (list (format "Project %s: bad checkout %S" name checkout))))))

(defun monk-dev-project-parts (project)
  "Return (NAME REMOTE NOTE CHECKOUTS) of PROJECT, or signal `monk-policy-error'.
After NAME and REMOTE a project holds checkout lines, and may hold
`:note TEXT', a word about the project that the editor shows and
keeps; the pairs may come in any order."
  (pcase project
    (`(,name ,remote . ,rest)
     (unless (and (stringp name) (not (string-empty-p name)) (stringp remote))
       (signal 'monk-policy-error (list (format "Bad project entry %S: (NAME REMOTE CHECKOUT...)" project))))
     (let ((note nil) (checkouts nil))
       (while rest
         (cond
          ((eq (car rest) :note)
           (unless (stringp (cadr rest))
             (signal 'monk-policy-error (list (format "Project %s: :note must be a string" name))))
           (setq note (cadr rest) rest (cddr rest)))
          ((keywordp (car rest))
           (signal 'monk-policy-error (list (format "Project %s: unknown key %S" name (car rest)))))
          (t (push (pop rest) checkouts))))
       (list name remote note (nreverse checkouts))))
    (_ (signal 'monk-policy-error (list (format "Bad project entry %S: (NAME REMOTE CHECKOUT...)" project))))))

(defun monk-dev-checkouts (projects machine)
  "Return the checkouts of PROJECTS that MACHINE has, as plists, in order.
PROJECTS is a list of (NAME REMOTE CHECKOUT...); see the Projects
section.  A plist has :project, :remote, :classes, :path, :branch,
:load-path, :after, :worktree-of, :pull and :push."
  (let ((out nil))
    (dolist (project projects)
      (pcase-let ((`(,name ,remote ,_note ,checkouts) (monk-dev-project-parts project)))
        (dolist (checkout checkouts)
          (let ((plist (monk-dev--checkout-plist name remote checkout)))
            (when (monk-dev--classes-p (plist-get plist :classes) machine)
              (push plist out))))))
    (nreverse out)))

(defun monk-dev-validate-projects (projects)
  "Signal `monk-policy-error' when PROJECTS is not a well-formed project list.
Return PROJECTS."
  (dolist (project projects)
    (pcase-let ((`(,name ,remote ,_note ,checkouts) (monk-dev-project-parts project)))
      (dolist (checkout checkouts)
        (monk-dev--checkout-plist name remote checkout))))
  projects)

;;;; The projects file
;;
;; A policy may keep its projects in a file of their own, one `setq'
;; of the policy's variable, so an editor can write it back:
;;
;;   (setq my-projects
;;         '(("efrit" "git@github.com:tzz/efrit.git"
;;            :note "my branch while the PR is open"
;;            (development "~/src/efrit" "tzz/pr" :load-path "lisp"))))
;;
;; The policy loads it with `load', so the agent's stale check sees an
;; edit and loads it again.  `monk-dev-read-projects' reads it without
;; evaluating anything; `monk-dev-write-projects' writes it.

(defun monk-dev-read-projects (file variable)
  "Return the projects in FILE, a `setq' of VARIABLE, validated.
Nil when FILE is absent.  A file that is one bare list is read as the
list.  Signal `monk-policy-error' on anything else."
  (when (file-readable-p file)
    (let ((forms (with-temp-buffer
                   (insert-file-contents file)
                   (goto-char (point-min))
                   (let ((out nil))
                     (condition-case nil
                         (while t (push (read (current-buffer)) out))
                       (end-of-file nil))
                     (nreverse out)))))
      (monk-dev-validate-projects
       (pcase forms
         (`((setq ,(pred (eq variable)) (quote ,projects))) projects)
         (`((setq ,(pred (eq variable)) ,(and projects (pred listp)))) projects)
         (`(,(and projects (pred listp) (guard (not (eq (car projects) 'setq))))) projects)
         ('nil nil)
         (_ (signal 'monk-policy-error
                    (list (format "%s: expected one (setq %s '(...)), found %d form(s)"
                                  (abbreviate-file-name file) variable (length forms))))))))))

(defun monk-dev--print-checkout (checkout)
  "Return CHECKOUT as one line of Lisp."
  (pcase-let ((`(,classes ,path ,branch . ,plist) checkout))
    (concat (format "(%S %S %S" classes path branch)
            (mapconcat (lambda (pair) (format " %S %S" (car pair) (cdr pair)))
                       (cl-loop for (key value) on plist by #'cddr collect (cons key value))
                       "")
            ")")))

(defun monk-dev-projects-text (projects variable)
  "Return PROJECTS as the text of a projects file that sets VARIABLE.
One project per block: the name and remote on the first line, the
note and each checkout on lines of their own."
  (with-temp-buffer
    (insert (format ";;; %s --- projects for `%s'  -*- lexical-binding: t; -*-\n\n"
                    "monk.projects.el" variable)
            ";; Written by `monk-dev-edit'.  Hand edits are kept as long as the file\n"
            ";; stays one setq of the variable; comments are not.  Shape: see the\n"
            ";; Projects section of monk-dev.el; `:note' holds a word about a project.\n\n"
            (format "(setq %s\n      '(" variable))
    (let ((first t))
      (dolist (project projects)
        (pcase-let ((`(,name ,remote ,note ,checkouts) (monk-dev-project-parts project)))
          (insert (if first "" "\n        ") (format "(%S %S" name remote))
          (setq first nil)
          (when note (insert "\n         :note " (format "%S" note)))
          (dolist (checkout checkouts)
            (insert "\n         " (monk-dev--print-checkout checkout)))
          (insert ")"))))
    (insert "))\n")
    (buffer-string)))

(defun monk-dev-write-projects (projects file variable)
  "Write PROJECTS to FILE as a `setq' of VARIABLE, after validating them.
Return FILE."
  (monk-dev-validate-projects projects)
  (with-temp-file file
    (insert (monk-dev-projects-text projects variable)))
  file)

;;;; The resource

(defclass monk-checkout-resource (monk-git-resource)
  ((project :initarg :project
            :type string
            :documentation "The project this checkout belongs to.")
   (worktree-of :initarg :worktree-of
                :initform nil
                :documentation "Path of the checkout this one is a worktree of, or nil.")
   (after :initarg :after
          :initform nil
          :documentation "Shell commands run in the checkout after HEAD moved.")
   (push :initarg :push
         :initform t
         :documentation "Whether `monk-dev-push' pushes this checkout.")
   (received :initarg :received
             :initform nil
             :documentation "The checkout arrives by push from another machine (`monk-git-push').
Never cloned, pulled or pushed from here; absent means skipped until it arrives.")
   (load-path :initarg :load-path
              :initform nil
              :documentation "Subdirectories Emacs loads the project from; \"\" is the checkout."))
  "A git checkout somebody works in: updated only when that is safe.")

(defun monk-checkout--files (lines)
  "Return the file names in LINES of `git status --porcelain'."
  (mapcar (lambda (line) (string-trim (substring line 3))) lines))

(defun monk-checkout--status-lines (r m)
  "Return the file lines of `git status --porcelain' for R on M.
Through `monk-exec', not `monk--git': that one trims the output, and
the first line of a porcelain status starts with the space that
means an unstaged change."
  (let ((exec (monk-exec m vc-git-program "status" "--porcelain" "--untracked-files=normal"
                         :directory (oref r name) :sudo (oref r sudo))))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (string-trim (monk-exec-output exec)))))
    (split-string (monk-exec-output exec) "\n" t)))

(defun monk-checkout--dirty (r m)
  "Return the tracked files of R on M with changes, staged or not.
Untracked files are not in it: they do not stop a pull."
  (monk-checkout--files
   (seq-remove (lambda (line) (string-prefix-p "??" line)) (monk-checkout--status-lines r m))))

(defun monk-checkout--config (r m key)
  "Return the git configuration value KEY of R on M, or nil when unset."
  (condition-case nil
      (let ((value (monk--git r m "config" "--get" key)))
        (and (not (string-empty-p value)) value))
    (monk-exec-error nil)))

(defun monk-checkout--upstream (r m branch)
  "Return (REMOTE . REMOTE-BRANCH) that BRANCH of R on M pulls from.
The branch's own configuration decides, so a fork that pulls from
`upstream' and pushes to `origin' is followed as git itself would;
without one, `monk-dev-remote' and BRANCH."
  (let ((remote (monk-checkout--config r m (format "branch.%s.remote" branch)))
        (merge (monk-checkout--config r m (format "branch.%s.merge" branch))))
    (if (and remote (not (equal remote ".")) merge (string-prefix-p "refs/heads/" merge))
        (cons remote (string-remove-prefix "refs/heads/" merge))
      (cons monk-dev-remote branch))))

(defun monk-checkout--upstream-ref (upstream)
  "Return the tracking ref `REMOTE/BRANCH' for UPSTREAM, a (REMOTE . BRANCH)."
  (format "%s/%s" (car upstream) (cdr upstream)))

(defun monk-checkout--ahead (r m upstream)
  "Return how many commits R on M has that UPSTREAM lacks, or nil.
Nil when the remote branch is not known locally yet."
  (condition-case nil
      (string-to-number
       (monk--git r m "rev-list" "--count" (format "%s..HEAD" (monk-checkout--upstream-ref upstream))))
    (monk-exec-error nil)))

(defun monk-checkout--fetch (r m remote)
  "Fetch REMOTE for R on M, pruning once when stale tracking refs block it."
  (condition-case err
      (monk--git r m "fetch" "--quiet" remote)
    (monk-exec-error
     (unless (string-match-p monk-git-stale-ref-regexp (format "%s" (car (last err))))
       (signal (car err) (cdr err)))
     (monk--git r m "remote" "prune" remote)
     (monk--git r m "fetch" "--quiet" remote))))

(defun monk-checkout--contains-p (r m commit)
  "Return non-nil when HEAD of R on M has COMMIT among its ancestors."
  (condition-case nil
      (progn (monk--git r m "merge-base" "--is-ancestor" commit "HEAD") t)
    (monk-exec-error nil)))

(defun monk-checkout--changes (r m state remote-head)
  "Return the changes of R on M from STATE and REMOTE-HEAD.
STATE is what `monk--git-local-state' returned; REMOTE-HEAD the
commit at the tip of the remote branch, or nil when it was not asked.
:dirty and :ahead come only with :behind: they say how the update
will go, they are not changes on their own."
  (pcase-let ((`(,_full ,branch . ,cloned) state))
    (if (null cloned)
        (if (oref r worktree-of)
            (list :worktree (list (oref r worktree-of) branch))
          (list :clone (list (oref r repo) branch)))
      (pcase-let ((`(,current-branch ,local-head) cloned)
                  (changes nil))
        (unless (equal current-branch branch)
          (setq changes (plist-put changes :checkout (list current-branch branch))))
        (when (and remote-head (not (equal remote-head local-head))
                   (not (monk-checkout--contains-p r m remote-head)))
          (setq changes (plist-put changes :behind remote-head))
          (let ((dirty (monk-checkout--dirty r m)))
            (when dirty (setq changes (plist-put changes :dirty dirty))))
          (let ((ahead (monk-checkout--ahead r m (monk-checkout--upstream r m branch))))
            (when (and ahead (> ahead 0))
              (setq changes (plist-put changes :ahead ahead)))))
        changes))))

(cl-defmethod monk-resource-network-hosts ((r monk-checkout-resource))
  "A received checkout never talks to its remote: the policy's own endpoints alone.
The git method would add the remote, and an offline remote would then
leave a checkout alone that needs no network at all."
  (if (oref r received)
      (delete-dups
       (delq nil (mapcar #'monk-url-endpoint
                         (let ((n (oref r network))) (if (listp n) n (list n))))))
    (cl-call-next-method)))

(cl-defmethod monk-resource-skip-reason ((r monk-checkout-resource) (m monk-machine))
  "A received checkout that has not arrived yet is skipped, not cloned."
  (or (cl-call-next-method)
      (and (oref r received)
           (not (monk-git-checkout-p (monk-machine-path m (oref r name) (oref r sudo))))
           (format "%s waits for a push from elsewhere" (oref r name)))))

(cl-defmethod monk-check ((r monk-checkout-resource) (m monk-machine))
  (let* ((state (monk--git-local-state r m))
         (branch (nth 1 state))
         (remote-head (and (cddr state) (oref r update)
                           (pcase-let ((`(,remote . ,remote-branch) (monk-checkout--upstream r m branch)))
                             (monk--git-remote-head
                              (monk--git-ls-remote-output
                               m (car state)
                               (list "ls-remote" remote (format "refs/heads/%s" remote-branch)))
                              remote-branch)))))
    (monk-checkout--changes r m state remote-head)))

(cl-defmethod monk-check-prepare ((r monk-checkout-resource) (m monk-machine))
  "The `ls-remote' of the branch's own upstream, when R on M is cloned and pulls.
A received checkout asks no remote: nil, and `monk-check' reads the
tree alone."
  (pcase-let ((`(,full ,branch . ,cloned) (monk--git-local-state r m)))
    (and cloned (oref r update) (not (oref r received))
         (pcase-let ((`(,remote . ,remote-branch) (monk-checkout--upstream r m branch)))
           (monk--git-ls-remote-command
            full (list "ls-remote" remote (format "refs/heads/%s" remote-branch)))))))

(cl-defmethod monk-check-finish ((r monk-checkout-resource) (m monk-machine) exec)
  "Changes of R on M from EXEC, its `ls-remote'."
  (let ((state (monk--git-local-state r m)))
    (unless (monk-exec-ok-p exec)
      (signal 'monk-exec-error
              (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                    (string-trim (monk-exec-output exec)))))
    (monk-checkout--changes r m state
                            (monk--git-remote-head (monk-exec-output exec)
                                                   (cdr (monk-checkout--upstream r m (nth 1 state)))))))

(defun monk-checkout--conflicts (output)
  "Return the files git names in OUTPUT of a rebase that stopped."
  (let ((files nil) (start 0))
    (while (string-match "^CONFLICT ([^)]*): .* in \\(.+\\)$" output start)
      (push (match-string 1 output) files)
      (setq start (match-end 0)))
    (nreverse files)))

(defun monk-checkout--rebase (r m upstream)
  "Rebase R on M onto UPSTREAM, a (REMOTE . BRANCH).
On a conflict, abort and defer.  Return the output of the rebase."
  (let ((ref (monk-checkout--upstream-ref upstream)))
    (condition-case err
        (monk--git r m "rebase" "--quiet" ref)
      (monk-exec-error
       (ignore-errors (monk--git r m "rebase" "--abort"))
       (let ((conflicts (monk-checkout--conflicts (format "%s" (car (last err))))))
         (signal 'monk-deferred-error
                 (list (format "rebase onto %s conflicts%s; left as it was" ref
                               (if conflicts (concat " in " (string-join conflicts ", ")) "")))))))))

(defun monk-checkout--add-worktree (r m branch)
  "Make R on M as a worktree of its main checkout, on BRANCH.
The main checkout fetches first, so a branch that only the remote has
is found and tracked."
  (let ((main (monk-machine-path m (oref r worktree-of) (oref r sudo)))
        (full (monk-machine-path m (oref r name) (oref r sudo))))
    (unless (file-directory-p main)
      (signal 'monk-resource-error
              (list (format "%s: main checkout %s is not there" (oref r name) (oref r worktree-of)))))
    (dolist (dir (monk--parent-directories-to-create full))
      (make-directory dir))
    (monk--git-in main "fetch" "--quiet" monk-dev-remote)
    (monk--git-in main "worktree" "add" (monk-machine-expand m (oref r name) (oref r sudo)) branch)))

(defun monk-checkout--run-after (r m)
  "Run the :after commands of R on M, in the checkout.  Return their notes.
A command that fails signals `monk-exec-error': the update happened,
the build after it did not."
  (mapcar (lambda (command)
            (let ((exec (monk-exec m "sh" "-c" command :directory (oref r name))))
              (unless (monk-exec-ok-p exec)
                (signal 'monk-exec-error
                        (list (oref m name) (list "sh" "-c" command) (monk-exec-exit-code exec)
                              (string-trim (monk-exec-output exec)))))
              (format "ran `%s'" command)))
          (oref r after)))

(defun monk-checkout--apply (r m changes)
  "Bring R on M up to date per CHANGES, after any fetch.  Return the comment.
A dirty tree or a foreign branch defers; see the Commentary.  A clone
is not handled here: `monk-repair' leaves that to `monk-git'."
  (let ((branch (or (oref r branch) monk-git-default-branch))
        (notes nil) (moved nil))
    (cond
     ((plist-get changes :worktree)
      (monk-checkout--add-worktree r m branch)
      (push (format "worktree of %s on %s" (oref r worktree-of) branch) notes)
      (setq moved t))
     ((plist-get changes :checkout)
      (signal 'monk-deferred-error
              (list (format "on %s, not %s; left alone" (car (plist-get changes :checkout)) branch))))
     ((plist-get changes :dirty)
      (let ((files (plist-get changes :dirty)))
        (signal 'monk-deferred-error
                (list (format "%d uncommitted: %s; not updated" (length files) (string-join files ", "))))))
     ((plist-get changes :behind)
      (let ((upstream (monk-checkout--upstream r m branch)))
        (if (plist-get changes :ahead)
            (progn (monk-checkout--rebase r m upstream)
                   (push (format "rebased %d local commit%s onto %s"
                                 (plist-get changes :ahead) (if (= 1 (plist-get changes :ahead)) "" "s")
                                 (monk--git-describe-commit r m (plist-get changes :behind)))
                         notes))
          (monk--git r m "merge" "--quiet" "--ff-only" (monk-checkout--upstream-ref upstream))
          (push (format "fast-forwarded to %s" (monk--git-describe-commit r m (plist-get changes :behind))) notes)))
      (setq moved t)))
    (when moved
      (setq notes (append (reverse (monk-checkout--run-after r m)) notes)))
    (string-join (nreverse notes) ", ")))

(cl-defmethod monk-repair ((r monk-checkout-resource) (m monk-machine) changes)
  "Repair R on M per CHANGES: clone through `monk-git', else update.
The :after commands run when HEAD moved."
  (if (plist-get changes :clone)
      (let ((note (cl-call-next-method r m (list :clone (plist-get changes :clone)))))
        (string-join (cons note (monk-checkout--run-after r m)) ", "))
    (when (plist-get changes :behind)
      (monk-checkout--fetch r m (car (monk-checkout--upstream r m (or (oref r branch) monk-git-default-branch)))))
    (monk-checkout--apply r m changes)))

(cl-defmethod monk-repair-prepare ((r monk-checkout-resource) (m monk-machine) changes)
  "The `fetch' of the branch's own remote, when CHANGES say R on M is behind."
  (and (plist-get changes :behind)
       (not (plist-get changes :clone))
       (list vc-git-program "fetch" "--quiet"
             (car (monk-checkout--upstream r m (or (oref r branch) monk-git-default-branch)))
             :directory (monk-machine-local-path (monk-machine-path m (oref r name) (oref r sudo))))))

(cl-defmethod monk-repair-finish ((r monk-checkout-resource) (m monk-machine) changes exec)
  "Update R on M after EXEC, the `fetch', per CHANGES."
  (unless (monk-exec-ok-p exec)
    (let ((remote (car (monk-checkout--upstream r m (or (oref r branch) monk-git-default-branch)))))
      (if (string-match-p monk-git-stale-ref-regexp (monk-exec-output exec))
          (progn (monk--git r m "remote" "prune" remote)
                 (monk--git r m "fetch" "--quiet" remote))
        (signal 'monk-exec-error
                (list (oref m name) (monk-exec-command exec) (monk-exec-exit-code exec)
                      (string-trim (monk-exec-output exec)))))))
  (monk-checkout--apply r m changes))

(monk-define-resource monk-checkout monk-checkout-resource
  "Ensure a development or testbed checkout of REPO at PATH.
Unlike `monk-git', the checkout is somebody's working copy: a tree
with uncommitted changes or on another branch is left alone and the
result says so; local commits are rebased onto the remote branch, a
conflict aborts and says which files."
  ((path :type path :doc "The checkout directory.")
   (repo :type string :doc "Remote URL."))
  ((branch :type string :doc "The branch this checkout follows.")
   (project :type string :doc "Project name; default the directory's name.")
   (worktree-of :type path :doc "Another checkout of the project here; this one is a worktree of it.")
   (after :type list :doc "Shell commands run in the checkout after HEAD moved.")
   (pull :type boolean :default t :slot update
         :doc "Update on each run.  Nil leaves the checkout alone; status and push still see it.")
   (push :type boolean :default t :doc "Whether U pushes this checkout.")
   (received :type boolean :doc "Pushed here from another machine: never cloned, pulled or pushed from here; skipped while absent.")
   (load-path :type list :doc "Subdirectories Emacs loads the project from, in order; \"\" is the checkout."))
  :init ((unless (plist-get args :branch)
           (signal 'monk-argument-error (list (format "monk-checkout %s: :branch is required" path))))
         (unless (plist-get args :project)
           (setq args (plist-put args :project (file-name-nondirectory (directory-file-name path)))))))

(defun monk-dev-resources (projects machine &optional received)
  "Add a `monk-checkout' for every checkout of PROJECTS that MACHINE has.
Call it inside a policy.  A worktree requires its main checkout when
that is in the same set.  With RECEIVED, every checkout is one another
machine pushes here (`monk-dev-push-resources' on that machine): never
cloned, pulled or pushed from MACHINE, skipped while absent.  Return
the resources, in order."
  (let* ((checkouts (monk-dev-checkouts projects machine))
         (paths (mapcar (lambda (c) (plist-get c :path)) checkouts)))
    (mapcar (lambda (c)
              (monk-checkout (plist-get c :path) (plist-get c :remote)
                             :branch (plist-get c :branch)
                             :project (plist-get c :project)
                             :worktree-of (plist-get c :worktree-of)
                             :after (plist-get c :after)
                             :pull (and (not received) (plist-get c :pull))
                             :push (and (not received) (plist-get c :push))
                             :received (and received t)
                             :load-path (plist-get c :load-path)
                             :require (and (plist-get c :worktree-of)
                                           (member (plist-get c :worktree-of) paths)
                                           (list (plist-get c :worktree-of)))
                             :tags '(dev)))
            checkouts)))

(defun monk-dev-remote-path (path)
  "Return PATH as a git scp-style destination wants it: relative to the home.
`~/x' is `x'; an absolute path stays; anything else is taken as
relative already."
  (cond ((string-prefix-p "~/" path) (substring path 2))
        ((equal path "~") ".")
        (t path)))

(defun monk-dev-push-resources (projects from to host &rest keys)
  "Add a `monk-git-push' from FROM to TO for every project both have.
Call it inside a policy of FROM, the machine that works on the code.
TO is the inventory machine that receives its checkouts (its policy
makes them with `monk-dev-resources' RECEIVED), HOST the name ssh
knows it by.  A project TO has and FROM does not is skipped with a
log line: nothing to push from.  KEYS go to every push: :reachable,
:transport.  Return the resources, in order."
  (declare (indent 3))
  (let ((mine (monk-dev-checkouts projects from))
        (out nil))
    (dolist (theirs (monk-dev-checkouts projects to))
      (let ((source (seq-find (lambda (c) (equal (plist-get c :project) (plist-get theirs :project))) mine)))
        (if (null source)
            (monk-log 'warn "dev: %s has no checkout of %s to push to %s" (oref from name)
                      (plist-get theirs :project) host)
          (push (apply #'monk-git-push
                       (format "%s to %s" (plist-get theirs :project) host)
                       (plist-get source :path)
                       (concat host ":" (monk-dev-remote-path (plist-get theirs :path)))
                       :branch (plist-get source :branch)
                       :remote-branch (plist-get theirs :branch)
                       :project (plist-get theirs :project)
                       :tags '(dev push)
                       keys)
                out))))
    (nreverse out)))

(defun monk-dev-resources-p (resources)
  "Return the `monk-checkout' resources among RESOURCES."
  (seq-filter (lambda (r) (cl-typep r 'monk-checkout-resource)) resources))

;;;; The load-path file for Emacs

(defun monk-dev-load-path-entries (machine resources)
  "Return (PROJECT . DIRECTORY) for every :load-path of RESOURCES on MACHINE.
DIRECTORY is absolute on MACHINE, the home expanded, so the file reads
the same whoever loads it."
  (cl-loop for r in resources
           append (mapcar (lambda (sub)
                            (cons (oref r project)
                                  (directory-file-name
                                   (monk-machine-expand machine (if (string-empty-p sub)
                                                                    (oref r name)
                                                                  (concat (file-name-as-directory (oref r name)) sub))))))
                          (oref r load-path))))

(defun monk-dev-load-path-content (machine resources)
  "Return the Lisp text that puts the checkouts of RESOURCES on `load-path'.
The text depends on RESOURCES and MACHINE only, so the file does not
change from run to run."
  (let ((entries (monk-dev-load-path-entries machine resources)))
    (concat ";;; load-path.el --- directories Monk keeps for Emacs  -*- lexical-binding: t; -*-\n\n"
            ";; Written by Monk from the checkouts of this machine; do not edit.\n"
            ";; `monk-dev-load-path' is (PROJECT . DIRECTORY) in load order;\n"
            ";; loading this file puts every directory on `load-path'.\n\n"
            "(defconst monk-dev-load-path\n  '("
            (mapconcat (lambda (entry) (format "(%S . %S)" (car entry) (cdr entry))) entries "\n    ")
            ")\n  \"(PROJECT . DIRECTORY) pairs Monk keeps for this machine, in load order.\")\n\n"
            "(dolist (entry (reverse monk-dev-load-path))\n"
            "  (add-to-list 'load-path (cdr entry)))\n\n"
            ;; no `provide': a feature named monk-... would look like a
            ;; Monk library to `monk-reload', which has no .el to find
            ";;; load-path.el ends here\n")))

(defun monk-dev-load-path-file (machine resources &optional file)
  "Add the resources that write FILE: the load path of RESOURCES on MACHINE.
FILE defaults to `monk-dev-load-path-file'.  Call it inside a policy.
Return the file resource."
  (let* ((file (or file monk-dev-load-path-file))
         (directory (directory-file-name (file-name-directory file))))
    ;; the policy may make the directory itself; a second resource of
    ;; the same name would fail the compile
    (unless (seq-find (lambda (r) (equal (oref r name) directory)) monk--compile-resources)
      (monk-directory directory :tags '(dev)))
    (monk-file file :content (monk-dev-load-path-content machine resources)
               :require (list directory) :tags '(dev))))

;;;; Status

(cl-defstruct (monk-dev-state (:constructor monk-dev-state-create)
                              (:copier nil))
  "What one checkout looks like right now."
  resource    ; the `monk-checkout-resource'
  present     ; nil when the directory is not a checkout yet
  current     ; the branch checked out, or "HEAD" when detached
  upstream    ; "REMOTE/BRANCH" the current branch pulls from, or nil
  push-ref    ; "REMOTE/BRANCH" a push of the current branch goes to, or nil
  url         ; the URL of the remote a push goes to, or nil
  (ahead 0)   ; commits the push target lacks
  (behind 0)  ; commits HEAD lacks against the upstream
  dirty       ; tracked files with changes
  untracked   ; files git does not know
  commits     ; "abcdef12 subject" of the commits ahead
  error)      ; text when git could not say

(defun monk-dev--parse-branch-line (line)
  "Return the branch named in LINE, the `##' line of a porcelain status.
Detached is \"HEAD\"; a branch with no commits yet is its name."
  (if (string-match "\\`## \\(.*?\\)\\(?:\\.\\.\\.[^ ]+\\)?\\(?: \\[.*\\]\\)?\\'" line)
      (let ((current (match-string 1 line)))
        (if (string-prefix-p "HEAD" current) "HEAD" (string-remove-prefix "No commits yet on " current)))
    line))

(defun monk-dev--git-commands (machine resources &rest args)
  "Run git with ARGS in every checkout of RESOURCES on MACHINE, as one batch.
Return the `monk-exec' results in order."
  (monk-exec-batch machine
                   (mapcar (lambda (r) (append (list vc-git-program) args (list :directory (oref r name))))
                           resources)))

(defun monk-dev--exec-text (exec)
  "Return the trimmed output of EXEC when it succeeded, else nil."
  (and (monk-exec-ok-p exec) (string-trim (monk-exec-output exec))))

(defun monk-dev--exec-count (exec)
  "Return the number EXEC printed, or 0."
  (let ((text (monk-dev--exec-text exec)))
    (if (and text (string-match-p "\\`[0-9]+\\'" text)) (string-to-number text) 0)))

(defun monk-dev-status (machine resources &optional fetch)
  "Return a `monk-dev-state' for each of RESOURCES on MACHINE, in order.
With FETCH, fetch every remote of every checkout first, together, so
the counts are against the remotes as they are now; else against the
last fetch.  Behind counts against the branch's upstream (`@{u}'),
ahead against where a push goes (`@{push}', else the upstream), so a
fork that pulls from one remote and pushes to another reads right."
  (let* ((states (mapcar (lambda (r)
                           (monk-dev-state-create
                            :resource r
                            :present (monk-git-checkout-p
                                      (monk-machine-path machine (oref r name) (oref r sudo)))))
                         resources))
         (present (seq-filter #'monk-dev-state-present states))
         (resources-present (mapcar #'monk-dev-state-resource present)))
    (when (and fetch present)
      (cl-mapc (lambda (state exec)
                 (unless (monk-exec-ok-p exec)
                   (setf (monk-dev-state-error state)
                         (format "fetch failed: %s" (string-trim (monk-exec-output exec))))))
               present
               (monk-dev--git-commands machine resources-present "fetch" "--quiet" "--all"
                                       :timeout monk-dev-fetch-timeout)))
    (when present
      ;; the branch and the files, the two refs, then the counts against them
      (cl-mapc (lambda (state status upstream)
                 (if (not (monk-exec-ok-p status))
                     (setf (monk-dev-state-error state)
                           (concat (monk-dev-state-error state)
                                   (and (monk-dev-state-error state) "; ")
                                   (string-trim (monk-exec-output status))))
                   (let* ((lines (split-string (monk-exec-output status) "\n" t))
                          (files (cdr lines)))
                     (setf (monk-dev-state-current state) (monk-dev--parse-branch-line (car lines))
                           (monk-dev-state-upstream state) (monk-dev--exec-text upstream)
                           (monk-dev-state-dirty state)
                           (monk-checkout--files (seq-remove (lambda (l) (string-prefix-p "??" l)) files))
                           (monk-dev-state-untracked state)
                           (monk-checkout--files (seq-filter (lambda (l) (string-prefix-p "??" l)) files))))))
               present
               (monk-dev--git-commands machine resources-present "status" "--porcelain" "--branch" "--untracked-files=normal")
               (monk-dev--git-commands machine resources-present "rev-parse" "--abbrev-ref" "@{upstream}"))
      ;; a branch with no upstream configured follows `origin/BRANCH'
      ;; when that exists, as the converge does (`monk-checkout--upstream')
      (let ((bare (seq-filter (lambda (s) (and (not (monk-dev-state-error s))
                                               (null (monk-dev-state-upstream s))
                                               (not (equal "HEAD" (monk-dev-state-current s)))))
                              present)))
        (when bare
          (cl-mapc (lambda (state exec)
                     (when (monk-exec-ok-p exec)
                       (setf (monk-dev-state-upstream state)
                             (format "%s/%s" monk-dev-remote (monk-dev-state-current state)))))
                   bare
                   (monk-exec-batch machine
                                    (mapcar (lambda (s)
                                              (list vc-git-program "rev-parse" "--verify" "--quiet"
                                                    (format "refs/remotes/%s/%s" monk-dev-remote (monk-dev-state-current s))
                                                    :directory (oref (monk-dev-state-resource s) name)))
                                            bare)))))
      ;; where a push goes: `@{push}' when git can say; else the push
      ;; remote the configuration names, with the branch's own name,
      ;; which is what `push.default' `current' does and what a fork
      ;; wants (`simple' refuses a triangular setup); else the upstream
      (cl-mapc (lambda (state push push-remote push-default)
                 (let ((named (or (monk-dev--exec-text push-remote) (monk-dev--exec-text push-default))))
                   (setf (monk-dev-state-push-ref state)
                         (or (monk-dev--exec-text push)
                             (and named (not (equal "HEAD" (monk-dev-state-current state)))
                                  (format "%s/%s" named (monk-dev-state-current state)))
                             (monk-dev-state-upstream state)))))
               present
               (monk-dev--git-commands machine resources-present "rev-parse" "--abbrev-ref" "@{push}")
               (monk-exec-batch machine
                                (mapcar (lambda (s)
                                          (list vc-git-program "config" "--get"
                                                (format "branch.%s.pushRemote" (or (monk-dev-state-current s) "HEAD"))
                                                :directory (oref (monk-dev-state-resource s) name)))
                                        present))
               (monk-dev--git-commands machine resources-present "config" "--get" "remote.pushDefault"))
      (let ((tracked (seq-filter (lambda (s) (and (not (monk-dev-state-error s)) (monk-dev-state-upstream s))) present)))
        (when tracked
          (cl-mapc (lambda (state behind ahead url)
                     (setf (monk-dev-state-behind state) (monk-dev--exec-count behind)
                           (monk-dev-state-ahead state) (monk-dev--exec-count ahead)
                           (monk-dev-state-url state) (monk-dev--exec-text url)))
                   tracked
                   (monk-exec-batch machine
                                    (mapcar (lambda (s)
                                              (list vc-git-program "rev-list" "--count"
                                                    (format "HEAD..%s" (monk-dev-state-upstream s))
                                                    :directory (oref (monk-dev-state-resource s) name)))
                                            tracked))
                   (monk-exec-batch machine
                                    (mapcar (lambda (s)
                                              (list vc-git-program "rev-list" "--count"
                                                    (format "%s..HEAD" (monk-dev-state-push-ref s))
                                                    :directory (oref (monk-dev-state-resource s) name)))
                                            tracked))
                   (monk-exec-batch machine
                                    (mapcar (lambda (s)
                                              (list vc-git-program "remote" "get-url"
                                                    (car (split-string (monk-dev-state-push-ref s) "/"))
                                                    :directory (oref (monk-dev-state-resource s) name)))
                                            tracked)))))
      (let ((ahead (seq-filter (lambda (s) (> (monk-dev-state-ahead s) 0)) present)))
        (when ahead
          (cl-mapc (lambda (state exec)
                     (when (monk-exec-ok-p exec)
                       (setf (monk-dev-state-commits state)
                             (split-string (monk-exec-output exec) "\n" t))))
                   ahead
                   (monk-exec-batch machine
                                    (mapcar (lambda (s)
                                              (list vc-git-program "log" "--format=%h %s"
                                                    (format "%s..HEAD" (monk-dev-state-push-ref s))
                                                    :directory (oref (monk-dev-state-resource s) name)))
                                            ahead))))))
    states))

(defun monk-dev-state-push-remote (state)
  "Return the name of the remote a push of STATE's branch goes to, or nil."
  (and (monk-dev-state-push-ref state)
       (car (split-string (monk-dev-state-push-ref state) "/"))))

(defun monk-dev-state-wanted (state)
  "Return the branch the checkout of STATE is meant to follow."
  (let ((r (monk-dev-state-resource state)))
    (or (oref r branch) monk-git-default-branch)))

(defun monk-dev-state-pushable-p (state)
  "Return nil, or why not, when STATE's checkout is not for `monk-dev-push'.
Nil means a push is in order: the resource allows it, the checkout is
there on a branch with an upstream, it is ahead and not behind."
  (let ((r (monk-dev-state-resource state)))
    (cond
     ((not (oref r push)) "push off (:push nil)")
     ((not (monk-dev-state-present state)) "no checkout")
     ((monk-dev-state-error state) (monk-dev-state-error state))
     ((equal "HEAD" (monk-dev-state-current state)) "detached HEAD")
     ((null (monk-dev-state-push-ref state)) (format "%s has no upstream" (monk-dev-state-current state)))
     ((> (monk-dev-state-behind state) 0)
      (format "behind %s by %d; pull first" (monk-dev-state-upstream state) (monk-dev-state-behind state)))
     ((zerop (monk-dev-state-ahead state)) "nothing to push"))))

;;;; Summary

;; A summary is lines of segments: (KIND . TEXT).  KIND names what the
;; text is, so a terminal colors it and a buffer gives it a face from
;; the same source.  Kinds: project, path, where, ok, ahead, behind,
;; dirty, note, commit.  The first line of a checkout's block starts
;; with (state . STATE), which renderers skip and the buffer keeps as
;; a text property.  Checkouts with nothing to say share one line.

(defun monk-dev-state-level-p (state)
  "Return non-nil when STATE's checkout is level with its remotes and clean.
Present, nothing ahead or behind, nothing uncommitted or untracked.
Which branch or repository it is on does not come into it; see
`monk-dev-state-elsewhere'."
  (and (monk-dev-state-present state)
       (null (monk-dev-state-error state))
       (monk-dev-state-push-ref state)
       (zerop (monk-dev-state-ahead state))
       (zerop (monk-dev-state-behind state))
       (null (monk-dev-state-dirty state))
       (null (monk-dev-state-untracked state))))

(defun monk-dev-state-quiet-p (state)
  "Return non-nil when STATE has nothing to report.
Level, and on the branch and repository its project line says."
  (and (monk-dev-state-level-p state)
       (null (monk-dev-state-elsewhere state))))

(defun monk-dev-line-text (line)
  "Return LINE, a list of segments, as plain text; the state segment is skipped."
  (mapconcat #'cdr (seq-filter (lambda (segment) (stringp (cdr segment))) line) ""))

(defun monk-dev-state-elsewhere (state)
  "Return how STATE's checkout strays from its project line, or nil.
A push that goes to another repository than the project's is a fork,
named by its owner (`tzz fork'); another branch than the project's is
named (`branch fix/x').  Both, comma-separated.  Nil when the checkout
is where the project says, is missing, or could not be read."
  (when (and (monk-dev-state-present state) (null (monk-dev-state-error state)))
    (let* ((r (monk-dev-state-resource state))
           (url (monk-dev-state-url state))
           (parts nil))
      (when (and url (not (monk-git-same-repository-p url (oref r repo))))
        (push (format "%s fork" (or (nth 1 (monk-git-url-parts url)) (monk-dev-state-push-remote state))) parts))
      (unless (equal (monk-dev-state-current state) (monk-dev-state-wanted state))
        (push (format "branch %s" (monk-dev-state-current state)) parts))
      (and parts (string-join (nreverse parts) ", ")))))

(defun monk-dev--state-verdict (state)
  "Return the (KIND . TEXT) segments that say where STATE stands.
A foreign branch or repository is not in it: `monk-dev-summary-lines'
says that on one line for every such checkout."
  (let ((out nil))
    (cond
     ((not (monk-dev-state-present state)) (push '(behind . "no checkout yet") out))
     ((monk-dev-state-error state) (push (cons 'dirty (monk-dev-state-error state)) out))
     (t
      (when (> (monk-dev-state-ahead state) 0)
        (push (cons 'ahead (format "ahead %d" (monk-dev-state-ahead state))) out))
      (when (> (monk-dev-state-behind state) 0)
        (push (cons 'behind (format "behind %d" (monk-dev-state-behind state))) out))
      (when (and (null out) (null (monk-dev-state-push-ref state)))
        (push '(behind . "no upstream") out))
      (when (null out)
        (push '(ok . "up to date") out))))
    (nreverse out)))

(defun monk-dev-summary-lines (states)
  "Return the summary of STATES: a list of lines, each a list of (KIND . TEXT).
One line per checkout that is not level (`monk-dev-state-level-p')
gives the project, the path, the branch and where a push goes, then
the verdict; the push branch is named only when it differs from the
branch.  A checkout ahead lists its commits, one per line.
Uncommitted and untracked files get a line that starts with
`monk-dev-uncommitted-label'.  Then two shared lines, each when it
has members: `on another branch or repo: NAME (tzz fork, branch x)'
for the checkouts that stray from their project line, level or not
\(`monk-dev-state-elsewhere'); and `up to date: NAME
NAME...' for the quiet ones."
  (let* ((loud (seq-remove #'monk-dev-state-level-p states))
         (elsewhere (seq-filter #'monk-dev-state-elsewhere states))
         (quiet (seq-filter #'monk-dev-state-quiet-p states))
         (width (apply #'max 0 (mapcar (lambda (s) (string-width (oref (monk-dev-state-resource s) project))) loud)))
         (lines nil))
    (dolist (state loud)
      (let* ((r (monk-dev-state-resource state))
             (verdict (monk-dev--state-verdict state))
             (branch (or (monk-dev-state-current state) (monk-dev-state-wanted state)))
             (push-branch (if (monk-dev-state-push-ref state)
                              (string-join (cdr (split-string (monk-dev-state-push-ref state) "/")) "/")
                            (monk-dev-state-wanted state)))
             (line (list (cons 'state state)
                         (cons 'project (format (format "%%-%ds" width) (oref r project)))
                         (cons 'path (concat "  " (oref r name)))
                         (cons 'where (format "  %s → %s%s" branch
                                              (or (monk-dev-state-url state) (oref r repo))
                                              (if (equal push-branch branch) "" (concat " " push-branch))))
                         '(note . "  "))))
        (push (append line
                      (cl-loop for (kind . text) in verdict
                               for first = t then nil
                               collect (cons kind (if first text (concat ", " text)))))
              lines)
        (dolist (commit (monk-dev-state-commits state))
          (push (list (cons 'commit (concat "    " commit))) lines))
        (when (or (monk-dev-state-dirty state) (monk-dev-state-untracked state))
          (push (list (cons 'dirty (format "    %s %d: " monk-dev-uncommitted-label
                                           (+ (length (monk-dev-state-dirty state))
                                              (length (monk-dev-state-untracked state)))))
                      (cons 'note (string-join
                                   (append (monk-dev-state-dirty state)
                                           (mapcar (lambda (f) (concat f " (untracked)")) (monk-dev-state-untracked state)))
                                   ", ")))
                lines))))
    (when elsewhere
      (push (list '(behind . "on another branch or repo: ")
                  (cons 'note (mapconcat (lambda (s) (format "%s (%s)" (oref (monk-dev-state-resource s) project)
                                                             (monk-dev-state-elsewhere s)))
                                         elsewhere " ")))
            lines))
    (when quiet
      (push (list '(ok . "up to date: ")
                  (cons 'note (mapconcat (lambda (s) (oref (monk-dev-state-resource s) project)) quiet " ")))
            lines))
    (nreverse lines)))

(defun monk-dev-summary-text (states)
  "Return `monk-dev-summary-lines' of STATES as plain text, one line each."
  (mapconcat #'monk-dev-line-text (monk-dev-summary-lines states) "\n"))

;;;; Diff

(defun monk-dev-diff-text (machine states)
  "Return the full diff of what a push of STATES on MACHINE sends and leaves.
Per checkout with something to show: the commits ahead of the
upstream as patches, then the uncommitted changes against HEAD, then
the untracked files by name.  Checkouts with nothing are one line."
  (with-temp-buffer
    (dolist (state states)
      (let* ((r (monk-dev-state-resource state))
             (header (format "==== %s  %s  %s → %s\n" (oref r project) (oref r name)
                             (or (monk-dev-state-current state) "?")
                             (or (monk-dev-state-push-ref state) "no upstream"))))
        (insert header)
        (cond
         ((not (monk-dev-state-present state)) (insert "no checkout\n\n"))
         ((monk-dev-state-error state) (insert (monk-dev-state-error state) "\n\n"))
         (t
          (when (and (> (monk-dev-state-ahead state) 0) (monk-dev-state-push-ref state))
            (insert (format "---- %d commit(s) not on %s\n" (monk-dev-state-ahead state) (monk-dev-state-push-ref state)))
            (let ((exec (monk-exec machine vc-git-program "log" "--no-color" "--stat" "-p" "--format=commit %h %s%nAuthor: %an <%ae>%nDate:   %ad%n"
                                   (format "%s..HEAD" (monk-dev-state-push-ref state))
                                   :directory (oref r name))))
              (insert (monk-exec-output exec) "\n")))
          (when (monk-dev-state-dirty state)
            (insert (format "---- %s %d: %s\n" monk-dev-uncommitted-label
                            (length (monk-dev-state-dirty state))
                            (string-join (monk-dev-state-dirty state) ", ")))
            (let ((exec (monk-exec machine vc-git-program "diff" "--no-color" "HEAD" :directory (oref r name))))
              (insert (monk-exec-output exec) "\n")))
          (when (monk-dev-state-untracked state)
            (insert (format "---- untracked %d: %s\n\n" (length (monk-dev-state-untracked state))
                            (string-join (monk-dev-state-untracked state) ", "))))
          (when (and (zerop (monk-dev-state-ahead state))
                     (null (monk-dev-state-dirty state)) (null (monk-dev-state-untracked state)))
            (insert "nothing to push, nothing uncommitted\n\n"))))))
    (buffer-string)))

;;;; Push

(defun monk-dev-push (machine states)
  "Push every checkout of STATES on MACHINE that is ahead and clean to push.
`monk-dev-state-pushable-p' decides; the pushes run together.
Return a list of (STATE STATUS NOTE):
STATUS is `pushed', `failed' or `skipped'; NOTE says what happened,
and names the uncommitted files a push left behind."
  (let* ((pushable (seq-remove #'monk-dev-state-pushable-p states))
         (execs (and pushable
                     (monk-exec-batch machine
                                      (mapcar (lambda (s)
                                                (list vc-git-program "push" "--porcelain"
                                                      (monk-dev-state-push-remote s)
                                                      (monk-dev-state-current s)
                                                      :directory (oref (monk-dev-state-resource s) name)))
                                              pushable))))
         (results (cl-mapcar (lambda (state exec)
                               (let ((left (append (monk-dev-state-dirty state) (monk-dev-state-untracked state))))
                                 (if (monk-exec-ok-p exec)
                                     (list state 'pushed
                                           (format "pushed %d to %s %s%s" (monk-dev-state-ahead state)
                                                   (or (monk-dev-state-url state) (monk-dev-state-push-remote state))
                                                   (monk-dev-state-current state)
                                                   (if left
                                                       (format "; %s %d left behind: %s"
                                                               monk-dev-uncommitted-label (length left) (string-join left ", "))
                                                     "")))
                                   (list state 'failed
                                         (format "push failed: %s" (string-trim (monk-exec-output exec)))))))
                             pushable execs)))
    (mapcar (lambda (state)
              (or (assq state results)
                  (list state 'skipped (monk-dev-state-pushable-p state))))
            states)))

;;;; Opening a checkout in the session

(defun monk-dev-first-unclean (states)
  "Return the first of STATES with uncommitted or untracked files.
Without one, the first with anything else to say: ahead, behind, a
foreign branch.  Nil when every checkout is quiet."
  (or (seq-find (lambda (s) (or (monk-dev-state-dirty s) (monk-dev-state-untracked s))) states)
      (seq-find (lambda (s) (not (monk-dev-state-quiet-p s))) states)))

(defun monk-dev-magit-form (directory)
  "Return the Lisp, as text, that shows Magit on DIRECTORY and raises the frame."
  (format "(progn (require 'magit) (magit-status %S) (select-frame-set-input-focus (selected-frame)) (buffer-name))"
          directory))

(defun monk-dev-open-in-session (machine state)
  "Open the checkout of STATE on MACHINE in the Emacs session's Magit.
Through `monk-updates-emacsclient-program', as the package upgrades
reach the session.  Return the `monk-exec'."
  (apply #'monk-exec machine monk-updates-emacsclient-program
         (append monk-updates-emacsclient-arguments
                 (list "--eval"
                       (monk-dev-magit-form
                        (monk-machine-expand machine (oref (monk-dev-state-resource state) name)))))))

(defun monk-dev-push-lines (results)
  "Return RESULTS of `monk-dev-push' as lines of (KIND . TEXT) segments.
A pushed or failed checkout has a line of its own, the files a push
left behind in red; the skipped share one line per reason, in the
order the reasons first came up: `nothing to push: NAME NAME'."
  (let ((lines nil) (reasons nil))
    (dolist (result results)
      (pcase-let ((`(,state ,status ,note) result))
        (let ((project (oref (monk-dev-state-resource state) project)))
          (pcase status
            ('pushed
             (let ((left (string-search (concat "; " monk-dev-uncommitted-label) note)))
               (push (append (list (cons 'project project)
                                   (cons 'ahead (concat "  " (if left (substring note 0 left) note))))
                             (and left (list (cons 'dirty (substring note left)))))
                     lines)))
            ('failed (push (list (cons 'project project) (cons 'dirty (concat "  " note))) lines))
            (_ (let ((cell (assoc note reasons)))
                 (if cell
                     (setcdr cell (append (cdr cell) (list project)))
                   (setq reasons (append reasons (list (list note project)))))))))))
    (dolist (reason reasons)
      (push (list (cons 'ok (concat (car reason) ": "))
                  (cons 'note (string-join (cdr reason) " ")))
            lines))
    (nreverse lines)))

;;;; The agent's keys

(defvar monk-agent--policy)
(defvar monk-agent--machine)
(declare-function monk-agent-machine "monk-agent")
(declare-function monk-agent-key-after-run "monk-agent" (char label function))
(declare-function monk-cli-print-line "monk-cli" (text))
(declare-function monk-cli-text "monk-cli" (utf8 ascii))
(declare-function monk-cli-run-on-terminal "monk-cli" (command))
(declare-function monk-cli--color "monk-cli" (code text))

(defconst monk-dev-segment-colors
  '((project . "1") (ahead . "36") (behind . "33") (dirty . "31") (ok . "90") (commit . "90"))
  "SGR code per summary segment kind, for the terminal.")

(defun monk-dev--print-lines (lines)
  "Print LINES of segments on the agent's terminal, colored by kind."
  (dolist (line lines)
    (monk-cli-print-line
     (mapconcat (lambda (segment)
                  (if (stringp (cdr segment))
                      (monk-cli--color (alist-get (car segment) monk-dev-segment-colors) (cdr segment))
                    ""))
                line ""))))

(defun monk-dev--agent-machine ()
  "Return the agent's machine: the one it runs, else this host."
  (or monk-agent--machine (monk-agent-machine)))

(defun monk-dev--agent-resources ()
  "Return the checkouts of the agent's policy on its machine; nil prints why.
Before the first converge the machine has no facts and so no classes;
the cache fills them, as `monk-check-policy' does."
  (let* ((m (monk-dev--agent-machine))
         (resources (progn
                      (unless (oref m facts)
                        (monk-facts-load m)
                        (oset m classes (monk-hard-classes m)))
                      (monk-dev-resources-p (monk-compile m monk-agent--policy)))))
    (unless resources
      (monk-cli-print-line "monk-dev: the policy has no checkouts for this machine"))
    resources))

(defun monk-dev--agent-states (fetch)
  "Return the states of the agent's checkouts, after a FETCH when asked.
Nil, with a line, when the policy has none."
  (let ((resources (monk-dev--agent-resources)))
    (when (and resources fetch)
      ;; the fetches hold the terminal; say so first, with the bound
      (monk-cli-print-line (format "%s fetching %d checkout%s, %ds each at most"
                                   (monk-cli--color "90" "monk-dev") (length resources)
                                   (if (= 1 (length resources)) "" "s") monk-dev-fetch-timeout)))
    (and resources (monk-dev-status (monk-dev--agent-machine) resources fetch))))

(defun monk-dev--summary-now ()
  "Fetch, then print what U would push and what is uncommitted."
  (let ((states (monk-dev--agent-states t)))
    (when states
      (monk-dev--print-lines (monk-dev-summary-lines states)))))

(defun monk-dev--diff-now ()
  "Fetch, then show the full diff of the push through the pager on the terminal."
  (let ((states (monk-dev--agent-states t)))
    (when states
      (let* ((text (monk-dev-diff-text (monk-dev--agent-machine) states))
             (file (make-temp-file "monk-dev-" nil ".diff" text)))
        (unwind-protect
            (unless (monk-cli-run-on-terminal
                     (format "%s %s" (or (getenv "PAGER") "less -R") (shell-quote-argument file)))
              ;; no terminal to page on: print it
              (dolist (line (split-string text "\n"))
                (monk-cli-print-line line)))
          (delete-file file))))))

(defun monk-dev--push-now ()
  "Fetch, then push every checkout that is ahead and clean to push."
  (let ((states (monk-dev--agent-states t)))
    (when states
      (monk-dev--print-lines (monk-dev-push-lines (monk-dev-push (monk-dev--agent-machine) states))))))

;; The three keys act at once between runs, and during a run they
;; queue through `monk-agent-key-after-run', as U does: the agent
;; serves them when the run ends, in the order pressed, once each.

(defun monk-dev-agent-key-summary ()
  "The d key: what U would push and what is uncommitted, after any run."
  (monk-agent-key-after-run ?d "push summary" #'monk-dev--summary-now))

(defun monk-dev-agent-key-diff ()
  "The D key: the full diff of the push, after any run."
  (monk-agent-key-after-run ?D "push diff" #'monk-dev--diff-now))

(defun monk-dev-agent-key-push ()
  "The U key: the push, after any run."
  (monk-agent-key-after-run ?U "push" #'monk-dev--push-now))

(defun monk-dev-agent-key-magit ()
  "The control-p key: the first checkout with uncommitted work, in Magit.
Reads the checkouts without a fetch and acts at once, during a run
too: it only opens a buffer in the session."
  (let* ((states (monk-dev--agent-states nil))
         (state (and states (monk-dev-first-unclean states))))
    (cond
     ((null states))
     ((null state)
      (monk-cli-print-line "monk-dev: every checkout is clean; nothing to open"))
     (t
      (let ((exec (monk-dev-open-in-session (monk-dev--agent-machine) state))
            (project (oref (monk-dev-state-resource state) project)))
        (monk-cli-print-line
         (if (monk-exec-ok-p exec)
             (format "monk-dev: %s open in the session's Magit" project)
           (format "monk-dev: %s: %s %s" project monk-updates-emacsclient-program
                   (string-trim (monk-exec-output exec))))))))))

(defun monk-dev-agent-key-bindings ()
  "The agent's d, D, U and C-p, for `monk-agent-key-binding-functions'."
  (list (list ?d #'monk-dev-agent-key-summary (monk-cli-text "📤 summary" "push summary"))
        (list ?D #'monk-dev-agent-key-diff (monk-cli-text "📤 diff" "push diff"))
        (list ?U #'monk-dev-agent-key-push (monk-cli-text "📤 push" "push"))
        (list ?\C-p #'monk-dev-agent-key-magit "magit")))

(add-hook 'monk-agent-key-binding-functions #'monk-dev-agent-key-bindings)

;;;; The buffer

(defface monk-dev-project '((t :inherit bold)) "A project name.")
(defface monk-dev-ahead '((t :inherit success)) "Commits to push.")
(defface monk-dev-behind '((t :inherit warning)) "Commits to pull, or a foreign branch.")
(defface monk-dev-dirty '((t :inherit error)) "Uncommitted files.")
(defface monk-dev-ok '((t :inherit shadow)) "Nothing to do.")

(defconst monk-dev-segment-faces
  '((project . monk-dev-project) (ahead . monk-dev-ahead) (behind . monk-dev-behind)
    (dirty . monk-dev-dirty) (ok . monk-dev-ok) (commit . monk-dev-ok))
  "Face per summary segment kind, for the buffer.")

(defvar-local monk-dev--machine nil
  "The machine the checkouts of this buffer are on.")

(defvar-local monk-dev--resources nil
  "The checkout resources this buffer shows.")

(defvar-local monk-dev--states nil
  "The states last drawn.")

(defvar monk-dev-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "d") #'monk-dev-refresh)
    (define-key map (kbd "g") #'monk-dev-fetch)
    (define-key map (kbd "D") #'monk-dev-show-diff)
    (define-key map (kbd "U") #'monk-dev-push-command)
    (define-key map (kbd "RET") #'monk-dev-visit)
    (define-key map (kbd "n") #'monk-dev-next)
    (define-key map (kbd "p") #'monk-dev-previous)
    (define-key map (kbd "?") #'monk-dev-help)
    map)
  "Keymap for `monk-dev-mode'.")

(define-derived-mode monk-dev-mode special-mode "Monk-dev"
  "The checkouts of one machine: what a push would send, what is uncommitted.
\\{monk-dev-mode-map}"
  (setq-local truncate-lines t))

(defun monk-dev--insert-lines (lines)
  "Insert LINES of segments with faces.
A line's state segment becomes the `monk-dev-state' text property."
  (dolist (line lines)
    (let ((start (point))
          (state (alist-get 'state line)))
      (dolist (segment line)
        (when (stringp (cdr segment))
          (insert (propertize (cdr segment) 'face (alist-get (car segment) monk-dev-segment-faces)))))
      (insert "\n")
      (when state
        (put-text-property start (point) 'monk-dev-state state)))))

(defun monk-dev--draw ()
  "Redraw the buffer from `monk-dev--states'."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos)))
    (erase-buffer)
    (insert (propertize (format "Checkouts on %s" (oref monk-dev--machine name)) 'face 'monk-dev-project)
            (propertize "  d refresh  g fetch  D diff  U push  RET visit  ? help\n\n" 'face 'monk-dev-ok))
    (monk-dev--insert-lines (monk-dev-summary-lines monk-dev--states))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun monk-dev-show (machine resources &optional fetch)
  "Show the checkouts of RESOURCES on MACHINE in `monk-dev-buffer-name'.
With FETCH, fetch first.  Return the buffer."
  (let ((buffer (get-buffer-create monk-dev-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'monk-dev-mode) (monk-dev-mode))
      (setq monk-dev--machine machine
            monk-dev--resources resources
            monk-dev--states (monk-dev-status machine resources fetch))
      (monk-dev--draw))
    (pop-to-buffer buffer)
    buffer))

(defun monk-dev-refresh ()
  "Read the checkouts again, without a fetch."
  (interactive)
  (setq monk-dev--states (monk-dev-status monk-dev--machine monk-dev--resources))
  (monk-dev--draw))

(defun monk-dev-fetch ()
  "Fetch every checkout, then read them again."
  (interactive)
  (setq monk-dev--states (monk-dev-status monk-dev--machine monk-dev--resources t))
  (monk-dev--draw))

(defun monk-dev-show-diff ()
  "Show the full diff of the push in `monk-dev-diff-buffer-name'."
  (interactive)
  (let ((text (monk-dev-diff-text monk-dev--machine monk-dev--states))
        (buffer (get-buffer-create monk-dev-diff-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min)))
      (diff-mode)
      (setq buffer-read-only t))
    (pop-to-buffer buffer)))

(defun monk-dev-push-command ()
  "Push every checkout that is ahead and clean to push, after a yes."
  (interactive)
  (setq monk-dev--states (monk-dev-status monk-dev--machine monk-dev--resources t))
  (let ((pushable (seq-remove #'monk-dev-state-pushable-p monk-dev--states)))
    (cond
     ((null pushable)
      (monk-dev--draw)
      (message "monk-dev: nothing to push"))
     ((yes-or-no-p (format "Push %s? "
                           (mapconcat (lambda (s) (format "%s (%d)" (oref (monk-dev-state-resource s) project)
                                                          (monk-dev-state-ahead s)))
                                      pushable ", ")))
      (let ((results (monk-dev-push monk-dev--machine monk-dev--states)))
        (setq monk-dev--states (monk-dev-status monk-dev--machine monk-dev--resources))
        (monk-dev--draw)
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char (point-max))
            (insert "\n")
            (monk-dev--insert-lines (monk-dev-push-lines results))))
        (message "monk-dev: %d pushed, %d failed, %d skipped"
                 (seq-count (lambda (r) (eq (nth 1 r) 'pushed)) results)
                 (seq-count (lambda (r) (eq (nth 1 r) 'failed)) results)
                 (seq-count (lambda (r) (eq (nth 1 r) 'skipped)) results)))))))

(defun monk-dev-state-at-point ()
  "Return the state of the checkout the line at point belongs to, or nil."
  (or (get-text-property (point) 'monk-dev-state)
      (save-excursion
        (let ((state nil))
          (while (and (not state) (not (bobp)))
            (forward-line -1)
            (setq state (get-text-property (point) 'monk-dev-state)))
          state))))

(defun monk-dev-visit ()
  "Open the checkout at point: Magit when it is there, else `vc-dir'."
  (interactive)
  (let ((state (monk-dev-state-at-point)))
    (unless state (user-error "No checkout on this line"))
    (let ((directory (monk-machine-path monk-dev--machine (oref (monk-dev-state-resource state) name))))
      (if (fboundp 'magit-status)
          (funcall 'magit-status directory)
        (vc-dir directory)))))

(defun monk-dev-next ()
  "Move to the next checkout."
  (interactive)
  (let ((pos (next-single-property-change (point) 'monk-dev-state)))
    (when pos
      (goto-char pos)
      (unless (get-text-property (point) 'monk-dev-state)
        (let ((again (next-single-property-change (point) 'monk-dev-state)))
          (when again (goto-char again)))))))

(defun monk-dev-previous ()
  "Move to the previous checkout."
  (interactive)
  (let ((state (get-text-property (point) 'monk-dev-state))
        (pos (previous-single-property-change (point) 'monk-dev-state)))
    (when pos
      (goto-char pos)
      (when (and state (eq state (get-text-property (point) 'monk-dev-state)))
        (let ((again (previous-single-property-change (point) 'monk-dev-state)))
          (when again (goto-char again))))
      (beginning-of-line))))

(defun monk-dev-help ()
  "Say what the keys do."
  (interactive)
  (message "d refresh  g fetch+refresh  D full diff  U push  RET visit  n/p move  q quit"))

(monk-note-load 'monk-dev)
(provide 'monk-dev)
;;; monk-dev.el ends here
