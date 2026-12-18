;;; emacs-build.el --- Rule: Emacs itself, from emacs-plus on a Mac  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; Emacs from the emacs-plus tap, built again when its source moved,
;; its apps linked in /Applications, older kegs retired.  Explicit,
;; never part of the user or sudo policy: a brew reinstall of
;; emacs-plus replaces the Emacs that would run it.  One entry,
;; `rulebook-emacs-run', plans `rulebook-policy/install-emacs' and then
;; either reports, applies here, or hands the work to a detached batch
;; Emacs (`monk-detach') that logs under ~/.local/share/monk and
;; notifies.  The `emacs' make target and `rulebook-make-emacs' are two
;; callers of that one function.
;;
;; The rule's own part of the user policy is a read-only resource that
;; says when a rebuild is due: one desktop notification per reason per
;; day, nothing else.  The agent is an Emacs; it never rebuilds one.
;;
;; Which Emacs: the newest `emacs-plus@N' the tap offers, N at or above
;; `monastery-emacs-version'.  When the tap adds @33 the next run
;; installs it, relinks /Applications, and uninstalls the kegs below.

;;; Code:

(require 'rulebook)
(require 'monk-updates)

(declare-function monk-detach "monk-detach" (name policy-file function &optional wait-for-me))
(declare-function monk-detach-write "monk-detach" (name policy-file function &optional wait-pid))
(declare-function monk-detach-run "monk-detach" (machine policy &optional name dry-run))
(declare-function monk-detach-running-emacsen "monk-detach")
(declare-function monk-detach-describe-emacsen "monk-detach" (emacsen))
(declare-function monk-detach-log-path "monk-detach" (name))
(declare-function monk-detach-script-path "monk-detach" (name))
(declare-function monk-detach-notify-command "monk-detach" (title text))

(defvar monastery-emacs-version 30
  "The oldest emacs-plus major version acceptable: the floor, not a pin.
The newest `emacs-plus@N' in the tap at or above this is what gets
built when `monastery-emacs-follow-newest' is set.")

(defvar monastery-emacs-follow-newest t
  "When non-nil, install the newest `emacs-plus@N' the tap offers.
Off, the formula is `monastery-emacs-version' exactly.")

(defvar monastery-emacs-checkout nil
  "The Emacs source checkout kept on master by the dev rule, or nil.
With it the rebuild reason can say how many commits behind the build is.")

(defconst rulebook-emacs-tap "d12frosted/emacs-plus")
(defconst rulebook-emacs-stem "emacs-plus")
(defconst rulebook-emacs-apps '("Emacs.app" "Emacs Client.app")
  "Bundles the formula ships, linked into /Applications.")
(defconst rulebook-emacs-upstream "https://github.com/emacs-mirror/emacs"
  "Where emacs-plus@N builds from: its master branch, at build time.
`git ls-remote' here says what a rebuild would compile.")
(defconst rulebook-emacs-force-env "RULEBOOK_EMACS_FORCE"
  "Environment variable that carries the force flag into a detached build.
The `emacs' make target sets it with FORCE=1; so does the script
`rulebook-emacs-run' writes when asked to force.")
(add-to-list 'monk-detach-environment-variables rulebook-emacs-force-env)
(defconst rulebook-emacs-detach-name "make-emacs"
  "The name of the detached job, its log and its script.
All three live under the Monk state directory.")

(defun rulebook-emacs-forced-p ()
  "Whether this process was asked to rebuild regardless of the source commit."
  (let ((v (getenv rulebook-emacs-force-env)))
    (and v (not (member v '("" "0" "no" "nil"))))))

(defun rulebook-emacs-formula (m)
  "Return the emacs-plus formula for M.
The newest the tap offers, with `monastery-emacs-version' as the floor."
  (or (and monastery-emacs-follow-newest
           (monk-brew-latest-formula m rulebook-emacs-stem rulebook-emacs-tap monastery-emacs-version))
      (format "%s@%s" rulebook-emacs-stem monastery-emacs-version)))

(defun rulebook-emacs-older-formulae (m formula)
  "Return the installed `emacs-plus@N' on M older than FORMULA.
Those are what a version switch leaves behind; brew never removes a
versioned keg by itself."
  (let ((want (and (string-match "@\\([0-9.]+\\)\\'" formula) (match-string 1 formula))))
    (seq-filter (lambda (name)
                  (and (string-match (format "\\`%s@\\([0-9.]+\\)\\'" (regexp-quote rulebook-emacs-stem)) name)
                       want
                       (version< (match-string 1 name) want)))
                (monk--brew-installed-names m))))

(defun rulebook-emacs-probe (m formula)
  "Start FORMULA's Emacs on M once per run; return (STARTED COMMIT BINARY).
STARTED is nil with the last line of the failure when the binary does
not start; COMMIT is `emacs-repository-version' when the build knows
it, else nil; BINARY is its path.  Nil when FORMULA is not installed.
One start answers both questions: an Emacs with native compilation
takes a moment to come up, and the check asked twice before."
  (monk-with-run-cache (list 'emacs-probe (oref m name) formula)
    (let* ((prefix (monk-brew-opt-prefix m formula))
           (binary (and prefix (concat prefix "Emacs.app/Contents/MacOS/Emacs"))))
      (cond
       ((null prefix) nil)
       ((not (file-executable-p binary)) (list nil nil binary))
       (t (let ((exec (monk-exec m binary "--batch" "--no-init-file"
                                 "--eval" "(princ (or emacs-repository-version \"\"))")))
            (if (monk-exec-ok-p exec)
                (let ((v (string-trim (monk-exec-output exec))))
                  (list t (and (string-match-p "\\`[0-9a-f]\\{7,40\\}\\'" v) v) binary))
              (list nil (car (last (split-string (monk-exec-output exec) "\n" t))) binary))))))))

(defun rulebook-emacs-broken-p (m formula)
  "Return a reason when FORMULA's Emacs on M does not start, else nil.
The `Library not loaded' case after a dependency upgrade: brew says
the formula is fine, the binary is not.  The smoke test tells."
  (pcase (rulebook-emacs-probe m formula)
    ('nil nil)                          ; not installed: brew install handles it
    (`(nil ,_ ,binary) (if (file-executable-p binary)
                           (format "%s does not start: %s" (file-name-nondirectory binary)
                                   (cadr (rulebook-emacs-probe m formula)))
                         (format "%s is missing" binary)))
    (_ nil)))

(defconst rulebook-emacs-commit-marker-name ".monk-source-commit"
  "File under the formula's keg: the upstream commit it was built from.
emacs-plus builds from a tarball of master, so the binary never carries
`emacs-repository-version'; Monk writes this after each build with the
commit `rulebook-emacs-upstream-commit' saw at that time.  Inside the
keg, so a version switch or a brew uninstall takes it along.")

(defun rulebook-emacs-commit-marker-path (m formula)
  "Return the path of the commit marker for FORMULA on M.
Nil when FORMULA is not installed.
Through brew's opt link, so it follows the keg that is linked."
  (let ((prefix (monk-brew-opt-prefix m formula)))
    (and prefix (concat prefix rulebook-emacs-commit-marker-name))))

(defun rulebook-emacs-marker-commit (m formula)
  "Return the commit recorded in FORMULA's marker on M, or nil."
  (let ((marker (rulebook-emacs-commit-marker-path m formula)))
    (when (and marker (file-readable-p marker))
      (let ((v (string-trim (monk-file-read m marker))))
        (and (string-match-p "\\`[0-9a-f]\\{7,40\\}\\'" v) v)))))

(defun rulebook-emacs-installed-commit (m formula)
  "Return the source commit the installed FORMULA on M was built from.
A git build knows it as `emacs-repository-version'.  A tarball build,
emacs-plus for one, does not; then the marker Monk wrote after the
last build answers (`rulebook-emacs-commit-marker-path').  Nil when
neither knows."
  (or (cadr (rulebook-emacs-probe m formula))
      (rulebook-emacs-marker-commit m formula)))

(defun rulebook-emacs-upstream-commit (m)
  "Return the commit a rebuild on M would compile, or nil when offline.
That is upstream master's head.  One `git ls-remote' per run."
  (monk-with-run-cache (list 'emacs-upstream (oref m name))
    (let ((exec (monk-exec m vc-git-program "ls-remote" rulebook-emacs-upstream "refs/heads/master")))
      ;; only the ref line counts: ssh warnings share the stream
      (and (monk-exec-ok-p exec)
           (monk--git-remote-head (monk-exec-output exec) "master")))))

(defconst rulebook-emacs-unknown-commit-reason
  "installed build does not know its source commit; rebuilding on request"
  "The reason when neither the binary nor the marker says what was built.
Only the first build on a machine, or a keg from before the marker:
The `emacs' make target acts on it once, writes the marker, and from
then on the commit comparison decides.  `rulebook-emacs-due' never acts on it.")

(defun rulebook-emacs-behind-text (m have want)
  "Return the rebuild reason for a build from HAVE while master is at WANT on M.
With the Emacs source checkout at hand (`monastery-emacs-checkout',
kept on master by the dev rule, so it holds both commits once it
fast-forwarded), say how many commits that is and what the newest
one did; without it, the two ids."
  (let* ((checkout (and monastery-emacs-checkout (monk-machine-path m monastery-emacs-checkout)))
         (git (lambda (&rest args)
                (condition-case nil
                    (apply #'monk--git-in checkout args)
                  (error nil))))
         (count (and checkout (monk-git-checkout-p checkout)
                     (funcall git "rev-list" "--count" (format "%s..%s" have want))))
         (count (and count (string-match-p "\\`[0-9]+\\'" count) (string-to-number count)))
         (newest (and count (> count 0)
                      (funcall git "log" "-1" "--format=%s" want))))
    (cond
     ((and count (> count 0))
      (format "built from %s, %d commit%s behind upstream master at %s%s"
              (substring have 0 10) count (if (= count 1) "" "s") (substring want 0 10)
              (if (and newest (not (string-empty-p newest)))
                  (format " (newest: %s)" (truncate-string-to-width newest 70 nil nil "…"))
                "")))
     (t (format "built from %s, upstream master is at %s"
                (substring have 0 10) (substring want 0 10))))))

(defun rulebook-emacs-brew-outdated-p (m formula)
  "Return non-nil when brew calls FORMULA on M outdated.
From the last look for pending updates when there was one, which
costs nothing; `brew outdated' itself, a second of Ruby, only before
any look."
  (let ((pending (monk-updates-pending-p m formula)))
    (if (eq pending 'unknown)
        (monk-brew-outdated-p m formula)
      pending)))

(defun rulebook-emacs-rebuild-reason (m formula &optional on-request)
  "Return why FORMULA on M must be rebuilt, or nil when the build is current.
In order: forced; broken binary; brew calls it outdated (a formula
revision); the installed commit is behind upstream master.  A binary
that cannot say its commit is due only with ON-REQUEST (the `emacs'
make target),
since brew's version string never moves for a master build and a
timed check has no way to see a change there."
  (let ((broken (rulebook-emacs-broken-p m formula)))
    (cond
     ((rulebook-emacs-forced-p) "forced rebuild")
     (broken broken)
     ((rulebook-emacs-brew-outdated-p m formula) "brew says outdated")
     (t (let ((have (rulebook-emacs-installed-commit m formula))
              (want (rulebook-emacs-upstream-commit m)))
          (cond
           ((null have) (and on-request rulebook-emacs-unknown-commit-reason))
           ((null want) nil)            ; offline: cannot tell, do not churn
           ((string-prefix-p have want) nil)
           (t (rulebook-emacs-behind-text m have want))))))))

(defun rulebook-emacs-rebuild-reason-on-request (m formula)
  "`rulebook-emacs-rebuild-reason' for FORMULA on M, on request."
  (rulebook-emacs-rebuild-reason m formula t))

;; After a build, remember what it compiled.  A resource with no check
;; of its own: it is kept until the brew resource it watches rebuilds,
;; then its watch action writes the marker with the upstream commit the
;; run already looked up (one ls-remote per run, cached).  A dry run
;; says it would write.  Without a build the marker is not touched, so
;; an old marker stays true to the keg it describes.
(defclass rulebook-emacs-commit-marker-resource (monk-resource)
  ((formula :initarg :formula :type string :documentation "The formula whose keg gets the marker.")))

(cl-defmethod monk-check ((_r rulebook-emacs-commit-marker-resource) (_m monk-machine))
  nil)

(cl-defmethod monk-default-watch-action ((_r rulebook-emacs-commit-marker-resource))
  'record)

(cl-defmethod monk-action ((r rulebook-emacs-commit-marker-resource) (m monk-machine) action)
  (pcase action
    ('record
     (let ((marker (rulebook-emacs-commit-marker-path m (oref r formula)))
           (commit (rulebook-emacs-upstream-commit m)))
       (cond
        ((null marker) "formula not installed, no marker written")
        ((null commit) "upstream commit unknown (offline); marker not written")
        (t (monk-file-write m marker (concat commit "\n"))
           (format "recorded %s in %s" (substring commit 0 10)
                   (abbreviate-file-name marker))))))
    (_ (cl-call-next-method))))

(monk-define-resource rulebook-emacs-commit-marker rulebook-emacs-commit-marker-resource
  "Record the upstream commit FORMULA was built from, after each build."
  ((name :type string :doc "Identifies the resource.")
   (formula :type string :doc "The emacs-plus formula."))
  ()
  :classes (darwin))

;; Retiring the kegs a version switch leaves behind.  A tiny resource of
;; its own: `monk-brew' ensures presence, this ensures absence.
(defclass rulebook-emacs-retire-resource (monk-resource)
  ((keep :initarg :keep :type string :documentation "The formula to keep; older emacs-plus@N go.")))

(cl-defmethod monk-check ((r rulebook-emacs-retire-resource) (m monk-machine))
  (let ((old (rulebook-emacs-older-formulae m (oref r keep))))
    (and old (list :uninstall old :degree (monk-set-degree (length old) (length old))))))

(cl-defmethod monk-repair ((r rulebook-emacs-retire-resource) (m monk-machine) changes)
  (let ((old (plist-get changes :uninstall)))
    (apply #'monk-exec-string m monk-brew-program "uninstall" "--ignore-dependencies" old)
    (monk-run-context-clear (list 'brew-installed (oref m name)))
    (format "uninstalled %s (replaced by %s)" (string-join old " ") (oref r keep))))

(monk-define-resource rulebook-emacs-retire rulebook-emacs-retire-resource
  "Uninstall the `emacs-plus@N' kegs older than KEEP."
  ((name :type string :doc "Identifies the resource.")
   (keep :type string :doc "The formula that stays."))
  ()
  :classes (darwin))

;; The agent must never rebuild Emacs (it is an Emacs), but it can say
;; when a rebuild is due.  A read-only resource: check = the same
;; `rulebook-emacs-rebuild-reason' the build uses; repair = one desktop
;; notification per reason per day, nothing else.
(defclass rulebook-emacs-due-resource (monk-resource) ())

(defvar rulebook-emacs-due--notified nil
  "(REASON . DAY) of the last notification, so one reason notifies once a day.")

(cl-defmethod monk-check ((_r rulebook-emacs-due-resource) (m monk-machine))
  (let* ((formula (rulebook-emacs-formula m))
         (why (and (monk-brew-opt-prefix m formula)   ; not installed: `make emacs' territory
                   (rulebook-emacs-rebuild-reason m formula))))
    (and why (list :reason why :formula formula :degree 0.0))))

(cl-defmethod monk-repair ((_r rulebook-emacs-due-resource) (_m monk-machine) changes)
  (let* ((why (plist-get changes :reason))
         (formula (plist-get changes :formula))
         (day (format-time-string "%F"))
         (text (format "%s: %s.  Run `make emacs' or M-x rulebook-make-emacs." formula why)))
    (unless (equal rulebook-emacs-due--notified (cons why day))
      (setq rulebook-emacs-due--notified (cons why day))
      (require 'monk-detach)
      (call-process-shell-command (monk-detach-notify-command "Emacs rebuild due" text) nil 0))
    ;; nothing changed on purpose: a deferred repair reports skipped with
    ;; the reason, not a repair (which the next pass would count as
    ;; flapping, since the check still finds the build due)
    (signal 'monk-deferred-error (list (format "rebuild due, not done here: %s" why)))))

(monk-define-resource rulebook-emacs-due rulebook-emacs-due-resource
  "Report, never perform, a due Emacs rebuild."
  ((name :type string :doc "Identifies the resource."))
  ()
  :classes (darwin))

(defun rule-emacs-build (m)
  "On a Mac M: the note that a rebuild is due, last in the run."
  (when (monk-class-p m 'darwin)
    (rulebook-emacs-due "emacs rebuild due" :tags '(emacs) :order 'last)))

(defun rulebook-policy/install-emacs (m)
  "Emacs from emacs-plus on M, built again when its source moved.
The apps are linked in /Applications.
Five resources: the tap; the formula, which brew installs when absent
and builds again when `rulebook-emacs-rebuild-reason' says so; the
commit marker, written after each build so the next decision has a
commit to compare; the app links, which follow the keg through brew's
opt path; and the retirement of older emacs-plus kegs once the new
one is linked."
  (let ((formula (rulebook-emacs-formula m)))
    (monk-brew-tap rulebook-emacs-tap)
    (monk-brew "emacs" (list formula)
               :rebuild #'rulebook-emacs-rebuild-reason-on-request
               :require (list rulebook-emacs-tap)
               :tags '(emacs brew)
               :fatal t)
    (rulebook-emacs-commit-marker "emacs-source-commit" formula
                                  :watch '("emacs") :tags '(emacs))
    (dolist (app rulebook-emacs-apps)
      (monk-app-link (concat "/Applications/" app) (format "%s:%s" formula app)
                     :order 'last :tags '(emacs)))
    (rulebook-emacs-retire "emacs-old-kegs" formula
                           :require (list "emacs") :order 'last :tags '(emacs brew))))

(defun rulebook-emacs-needs-brew-p (plan)
  "Return non-nil when PLAN would run brew, which replaces this Emacs."
  (seq-some (lambda (r) (and (member (monk-result-type r) '("brew" "rulebook-emacs-retire"))
                             (memq (monk-result-status r) (list monk-status-would-repair monk-status-repaired))))
            (monk-run-results plan)))

(defun rulebook-running-emacs-note ()
  "Return a line naming the Emacs processes that keep the old build, or nil."
  (require 'monk-detach)
  (let ((others (monk-detach-running-emacsen)))
    (and others
         (format "%d running Emacs process(es) keep the old build until restarted:\n%s"
                 (length others) (monk-detach-describe-emacsen others)))))

(cl-defun rulebook-emacs-run (&key force dry-run detach)
  "Plan the Emacs policy for this host and act on it.
FORCE rebuilds even when the source commit matches.  DRY-RUN only
reports.  DETACH, for a live Emacs: when the plan needs brew, which
replaces the running binary, hand it to a detached batch Emacs
instead of running here; link-only plans are applied in place.
Without DETACH (a shell), converge in the foreground and exit the
process with the run's code.  Return the run, or nil when detached."
  (require 'monk-detach)
  (when force (setenv rulebook-emacs-force-env "1"))
  (let* ((m (rulebook-self))
         (note (rulebook-running-emacs-note))
         (policy-file (concat rulebook-directory "rulebook.el")))
    (cond
     ((not detach)
      (when note (princ (concat "make emacs: " note "\n")))
      (monk-detach-run m #'rulebook-policy/install-emacs rulebook-emacs-detach-name dry-run))
     (t
      (let ((plan (monk-plan m #'rulebook-policy/install-emacs)))
        (monk-run-report plan)
        (cond
         ((not (monk-run-ok-p plan))
          (message "rulebook-emacs: the plan has failures; see *monk*"))
         ((= 0 (monk-run-count plan monk-status-would-repair))
          (message "rulebook-emacs: %s is built from upstream master's head and linked; C-u to rebuild anyway"
                   (rulebook-emacs-formula m)))
         (dry-run nil)
         ((not (rulebook-emacs-needs-brew-p plan))
          (monk-converge m #'rulebook-policy/install-emacs)
          (message "rulebook-emacs: /Applications links fixed"))
         (t
          (let ((log (monk-detach-log-path rulebook-emacs-detach-name))
                (script (monk-detach-script-path rulebook-emacs-detach-name)))
            (if (yes-or-no-p (format "%sBuild %s detached now (a quarter of an hour; log %s; restart Emacs when notified)? "
                                     (if note (concat note "\n") "")
                                     (rulebook-emacs-formula m) (abbreviate-file-name log)))
                (progn
                  ;; the detached Emacs inherits the force flag and the
                  ;; monastery through the environment
                  (monk-detach rulebook-emacs-detach-name policy-file 'rulebook-emacs-detached nil)
                  (message "rulebook-emacs: building detached; watch %s, restart Emacs when it notifies"
                           (abbreviate-file-name log)))
              (monk-detach-write rulebook-emacs-detach-name policy-file 'rulebook-emacs-detached nil)
              (message "rulebook-emacs: not now.  %s runs it from a shell (or make emacs); log %s"
                       (abbreviate-file-name script) (abbreviate-file-name log))))))
        plan)))))

(defun rulebook-emacs-detached ()
  "Batch side of a detached build: converge, exit with the run's code."
  (rulebook-emacs-run))

(defun rulebook-make-emacs-batch ()
  "The `emacs' and `emacs-plan' make targets: converge or plan here.
In the foreground.  FORCE=1 forces.  `monk-dry-run' (set by the plan
target) reports only."
  (rulebook-emacs-run :dry-run monk-dry-run))

;;;###autoload
(defun rulebook-make-emacs (&optional force)
  "Install or rebuild Emacs from a live session.
Shows the plan.  A rebuild is due when the binary is broken, brew
calls the formula outdated, or upstream master moved past the commit
the installed binary was built from; with FORCE, the prefix argument,
regardless.  Link-only plans are applied here; a build runs detached,
with a log at ~/.local/share/monk/detach-make-emacs.log and a
notification when done, and this Emacs keeps the old build until
restarted."
  (interactive "P")
  (rulebook-emacs-run :force force :detach t))

(provide 'rule-emacs-build)
;;; emacs-build.el ends here
