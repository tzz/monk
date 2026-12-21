# Monk

Monk is a configuration management system. Policy is Emacs Lisp. Remote access is TRAMP. There is no server, no agent, and no template language.

## Getting started

Monk needs three things: the code (a checkout or the package, see [Install](#install)), a policy file, and an inventory. `bootstrap.sh` fetches the first and writes the other two when you have none:

```sh
sh -c "$(curl -fsSL https://raw.githubusercontent.com/tzz/monk/main/bootstrap.sh)"
sh -c "$(curl -fsSL https://raw.githubusercontent.com/tzz/monk/main/bootstrap.sh)" -- POLICY_REPO_URL [POLICY_FILE]
```

It checks for git and Emacs 29, clones Monk into `./monk` (and the policy repository beside it when given), writes `./monk-policy/policy.el` with one harmless resource and an empty `inventory.d/` when no repository is given, and prints the plan, agent, and connect commands with the real paths filled in. It runs no Emacs and installs nothing. Running it again clones nothing twice. `MONK_REPO`, `MONK_BRANCH`, and `EMACS` in the environment override the defaults. The policy file is Lisp that defines a policy function and sets `monk-batch-policy` to it. The inventory is `monk-inventory-path`: one `.el` file, or a directory of `.el` and `.json` fragments. Keep the policy and the inventory in one git repository. Each case below ends with the machine in the inventory, a plan you have read, and, when the machine must enforce itself, an agent.

**First machine, nothing exists yet.** Clone Monk. Write `policy.el` with a policy function and `(setq monk-batch-policy #'my-policy)`. Set `monk-inventory-path` in the same file. Run `M-x monk-enroll`: it gathers facts, proposes a group, writes the host entry, and saves the inventory. Run `(monk-run-report (monk-plan (monk-local-machine) #'my-policy))` and read the plan. Press `a` in `*monk*` to apply. To keep the machine enforced, answer `plan the agent install` when `monk-enroll` asks, or run `M-x monk-enroll-plan-agent` later. Commit the policy and the inventory.

**New machine, repository checkout present.** Run `bootstrap.sh` with the policy repository URL, or clone Monk and the policy repository by hand. Start the agent: `emacs --batch -L monk/lisp -l policy.el -f monk-agent-main` (or install it through `monk-enroll-plan-agent`). The host is not in the inventory, so the agent enrolls it `ON PROBATION`: every converge is a dry run. Read its plans with `M-x monk-connect` → `local`. When the plan is right, run `M-x monk-enroll-accept`. The next converge is real. Commit the new inventory fragment (`HOST.el` or `HOST.json`).

**Remote machine, local checkout.** The remote machine needs ssh and nothing else. From your Emacs, run `C-u M-x monk-enroll` and type `user@host`. Monk gathers facts over TRAMP and writes the entry with `:address` and `:user`. Plan and apply from here: `(monk-plan (monk-inventory-find 'host) #'my-policy)`, then `a`. `monk-watch-start` polls remote hosts for drift. There is no agent on the remote machine, so nothing is enforced while your Emacs is closed.

**Remote machine, remote checkout.** Clone Monk and the policy repository on the remote machine, then start the agent there as in the second case. Accept the host from the machine itself, or from here: `monk-enroll-accept` on its line in `M-x monk-inventory-edit` after the fragment arrived in the repository. Connect from here with `M-x monk-connect` and pick the host. The connection goes over TRAMP to the agent's socket. `g`, `a`, `i`, `W` steer that agent. Set `monk-agent-policy-repo` in the policy file so the agent fast-forwards the checkout before each full converge.

**Other cases.**

- An inventory defined in code: run `M-x monk-inventory-migrate` once. It writes the tree to `monk-inventory-path`. Then delete the `monk-inventory-define` form.
- A machine that must never enroll itself: set `monk-agent-unknown-host` to `abort` in the policy file. The agent exits with code 3 and names the host.
- A machine with no inventory at all: do not set `monk-inventory-path`. The agent runs the policy on the bare machine, with facts and classes but no vars or groups. An inventory directory that exists but is empty is not that case: the agent enrolls the host there, on probation, under a new root group `world`.
- An existing Linux machine: with [enroll](https://git.mig5.net/mig5/enroll) on `PATH`, `monk-enroll` offers to harvest the installed packages, changed `/etc` files, services, and users into a starting policy in `*monk-import*`.
- A fleet: one fragment per host in the inventory directory. Each new machine adds one file. Edit groups and vars in `M-x monk-inventory-edit`, then commit.

## The rulebook: a complete policy

The monk follows the rulebook in its monastery. `rulebook/` is a complete policy for the machines one person uses, laptops and servers, Macs and Linux boxes, written as rules, so that the first policy file you write can be none at all. A rule is one file under `rulebook/rules/` that prescribes one thing and provides the feature `rule-NAME`: `dotfiles` (directories and symlinks into one checkout), `packages` (brew taps and formulae on a Mac, apt lists per class under sudo), `macos` (`defaults write`), `system` (sudoers, sysctl, crontabs, docker), `repos` (plain clones kept fast-forwarded), `dev` (the checkouts you work in and the `load-path` file, see [Development and testbed checkouts](#development-and-testbed-checkouts)), `emacs-build` (Emacs from emacs-plus, rebuilt when upstream master moved; `make emacs` from a shell, `rulebook-make-emacs` from a session), `ssh-agent` (the Homebrew ssh-agent under launchd, its socket published through `launchctl setenv`), `swiftbar` (menu bar plugins, among them `monk-status.1h.sh`, a dot for what the last converge left pending), and `sync` (rsyncs to hosts that have no checkout). Each rule defines `rule-NAME`, `rule-NAME-sudo`, or both: functions of the machine that add resources, read from `monastery-*` variables, and add nothing when those are empty.

The monastery is a directory of your own, outside this repository and private, since it names your hosts: `monastery.el` sets `monastery-rules`, the rules in force in the order they run (a symbol each, or `(NAME :when GUARD)` for a rule some machines skip), and the site-wide settings (`monastery-leader-class`, the one machine that keeps the reference copies; `monastery-ssh-class`, the machines that hold the ssh key, the others clone over https; `monastery-dotfiles-root`; the Emacs version floor); `inventory.d/` is the inventory; `dotfiles.el`, `packages.el`, `system.el`, `repos.el`, `sync.el`, `macos.el`, `projects.el` are each one `setq` of the data a rule reads; `rules/` holds rules of your own, and a name there shadows a shipped rule; `files/` holds files the rules install by content, searched before the rulebook's own `files/`. `monastery.example/` is a small complete one to copy. The rulebook finds the monastery through `$MONASTERY`, else `rulebook-monastery-directory`, else `~/.config/monk/monastery`, and loads it, its data files and its rules by path when `rulebook.el` loads, so the agent's stale check and `rulebook-reload` see every edit; the monastery directory joins `monk-agent-policy-directories` for the same reason.

Three policies, two scopes: `rulebook-policy/user` runs every rule's user part, `rulebook-policy/sudo` every rule's sudo part (so a plan of the first never opens a sudo connection), `rulebook-policy/all` both, for the agent. In a session: `rulebook-plan`, `rulebook-plan-sudo`, `rulebook-check`, `rulebook-plan-tags`, `rulebook-watch`, `rulebook-query`, `rulebook-projects-edit`, `rulebook-reload`; the sync rule adds `rulebook-sync-plan` and `rulebook-sync-watch`. From a shell:

```sh
MONASTERY=~/monastery emacs --batch -L monk/lisp -L monk/rulebook -l rulebook -f rulebook-batch        # converge this host once
MONASTERY=~/monastery emacs --batch -L monk/lisp -L monk/rulebook -l rulebook -f rulebook-local-agent  # the loop
```

`rulebook-install-local-agent` plans the launchd job or the systemd user units that run `rulebook-local-agent` at login, with `MONASTERY` in their environment (`monk-agent-launchd-units` and `monk-agent-units` take `:function` and `:environment`). `rulebook-agent`, from the sync rule, is the loop with the user policy and then the sync to the destinations named on the command line, in `$RULEBOOK_SYNC_DEST` (comma-separated), or `monastery-sync-default`; resources of the sync are named per destination, `home files → work`. `monastery-sync-pusher-guard`, a CELL guard over this machine (for instance `(class development)`), limits the sync to the machines it holds for: elsewhere `rulebook-agent` runs the user policy alone and says so, so a home machine with no route to the destinations does not probe them and skip every transfer each hour. Every agent entry names the git checkout that holds the monastery as `monk-agent-policy-repo` (the superproject and `monk-agent-policy-submodule` when the monastery is a submodule), pulled before each full converge, so a run never applies the package sets its own repos rule is about to replace.

A destination can be kept enrolled rather than only copied to. When it is a machine of the inventory and `monastery-sync-enroll-guard` (a CELL guard over that machine, for instance `(class pushed)` with `pushed: true` on the host) is true, the sync pushes the monastery to `monastery-sync-monastery-path` there and every project checkout the machine has, each a `monk-git-push` from this machine's checkout of the same project, and then, unless `systemctl --user is-active monk-agent` answers there, runs the bootstrap over ssh: the system Emacs loads the pushed rulebook and runs `rulebook-enroll-batch`, which installs and starts the user units for `rulebook-local-agent`. From then on the destination's own agent converges the user policy for itself, and that policy holds its own agent units (the sync rule adds them, first in the run, where the enroll guard holds for the machine itself): a changed unit text, or a unit file another machine wrote into a shared home, is written, loaded, and the agent restarts into it; the bootstrap is for the first start only. On that machine `monastery-dev-pull-guard` set to `(not (class pushed))` makes the dev rule's checkouts received: never cloned, pulled or pushed from there, skipped while absent; and an entry of `monastery-rules` can carry a guard, `(dotfiles :when (not (class pushed)))`, to keep a rule off such a machine. This is for a host with no key and no route to the forges: it never pulls, it is pushed to. `make compile` compiles the rulebook against the example monastery; the package tarball leaves it out, since it is a policy, used from a checkout.

## Install

Monk is one multi-file package; `monk.el` carries the headers (`Package-Requires: ((emacs "29.1"))`). From a checkout, `make package` builds `dist/monk-VERSION.tar` the way `package.el` and MELPA build it (every `lisp/*.el` flat, a generated `monk-pkg.el`), and `M-x package-install-file` on that tarball installs it; `make package-test` does that into a throwaway `package-user-dir` and fails when a file does not compile or an entry point lacks an autoload. Until Monk is on MELPA, the recipe it will use is

```elisp
(monk :fetcher github :repo "tzz/monk" :files ("lisp/*.el"))
```

and `package-vc-install` works with the same source: `(package-vc-install '(monk :url "https://github.com/tzz/monk" :lisp-dir "lisp"))`. Optional libraries stay optional: `monk-embark` loads only with Embark present, `monk-translate` asks a model only when `efrit` is loaded (or `monk-translate-ask-function` is set), `monk-history` needs an Emacs built with SQLite, `monk-etcd` an etcd. Nothing in Monk requires them.

A second machine that runs only local policy needs the checkout (or the package), a policy file, and an agent: `emacs --batch -L PATH/TO/monk/lisp -l POLICY.el -f monk-agent-main` with `monk-batch-policy` set in the policy file, or a batch entry of the policy's own passed as `:function` to `monk-agent-launchd-units` / `monk-agent-units` so launchd or systemd keeps it running. The agent serves its socket on that host, so `monk-connect` from a session there works as on any other.

## Model

A policy is a function of one argument, the machine. The function calls resource constructors. Monk collects the resources, then checks and repairs each one on the machine. This is the Chef compile and converge split.

Each resource ends in one of six states. `kept` means the machine already matched. `repaired` means Monk changed it. `would-repair` means a dry run found a difference. `partial` means some of the resource holds and the rest failed. `failed` means the repair raised an error. `skipped` means a guard, class, or requisite did not match. These are the CFEngine promise outcomes.

Each result carries the machine, the resource name, its type, a degree from 0 to 1, the changes as a plist, a comment, and a unified diff for file content. The degree says how much of the resource holds. A package set with 121 of 123 packages installed that fails to install the rest reports `partial` with degree 0.98. Dry run returns the same shape as a real run. This is the Salt result shape.

Conditions are classes. Facts produce hard classes such as `darwin`, `debian`, `ubuntu`, `noble`, `arm64`. Inventory variables with the value `t` produce soft classes such as `home_leader`. Group names produce classes too. A resource with `:classes '(debian)` runs only on Debian-family hosts.

Richer conditions are CELL guards. See [Guards: CELL and CEL](#guards-cell-and-cel).

Monk runs passes until a pass repairs nothing, with a cap of `monk-max-passes`. A second pass after repairs confirms that the repairs held. A resource that repairs in more than one pass is flapping: a repair that held would be kept afterwards, so a second repair means another resource undid it, or its check and repair disagree. The passes need not be adjacent. With A undoing B, B undoing C, and C undoing A, each repairs every third pass. The classic two-resource case is one that installs a package and one that removes it. The run stops at the second repair of any resource, the report names the flapping resources, and `monk-run-flapping` returns their keys. `monk-max-passes`, default 6, bounds the cycle length Monk can name. When the cap is reached with repairs still happening and no single resource flaps, the report says `did not converge` and `monk-run-oscillating-p` returns non-nil. `monk-run-converged-p` is true only when neither happened.

A failure never stops a run. This is the Salt execution model, not the Ansible one. A failed resource is a result with status `failed`, the pass goes on to the next resource, and only resources that `:require` or `:watch` the failed one skip because of it, with a comment that names the unsatisfied ref. Everything unrelated converges. `monk-run-ok-p` is nil when any result failed. Two opt-in exceptions: `:fatal t` on a resource ends the pass on its machine when it fails, and other machines go on (Salt's `failhard`, per resource); `:handled t` on an `:onfail` handler makes the failures it handles count as rescued when the handler succeeds, so `monk-run-ok-p` stays true (`monk-run-rescued` lists them).

## Requisites

Requisites order resources and gate them on results, as in Salt. Every constructor accepts six of them.

| Keyword | Effect |
|---|---|
| `:require REFS` | Run after REFS, and only when they succeeded. |
| `:watch REFS` | Like `:require`. When a ref changed, run the watch action after the check. A systemd unit restarts. A command runs. Set `:watch-action` to override. |
| `:listen REFS` | Like `:watch`, but the action runs once, after the run converged, however many refs changed in however many passes. Five config files change, the service restarts once. |
| `:onchanges REFS` | Run only when a ref changed in this run. |
| `:onfail REFS` | Run only when a ref failed in this run. |
| `:prereq REFS` | Run before REFS, and only when one of them would change. Monk checks the refs without repairing them to decide. Stop a service before its binary changes. A ref that is itself skipped does not count. |

A ref names a resource on the same machine, on another machine, or on a group:

```elisp
:require '("~/.ssh")                       ; same machine
:require '((kamen . "/etc/exports"))       ; host kamen
:require '((unix . "/etc/exports"))        ; every host in group unix
:require '((:ref (unix . "member") :min 2)) ; at least 2 hosts in unix
:require '((:ref (unix . "member") :fraction 0.5))
:require '((:ref "pkgs" :degree 0.9))      ; pkgs holds to 90 percent
```

Without a threshold, every matching resource must succeed. A ref that matches no resource fails the node. A cycle signals `monk-requisite-error` before anything runs.

Cross-machine refs resolve only inside `monk-orchestrate`, which compiles the policy for a set of machines and runs all resources as one graph. Machines interleave in inventory order where no requisite says otherwise. `monk-converge` runs one machine, so a ref to another machine matches nothing there.

A command without `:creates` or `:unless` is always kept. With `:watch` it becomes a handler that runs only when a watched resource changed.

## Example

```elisp
(require 'monk)
(require 'monk-file)
(require 'monk-package)

(defun my-policy (m)
  (monk-directory "~/.ssh" :mode #o700)
  (monk-symlink "~/.zshrc" "~/dotfiles/zshrc")
  (monk-line-in-file "/etc/sudoers" "me ALL=(ALL) NOPASSWD: ALL"
                     :regexp "^me " :sudo t)
  (monk-file "/etc/myapp.conf" :content "level=3\n" :sudo t)
  (monk-systemd-unit "myapp.service" :watch '("/etc/myapp.conf"))
  (when (monk-class-p m 'darwin)
    (monk-brew "tools" '("jq" "ripgrep"))))

;; Plan, then apply.  The plan is a dry run.  Apply repeats the same
;; policy on the same machines and compares the outcome with the plan.
(let ((plan (monk-plan (monk-local-machine) #'my-policy)))
  (monk-run-report plan)
  (monk-run-report (monk-apply plan)))

;; Remote host.
(monk-run-report (monk-converge (monk-machine :name "pi" :address "pi.local" :user "pi")
                                #'my-policy))

;; Several hosts as one graph, so cross-machine requisites resolve.
(monk-run-report (monk-orchestrate (monk-inventory-select 'home) #'my-policy))

;; Keep it enforced.  Local drift fires within a second; remote hosts
;; are polled.  Plans show up in *monk*; press a there, or set
;; monk-watch-mode to autopilot.
(monk-watch-start (monk-inventory-select 'home) #'my-policy)
```

## Declared parameters

Every constructor is defined with `monk-define-resource`, which declares its positional and keyword parameters with a type, a default, choices, aliases, and a one-line doc, the way an Ansible module declares its `argument_spec`. A call is checked when the policy compiles: an unknown keyword, a wrong type, a value outside the choices, a missing required parameter, or two parameters that exclude each other signals `monk-argument-error` with the parameter list, for example `Unsupported parameter for monk-directory: :mdoe.  Supported parameters include: :group, :mode, :owner`. An explicit nil for an optional parameter means not given. The same declaration writes the constructor's docstring and fills `monk-resource-specs`, which the documentation and the importers read.

## Unreachable machines

A machine that does not answer is not a failed policy. When a connection fails, at fact time or during a resource, every remaining resource on that machine gets the status `unreachable` (Ansible's `dark`) without being tried, resources on other machines that require one of them skip with `HOST is unreachable`, and the run's `monk-run-unreachable` lists the machine and the first line of the error. Unreachable results have their own purple glyph and count and stay out of the degree math. `monk-run-ok-p` is nil unless the machine has `ignore-unreachable`, set by the inventory variable `ignore_unreachable`, for a laptop that comes and goes. Batch entry points exit with Ansible's bit-safe codes from `monk-run-exit-code`: 0, 2 when something failed, 4 when a machine was unreachable, 6 for both; the run-end event carries `exit_code` and `unreachable`.

## Transports

A remote machine is reached through the TRAMP method in its `method` slot, `monk_method` in the inventory, default `ssh`. Any method TRAMP implements `process-file` and the file operations for works unchanged: `rpc` (tramp-rpc's persistent server, much faster for the many small checks a converge makes) is the reason the slot exists. Two things keep a faster method from being a trap. Before the facts, `monk-machine-settle-method` runs `true` over the machine's method with `monk-tramp-probe-timeout`; when that fails and `monk-tramp-fallback-method` (`ssh`) answers, the run goes over the fallback, the machine records why in `method-fallback`, and the report says `over ssh, not rpc: REASON`. So an rpc server that is down, not yet deployed, or being replaced costs one probe, not the machine. And a resource can name its own transport with `:method`, for the one that cannot go the usual way: `(monk-command "rebuild rpc server" ... :method "ssh")` on an rpc machine. The override is bound around that resource's check, diff, repair, and verify only, and such a resource runs serially, outside the parallel batches that share a connection. Sudo hops are unchanged and follow the machine's method, so `:method "ssh"` is also the way to escalate on a machine whose method cannot hop.

## Run controls

`:changed-when` and `:failed-when` on `monk-command` take a function of the `monk-exec` or a CELL form over `(rc)`, `(stdout)`, and `(stderr)`. With `:changed-when` the command runs on every pass as a query and is repaired only when the predicate holds, so a command can have a real check without `:creates`. `:failed-when` replaces the exit-code rule in both directions. A predicate that errors fails the resource with the reason. Ansible's `changed_when` and `failed_when`.

`:no-log t` on any resource replaces the result's changes, diff, and comment with `[censored: no-log]` before anything records or shows them: the ledger, the history, etcd, the socket, the reports, and the log. Status and degree stay. A `line-in-file` with `:no-log` also hashes the line out of its resource name. Ansible's `no_log`.

A resource that needs the network says which endpoints, `HOST:PORT`. `monk-git` names its remote (`github.com:443` for https, `git.sv.gnu.org:22` for `user@host:path`), `monk-brew` and `monk-brew-tap` name `github.com:443` (`monk-brew-network-hosts`), `monk-rsync` its remote sides (22 for `host:path`, 873 for `rsync://`), `monk-repo-file` and `monk-repo-tree` their URL (a `:checkout` is local); `:network HOST` or `:network (HOST ...)` on any resource adds to that, so a `monk-command` that fetches can say `:network "https://example.org/"` and one that sshes `:network "work-box"`; a URL gives its host and its scheme's port (`monk-network-scheme-ports`), an explicit `:PORT` wins, a bare name is port 22 (`monk-network-default-port`). Before a resource's check, each endpoint is probed once per run, in stages that each cost nothing or little and stop at the first no: the operating system must have a default route (`ip route show default`, `route -n get default`), else every endpoint is offline and no packet leaves the machine; the host's domain must not have been found down earlier in the run (the inventory `domain` of a machine with that address, else `monk-network-domain` of the name; a host with domain nil is neither marked nor covered), so one failed connect into a domain is the last one into it that run; an ssh alias is mapped to its `HostName` through `ssh -G`, which reads the configuration and opens nothing, so a short work alias counts as online when its real host is; the name must resolve (`getent ahosts` on glibc, `dscacheutil` on macOS, the Lisp lookup as the fallback), which tells a network with no resolver at once; and a TCP connect to the port must get an answer within `monk-network-connect-timeout` (2 s), a connection or a refusal either, which tells a laptop whose resolver still answers from its cache with the radio off, as macOS does. `localhost` and the loopback addresses never count. A site that reads a connect to a closed port as a scan can turn the last stage off: `monk-network-probe` is `t` (everything), `resolve` (the lookup only, no connect), or nil (no probe, every host assumed up); and the inventory variable `probe` nil on a machine or a group (`(work :vars ((probe . nil)))`) does the same for the resources on those machines. When an endpoint is found not to be there, `monk-offline-policy` decides: `skip` (the default) skips the resource with `offline: github.com:443 is not reachable (github.com:443 does not answer)`, or `(no default route)`, or `(github.com found down this run, not probed)`, and the run line counts them apart as `offline: N`, so a laptop on a plane shows kept and offline and nothing red; `kept` reports them kept with the same comment, for a run that must stay green; `fail` is the old behaviour, the command runs and fails on its own. An endpoint that answers and then fails the command is the command's own failure to report, as before, with one exception: when the command's own words say the network is gone (`Could not resolve host`, `Failed to connect to`, `Network is unreachable`, the `monk-network-offline-signatures`), the probe was fooled, by a resolver cache or a link that dropped since, and the resource is offline per the policy after all, the endpoint marked down for the rest of the run. Off the network the brew class-init also skips `brew update` with one quiet line instead of a wall of `Could not resolve host`. A chain converges up to its network dependency and not past it: an offline resource never satisfies a requisite, under `kept` as under `skip`, so what `:require`s it skips with the path spelled out, `offline: github.com:443 is not reachable (github.com:443 does not answer) (require ~/src/x) (require build)`, and the offline count covers the whole chain behind the host. Resources before the dependency, and beside it, run as usual.

A host that is there but turns us away is handled the same way, under its own name. When a resource fails with ssh's `Permission denied (publickey`, sshd's `Not allowed at this time` (its `MaxStartups` throttle), a connection closed or reset during the key exchange, or `Too many authentication failures` (`monk-network-refusal-signatures`), every endpoint that resource names is marked refused for the rest of the run: the next resource to one of them skips with `refused: box.example.org:22 ssh refused our key` instead of connecting, dependents skip behind it, and the run line counts them as `refused: N`. One knock per host per run, since the second answer would be the first one again, and sshd counts every try. The resource that did knock keeps its failure, with the comment cut to the lines that matter rather than sixty of `ssh -v`.

Every ssh, git and rsync Monk starts needs an ssh agent, and the usual way to lose one is a stale `SSH_AUTH_SOCK`: a shell opened before the agent was replaced, or a job started with a path that is gone. The agent (and any run through `monk-ssh-agent-adopt`) checks that the variable names a live socket; on macOS, when it does not, it asks `launchctl getenv SSH_AUTH_SOCK` for the one a launchd-started agent published, adopts it for its children, and says so. The agent's second banner line is `ssh agent: PATH`, `ssh agent: PATH (from launchctl; SSH_AUTH_SOCK was stale)`, or in yellow `ssh agent: none (SSH_AUTH_SOCK=... is dead)`; the check runs again before every converge, since a launchd agent under `KeepAlive` comes back on a new socket, and a change is printed.

`:tags '(ssh slow)` on any resource lets a run select by name: `(monk-plan machines policy :tags '(ssh) :skip-tags '(slow))`. The rules are Ansible's `evaluate_tags`: `always` runs unless a skip names it or `all`, `never` runs only when named, `all`, `tagged`, and `untagged` select by presence of tags. The selection feeds `:only`, so requisites still pull in what a selected resource needs and everything else compiles and reports `skipped`. A selection that matches nothing runs nothing. `monk-check-policy` lists the tags in use.

`:serial` on `monk-orchestrate` rolls a change out in batches: `:serial 1`, `:serial "25%"`, or a list such as `'(1 "25%" "100%")` whose last entry repeats. The graph is one, so a resource in a later batch can `:require` one from an earlier batch, but a batch runs to convergence before the next starts. `:max-fail-percentage 20` is the circuit breaker: when more than that share of a batch's machines failed or were unreachable, the remaining batches do not start and their resources report `skipped` with `an earlier batch failed past :max-fail-percentage`. Failures count per batch, not cumulatively, which departs from Ansible on purpose (its cumulative count is an accident of the code). The run records `monk-run-batches` and `monk-run-stopped-at-batch`; the `*monk*` row shows `b2`, or `b3×` for a batch that never started, and the header says where it stopped. A plan never stops.

`(monk-check-policy MACHINES POLICY)` compiles with no connection at all: machines use the facts they have, cached or none. It returns the nodes, every tag in use, per-machine compile errors such as a bad CELL form or an unknown keyword, and requisite refs that resolve to nothing. With `:tags`/`:skip-tags` it also returns the keys the selection would run. `monk-ui-check-policy` shows it in `*monk-check*`, with `.` to jump to a resource. `emacs --batch -l monk -f monk-batch-check POLICY-FILE` prints the same and exits 1 on a problem, for CI. Ansible's `--syntax-check`, `--list-tasks`, and `--list-tags`.


These come from Salt and apply to any resource.

`:retry PLIST` tries a failed check or repair again inside the same pass: `(:attempts 3 :interval 5 :backoff 2 :splay 1 :until success)`. `:attempts` is the total number of tries, `:interval` the wait before try two, each later wait is the previous one times `:backoff`, `:splay` adds up to that many random seconds, `:until` is `success`, `failure`, or a function of the result that says when to stop (Ansible's `until`). `:retry t` takes `monk-retry-defaults` (2 tries, 30 seconds, no backoff). `monk-retry-max-interval` caps one wait. The wait uses `sit-for`, so the display updates and `C-g` works; the run is still synchronous. A plan reports the retry policy and does not wait. The result comment says `attempt N of M` when more than one try ran.

`:verify` on `monk-command` runs after the command: a `(PROGRAM . ARGS)` list that must exit zero, or a function of the machine that returns nil or a reason. A failed verification fails the resource with the output as comment. Salt's `check_cmd`. Other resources need none, because the next pass re-checks them.

`:order 'first` or `:order 'last` breaks ties among resources the graph does not order. Requisites always win.

Each resource type can say when it cannot work on a machine (`monk-resource-available-p`): brew, apt, salt, and systemd-unit check for their program once per run and the resource is `skipped` with the reason, for example `brew is not on this machine`, instead of failing on its first command. Salt's `__virtual__`.

Each resource type can run something once per run per machine before its first resource (`monk-resource-class-init`): apt runs `apt-get update` (off with `monk-apt-update` nil), brew runs `brew update` and installs with `HOMEBREW_NO_AUTO_UPDATE=1`. Salt's `mod_init`.

Resources of one type on one machine with no requisite between them can run as one call (`monk-resource-aggregate`): several `monk-apt` or `monk-brew` sets (any package manager) install in one command, several `monk-salt` states run as one `state.high`. Each member still gets its own result, with its share of the changes and a comment that says it was aggregated. Salt's `mod_aggregate`.

Resources run in parallel when nothing orders them. A pass is split into waves: a resource is in the first wave when nothing it depends on is still to run, in the second when its dependencies are all in the first, and so on. Three things order resources: requisites (`:require`, `:watch`, `:onchanges`, `:onfail`, `:prereq`); paths, so a file and a line in it, a directory and a file under it, or two edits of one crontab keep policy order; and guards, so a resource with `:only-if`, `:not-if`, or `:when` sees the machine as the resources before it left it, as it did when passes were serial. A `:fatal` resource also comes before the rest of its machine. Everything else in a wave runs together, through `monk-pool-run`. By default (`monk-parallel-threads` nil) the pool stays on the main thread: classes that prepare their commands (`monk-check-prepare`: `monk-git`'s `ls-remote` and `fetch`, `monk-rsync`'s dry run, `monk-git-push`'s inspection of the host, and any policy-side class whose check is one command) overlap through `monk-exec-batch`, the rest run one after another. With `monk-parallel-threads` t, each resource runs in its own Lisp thread and the waits inside `monk-exec` overlap, with the same results, passes, flapping, report, and `*monk*` events as serial; events and result hooks from the threads are played back on the main thread in policy order after each wave. Threads are off by default because Emacs, through 32.0.50, can abort when two threads wait on subprocesses at the same time: whichever thread leaves its wait reaps every exited process and closes the pipes, so another thread still in `select` on one of them gets `EBADF` and Emacs calls `emacs_abort`. An agent died that way during a wave on 2026-11-26.

Limits, lowest wins: `monk-parallel-jobs` (4) for a wave; `monk-parallel-class-limits` per resource type on one machine, by default 1 for `brew`, `apt`, `osx-default`, `command`, `launchd`, `systemd-unit`, and `cron` (one package database, one defaults store, one crontab, and a command is opaque), so those run one at a time while other types run beside them; the inventory variable `parallel` on a machine (`(kamen :vars ((parallel . 1)))` keeps a small board to one thing at a time); and a sudo resource is always alone, since TRAMP answers the sudo prompt synchronously. `monk-resource-parallel-p` lets a class opt out entirely. `monk-parallel-jobs` 1 is the old serial engine. Measured on one machine against a remote that answers in half a second: a policy of 20 symlinks, 6 directories, 12 checkouts behind, and 6 commands of 0.3 s converged in 20.5 s serially, 8.9 s at the defaults (threads, 4 jobs, commands one at a time), and 4.2 s with 8 jobs and `("command" . 8)`; the same policy with nothing to do took 6.3 s, 2.8 s, and 1.5 s.

`monk-run-context-get`, `monk-run-context-put`, and `monk-with-run-cache` hold values for the length of one run, keyed by anything. brew caches its installed list there and clears it after an install. Salt's `__context__`.

`(monk-orchestrate MACHINES POLICY :mock t)` compiles and orders the graph, evaluates requisites, and calls no resource: every result is `kept` with the comment `not called, mocked`. Use it in tests and to see the order before connecting anywhere. Salt's `mock=True`.

`monk-result-functions` is a hook called with every finished result and its run, for your own returner.

## Guards: CELL and CEL

`:when GUARD` runs a resource only when GUARD is true. GUARD is a CELL form or a CEL string. CELL is CEL in Lisp: a guard language over the classes, facts, inventory variables, and groups of a machine. A CELL form is data. It has no side effects, it always terminates, and Monk evaluates it on the controller without a connection to the host. Because it is data, Monk checks it when the policy compiles, and a skipped resource reports the clause that was false, for example `class linux is absent` or `(> (var disk) 100) is false: (var disk) = 50, 100 = 100`.

```elisp
(monk-symlink "~/.config/niri/config.kdl" "~/autodist/files/niri.kdl"
  :when '(and (class linux) (= (fact arch) "x86_64") (var home_leader)))
```

The forms are `(class SYM)`, `(group SYM)`, `(fact KEY)`, `(var KEY)`, `(name)`, `(local)`, the whole collections `(classes)`, `(groups)`, `(facts)`, `(vars)`, presence with `(has (fact KEY))` and `(has (var KEY))`, the logic `and`, `or`, `not`, `if`, the comparisons `=`, `/=`, `<`, `<=`, `>`, `>=`, `in`, the string tests `starts-with`, `ends-with`, `contains`, `match`, and `size`, `list`, `+`, `-`, `*`, `/`, `%`. Strings, numbers, `t`, and `nil` are literals. `:classes LIST` is sugar for `(and (class A) (class B) ...)` and combines with `:when`.

CEL is Google's Common Expression Language. A string guard is CEL. Monk translates it to CELL once, at compile time, with `monk-cel-parse`. In CEL, `classes` and `groups` are lists, `facts` and `vars` are maps, `name` is a string, and `local` is a bool. The functions `has()`, `size()`, `startsWith()`, `endsWith()`, `contains()`, and `matches()` work. `'linux' in classes` becomes `(class linux)`, so the report can name the class.

```elisp
(monk-brew "gui" '("ghostty") :when "'darwin' in classes && facts.arch == 'arm64'")
```

`monk-cell-to-cel` prints a CELL form as CEL with the fewest parentheses that CEL precedence allows, and the output parses back to an equal form. `monk-cell-explain MACHINE FORM` returns why a guard is true or false. `monk-cell-select GUARD MACHINES` returns the machines that match. `monk-cell-matches` keeps the result or error per machine.

`(get X KEY...)` walks an alist by keys and gives nil when a key is absent, so `(get (fact local) monk role)` reads a nested local fact. In CEL the same is `facts.local.monk.role`. `(machine-fact HOST KEY)`, `(machine-var HOST KEY)`, and `(machine-class HOST SYM)` read another inventory machine, so one host can depend on what another is: `(= (machine-fact leader arch) (fact arch))`. They read the facts as known, live or cached, and never open a connection; a machine with no facts yields nil.

`:only-if FN` and `:not-if FN` stay for guards that must run code on the host. Their skip comment only names the function, because Monk cannot look inside it.

`M-x monk-ui-query`, or `/` in `*monk*`, asks for a guard and shows every inventory machine with its verdict, the explanation, and its facts folded under it. `e` edits the guard, `g` gathers facts over the network for machines that have none, `TAB` unfolds a machine, `q` closes. A guard that starts with a parenthesis is CELL; anything else is CEL.

## Paths

Paths are interpreted on the target machine. A leading `~` is the home of the login user, or of root under `:sudo`. File primitives expand it through TRAMP. A symlink target with a leading `~` is expanded on the target through the `home` fact before the link is made, because a literal `~` in a link is dangling. Inside a policy, `(monk-expand "~/x")` returns the same expansion for any other use, such as a command argument.

Batch:

```sh
emacs --batch -L lisp -l my-policy.el --eval '(monk-batch-converge "my-policy.el")'
```

The policy file must set `monk-batch-policy` to the policy function.

### Naming policies

A policy file soon holds more than one policy function: the user part, the sudo part, both together for the agent, a sync, something run on request. Name them `PREFIX-policy/NAME`, with a slash before the part that says which: `tzz-policy/user`, `tzz-policy/sudo`, `tzz-policy/all`, `tzz-policy/install-emacs`. A function that returns a policy takes the same shape with a suffix: `tzz-policy/sync-for`. The slash is an ordinary symbol character in Emacs Lisp, so nothing special is needed to define or call them.

Why that and not `tzz-emacs-policy`: with the word `policy` in the middle, `tzz-emacs-policy` reads as "the policy about Emacs", and `tzz-agent-policy` as "the policy the agent runs", and the reader has to know which. With the slash the prefix says what kind of thing it is and the suffix says which one, every policy sorts together in `apropos` and completion, and `M-x` completion on `tzz-policy/` lists them all. Resources, facts, and helper functions keep the usual hyphenated names; the slash marks policies only.

## Resources

Every constructor accepts these keywords. `:only-if FN` runs the resource only when `(funcall FN machine)` is non-nil. `:not-if FN` skips it when non-nil. `:classes LIST` runs it only when the machine has every class in the list. `:when GUARD` runs it only when the CELL form or CEL string GUARD is true. `:require`, `:watch`, `:onchanges`, and `:onfail` are described above. `:sudo BOOL` performs the resource as root through a TRAMP sudo hop.

File resources in `monk-file.el`:

| Constructor | Purpose |
|---|---|
| `(monk-directory PATH &key mode owner group)` | Directory exists with mode and ownership. |
| `(monk-symlink PATH TARGET &key force)` | Symlink at PATH points to TARGET. Creates parent directories with mode 0700. |
| `(monk-file PATH &key content source mode owner group)` | File has exactly the given content or a copy of a controller-side file. Reports a diff. A symlink at PATH is replaced by a regular file, never written through: the link's target is not this resource's. |
| `(monk-line-in-file PATH LINE &key regexp state insert-after insert-before create)` | One line present or absent, in the style of Ansible `lineinfile`. |
| `(monk-absent PATH)` | Path does not exist. |

System resources in `monk-system.el`:

| Constructor | Purpose |
|---|---|
| `(monk-cron NAME SCHEDULE JOB &key user state)` | Crontab entry marked by a `#Monk: NAME` comment. |
| `(monk-git PATH REPO &key branch update submodules)` | Clone, checkout branch, fast-forward. Without `:branch` the checkout follows the remote's default branch: the check asks `git ls-remote --symref origin HEAD`, a rename on the remote (master to main) switches the checkout and its recorded `origin/HEAD`, and a check without network (`:update nil`) reads that record. The check uses `git ls-remote`, so it reads the network but does not touch the checkout. With `:submodules t`, `git submodule status` is part of the check and `git submodule update --init --recursive` follows every clone, branch switch and fast-forward, so a submodule whose pointer moved, or one never initialized, comes to the recorded commit; `submodule.recurse` need not be set on the machine. |
| `(monk-checkout PATH REPO &key branch project worktree-of after pull push load-path)` | A `monk-git` that is somebody's working copy (`monk-dev.el`): a dirty tree or a foreign branch is skipped and named, local commits are rebased, a conflict aborts; `:after` commands run when HEAD moved; see Development and testbed checkouts. |
| `(monk-user-group USER GROUP)` | Supplementary group membership. |
| `(monk-sysctl NAME VALUE)` | Live value and a line in `/etc/sysctl.d/90-monk.conf`. |
| `(monk-systemd-unit NAME &key content enabled started user-unit)` | Unit file, enablement, and active state. A unit file newer than what the manager loaded (`NeedDaemonReload=yes`, for example written by another machine that shares the home) gets a daemon-reload and, when started, a restart. Supports actions `restart`, `reload`, `stop`, `start`, `daemon-reload`. |
| `(monk-command NAME PROGRAM &key args creates unless)` | Run a command unless a path exists or a probe command succeeds. Supports action `run`. |

Each resource type declares the paths it owns through `monk-resource-paths`, for the watcher. A resource whose content is a tree, such as an rsync source, owns its subtree (`monk-resource-owns-subtree-p`). A `monk-directory` does not: it manages the directory's mode and owner, which a file written inside cannot change, so a scratch file under `~/.ssh` is not drift for it. A git checkout owns only its `.git`, so edits inside the tree do not count as drift.

Package and macOS resources in `monk-package.el`. Every package resource is one class, `monk-package-resource`, with a set of names, a `:state` (`present` installs the missing, `absent` removes, `latest` also upgrades what the manager lists as outdated), and `:hold` (t pins the packages against the manager's upgrades, `release` lifts the pin, nil leaves pins alone; a manager without pins skips the hold with a comment). Each manager is a subclass that answers a small protocol: installed names, outdated names, held names, and the command lines for install, upgrade, remove, hold, and unhold; check, repair, and aggregation live on the base class once. Package resources of one class, state, and hold on a machine aggregate into one command, and every manager runs one resource at a time on a machine (one database lock), whatever `monk-parallel-class-limits` says.

| Constructor | Purpose |
|---|---|
| `(monk-package NAME PACKAGES &key state hold cask)` | PACKAGES through the machine's own manager: the `pkg-mgr` fact picks the subclass below, and the policy compiles everywhere. A package is a string, the same name under every manager, or `(NAME :brew B :apt A ...)` with a manager's own spelling under its key (`:brew :apt :dnf :yum :pacman :zypper :apk :pkg`); `:MANAGER nil` leaves the package out on that manager, so `("ripgrep" :brew "rg")` and `("fd" :apt "fd-find")` read the same on a Mac and a Pi. A machine with no supported manager, or one for which no package is named, gets a `monk-unsupported` placeholder that reports skipped with the reason. `:cask` applies to brew and is dropped elsewhere. Ansible's `package`. |
| `(monk-brew NAME PACKAGES &key state hold cask rebuild)` | Homebrew formulae or casks. Aliases, old names, and tapped names count as installed; `latest` reads `brew outdated`; `hold` is `brew pin`. When brew refuses a formula from an untrusted tap, Monk runs `brew trust TAP` once and retries. `:rebuild` is nil, t, or a function of the machine and the formula name that returns nil or a reason: an installed formula with a reason is built again with `brew reinstall`, falling back to `brew install --overwrite` when reinstall refuses; for formulae built from a moving branch, where brew's version never changes but the source does. A rebuild resource does not aggregate with others. Class `darwin`. A `brew install` or `reinstall` runs with no time limit by default (`monk-brew-build-timeout`; a source build takes what it takes), and a build Monk did stop is reported as such, not retried with `--overwrite`. A formula rebuilt in a run is not due again in that run's later passes, whatever the rebuild rule says. |
| `(monk-brew-tap NAME)` | Homebrew tap present and trusted, where brew has `trust`. Class `darwin`. |
| `(monk-apt NAME PACKAGES &key state hold no-recommends)` | Debian packages through `apt-get`, with `DEBIAN_FRONTEND=noninteractive`; `latest` reads `apt-get -s upgrade`; `hold` is `apt-mark hold`. Class `debian`, sudo. |
| `(monk-dnf NAME PACKAGES &key state hold)` | Fedora and RHEL packages through `dnf`; `hold` is `dnf versionlock`. Class `redhat`, sudo. |
| `(monk-yum NAME PACKAGES &key state hold)` | RHEL and CentOS packages through `yum`; no holds. Class `redhat`, sudo. |
| `(monk-pacman NAME PACKAGES &key state hold)` | Arch packages through `pacman`; no holds. Class `arch`, sudo. |
| `(monk-zypper NAME PACKAGES &key state hold)` | openSUSE and SLES packages through `zypper`; `hold` is `zypper addlock`. Class `suse`, sudo. |
| `(monk-apk NAME PACKAGES &key state hold)` | Alpine packages through `apk`; no holds. Class `alpine`, sudo. |
| `(monk-pkg NAME PACKAGES &key state hold)` | FreeBSD packages through `pkg`; `hold` is `pkg lock`. Class `freebsd`, sudo. |
| `(monk-osx-default DOMAIN KEY VALUE &key type)` | macOS user default. Types `string`, `int`, `float`, `bool`, `array`. Class `darwin`. |

Bridge resources in `monk-bridge.el` call another tool installed on the target. Each call starts a Python interpreter, so use them for modules Monk lacks.

| Constructor | Purpose |
|---|---|
| `(monk-rsync NAME SOURCES DEST &key archive recursive follow-links delete excludes options reachable)` | DEST mirrors SOURCES through rsync. Check is `rsync --dry-run --itemize-changes --stats`; the changed items are the changes and the degree is the share of files already in step. `:reachable HOST` probes the ssh port first and skips with `HOST is not reachable` instead of failing. Needs rsync. |
| `(monk-git-push NAME CHECKOUT DEST &key branch remote-branch reachable transport)` | The checkout at `host:path` is at the tip of a local branch, by pushing: for a host that cannot fetch (no key, no route to the forge, a broken https helper). First contact makes the repository there with `receive.denyCurrentBranch updateInstead`, so the push moves the working tree. The check asks the host in one ssh command for HEAD, branch and dirty files; a dirty tree or a history the host made alone is a skip with the reason, never a force. Same ssh transport and `:reachable` probe as `monk-rsync`. |
| `(monk-repo-file PATH &key repo checkout path revision mode owner group)` | A file whose content is a path in a repository at a revision (`:rev` for short, default `HEAD`). `:checkout DIR` reads a working tree on the controller as it is, uncommitted edits included. `:repo URL` needs no checkout: a github.com, gitlab.com, codeberg.org, or bitbucket.org URL is read through the host's HTTP API (`monk-repo-api-hosts`; a token comes from auth-source for that host; `monk-repo-prefer-api` nil turns this off), any other URL through a bare mirror under `MONK_HOME/repos/` that is cloned once and fetched once per run (`monk-repo-fetch`), then read with `git cat-file` through vc-git, so it works offline after the first fetch. The mode follows git unless given: an executable blob lands 755. Content, diff, mode, and ownership are `monk-file`'s. |
| `(monk-repo-tree DEST &key repo checkout path revision delete mode owner group)` | Every regular file under `:path` in the repository (default the root) mirrored under DEST, with git's modes; symbolic links and submodules are skipped. The change plist lists `:write`, `:mode`, and, with `:delete`, the files under DEST the tree does not hold, with a degree over all of them; `:delete` makes the tree own the subtree for the watch. |
| `(monk-launchd LABEL &key plist loaded daemon)` | A launchd job on macOS: its plist under `~/Library/LaunchAgents` (or `/Library/LaunchDaemons` with `:daemon`) rendered from an alist by `monk-launchd-plist`, and its loaded state through `launchctl bootstrap`/`bootout`. The systemd-unit of macOS. |
| `(monk-ansible NAME MODULE ARGS &key become)` | One Ansible module. With `monk-ansible-library` set to a directory that holds the `ansible` Python package, the module runs directly: `python3 -m ansible.modules.MODULE` on the target with `{"ANSIBLE_MODULE_ARGS": ...}` on stdin and `PYTHONPATH` pointing at a zip of `module_utils`, `_vendor`, and `modules` that Monk builds once from the library and copies once to `~/.cache/monk` on each target. No controller Ansible, no inventory, no tmpdir; about 0.1s per call. Check mode passes `_ansible_check_mode` and `_ansible_diff`; the result's `diff` becomes structured entries (content or attributes), a non-zero exit without `failed` is failed, and `_ansible_new_secrets` values are masked. Without the library, the old path runs `ansible localhost -c local -m MODULE -a ... -o` on the target. Modules that live in an action plugin (`template`, `copy` with a local `src`, `fetch`, `package`, `service`) need the CLI path or a native Monk resource. |
| `(monk-salt NAME FUNCTION ARGS &key id)` | One Salt state through `salt-call --local --out=json`. Alone it uses `state.single`; independent salt resources on one machine aggregate into one `state.high` call with Salt's own requisites among them. Check uses `test=True`. `monk-salt-read-function` completes over `sys.list_state_functions`, cached per run. |

Both parse JSON and map `changed`, `failed`, `result`, `changes`, and `comment` onto Monk results. Neither is verified against a live install in this tree. The parsers are tested against captured output shapes.

## Inventory

`monk-inventory.el` holds a group tree as Lisp data. Variables merge from the root down.

```elisp
(monk-inventory-define
 '(world
   :vars ((observer . nil))
   :children
   ((home
     :vars ((mine . t))
     :children
     ((macs :hosts ((foxy :vars ((home_leader . t)))
                    (moi :address "moi.local")))
      (unix :hosts ((kamen :address "kamen.local" :user "pi"))))))))

(monk-converge-all 'self #'my-policy :dry-run t)   ; the local host by name
(monk-converge-all 'unix #'my-policy)              ; a group
(monk-converge-all '(foxy kamen) #'my-policy)      ; a list
```

A host with no `:address` is the local machine. `self` selects the host whose name matches `system-name`.

Every machine has a domain, from the inventory variable `domain`: `auto` (the default) takes it from the address when that has a dot, else from the gathered `nodename`, through `monk-network-domain` (`github.com` for `api.github.com`, `bbc.co.uk` for `www.bbc.co.uk`); a bare short name gives none, and so does a name under `.local`, `.lan`, `.internal`, `.home.arpa` and the like (`monk-network-no-domain-suffixes`), since mDNS and site-local names say nothing about a neighbour; a string names it outright, `(work :vars ((domain . "work-net")))` on a group for hosts that share a network without a DNS suffix or whose suffix would guess wrong; nil means the machine stands alone. The result is the `domain` fact and a class, `domain_work_net`, so a policy can say `:when "'domain_work_net' in classes"`, and it is the unit the offline probe marks down after one failed connect, so one probe into a domain is the last one into it that run.

Derived groups follow the facts, like Salt's derived grains or Ansible's `group_by` and `keyed_groups`. `(monk-group 'big-disk "facts.disk > 100")` puts every machine whose guard is true into `big-disk`. `(monk-keyed-groups "facts.distribution" "distro")` makes one group per value, `distro_ubuntu`, `distro_macos`. Derived membership is recomputed whenever facts arrive, live or from the cache, and `monk-inventory-select` and `(group SYM)` see it like any other group. `monk-inventory-clear-derived` forgets the rules.

### The inventory file, the editor, and enrolling

The tree can live outside the policy file: `monk-inventory-path` (default `MONK_HOME/inventory.el`) is a file or a directory. A file holds one readable tree form, written by Monk and fine to edit by hand; `monk-inventory-save` prints one host per line with groups indented under their parent, so a change is a one-line diff. A directory holds fragments, all of which are read and merged by group name into one tree: `.el` files each hold a group form or several (`(macs :hosts ((foxy) (moi :address "moi.local")))` is a complete fragment; a group that lists `:children` adds those links; vars merge per key, hosts and children append), and `.json` files in Ansible's inventory shape, an object of group name to `hosts`, `children`, `vars` (`ansible_host`, `ansible_user`, `ansible_port`, `monk_method` become address, user, port, method; other keys become vars; `{}` is a host or group with nothing to say). JSON is read and written with Emacs's own `json-parse-buffer` and `json-serialize`; a file that does not parse is an error naming it. YAML is not read: Emacs has no YAML parser and Monk does not carry one. So one file per group, one per machine, or one tree plus a `hosts.yaml` from elsewhere all work. Exactly one group must hold all the others; a host listed in two files is an error that names both. In a directory, Monk writes only files that carry its marker (a `;;; Monk inventory` header in Lisp, a `_monk` key in JSON): a new host gets `HOST.el` or `HOST.json` of its own in whichever format the directory mostly uses (which is what `monk-enroll` and a self-enrolling agent produce, so a new machine is one added file in git), Monk-written fragments are rewritten with the hosts they own, `groups.el`/`groups.json` holds the skeleton when no other fragment defines the root group, and a host that came from a hand-written file is read-only from the editor: changing it is refused with the file named. `(monk-inventory-load)` reads either shape; `M-x monk-inventory-migrate` writes a tree defined in code out once.

`M-x monk-inventory-edit` (`I` in `*monk*`) opens `*monk-inventory*`: groups fold, each host is a line with its address (`user@host:port`), method, and vars as pills, then the classes its facts gave it. `a` adds a host to the group at point, `G` a group, `r` renames, `m` moves a host to another group, `v` sets a var (completing over the vars already used; the value is read as Lisp, `t` makes a class), `V` unsets one, `e` sets address, user, port, or method, `d` deletes, `f` gathers facts live, `i` inspects, `.` opens the file at the entry, `s` saves; the header says `unsaved` until then. Every edit rebuilds the machines at once, keeping facts already gathered, so a plan after an edit sees the new tree without a reload.

`M-x monk-enroll` (`E` in the editor) adds the machine it runs on: it gathers facts, proposes a group from them (`monk-enroll-group-rules`: a Mac goes to `macs`, a Pi to `pis`, Debian and Ubuntu to `unix`; a group the tree lacks is skipped, else the deepest group that holds hosts), asks you to confirm the group, writes the entry (with `:address`, `:user`, `:method` for a remote machine; a local one gets none), saves the file, and offers the next steps: open the editor, plan the agent install for this machine (launchd on macOS, a systemd user unit elsewhere; the policy file and batch entry are asked), or, on Linux with [enroll](https://git.mig5.net/mig5/enroll) on `PATH`, harvest the machine's installed packages, changed `/etc` files, services, and users into an Ansible project and hand it to `monk-translate-import`, so a policy to start from lands in `*monk-import*`. macOS has no harvester; facts only. With a prefix argument `monk-enroll` asks for `user@host` and enrolls a machine it can reach from here.

An agent that starts on a host the inventory does not name does not guess and does not refuse: by default (`monk-agent-unknown-host`, `probation`) it enrolls the host under the proposed group with `(probation . t)`, then runs with every converge a dry run and the watch assisted, so the first runs show what the policy would do there and change nothing. Its start line and idle line say `ON PROBATION`, the status and the `AGENT` badge carry it. A person accepts the host with `M-x monk-enroll-accept` (`A` on its line in the inventory editor), which removes the variable, saves, and tells a local agent over its socket (`accept` op); an agent elsewhere notices at its next converge, since it re-reads the inventory file before every run. `abort` exits 3 with the reason; `run` is the old behaviour, the bare machine with no inventory vars. With no inventory loaded at all the agent runs the bare machine either way.

## Plan and apply

`monk-plan` is a dry run. It returns a run whose results say `would-repair` where a change is needed and `kept` where none is. Nothing on the machine changes. `monk-apply` takes that run, repeats its policy on its machines for real, and links the plan to the new run. `monk-run-compare` then gives one verdict per resource.

| Verdict | Meaning |
|---|---|
| `as-planned` | Plan and apply agree: both changed it, or both left it alone, or both failed on it. |
| `unfulfilled` | The plan said it would change. Apply found it already in place. Someone or something else made the change between plan and apply. |
| `unplanned` | The plan said it was kept. Apply changed it. The machine drifted between plan and apply. |
| `failed-planned` | Apply failed where the plan expected success. |
| `new`, `missing` | The policy compiled differently between plan and apply, for example because a guard read a fact that changed. |

`monk-run-as-planned-p` is true only when every verdict is `as-planned`. The text report prints the verdict counts and lists every resource that is not as planned.

## Watching for drift

`monk-watch.el` keeps a policy enforced between runs. `(monk-watch-start MACHINES POLICY)` compiles the policy, asks every resource which paths it owns through `monk-resource-paths`, and waits for changes to them.

Local machines have two backends, chosen by `monk-watch-backend`. On macOS with `fswatch` installed (`brew install fswatch`), Monk runs two `fswatch --print0` processes and reads the NUL-separated paths through a process filter: one flat over the parent directories of owned files, one `--recursive` over owned subtrees (an rsync source tree; a managed directory is watched flat from its parent). The home directory that holds a few managed dotfiles is watched flat, never walked; walking it reported every application's scratch file under `~/Library`. FSEvents reports the changed file's own path, so a flat parent watch sees writes, creates, and deletes of the files in it. An event on a path no resource owns is counted and, for the first few, logged at info; `monk-watch-status` shows the count. An event maps to the resources that own the path, and to the resources that require or watch those or own the same path, transitively. Elsewhere, and on macOS without `fswatch`, Monk uses `filenotify.el` on the parent directory of each owned path, because a directory watch sees creates, deletes, and renames, which a file watch misses. On kqueue a directory watch does not report writes to the files inside it, so Monk also watches every owned file that exists and adopts a file the moment its directory reports it created. `fswatch` is the better choice on a Mac: kqueue costs one file descriptor per watched file. Monk then runs only that set with `:only`; the rest of the policy compiles so requisites resolve, and is left out. The summaries count what was left out apart from real skips: `0 skipped, 39 not selected` in the text, `partial: 18 of 57` on the terminal line. FSEvents and kqueue watch the directory a path resolved to when the watch started, so a symlink retargeted later would leave them on the old tree; every `monk-watch-repath-interval` seconds (300) the watch resolves its paths again and, when any moved, starts over on the new ones with its counters kept; the source watch of the agent does the same. A burst of events within `monk-watch-debounce` seconds makes one run. Events during a run and for `monk-watch-settle` seconds after are dropped, because Monk's own repairs also touch watched paths.

Remote machines have no notification channel over TRAMP. Monk polls them: every `monk-watch-poll-interval` seconds, default 300, a dry run finds resources that would change, and those count as drift.

`monk-watch-mode` chooses the reaction. `assisted`, the default, plans the affected resources and shows the plan in `*monk*` for you to apply. `autopilot` repairs them. `W` in `*monk*` toggles the mode. The header shows a green `WATCH` or an amber `AUTOPILOT` badge while a watch is active, and a plan or apply that a watch triggered says `drift:` and the path that fired. `w` opens `*monk-watch*`, the event log. `monk-watch-stop` ends the watch.

A compiled-in notification library does not guarantee delivery. Sandboxes and some network filesystems report `inotify` and deliver nothing. `monk-watch-notifications-work-p` writes a probe file and waits for its event; `monk-watch-start` logs a warning when the probe fails, and local drift then goes unseen until the next manual run.

## Import from and export to Ansible and Salt

`<` in `*monk*` turns an Ansible playbook, role, or tasks file, or a Salt SLS, into a Monk policy for the machine at point; `>` turns the policy of the machine at point into a playbook or an SLS. Both ask which dialect. A language model does the mapping, through `monk-translate-ask-function`, by default efrit's `efrit-ask-once`: one request, off any session. Monk does the exact parts around it. The model receives the Monk catalog, generated from `monk-resource-specs` when you press the key, so it maps against the constructors, parameters, types, defaults, and choices that exist in this Emacs, not against what it remembers; the export side hands it each compiled resource as data (type, name, arguments, guard as CEL, requisites, tags), not Lisp. Anything with no native constructor is told to become `monk-ansible` or `monk-salt` with the original arguments, never an invented one.

Nothing the model returns runs. An import lands in `*monk-import*` as Lisp, is read as data, and is compiled with `monk-check-policy` against the machine, with no connection; `*monk-check*` shows the resources. When it does not compile, the errors and the previous answer go back to the model, up to `monk-translate-repair-rounds` (3) times, then the buffer is yours with the errors at the end. `C-c C-c` checks again after you edit, `C-c C-k` sends it back once more. An export lands in `*monk-export*` and is checked with `ansible-playbook --syntax-check` or `salt-call --local state.show_sls` when the tool is installed; `C-c C-c` checks again. For Salt with `salt-call` present, `monk-salt-insert-sls` below gives an exact import of the low state as `monk-salt` forms; the model then only has to make them native.

## Embark

`monk-embark.el` gives Embark two target types. A `monk-resource` is a resource name: the string at point in a policy file, the active region, or a path-like token at point in a comment or any other buffer (a path, or any name a compile has seen), or the result line at point in the report, detail, check, and query buffers. A `monk-machine` is a `*monk*` row, a machine heading, or an inventory host name in a Lisp buffer. `embark-act` on a resource offers `.` jump to the definition, `p` plan only it and its dependents, `a` apply the same, `h` its history, `w` what requires or watches it (a `*monk-dependents*` buffer where `.` jumps again), `r` rename it across the policy tree with `project-query-replace-regexp`. On a machine: `.` the inventory entry, `p` plan, `i` the inspector, `/` a guard query over it.

Names resolve through `monk-resource-index`, filled as a side effect of every compile with each resource's origin, type, machines, requisite refs, and tags. When a name is unknown and `monk-batch-policy` is set, the local policy is compiled once with no connection to fill it, so the first action in a fresh Emacs works. `monk-resource-origin-by-name`, `monk-resource-names`, and `monk-resource-dependents-by-name` are the API. Call `(monk-embark-setup)` in your embark configuration; it also runs when Embark loads after Monk.

## Detached jobs

Some policies take too long for the session that asks, or replace its binary: a Homebrew rebuild of Emacs itself. A running process keeps its mapped binary when the file is replaced, so the session survives; it must not block on the build. `monk-detach.el` writes a one-shot shell script under the Monk state directory that optionally waits for the asking Emacs to exit, runs a batch Emacs with the same load path and policy file, logs to `detach-NAME.log`, and sends a desktop notification at the end (`osascript` or `notify-send`). `(monk-detach NAME POLICY-FILE FUNCTION t)` writes and starts it; the function on the batch side calls `monk-detach-run`, which converges with terminal progress and exits with the run's code. `monk-detach-running-emacsen` lists the other Emacs processes on the host from `list-system-processes`, so a caller can say which instances, the agent included, keep running the old build until restarted. The script stays on disk, so the same job can be run from a shell.

`monk-app-link` links a formula's `.app` into `/Applications` through `brew --prefix FORMULA`, so the link follows upgrades; a stale link or a copy in the way is replaced, and a missing bundle is an error, not a dangling link. `(monk-app "SwiftBar")` keeps that application running (`:state 'stopped` keeps it quit): running means a process whose command line starts inside the bundle, so a helper of another app with the same binary name does not count; repair is `open -g` or an `osascript` quit, and a bundle that is not installed yet is a skip, so brew can bring it in the same run. Under it, `(monk-process-running-p M PATTERN &key exact user)` is the `pgrep` question any policy can ask, Salt's `ps.pgrep`: `-f` over the command line by default, `-x` with `:exact`, `-u` with `:user`. `monk-brew-versioned-formulae` and `monk-brew-latest-formula` read `brew search` for `STEM@N` versions, so a policy can follow the newest `emacs-plus@N` with a floor. `monk-brew-outdated-p` and `monk-brew-opt-prefix` are the other two brew questions a policy like that asks.

## Salt import and matchers

`(monk-salt-import-sls MACHINE "demo" FILE-ROOT PILLAR-ROOT)` runs `state.show_low_sls` and returns one `(monk-salt ...)` form per low chunk, in Salt's order, with `require`, `watch`, `onchanges`, `onfail`, `prereq`, and `listen` carried over as Monk requisites on the id. `M-x monk-salt-insert-sls` inserts them at point. Paste them into a policy and edit.

`(monk-salt-matcher-to-cell "G@os_family:Debian and not L@a,b")` returns a CELL form: `G@`/`P@` grains map through `monk-salt-grain-facts` to Monk facts (`os_family` values through `monk-salt-os-family-values`, so `MacOS` becomes `Darwin`; `G@kernel:X` becomes `(class x)`), `I@`/`J@` to inventory vars, `L@` to a name list, `E@` to a name regexp, `N@` to a group, a bare glob to the name. Salt compares case-insensitively and CELL `=` does not, so check values against `monk-machine-describe`. `S@` has no CELL form.

## History

`monk-history.el` writes every finished run to a SQLite database: one row per run and one per result, with the same fields as the event record. Plans, applies, and watch runs all count. Loading the file turns `monk-history-mode` on; it needs an Emacs built with SQLite (`sqlite-available-p`).

The database is `history.sqlite` under the Monk state directory: `$MONK_HOME` when set, `/etc/monk` when Emacs runs as root, else `$XDG_DATA_HOME/monk` or `~/.local/share/monk`. `monk-history-file` overrides the path.

`monk-history-runs` and `monk-history-results` return alists and take the same filters: `:host`, `:name`, `:type`, `:status`, `:run`, `:since` and `:until` (a timestamp or a duration such as `"7d"`), `:dry-run`, `:changed t` for repaired, would-repair, and partial only, `:limit`, `:offset`. `monk-history-repairs HOST NAME` is the timeline of one resource. `monk-history-run ID` rebuilds a `monk-run` for the report view. `monk-history-delete-before WHEN` prunes.

The detail buffer folds the `kept` and `skipped` groups by default and opens the rest, Salt's `state_output: changes`; `monk-ui-fold-statuses` changes the set and `TAB` on a group heading unfolds it.

In `*monk*`, `h` opens `*monk-history*`: newest run first with kind, hosts, counts, passes, and a note for flapping, watch-triggered, or from-plan runs. `RET` opens a run in the report view, `c` lists what changed in it, `r` asks for a host and resource and shows every change to it, `f` filters by host, `g` rereads.

An agent answers `{"op":"history-runs", ...}` and `{"op":"history-results", ...}` over its socket with the same filters as JSON keys (`dry_run`, `since`, `changed`, `limit`...). `monk-agent-history MACHINE 'runs FILTERS` asks a remote machine for its history without reading its database. CELL cannot read history on purpose: a guard must give the same answer while the facts are the same.

## Terminal output

`monk-cli.el` is what a batch Emacs shows on a terminal. When standard error is a terminal, one status line at the bottom is rewritten in place with a spinner, the pass, the count of nodes done, and the machine, type, and name of the resource in progress; every changed or failed result prints above it as a permanent line the moment it finishes, and the summary replaces the status line at the end. Columns are sized once per run from the longest machine and type names, so the line does not jump. A line rewritten in place stops one column short of the terminal's width: a line too wide first loses the second space of its double-space separators, then its tail under an ellipsis; the width is asked again every `monk-cli-columns-refresh-interval` seconds, so a resize is followed. A line that reaches the last column leaves the cursor at the edge, and a redraw or a resize from there leaves copies of it down the screen. Off a terminal (a pipe, a log file, launchd) nothing is rewritten and no escape bytes are written; the permanent lines and the summary still print. Color follows `TERM`, `NO_COLOR`, and `monk-cli-color`. The agent turns this on; `monk-cli-enable` does it for any batch entry point.


A dry run on the terminal starts its summary with `◌ dry run` (a dotted circle, the outline of a run that touched nothing; `PLAN` without UTF-8), and the live status line carries the same mark, so a plan a connected session asked for does not read like an apply. Between runs, the agent's last line is the same roll, slower (`monk-cli-idle-interval`, 0.25s), rewritten in place: `⠸ watching 12 dir(s)  3 run(s)  up 0d 02h 14m 07s  full in 00h 31m 12s`. It says the agent is alive without scrolling anything. A run takes the line over and gives it back; permanent lines go above it. Watch log lines on a UTF-8 terminal start with one frame of the roll instead of `M`, so consecutive lines roll too.
## Scopes and owners

A resource runs in one of three scopes, and the scope is derived, never declared per resource. `user`: as the invoking user, in their home; dotfiles, user crontab, brew. `sudo`: `:sudo t`, as the user escalated per resource through the TRAMP sudo hop; the identity is still the user, sudo logs and gates it, `~` is the user's home; system files, system packages and units. `root`: the process itself is uid 0, an agent under launchd or systemd with `MONK_HOME=/etc/monk`; nobody asked, so a policy must say it expects this with `(monk-policy-scope 'my-policy 'root)`. A run has an owner, `(LOGIN . ROOT-P)`. Mismatches are compile errors: a policy declared `root` cannot compile in a user process, and a resource without `:sudo` cannot compile in a root process unless its policy is declared `root` (it would act in root's home). Every result event and history row carries `scope`, every run its `owner`, and `monk-history-results :scope 'sudo` or `monk-history-runs :owner "tzz"` answer "what did sudo change this week".

The scope rule has one practical edge: a user connects to their own agent only. The agent's socket is a file under the owner's Monk state directory, mode 0600; root's agent lives under `/etc/monk`.

## Connecting to an agent

The watch belongs with the files, in the one long-lived agent; a session that also watched would react to the same edits twice. So a session connects instead. The agent serves a Unix socket under its state directory (`agent.sock`, plus `agent.pid` with pid, socket, owner, and build) from inside its own loop, in the same Emacs as fswatch and the timers. `M-x monk-connect` asks which host: `local`, any inventory machine with an address (reached over its TRAMP method, `ssh` unless the host sets `:method "rpc"` for tramp-rpc), or a typed `METHOD:HOST`. On this host it opens the socket directly; elsewhere it reads the agent's pid file over TRAMP (`~/.local/share/monk/agent.pid`, then `/etc/monk/agent.pid`), checks the pid is alive there, and pipes the same JSON Lines through `nc -U` or `socat` started over TRAMP, so ssh and rpc carry the connection. It finds the local agent through the pid file, subscribes, opens `*monk*` on the agent's last run (or empty, with the badge) and selects it, and from then on the agent's runs show in `*monk*` as they happen: a live row while it runs, the finished run after, drift lines in the echo area. The header carries an `AGENT HOST VERSION BUILD` badge (the build without today's date, `0.8.0 .9`; `≠ .N` after it when the agent's build differs from this session's) whose tooltip is the agent's host, owner, build, watch mode and uptime, next full converge, and sudo state (`cached`, `password`, `root`, from `sudo -n true`). While connected the keys steer the agent: `g` asks it to plan, `a` to apply (after confirmation naming the sudo state), `W` flips its watch mode, `w` shows its watch log, `i` shows the agent's machine (facts, classes, groups, vars): the agent sends it with the subscribe reply and again after every fact gather (`machine` event), so `i` works while the agent is busy and an open facts buffer redraws when the facts change, A session connects only to an agent on its own build (`monk-connect-require-same-build`); on a mismatch it refuses and names both builds, and `M-x monk-reconnect` asks the agent over its socket to reload (a `converge` request), waits up to `monk-connect-reload-wait` seconds for the builds to agree, and connects. `M-x monk-reconnect-all` does that for every agent this session has connected to. `k` stops waiting for the agent's answer (the badge shows `asked for a plan…` or similar while one is pending; the agent may still finish it), `D` disconnects. `monk-watch-start` refuses in a connected session and says why. A watched path that is a symlink is watched at its target too (`monk-watch-follow-links`, default on): editing the file a managed link points at (a dotfile kept in a repo) is drift for every resource that names the link, since that file is what the machine sees through it. The link stays watched; an event on it (a retarget) resolves the paths again half a second later and moves the watch to the new target, dropping the old one, and the periodic repath check (`monk-watch-repath-interval`) covers retargets the kernel did not report. When the fswatch process dies (it crashed under a flood of macOS Library events on 2026-10-17 and the watch stayed dead for three days while the agent said "watching"), the watch restarts it after 2, 10, 60, then 300 s (`monk-watch-fswatch-restart-delays`); until then the status and the agent's idle line say `WATCH DOWN, restart pending`. `monk-watch-fswatch-excludes` drops `~/Library/{Biome,Preferences,Application Support,Containers,…}` before fswatch delivers them. The watch counts unmanaged events per directory; the stop line and `monk-watch-status` name the three busiest (`unmanaged mostly from ~/x (5000)`), so a flat watch on a busy parent shows up as what it is. The agent answers requests while a converge runs: every command Monk runs is an asynchronous process that `monk-exec` waits on in short steps, so the socket, the timers, and the source watch keep running between and during resources. Read-only requests (`status`, `machine`, `watch-log`, history) answer at once; a `plan` or `run` that arrives mid-run is queued and starts when the run ends, and the agent prints that it queued it. `monk-exec-timeout` (600 s) ends any single command that overruns, with exit 124 and a note in its output; a resource that needs longer passes `:timeout`. A machine sleep during a command is detected (one 0.1 s wait that returns 30 s or more late), the nap is not counted against the command's limit, and the output carries a note, and a command that failed across the sleep runs once more (`monk-exec-retry-after-sleep`), since its connection was dead on wake whatever the far side looked like; if that fails too, rsync signals `monk-interrupted-error`, which lands as `skipped` with the reason ("the machine slept during the transfer to HOST; next run"), not `failed` and not `unreachable`: nothing is known to be wrong and the next converge does the sync. A command Monk stopped is reported as such, with the last lines of its output, never as an ssh helper timeout. rsync adds `--timeout` (the resource's `:timeout`, 60 s unless given, 0 for none) and, for a remote side, `-e` with the resource's `:transport` (a string or a list of words; `monk-rsync-default-transport` unless given: ssh with `ConnectTimeout`, `ServerAlive*`, and `BatchMode`; `'none` for rsync's own), so a peer that accepts the TCP connect and then goes silent fails in under a minute instead of holding the converge for half an hour. When the agent closes the connection (it stopped, or its machine went away) the badge turns into `AGENT LOST HOST` and `g` or `a` offer to reconnect first; a session never drops back to local runs without saying so. `D` forgets the lost agent. Sudo resources run in the agent as its user through the hop: with NOPASSWD they work, without it they fail, and whoever pressed `a` asked for that.

The agent's other operations stay: `status`, `tail`, `history-runs`, `history-results`, plus `subscribe`, `watch-mode`, and `watch-log`, one JSON object per line in both directions, so a script can talk to the socket too. The systemd socket-activated endpoint for remote agents is unchanged.

## Execution modes

Monk runs in three modes that share one engine and differ in who decides.

| Mode | Runs where | Approves a repair | Report |
|---|---|---|---|
| Standalone | `emacs --batch -f monk-agent-main` on the host, from systemd or launchd | nobody: local policy applies on drift and on a timer | ledger file and journald; a central Monk observes by tailing it |
| Supervised | the central Emacs, over TRAMP | a human, through the plan buffer and `a` | `*monk*` |
| Autopilot | the central Emacs, over TRAMP, driven by `monk-watch` | nobody | `*monk*` and the watch log |

The agent follows its own source. Before each timed full converge it compares every loaded Monk library and every policy-side file with their files on disk. Policy-side means each `.el` under the policy file's directory, or under one of `monk-agent-policy-directories` (a data directory the policy names when it loads, the rulebook's monastery for one), that `load-history` knows and that is not a Monk library: the policy file and whatever it `require`d or loaded, a site file with the resource lists for instance (`monk-agent-policy-files`). An edited library is reloaded in place with `monk-reload` (the watch restarts on the new code); edited policy-side files are loaded again in the order they first loaded, so a site file comes before the policy that requires it; and the run line says `reloaded monk-sync, reloaded policy site.el`. A reload that fails is logged and the summary line carries `STALE CODE: …` until it succeeds. Nothing restarts; this is Emacs.

It need not wait for the hour. With `monk-agent-source-watch` (default on) the agent watches Monk's lisp directory, the policy file's directory and `monk-agent-policy-directories`, by real path, with the backend the drift watch uses (fswatch on macOS, else filenotify with every `.el` watched by name on kqueue, since a kqueue directory watch does not report writes); the watching line says which; an edit to a `.el` there, after `monk-agent-source-debounce` seconds of quiet, runs the same reload-and-converge. And a `converge` request on the agent's local socket does it on demand: `M-x monk-agent-poke` from a session, which finds the socket through the pid file, or from a shell one JSON line to that socket, `printf '{"op":"converge","client":"shell"}\n' | nc -U -q 1 SOCKET` (the agent answers and hangs up). Not a signal: a batch Emacs delivers `special-event-map` events from its command loop, and the agent has none, it waits in `accept-process-output`, so a `SIGUSR1` sat in its queue for ever. A request that arrives during a converge runs once after it.

In a terminal (`make monk`, or the agent started by hand) a key does the same: `g` reloads and converges now, `p` lists the pending package updates, `P` upgrades them on this terminal, `q` stops the agent, `?` prints this help; the start line, `autopilot keys:`, names them, breaking onto a second line past `monk-cli-keys-help-width` (80) columns, as glyphs on a UTF-8 terminal (🔄 converge, 📦 updates, 🛑 after = stop after this run), and says that `C-c` is 🛑 now: it interrupts the autopilot at once. A batch Emacs does not read its keyboard, and the agent's stdin may be anything, so the keys come from the terminal device standard error sits on: a small `sh` puts it in raw mode and `cat`s it into a pipe, and each key press arrives as process output inside the agent's wait. The line discipline is restored when the agent stops or Emacs exits. Under launchd or systemd there is no terminal and nothing is read; `monk-agent-terminal-keys` nil turns the reader off in a terminal too. A `g` during a run is queued, as a poke would be, and the run line says `(key g)`; `q` stops after this run: at once between runs, after the run when one is on, which the line says; `C-c` interrupts at once.

### Pending updates

A policy names the packages a machine must have; the managers also know about updates nobody asked for, and Monk does not apply those on its own. At the end of every full apply (not a dry run, not a drift or `:only` run) `monk-updates` asks each package manager a resource drove in that run what it could upgrade: the class-init refreshed the index moments before (`brew update`, `apt-get update`), so `brew outdated --verbose`, the `apt-get -s upgrade` simulation, `dnf check-update` and the rest are cheap and current. The list is the manager's, over everything it installed, and the packages a set of the policy holds (not a set that wants them absent) are marked: first on their line, `*` after the name, bold on a terminal, and the heading counts them (`2 pending updates, 1 in the policy (*)`); the marks follow the policy of each full run, so an edited set shows at the next one without another look. Held and pinned packages are left out, and so is any name matching `monk-updates-exclude` (a formula the policy builds from source, say). A look happens once in `monk-updates-interval` (a day), and again after a package resource repaired and after `P`; between looks a full run drops the packages removed by hand since, from the installed names its package checks read. Emacs is asked too, when `monk-updates-emacs` is on (default) and `monk-updates-emacs-program` is on the machine's `PATH`: a child `emacs --batch` loads `monk-updates-emacs-setup-file` (point it at the file that sets `package-archives` and `package-user-dir`; an early-init file does), refreshes the archives, lists the archive packages behind them with both versions, and for each package installed from version control fetches and counts the commits it is behind. The answer rides on the run: `monk-run-pending-updates` returns the groups (one per machine and manager: `brew`, `brew cask`, `apt`, `emacs`, `emacs vc`), `monk-run-pending-updates-count` the total, and the summary line ends with `updates: N`.

The agent keeps what its last converge found. The watching line shows `updates: N`; `p` prints the list with its age, one line per machine and manager with every package and its versions; `P` upgrades it all: each group's command is the one its resource would run for state `latest` (`brew upgrade A B`, `sudo apt-get install --only-upgrade -y -q A B`), run with the terminal attached, so sudo asks its password there and a manager can ask its questions; a remote machine's command goes through `ssh -t`. Each group is recorded in the ledger as an `upgrade` event with its packages and exit code, and a converge follows, which applies the policy to whatever changed and reads what is pending anew. `P` during a run is queued and served when the run ends (`monk-agent-key-after-run`; a library's keys queue the same way, once each, in the order pressed); `p` and `P` pressed before any converge looked wait for the first that does. Nothing else ever upgrades on its own: the capital letter is so the key is not hit by accident.

Emacs packages are upgraded where their review lives. When `monk-updates-emacsclient-program` reaches an Emacs session on the machine (`monk-updates-emacsclient-arguments` names another socket), `P` evaluates the upgrade there: `package-upgrade` runs `package-review` as `package-review-policy` says, with whatever advises it, and a package from version control goes through `use-package-vc-upgrade` when that command is defined; the review prompts appear in the Emacs frame, which the terminal line says. Without a session, a child Emacs in batch upgrades only the packages the policy does not cover, and prints which ones it left for a review it cannot hold; `package-vc-upgrade` has no review step of its own, so a VC package the policy covers is left alone in both places unless `use-package-vc` is there to review it.

Two `ansible-pull` habits are options of the agent. `monk-agent-splay` (seconds, default 0) delays the first converge and each timed one by a random amount up to that, so a fleet does not hit a shared server at the same second. `monk-agent-policy-repo` names the git checkout the policy is loaded from; before each full converge, the one on start included, the agent fast-forwards it (bounded by `monk-git-remote-timeout`), then updates `monk-agent-policy-submodule` in it when the policy is a submodule, and, when the policy's revision moved, reloads `monk-agent-policy-file`. With `monk-agent-only-if-changed` set, a timed converge runs only after the checkout moved; the converge on start and the drift watch always run. A failed fetch is logged and the converge uses the policy on disk.

Supervised and autopilot are `monk-watch-mode`. Standalone is `monk-agent.el`. The agent converges the local policy on start, watches owned paths in autopilot, and converges in full every `monk-agent-full-interval` seconds (3600). It appends every event to `monk-agent-ledger-file` as JSON Lines and mirrors them to journald through `systemd-cat` when present. `(monk-agent-observe MACHINE)` on the central Monk runs `tail -F` on that ledger through TRAMP and dispatches each parsed event to `monk-agent-observe-functions`; there is no port and no daemon beyond SSH. The agent and a controller applying the same policy do not fight: both apply the same policy, and the settle window drops the events the other side produced.

### Development and testbed checkouts

`monk-dev.el` is for the checkouts you work in. One machine is where the code is written; others run it; a fix made on a testbed goes back the same road. The map is data the policy owns, one entry per project:

```elisp
(defconst my-projects
  '(("efrit" "git@github.com:steveyegge/efrit.git"
     (development "~/ai_workspace/source/efrit" "tzz/pr" :load-path "lisp")
     (testbed "~/source/emacs/efrit" "tzz/pr" :load-path "lisp" :after ("make compile")))
    ("emacs" "tzz@git.sv.gnu.org:/srv/git/emacs.git"
     (development "~/ai_workspace/source/emacs" "master" :push nil)
     ((testbed mine) "~/source/emacs/emacs" "master" :push nil))))
```

A checkout line is `(CLASSES PATH BRANCH . PLIST)`: the machines that have it (a class, a list, or `t`), where, on which branch. `:load-path` names the subdirectories Emacs loads the project from (`""` is the checkout itself). `:after` lists shell commands that run in the checkout after HEAD moved: a clone, a fast-forward, a rebase, a new worktree. `:worktree-of PATH` makes the checkout with `git worktree add` from another checkout of the project on the same machine, after it. `:pull nil` leaves the checkout alone on a converge; `:push nil` keeps `U` off it. A policy can keep the list in a file of its own, one `(setq my-projects '(...))` it loads, with `:note TEXT` among a project's lines for a word about it; `(monk-dev-edit 'my-projects FILE)` (`monk-dev-edit.el`) opens `*monk-projects*` on it: projects fold, each checkout is a line with its classes, path, branch and pills, `a` adds a project, `c` a checkout, `e` edits a field, `r` renames, `d` deletes, M-up and M-down move a line (Emacs loads the checkouts in this order), `s` writes the file and sets the variable, `g` reverts, `.` opens the file. In a policy, `(monk-dev-resources my-projects m)` adds a `monk-checkout` for every line whose classes the machine has, and `(monk-dev-load-path-file m resources)` writes `monk-dev-load-path-file` (`~/.local/share/monk/load-path.el`): `monk-dev-load-path`, the `(PROJECT . DIRECTORY)` pairs of this machine in load order, and the `add-to-list` that puts them on `load-path`. An init file loads it when it is there and reads the directories from it, so Emacs and Monk follow one map.

On a converge a `monk-checkout` behaves as a working copy deserves. A tree with uncommitted changes is skipped, the comment names the files: `1 uncommitted: g; not updated`. A checkout on another branch than its own is left there: `on feature, not main; left alone`. A clean tree with local commits is rebased onto the remote branch, `rebased 1 local commit onto abcdef12 (title)`; a conflict aborts the rebase, the tree is as it was, and the comment says `rebase onto origin/main conflicts in f; left as it was`. A clean tree with nothing local fast-forwards. The plan says it beforehand: `fast-forward to abcdef12, 1 uncommitted (g): skip`. A skip is not a failure: the run stays green and nothing flaps.

The other direction is three keys. On the agent's terminal `d` fetches every checkout at once and prints what a push would send and where: one line per checkout with the project, the path, the branch and the remote URL it pushes to (and the branch there, when it differs), then `ahead N`, `behind N`, or `up to date`; the commits ahead, one per line; and `UNCOMMITTED N: files` in red when something is not committed. Two shared lines close it: `on another branch or repo: NAME (tzz fork, branch fix/x)` for the checkouts that stray from their project line, whether or not they also have a block above, and `up to date: NAME NAME...` for the ones with nothing to say. `D` is the full diff: the commits ahead as patches, the uncommitted changes against HEAD, the untracked files by name, through `$PAGER` on the terminal. `U` pushes every checkout that is ahead and not behind, `git push REMOTE BRANCH` to where git says the branch pushes (`@{push}`; else the push remote the configuration names, with the branch's own name; else the upstream), and says what happened: a line per checkout pushed, `monk  pushed 2 to URL main; UNCOMMITTED 1 left behind: g`, and one line per reason for the rest, `nothing to push: pills nngmail`, `push off (:push nil): rexel emacs`, `behind origin/main by 1; pull first: efrit`. `C-p` opens the first checkout with uncommitted work in the Emacs session's Magit, through `monk-updates-emacsclient-program`, at once. In `*monk*`, `d` on a machine opens `*monk-dev*` with the same lines for that machine's checkouts, over TRAMP when it is remote; there `d` reads again, `g` fetches first, `D` opens the diff in a `diff-mode` buffer, `U` pushes after a yes, `RET` opens the checkout in Magit or `vc-dir`. The agent's keys come from `monk-agent-key-binding-functions`: a library the policy loads adds its own, so an agent without `monk-dev` keeps its short help line. Pressed during a run, `d`, `D` and `U` are queued and served when the run ends, as `P` is.

### launchd

On macOS, `(monk-agent-launchd-units :policy-file FILE)` in a policy installs and loads `org.monk.agent`, a user agent that runs `emacs --batch -l FILE -f monk-agent-main` with `KeepAlive`, so the loop restarts if it dies and `ThrottleInterval` keeps a crash from spinning. `:function` names another batch entry; `:environment`, an alist of `(NAME . VALUE)`, joins `PATH` in the job's environment. When the agent repairs its own `org.monk.agent` job (the pid in `launchctl print` is its own), it writes the plist and notes that the change applies at its next start, instead of booting itself out. For any other job whose plist changed while loaded, the repair runs `launchctl bootout`, polls `launchctl print` until launchd no longer lists the job (up to `monk-launchd-bootout-timeout`, 5 s), and only then runs `bootstrap`; `bootout` returns before the job is gone, and a `bootstrap` inside that window fails with `Bootstrap failed: 5: Input/output error`. Output goes to `agent.log` under the Monk state directory. There is no socket endpoint on launchd; read the ledger or the history instead. `monk-host-reachable-p` is the probe `:reachable` uses: one TCP connect with `make-network-process`, cached per run.

### systemd units

`(monk-agent-units)` inside a policy installs and enables two units on a Linux host. `monk-agent.service` is the long-lived loop; a drift watcher must stay resident, so it is not socket activated. `monk-agent.socket` plus `monk-agent@.service` is an on-demand query endpoint on `/run/monk/agent.sock` with `Accept=yes`: systemd accepts each connection and starts one `emacs --batch -f monk-agent-serve` with the connection on stdin and stdout, inetd style, because Emacs cannot adopt an inherited listening socket but reads and writes stdio well. Idle cost is zero. `:user t` installs user units under `~/.config/systemd/user/` with the socket in `$XDG_RUNTIME_DIR/monk/`; `:function` names the batch entry the loop runs, `:environment` adds `Environment=` lines after `HOME`. Set `monk-agent-emacs`, `monk-agent-load-path`, and `monk-agent-policy-file` before compiling the policy so the `ExecStart` lines point at the right places on the target.

The endpoint takes one JSON object per line and answers in JSON Lines. `{"op":"status"}` returns liveness and the last `run-end`. `{"op":"tail","n":50}` returns the last ledger lines. `{"op":"plan"}` and `{"op":"run"}` converge now and stream one result event per node, then `run-end`. From the controller, `(monk-agent-status M)`, `(monk-agent-remote-run M DRY-RUN)`, and `(monk-agent-query M REQUEST)` send the request through `socat` over TRAMP; no port is opened.

## etcd

`monk-etcd.el` is a small etcd v3 client over the gRPC gateway (HTTP and JSON with base64 keys), enough for shared state: strings, per-host string maps, exported resources, run events, and agent presence with a lease. Where the value format allows, the key layout is mgmt's, so one etcd can serve both: `/_mgmt/strings/KEY` and `/_mgmt/strings/KEY/HOST` are byte-compatible with mgmt's `world.StrGet` and `StrMapGet`. mgmt's exported resources under `/_mgmt/exported/` are Go `gob` blobs, which Emacs cannot decode, so Monk keeps its own JSON under `/_monk/`: `exported/TO/FROM/TYPE/NAME` for `monk-etcd-export` and `monk-etcd-collect`, `events/HOST/RUN/SEQ` for `monk-etcd-publish-run` and `monk-etcd-run`, `agents/HOST` for `monk-etcd-announce` and `monk-etcd-agents`. `monk-etcd-watch PREFIX CALLBACK` streams puts and deletes over one raw HTTP connection. Set `monk-agent-etcd` to make the standalone agent publish every run and keep a presence key alive. Tested against a fake gateway in the suite; not yet against a real etcd.

## Events

`monk-event.el` serializes results as one JSON object per line. This is the ledger format, and it is the shape every other configuration tool normalizes to.

```json
{"rgi":2,"event":"result","tag":"monk/run/r20260926T100001.000/prog/kamen/0",
 "ts":"2026-09-26T10:00:01.234Z","host":"kamen","run":"r20260926T100001.000",
 "pass":1,"seq":0,"type":"file","name":"/etc/motd","status":"repaired","changed":true,"degree":1.0,
 "changes":{"content":true},"diff":"--- a/etc/motd\n+++ b/etc/motd\n...","comment":"content",
 "duration_ms":4.5,"dry_run":false,"native":{"tool":"monk"}}
```

Every event carries a `tag`, a `/`-joined path like Salt's: `monk/run/<run>/new`, `monk/run/<run>/pass/<n>`, `monk/run/<run>/prog/<host>/<seq>`, `monk/run/<run>/end`, `monk/drift/<host>`, `monk/agent/<host>/start`. Resource names never go in a tag; they are in the data, and `seq` is the position in the run. Filter with `monk-event-tag-matches-p`. Results carry `seq` and `pass`, and so do the history rows; the history also has an `events` table that `monk-history-events PREFIX` reads.

`event` is `run-start`, `result`, `pass`, `run-end`, `drift`, or `agent-start`. `status` is Monk's vocabulary plus `unknown`; `native` carries a foreign tool's own status verbatim. Fields are added, never renamed; `rgi` is the format version. `monk-run-events` produces the list for a run, `monk-events-to-run` rebuilds a run from parsed lines. `docs/mgmt-review-and-interop.md` explains why a shared event protocol is realistic, a shared resource graph is realistic for import only, and a shared language is not.

## Report

`monk-ui.el` draws the run. Load it and `monk-run-report` shows a `*monk*` buffer as a tree: connection (`local`, `ssh`, `rpc`, or `agent` for runs that arrived over the agent socket) → machine → scope (`user`, `sudo`, `root`; the level is skipped when a machine has one scope) → status group → resource line with its changes and diff. The machine row carries the columns: name, state badge, a stacked progress bar, counts, and time. The bar has one layer per status, failures on the left edge. While a run is in progress the row of the current machine shows a spinner and the bar grows as nodes finish. The report takes the whole frame (`monk-ui-display`, default `full-frame`; `q` restores the layout; `pop`, `same-window`, and `auto` are the other choices) for a run you asked for: a command, `g`, `a`, `monk-connect`. A run nobody in this session asked for (an agent's timed converge, a source edit, a drift run, another session's request) only updates `*monk*` when it is already in a window and otherwise says one line in the echo area (`monk-ui-show-unasked-runs`, default `when-visible`; `t` shows every run, nil none). `TAB` folds and unfolds any heading; failures and changes start open, `kept` and `skipped` start folded with their count (`monk-ui-tree-open-statuses`). `S-TAB` folds every machine to its row. `n` and `p` move between machine rows. Folds survive `g` and live updates. `RET` on a machine row opens the detail buffer with the same groups and fontified diffs. The detail buffer starts with the classes, groups, facts, and vars of the machine, folded. `TAB` on that line unfolds it. `i` on a row opens the same data on its own, unfolded. `/` asks for a CELL or CEL guard and shows which inventory machines match. `.` or `M-.` jumps to the source: on a machine row or heading, the inventory file at that host; on a result line in a detail buffer, the policy file at that resource. `M-,` comes back. Each resource remembers the file its policy was defined in, and each machine the file that defined the inventory; the event record carries the policy file as `native.source`. `t` switches between SVG and text drawing. `g` runs the same thing again: a plan plans again, an apply applies again against its plan. `C-u g` only redraws. `q` closes any Monk buffer. `?` lists the keys. After a run you started, point moves into `*monk*` so the keys work at once. A run that a watch triggered only displays the buffer. `monk-ui-select-window` changes this.

A plan and an apply look different. A plan has a purple `PLAN` badge in the header, a purple header face, a `Would` column instead of `Changed`, and the hint `a to apply`. Pressing `a` asks for confirmation with the machine names and the number of changes, runs `monk-apply`, and replaces the plan in the buffer with the apply report. An apply from a plan has a blue `APPLY from plan` badge, a `Plan` column with one cell per machine that says `as planned` or lists the verdicts that differ, and a verdict strip in the header. `P` opens the plan an apply came from. The detail buffer of such an apply starts with a `differs from plan` section that pairs each drifted result with what the plan said.

Bars and the spinner are SVG on a graphical display with SVG support, and block glyphs elsewhere. Status glyphs fall back to ASCII on a terminal that cannot show them. Set `monk-ui-style` to `text` to force text and `monk-ui-unicode` to nil for ASCII. All colors come from faces with light and dark variants, so themes apply. In batch mode the report prints as text.

Progress events go through `monk-progress-functions`. Add your own function there to drive another display.

A check can leave evidence with its result even when nothing changed: `(monk-check-note :key value ...)` inside `monk-check` puts the pairs under `:evidence` in the result's changes, where the history and the events keep them. The rsync check records the command, exit code, file count, itemized count, and output line count, so a `kept` that was wrong can be read back from the history instead of guessed at. Evidence alone is not a change.

## Writing a resource

Subclass `monk-resource`. Implement `monk-check`, which inspects the machine and returns nil or a plist of changes, and `monk-repair`, which applies the plist and returns a comment. Optionally implement `monk-diff` for a unified diff and `monk-action` for notifications. `monk-check` must not change the machine. Add a constructor function that calls `monk-add-resource`.

Use `monk-exec` for commands. It returns a struct with exit code and output. `monk-exec-string` signals `monk-exec-error` on non-zero exit. Trailing keyword pairs: `:sudo t` to run as root, `:input STRING` for standard input, `:directory PATH` to run in a directory on the target. Use `monk-machine-path` to turn a target path into a controller-side path for file primitives.

A repair that must not happen in this process (a build that replaces the running Emacs, work a person must do) signals `monk-deferred-error` with one string, the reason. The result is `skipped` with that comment, the run stays ok, and nothing flaps; a repair that returned without changing anything would be counted as a repair and flagged as flapping on the next pass, since the check still finds the gap.

A set resource, one that manages several members, returns `:degree` in its change plist: the fraction of members that already hold. A failed repair then reports `partial` with that degree, and requisites with `:degree` can accept it. Implement `monk-default-watch-action` to give the resource an action for `:watch`.

## Facts

`monk-gather-facts` runs the probes in `monk-fact-probes`. The default probes give `kernel`, `arch`, `nodename`, `hostname`, `os-family`, `distribution`, `distribution-release`, `distribution-version`, `home`, `user`, `pkg-mgr`, and `service-mgr`. Register a probe with `monk-register-fact-probe`.

`pkg-mgr` and `service-mgr` name the first manager found on the machine from `monk-package-managers` and `monk-service-managers`; they are classes too. `(monk-package NAME PACKAGES)` and `(monk-service NAME ...)` dispatch on them: brew, apt, dnf, yum, pacman, zypper, apk, or pkg; launchd or systemd. A machine with a manager Monk has no resource for gets a `monk-unsupported` placeholder that reports skipped with the reason, so one policy compiles everywhere.

Local facts come from `*.fact` files in the directories of `monk-facts-d-directories`: `~/.config/monk/facts.d`, `/etc/monk/facts.d`, and `/etc/ansible/facts.d`, so a host that already publishes facts for Ansible needs nothing new. Each file gives one key under the `local` fact. JSON parses first, INI second, and an executable file is run for its output. A file that fails to parse contributes its error text, visible in the inspector.

Facts are cached when `monk-history` is loaded. A gather stores them in the history database, and the next compile within `monk-fact-ttl` (a day) reads them back instead of probing the host, so a plan over many machines starts at once. Set `monk-fact-ttl` to nil to always probe; `monk-facts-flush` drops the cache for a machine. The `*monk*` machine row, the fold heading in the detail buffer, and the inspector's `facts from` line show a badge with the age of cached facts: grey `·3h` when fresh, amber `!2d` when older than the TTL and Monk could not refresh them, `?` when a machine has none. Live facts show no badge.

`monk-diff` returns a list of `monk-diff-entry` structs, not a string. An entry has a kind: `content`, a unified diff of text; `attributes`, before and after values of mode, owner, and group; or `rendered`, text a resource produced itself. `monk-result-diff-text` renders a result's entries for the report, and the event stream carries them structured, so a consumer can tell a mode change from a content change without parsing a diff.

## Version

`M-x monk-version` prints `Monk 0.9.4 build 2026-11-02.5 from ~/.../monk/lisp/` and, when a loaded library's `.el` is newer than the moment it loaded, `STALE: monk-ui +312s (edited after load; run monk-reload)`. The drive and the tour print the same line first, so a report from old code says so. `monk-build` is bumped at every hand-over; `monk-version` gets a patch bump for small work and a minor bump for a large ask.

## Test drive, tour, tutorial

`M-x monk-testdrive` runs every feature against a throwaway home and reports in `*monk-testdrive*`: converge, plan and apply, requisites, flapping, drift watching, the agent ledger and query handler, the report buffers. Every check is done by code that reads files, run results, and the text and properties of the `*monk*` buffers; nothing asks you anything while it runs. `C-u` runs one section. `M-x monk-testdrive-tour` is for your eyes: it sets up one thing at a time with nothing running underneath and asks whether it looked right, for the plan header and bars, the diff in the detail buffer, the apply comparison, the flapping badge, the watch badge, and the text fallback.

`M-x monk-tutorial` opens ten lessons beside a sandbox home. `C-c C-c` runs the form at point against the sandbox and shows the result in `*monk*`. The lessons cover the same ground as the drive, one feature at a time, and end with writing a resource of your own. `docs/tutorial.md` is the same content as prose. The test suite evaluates every lesson form, so the lessons cannot rot.


Both stand apart from the Emacs that runs them. `HOME` and `MONK_HOME` point into the throwaway home, so the history database and fact cache are fresh; the inventory, batch policy, and resource index are bound empty; every Monk user option is at its default for the duration and untouched after. The first drive section, Isolation, asserts all of that, and greps the drive's own source for a literal path outside the throwaway home, so a step that starts reading the user's files fails the drive.
## Development

```sh
make compile   # byte-compile with warnings as errors
make test      # run ERT tests
make check     # checkdoc
```

`M-x monk-reload` reloads every loaded `monk-*` library from source in first-load order and fixes what a plain `load` leaves behind: keymap variables are unbound first and re-installed in live `*monk*` and tutorial buffers, an active watch is stopped and started again on the new code with the same policy and mode, the image cache is cleared, and the notification probe is reset. EIEIO classes redefine in place. A run already stored in `*monk*` keeps its old struct layout; the summary line says so, and rerunning refreshes it. `monk-reload-last-failures` holds any file that did not load.

Monk reuses Emacs core where it exists: TRAMP and the `file-*` primitives for files, `file-attributes` for ownership, the `diff` library for diffs, VC (`vc-git`) for git, `filenotify` for watches, built-in SQLite for history. Shell commands remain only where core has nothing: `crontab`, `sysctl`, `systemctl`, `brew`, `apt-get`, `defaults`, `chown` by name, and `fswatch` on macOS where kqueue misses writes inside a directory. Every new feature gets a test drive step or a tour stop as well as ERT tests; batch tests never look at a window.

Tests run against a temporary directory on the local host. Package, sudo, and bridge resources are tested through their pure helpers and a faked exec layer. Cross-machine tests use several local machine objects with different names.

## Authorship

This package was written with substantial assistance from Claude (Anthropic's AI model), directed, reviewed and tested by Teodor Zlatanov, who maintains it and is responsible for its contents. Because of that, it is not offered to GNU ELPA or NonGNU ELPA, whose policy excludes LLM-generated contributions.

## Not yet done

Docker containers. Package removal. A `monk-user` resource that creates accounts. Homebrew cask listing on older `brew`. Batched remote checks to cut TRAMP round trips. Parallel machines inside `monk-orchestrate`. A persistent ledger so a single-machine run can read results from an earlier run on another machine.

## License

Apache License 2.0; see `LICENSE`.
