;;; monastery.el --- An example monastery: the rules in force and site-wide settings  -*- lexical-binding: t; -*-

;; Copy this directory somewhere private (it will name your hosts),
;; point $MONASTERY or `rulebook-monastery-directory' at the copy, and
;; edit.  Every file here is one `setq' of data the rulebook's rules
;; read; a file that is missing leaves its variables at their defaults.
;; `rulebook-reload' reads them again in a session; the agent reloads
;; them when they change.

;; The rules in force, in the order they run.  Each is rules/NAME.el
;; under this directory (your own) or under the rulebook (shipped):
;; dotfiles, packages, macos, system, repos, dev, emacs-build,
;; ssh-agent, swiftbar, sync.  Drop what you do not use.
(setq monastery-rules '(dotfiles packages macos system repos dev emacs-build))

;; The one machine that keeps the reference copies: repositories with
;; neither :all nor :only are cloned there alone.  A machine gets the
;; class from an inventory variable of that name set to t.
(setq monastery-leader-class 'leader)

;; Machines that hold the ssh key for the remotes; elsewhere git URLs
;; over ssh are rewritten to https for cloning.
(setq monastery-ssh-class 'mine)

;; The checkout the dotfile table points into, on every machine.
(setq monastery-dotfiles-root "~/dotfiles")

;; Package upgrades: the file a child Emacs loads before it reads the
;; package state (archives, priorities), and package names never
;; offered for upgrade (an Emacs built by hand, for one).
(setq monastery-emacs-setup-file "~/.emacs.d/early-init.el"
      monastery-updates-exclude '("\\`emacs-plus@"))

;; The Emacs build on a Mac (rules/emacs-build.el): the oldest
;; emacs-plus@N acceptable, and whether to follow the newest the tap
;; offers.
(setq monastery-emacs-version 30
      monastery-emacs-follow-newest t)

;;; monastery.el ends here
