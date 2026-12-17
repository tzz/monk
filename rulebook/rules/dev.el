;;; dev.el --- Rule: the checkouts you work in, and where Emacs finds them  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; `monastery-projects' is the map (see the Projects section of
;; monk-dev.el): one entry per project, a checkout line per machine
;; class.  The rule adds a `monk-checkout' for every line this machine
;; has (pulled when that is safe, a dirty tree or a foreign branch
;; skipped and named, pushed with U on the agent's terminal) and writes
;; `monk-dev-load-path-file', the file an init loads to put those
;; checkouts on `load-path'.  `rulebook-projects-edit' edits the map.
;;
;; A machine that cannot reach the forges receives its checkouts
;; instead: another machine pushes them (the sync rule, with
;; `monastery-sync-enroll-guard').  Where `monastery-dev-pull-guard' is
;; false the checkouts are received: never cloned, pulled or pushed
;; from here, skipped while absent, the load-path file written all the
;; same.

;;; Code:

(require 'rulebook)
(require 'monk-dev)

(defvar monastery-dev-pull-guard t
  "A CELL guard: where true, this machine's checkouts pull for themselves.
Where false they are received by push from another machine; see
`monastery-sync-enroll-guard'.  For instance (not (class pushed)).")

(defun rule-dev-pulls-p (machine)
  "Return non-nil when MACHINE's checkouts pull for themselves."
  (and (monk-cell-eval machine (monk-cell-guard monastery-dev-pull-guard)) t))

(defun rule-dev (m)
  "The checkouts of `monastery-projects' on M and the load-path file."
  (when monastery-projects
    (monk-dev-load-path-file m (monk-dev-resources monastery-projects m (not (rule-dev-pulls-p m))))))

(provide 'rule-dev)
;;; dev.el ends here
