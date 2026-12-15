;;; repos.el --- Rule: plain git clones kept fast-forwarded  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; Checkouts nobody edits on the machine: cloned once, fast-forwarded
;; on every converge (`monk-git').  The ones you work in are the dev
;; rule's business.  Which machine gets which clone is in the entry:
;; `:all' for every machine, `:only CLASSES' for machines of any of
;; them, neither for the leader alone, `:except CLASSES' to leave some
;; out whatever else says.  Machines without the ssh key clone over
;; https (`rulebook-repo-url').

;;; Code:

(require 'rulebook)

(defvar monastery-repos nil
  "Clones kept fast-forwarded: (DIR REPO . PLIST) entries.
DIR is relative to `~/'.  PLIST keys: :all, :only CLASSES, :except
CLASSES (a class or a list), :branch, :submodules t to keep the
submodules checked out at the recorded commits.")

(defun rule-repos-on-p (machine plist)
  "Return non-nil when the entry with PLIST is checked out on MACHINE."
  (and (or (plist-get plist :all)
           (monk-class-p machine monastery-leader-class)
           (seq-some (lambda (class) (monk-class-p machine class))
                     (ensure-list (plist-get plist :only))))
       (not (seq-some (lambda (class) (monk-class-p machine class))
                      (ensure-list (plist-get plist :except))))))

(defun rule-repos (m)
  "The clones M keeps."
  (pcase-dolist (`(,dir ,repo . ,plist) monastery-repos)
    (when (rule-repos-on-p m plist)
      (monk-git (concat "~/" dir) (rulebook-repo-url m repo)
                :branch (plist-get plist :branch)
                :submodules (plist-get plist :submodules)))))

(provide 'rule-repos)
;;; repos.el ends here
