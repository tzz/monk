;;; repos.el --- plain clones kept fast-forwarded  -*- lexical-binding: t; -*-

;; (DIR REPO . PLIST): DIR under ~/.  :all for every machine, :only
;; CLASSES for some, neither for the leader alone, :except CLASSES to
;; leave some out, :branch.
(setq monastery-repos
      '(("dotfiles" "git@github.com:example/dotfiles.git" :all t :branch "main")
        (".tmux/plugins/tpm" "git@github.com:tmux-plugins/tpm.git" :all t)
        ("source/notes" "git@github.com:example/notes.git")))

;;; repos.el ends here
