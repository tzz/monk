;;; projects.el --- the checkouts you work in  -*- lexical-binding: t; -*-

;; Written by `rulebook-projects-edit' (one setq, kept as a whole).
;; (NAME REMOTE (CLASSES PATH BRANCH . PLIST)...): see the Projects
;; section of monk-dev.el.  Empty here: the dev rule then adds nothing.
(setq monastery-projects
      '(("notes" "git@github.com:example/notes.git"
         :note "where the writing happens; the box only reads it"
         (development "~/src/notes" "main" :load-path "")
         (testbed "~/source/notes" "main" :load-path "" :push nil))))

;;; projects.el ends here
