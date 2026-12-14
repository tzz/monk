;;; dotfiles.el --- Rule: directories and dotfile links into one checkout  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; Every dotfile is a symlink into `monastery-dotfiles-root', the
;; checkout each machine has (`monk-git' it in the repos rule, or keep
;; it by hand).  One table, `monastery-dotfiles', says which, with a
;; guard per entry for the ones only some machines want.  Directories
;; that must exist with a mode come first.

;;; Code:

(require 'rulebook)

(defvar monastery-directories nil
  "Directories under the home that must exist, with their modes: (NAME . MODE).
NAME is relative to `~/'.")

(defvar monastery-dotfiles nil
  "The dotfile table: (DEST SRC . PLIST) entries.
DEST is relative to `~/', SRC to `monastery-dotfiles-root'.  PLIST
keys: :dir t when SRC is a directory, :mode for the link's target,
:when GUARD to limit an entry to machines where the CELL form or CEL
string GUARD is true, for example (class linux).")

(defun rule-dotfiles-target (machine entry)
  "Return the symlink target for dotfile ENTRY on MACHINE."
  (pcase-let ((`(,_dest ,src . ,_plist) entry))
    (concat (monk-machine-expand machine monastery-dotfiles-root) "/" src)))

(defun rule-dotfiles (m)
  "The directories and the dotfile links on M."
  (pcase-dolist (`(,dir . ,mode) monastery-directories)
    (monk-directory (concat "~/" dir) :mode mode))
  (dolist (entry monastery-dotfiles)
    (monk-symlink (concat "~/" (car entry)) (rule-dotfiles-target m entry)
                  :when (plist-get (cddr entry) :when))))

(provide 'rule-dotfiles)
;;; dotfiles.el ends here
