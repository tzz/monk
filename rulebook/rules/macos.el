;;; macos.el --- Rule: macOS defaults  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; `defaults write', as data: one entry per key in `monastery-macos-defaults'.
;; A Mac gets them all; everything else ignores the rule.

;;; Code:

(require 'rulebook)

(defvar monastery-macos-defaults nil
  "Defaults every Mac gets: (DOMAIN KEY VALUE . PLIST) entries.
PLIST is what `monk-osx-default' takes: :type bool, int, string or
array, and the common keys.")

(defun rule-macos (m)
  "The defaults on M, when M is a Mac."
  (when (monk-class-p m 'darwin)
    (pcase-dolist (`(,domain ,key ,value . ,plist) monastery-macos-defaults)
      (apply #'monk-osx-default domain key value plist))))

(provide 'rule-macos)
;;; macos.el ends here
