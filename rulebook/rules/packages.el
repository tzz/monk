;;; packages.el --- Rule: Homebrew on a Mac, apt on Debian and its children  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; Brew runs as the user, so it is the user part; apt needs root, so
;; it is the sudo part.  The lists are data: `monastery-brew-taps',
;; `monastery-brew', and `monastery-apt', an alist from a class to the
;; packages machines of that class install, so a Debian list, an
;; Ubuntu list on top, a Raspbian list on top of that.  The brew
;; resource is named "brew packages": other rules `:require' it when
;; they need a formula in place.

;;; Code:

(require 'rulebook)

(defvar monastery-brew-taps nil
  "Third-party taps kept present and trusted on every Mac.")

(defvar monastery-brew nil
  "Formulae and casks kept installed on every Mac.")

(defvar monastery-apt nil
  "Alist of (CLASS . PACKAGES): what machines of CLASS keep installed.
A machine installs the list of every class it has, each as a resource
named \"CLASS packages\".")

(defconst rule-packages-brew-name "brew packages"
  "The name of the brew resource; rules that need a formula `:require' it.")

(defun rule-packages (m)
  "The taps and the brew set on M, when M is a Mac."
  (when (and (monk-class-p m 'darwin) (or monastery-brew monastery-brew-taps))
    (dolist (tap monastery-brew-taps)
      (monk-brew-tap tap :tags '(brew)))
    (monk-brew rule-packages-brew-name monastery-brew :require monastery-brew-taps)))

(defun rule-packages-sudo (m)
  "The apt sets of every class M has."
  (pcase-dolist (`(,class . ,packages) monastery-apt)
    (when (and packages (monk-class-p m class))
      (monk-apt (format "%s packages" class) packages))))

(provide 'rule-packages)
;;; packages.el ends here
