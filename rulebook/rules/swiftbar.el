;;; swiftbar.el --- Rule: SwiftBar menu bar plugins, Monk's status dot among them  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; SwiftBar runs each script in its plugin directory on the interval in
;; the file name and shows the first line in the menu bar.  Monk owns
;; the scripts (installed by content from files/, the monastery's first,
;; then the rulebook's), SwiftBar's plugin directory default, and the
;; app being open; SwiftBar owns the timer.  The rulebook ships
;; monk-status.1h.sh: a dot for what the last converge left pending,
;; read from the status.json `monk-status-file' writes, with a
;; "Converge now" item that pokes the local agent; it needs jq.
;; SwiftBar itself comes from brew (`swiftbar' in `monastery-brew').

;;; Code:

(require 'rulebook)

(defvar monastery-swiftbar-plugins '(("monk-status.1h.sh"))
  "Plugins installed into SwiftBar's directory: (NAME . PLIST) entries.
NAME is a file under files/; the name carries the interval (1h).
PLIST may hold :when GUARD to limit a plugin to some Macs.")

(defconst rule-swiftbar-directory "~/.swiftbar"
  "SwiftBar's plugin directory.  A dotdir, so a home rsync skips it.")

(defconst rule-swiftbar-domain "com.ameba.SwiftBar"
  "SwiftBar's defaults domain.")

(defun rule-swiftbar (m)
  "SwiftBar's plugin directory, the plugins, and the app open, on a Mac M."
  (when (monk-class-p m 'darwin)
    (let ((plugins (monk-machine-expand m rule-swiftbar-directory))
          (brew (and (rulebook-rule-in-force-p 'packages) (boundp 'rule-packages-brew-name)
                     (list (symbol-value 'rule-packages-brew-name)))))
      (monk-directory plugins :mode #o755 :tags '(swiftbar))
      ;; SwiftBar asks for a plugin directory on first start; set it so it
      ;; never asks, and so a reinstall finds the scripts again
      (monk-osx-default rule-swiftbar-domain "PluginDirectory" plugins
                        :require (list plugins)
                        :tags '(swiftbar))
      (pcase-dolist (`(,name . ,plist) monastery-swiftbar-plugins)
        (let ((source (rulebook-file name)))
          (if source
              (monk-file (concat plugins "/" name) :source source :mode #o755
                         :require (list plugins)
                         :when (plist-get plist :when)
                         :tags '(swiftbar))
            (monk-log 'warn "swiftbar: no files/%s under the monastery or the rulebook" name))))
      ;; brew put the bundle in /Applications; skipped until it is there
      (monk-app "SwiftBar"
                :require (append brew (list (format "%s:PluginDirectory" rule-swiftbar-domain)))
                :tags '(swiftbar)))))

(provide 'rule-swiftbar)
;;; swiftbar.el ends here
