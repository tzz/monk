;;; ssh-agent.el --- Rule: the Homebrew ssh-agent under launchd  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; Apple's ssh-agent is slow at times.  Nothing in a shell picks the
;; agent: launchd starts /usr/bin/ssh-agent on demand behind the socket
;; in SSH_AUTH_SOCK, so a PATH change never reaches it, and /usr/bin is
;; sealed.  Instead a user agent runs the Homebrew ssh-agent through
;; files/ssh-agent-launchd.sh: a private random socket directory per
;; start (no fixed path a process running as you could guess),
;; published in one place, launchd's environment, by `launchctl
;; setenv'.  GUI apps started after that inherit it; shells and Emacs
;; ask `launchctl getenv' themselves (Monk's own agent does, see
;; `monk-ssh-agent-adopt').
;;
;; The wrapper is installed by content from the rulebook's files/ (or
;; the monastery's, when it has one of its own) under the Monk state
;; directory, so the job's path is the same on every Mac.

;;; Code:

(require 'rulebook)

(defvar monastery-ssh-agent-program "/opt/homebrew/bin/ssh-agent"
  "The agent the launchd job runs; from brew's openssh.")

(defconst rule-ssh-agent-label "homebrew.ssh-agent"
  "The launchd label of the agent job.")

(defconst rule-ssh-agent-wrapper-name "ssh-agent-launchd.sh"
  "The wrapper script, under files/; see its header.")

(defun rule-ssh-agent-wrapper-path ()
  "Return where the wrapper is installed: under the Monk state directory."
  (rulebook-state-file rule-ssh-agent-wrapper-name))

(defun rule-ssh-agent-job (machine)
  "Return the launchd job alist that runs the Homebrew ssh-agent on MACHINE.
KeepAlive restarts the wrapper when the agent dies, which is the point:
a socket then always answers, at a new path that launchd learns."
  (list (cons 'ProgramArguments
              (list "/bin/sh"
                    (monk-machine-expand machine (rule-ssh-agent-wrapper-path))
                    monastery-ssh-agent-program))
        (cons 'RunAtLoad t)
        (cons 'KeepAlive t)
        (cons 'ProcessType "Interactive")))

(defun rule-ssh-agent (m)
  "The wrapper and the launchd job on M, when M is a Mac with brew's openssh."
  (when (monk-class-p m 'darwin)
    (let ((wrapper (rule-ssh-agent-wrapper-path))
          (source (rulebook-file rule-ssh-agent-wrapper-name))
          (brew (and (rulebook-rule-in-force-p 'packages) (boundp 'rule-packages-brew-name)
                     (list (symbol-value 'rule-packages-brew-name)))))
      (monk-file wrapper :source source :mode #o755
                 :require (list (rulebook-state-directory-resource))
                 :tags '(ssh ssh-agent))
      (monk-launchd rule-ssh-agent-label
                    :plist (rule-ssh-agent-job m)
                    :loaded t
                    :require (append (list wrapper) brew)
                    :only-if (lambda (machine)
                               (file-executable-p
                                (monk-machine-path machine monastery-ssh-agent-program)))
                    :tags '(ssh ssh-agent)))))

(provide 'rule-ssh-agent)
;;; ssh-agent.el ends here
