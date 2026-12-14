;;; system.el --- Rule: sudoers, sysctl, cron, docker  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; The parts of a Linux box that need root, as data, and the user's
;; own crontab.  Every entry here is something Ansible's site.yml used
;; to do; the shapes are Monk's resources with their keywords.
;;
;;   `monastery-user'      the login user the lines are written for;
;;                         the controller's by default
;;   `monastery-sudoers'   lines kept in /etc/sudoers; the default lets
;;                         that user sudo without a password and keeps
;;                         the ssh agent through sudo
;;   `monastery-sysctl'    (NAME . VALUE), live and in sysctl.d, Debian
;;   `monastery-cron'      crontab entries, (NAME SCHEDULE JOB . PLIST),
;;                         :user for another crontab, :state absent to
;;                         remove an entry Monk once set
;;   `monastery-docker'    non-nil: the login user in the docker group,
;;                         subuid/subgid ranges, and files/docker-daemon-DISTRO.json
;;                         from the monastery as /etc/docker/daemon.json

;;; Code:

(require 'rulebook)

(defvar monastery-user (user-login-name)
  "The login user the sudoers, subuid and docker lines are written for.
The controller's user by default; set it when a machine knows you by
another name.")

(defun rule-system-user ()
  "Return the login user the system lines are written for."
  monastery-user)

(defvar monastery-sudoers
  (list (list (format "%s ALL=(ALL) NOPASSWD: ALL" (rule-system-user))
              :regexp (format "^%s" (regexp-quote (rule-system-user))) :insert-after "^%admin")
        (list "Defaults env_keep += \"SSH_AUTH_SOCK\""
              :regexp "^Defaults env_keep.*SSH_AUTH_SOCK" :insert-before "^Defaults"))
  "Lines kept in /etc/sudoers: (LINE . PLIST).
PLIST is what `monk-line-in-file' takes: :regexp, :insert-after,
:insert-before.")

(defvar monastery-sysctl nil
  "Kernel settings on Debian machines: (NAME . VALUE).")

(defvar monastery-cron nil
  "Crontab entries: (NAME SCHEDULE JOB . PLIST).
PLIST as `monk-cron' takes it: :user for a crontab other than the
login user's (root's needs sudo), :state absent to remove the entry.
Entries without :user are the user part of the rule, the others the
sudo part.")

(defvar monastery-docker nil
  "When non-nil, the docker setup on Debian machines.
The group, subuid and subgid, daemon.json, the cleanup cron.")

(defconst rule-system-subuid-range "1000:100000"
  "The subordinate uid and gid range the login user gets.
For rootless containers.")

(defun rule-system (m)
  "The login user's crontab entries on M."
  (ignore m)
  (pcase-dolist (`(,name ,schedule ,job . ,plist) monastery-cron)
    (unless (plist-get plist :user)
      (apply #'monk-cron name schedule job plist))))

(defun rule-system-sudo (m)
  "Sudoers, sysctl, other users' crontabs, and docker on M."
  (pcase-dolist (`(,line . ,plist) monastery-sudoers)
    (apply #'monk-line-in-file "/etc/sudoers" line :sudo t plist))
  (pcase-dolist (`(,name ,schedule ,job . ,plist) monastery-cron)
    (when (plist-get plist :user)
      (apply #'monk-cron name schedule job plist)))
  (when (monk-class-p m 'debian)
    (pcase-dolist (`(,name . ,value) monastery-sysctl)
      (monk-sysctl name value))
    (when monastery-docker
      (let* ((user (rule-system-user))
             (distribution (if (monk-class-p m 'ubuntu) "Ubuntu" "Debian"))
             (daemon (rulebook-file (format "docker-daemon-%s.json" distribution))))
        (monk-cron "docker cleanup" "32 5 * * *" "/usr/bin/docker system prune -f" :user "root")
        (monk-user-group user "docker")
        (monk-line-in-file "/etc/subuid" (format "%s:%s" user rule-system-subuid-range)
                           :regexp (format "^%s" (regexp-quote user)) :sudo t)
        (monk-line-in-file "/etc/subgid" (format "%s:%s" user rule-system-subuid-range)
                           :regexp (format "^%s" (regexp-quote user)) :sudo t)
        ;; :source is read on the controller; in pull mode that is the
        ;; target, where the monastery is
        (when daemon
          (monk-file "/etc/docker/daemon.json" :source daemon :sudo t))
        ;; the default watch action of a systemd unit is restart
        (monk-systemd-unit "docker.service" :enabled t :started t
                           :watch (append (list (format "/etc/subuid#^%s" user)
                                                (format "/etc/subgid#^%s" user))
                                          (and daemon '("/etc/docker/daemon.json"))))))))

(provide 'rule-system)
;;; system.el ends here
