;;; system.el --- sudoers, sysctl, cron, docker  -*- lexical-binding: t; -*-

;; `monastery-sudoers' keeps its default: the login user with NOPASSWD,
;; the ssh agent kept through sudo.

(setq monastery-sysctl
      '(("net.core.default_qdisc" . "fq")
        ("net.ipv4.tcp_congestion_control" . "bbr")))

;; (NAME SCHEDULE JOB . PLIST); :user for another crontab (root's goes
;; through sudo), :state absent to remove an entry Monk once set.
(setq monastery-cron
      '(("home backup" "0 3 * * *" "rsync -a ~/ /backup/home/" :state absent)))

;; Non-nil: docker group, subuid/subgid, and files/docker-daemon-DISTRO.json
;; from this directory as /etc/docker/daemon.json, on Debian machines.
(setq monastery-docker nil)

;;; system.el ends here
