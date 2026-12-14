;;; packages.el --- brew on a Mac, apt on Debian and its children  -*- lexical-binding: t; -*-

(setq monastery-brew-taps nil)

(setq monastery-brew
      '("coreutils" "git" "jq" "rg" "tmux" "zsh"))

;; (CLASS . PACKAGES): a machine installs the list of every class it
;; has, so an Ubuntu box gets the debian list and the ubuntu one.
(setq monastery-apt
      '((debian . ("curl" "git" "htop" "tmux" "zsh"))
        (ubuntu . ("lm-sensors"))))

;;; packages.el ends here
