;;; dotfiles.el --- directories and the dotfile table  -*- lexical-binding: t; -*-

;; Directories under the home that must exist, with their modes.
(setq monastery-directories
      '((".ssh" . #o700)))

;; (DEST SRC . PLIST): DEST under ~/, SRC under `monastery-dotfiles-root'.
;; :dir t for a directory, :mode for the target, :when GUARD for some
;; machines only, as a CELL form or a CEL string.
(setq monastery-dotfiles
      '((".gitconfig" "gitconfig")
        (".zshrc" "zshrc")
        (".tmux.conf" "tmux.conf")
        (".config/niri/config.kdl" "niri.kdl" :when (class linux))))

;;; dotfiles.el ends here
