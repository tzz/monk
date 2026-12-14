;;; macos.el --- defaults every Mac gets  -*- lexical-binding: t; -*-

;; (DOMAIN KEY VALUE . PLIST), PLIST as `monk-osx-default' takes it.
(setq monastery-macos-defaults
      '(("com.apple.finder" "NSWindowSupportsAutomaticInlineTitle" nil :type bool)
        ("com.apple.finder" "QLInlinePreviewMinimumSupportedSize" 512 :type int)))

;;; macos.el ends here
