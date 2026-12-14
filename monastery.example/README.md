# monastery.example

A small, complete monastery for Monk's rulebook. Copy it somewhere
private, point `MONASTERY` at the copy, and edit.

    MONASTERY=~/monastery emacs --batch -L monk/lisp -L monk/rulebook -l rulebook -f rulebook-batch

Files, each one `setq` of data:

| file | read by rule | holds |
|---|---|---|
| `monastery.el` | the rulebook | the rules in force, leader and ssh classes, the dotfiles root, Emacs floor |
| `inventory.d/` | the rulebook | hosts and groups as JSON fragments; `monk-inventory-edit` writes them |
| `dotfiles.el` | dotfiles | directories with modes, the dotfile table |
| `packages.el` | packages | brew taps and formulae, apt lists per class |
| `system.el` | system | sudoers lines, sysctl, cron, docker |
| `repos.el` | repos | plain clones kept fast-forwarded |
| `macos.el` | macos | `defaults write` entries |
| `projects.el` | dev | the checkouts you work in; `rulebook-projects-edit` writes it |
| `rules/` | the rulebook | rules of your own, `rule-NAME` each; a name here shadows a shipped rule |
| `files/` | any rule | files installed by content, found before the rulebook's `files/` |

Rules the rulebook ships: dotfiles, packages, macos, system, repos,
dev, emacs-build, ssh-agent, swiftbar, sync.
