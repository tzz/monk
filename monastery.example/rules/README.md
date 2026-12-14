Rules of your own: one file per rule, `rules/NAME.el`, providing the
feature `rule-NAME` and defining `rule-NAME` (the user part) and/or
`rule-NAME-sudo` (the sudo part), each a function of the machine that
adds resources. Name it in `monastery-rules` and it runs with the rest.
A file here with the name of a shipped rule replaces it.
