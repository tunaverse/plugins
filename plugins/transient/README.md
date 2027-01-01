# transient

Menus of keys in a popup, grouped under headings, as Magit's: a key runs a command, toggles an argument such as `--all`, or reads a value for one such as `--author=`, and the command it runs reads the arguments set. Any keymap shows as a menu. `transient:call-at` opens a menu at a position in a view, such as where the user clicked, or, given the posn of a mouse key, with its corner at the pointer. A menu may have a `(subtitle …)` under its title, and an entry `transient:dangerous` makes is set apart below a rule.
