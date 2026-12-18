# mode-icons

Which icon stands for a major mode. A mode's icon is the first that a loaded set of `icons` draws, walking from the mode to its parents: at each mode its entry in `mode-icons:icons`, where the user's entry wins over a plugin's, then the name of the language whose mode it is. With none along the way it is `file`. So every mode of a language whose name a set draws has its logo with no entry, and a mode the set has no picture for takes its parent's. `mode-icons:icon` is a `ui` segment showing the icon of a view's buffer; `status-line` places it before the mode's name.
