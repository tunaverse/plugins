# lisp-indentation

The column of a line inside a Lisp list, as Emacs's `lisp-indent-function` gives it, for the plugins of the Lisp modes: it finds the innermost list, its expressions and the columns a plain argument, a data list and a form with a body take. Each mode's plugin keeps its own rules for which form indents how.
