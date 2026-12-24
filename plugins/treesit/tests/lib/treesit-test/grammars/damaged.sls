#!tuna
(plugin (treesit-test grammars damaged))
(import (languages))

(languages:define-grammar python (file (string-append (getenv "HOME") "/damaged/python.so")))
