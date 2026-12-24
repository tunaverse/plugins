#!tuna
(plugin (languages-test bad grammar-source))
(import (languages))

(languages:define-grammar python (svn "https://example.org/x" "1"))
