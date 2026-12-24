#!tuna
(plugin (languages-test bad brackets))
(import (languages))

(languages:define-language "x" (brackets ("((" "))")))
