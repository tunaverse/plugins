#!tuna
(plugin (languages-test bad flag-twice))
(import (languages))

(languages:define-language "x" (strings ("\"" "\"" line-bound line-bound)))
