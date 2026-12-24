#!tuna
(plugin (languages-test bad string-no-end))
(import (languages))

(languages:define-language "x" (strings ("\"")))
