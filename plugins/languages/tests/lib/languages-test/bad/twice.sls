#!tuna
(plugin (languages-test bad twice))
(import (languages))

(languages:define-language "x" (file-names "a") (file-names "b"))
