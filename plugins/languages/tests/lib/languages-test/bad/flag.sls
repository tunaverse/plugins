#!tuna
(plugin (languages-test bad flag))
(import (languages))

(languages:define-language "x" (line-comments ("#" word-end)))
