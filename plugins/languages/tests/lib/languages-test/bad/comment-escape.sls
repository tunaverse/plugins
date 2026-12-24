#!tuna
(plugin (languages-test bad comment-escape))
(import (languages))

(languages:define-language "x" (line-comments ("#" (escape #\\))))
