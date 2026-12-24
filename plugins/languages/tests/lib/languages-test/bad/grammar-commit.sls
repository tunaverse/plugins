#!tuna
(plugin (languages-test bad grammar-commit))
(import (languages))

(languages:define-grammar short (git "https://example.org/x" "293fdc0"))
