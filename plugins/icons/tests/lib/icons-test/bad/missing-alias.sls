#!tuna
(plugin (icons-test bad missing-alias))
(import (icons))

(icons:define-set s (for files) (folder "pictures") (aliases (sql database)))
