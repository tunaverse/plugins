#!tuna
(plugin (icons-test pictures))
(import (icons))

(icons:define-set pictures
  (for files)
  (folder "pictures")
  (light "_light")
  (aliases (shellscript console)))
