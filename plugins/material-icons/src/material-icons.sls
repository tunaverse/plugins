#!tuna
(plugin material-icons)
(import (icons) (tables))

(icons:define-set material
  (for files)
  (folder "material-icons/vscode-material-icon-theme/icons")
  (light "_light")
  (aliases
    (folder folder-base) (dockerfile docker) (fish console) (ini settings) (jsonc json) (plaintext document) (shellscript console)
    (sql database) (ssh_config lock) (typescriptreact react_ts)))

(tables:set! icons:ranks material 40)
