#!tuna
(plugin (file-icons-test notes))
(import (modes) (languages) (file-icons) (hooks) (tables))

(tables:define-table keymap)

(hooks:define-hook hook)

(modes:define-major-mode mode (keymap keymap) (hook hook))

(languages:define-language "notes-lang" (mode mode) (file-names "note" "Notefile" ".notes/config"))

(tables:set! file-icons:folder-names "store" 'folder-crate)
(tables:set! file-icons:folder-names "replaced" 'folder-crate)

(tables:set! file-icons:names "index.note" 'noted)
(tables:set! file-icons:names "replaced.note" 'noted)
(tables:set! file-icons:names "*b.note" 'noted)
(tables:set! file-icons:names "lower.note" 'lower)
