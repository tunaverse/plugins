#!tuna
(plugin (file-icons-test marks))
(import (icons))

(icons:define-set marks
  (for files)
  (folder "marks")
  (aliases
    (folder mark) (folder-src mark) (folder-chest mark) (folder-crate mark) (folder-open-source mark) (noted mark) (short mark)
    (long mark) (shown mark) (lower mark) (notes-lang mark)))
