#!tuna
(plugin (file-icons-test open-marks))
(import (icons))

(icons:define-set open-marks
  (for files)
  (folder "marks")
  (aliases (folder-open mark) (folder-src-open mark) (folder-crate-open mark) (folder-store-open mark)))
