#!tuna
(use-plugin terminal
  (config
    (options:set! terminal:shell '("sh" "-c" "stty raw -echo; printf 'the program wrote this'; exec cat"))
    (options:set! terminal:environment '())))
