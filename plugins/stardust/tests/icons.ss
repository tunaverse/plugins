#!tuna
(import (tuna) (test) (mode-icons) (stardust))

(test "the log, the server list and a live query's buffer have the Stardust logo for their icon"
  (check-equal? '(stardust stardust stardust)
                (map mode-icons:for-mode (list stardust:server-mode stardust:servers-mode stardust:live-mode))))
