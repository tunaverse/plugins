#!tuna
(import (test) (sidebar) (buffers) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define panels sidebar-test/panels:panels)

(buffers:make "*scratch*" "")

(sidebar:add! "Files" 'file files)
(sidebar:add! "Symbols" 'list outline)
(timers:sleep 0)

(test "two items of one buffer each are two tabs"
  (check-equal? '(("Files" file ("Files")) ("Symbols" list ("Symbols"))) (panels))
  (timers:sleep 0))
