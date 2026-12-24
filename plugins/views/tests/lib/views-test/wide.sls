#!tuna
(plugin (views-test wide))
(import (views))

(define (widen-view! view) (views:set-option! view views:drawn-screens 3))
