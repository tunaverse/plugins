#!tuna
(plugin (mail-test memory))
(import (rename (only (chezscheme) collect-request-handler) (collect-request-handler chez:collect-request-handler)))

;; collect refuses while another thread runs, and a rendezvous waits for
;; every thread. Twice, since what a finished task held goes at the first.
(define (collect-all!)
  (parameterize ([chez:collect-request-handler (lambda () (collect (collect-maximum-generation) (collect-maximum-generation)))])
    (collect-rendezvous)
    (collect-rendezvous)))
