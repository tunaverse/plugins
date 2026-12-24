#!tuna
(plugin connection)
(import (ui) (web) (icons) (haml) (tables))

;; Only the page can time its own trip, and only the page is there to say
;; that Tuna is gone, so it draws the state into this host; what is drawn
;; here never changes, and no batch or screen follows from a measurement.
(define (%draw-status place)
  (and (web:client? place)
       (haml (:tuna-connection ([id "connection-status"])
               (:span.connection ([data-state "unknown"] [data-attr:data-state "$$state"] [data-attr:title "$$title"])
                 (:span.connection-icon.connection-ok-icon (icons:icon 'pulse ""))
                 (:span.connection-icon.connection-slow-icon (icons:icon 'warning "!"))
                 (:span.connection-icon.connection-lost-icon (icons:icon 'debug-disconnect ""))
                 (:span.connection-trip
                   (:span.connection-room ([aria-hidden "true"]) "000 ms")
                   (:span
                     (:span.connection-hidden "Trip to Tuna: ")
                     (:span.connection-value ([data-text "$$value"]))
                     " ms"))
                 (:span.connection-away
                   (:span.connection-word "Reconnecting")
                   (:span.connection-clock ([data-text "$$elapsed"])))
                 (:span.connection-hidden.connection-announcement ([role "status"] [data-text "$$announced"])))))))

(ui:define-segment status (show %draw-status))

;; The request an idle page times: web answers an upload on a server
;; thread once its handler returns, so it waits for no work of Tuna's.
(tables:set! web:upload-handlers "connection" (lambda (client bytes) (void)))

(tables:set! web:scripts 'connection "connection/connection.js")
(tables:set! web:stylesheets 'connection "connection/connection.css")
