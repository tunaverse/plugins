#!tuna
(plugin (git-forge failure))

;; KIND is no-gh, signed-out, token-refused, single-sign-on, unsupported,
;; offline, slow, certificate, insecure, rate-limit, server, partial,
;; not-found, checkout or drafts, and of a write also refused, or unclear when
;; the forge may have acted. DETAIL is the authorisation link of single-sign-on,
;; the reset time of rate-limit in seconds since the epoch, else #f.
(define-condition-type &failure &error %make-failure failure?
  (kind failure-kind)
  (detail failure-detail))

(define fail
  (case-lambda
    [(kind message) (fail kind message #f)]
    [(kind message detail)
     (raise (condition (%make-failure kind detail) (make-who-condition 'git-forge) (make-message-condition message)))]))
