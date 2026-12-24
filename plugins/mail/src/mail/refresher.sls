#!tuna
(plugin (mail refresher))
(import (mail cleanup))

(define-record-type (%refresher %make-refresher refresher?)
  (sealed #t)
  (fields owner read (mutable reading?) (mutable again?) (mutable waiters)))

(define (make owner read)
  (unless (procedure? read) (assertion-violation 'mail/refresher:make "not a procedure" read))
  (%make-refresher owner read #f #f '()))

(define (%check who r) (unless (refresher? r) (assertion-violation who "not a refresher" r)))

(define (request! refresher)
  (%check 'mail/refresher:request! refresher)
  (%refresher-again?-set! refresher #t)
  (unless (%refresher-reading? refresher)
    (%refresher-reading?-set! refresher #t)
    (call-as-owner (%refresher-owner refresher)
      (lambda () (spawn-task (lambda (restore) (%read-while-asked! refresher)))))))

(define (%read-while-asked! r)
  (let loop ()
    (%refresher-again?-set! r #f)
    (let ([failure (guard (c [#t c]) ((%refresher-read r)) #f)])
      (if (%refresher-again? r)
          (loop)
          (let ([waiters (%refresher-waiters r)])
            (%refresher-reading?-set! r #f)
            (%refresher-waiters-set! r '())
            (for-each (lambda (resume) (resume (lambda () (when failure (raise failure))))) waiters)
            (when (and failure (null? waiters)) (raise failure)))))))

(define (refresh! refresher)
  (request! refresher)
  (let ([waiter #f])
    ;; A wait that ends early leaves the waiters, so that a reading that
    ;; then fails is reported.
    (mail/cleanup:after
      (lambda ()
        (suspend
          (lambda (resume)
            (set! waiter resume)
            (%refresher-waiters-set! refresher (cons resume (%refresher-waiters refresher))))))
      (lambda () (%refresher-waiters-set! refresher (remq waiter (%refresher-waiters refresher)))))
    (void)))
