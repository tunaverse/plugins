#!tuna
(plugin (git-test pipes))
(import (rename (only (chezscheme) sleep fork-thread thread-join)
                (sleep chez:sleep) (fork-thread chez:fork-thread) (thread-join chez:thread-join)))

(define %mkfifo (begin (load-shared-object #f) (foreign-procedure "mkfifo" (string int) int)))
(define %open (foreign-procedure "open" (string int) int))
(define %close (foreign-procedure "close" (int) int))

(define %write-only-nonblocking (fxior 1 (if (memq (machine-type) '(ta6osx tarm64osx)) 4 #o4000)))

(define (make! path) (assert (= 0 (%mkfifo path #o600))))

;; The reads under test run on the calling thread, the main one in a
;; test, so an open waiting on the pipe would hold the test as well;
;; after 10 s another thread opens the pipe's other end, which ends the
;; wait, and the result says the pipe was waited on.
(define (waited-on? fifo thunk)
  (let* ([done (box #f)]
         [released (box #f)]
         [watcher (chez:fork-thread
                    (lambda ()
                      (let loop ([left 1000])
                        (cond
                          [(unbox done) (void)]
                          [(= left 0)
                           (set-box! released #t)
                           (let ([fd (%open fifo %write-only-nonblocking)]) (when (>= fd 0) (%close fd)))]
                          [else (chez:sleep (make-time 'time-duration 10000000 0)) (loop (- left 1))]))))])
    (let ([result (thunk)])
      (set-box! done #t)
      (chez:thread-join watcher)
      (list result (unbox released)))))
