#!tuna
(import (tuna) (test-runner) (web) (tables) (web-test http))

(tables:set! web:stylesheets "mine" "mine.css")
(web-test/http:use-url! (lambda () (web:url)))

(spawn-task
  (lambda (restore)
    (test-runner:wait-until (lambda () (web:url)))
    ;; An exit that did not come would hold the test that waits for it.
    (guard (c [#t (display-condition c (console-error-port)) (exit 1)])
      (let* ([page (web-test/http:body (web-test/http:get "/"))]
             [address (let find ([i 0])
                        (if (string=? "/files/" (substring page i (+ i 7)))
                            (let end ([j i]) (if (char=? (string-ref page j) #\") (substring page i j) (end (+ j 1))))
                            (find (+ i 1))))])
        (call-with-output-file (string-append (getenv "HOME") "/served")
          (lambda (p) (put-string p (web-test/http:body (web-test/http:get address)))))))
    (exit 0)))
