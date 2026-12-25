#!tuna
(import (tuna) (test) (test-runner) (jobs) (tables) (document) (buffers) (processes) (runs) (runs-test))

;; A computer whose holder dropped output while the connection was down.
(tables:set! jobs:computers "gappy"
  (lambda (name job on-value on-end)
    (define (say v) (spawn-task (lambda (restore) (on-value v))))
    (unless (vector-ref job 4)
      (for-each say
        (list (vector 'joined "a-boot" 100 0 '("sh") #f #f "box") (vector 'output 0 (string->utf8 "one\ntw")) (vector 'output 100 (string->utf8 "ast\n"))
              (vector 'output 200 (string->utf8 "end\n")) (vector 'exit 0))))
    (values (lambda (v age on-lost) (void)) void void)))

(test "a run says where output was not kept, on a line of its own, each time"
  (let ([b (runs:start "*gappy*" "true" (processes:options [directory "/gappy:box:/src/"]))])
    (check-equal? 0 (runs-test:ended b))
    (check (runs-test:index-of (runs-test:text b)
             "\ntrue\none\ntw\n[Some output here was not kept.]\nast\n[Some output here was not kept.]\nend\n\nRun finished at "))))
