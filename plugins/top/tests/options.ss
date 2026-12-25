#!tuna
(import (tuna) (test) (test-runner) (test-user) (top) (top-test) (system-processes) (machine) (processes) (sampler) (buffers) (views) (layout) (layout-split) (options) (echo-area) (minibuffer) (completion) (command-picker))
(import (timers))

(options:set! top:sections '(network processes) top:interval 1 top:tree? #t top:interface "lo" top:details? #t)

(test "options set before top is shown are its defaults"
  (top-test:open!)
  (check-equal? '(0 0 0 1 1) (map (lambda (class) (length (top-test:elements class))) '("top-cpu" "top-memory" "top-disks" "top-network" "top-processes")))
  (check (pair? (top-test:elements "top-branch")))
  (check (top-test:button "lo")))

(test "with details on and nothing selected, RET selects a process and shows its details, and again hides them"
  (check-equal? '() (top-test:elements "top-detail"))
  (test-user:press! "RET")
  (check-equal? 1 (length (top-test:elements "top-detail")))
  (test-user:press! "RET")
  (check-equal? '() (top-test:elements "top-detail")))

(test "an option set while top is shown takes effect at once"
  (options:set! top:sections '(cpu))
  (test-user:settle)
  (check-equal? '(1 0) (map (lambda (class) (length (top-test:elements class))) '("top-cpu" "top-network")))
  (check-equal? #f (sampler:interval system-processes:source))
  (options:set! top:interval 4)
  (check-equal? 4 (sampler:interval machine:cpu)))

(define (refused? option value)
  (guard (c [(assertion-violation? c) #t]) (options:set! option value) #f))

(test "a value of the wrong kind is refused"
  (check (refused? top:interval 0))
  (check (refused? top:interval "2"))
  (check (refused? top:sections '(cpu clock)))
  (check (refused? top:sort 'size))
  (check (refused? top:interface 'eth0))
  (check (refused? top:tree? 1))
  (check (refused? top:cpu-window -1)))

(test "every option is documented"
  (for-each (lambda (option) (check (string? (options:documentation option))))
    (list top:interval top:sections top:interface top:shared-scale? top:split-traffic? top:motion? top:sort top:reversed? top:tree?
          top:details? top:follow? top:per-core? top:memory-share? top:cpu-window)))
