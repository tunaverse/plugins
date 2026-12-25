#!tuna
(import (tuna) (test) (test-runner) (test-user) (top) (top-test) (system-processes) (machine) (processes) (sampler) (buffers) (views) (layout) (layout-split) (options) (echo-area) (minibuffer) (completion) (command-picker))

(define (wanted source) (sampler:interval source))

(define sources (list machine:cpu machine:memory machine:disks machine:file-systems machine:network machine:gpu system-processes:source))

(test "nothing is read before top is shown"
  (check-equal? (map (lambda (s) #f) sources) (map wanted sources)))

;; A key's command sets options as the user, as the console does.
(define (set-interval! seconds) (call-as-owner '(repl) (lambda () (options:set! top:interval seconds))))

(test "top shows in the selected view, and q brings back what was there"
  (views:set-buffer! (layout:selected-view) (buffers:find "*Messages*"))
  (let ([view (layout:selected-view)] [before (map views:buffer (layout:views))])
    (top-test:open!)
    (check (eq? view (layout:selected-view)))
    (check (eq? (top:buffer) (views:buffer view)))
    (check-equal? (length before) (length (layout:views)))
    (test-user:press! "q")
    (check-equal? before (map views:buffer (layout:views)))))

(test "a view that already shows top is selected, and no other changes"
  (top-test:open!)
  (let ([shown (layout:selected-view)])
    (test-user:press! "C-x 2 C-x o")
    (views:set-buffer! (layout:selected-view) (buffers:find "*Messages*"))
    (check (not (eq? shown (layout:selected-view))))
    (let ([before (map views:buffer (layout:views))])
      (top-test:open!)
      (check (eq? shown (layout:selected-view)))
      (check-equal? before (map views:buffer (layout:views))))
    (test-user:press! "C-x 1 q")))

(test "top fills its view with every section"
  (top-test:open!)
  (check-equal? '(1 1 1 1 1) (map (lambda (class) (length (top-test:elements class))) '("top-cpu" "top-memory" "top-disks" "top-network" "top-processes")))
  (check (eq? (top-test:view) (layout:selected-view))))

(test "what is shown is read every two seconds"
  (check-equal? (map (lambda (s) 2) sources) (map wanted sources)))

(test "- makes the time between readings shorter and + longer, and the screen says it"
  (test-user:press! "-")
  (check-equal? '(1 1) (map wanted (list machine:cpu system-processes:source)))
  (check-equal? 1 (top-test:setting top:interval))
  (test-user:press! "+ + +")
  (check (member "5\x202F;s" (map test-user:element-text (apply append (map (lambda (e) (test-user:elements e "top-interval")) (top-test:elements "top-own"))))))
  (check-equal? 5 (wanted machine:cpu))
  (set-interval! 2)
  (check-equal? 2 (wanted machine:cpu))
  (set-interval! 5))

(test "the buttons do as the keys"
  (test-user:click-element! (top-test:button "Read more often"))
  (check-equal? 3 (wanted machine:cpu))
  (test-user:click-element! (top-test:button "Read less often"))
  (check-equal? 5 (wanted machine:cpu)))

(test "a hidden section is not read, and shows again where it was"
  (test-user:press! "3")
  (check-equal? '(#f #f 5) (map wanted (list machine:disks machine:file-systems machine:cpu)))
  (check-equal? '() (top-test:elements "top-disks"))
  (test-user:press! "3")
  (check-equal? '(cpu memory disks network processes) (top-test:setting top:sections))
  (check-equal? 5 (wanted machine:disks)))

(test "6 gives graphics cards a section of their own, which are else under the CPU"
  (test-user:press! "6")
  (check-equal? '(cpu memory disks network processes gpu) (top-test:setting top:sections))
  (test-user:press! "6"))

(test "with the CPU hidden, its processors are read for the processes' shares, graphics cards are not, and the buttons move on"
  (test-user:press! "1")
  (check-equal? '() (top-test:elements "top-cpu"))
  (check-equal? 5 (wanted machine:cpu))
  (check-equal? #f (wanted machine:gpu))
  (check (top-test:button "Menu"))
  (test-user:press! "1"))

(test "with every section hidden, nothing is read, and the page has a button to show each"
  (test-user:press! "1 2 3 4 5")
  (check-equal? (map (lambda (s) #f) sources) (map wanted sources))
  (check (top-test:button "Menu"))
  (check (for-all top-test:button '("CPU" "Memory" "Disks" "Network" "Processes")))
  (test-user:click-element! (top-test:button "Memory"))
  (check-equal? '(memory) (top-test:setting top:sections))
  (test-user:press! "1 3 4 5")
  (top-test:wait-for-screen (lambda () (pair? (top-test:shown-pids)))))

(test "held still, the screen keeps its figures while readings go on; g takes one; z lets it go on"
  (set-interval! 1)
  (top-test:wait-for-reading)
  (test-user:press! "z")
  (check-equal? '("Held still") (top-test:texts "top-state"))
  (let ([before (top-test:texts "top-memory")])
    (top-test:wait-for-reading)
    (top-test:wait-for-reading)
    (check-equal? before (top-test:texts "top-memory")))
  (let ([rows (top-test:shown-pids)] [p (top-test:start-sleep!)])
    (test-user:press! "/")
    (test-user:type! top-test:mark)
    (test-user:press! "RET")
    (check-equal? '() (top-test:shown-pids))
    (test-user:press! "g")
    (top-test:wait-for-pids (list (processes:pid p)))
    (check (top:held?))
    (test-user:press! "c z")
    (check (not (top:held?)))
    (processes:stop! p)))

;; A graph's class changes with each reading shown.
(define (picture) (test-user:element-attribute (car (top-test:elements "top-graph")) "class"))

(test "readings another asks for more often do not change the screen before its time"
  (set-interval! 60)
  (sampler:want system-processes:source 1/5)
  (let ([before (picture)])
    (test-user:press! "g")
    (top-test:wait-for-screen (lambda () (not (equal? before (picture))))))
  (test-user:press! "/")
  (test-user:type! top-test:mark)
  (test-user:press! "RET")
  (let ([p (top-test:start-sleep!)])
    (for-each (lambda (i) (top-test:wait-for-reading)) (iota 3))
    (check (system-processes:row (processes:pid p)))
    (check-equal? '() (top-test:shown-pids))
    (test-user:press! "g")
    (top-test:wait-for-pids (list (processes:pid p)))
    (processes:stop! p))
  (sampler:unwant system-processes:source)
  (test-user:press! "c")
  (set-interval! 1))

(test "a graph slides from reading to reading, holds still with the screen, and stands with motion off"
  (check (member (picture) '("top-graph top-slide-even" "top-graph top-slide-odd")))
  (check-equal? '() (top-test:elements "top-held"))
  (test-user:press! "z")
  (check-equal? 1 (length (top-test:elements "top-held")))
  (test-user:press! "z a")
  (check-equal? "top-graph" (picture))
  (test-user:press! "a"))

(test "nothing is read once top is hidden, and it is read again when it shows"
  (test-user:press! "q")
  (check-equal? (map (lambda (s) #f) sources) (map wanted sources))
  (top-test:open!)
  (check-equal? 1 (wanted machine:cpu)))

(test "killing the buffer ends its readings"
  (buffers:kill! (top:buffer))
  (test-user:settle)
  (check-equal? (map (lambda (s) #f) sources) (map wanted sources)))
