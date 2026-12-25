#!tuna
(import (tuna) (test) (test-runner) (test-user) (top) (top-test) (system-processes) (machine) (processes) (sampler) (buffers) (views) (layout) (layout-split) (options) (echo-area) (minibuffer) (completion) (command-picker))
(import (transient))

(options:set! top:interval 1)
(top-test:open!)

(define (entry key)
  (let ([e (find (lambda (e) (equal? key (let ([k (test-user:elements e "transient-key")]) (and (pair? k) (test-user:element-text (car k))))))
                 (top-test:elements "transient-entry"))])
    (and e (test-user:element-text e))))

(define (value key)
  (let ([e (find (lambda (e) (equal? key (test-user:element-text (car (test-user:elements e "transient-key"))))) (top-test:elements "transient-entry"))])
    (map test-user:element-text (test-user:elements e "transient-value"))))

(define (open?) (pair? (top-test:elements "transient-menu")))

(test "? shows the menu in five groups"
  (test-user:press! "?")
  (check-equal? '("Update" "Show" "Network and disks" "Processes" "Selected process") (top-test:texts "transient-heading")))

(test "a setting changes in the menu, which shows its value and stays open"
  (check-equal? '("on") (value "2"))
  (test-user:press! "2")
  (check-equal? '("off") (value "2"))
  (check-equal? '() (top-test:elements "top-memory"))
  (test-user:press! "2")
  (check-equal? '("on") (value "2"))
  (check-equal? 1 (length (top-test:elements "top-memory"))))

(test "each key changes what it says, and its next press changes it back or on"
  (for-each
    (lambda (case)
      (let ([key (car case)] [setting (cadr case)] [other (caddr case)])
        (let ([before (setting)])
          (test-user:press! key)
          (check-equal? other (setting))
          (test-user:press! key)
          (check-equal? before (setting)))))
    (list (list "a" (lambda () (top-test:setting top:motion?)) #f)
          (list "z" top:held? #t)
          (list "y" (lambda () (top-test:setting top:shared-scale?)) #t)
          (list "i" (lambda () (top-test:setting top:split-traffic?)) #t)
          (list "R" (lambda () (top-test:setting top:reversed?)) #t)
          (list "T" (lambda () (top-test:setting top:tree?)) #t)
          (list "%" (lambda () (top-test:setting top:per-core?)) #t)
          (list "m" (lambda () (top-test:setting top:memory-share?)) #t)))
  (check (open?)))

(test "the sort goes round the columns, each in its own order"
  (check-equal? "s Sort by (CPU)" (entry "s"))
  (test-user:press! "R s")
  (check-equal? "s Sort by (PID)" (entry "s"))
  (test-user:press! "s")
  (check-equal? "s Sort by (Name)" (entry "s"))
  (check-equal? #f (top-test:setting top:reversed?)))

(test "- makes the time between readings shorter and + longer, and the menu says it"
  (check-equal? '("- Faster" "+ Slower (every 1 s)") (map entry '("-" "+")))
  (test-user:press! "+")
  (check-equal? "+ Slower (every 2 s)" (entry "+"))
  (test-user:press! "-")
  (check-equal? 1 (top-test:setting top:interval)))

(test "the last group names the selected process and its nice value"
  (check-equal? "RET Details (none)" (entry "RET"))
  (test-user:press! "ESC n ? RET")
  (check-equal? 1 (length (top-test:elements "top-detail")))
  (let ([pid (top-test:selected-pid)])
    (check-equal? (format "RET Details (~a ~a)" (system-processes:row-comm (system-processes:row pid)) pid) (entry "RET"))))

(test "a filter is typed with the menu closed"
  (test-user:press! "/")
  (check (not (open?)))
  (check (top-test:setting top:filtering?))
  (test-user:press! "C-g"))

(test "the button opens the menu, and ESC closes it"
  (test-user:click-element! (top-test:button "Menu"))
  (check (open?))
  (test-user:press! "ESC")
  (check (not (open?))))
