#!tuna
(import (test) (test-user) (echo-area) (buffers) (views) (files) (chez-scheme) (auto-mode) (eval) (eval-test))

(define (message) (echo-area:current-message))

(define (reports keys) (map cadr (eval-test:reports-during (lambda () (test-user:press! keys)))))

(define form
  "(plugin habits
  (define %count (list 0))
  (define step 1)
  (define (bump)
    (set-car! %count (+ (car %count) step))
    (car %count)))
(import (habits))
(define (caller) (habits:bump))
")

(define scratch (eval-test:scheme-buffer! "scratch" form))

(test "C-M-x inside a plugin form evaluates the whole form until the plugin has run"
  (eval-test:at! scratch "(car %count) step" 3)
  (check-equal? '() (reports "C-M-x"))
  (check-equal? "Made (habits); (import (habits)) runs it" (message))
  (check-equal? '() (reports "C-c C-k"))
  (check-equal? "Evaluated the scratch buffer" (message))
  (check-equal? '(1 2) (list (eval:eval-text "(caller)") (eval:eval-text "(caller)"))))

(test "C-M-x inside the form of a plugin that has run changes the procedure at point, and its state stays"
  (eval-test:replace! scratch "(+ (car %count) step)" "(* 10 (car %count))")
  (eval-test:at! scratch "(* 10" 2)
  (check-equal? '() (reports "C-M-x"))
  (check-equal? '("bump" 20) (list (message) (eval:eval-text "(caller)"))))

(test "C-c C-r on a plugin's own form evaluates it in the plugin"
  (eval-test:replace! scratch "(* 10" "(* 3")
  (eval-test:at! scratch "(define (bump)" 0)
  (eval-test:mark-at! scratch "(car %count)))\n(import" 13)
  (check-equal? '() (reports "C-c C-r"))
  (check-equal? 60 (eval:eval-text "(caller)")))

(test "a plugin's value changes when its whole form is evaluated again, which starts its state afresh"
  (eval-test:replace! scratch "step 1" "step 5")
  (eval-test:replace! scratch "(* 3 (car %count))" "(+ (car %count) step)")
  (eval-test:at! scratch "step 5" 0)
  (check-equal? '("~s is a value, syntax or import of module ~s; evaluate its whole plugin form again to apply it") (reports "C-M-x"))
  (check-equal? '() (reports "C-c C-k"))
  (check-equal? 5 (eval:eval-text "(caller)")))

(define headed (eval-test:scheme-buffer! "headed" "#!tuna\n(plugin headed)\n(define (word) 'one)\n"))

(test "C-c C-k in a buffer that starts with (plugin name) makes it that plugin, and C-M-x then changes it"
  (eval-test:at! headed "'one" 0)
  (check-equal? '("the plugin this buffer makes has not run; evaluate the buffer and import it first") (reports "C-M-x"))
  (check-equal? '() (reports "C-c C-k"))
  (check-equal? "Made (headed); (import (headed)) runs it" (message))
  (check-equal? 'one (eval:eval-text "(import (headed)) (headed:word)"))
  (eval-test:replace! headed "'one" "'two")
  (eval-test:at! headed "'two" 0)
  (check-equal? '() (reports "C-M-x"))
  (check-equal? 'two (eval:eval-text "(headed:word)"))
  (eval-test:replace! headed "'two" "'three")
  (check-equal? '() (reports "C-c C-k"))
  (check-equal? 'three (eval:eval-text "(headed:word)")))

(define (text-of name) (string-append "#!tuna\n(plugin " name ")\n(define %said '())\n(define (word) (set! %said (cons 'one %said)) (car %said))\n"))

(test "in a plugin's file C-M-x and C-c C-k change its procedures, those that use assigned state too"
  (eval-test:write-file! ".config/tuna/lib/filed.sls" (text-of "filed"))
  (check-equal? 'one (eval:eval-text "(import (filed)) (filed:word)"))
  (let ([file (eval-test:show! (files:visit (eval-test:home-path ".config/tuna/lib/filed.sls")))])
    (eval-test:replace! file "(car %said)" "%said")
    (eval-test:at! file "(cons 'one" 0)
    (check-equal? '() (reports "C-M-x"))
    (check-equal? '(one one) (eval:eval-text "(filed:word)"))
    (eval-test:replace! file "(cons 'one" "(cons 'two")
    (files:save-buffer file)
    (check-equal? '() (reports "C-c C-k"))
    (check-equal? "Evaluated 1 definition in (filed); not evaluated: %said, which applies when Tuna restarts" (message))
    (check-equal? '(two one one) (eval:eval-text "(filed:word)"))))

(test "in the configuration's file C-M-x and C-c C-k override a plugin's procedure"
  (eval-test:write-file! ".config/tuna/init.ss" "#!tuna\n(define (filed:word) 'overridden)\n")
  (let ([file (eval-test:show! (files:visit (eval-test:home-path ".config/tuna/init.ss")))])
    (check-equal? '() (reports "C-c C-k"))
    (check-equal? 'overridden (eval:eval-text "(filed:word)"))
    (eval-test:replace! file "'overridden" "'again")
    (eval-test:at! file "'again" 0)
    (check-equal? '() (reports "C-M-x"))
    (check-equal? 'again (eval:eval-text "(filed:word)"))))

(test "a script loses the forms that fail and those after a missing bracket"
  (eval-test:write-file! "script.ss" "#!tuna\n(define a 1)\n(car a)\n(define b 2)\n(plugin from-script (define (f) 'made))\n(import (from-script))\n(define c (from-script:f))\n(define d (list 1)\n")
  (eval-test:show! (files:visit (eval-test:home-path "script.ss")))
  (check-equal? '("~s is not a pair" "unexpected end-of-file reading ~a") (reports "C-c C-k"))
  (check-equal? '(1 2 made) (eval:eval-text "(list a b c)")))
