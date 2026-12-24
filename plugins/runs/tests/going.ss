#!tuna
(import (tuna) (test) (test-user) (buffers) (views) (layout) (ui) (commands) (keys) (processes) (runs) (runs-test) (timers) (tables) (status-bar))

(define (shown) (ui:segment-content runs:going (test-user:client)))

(define (start! name) (runs:start name "sleep 300" runs-test:home))

(define (clock-form? text name)
  (let ([n (string-length name)])
    (and (string? text) (> (string-length text) n) (string=? (substring text 0 n) name)
         (for-all (lambda (c) (or (char-numeric? c) (memv c '(#\: #\space)))) (string->list (substring text n (string-length text)))))))

(define (click!) (commands:run (keys:lookup-in (list runs:going-keymap) "<mouse-1>")))

(test "runs:going says nothing with no run going, one's name and time, and how many when there are more"
  (check-equal? #f (shown))
  (start! "*one*")
  (check (clock-form? (shown) "*one* "))
  (start! "*two*")
  (check-equal? "2 running" (shown)))

(test "a click shows the newest run that no view shows, then the next"
  (click!)
  (check (layout:find-view (buffers:find "*two*")))
  (check-equal? #f (layout:find-view (buffers:find "*one*")))
  (layout:switch-to-buffer (buffers:find "*two*"))
  (click!)
  (check (layout:find-view (buffers:find "*one*"))))

(test "a run that ended is not counted"
  (runs:stop (buffers:find "*one*"))
  (check (clock-form? (shown) "*two* "))
  (runs:stop (buffers:find "*two*"))
  (check-equal? #f (shown)))

(define draws 0)

(advice-add! layout:screen (lambda (screen client) (set! draws (+ draws 1)) (screen client)))

(define (draws-after seconds)
  (set! draws 0)
  (timers:advance! seconds)
  (test-user:settle)
  draws)

(test "a drawn time redraws each second, and no more once it is not drawn"
  (timers:hold-clock!)
  (runs:start "*one*" "sleep 300" runs-test:home)
  (tables:set! status-bar:segments runs:going (status-bar:right 10))
  (test-user:settle)
  (let ([idle (draws-after 0)])
    (check (> (draws-after 1.1) idle))
    (check (> (draws-after 1.1) idle))
    (tables:remove! status-bar:segments runs:going)
    (test-user:settle)
    (draws-after 1.1)
    (check-equal? idle (draws-after 1.1)))
  (runs:stop (buffers:find "*one*"))
  (timers:release-clock!))
