#!tuna
(plugin (remote-test building))
(import (test-runner) (buffers) (document) (processes) (runs) (remote-test) (processes-test holding))

;; A build of some seconds on the pretended computer.
(define (start!)
  (runs:start "*build*" "i=1; while [ $i -le 40 ]; do echo line $i; i=$((i + 1)); sleep .1; done; exit 3"
    (processes:options [directory (string-append "/ssh:box:" remote-test:box "/")])))

;; Saved data is written by a thread, which a busy disk may hold up for
;; seconds, and counts once its .new file has been renamed. runs and
;; processes each save the build's id.
(define (wait-until-saved!)
  (test-runner:wait-until
    (lambda ()
      (let-values ([(status out errors) (processes:run "grep" (list "-rlE" "--exclude=*.new" "/ssh:box:/[0-9a-f]{16}" (string-append (getenv "HOME") "/.local/share/tuna/")))])
        (= 2 (length (filter (lambda (b) (= b 10)) (bytevector->u8-list out))))))))

(define output (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 40))))

(define (%text) (let ([b (buffers:find "*build*")]) (if b (document:text (buffers:document b)) "")))

(define (%index text part from)
  (let ([n (string-length part)])
    (let loop ([i from])
      (cond
        [(> (+ i n) (string-length text)) #f]
        [(string=? part (substring text i (+ i n))) i]
        [else (loop (+ i 1))]))))

(define (holds? part) (and (%index (%text) part 0) #t))

(define (ended)
  (test-runner:wait-until (lambda () (let ([b (buffers:find "*build*")]) (and b (runs:status b)))))
  (runs:status (buffers:find "*build*")))

;; What the run wrote, without its header and footer.
(define (shown)
  (let* ([text (%text)] [start (+ (%index text "; exit 3\n" 0) 9)])
    (substring text start (+ (%index text "\n\nRun " start) 1))))

;; Its holder does not answer in time once its server has ended.
(define (lose!)
  (test-runner:wait-until (lambda () (holds? "line 5\n")))
  (let* ([b (buffers:find "*build*")] [holder (processes-test/holding:parent (processes:pid (runs:process b)))])
    (processes-test/holding:stop-until-continued! holder)
    (test-runner:reports-during
      (lambda ()
        (remote-test:kill-server!)
        (test-runner:wait-until (lambda () (runs:status b)))))
    (processes-test/holding:continue! holder)))
