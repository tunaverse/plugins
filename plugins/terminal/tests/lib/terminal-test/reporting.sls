#!tuna
(plugin (terminal-test reporting))
(import (test-runner) (buffers) (terminal) (terminal-test))

(define %digits "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(define (%base64 text)
  (let* ([bytes (string->utf8 text)] [n (bytevector-length bytes)])
    (define (byte i) (if (fx< i n) (bytevector-u8-ref bytes i) 0))
    (let loop ([i 0] [acc '()])
      (if (fx>= i n)
          (apply string-append (reverse acc))
          (let ([bits (+ (* 65536 (byte i)) (* 256 (byte (+ i 1))) (byte (+ i 2)))])
            (define (digit place) (string (string-ref %digits (mod (div bits place) 64))))
            (loop (+ i 3)
                  (cons (string-append (digit 262144) (digit 4096)
                          (if (< (+ i 1) n) (digit 64) "") (if (< (+ i 2) n) (digit 1) ""))
                        acc)))))))

;; The keys are OSC 7501's; title and msg are given as their text.
(define (report . pairs)
  (string-append "\x1b;]7501;"
    (fold-left
      (lambda (acc pair)
        (string-append acc (if (string=? acc "") "" ":") (symbol->string (car pair)) "="
          (if (memq (car pair) '(title msg)) (%base64 (cdr pair)) (cdr pair))))
      "" pairs)
    "\x1b;\\"))

(define (state name . pairs) (apply report (cons 'state name) pairs))

;; A program that writes back what it is sent, so a test says what the
;; terminal's program writes, byte for byte.
(define (speaker . name)
  (let ([t (terminal:start '("sh" "-c" "stty raw -echo; printf ready; exec cat") #f (and (pair? name) (car name)))])
    (terminal-test:wait-for t "ready")
    t))

(define %said 0)

;; The program's words are told once the mark after them is on the screen.
(define (say! t . texts)
  (set! %said (+ %said 1))
  (let ([mark (format "<~a>" %said)])
    (terminal:send! t (string-append (apply string-append texts) "\x1b;[H" mark))
    (terminal-test:wait-for t mark)))

(define (facts r)
  (list (terminal:report-id r) (terminal:report-state r) (terminal:report-kind r) (terminal:report-progress r)
        (terminal:report-title r) (terminal:report-message r)))

(define (states t)
  (map (lambda (r) (cons (terminal:report-id r) (terminal:report-state r))) (terminal:reports t)))

(define (nanoseconds time) (and time (+ (* 1000000000 (time-second time)) (time-nanosecond time))))

(define (now) (nanoseconds (current-time 'time-utc)))

(define (wait-for-states t expected)
  (test-runner:wait-for-value expected (lambda () (states t))))
