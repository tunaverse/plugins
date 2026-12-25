#!tuna
(plugin (activities-fit-test files))

(define %fit-epoch 631065600)

;; type: (base-byte size)
(define %types '((enum #x00 1) (sint8 #x01 1) (uint8 #x02 1) (string #x07 #f) (uint16 #x84 2) (sint32 #x85 4) (uint32 #x86 4)))

(define (%time v) (- v %fit-epoch))
(define (%degrees v) (exact (round (* v (/ 2147483648 180)))))
(define (%scaled scale) (lambda (v) (exact (round (* v scale)))))
(define (%altitude v) (exact (round (* 5 (+ v 500)))))
(define (%same v) v)

;; name: (global-number (field number type encode) ...)
(define %messages
  `((file-id 0 (manufacturer 1 uint16 ,%same) (product-name 8 string ,%same))
    (session 18
      (timestamp 253 uint32 ,%time) (start-time 2 uint32 ,%time) (sport 5 enum ,%same) (sub-sport 6 enum ,%same)
      (elapsed 7 uint32 ,(%scaled 1000)) (timer 8 uint32 ,(%scaled 1000)) (distance 9 uint32 ,(%scaled 100))
      (calories 11 uint16 ,%same) (heart-rate 16 uint8 ,%same) (ascent 22 uint16 ,%same))
    (lap 19 (start-time 2 uint32 ,%time) (elapsed 7 uint32 ,(%scaled 1000)) (distance 9 uint32 ,(%scaled 100)))
    (record 20
      (timestamp 253 uint32 ,%time) (lat 0 sint32 ,%degrees) (long 1 sint32 ,%degrees) (altitude 2 uint16 ,%altitude)
      (heart-rate 3 uint8 ,%same) (cadence 4 uint8 ,%same) (distance 5 uint32 ,(%scaled 100)))
    (event 21 (timestamp 253 uint32 ,%time) (event 0 enum ,%same) (event-type 1 enum ,%same))
    (activity 34 (timestamp 253 uint32 ,%time) (local-timestamp 5 uint32 ,%time))))

(define (%crc bytes)
  (let loop ([i 0] [c 0])
    (if (= i (bytevector-length bytes))
        c
        (let bit ([c (bitwise-xor c (bytevector-u8-ref bytes i))] [k 0])
          (if (< k 8)
              (bit (if (odd? c) (bitwise-xor (bitwise-arithmetic-shift-right c 1) #xa001) (bitwise-arithmetic-shift-right c 1)) (+ k 1))
              (loop (+ i 1) c))))))

(define (%integer value size)
  (let ([out (make-bytevector size)])
    (bytevector-uint-set! out 0 (mod value (expt 256 size)) (endianness little) size)
    out))

(define (%bytes . parts)
  (let-values ([(out take) (open-bytevector-output-port)])
    (let put ([x parts])
      (cond
        [(bytevector? x) (put-bytevector out x)]
        [(pair? x) (put (car x)) (put (cdr x))]
        [(null? x) (void)]
        [else (put-u8 out x)]))
    (take)))

(define (%message m)
  (let* ([spec (cdr (assq (car m) %messages))]
         [fields (map (lambda (f)
                        (let* ([info (cdr (assq (car f) (cdr spec)))]
                               [type (assq (cadr info) %types)]
                               [value ((caddr info) (cdr f))]
                               [bytes (if (eq? (cadr info) 'string)
                                          (%bytes (string->utf8 value) 0)
                                          (%integer value (caddr type)))])
                          (list (car info) (cadr type) bytes)))
                   (cdr m))])
    (%bytes
      #x40 0 0 (%integer (car spec) 2) (length fields)
      (map (lambda (f) (list (car f) (bytevector-length (caddr f)) (cadr f))) fields)
      0 (map caddr fields))))

(define (bytes messages)
  (let* ([body (%bytes (map %message messages))]
         [start (%bytes 14 #x20 (%integer 2132 2) (%integer (bytevector-length body) 4) (string->utf8 ".FIT"))]
         [head (%bytes start (%integer (%crc start) 2))]
         [whole (%bytes head body)])
    (%bytes whole (%integer (%crc whole) 2))))

(define (write! path messages)
  (call-with-port (open-file-output-port path (file-options no-fail))
    (lambda (p) (put-bytevector p (bytes messages))))
  path)

(define (path name) (string-append (getenv "HOME") "/" name))
