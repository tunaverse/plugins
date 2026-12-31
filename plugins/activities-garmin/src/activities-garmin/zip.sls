#!tuna
(plugin (activities-garmin zip))
(import)

;; Read from the central directory: a zip written as a stream leaves the
;; sizes in its local headers 0.

(define %most-bytes (* 256 1024 1024))

(define (%damaged) (errorf 'activities-garmin "the zip file is damaged"))

(define (%u16 bytes at)
  (unless (<= (+ at 2) (bytevector-length bytes)) (%damaged))
  (bytevector-u16-ref bytes at (endianness little)))

(define (%u32 bytes at)
  (unless (<= (+ at 4) (bytevector-length bytes)) (%damaged))
  (bytevector-u32-ref bytes at (endianness little)))

(define (%slice bytes from length)
  (unless (<= (+ from length) (bytevector-length bytes)) (%damaged))
  (let ([out (make-bytevector length)])
    (bytevector-copy! bytes from out 0 length)
    out))

;; The record that ends the directory, which a comment of at most 65535 bytes
;; may follow.
(define (%end-record bytes)
  (let ([n (bytevector-length bytes)])
    (let loop ([at (- n 22)])
      (cond
        [(or (< at 0) (< at (- n 22 65535))) (%damaged)]
        [(and (= (%u32 bytes at) #x06054b50) (= (+ at 22 (%u16 bytes (+ at 20))) n)) at]
        [else (loop (- at 1))]))))

;; An entry's deflated bytes, its CRC and its size are what gzip holds, which
;; activities reads already.
(define (%gzip raw crc size)
  (let* ([n (bytevector-length raw)]
         [out (make-bytevector (+ 18 n) 0)])
    (bytevector-copy! #vu8(#x1f #x8b 8 0 0 0 0 0 0 #xff) 0 out 0 10)
    (bytevector-copy! raw 0 out 10 n)
    (bytevector-u32-set! out (+ 10 n) crc (endianness little))
    (bytevector-u32-set! out (+ 14 n) size (endianness little))
    out))

(define (%entry bytes at directory)
  (unless (= (%u32 bytes at) #x02014b50) (%damaged))
  (let ([flags (%u16 bytes (+ at 8))]
        [method (%u16 bytes (+ at 10))]
        [crc (%u32 bytes (+ at 16))]
        [packed (%u32 bytes (+ at 20))]
        [size (%u32 bytes (+ at 24))]
        [name-length (%u16 bytes (+ at 28))]
        [local (%u32 bytes (+ at 42))])
    (unless (= (%u32 bytes local) #x04034b50) (%damaged))
    (let ([data (+ local 30 (%u16 bytes (+ local 26)) (%u16 bytes (+ local 28)))])
      (unless (<= (+ data packed) directory) (%damaged))
      (when (> size %most-bytes) (errorf 'activities-garmin "the file is larger than 256 MB"))
      (when (odd? flags) (errorf 'activities-garmin "the zip file is encrypted"))
      (cons (let ([name (%slice bytes (+ at 46) name-length)])
              (guard (c [#t (%damaged)]) (utf8->string name)))
        (lambda ()
          (case method
            [(0)
             (unless (= packed size) (%damaged))
             (%slice bytes data size)]
            [(8) (%gzip (%slice bytes data packed) crc size)]
            [else (errorf 'activities-garmin "the zip file is packed in a way Tuna does not read")]))))))

(define (entries bytes)
  "Returns the entries of the zip file BYTES, each a pair of its name and a thunk that returns its content, gzipped when it was deflated."
  (let* ([end (%end-record bytes)]
         [count (%u16 bytes (+ end 10))]
         [directory (%u32 bytes (+ end 16))])
    (unless (<= (+ directory (%u32 bytes (+ end 12))) end) (%damaged))
    (let loop ([at directory] [left count] [found '()])
      (if (= left 0)
          (reverse found)
          (loop (+ at 46 (%u16 bytes (+ at 28)) (%u16 bytes (+ at 30)) (%u16 bytes (+ at 32)))
            (- left 1)
            (cons (%entry bytes at directory) found))))))
