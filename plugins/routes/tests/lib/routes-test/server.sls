(library (routes-test server)
  (export start-stand-in stand-in-stop! stand-in-url stand-in-asked stand-in-searched stand-in-hold! stand-in-release!)
  (import (chezscheme) (h2o))

  ;; Stands in for BRouter, the terrain tiles and Photon. Handlers run on
  ;; the server's threads, which no task owns, so this is a library of plain
  ;; Chez rather than a module of Tuna's.
  (define-record-type stand-in
    (fields (mutable server) port mutex (mutable requests) (mutable holding?) (mutable held) (mutable searched)))

  ;; A position here is in the middle of a lake.
  (define (%lake? lon lat) (and (= lon 6.55) (<= 46.45 lat 46.46)))

  ;; A way from here goes far round.
  (define (%detour? lon lat) (and (= lon 7.5) (= lat 46.0)))

  ;; A way from here starts up a flight of steps.
  (define (%stairs? lon lat) (and (= lon 7.6) (= lat 46.0)))

  (define (%split text separator)
    (let loop ([i 0] [start 0] [out '()])
      (cond
        [(= i (string-length text)) (reverse (cons (substring text start i) out))]
        [(char=? (string-ref text i) separator) (loop (+ i 1) (+ i 1) (cons (substring text start i) out))]
        [else (loop (+ i 1) start out)])))

  (define (%lonlats text)
    (map (lambda (pair)
           (let ([parts (%split pair #\,)])
             (cons (string->number (car parts)) (string->number (cadr parts)))))
      (%split text #\|)))

  (define (%point p height) (format "[~a,~a,~a]" (car p) (cdr p) height))

  (define (%row p tags)
    (format "[\"~a\",\"~a\",\"0\",\"0\",\"0\",\"0\",\"0\",\"0\",\"0\",\"~a\",\"\",\"0\",\"0\"]"
      (exact (round (* (car p) 1000000))) (exact (round (* (cdr p) 1000000))) tags))

  ;; A steady slope up to the north, which no smoothing of heights takes for
  ;; noise.
  (define (%ground p) (+ 100.0 (/ (round (* 10 (* 1000 (- (cdr p) 40)))) 10)))

  ;; A way of two segments, a gravel path and then an asphalt street.
  (define (%way from to)
    (let ([middle (cons (/ (round (* 500000 (+ (car from) (car to)))) 1000000.0)
                        (+ (/ (round (* 500000 (+ (cdr from) (cdr to)))) 1000000.0)
                           (if (%detour? (car from) (cdr from)) 0.05 0)))])
      (format "{\"type\":\"FeatureCollection\",\"features\":[{\"type\":\"Feature\",\"properties\":{\"track-length\":\"100\",\"filtered ascend\":\"10\",\"messages\":[[\"Longitude\",\"Latitude\",\"Elevation\",\"Distance\",\"CostPerKm\",\"ElevCost\",\"TurnCost\",\"NodeCost\",\"InitialCost\",\"WayTags\",\"NodeTags\",\"Time\",\"Energy\"],~a,~a]},\"geometry\":{\"type\":\"LineString\",\"coordinates\":[~a,~a,~a]}}]}"
        (%row middle (if (%stairs? (car from) (cdr from)) "highway=steps" "highway=path surface=gravel"))
        (%row to "highway=residential surface=asphalt")
        (%point from (%ground from)) (%point middle (%ground middle)) (%point to (%ground to)))))

  (define (%engine s)
    (lambda (request)
      (let* ([query (query->alist (request-query request))]
             [value (lambda (key) (cond [(assoc key query) => cdr] [else #f]))]
             [places (%lonlats (value "lonlats"))]
             [mode (value "engineMode")])
        (with-mutex (stand-in-mutex s)
          (stand-in-requests-set! s (cons (cons (value "profile") places) (stand-in-requests s))))
        (cond
          [mode (let ([p (car places)])
                  (response 200 '() (format "{\"features\":[{\"geometry\":{\"type\":\"Point\",\"coordinates\":[~a,~a,7.0]}}]}"
                                      (+ (car p) 0.01) (cdr p))))]
          [(%lake? (car (car places)) (cdr (car places))) (response 400 '() "from-position not mapped in existing datafile\n")]
          [(%lake? (car (cadr places)) (cdr (cadr places))) (response 400 '() "to-position not mapped in existing datafile\n")]
          [else
           (let ([body (%way (car places) (cadr places))])
             (with-mutex (stand-in-mutex s)
               (if (stand-in-holding? s)
                   (let ([stream (make-stream)])
                     (stand-in-held-set! s (cons (cons stream body) (stand-in-held s)))
                     (stream-response 200 '() stream))
                   (response 200 '() body))))]))))

  (define (%word n)
    (let ([out (make-bytevector 4)])
      (bytevector-u32-set! out 0 n (endianness big))
      out))

  (define (%chunk out type data)
    (put-bytevector out (%word (bytevector-length data)))
    (put-bytevector out (string->utf8 type))
    (put-bytevector out data)
    (put-bytevector out (%word 0)))

  ;; A zlib stream of stored blocks, which needs no compressor.
  (define (%zlib bytes)
    (let-values ([(out take) (open-bytevector-output-port)])
      (put-bytevector out #vu8(#x78 #x01))
      (let block ([at 0])
        (let* ([n (min 65535 (- (bytevector-length bytes) at))]
               [last? (= (+ at n) (bytevector-length bytes))])
          (put-u8 out (if last? 1 0))
          (put-u8 out (mod n 256))
          (put-u8 out (div n 256))
          (put-u8 out (mod (- 65535 n) 256))
          (put-u8 out (div (- 65535 n) 256))
          (put-bytevector out bytes at n)
          (unless last? (block (+ at n)))))
      (let adler ([i 0] [a 1] [b 0])
        (if (< i (bytevector-length bytes))
            (let ([a (mod (+ a (bytevector-u8-ref bytes i)) 65521)])
              (adler (+ i 1) a (mod (+ b a) 65521)))
            (put-bytevector out (%word (+ (* b 65536) a)))))
      (take)))

  ;; A terrarium tile of ground 1234.5 m high: red 132, green 210, blue 128,
  ;; the first row filtered by its left, the others by the row above.
  (define (%tile)
    (let* ([row (+ 1 (* 256 3))]
           [raw (make-bytevector (* 256 row) 0)])
      (bytevector-u8-set! raw 0 1)
      (bytevector-u8-set! raw 1 132)
      (bytevector-u8-set! raw 2 210)
      (bytevector-u8-set! raw 3 128)
      (do ([y 1 (+ y 1)]) ((= y 256)) (bytevector-u8-set! raw (* y row) 2))
      (let-values ([(out take) (open-bytevector-output-port)])
        (put-bytevector out #vu8(#x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a))
        (let-values ([(header take-header) (open-bytevector-output-port)])
          (put-bytevector header (%word 256))
          (put-bytevector header (%word 256))
          (put-bytevector header #vu8(8 2 0 0 0))
          (%chunk out "IHDR" (take-header)))
        (%chunk out "IDAT" (%zlib raw))
        (%chunk out "IEND" (bytevector))
        (take))))

  (define (%terrain s)
    (let ([tile (%tile)])
      (lambda (request) (response 200 '(("content-type" . "image/png")) tile))))

  (define (%photon s)
    (lambda (request)
      (with-mutex (stand-in-mutex s)
        (stand-in-searched-set! s (query->alist (request-query request))))
      (response 200 '()
        "{\"features\":[{\"properties\":{\"name\":\"Faulhorn\",\"city\":\"Grindelwald\",\"country\":\"Schweiz\",\"osm_value\":\"peak\"},\"geometry\":{\"type\":\"Point\",\"coordinates\":[8.001,46.675]}}]}")))

  (define (start-stand-in)
    (let try ([tries 0])
      (let* ([port (+ 20000 (random 30000))]
             [s (make-stand-in #f port (make-mutex) '() #f '() #f)])
        (guard (c [(and (< tries 100) (format-condition? c)
                        (equal? "cannot listen on ~a port ~a: ~a" (condition-message c)))
                   (try (+ tries 1))])
          (stand-in-server-set! s
            (start-server (list (http-listener "127.0.0.1" port))
              (list (make-host '("localhost")
                      (list (route "/brouter" (loop-handler (%engine s)))
                            (route "/terrain/" (loop-handler (%terrain s)))
                            (route "/api" (loop-handler (%photon s))))))
              (server-options [http1-request-io-timeout 600000])))
          s))))

  (define (stand-in-url s) (format "http://127.0.0.1:~a" (stand-in-port s)))

  (define (stand-in-asked s)
    (with-mutex (stand-in-mutex s)
      (let ([asked (reverse (stand-in-requests s))])
        (stand-in-requests-set! s '())
        asked)))

  (define (stand-in-hold! s) (with-mutex (stand-in-mutex s) (stand-in-holding?-set! s #t)))

  (define (stand-in-release! s)
    (for-each (lambda (held)
                (stream-send! (car held) (string->utf8 (cdr held)))
                (stream-close! (car held)))
      (with-mutex (stand-in-mutex s)
        (let ([held (stand-in-held s)])
          (stand-in-holding?-set! s #f)
          (stand-in-held-set! s '())
          held))))

  (define (stand-in-stop! s)
    (stand-in-release! s)
    (server-stop! (stand-in-server s))))
