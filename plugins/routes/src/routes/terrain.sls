#!tuna
(plugin (routes terrain))
(import (options) (libcurl) (only (plugins installs) call-off-main) (only (plugins files) make-folders!))

(options:define-option address "https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{z}/{x}/{y}.png" string?
  "Where the terrain tiles of heights are downloaded from, {z}, {x} and {y} standing for a tile's; they are Amazon's open terrain tiles in the terrarium encoding.")

;; Tiles at this level are some 15 m a point at 40 degrees, finer than the
;; heights they come from.
(define %level 13)
(define %side 256)

;; The running program exports the zlib that Chez is built with, which reads
;; what a PNG holds; nothing else here does.
(define %uncompress
  (begin
    (load-shared-object #f)
    (foreign-procedure "uncompress" (u8* u8* u8* unsigned-long) int)))

(define (%inflate bytes size)
  (let ([out (make-bytevector size)] [length (make-bytevector 8 0)])
    (bytevector-u64-native-set! length 0 size)
    (unless (and (eqv? 0 (%uncompress out length bytes (bytevector-length bytes)))
                 (= (bytevector-u64-native-ref length 0) size))
      (errorf 'routes/terrain "a terrain tile is damaged"))
    out))

(define (%word bytes i) (bytevector-u32-ref bytes i (endianness big)))

(define (%paeth a b c)
  (let* ([p (fx- (fx+ a b) c)] [pa (fxabs (fx- p a))] [pb (fxabs (fx- p b))] [pc (fxabs (fx- p c))])
    (cond [(and (fx<= pa pb) (fx<= pa pc)) a] [(fx<= pb pc) b] [else c])))

;; A tile as a flvector of heights in metres, row after row.
(define (%decode png)
  (unless (and (> (bytevector-length png) 33) (= (%word png 0) #x89504E47))
    (errorf 'routes/terrain "a terrain tile is not a PNG"))
  (let ([width (%word png 16)] [height (%word png 20)]
        [depth (bytevector-u8-ref png 24)] [kind (bytevector-u8-ref png 25)])
    (unless (and (= width %side) (= height %side) (= depth 8) (memv kind '(2 6))
                 (= (bytevector-u8-ref png 28) 0))
      (errorf 'routes/terrain "a terrain tile of a shape not known"))
    (let*-values ([(size) (if (= kind 2) 3 4)]
                  [(data)
                   (let-values ([(out take) (open-bytevector-output-port)])
                     (let chunk ([at 8])
                       (when (< (+ at 8) (bytevector-length png))
                         (let ([length (%word png at)] [type (%word png (+ at 4))])
                           (when (= type #x49444154)
                             (put-bytevector out png (+ at 8) length))
                           (chunk (+ at 12 length)))))
                     (take))])
      (let* ([row (* width size)]
             [raw (%inflate data (* height (+ row 1)))]
             [lines (make-bytevector (* height row) 0)]
             [heights (make-flvector (* width height))])
        (do ([y 0 (fx+ y 1)]) ((fx= y height))
          (let ([filter (bytevector-u8-ref raw (fx* y (fx+ row 1)))])
            (do ([x 0 (fx+ x 1)]) ((fx= x row))
              (let* ([at (fx+ (fx* y row) x)]
                     [left (if (fx>= x size) (bytevector-u8-ref lines (fx- at size)) 0)]
                     [up (if (fx> y 0) (bytevector-u8-ref lines (fx- at row)) 0)]
                     [corner (if (and (fx>= x size) (fx> y 0)) (bytevector-u8-ref lines (fx- at (fx+ row size))) 0)])
                (bytevector-u8-set! lines at
                  (fxand 255
                    (fx+ (bytevector-u8-ref raw (fx+ (fx* y (fx+ row 1)) x 1))
                      (case filter
                        [(0) 0]
                        [(1) left]
                        [(2) up]
                        [(3) (fxquotient (fx+ left up) 2)]
                        [(4) (%paeth left up corner)]
                        [else (errorf 'routes/terrain "a terrain tile with an unknown filter")])))))))) 
        (do ([i 0 (fx+ i 1)]) ((fx= i (fx* width height)) heights)
          (let ([at (fx* i size)])
            (flvector-set! heights i
              (- (+ (* 256.0 (bytevector-u8-ref lines at))
                    (bytevector-u8-ref lines (fx+ at 1))
                    (/ (bytevector-u8-ref lines (fx+ at 2)) 256.0))
                 32768.0))))))))

(define (%cache-folder)
  (let ([cache (getenv "XDG_CACHE_HOME")])
    (string-append (if (and cache (> (string-length cache) 0)) cache (string-append (getenv "HOME") "/.cache"))
      "/tuna/routes/terrain")))

(define (%replace text part with)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (cond
        [(> (+ i n) (string-length text)) text]
        [(string=? part (substring text i (+ i n)))
         (string-append (substring text 0 i) with (substring text (+ i n) (string-length text)))]
        [else (loop (+ i 1))]))))

(define %tiles (make-hashtable equal-hash equal?))
(define %mutex (make-mutex))

(define (%download template x y)
  (let ([url (%replace (%replace (%replace template "{z}" (number->string %level)) "{x}" (number->string x)) "{y}" (number->string y))])
    (let ([client #f])
      (dynamic-wind
        (lambda () (unless client (set! client (make-http-client))))
        (lambda ()
          (call-off-main
            (lambda ()
              (let ([response (http-request client "GET" url '(("User-Agent" . "Tuna (https://github.com/tunaverse/tuna)")) #f
                                (http-options [connect-timeout 10000] [timeout 30000]))])
                (and (= (http-response-status response) 200) (http-response-body response))))))
        (lambda () (http-client-close! client))))))

;; The tile at X and Y, or #f when it cannot be had. One asked for is kept on
;; disk, so a stretch already made has its heights without the network.
(define (%tile template x y)
  (or (with-mutex %mutex (hashtable-ref %tiles (cons x y) #f))
      (guard (c [(or (i/o-error? c) (and (who-condition? c) (eq? (condition-who c) 'routes/terrain))) #f])
        (let* ([folder (%cache-folder)]
               [file (format "~a/~a-~a-~a.png" folder %level x y)]
               [kept? (file-exists? file)]
               [bytes (if kept?
                          (call-with-port (open-file-input-port file) get-bytevector-all)
                          (%download template x y))])
          (and bytes
               (let ([heights (%decode bytes)])
                 (unless kept?
                   (make-folders! folder)
                   (let ([part (format "~a.~a" file (get-thread-id))])
                     (call-with-port (open-file-output-port part (file-options no-fail)) (lambda (p) (put-bytevector p bytes)))
                     (rename-file part file)))
                 (with-mutex %mutex
                   (when (>= (hashtable-size %tiles) 64) (hashtable-clear! %tiles))
                   (hashtable-set! %tiles (cons x y) heights))
                 heights))))))

(define (%height template longitude latitude missed)
  (let* ([scale (* (expt 2 %level) %side)]
         [radians (/ (* latitude (acos -1.0)) 180.0)]
         [x (- (* scale (/ (+ longitude 180.0) 360.0)) 0.5)]
         [y (- (* scale (/ (- 1.0 (/ (asinh (tan radians)) (acos -1.0))) 2.0)) 0.5)]
         [left (exact (floor x))] [top (exact (floor y))]
         [right-share (- x left)] [bottom-share (- y top)]
         [value (lambda (px py)
                  (let* ([px (mod px scale)] [py (max 0 (min (- scale 1) py))]
                         [key (cons (div px %side) (div py %side))]
                         [tile (and (not (hashtable-contains? missed key)) (%tile template (car key) (cdr key)))])
                    (cond
                      [tile (flvector-ref tile (+ (* (mod py %side) %side) (mod px %side)))]
                      [else (hashtable-set! missed key #t) +nan.0])))])
    (+ (* (- 1 bottom-share) (+ (* (- 1 right-share) (value left top)) (* right-share (value (+ left 1) top))))
       (* bottom-share (+ (* (- 1 right-share) (value left (+ top 1))) (* right-share (value (+ left 1) (+ top 1))))))))

(define (heights longitude latitude)
  "Returns the height in metres of the ground at each position of the flvectors LONGITUDE and LATITUDE, +nan.0 where it cannot be had."
  (let ([template (address)])
    (call-off-main
      (lambda ()
        (let ([missed (make-hashtable equal-hash equal?)]
              [out (make-flvector (flvector-length longitude))])
          (do ([i 0 (+ i 1)]) ((= i (flvector-length out)) out)
            (flvector-set! out i (%height template (flvector-ref longitude i) (flvector-ref latitude i) missed))))))))
