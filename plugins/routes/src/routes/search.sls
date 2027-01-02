#!tuna
(plugin (routes search))
(import (options) (libcurl) (json) (only (plugins installs) call-off-main))

(options:define-option address "https://photon.komoot.io/" string?
  "The Photon server places are searched on. The public one asks for fair use, so it is asked only when a search is made.")

(define (%encode text)
  (let-values ([(out take) (open-string-output-port)])
    (for-each
      (lambda (byte)
        (let ([c (integer->char byte)])
          (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\_ #\. #\~)))
              (put-char out c)
              (format out "%~2,'0X" byte))))
      (bytevector->u8-list (string->utf8 text)))
    (take)))

(define (%value key object) (cond [(assoc key object) => cdr] [else #f]))

(define (%found feature)
  (let* ([properties (%value "properties" feature)]
         [coordinates (%value "coordinates" (%value "geometry" feature))]
         [value (lambda (key) (let ([v (%value key properties)]) (and (string? v) (not (string=? v "")) v)))]
         [street (and (value "street") (string-append (value "street") (if (value "housenumber") (format " ~a" (value "housenumber")) "")))]
         [name (or (value "name") street)]
         [detail (filter values
                   (list (and (value "name") street (not (string=? street name)) street)
                     (or (value "city") (value "county")) (value "state") (value "country")))])
    (and name
         (list (cons 'name name)
               (cons 'detail (if (null? detail) "" (fold-left (lambda (all part) (string-append all ", " part)) (car detail) (cdr detail))))
               (cons 'kind (or (value "osm_value") ""))
               (cons 'position (cons (inexact (vector-ref coordinates 0)) (inexact (vector-ref coordinates 1))))))))

(define (%features path)
  (let ([url (string-append (address) path)])
    ;; A pause of a task on the main thread runs its winders, so the client
    ;; belongs to a thread, which waits for one of its own.
    (call-off-main
      (lambda ()
        (let ([client #f])
          (dynamic-wind
            (lambda () (unless client (set! client (make-http-client))))
            (lambda ()
              (call-off-main
                (lambda ()
                  (let ([response (http-request client "GET" url '(("User-Agent" . "Tuna (https://github.com/tunaverse/tuna)")) #f
                                    (http-options [connect-timeout 10000] [timeout 30000]))])
                    (unless (= (http-response-status response) 200)
                      (errorf 'routes:search "the search service answered ~a" (http-response-status response)))
                    (vector->list (%value "features" (bytevector->json (http-response-body response))))))))
            (lambda () (http-client-close! client))))))))

(define (photon text near)
  "Returns what Photon finds for TEXT, nearest to the position NEAR first unless it is #f, each an association list of name, detail, kind and position."
  (filter values
    (map %found (%features (string-append "api?limit=10&q=" (%encode text)
                             (if near (format "&lon=~a&lat=~a" (car near) (cdr near)) ""))))))

(define (region at)
  "Returns the name of the state, or else the country, the (longitude . latitude) AT is in, or #f where Photon names none."
  (let ([found (%features (format "reverse?limit=1&lon=~a&lat=~a" (car at) (cdr at)))])
    (and (pair? found)
         (let ([properties (%value "properties" (car found))])
           (or (%value "state" properties) (%value "country" properties))))))
