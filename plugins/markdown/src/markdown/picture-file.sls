(library (markdown picture-file)
  (export read-picture)
  (import (chezscheme) (rich-text picture) (only (host) host-open-regular-file))

  (define chunk-size 65536)

  ;; A pipe with no writer would hold the read for ever and a device never
  ;; ends, so only a regular file is opened; and one that grows as it is
  ;; read is still read no further than the limit.
  (define (read-bytes path most)
    (let ([port (host-open-regular-file path)])
      (and port
           (call-with-port port
             (lambda (port)
               (let-values ([(out extract) (open-bytevector-output-port)])
                 (let ([chunk (make-bytevector chunk-size)])
                   (let loop ([size 0])
                     (let ([n (get-bytevector-n! port chunk 0 chunk-size)])
                       (cond
                         [(eof-object? n) (extract)]
                         [(fx> (fx+ size n) most) 'too-large]
                         [else (put-bytevector out chunk 0 n) (loop (fx+ size n))]))))))))))

  ;; The picture's type, width, height and bytes, or why there is none: a
  ;; name says nothing of what a file holds.
  (define (read-picture path most)
    (let ([bytes (guard (c [(i/o-file-does-not-exist-error? c) #f] [(i/o-error? c) 'unreadable]) (read-bytes path most))])
      (cond
        [(eq? bytes 'too-large) (format "larger than ~:d bytes" most)]
        [(eq? bytes 'unreadable) "cannot be read"]
        [(not bytes) "no such file"]
        [else
         (let-values ([(type width height) (picture-facts bytes)])
           (cond
             [(not width) "not a PNG, JPEG, GIF or WebP picture"]
             [(not (picture-points-fit? (* width height) 0)) "too many pixels"]
             [else (list type width height bytes)]))]))))
