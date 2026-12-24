#!tuna
(plugin (mail-test pictures))
(import (processes) (test-runner) (mail-test maildir))

(define %folder (mail-test/maildir:home "picture-server"))
(define %port #f)

(define (start!)
  (mail-test/maildir:run! "mkdir" "-p" %folder)
  (let ([process (processes:start "python3" (list (string-append (path-parent (module-file '(mail-test pictures))) "/pictures.py") %folder)
                   (processes:line-receiver (lambda (line end) (unless %port (set! %port (string->number line)))))
                   (lambda (status) (void))
                   (processes:options [query-on-exit #f] [separate-stderr #t]))])
    (test-runner:wait-until (lambda () (or %port (processes:status process))) (lambda () (processes:error-output process)))))

(define (address path) (format "http://127.0.0.1:~a~a" %port path))

(define (requests) (mail-test/maildir:split-lines (utf8->string (mail-test/maildir:read-file (string-append %folder "/log")))))

(define (paths) (map (lambda (line) (let loop ([i 0]) (if (char=? (string-ref line i) #\space) (substring line 0 i) (loop (fx+ i 1))))) (requests)))

(define (release-held!) (mail-test/maildir:write-file! (string-append %folder "/release") ""))

(define (bytes . parts)
  (let-values ([(out done) (open-bytevector-output-port)])
    (for-each (lambda (p) (put-bytevector out (if (string? p) (string->utf8 p) p))) parts)
    (done)))

(define (png-start width height padded-length)
  (let ([b (make-bytevector padded-length 0)])
    (bytevector-copy! #vu8(#x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a 0 0 0 13 #x49 #x48 #x44 #x52) 0 b 0 16)
    (bytevector-u32-set! b 16 width (endianness big))
    (bytevector-u32-set! b 20 height (endianness big))
    b))

(define (part type content . headers)
  (bytes "Content-Type: " type "\nContent-Transfer-Encoding: binary\n"
    (apply string-append (map (lambda (h) (string-append h "\n")) headers)) "\n" content))

(define %boundaries 0)

(define (multipart kind . parts)
  (set! %boundaries (fx+ %boundaries 1))
  (let ([boundary (format "b~a" %boundaries)])
    (apply bytes "Content-Type: multipart/" kind "; boundary=" boundary "\n\n"
      (append (apply append (map (lambda (p) (list "--" boundary "\n" p "\n")) parts)) (list "--" boundary "--\n")))))
