(library (markdown anchors)
  (export github-slugs address-parts line-fragment wiki-page-address)
  (import (chezscheme))

  ;; GitHub's anchors follow github-slugger, whose pattern keeps letters,
  ;; marks, numbers, connector punctuation, - and the space.
  (define (github-slug text)
    (let ([out (open-output-string)])
      (string-for-each
        (lambda (c)
          (cond
            [(char=? c #\space) (write-char #\- out)]
            [(or (char=? c #\-) (memq (char-general-category c) '(Lu Ll Lt Lm Lo Mn Mc Me Nd Nl No Pc)))
             (write-char c out)]))
        (string-downcase text))
      (get-output-string out)))

  ;; As github-slugger, a numbered slug already taken is skipped, so a, a
  ;; and a-1 give a, a-1 and a-1-1.
  (define (github-slugs texts)
    (unless (and (list? texts) (for-all string? texts))
      (assertion-violation 'github-slugs "not a list of strings" texts))
    (let ([taken (make-hashtable string-hash string=?)])
      (let loop ([texts texts] [acc '()])
        (if (null? texts)
            (reverse acc)
            (let ([base (github-slug (car texts))])
              (let try ([slug base])
                (if (hashtable-contains? taken slug)
                    (let ([k (fx+ (hashtable-ref taken base 0) 1)])
                      (hashtable-set! taken base k)
                      (try (string-append base "-" (number->string k))))
                    (begin
                      (hashtable-set! taken slug 0)
                      (loop (cdr texts) (cons slug acc))))))))))

  (define (hex-digit c)
    (cond
      [(char<=? #\0 c #\9) (fx- (char->integer c) 48)]
      [(char<=? #\a c #\f) (fx- (char->integer c) 87)]
      [(char<=? #\A c #\F) (fx- (char->integer c) 55)]
      [else #f]))

  (define (escapes-whole? s n)
    (let loop ([i 0])
      (cond
        [(fx= i n) #t]
        [(char=? (string-ref s i) #\%)
         (and (fx< (fx+ i 2) n) (hex-digit (string-ref s (fx+ i 1))) (hex-digit (string-ref s (fx+ i 2)))
              (loop (fx+ i 3)))]
        [else (loop (fx+ i 1))])))

  ;; An address escapes what a link's destination cannot hold, such as a
  ;; space, as %XX in UTF-8; a malformed escape leaves the text as written.
  (define (percent-decoded s)
    (let ([n (string-length s)])
      (if (escapes-whole? s n)
          (utf8->string
            (call-with-bytevector-output-port
              (lambda (out)
                (let loop ([i 0])
                  (when (fx< i n)
                    (let ([c (string-ref s i)])
                      (if (char=? c #\%)
                          (begin
                            (put-u8 out (fx+ (fx* (hex-digit (string-ref s (fx+ i 1))) 16) (hex-digit (string-ref s (fx+ i 2)))))
                            (loop (fx+ i 3)))
                          (begin
                            (put-bytevector out (string->utf8 (string c)))
                            (loop (fx+ i 1))))))))))
          s)))

  (define (scheme? address)
    (let ([n (string-length address)])
      (and (fx> n 0)
           (let ([c (string-ref address 0)]) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))
           (let loop ([i 1])
             (and (fx< i n)
                  (let ([c (string-ref address i)])
                    (cond
                      [(char=? c #\:) #t]
                      [(or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\+ #\- #\.))) (loop (fx+ i 1))]
                      [else #f])))))))

  (define (address-parts address)
    (unless (string? address)
      (assertion-violation 'address-parts "not a string" address))
    (let ([n (string-length address)])
      (cond
        [(and (fx> n 0) (char=? (string-ref address 0) #\#))
         (values 'anchor #f (percent-decoded (substring address 1 n)))]
        [(local-file-start address)
         => (lambda (start) (let-values ([(kind path fragment) (file-parts address start n)]) (values 'file-url path fragment)))]
        [(scheme? address) (values 'web address #f)]
        [else (file-parts address 0 n)])))

  (define (file-parts address start n)
    (let* ([path-end (let loop ([i start]) (if (or (fx= i n) (memv (string-ref address i) '(#\? #\#))) i (loop (fx+ i 1))))]
           [hash (let loop ([i path-end]) (cond [(fx= i n) #f] [(char=? (string-ref address i) #\#) i] [else (loop (fx+ i 1))]))])
      (values 'file (percent-decoded (substring address start path-end))
              (and hash (percent-decoded (substring address (fx+ hash 1) n))))))

  ;; A file: address naming no host or this one, file:/p, file:///p or
  ;; file://localhost/p, is a path on this machine (RFC 8089).
  (define (local-file-start address)
    (let ([n (string-length address)])
      (define (prefix? p) (and (fx<= (string-length p) n) (string-ci=? p (substring address 0 (string-length p)))))
      (cond
        [(prefix? "file:///") 7]
        [(prefix? "file://localhost/") 16]
        [(and (prefix? "file:/") (not (prefix? "file://"))) 5]
        [else #f])))

  ;; A GitHub anchor is lower case, so L10 and L10-L20 can name only a
  ;; line, as GitHub's and VS Code's line fragments do.
  (define (line-fragment fragment)
    (unless (string? fragment)
      (assertion-violation 'line-fragment "not a string" fragment))
    (let* ([n (string-length fragment)]
           [digits-end (lambda (i) (let loop ([j i]) (if (and (fx< j n) (char<=? #\0 (string-ref fragment j) #\9)) (loop (fx+ j 1)) j)))])
      (and (fx> n 1) (char=? (string-ref fragment 0) #\L)
           (let ([e (digits-end 1)])
             (and (fx> e 1)
                  (or (fx= e n)
                      (and (fx< (fx+ e 2) n) (char=? (string-ref fragment e) #\-) (char=? (string-ref fragment (fx+ e 1)) #\L)
                           (let ([e2 (digits-end (fx+ e 2))]) (and (fx> e2 (fx+ e 2)) (fx= e2 n)))))
                  (let ([line (string->number (substring fragment 1 e))]) (and (> line 0) line)))))))

  ;; As markdown-mode's markdown-convert-wiki-link-to-filename names the
  ;; file, escaped so that address-parts reads the name back whole; a page
  ;; such as Page#Heading names the heading, as Obsidian reads it.
  (define (wiki-page-address page space extension)
    (unless (and (string? page) (string? space) (string? extension))
      (assertion-violation 'wiki-page-address "not a string" page space extension))
    (let* ([n (string-length page)]
           [hash (let loop ([i 0]) (cond [(fx= i n) #f] [(char=? (string-ref page i) #\#) i] [else (loop (fx+ i 1))]))]
           [name (string-append
                   (apply string-append (map (lambda (c) (if (char-whitespace? c) space (string c))) (string->list (substring page 0 (or hash n)))))
                   (if (string=? extension "") "" (string-append "." extension)))])
      (cond
        [(not hash) (escaped name)]
        [(fx= hash 0) (string-append "#" (escaped (substring page 1 n)))]
        [else (string-append (escaped name) "#" (escaped (substring page (fx+ hash 1) n)))])))

  (define (escaped text)
    (let ([bytes (string->utf8 text)] [digits "0123456789ABCDEF"])
      (call-with-string-output-port
        (lambda (out)
          (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bytes)))
            (let* ([u8 (bytevector-u8-ref bytes i)] [c (integer->char u8)])
              (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\. #\_ #\~ #\/)))
                  (put-char out c)
                  (begin
                    (put-char out #\%)
                    (put-char out (string-ref digits (fxsrl u8 4)))
                    (put-char out (string-ref digits (fxand u8 15))))))))))))
