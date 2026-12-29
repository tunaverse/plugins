(library (database url)
  (export read-postgres-url url-without-password refused-without-password)
  (import (chezscheme) (only (database settings) known-setting?))

  (define (refuse message . arguments) (error 'database (apply format message arguments)))

  (define (position s c from)
    (let loop ([i from]) (cond [(fx>= i (string-length s)) #f] [(char=? c (string-ref s i)) i] [else (loop (fx+ i 1))])))

  (define (last-position s c)
    (let loop ([i (fx- (string-length s) 1)]) (cond [(fx< i 0) #f] [(char=? c (string-ref s i)) i] [else (loop (fx- i 1))])))

  (define (split s c)
    (let loop ([from 0] [parts '()])
      (let ([at (position s c from)])
        (if at
            (loop (fx+ at 1) (cons (substring s from at) parts))
            (reverse (cons (substring s from (string-length s)) parts))))))

  (define (starts-with? s start)
    (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

  (define (scheme-mark s from)
    (let loop ([i from])
      (cond [(fx> (fx+ i 3) (string-length s)) #f] [(string=? "://" (substring s i (fx+ i 3))) i] [else (loop (fx+ i 1))])))

  ;; Without the text itself, which may be a password.
  (define (decoded s)
    (let ([bytes (string->utf8 s)])
      (define (digit i)
        (let ([d (and (fx< i (bytevector-length bytes)) (string->number (string (integer->char (bytevector-u8-ref bytes i))) 16))])
          (or d (refuse "The URL has a % that two hexadecimal digits do not follow"))))
      (let-values ([(port extract) (open-bytevector-output-port)])
        (let loop ([i 0])
          (when (fx< i (bytevector-length bytes))
            (let ([b (bytevector-u8-ref bytes i)])
              (cond
                [(fx= b (char->integer #\%)) (put-u8 port (fx+ (fx* 16 (digit (fx+ i 1))) (digit (fx+ i 2)))) (loop (fx+ i 3))]
                [else (put-u8 port b) (loop (fx+ i 1))]))))
        (utf8->string (extract)))))

  ;; A host and its port, "" where there is none; an IPv6 address stands
  ;; in brackets.
  (define (read-host text)
    (if (starts-with? text "[")
        (let ([end (position text #\] 0)])
          (unless end (refuse "The URL has a [ with no ] after it"))
          (values (substring text 1 end)
            (cond
              [(fx= (fx+ end 1) (string-length text)) ""]
              [(char=? #\: (string-ref text (fx+ end 1))) (substring text (fx+ end 2) (string-length text))]
              [else (refuse "The URL has something other than a port after ]")])))
        (let ([colon (position text #\: 0)])
          (if colon
              (values (decoded (substring text 0 colon)) (substring text (fx+ colon 1) (string-length text)))
              (values (decoded text) "")))))

  (define (check-port port)
    (unless (or (string=? port "") (let ([n (and (for-all char-numeric? (string->list port)) (string->number port))]) (and n (<= 1 n 65535))))
      (refuse "The URL has something other than a port after a colon"))
    port)

  (define (joined texts) (fold-left (lambda (all text) (string-append all "," text)) (car texts) (cdr texts)))

  ;; As libpq reads one: several hosts between commas, and any setting of
  ;; its own after the question mark. Returns the settings and the
  ;; password, which is not among them, or #f.
  (define (read-postgres-url text)
    (define rest
      (let ([rest (cond
                    [(starts-with? text "postgresql://") (substring text 13 (string-length text))]
                    [(starts-with? text "postgres://") (substring text 11 (string-length text))]
                    [else (refuse "The URL does not begin with postgresql://")])])
        ;; One pasted over another would be read as a database's name, its
        ;; password with it.
        (when (scheme-mark rest 0) (refuse "The URL has a second URL in it"))
        rest))
    (define question (position rest #\? 0))
    (define path (if question (substring rest 0 question) rest))
    (define slash (position path #\/ 0))
    (define authority (if slash (substring path 0 slash) path))
    ;; What stands before a slash or a question mark in a password would be
    ;; read as a host and a port, and be asked to connect.
    (define misread?
      (and (position rest #\@ (string-length authority))
           (let ([colon (position authority #\: 0)] [at (position authority #\@ 0)]) (and colon (or (not at) (fx< colon at))))))
    (define database (if slash (decoded (substring path (fx+ slash 1) (string-length path))) ""))
    (define at (last-position authority #\@))
    (define user-part (if at (substring authority 0 at) ""))
    (define colon (position user-part #\: 0))
    (define user (decoded (if colon (substring user-part 0 colon) user-part)))
    (define password (and colon (decoded (substring user-part (fx+ colon 1) (string-length user-part)))))
    (define-values (hosts ports)
      (let loop ([texts (split (if at (substring authority (fx+ at 1) (string-length authority)) authority) #\,)] [hosts '()] [ports '()])
        (if (null? texts)
            (values (joined (reverse hosts)) (joined (reverse ports)))
            (let-values ([(host port) (read-host (car texts))])
              (loop (cdr texts) (cons host hosts) (cons (check-port port) ports))))))
    (define parameters
      (map (lambda (word)
             (let ([equals (position word #\= 0)])
               (unless equals (refuse "The URL has a setting with no value"))
               (let ([name (decoded (substring word 0 equals))] [value (decoded (substring word (fx+ equals 1) (string-length word)))])
                 (if (and (string=? name "ssl") (string=? value "true")) (cons "sslmode" "require") (cons name value)))))
           (remp (lambda (word) (string=? word "")) (if question (split (substring rest (fx+ question 1) (string-length rest)) #\&) '()))))
    (define given
      (remp (lambda (s) (or (string=? (cdr s) "") (for-all (lambda (c) (char=? c #\,)) (string->list (cdr s))) (assoc (car s) parameters)))
            (list (cons "host" hosts) (cons "port" ports) (cons "user" user) (cons "dbname" database))))
    (define secret (assoc "password" parameters))
    (when misread? (refuse "The URL has an @ after a slash or a question mark. In a password write / as %2F and ? as %3F, and elsewhere @ as %40"))
    (values (append given (remp (lambda (s) (string=? (car s) "password")) parameters))
      (let ([password (if secret (cdr secret) password)]) (and password (not (string=? password "")) password))))

  ;; A text that cannot be read as a URL does not say where its password
  ;; ends, so all that may be one goes, and with it perhaps the host.
  (define (refused-without-password text)
    (let* ([mark (scheme-mark text 0)] [start (if mark (fx+ mark 3) 0)]
           ;; A second URL has a password of its own, wherever it stands.
           [second (scheme-mark text start)] [text (if second (substring text 0 second) text)]
           [colon (position text #\: start)] [first-at (position text #\@ start)] [at (last-position text #\@)])
      (without-assignments
        (url-without-password
          (cond
            [(not colon) text]
            ;; Cut short, it has no end that a password could stop at.
            [(not first-at) (substring text 0 colon)]
            [(fx< colon first-at) (string-append (substring text 0 colon) (substring text at (string-length text)))]
            [else text])))))

  ;; Without the value of a name that libpq does not know or takes a secret
  ;; by, as in password='it is' and PGPASSWORD=this.
  (define (without-assignments text)
    (define n (string-length text))
    (define (name-letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\_ #\%))))
    (define (past pred i) (if (and (fx< i n) (pred (string-ref text i))) (past pred (fx+ i 1)) i))
    (define (past-value i)
      (if (and (fx< i n) (char=? #\' (string-ref text i)))
          (let loop ([i (fx+ i 1)])
            (cond [(fx>= i n) n] [(char=? #\\ (string-ref text i)) (loop (fxmin n (fx+ i 2)))] [(char=? #\' (string-ref text i)) (fx+ i 1)] [else (loop (fx+ i 1))]))
          (past (lambda (c) (not (or (char-whitespace? c) (char=? #\& c)))) i)))
    (let loop ([i 0] [kept ""])
      (if (fx= i n)
          kept
          (let* ([end (past name-letter? i)] [equals (past char-whitespace? end)])
            (cond
              [(and (fx> end i) (fx< equals n) (char=? #\= (string-ref text equals)))
               (let ([to (past-value (past char-whitespace? (fx+ equals 1)))])
                 (loop to (if (known-setting? (substring text i end)) (string-append kept (substring text i to)) kept)))]
              [else (let ([to (fxmax end (fx+ i 1))]) (loop to (string-append kept (substring text i to))))])))))

  (define (url-without-password text)
    (let* ([question (position text #\? 0)] [front (if question (substring text 0 question) text)]
           [start (cond [(starts-with? text "postgresql://") 13] [(starts-with? text "postgres://") 11] [else 0])]
           [slash (or (position front #\/ start) (string-length front))]
           [at (last-position (substring front 0 slash) #\@)] [colon (and at (position front #\: start))]
           [front (if (and colon (fx< colon at)) (string-append (substring front 0 colon) (substring front at (string-length front))) front)])
      (define (secret? word)
        (let* ([equals (position word #\= 0)] [name (substring word 0 (or equals (string-length word)))])
          (not (known-setting? (guard (c [#t name]) (decoded name))))))
      (if (not question)
          front
          (let ([kept (remp secret? (split (substring text (fx+ question 1) (string-length text)) #\&))])
            (fold-left (lambda (all word) (string-append all (if (string=? all front) "?" "&") word)) front kept))))))
