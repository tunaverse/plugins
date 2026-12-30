#!tuna
(plugin (calendar secrets))
(import)

;; A shorter one can be an ordinary word, which taken out of a message would
;; leave nonsense.
(define %shortest-taken-out 12)

(define %secrets '())

(define (note! secrets)
  "Keeps each string of SECRETS, a password and the forms it is sent in, out of what shown returns from now on."
  (set! %secrets (fold-left (lambda (kept s) (if (or (string=? s "") (member s kept)) kept (cons s kept))) %secrets secrets)))

;; A host comes back in lower case, so case is not told apart.
(define (%index-of text part from)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i from])
      (cond
        [(fx> (fx+ i m) n) #f]
        [(let same ([j 0])
           (or (fx= j m)
               (and (char-ci=? (string-ref text (fx+ i j)) (string-ref part j)) (same (fx+ j 1)))))
         i]
        [else (loop (fx+ i 1))]))))

(define (%take-out text secret)
  (let loop ([from 0] [pieces '()])
    (let ([at (%index-of text secret from)])
      (if at
          (loop (fx+ at (string-length secret)) (cons* "***" (substring text from at) pieces))
          (apply string-append (reverse (cons (substring text from (string-length text)) pieces)))))))

(define (shown words)
  "Returns WORDS, which a server chose, as a message may say them: without any password, or #f when one is too short to be taken out."
  (fold-left (lambda (words secret)
               (cond
                 [(not (and words (%index-of words secret 0))) words]
                 [(fx>= (string-length secret) %shortest-taken-out) (%take-out words secret)]
                 [else #f]))
    words %secrets))

(define (reportable c)
  "Returns the condition C as it may be reported: C itself, or one without the password its words hold."
  (let ([words (call-with-string-output-port (lambda (port) (display-condition c port)))])
    (if (equal? words (shown words))
        c
        (condition (make-error) (make-who-condition 'calendar)
          (make-message-condition (or (shown words) "an error whose words are a server's, left out"))))))
