#!tuna
(import (tuna) (test) (test-runner) (health store) (health receiver) (hooks) (on-thread) (tables) (options))

(define port (+ 20000 (mod (get-process-id) 20000)))
(options:set! health/receiver:port port)

(define home (getenv "HOME"))

(define (read-made-up body)
  (let ([text (utf8->string body)])
    (cond
      [(string=? text "test") (health/store:test-delivery #f (lambda (secret signature) signature))]
      [(string=? text "no") (health/receiver:refuse "never")]
      [(string=? text "boom") (error 'made-up "a secret value")]
      [else (health/store:delivery 1 #f #f (list (health/store:sample "made_up" text 1000 '((number . 1)))) '() '())])))

(tables:set! health/receiver:sources "/made-up"
  (health/receiver:source "Made up" "Made up app" read-made-up (lambda (url secret) "madeup://")))

(define phone (health/store:pair! "/made-up"))

(define (sign text) (health/receiver:signature (string->utf8 (health/store:phone-secret phone)) (string->utf8 text)))

;; Returns the status and the body. curl runs off the main thread, as the
;; receiver's reports need it free.
(define (request path text . arguments)
  (let ([body (string-append home "/body")] [reply (string-append home "/reply")])
    (call-with-output-file body (lambda (p) (put-string p text)) 'replace)
    (on-thread:call
      (lambda ()
        (let-values ([(in out err pid)
                      (open-process-ports
                        (format "curl -s -m 30 -o ~a -w '%{http_code}' ~{'~a' ~}--data-binary @~a http://127.0.0.1:~a~a"
                          reply arguments body port path)
                        (buffer-mode block) (native-transcoder))])
          (let* ([status (string->number (get-string-all out))]
                 [text (call-with-input-file reply get-string-all)])
            (values status (if (eof-object? text) "" text))))))))

(define (post text . arguments)
  (let-values ([(status reply) (apply request "/made-up" text "-H" (string-append "X-Signature: " (sign text)) arguments)])
    (list status reply)))

(define changes 0)
(define refusals 0)
(hooks:add! health/store:changed (lambda () (set! changes (+ changes 1))))
(hooks:add! health/receiver:refused (lambda () (set! refusals (+ refusals 1))))

;; A connection that sends HEAD and SIZE bytes of a body, then waits. curl
;; cannot send less than it says it will.
(define (start-post size . head)
  (let-values ([(in out err pid)
                (open-process-ports
                  (format "exec bash -c 'exec 3<>/dev/tcp/127.0.0.1/~a; printf \"POST /made-up HTTP/1.1\\r\\nHost: 127.0.0.1:~a\\r\\n~{~a\\r\\n~}\\r\\n\" >&3; head -c ~a /dev/zero >&3; exec head -n 1 <&3'"
                    port port head size)
                  (buffer-mode block) (native-transcoder))])
    (values pid out)))

(define (stop-post! pid) (system (format "kill ~a" pid)))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (stored) (let ([k (find (lambda (k) (string=? "made_up" (health/store:kind-name k))) (health/store:types))])
                   (if k (health/store:kind-count k) 0)))

(health/receiver:listen!)

(test "a signed post is answered once it is stored, and returns nothing"
  (check-equal? (format "127.0.0.1:~a" port) (health/receiver:listening))
  (check-equal? '(204 "") (post "one"))
  (check-equal? 1 (stored)))

(test "a test is answered by the source, and not kept"
  (check-equal? (list 200 (sign "test")) (post "test"))
  (check-equal? 1 (stored)))

(test "a post without the phone's signature is refused, and nothing is stored"
  (let-values ([(status reply) (request "/made-up" "two" "-H" "X-Signature: sha256=00")])
    (check-equal? '(401 "Unauthorized\n") (list status reply)))
  (let-values ([(status reply) (request "/made-up" "two")])
    (check-equal? 401 status))
  (let-values ([(status reply) (request "/made-up" "two " "-H" (string-append "X-Signature: " (sign "two")))])
    (check-equal? 401 status))
  (check-equal? 1 (stored)))

(define (refused-as why)
  (test-runner:wait-until
    (lambda () (let ([refusal (health/receiver:last-refusal "/made-up")]) (and refusal (eq? why (cdr refusal)))))
    (lambda () (health/receiver:last-refusal "/made-up"))))

(test "why a signature was refused is kept"
  (request "/made-up" "two" "-H" "X-Signature: sha256=00")
  (refused-as 'mismatch)
  (request "/made-up" "two")
  (refused-as 'unsigned))

(test "only a source's own path takes a post, plain and by POST"
  (for-each
    (lambda (path)
      (let-values ([(status reply) (request path "x")])
        (check-equal? 404 status)))
    '("/" "/other" "/made-up/more" "/_tuna"))
  (let-values ([(status reply) (request "/made-up" "x" "-X" "GET")])
    (check-equal? 405 status))
  (check-equal? 415 (car (post "three" "-H" "Content-Encoding: gzip"))))

(test "what will never be accepted is 400, and what may work later is 500, with no word of the data"
  (check-equal? '(400 "Bad Request\n") (post "no"))
  (let ([reports (format "~s" (test-runner:shown-reports-during (lambda () (check-equal? '(500 "Internal Server Error\n") (post "boom")))))])
    (check (contains? reports "A delivery could not be stored"))
    (check (not (contains? reports "secret value")))))

(test "a refusal tells of itself and not of a change to the data"
  (test-runner:wait-until (lambda () (> refusals 0)))
  (let ([before changes] [told refusals])
    (request "/made-up" "two")
    (request "/made-up" "two" "-H" "X-Signature: sha256=00")
    (test-runner:wait-until (lambda () (> refusals told)))
    (check-equal? before changes)))

(test "a post with no signature is refused before its body is sent"
  ;; H2O hands a request on with the first of its body.
  (let-values ([(pid out) (start-post 1 "Content-Length: 1000000")])
    (check-equal? "HTTP/1.1 401 Unauthorized\r" (on-thread:call (lambda () (get-line out))))
    (stop-post! pid)))

(test "bodies on the way hold so much together, and a post beyond it is to be sent again"
  (define most (* 32 1024 1024))
  (define (waiting)
    (let-values ([(pid out) (start-post (- most 1) (format "Content-Length: ~a" most) "X-Signature: sha256=00")])
      pid))
  (define (status) (car (post "full")))
  (let ([one (waiting)] [two (waiting)])
    (test-runner:wait-until (lambda () (= 503 (status))))
    (stop-post! one)
    (stop-post! two)
    (test-runner:wait-until (lambda () (= 204 (status))))))

(test "a body sent in chunks, its length not said, is read whole"
  (check-equal? '(204 "") (post "in chunks" "-H" "Transfer-Encoding: chunked")))

(test "a withdrawn secret is no longer taken"
  (health/store:withdraw! (health/store:phone-id phone))
  (check-equal? 401 (car (post "four")))
  (check-equal? 3 (stored)))

(test "a stopped receiver listens no longer"
  (health/receiver:stop!)
  (check-equal? #f (health/receiver:listening)))
