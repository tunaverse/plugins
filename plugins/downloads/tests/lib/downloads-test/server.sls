(library (downloads-test server)
  (export start-file-server file-server-stop! file-server-port file-server-url file-server-requests file-server-open-gates!)
  (import (chezscheme) (h2o))

  ;; Handlers run on the server's threads, which no task owns, so this is
  ;; a library of plain Chez rather than a module of Tuna's.
  (define-record-type file-server
    (fields (mutable server) port folder mutex counts (mutable held)))

  (define (file-bytes folder name)
    (call-with-port (open-file-input-port (string-append folder "/" name)) get-bytevector-all))

  (define (name-after request prefix)
    (let ([path (request-path request)])
      (substring path (string-length prefix) (string-length path))))

  (define (count! s request)
    (with-mutex (file-server-mutex s)
      (hashtable-update! (file-server-counts s) (request-path request) (lambda (n) (fx+ n 1)) 0)))

  (define (hold! s stream bytes)
    (with-mutex (file-server-mutex s)
      (file-server-held-set! s (cons (cons stream bytes) (file-server-held s)))))

  (define (moved s)
    (lambda (request)
      (count! s request)
      (response 302 (list (cons "location" (string-append "/files/" (name-after request "/moved/")))) "")))

  ;; Answers once the test opens the gates, so a download is seen while it
  ;; runs.
  (define (gated s)
    (lambda (request)
      (count! s request)
      (let ([stream (make-stream)])
        (hold! s stream (file-bytes (file-server-folder s) (name-after request "/gated/")))
        (stream-response 200 '() stream))))

  ;; A download that stalls part way ends only when stopped, so a test sees
  ;; that a stop ends it.
  (define (stalled s)
    (lambda (request)
      (count! s request)
      (let* ([stream (make-stream)]
             [bytes (file-bytes (file-server-folder s) (name-after request "/stalled/"))]
             [half (make-bytevector (fxquotient (bytevector-length bytes) 2))])
        (bytevector-copy! bytes 0 half 0 (bytevector-length half))
        (stream-send! stream half)
        (hold! s stream #f)
        (stream-response 200 '() stream))))

  ;; A port another process holds fails the start, so ports are tried
  ;; until one is free.
  (define (start-file-server folder)
    (let try ([tries 0])
      (let* ([port (+ 20000 (random 30000))]
             [s (make-file-server #f port folder (make-mutex) (make-hashtable string-hash string=?) '())])
        (guard (c [(and (fx< tries 100) (format-condition? c)
                        (equal? "cannot listen on ~a port ~a: ~a" (condition-message c)))
                   (try (fx+ tries 1))])
          (file-server-server-set! s
            (start-server (list (http-listener "127.0.0.1" port))
              (list (make-host '("localhost")
                      (list (route "/files" (files folder))
                            (route "/moved/" (loop-handler (moved s)))
                            (route "/gated/" (loop-handler (gated s)))
                            (route "/stalled/" (loop-handler (stalled s))))))
              ;; H2O otherwise ends a response that sends nothing for
              ;; five seconds, which would end a stalled download that
              ;; only a stop should end.
              (server-options [http1-request-io-timeout 600000])))
          s))))

  (define (file-server-url s route name)
    (format "http://127.0.0.1:~a/~a/~a" (file-server-port s) route name))

  (define (file-server-requests s route name)
    (with-mutex (file-server-mutex s)
      (hashtable-ref (file-server-counts s) (format "/~a/~a" route name) 0)))

  (define (file-server-open-gates! s)
    (for-each
      (lambda (held)
        (when (cdr held)
          (stream-send! (car held) (cdr held))
          (stream-close! (car held))))
      (with-mutex (file-server-mutex s)
        (let-values ([(gated stalled) (partition cdr (file-server-held s))])
          (file-server-held-set! s stalled)
          gated))))

  (define (file-server-stop! s)
    (for-each (lambda (held) (stream-close! (car held)))
              (with-mutex (file-server-mutex s) (file-server-held s)))
    (server-stop! (file-server-server s))))
