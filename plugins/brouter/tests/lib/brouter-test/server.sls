(library (brouter-test server)
  (export start-server-of-areas stop-server-of-areas server-url)
  (import (chezscheme) (prefix (h2o) h2o:))

  ;; Stands in for brouter.de and for a BRouter server. Handlers run on the
  ;; server's threads, which no task owns, so this is a library of plain
  ;; Chez rather than a module of Tuna's.
  (define-record-type stand-in (fields server port))

  (define (%areas request)
    (let ([path (h2o:request-path request)])
      (if (string=? path "/segments4/W110_N40.rd5")
          (h2o:response 200 '() "paths and roads")
          (h2o:response 404 '() "none"))))

  (define (%engine request)
    (let ([lonlats (cdr (assoc "lonlats" (h2o:query->alist (h2o:request-query request))))])
      (h2o:response 400 '()
        (cond
          [(string=? lonlats "1.000000,1.000000|2.000000,2.000000") "from-position not mapped in existing datafile\n"]
          [(string=? lonlats "2.000000,2.000000|1.000000,1.000000") "to-position not mapped in existing datafile\n"]
          [(string=? lonlats "3.000000,3.000000|4.000000,4.000000") "datafile W110_N40.rd5 not found\n"]
          [else "target island detected for section 0\n"]))))

  (define (start-server-of-areas)
    (let try ([tries 0])
      (let ([port (+ 20000 (random 30000))])
        (guard (c [(and (< tries 100) (format-condition? c)
                        (equal? "cannot listen on ~a port ~a: ~a" (condition-message c)))
                   (try (+ tries 1))])
          (make-stand-in
            (h2o:start-server (list (h2o:http-listener "127.0.0.1" port))
              (list (h2o:make-host '("localhost")
                      (list (h2o:route "/segments4/" (h2o:loop-handler %areas))
                            (h2o:route "/brouter" (h2o:loop-handler %engine)))))
              (h2o:server-options))
            port)))))

  (define (server-url s) (format "http://127.0.0.1:~a" (stand-in-port s)))

  (define (stop-server-of-areas s) (h2o:server-stop! (stand-in-server s))))
