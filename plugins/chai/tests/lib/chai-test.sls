#!tuna
(plugin chai-test)
(import (tuna) (chai records) (chai client) (chat) (chat conversation) (chai) (chat-test)
        (buffers) (document) (views) (layout) (test-user) (test-runner) (options) (only (json) json->string string->json) (net) (net unix))

;; The tests run against a real Chai, built in the folder that CHAI_SOURCE
;; names, with the stand-in vendor of its own tests. CHAI_STORE names the
;; folder of the libraries it fetches, else it is build/store there.
(define %source (getenv "CHAI_SOURCE"))

(define (home . names) (apply string-append (getenv "HOME") (map (lambda (n) (string-append "/" n)) names)))

(define (%make-folders! path)
  (unless (file-directory? path)
    (%make-folders! (path-parent path))
    (mkdir path #o700)))

(define (write-file! path text)
  (%make-folders! (path-parent path))
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (read-file path)
  (if (file-exists? path)
      (let ([text (call-with-input-file path get-string-all)]) (if (eof-object? text) "" text))
      ""))

(define (program) (string-append %source "/build/bin/chai"))

(define (%shell command)
  (unless (eqv? 0 (system command))
    (error 'chai-test command)))

(define (configure! . extra)
  (let* ([text (read-file (string-append %source "/init.example.ss"))]
         [text (%replace-line text "(source chai " (format "(source chai (local ~s))" %source))]
         [text (%replace-line text "(source kernel " (format "(source kernel (local ~s))" (string-append %source "/kernel")))]
         [text (string-append text "(import (stand-in))\n(options:set! models:model \"stand-in/stand-in\")\n"
                 (apply string-append (map (lambda (l) (string-append l "\n")) extra)))])
    (write-file! (home ".config/chai/init.ss") text)
    (write-file! (home ".config/chai/lib/stand-in.sls") (read-file (string-append %source "/tests/stand-in.sls")))
    (%shell (string-append (program) " --install > " (home "install.log") " 2>&1 < /dev/null"))))

(define (%replace-line text start new)
  (call-with-string-output-port
    (lambda (out)
      (call-with-port (open-string-input-port text)
        (lambda (in)
          (let loop ()
            (let ([line (get-line in)])
              (unless (eof-object? line)
                (put-string out (if (and (>= (string-length line) (string-length start)) (string=? (substring line 0 (string-length start)) start)) new line))
                (put-char out #\newline)
                (loop)))))))))

(define c-kill (begin (load-shared-object #f) (foreign-procedure "kill" (int int) int)))

(define (%listener data)
  (let* ([socket (unix-connect (string-append data "/chai/socket"))]
         [pid (unix-credentials-pid (unix-socket-peer-credentials socket))])
    (socket-close! socket)
    pid))

(define (chai-pid) (%listener (getenv "XDG_DATA_HOME")))

;; Stopped where it is, it takes what is written to it and answers nothing.
(define (hang-chai!)
  (let ([pid (chai-pid)])
    (c-kill pid 19)
    pid))

(define (wake-chai! pid) (c-kill pid 18))

;; Only the process that listens for the home HOME, as a number can have been
;; given to another. Chai keeps its environment to itself, so that does not
;; say whose it is.
(define (kill-chai-of! home pid)
  (when (guard (c [(i/o-error? c) #f]) (eqv? pid (%listener (string-append home "/.local/share"))))
    (c-kill pid 9)))

(define (kill-chai! pid) (kill-chai-of! (getenv "HOME") pid))

(define (slow-start! seconds)
  (write-file! (home "slow-chai")
    (format "[ \"$1\" = start ] && sleep ~a\nexec ~a \"$@\"\n" seconds (program)))
  (options:set! chai/client:command (list "sh" (home "slow-chai"))))

(define (seconds-pass seconds)
  (let ([until (add-duration (current-time 'time-monotonic) (make-time 'time-duration (exact (* (- seconds (floor seconds)) 1000000000)) (exact (floor seconds))))])
    (waiting-for (lambda () (time>? (current-time 'time-monotonic) until)))))

(define (stop-chai!)
  (system (string-append (program) " stop now > /dev/null 2>&1 < /dev/null")))

(define (serve! . extra)
  (apply join! extra)
  (on-exit stop-chai!))

(define (join-unconfigured!)
  (set-up!))

(define (join! . extra)
  (set-up!)
  (apply configure! extra))

(define (skip-without-chai)
  (unless (and %source (file-exists? (program)))
    (test-runner:skip-file "CHAI_SOURCE names no built Chai")))

(define (set-up!)
  (skip-without-chai)
  ;; A runtime folder of the test's own, so that chai start makes no unit of
  ;; the computer's service manager.
  (%make-folders! (home "run"))
  (putenv "XDG_RUNTIME_DIR" (home "run"))
  (putenv "DBUS_SESSION_BUS_ADDRESS" "")
  (putenv "XDG_CONFIG_HOME" (home ".config"))
  (putenv "XDG_DATA_HOME" (home ".local/share"))
  (putenv "XDG_CACHE_HOME" (home ".cache"))
  (unless (getenv "CHAI_STORE") (putenv "CHAI_STORE" (string-append %source "/build/store")))
  (options:set! chai/client:command (list (program))))

(define (work . names)
  (let ([folder (apply home "work" names)])
    (%make-folders! (path-parent folder))
    (%make-folders! (home "work"))
    folder))

;;; Scripts for the stand-in vendor: each step is the calls of one reply

(define (script say . steps)
  (json->string (list (cons "steps" (list->vector (map list->vector steps))) (cons "say" say))))

(define (tool name . arguments)
  (list (cons "name" name)
        (cons "arguments" (let loop ([a arguments]) (if (null? a) '() (cons (cons (car a) (cadr a)) (loop (cddr a))))))))

;;; The chat

(define (waiting-for done? . describe)
  (test-runner:wait-until (lambda () (test-user:settle) (done?))
    (if (pair? describe) (car describe) (lambda () (test-user:element-text (test-user:screen))))))

(define (texts class) (map test-user:element-text (test-user:elements (test-user:screen) class)))

(define (started)
  (let ([s (chai/client:start (work))])
    (chat/conversation:show! s)
    (waiting-for chai/client:connected?)
    (waiting-for chai/client:models-loaded?)
    s))

(define (say! text)
  (test-user:type! text)
  (test-user:press! "RET"))

(define (idle? s)
  (and (not (chai/client:session-busy? s)) (null? (chai/client:session-outbox s))
       (let* ([log (chai/client:session-log s)] [r (chai/records:log-turn-ended log)])
         (and r (eqv? (cdr (assoc "n" r)) (chai/records:log-end log))))))

(define (done s)
  (waiting-for (lambda () (idle? s)) (lambda () (list (chai/client:session-state s) (shown s)))))

(define (ask-and-wait! s text)
  (let ([n (length (chai/records:log-items (chai/client:session-log s)))])
    (say! text)
    (waiting-for (lambda () (and (> (length (chai/records:log-items (chai/client:session-log s))) n) (idle? s)))
      (lambda () (list (chai/client:session-state s) (shown s))))))

(define (shown s) (chat-test:shown s))

(define (done-with! s)
  (chat/conversation:show! s)
  (test-user:settle))

(define (listed id)
  (let ([socket (unix-connect (string-append (getenv "XDG_DATA_HOME") "/chai/socket"))])
    (socket-send socket (string->utf8 "{\"do\":\"list\",\"number\":1}\n"))
    (let read-line ([said ""])
      (if (contains? said "\n")
          (begin
            (socket-close! socket)
            (find (lambda (e) (equal? (cdr (assoc "session" e)) id))
                  (vector->list (cdr (assoc "sessions" (string->json said))))))
          (read-line (string-append said (utf8->string (socket-receive socket 65536))))))))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0]) (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(define (prompt) (chat-test:prompt-text (chat-test:current)))
