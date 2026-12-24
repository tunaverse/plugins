#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (ui) (runs) (lsp)
        (stardust) (projects) (stardust-test server))

(options:set! lsp:send-changes-delay 0.05)

(define root (string-append stardust-test/server:project "/"))

(define second (string-append (getenv "HOME") "/second/"))

(define demo (begin (stardust-test/server:write-file! (stardust-test/server:in-project "namespaces/live/demo.dust") "(+ 1 2)\n")
                    (stardust-test/server:visit! (stardust-test/server:in-project "namespaces/live/demo.dust"))))

(define other (begin (stardust-test/server:write-file! (string-append second "config.dust") "{}\n")
                     (stardust-test/server:write-file! (string-append second "namespaces/two/a.dust") "(+ 1 2)\n")
                     (stardust-test/server:visit! (string-append second "namespaces/two/a.dust"))))

(define (connection-of b) (stardust-test/server:stardust-connection b))

(define (endpoint-of b) (lsp:tcp-contact->string (lsp:connection-contact (connection-of b))))

(define (log) (buffers:find "*stardust run: ~/proj/*"))

(define (reports-of thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(define (view-element v)
  (let ([id (number->string (views:id v))])
    (find (lambda (e) (equal? id (test-user:element-attribute e "data-view")))
          (test-user:elements-with (test-user:screen) "data-view"))))

(define (server-status)
  (test-user:settle)
  (apply string-append
    (map test-user:element-text
         (filter (lambda (e) (equal? "stardust:server-status" (test-user:element-attribute e "data-segment")))
                 (test-user:elements (test-user:screen) "status-line-segment")))))

(define (show! b)
  (layout:switch-to-buffer b)
  (test-user:settle))

(test "the status line says a server Tuna started is starting, has ended, or runs unconnected, and nothing while it serves the buffer"
  (show! demo)
  (check-equal? "" (server-status))
  (stardust-test/server:configure-run! root '(no-port . #t))
  (test-user:press! "C-c M-j")
  (test-runner:wait-until (lambda () (equal? "Stardust starting" (server-status))))
  (layout:switch-to-buffer (log))
  (stardust-test/server:press-until-ended! "C-c C-k" stardust:stop-server)
  (show! demo)
  (check-equal? "Stardust ended" (server-status))
  (buffers:kill! (log))
  (check-equal? "" (server-status))
  (stardust-test/server:configure-run! root)
  (test-user:press! "C-c M-j")
  (test-runner:wait-until (lambda () (connection-of demo)))
  (check-equal? "" (server-status))
  (stardust-test/server:press-until-ended! "C-c C-q" stardust:disconnect)
  (check-equal? "Stardust running, not connected" (server-status))
  (stardust-test/server:press-until-ended! "C-c M-j" stardust:jack-in)
  (test-runner:wait-until (lambda () (connection-of demo)))
  (stardust-test/server:said!))

(test "a draw of the status line looks for no config.dust"
  (let ([looked 0])
    (define (count next . arguments) (set! looked (+ looked 1)) (apply next arguments))
    (show! demo)
    (advice-add! projects:find-marked count)
    (test-user:press! "<right> <left> <right>")
    (advice-remove! projects:find-marked count)
    (check-equal? 0 looked)))

(define (rows)
  (test-user:settle)
  (map (lambda (row) (map test-user:element-text (test-user:elements row "ui-label")))
       (test-user:elements (view-element (layout:selected-view)) "ui-row")))

(define (servers) (buffers:find "*stardust servers*"))

(define (select-row! i) (ui:select-row! (document:token (buffers:document (servers)) 0) (layout:selected-view) i))

(test "stardust:list-servers lists one row per project: root, endpoint, who started it, its configuration and its state"
  (let ([port (stardust-test/server:listen!)])
    (show! other)
    (stardust-test/server:answer! (format "127.0.0.1:~a" port))
    (test-user:press! "C-c M-c")
    (test-runner:wait-until (lambda () (connection-of other)))
    (stardust-test/server:asked!)
    (stardust:list-servers)
    (show! (servers))
    (check-equal? (list (list "~/proj/" (endpoint-of demo) "Tuna" "config.dust" "connected")
                        (list "~/second/" (format "127.0.0.1:~a" port) "not Tuna" "" "connected"))
                  (rows))))

(test "k and r are refused on a server Tuna did not start"
  (select-row! 1)
  (check-equal? '((stardust:%list-stop "Tuna did not start the Stardust for ~/second/")) (reports-of (lambda () (test-user:press! "k") (test-user:settle))))
  (check-equal? '((stardust:%list-restart "Tuna did not start the Stardust for ~/second/")) (reports-of (lambda () (test-user:press! "r") (test-user:settle))))
  (check-equal? '() (stardust-test/server:asked!))
  (check (connection-of other)))

(test "x disconnects a row's project, and the list follows"
  (select-row! 1)
  (stardust-test/server:press-until-ended! "x" stardust:%list-disconnect)
  (check-equal? #f (connection-of other))
  (check-equal? 1 (length (rows))))

(test "a disconnect elsewhere shows in the list as a server still listening"
  (select-row! 0)
  (show! demo)
  (stardust-test/server:press-until-ended! "C-c C-q" stardust:disconnect)
  (show! (servers))
  (check-equal? "listening" (list-ref (car (rows)) 4)))

(test "c connects the project to the server Tuna started again"
  (select-row! 0)
  (stardust-test/server:press-until-ended! "c" stardust:%list-connect)
  (test-runner:wait-until (lambda () (connection-of demo)))
  (check-equal? "connected" (list-ref (car (rows)) 4)))

(test "RET shows the server's log"
  (select-row! 0)
  (test-user:press! "RET")
  (test-user:settle)
  (check (pair? (views:showing (log)))))

(test "k stops a server Tuna started after asking, and the row says so"
  (show! (servers))
  (select-row! 0)
  (stardust-test/server:answer! #t)
  (stardust-test/server:press-until-ended! "k" stardust:%list-stop)
  (check-equal? '("Stop the Stardust for ~/proj/? ") (stardust-test/server:asked!))
  (check-equal? 0 (runs:status (log)))
  (check-equal? (list "~/proj/" "" "Tuna" "config.dust" "stopped") (car (rows))))

(test "r starts it again with the same configuration"
  (select-row! 0)
  (stardust-test/server:press-until-ended! "r" stardust:%list-restart)
  (test-runner:wait-until (lambda () (connection-of demo)))
  (check-equal? "connected" (list-ref (car (rows)) 4))
  (show! demo)
  (stardust-test/server:press-until-ended! "C-u C-c C-q" stardust:disconnect))
