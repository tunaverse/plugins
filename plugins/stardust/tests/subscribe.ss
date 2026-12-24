#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (keys) (buffers) (document) (views) (layout) (modes) (commands) (lsp) (stardust)
        (stardust-test server))

(options:set! lsp:send-changes-delay 0.05)

(define in-project stardust-test/server:in-project)

(define path (in-project "namespaces/live/demo.dust"))

(define uri (lsp:path->uri path))

(define source "(defn double [x] (* 2 x))\n(defquery notes [] {find [?e ?t] where [[?e note ?t]]})\n")

(define port (stardust-test/server:listen!))

(stardust-test/server:write-file! path source)

(define b (stardust-test/server:visit! path))

(define (connect! b)
  (stardust:connect b (lsp:make-tcp-contact "127.0.0.1" port))
  (test-runner:wait-until
    (lambda ()
      (let ([c (stardust-test/server:stardust-connection b)])
        (and c (lsp:connection-capability c "executeCommandProvider"))))))

(connect! b)

(stardust-test/server:wait-for "textDocument/didOpen" 1)

(keys:bind! keys:global "C-c q" stardust:subscribe)

(define (sent) (length (stardust-test/server:commands-sent)))

(define (button-titled title)
  (test-user:settle)
  (find (lambda (e) (string=? title (test-user:element-text e))) (test-user:elements (test-user:screen) "ui-button")))

(define (click! title)
  (test-runner:wait-until (lambda () (button-titled title)))
  (let ([before (sent)])
    (test-user:click-element! (button-titled title))
    (test-runner:wait-until (lambda () (> (sent) before)))
    (stardust-test/server:last-command)))

(define (live name) (buffers:find name))

(define (shows name expected)
  (test-runner:wait-for-value expected (lambda () (let ([l (live name)]) (and l (stardust-test/server:text l))))))

;; The version the server last heard of, which its lenses name.
(define (sent-version)
  (let ([last (car (reverse (append (stardust-test/server:of-method "textDocument/didOpen")
                                    (stardust-test/server:of-method "textDocument/didChange"))))])
    (stardust-test/server:ref last "params" "textDocument" "version")))

(define first-rows "[{e #link 81\n  t 'from-eval'}]\n")

(test "the server's Subscribe lens is sent with comment false, and opens a read-only live buffer beside the source with a state line, a Stop button and the rows"
  (check-equal? `("stardust.queries.subscribe" (("uri" . ,uri) ("version" . ,(sent-version)) ("position" ("line" . 1) ("character" . 0))
                                                ("comment" . #f)))
                (click! "Subscribe"))
  (shows "*stardust live: notes*" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
  (let ([l (live "*stardust live: notes*")])
    (check (buffers:read-only? l))
    (check (eq? stardust:live-mode (modes:major-mode l)))
    (check (pair? (views:showing l)))
    (check (memq b (map views:buffer (layout:views)))))
  (check-equal? source (stardust-test/server:text b)))

(define (connection) (stardust-test/server:stardust-connection b))

(test "each event replaces the state line and the rows, leaving nothing to undo"
  (let ([l (live "*stardust live: notes*")])
    (lsp:notify (connection) "fake/event" '(("subscription" . "q1") ("rows" . 1) ("tx" . 430) ("result" . "[{e #link 84}]")))
    (shows "*stardust live: notes*" "live · 1 row · tx 430\nStop\n[{e #link 84}]\n")
    (check (buffers:silent? l))
    (check (not (buffers:modified? l)))))

(test "Stop unsubscribes; the server's done event ends the live buffer, which keeps its rows and disables Stop"
  (check-equal? '("stardust.queries.unsubscribe" (("subscription" . "q1"))) (click! "Stop"))
  (shows "*stardust live: notes*" "ended · tx 430\nStop\n[{e #link 84}]\n")
  (test-runner:wait-until (lambda () (equal? "true" (test-user:element-attribute (button-titled "Stop") "aria-disabled"))))
  (let ([before (sent)])
    (test-user:click-element! (button-titled "Stop"))
    (test-user:settle)
    (check-equal? before (sent))))

(test "stardust:subscribe subscribes to the defquery at point, and killing its live buffer unsubscribes"
  (layout:select! (car (views:showing b)))
  (views:set-point! (layout:selected-view) (+ (document:line-start (buffers:document b) 2) 5))
  (let ([before (sent)])
    (stardust-test/server:press-until-ended! "C-c q" stardust:subscribe)
    (test-runner:wait-until (lambda () (> (sent) before))))
  (check-equal? `("stardust.queries.subscribe" (("uri" . ,uri) ("position" ("line" . 1) ("character" . 5)) ("comment" . #f)))
                (stardust-test/server:last-command))
  (shows "*stardust live: notes*<2>" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
  (let ([before (sent)])
    (buffers:kill! (live "*stardust live: notes*<2>"))
    (test-runner:wait-until (lambda () (> (sent) before))))
  (check-equal? '("stardust.queries.unsubscribe" (("subscription" . "q2"))) (stardust-test/server:last-command)))

(keys:bind! keys:global "C-c l" lsp:code-lens)

(test "the Subscribe lens run with C-u asks the server for its comment"
  (layout:select! (car (views:showing b)))
  (views:set-point! (layout:selected-view) (document:line-start (buffers:document b) 2))
  (stardust-test/server:answer! "Subscribe")
  ;; The comment the server then writes is sent as a newer version.
  (let ([before (sent)] [version (sent-version)])
    (stardust-test/server:press-until-ended! "C-u C-c l" lsp:code-lens)
    (test-runner:wait-until (lambda () (> (sent) before)))
    (check-equal? '(("Code lens: " "Evaluate" "Subscribe")) (stardust-test/server:asked!))
    (check-equal? `(("uri" . ,uri) ("version" . ,version) ("position" ("line" . 1) ("character" . 0)) ("comment" . #t))
                  (cadr (stardust-test/server:last-command))))
  (test-runner:wait-for-value (string-append (substring source 0 (- (string-length source) 1)) "\n   ; live => []\n")
    (lambda () (stardust-test/server:text b)))
  (shows "*stardust live: notes*<2>" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
  (buffers:kill! (live "*stardust live: notes*<2>"))
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) source))

(define (subscribe-at! buffer line column)
  (layout:switch-to-buffer buffer)
  (test-user:settle)
  (views:set-point! (layout:selected-view) (+ (document:line-start (buffers:document buffer) line) column))
  (let ([before (sent)])
    (stardust-test/server:press-until-ended! "C-c q" stardust:subscribe)
    (test-runner:wait-until (lambda () (> (sent) before)))))

(test "a connection lost ends its live buffers"
  (subscribe-at! b 2 0)
  (shows "*stardust live: notes*<2>" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
  (lsp:notify (connection) "exit" 'null)
  (shows "*stardust live: notes*<2>" (string-append "ended: connection closed\nStop\n" first-rows))
  (buffers:kill! (live "*stardust live: notes*<2>")))

(test "closing the source ends its subscription: the server's done, which then names no document, ends the live buffer"
  (connect! b)
  (let ([more-path (in-project "namespaces/live/more.dust")])
    (stardust-test/server:write-file! more-path "(defquery more [] {find [?e] where [[?e more]]})\n")
    (let ([more (stardust-test/server:visit! more-path)])
      (test-runner:wait-until (lambda () (stardust-test/server:stardust-connection more)))
      (subscribe-at! more 1 0)
      (shows "*stardust live: more*" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
      (buffers:kill! more)
      (shows "*stardust live: more*" (string-append "ended · tx 426\nStop\n" first-rows))
      (buffers:kill! (live "*stardust live: more*")))))

(test "an event that comes before the subscribe answer is shown once the live buffer opens"
  (stardust-test/server:configure! '(event-first . #t))
  (subscribe-at! b 2 0)
  (shows "*stardust live: notes*<2>" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
  (stardust-test/server:configure!)
  (buffers:kill! (live "*stardust live: notes*<2>")))

(define (live-named-by-id)
  (find (lambda (l) (let ([n (buffers:name l)]) (and (>= (string-length n) 17) (string=? "*stardust live: q" (substring n 0 17)))))
        (buffers:all)))

(test "a code action naming a line the buffer no longer has still opens a live buffer, named by its subscription, with a Stop"
  (let ([before (sent)])
    (lsp:execute-command (connection)
      `(("command" . "stardust.queries.subscribe")
        ("arguments" . #((("uri" . ,uri) ("position" ("line" . 99) ("character" . 0)))))))
    (test-runner:wait-until (lambda () (> (sent) before))))
  (test-runner:wait-until live-named-by-id)
  (test-runner:wait-for-value (string-append "live · 3 rows · tx 426\nStop\n" first-rows)
    (lambda () (stardust-test/server:text (live-named-by-id))))
  (buffers:kill! (live-named-by-id)))

(test "each connection numbers its subscriptions from q1, so an event reaches only the live buffer of its own connection"
  (let* ([other-root (string-append (getenv "HOME") "/other")]
         [other-path (string-append other-root "/namespaces/x/items.dust")])
    (stardust-test/server:write-file! (string-append other-root "/config.dust") "{}\n")
    (stardust-test/server:write-file! other-path "(defquery items [] {find [?e] where [[?e item]]})\n")
    (let ([o (stardust-test/server:visit! other-path)])
      (connect! o)
      (check (not (eq? (stardust-test/server:stardust-connection o) (connection))))
      (lsp:disconnect (connection))
      (connect! b)
      (subscribe-at! b 2 0)
      (subscribe-at! o 1 0)
      (shows "*stardust live: notes*<2>" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
      (shows "*stardust live: items*" (string-append "live · 3 rows · tx 426\nStop\n" first-rows))
      (lsp:notify (stardust-test/server:stardust-connection o) "fake/event"
        '(("subscription" . "q1") ("rows" . 0) ("tx" . 500) ("result" . "[]")))
      (shows "*stardust live: items*" "live · 0 rows · tx 500\nStop\n[]\n")
      (check-equal? (string-append "live · 3 rows · tx 426\nStop\n" first-rows) (stardust-test/server:text (live "*stardust live: notes*<2>"))))))
