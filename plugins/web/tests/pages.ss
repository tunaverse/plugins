#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (json) (tables) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define (named sxml name) (web-test/http:elements-named sxml name))

(define (screen-of sxml)
  (find (lambda (main) (equal? "screen" (web-test/http:element-attribute main "id"))) (named sxml 'main)))

(define (drawing ended)
  (ended)
  (for-each (lambda (client) (web:send-screen! client (haml (:p "drawn")) "drawn - Tuna")) (web:clients)))

(test "a page declares that it suits light and dark, so the browser paints the device's background first"
  (let ([meta (find (lambda (m) (equal? "color-scheme" (web-test/http:element-attribute m "name")))
                    (named (web-test/http:page-markup (web-test/http:page)) 'meta))])
    (check-equal? "light dark" (web-test/http:element-attribute meta "content"))))

(test "a page links Tuna's icon for its tab and for a phone's home screen, and both are served"
  (let ([links (named (web-test/http:page-markup (web-test/http:page)) 'link)])
    (for-each
      (lambda (rel type)
        (let* ([link (find (lambda (l) (equal? rel (web-test/http:element-attribute l "rel"))) links)]
               [r (web-test/http:get (web-test/http:element-attribute link "href"))])
          (check-equal? (list 200 type) (list (web-test/http:status r) (web-test/http:header r "content-type")))))
      '("icon" "apple-touch-icon") '("image/x-icon" "image/png"))))

(test "a page served before any screen carries an empty screen"
  (check-equal? '(main (\x40; (id "screen"))) (screen-of (web-test/http:page-markup (web-test/http:page)))))

(test "a page carries the screen and title the batch that added its client drew, and its stream sends neither again"
  (advice-add! batch-ended drawing)
  (let* ([p (web-test/http:page)] [sxml (web-test/http:page-markup p)])
    (check-equal? '("drawn") (map web-test/http:element-text (named (screen-of sxml) 'p)))
    (check-equal? '("drawn - Tuna") (map web-test/http:element-text (named sxml 'title)))
    (web-test/http:connect! p)
    (check-equal? 'timeout (web-test/http:next p 0.2)))
  (advice-remove! batch-ended drawing))

(test "a page's body ends with its screen"
  (let* ([sxml (web-test/http:page-markup (web-test/http:page))]
         [body (car (named sxml 'body))])
    (check-equal? '() (cdr (memq (screen-of sxml) body)))))

(define (body-attribute page name)
  (web-test/http:element-attribute (car (named (web-test/http:page-markup page) 'body)) name))

(test "a page's body declares the two signals its posts carry, its client and no screen applied, posts each item it hears of once, opens its stream and says goodbye as it goes"
  (let ([p (web-test/http:page)])
    (check-equal? (list (cons "client" (web-test/http:id p)) '("applied" . 0))
                  (string->json (body-attribute p "data-signals")))
    (check-equal? (string-append "@post('/input', {payload: {...evt.detail, client: $client, applied: $applied}, "
                                 "requestCancellation: 'disabled', retry: 'never'})")
                  (body-attribute p "data-on:tuna-post__prevent"))
    (check-equal? "@get('/screen', {filterSignals: {include: '^client$'}, retry: 'always', retryMaxWait: 5000, retryMaxCount: 1000000000})"
                  (body-attribute p "data-init"))
    (check-equal? (string-append "document.hidden || " (body-attribute p "data-init")) (body-attribute p "data-on:online__window"))
    (check-equal? "evt.persisted || !location.protocol.startsWith('http') || navigator.sendBeacon('/goodbye', JSON.stringify({client: $client}))"
                  (body-attribute p "data-on:pagehide__window"))))

(test "a page's body names its client where page code that sends no item reads it"
  (let ([p (web-test/http:page)])
    (check-equal? (web-test/http:id p) (body-attribute p "data-tuna-client"))))

(test "a page loads its own module from the address that modules importing it by name are given, so the page has it once"
  (let* ([scripts (named (web-test/http:page-markup (web-test/http:page)) 'script)]
         [type? (lambda (type) (lambda (script) (equal? type (web-test/http:element-attribute script "type"))))]
         [imports (cdr (assoc "imports" (string->json (web-test/http:element-text (find (type? "importmap") scripts)))))])
    (check-equal? "/web/tuna.js" (cdr (assoc "tuna" imports)))
    (check-equal? 1 (length (filter (lambda (script) (equal? "/web/tuna.js" (web-test/http:element-attribute script "src")))
                                    (filter (type? "module") scripts))))))

(test "an entry of web:page-attributes is an attribute of every page's body, written so that the page reads its value as given, and a change of the entries reloads the open pages"
  (let ([open (web-test/http:page)] [expression "@note(evt, \"a < b\" && 'c > d')"])
    (web-test/http:connect! open)
    (check-equal? #f (body-attribute open "data-on:keydown__window"))
    (tables:set! web:page-attributes "data-on:keydown__window" expression)
    (check-equal? '((script "location.reload()") closed) (web-test/http:take open 2))
    (check-equal? expression (body-attribute (web-test/http:page) "data-on:keydown__window"))
    (tables:remove! web:page-attributes "data-on:keydown__window")
    (test-runner:wait-for-batch)
    (check-equal? #f (body-attribute (web-test/http:page) "data-on:keydown__window"))))

(test "an entry whose name could not be an attribute's, or whose value is no string, is reported once and left out"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (tables:set! web:page-attributes "data-on:click onload" "@note()")
                      (tables:set! web:page-attributes "data-on:blur__window" 'note)
                      (tables:set! web:page-attributes "data-on:keyup__window" "@note()")
                      (test-runner:wait-for-batch)
                      (test-runner:wait-for-batch))
                    2)])
    (check-equal? '((web:page-attributes "~s is not an attribute's name with a string" ("data-on:click onload"))
                    (web:page-attributes "~s is not an attribute's name with a string" ("data-on:blur__window")))
                  (map (lambda (c) (list (condition-who c) (condition-message c) (condition-irritants c))) reported)))
  (let ([p (web-test/http:page)])
    (check-equal? '(#f #f "@note()")
                  (map (lambda (name) (body-attribute p name)) '("data-on:click" "data-on:blur__window" "data-on:keyup__window"))))
  (for-each (lambda (name) (tables:remove! web:page-attributes name))
            '("data-on:click onload" "data-on:blur__window" "data-on:keyup__window")))
