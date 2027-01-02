#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (native) (web) (keys) (commands) (browse-url))

(define page (test-browser:open))

;; A page may open a tab only while its user acts on it, and the call
;; runs as its screen arrives.
(test "a new tab the browser blocks is told to Tuna, which warns with the address"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (browse-url:open "https://tuna.example/guide" (test-browser:client page))
                      (test-user:show! "opened|")
                      (test-browser:wait-for-applied page))
                    1)])
    (check (warning? (car reported)))
    (check-equal? '("The browser blocked the new tab for https://tuna.example/guide") (map condition-message reported))))

(test "a blocked tab for a private address is told without it"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (browse-url:open-private "https://tuna.example/in?state=s3cret" (test-browser:client page))
                      (test-browser:wait-for-applied page))
                    1)])
    (check-equal? '("The browser blocked the new tab; open the address by its link") (map condition-message reported))))

(define (evaluate page expression)
  (let ([result (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" result))))))

(define pdf (web:publish! (string->utf8 "%PDF-1.4") "application/pdf" "a.pdf"))

(commands:define-command (open-pdf) "Opens the PDF." (browse-url:open-published pdf (web:current-client)))

(test "a published path opened by a key opens in a new tab at the page's own origin, which cannot reach Tuna's page"
  (let ([page (test-browser:open (page-options)
                "const open = window.open; window.open = (...from) => (window.tab = open.apply(window, from));")])
    (keys:bind! keys:global "C-c p" open-pdf)
    (check-equal? '()
      (test-runner:reports-during
        (lambda ()
          (test-browser:press! page "C-c p")
          (test-browser:wait-for-applied page))))
    (test-runner:wait-until (lambda () (equal? pdf (evaluate page "window.tab?.location.pathname ?? ''"))))
    (check-equal? #t (evaluate page "window.tab.location.origin === location.origin && window.tab.opener === null"))))

(test "a published path whose tab the browser blocks is told with its whole address, which the user can open himself"
  (check-equal? (list (string-append "The browser blocked the new tab for " (evaluate page "location.origin") pdf))
    (map condition-message
         (test-runner:reports-during
           (lambda ()
             (browse-url:open-published pdf (test-browser:client page))
             (test-browser:wait-for-applied page))
           1))))

(define app
  "window.opened = [];
   window.open = () => { window.opened.push('tab'); return null; };
   window.tunaApp = Object.assign(new EventTarget(), {
     postMessage(text) {
       const message = JSON.parse(text);
       if (message.type === 'open-url') window.opened.push(message.url);
       if (message.type !== 'hello') return;
       const data = JSON.stringify({ type: 'app', system: 'macos', abilities: ['open-url'], buttons: null });
       this.dispatchEvent(new MessageEvent('message', { data }));
     },
   });")

(test "in an app that opens links the page opens no tab, and gives the app a published path's whole address; nothing warns"
  (let* ([page (test-browser:open (page-options) app)] [client (test-browser:client page)])
    (test-runner:wait-until (lambda () (native:can? client (native:ability open-url))))
    (check-equal? '()
      (test-runner:reports-during
        (lambda ()
          (browse-url:open "https://tuna.example/guide" client)
          (test-browser:wait-for-applied page))))
    (check-equal? "[\"https://tuna.example/guide\"]" (evaluate page "JSON.stringify(window.opened)"))
    (check-equal? '()
      (test-runner:reports-during
        (lambda ()
          (browse-url:open-published pdf client)
          (test-browser:wait-for-applied page))))
    (check-equal? (evaluate page "location.origin") (evaluate page "new URL(window.opened[1]).origin"))
    (check-equal? (list 2 pdf)
      (list (evaluate page "window.opened.length") (evaluate page "new URL(window.opened[1]).pathname")))))
