(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (native) (browse-url))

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

(test "in an app that opens links the page opens no tab, and nothing warns"
  (let* ([page (test-browser:open (page-options) app)] [client (test-browser:client page)])
    (test-runner:wait-until (lambda () (native:can? client (native:ability open-url))))
    (check-equal? '()
      (test-runner:reports-during
        (lambda ()
          (browse-url:open "https://tuna.example/guide" client)
          (test-browser:wait-for-applied page))))
    (let ([result (test-browser:call
                    (lambda ()
                      (cdp-call (page-session page) "Runtime.evaluate" '(("expression" . "JSON.stringify(window.opened)")))))])
      (check-equal? "[\"https://tuna.example/guide\"]" (cdr (assoc "value" (cdr (assoc "result" result))))))))
