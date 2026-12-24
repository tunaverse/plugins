#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (keys) (commands) (editing) (kill-ring) (clipboard) (ask) (minibuffer) (views-test settled))

;; Keeps every text the prompt's input held on the page, a key's preview
;; included, and all the page was sent, so what was gone by the next look
;; is seen too.
(define watching-js
  "(() => {
     window.__inputs = [];
     window.__sent = '';
     const fetched = window.fetch;
     window.fetch = async (...args) => {
       const response = await fetched(...args);
       if (response.body === null) return response;
       const [own, seen] = response.body.tee();
       (async () => {
         const reader = seen.getReader(), decoder = new TextDecoder();
         for (;;) {
           const { done, value } = await reader.read();
           if (done) return;
           window.__sent += decoder.decode(value, { stream: true });
         }
       })().catch(() => {});
       return new Response(own, { status: response.status, statusText: response.statusText, headers: response.headers });
     };
     new MutationObserver(() => {
       const text = [...document.querySelectorAll('.minibuffer-input')].map((e) => e.textContent).join('|');
       if (window.__inputs.at(-1) !== text) window.__inputs.push(text);
     }).observe(document, { subtree: true, childList: true, characterData: true });
   })()")

(define (open) (test-browser:open (page-options [width 800] [height 500]) watching-js))

(define laptop (open))

(define phone (open))

(define answer 'waiting)

(commands:define-command (ask-password)
  "Reads a password and keeps it."
  (set! answer (ask:password "Password: ")))

(keys:bind! keys:global "C-c p" ask-password)

(define (start!)
  (set! answer 'waiting)
  (test-browser:press! laptop "C-c p")
  (wait-for-input! laptop "")
  (wait-for-input! phone ""))

(define (evaluate page js) (views-test/settled:evaluate page js))

(define (input page) (evaluate page "document.querySelector('.minibuffer-input')?.textContent ?? 'none'"))

(define (wait-for-input! page text)
  (test-runner:wait-until (lambda () (equal? text (input page))) (lambda () (input page))))

(define (shown page) (vector->list (evaluate page "window.__inputs.splice(0)")))

(define (sent? page text) (evaluate page (format "window.__sent.includes(~s)" text)))

(define (dots? text) (for-all (lambda (c) (char=? c #\•)) (string->list text)))

(test "a password typed or pasted reaches no page, not even for the moment before Tuna answers a key, and no browser's typing aids"
  (start!)
  (check-equal? '("keys" "false" "off" "off")
    (vector->list
      (evaluate laptop
        "(() => { const lines = document.querySelector('.minibuffer-input').closest('.view-lines'); return [lines.dataset.input, ...['spellcheck', 'autocorrect', 'autocapitalize'].map((name) => lines.getAttribute(name))]; })()")))
  (test-browser:type! laptop "hunter")
  (evaluate laptop "(() => { const data = new DataTransfer(); data.setData('text/plain', 'pasted'); document.body.dispatchEvent(new ClipboardEvent('paste', { clipboardData: data, bubbles: true })); })()")
  (wait-for-input! laptop "••••••••••••")
  (wait-for-input! phone "••••••••••••")
  (test-browser:press! laptop "C-a C-f DEL")
  (wait-for-input! laptop "•••••••••••")
  (for-each
    (lambda (page)
      (let ([texts (shown page)])
        (check-equal? '() (remp dots? texts))
        (check (member "••••••" texts))))
    (list laptop phone))
  (check-equal? '(#f #f #f #f) (map (lambda (page text) (sent? page text)) (list laptop phone laptop phone) '("hunt" "hunt" "pasted" "pasted")))
  (check (sent? phone "•"))
  (test-browser:press! laptop "RET")
  (test-runner:wait-until (lambda () (not (eq? answer 'waiting))))
  (check-equal? "unterpasted" answer))

(test "TAB shows the password on the page it was typed on alone"
  (start!)
  (test-browser:type! laptop "s3cret")
  (test-browser:press! laptop "TAB")
  (wait-for-input! laptop "s3cret")
  (test-browser:press! laptop "C-b C-b DEL")
  (wait-for-input! laptop "s3cet")
  (wait-for-input! phone "•••••")
  (check-equal? '() (remp dots? (remove "none" (shown phone))))
  (test-browser:press! laptop "TAB")
  (wait-for-input! laptop "•••••")
  (test-browser:press! laptop "C-g"))
