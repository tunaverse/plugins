#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (web-test relay) (views-test settled))

;; A character goes as the browser sends one typed into text it edits:
;; a key down that the page leaves to the browser, and the browser's
;; insertion. Inputs reach Tuna late and in order, as over a slow connection, while
;; the page's __delay is above 0; the page's answers to Tuna's questions
;; go at once, so a run of moves ends within a test's time. Each caret
;; is read against the box the carets are laid in, which moves with the
;; text: a scroll moves none, nor does a screen that draws the rows from
;; another first row, which moves the rows' own element. It is read
;; after the frame is drawn: a screen that came in before the reading is
;; not what the page drew.
(define script
  (string-append web-test/relay:script
    ";(() => { const plain = window.fetch; let last = Promise.resolve(); window.__delay = 0;"
    " window.fetch = (url, options) => {"
    "   if (!String(url).endsWith('/input') || window.__delay === 0 || !String(options?.body).startsWith('{\"event\"')) return plain(url, options);"
    "   const due = Date.now() + window.__delay;"
    "   const sent = last.then(() => new Promise((done) => setTimeout(done, Math.max(0, due - Date.now())))).then(() => plain(url, options));"
    "   last = sent.catch(() => null); return sent; };"
    " window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message)));"
    " window.__posted = 0; document.addEventListener('tuna-post', (e) => { window.__posted = e.detail?.event?.n ?? window.__posted; }, { capture: true });"
    " const frame = () => new Promise((done) => requestAnimationFrame(done));"
    " const screen = () => document.querySelector('main#screen')?.dataset.count;"
    " const drawn = () => new Promise((done) => { const c = new MessageChannel(); c.port1.onmessage = done; c.port2.postMessage(0); });"
    " window.__caret = (id) => { const v = document.getElementById('view-' + id);"
    "   const c = v.shadowRoot.querySelector('#carets > [part~=\"primary\"]:not([hidden])'); if (c === null) return null;"
    "   const r = c.getBoundingClientRect(); const h = c.parentElement.getBoundingClientRect();"
    "   const s = v.shadowRoot.getElementById('scroller').getBoundingClientRect();"
    "   return [Math.round(r.left - h.left), Math.round(r.top - h.top), r.top >= s.top - 1 && r.bottom <= s.bottom + 1]; };"
    " window.__keys = async (id, keys, frames) => { const seen = [];"
    "   for (const k of keys) { const [key, shift] = Array.isArray(k) ? k : [k, false];"
    "     const target = document.activeElement;"
    "     if (target.dispatchEvent(new KeyboardEvent('keydown', { key, code: key, shiftKey: shift, bubbles: true, cancelable: true })) && [...key].length === 1)"
    "       target.dispatchEvent(new InputEvent('beforeinput', { inputType: 'insertText', data: key, bubbles: true, cancelable: true }));"
    "     seen.push(window.__caret(id));"
    "     for (let i = 0; i < frames; i++) { await frame(); const was = screen(); await drawn(); seen.push(screen() === was ? window.__caret(id) : 'unseen'); } }"
    "   return seen; };"
    " window.__cursor = (m, id) => { const cs = m.displayed(document.getElementById('view-' + id))?.cursors;"
    "   if (cs === undefined || cs === window.__cursorsSeen) return null; window.__cursorsSeen = cs;"
    "   return [cs[0].point, cs[0].mark === null || cs[0].mark === cs[0].point ? false : cs[0].mark]; };"
    " window.__cursorsAfter = async (id, keys) => { const m = await import('views-layer'); const seen = [window.__cursor(m, id)];"
    "   for (const [key, shiftKey] of keys) {"
    "     const target = document.activeElement;"
    "     if (target.dispatchEvent(new KeyboardEvent('keydown', { key, code: key, shiftKey, bubbles: true, cancelable: true })) && key.length === 1)"
    "       target.dispatchEvent(new InputEvent('beforeinput', { inputType: 'insertText', data: key, bubbles: true, cancelable: true }));"
    "     seen.push(window.__cursor(m, id)); }"
    "   return seen; };"
    " })();"))

(define (delay! page ms) (views-test/settled:evaluate page (format "(window.__delay = ~a, true)" ms)))

(define (caret page view) (views-test/settled:evaluate page (format "window.__caret(~a)" (views:id view))))

(define (inputs-ended page)
  (views-test/settled:evaluate page
    "(() => { const told = JSON.parse(document.querySelector('main#screen').dataset.inputs); return [told[0], window.__posted]; })()"))

(define (wait-for-inputs! page view)
  (test-runner:wait-until (lambda () (let ([e (inputs-ended page)]) (>= (vector-ref e 0) (vector-ref e 1)))) (lambda () (inputs-ended page)))
  (views-test/settled:settle! page (views:id view)))

(define (at x) (vector (vector-ref x 0) (vector-ref x 1)))

;; Two carets stand at one place where they are within a pixel: each is
;; read rounded against text whose own edge may fall between pixels.
(define (same? a b)
  (and (vector? a) (vector? b) (<= (abs (- (vector-ref a 0) (vector-ref b 0))) 1) (<= (abs (- (vector-ref a 1) (vector-ref b 1))) 1)))

;; Where each caret seen stands among the confirmed ones, in order: the
;; first confirmed caret at the same place at or after where the one
;; before stood; #f for a caret no confirmed caret from there on stands at.
(define (places seen confirmed)
  (let next ([seen seen] [from 0] [acc '()])
    (if (null? seen)
        (reverse acc)
        (let loop ([k from])
          (cond
            [(= k (length confirmed)) (next (cdr seen) from (cons #f acc))]
            [(same? (car seen) (list-ref confirmed k)) (next (cdr seen) k (cons k acc))]
            [else (loop (+ k 1))])))))

;; KEYS, each the browser's name of a key and Tuna's, pressed in VIEW of
;; PAGE after RESET!, at 800 ms two frames apart and then one at a time
;; with nothing pending: the caret each key showed at once is where Tuna
;; put the cursor for it, and every caret seen at a frame is inside the
;; view and stands where Tuna put it after some of the keys so far.
(define (check-keys! page view reset! keys)
  (reset!)
  (delay! page 800)
  (let* ([before (caret page view)]
         [seen (vector->list (views-test/settled:evaluate page
                               (format "window.__keys(~a, [~a], 2)" (views:id view)
                                       (apply string-append (map (lambda (k i) (format "~a~s" (if (= i 0) "" ",") (car k))) keys (iota (length keys)))))))])
    (wait-for-inputs! page view)
    (delay! page 0)
    (reset!)
    (let* ([confirmed (cons before (let loop ([keys keys] [acc '()])
                                     (if (null? keys)
                                         (reverse acc)
                                         (begin
                                           (test-browser:press! page (cdar keys))
                                           (views-test/settled:settle! page (views:id view))
                                           (loop (cdr keys) (cons (caret page view) acc))))))]
           [frames (let loop ([seen seen] [k 0] [acc '()])
                     (cond
                       [(null? seen) (reverse acc)]
                       [(or (= (mod k 3) 0) (equal? (car seen) "unseen")) (loop (cdr seen) (+ k 1) acc)]
                       [else (loop (cdr seen) (+ k 1) (cons (car seen) acc))]))]
           [at-once (let loop ([seen seen] [acc '()])
                      (if (null? seen) (reverse acc) (loop (list-tail seen 3) (cons (car seen) acc))))])
      (check-equal? '() (filter (lambda (c) (not (and (vector? c) (vector-ref c 2)))) frames))
      (check-equal? '() (filter not (places frames confirmed)))
      (check-equal? '() (filter (lambda (k) (not (same? (list-ref at-once k) (list-ref (cdr confirmed) k)))) (iota (length keys)))))))

;; START!, such as a click, and then KEYS, by Tuna's names, in VIEW of
;; PAGE after RESET!, with Tuna's screens 800 ms away and then one at a
;; time with nothing pending: the point and mark of the cursor the page
;; shows at once after each are those Tuna then gives it. A key that
;; shows nothing until its screen has #f for them.
(define browser-names
  '(("<down>" . "ArrowDown") ("<up>" . "ArrowUp") ("<left>" . "ArrowLeft") ("<right>" . "ArrowRight") ("<home>" . "Home") ("<end>" . "End")))

(define (key-js key)
  (let* ([shift? (char=? (string-ref key 0) #\S)] [name (if shift? (substring key 2 (string-length key)) key)])
    (format "[~s,~a]" (cdr (or (assoc name browser-names) (cons name name))) (if shift? "true" "false"))))

(define (cursors-shown page view keys)
  (vector->list
    (views-test/settled:evaluate page
      (format "window.__cursorsAfter(~a, [~a])" (views:id view)
              (apply string-append (map (lambda (k i) (string-append (if (= i 0) "" ",") (key-js k))) keys (iota (length keys))))))))

(define (cursor view)
  (let ([p (views:point view)] [m (views:mark view)])
    (vector p (and m (not (= m p)) m))))

(define check-cursors!
  (case-lambda
    [(page view reset! keys) (check-cursors! page view reset! #f keys)]
    [(page view reset! start! keys)
     (reset!)
     (delay! page 800)
     (when start! (start!))
     (let* ([all (cursors-shown page view keys)] [shown (map (lambda (c) (and (vector? c) c)) (if start! all (cdr all)))])
       (wait-for-inputs! page view)
       (delay! page 0)
       (reset!)
       (when start! (start!) (views-test/settled:settle! page (views:id view)))
       (check-equal?
         (let loop ([keys keys] [acc (if start! (list (cursor view)) '())])
           (if (null? keys)
               (reverse acc)
               (begin
                 (test-browser:press! page (car keys))
                 (views-test/settled:settle! page (views:id view))
                 (loop (cdr keys) (cons (cursor view) acc)))))
         shown))]))

(define (errors page) (views-test/settled:evaluate page "window.__errors"))
