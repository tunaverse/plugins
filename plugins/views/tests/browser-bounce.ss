#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "bounce") (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 200)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

;; Chromium keeps a box's offset in its range, so Safari's bounce is
;; played by the page: the offset read runs past the end, and the content
;; is drawn as much higher.
(evaluate
  (format
    "(() => { const view = document.getElementById('view-~a'); const box = scrollBox(view);
       const real = Object.getOwnPropertyDescriptor(Element.prototype, 'scrollTop');
       let past = 0;
       Object.defineProperty(box, 'scrollTop', { get: () => real.get.call(box) + past, set: (to) => real.set.call(box, to) });
       const frames = async (n) => { for (let i = 0; i < n; i++) await new Promise((done) => requestAnimationFrame(done)); };
       window.bounce = async (by) => {
         past = by;
         view.shadowRoot.getElementById('content').style.translate = `0 ${-by}px`;
         box.dispatchEvent(new Event('scroll'));
         await frames(4);
       };
       window.touch = (type, touches) => box.dispatchEvent(Object.assign(new Event(type), { touches }));
       window.lastRow = () => {
         const rows = view.querySelectorAll('[data-tuna-row]');
         return Math.round(rows[rows.length - 1].getBoundingClientRect().bottom - box.getBoundingClientRect().top);
       };
       return true; })()"
    (views:id v)))

(define (view-js expression)
  (evaluate (format "(() => { const box = scrollBox(document.getElementById('view-~a')); return ~a; })()" (views:id v) expression)))

(test "past the end, the last line rises with the bounce of a finger's scroll and comes back with it"
  (view-js "(touch('touchstart', [1]), box.scrollTop = box.scrollHeight, true)")
  (views-test/settled:settle! page (views:id v))
  (let ([rest (evaluate "lastRow()")])
    (for-each
      (lambda (by)
        (evaluate (format "bounce(~a).then(() => true)" by))
        (check-equal? (- rest by) (evaluate "lastRow()")))
      '(40 120 60 0))
    (view-js "(touch('touchend', []), true)")))
