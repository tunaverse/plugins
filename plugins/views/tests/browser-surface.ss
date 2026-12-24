#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (tables) (web) (keys) (haml) (views) (layout)
        (layout-split) (buffers) (document) (web-test relay) (views-test md) (views-test settled) (views-test box))

;; A view drawn in another's lines is as tall as its content, and so
;; scrolls nothing, unless what draws it gives it a height.
(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/nested.css")
  (lambda (p) (put-string p ".view-lines .view { block-size: 200px; }\n"))
  'replace)

(tables:set! web:stylesheets 'nested "nested.css")
(keys:bind! keys:global "<down-mouse-1>" keys:ignore)
(keys:bind! keys:global "<mouse-1>" keys:ignore)
(test-runner:wait-for-batch)

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (mouse! type x y . more)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (append (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))) more)))))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (posts) (evaluate "window.__relay.log.length"))

(define (items-from from kind type)
  (filter (lambda (item) (and item (equal? type (field item "type"))))
          (map (lambda (body) (field (string->json body) kind))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

(define (rests-from from)
  (map (lambda (item) (field item "id"))
       (filter (lambda (item) (field item "rest")) (items-from from "report" "view"))))

(define (frames! n)
  (evaluate (format "(async () => { for (let i = 0; i < ~a; i++) await new Promise((done) => requestAnimationFrame(done)); return true; })()" n)))

(define (lines name n) (apply string-append (map (lambda (i) (format "~a ~a\n" name (+ i 1))) (iota n))))

(define (scroller v) (format "scrollBox(document.getElementById('view-~a'))" (views:id v)))

;; A scroller under a hand keeps its box's size as a style of its own.
(define (pinned? v) (evaluate (format "~a.style.blockSize !== ''" (scroller v))))

(define (scroll-top v) (evaluate (format "~a.scrollTop" (scroller v))))

;; The view keeps a gutter for its scroll bar, so the bar has a width
;; and a press in the gutter is on it.
(define (bar v)
  (let ([at (evaluate (format (string-append "(() => { const s = ~a; const r = s.getBoundingClientRect();"
                                             " return [s.offsetWidth - s.clientWidth, r.right - (s.offsetWidth - s.clientWidth) / 2, r.top + r.height / 2]; })()")
                        (scroller v)))])
    (check (> (vector-ref at 0) 0))
    (cons (vector-ref at 1) (vector-ref at 2))))

(define (press! at) (mouse! "mousePressed" (car at) (cdr at) (cons "button" "left") (cons "buttons" 1) (cons "clickCount" 1)))

(define (release! at) (mouse! "mouseReleased" (car at) (cdr at) (cons "button" "left") (cons "buttons" 0) (cons "clickCount" 1)))

(define (wheel! v turn)
  (let ([at (evaluate (format "(() => { const r = ~a.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()" (scroller v)))])
    (mouse! "mouseWheel" (vector-ref at 0) (vector-ref at 1) (cons "deltaX" 0) (cons "deltaY" turn))))

(define inner (views:make (buffers:make (buffers:free-name "inner") (lines "inner" 300))))

(define around (buffers:make (buffers:free-name "outer") (lines "outer" 300)))

(buffers:insert! around (document:line-start (buffers:document around) 3)
  (views:view (list (cons 'view (views:id inner)) (cons 'buffer (buffers:name (views:buffer inner))))))

(layout:switch-to-buffer around)

(define outer (layout:selected-view))

(settle! outer)
(settle! inner)

(test "a press on a view's scroll bar is the scroller's: nothing is posted for the pointer and the box is pinned until the release; a press on the bar of a view inside it pins both, and the rest that follows is the inner view's alone; a press on the bar of a view under a hand brings no rest of its own; a press on text pins nothing"
  (let ([from (posts)] [at (bar outer)])
    (press! at)
    (check-equal? '(#t #f) (list (pinned? outer) (pinned? inner)))
    (release! at)
    (check-equal? '(#f #f) (list (pinned? outer) (pinned? inner)))
    (settle! outer)
    (check-equal? '() (items-from from "event" "pointer"))
    (check-equal? (list (views:id outer)) (rests-from from)))
  (let ([from (posts)] [at (bar inner)])
    (press! at)
    (check-equal? '(#t #t) (list (pinned? outer) (pinned? inner)))
    (release! at)
    (check-equal? '(#f #f) (list (pinned? outer) (pinned? inner)))
    (settle! outer)
    (settle! inner)
    (check-equal? '() (items-from from "event" "pointer"))
    (check-equal? (list (views:id inner)) (rests-from from)))
  ;; A finger that has left the view leaves the hand on it until something
  ;; brings rest. A press on the view's own bar is not that something.
  (let ([from (posts)] [at (bar outer)])
    (evaluate (format (string-append "(() => { const s = ~a; s.dispatchEvent(new Event('touchstart'));"
                                     " const lifted = new Event('touchend'); Object.defineProperty(lifted, 'touches', { value: [] });"
                                     " s.dispatchEvent(lifted); return true; })()")
                (scroller outer)))
    (check (pinned? outer))
    (press! at)
    (check (pinned? outer))
    (wheel! outer 300)
    (test-runner:wait-until (lambda () (> (scroll-top outer) 100)))
    (release! at)
    (test-runner:wait-until (lambda () (not (pinned? outer))))
    (settle! outer)
    (check-equal? (list (views:id outer)) (rests-from from))
    (wheel! outer -300)
    (test-runner:wait-until (lambda () (= (scroll-top outer) 0)))
    (settle! outer))
  (let* ([from (posts)]
         [line (test-browser:call
                 (lambda () (element-box (list-ref (page-query page (format "#view-~a > .view-lines > .line" (views:id outer))) 1))))]
         [at (cons (+ (rectangle-x line) 20) (+ (rectangle-y line) (/ (rectangle-height line) 2)))])
    (press! at)
    (check-equal? '(#f #f) (list (pinned? outer) (pinned? inner)))
    (release! at)
    (settle! outer)
    (check-equal? '("down" "up") (map (lambda (item) (field item "action")) (items-from from "event" "pointer")))
    (check-equal? '() (rests-from from))))

;; The inner view stands five lines above the outer view's bottom edge,
;; so its later rows show in its own box and not to the reader.
(test "a watch on a view that another view's edge cuts tells only what shows, and while its question is drawn neither view's extent nor offset changes"
  (let* ([cut (views:make (buffers:make (buffers:free-name "cut") (lines "cut" 300)))]
         [holder (buffers:make (buffers:free-name "holder") (lines "holder" 300))]
         [at (document:line-start (buffers:document holder) 100)])
    (buffers:insert! holder at
      (views:view (list (cons 'view (views:id cut)) (cons 'buffer (buffers:name (views:buffer cut))))))
    (layout:switch-to-buffer holder)
    (let ([outer (layout:selected-view)])
      (settle! outer)
      (let-values ([(columns rows) (views:body-size outer (test-browser:client page))])
        (views:place! outer (document:line-start (buffers:document holder) (- 100 (- rows 5))) (views:edge start)))
      (settle! outer)
      (settle! cut)
      (check-equal? '#(#t #t)
        (evaluate (format (string-append "(() => { const o = ~a.getBoundingClientRect(); const i = ~a.getBoundingClientRect();"
                                         " return [i.top < o.bottom - 40, i.bottom > o.bottom + 40]; })()")
                    (scroller outer) (scroller cut))))
      (let* ([doc (buffers:document (views:buffer cut))]
             [range (lambda (line) (cons (document:line-start doc line) (+ (document:line-start doc line) 3)))])
        (evaluate (format (string-append "(() => { let watched = false;"
                                         " const read = () => { watched ||= document.querySelector('tuna-scroller[question]') !== null;"
                                         "   return [~a, ~a].map((s) => [s.scrollHeight, s.scrollWidth, s.scrollTop, s.scrollLeft].join(' ')).join(' / '); };"
                                         " const seen = new Set([read()]); let on = true;"
                                         " const frame = () => { if (!on) return; seen.add(read()); requestAnimationFrame(frame); };"
                                         " requestAnimationFrame(frame); document.addEventListener('datastar-fetch', () => queueMicrotask(() => seen.add(read())));"
                                         " window.__stopSampling = () => { on = false; seen.add(read()); return [watched, [...seen]]; }; return true; })()")
                    (scroller outer) (scroller cut)))
        (check-equal? (list (list 'ok (range 2) #f)) (views:watch (test-browser:client page) (list (list cut (range 2) (range 9)))))
        (test-browser:wait-for-applied page)
        (frames! 3)
        (let ([sampled (evaluate "window.__stopSampling()")])
          (check-equal? #t (vector-ref sampled 0))
          (check-equal? 1 (vector-length (vector-ref sampled 1))))))))

(define (draw-unclipped node view)
  (haml (:span ([style "overflow: hidden"]) (views:draw-children view node))))

(buffers:define-kind unclipped (inline) (draw draw-unclipped))

(test "text in an inline element shows, whatever overflow the element has"
  (let ([b (buffers:make (buffers:free-name "unclipped") (views-test/md:doc '() (views-test/md:para '() "a " (unclipped '() "word") "\n")))])
    (layout:switch-to-buffer b)
    (settle! (layout:selected-view))
    (check-equal? '((ok (5 . 7))) (views:watch (test-browser:client page) (list (list (layout:selected-view) '(5 . 7)))))))

;; Rows cut from the end in the screen that draws a question shrink what
;; the stand-in below stands for, and the page must size that stand-in
;; before it answers.
(test "rows cut from a view's end in the screen that draws a question leave the view its settled scroll height in every frame the question is drawn"
  (let ([watched (buffers:make (buffers:free-name "watched") (lines "watched" 600))])
    (layout:switch-to-buffer watched)
    (let* ([v (layout:selected-view)] [doc (buffers:document watched)]
           [range (cons (document:line-start doc 2) (+ (document:line-start doc 2) 3))])
      (settle! v)
      (evaluate (format (string-append "(() => { const s = ~a; const seen = []; let on = true;"
                                       " const frame = () => { if (!on) return; seen.push([document.querySelector('tuna-scroller[question]') !== null, s.scrollHeight]);"
                                       "   requestAnimationFrame(frame); };"
                                       " requestAnimationFrame(frame);"
                                       " window.__stopSampling = () => { on = false; return seen; }; return true; })()")
                  (scroller v)))
      (let ([before (evaluate (format "~a.scrollHeight" (scroller v)))])
        (buffers:replace! watched (document:line-start doc 300) (- (document:length doc) 1) "")
        (check-equal? (list (list 'ok range)) (views:watch (test-browser:client page) (list (list v range))))
        (settle! v)
        (let ([after (evaluate (format "~a.scrollHeight" (scroller v)))]
              [drawn (filter (lambda (sample) (vector-ref sample 0)) (vector->list (evaluate "window.__stopSampling()")))])
          (check (< after (- before 1000)))
          (check (pair? drawn))
          (check-equal? '() (filter (lambda (sample) (not (= after (vector-ref sample 1)))) drawn)))))))

(define b (buffers:make (buffers:free-name "long") (lines "line" 500)))

(define (extents v) (format "(() => { const s = ~a; return [s.scrollHeight, s.scrollWidth, s.clientHeight, s.clientWidth].join(' '); })()" (scroller v)))

(test "every row replaced under a hand: from the press to the release the box and its scroll extents do not change, and the release is one rest"
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (settle! v)
    (let ([from (posts)] [at (bar v)] [showing (evaluate (format "document.getElementById('view-~a').getAttribute('showing')" (views:id v)))])
      (press! at)
      (check (pinned? v))
      (let ([before (evaluate (extents v))])
        (evaluate (format (string-append "(() => { const read = () => ~a; const seen = new Set([read()]); let on = true;"
                                         " const frame = () => { if (!on) return; seen.add(read()); requestAnimationFrame(frame); };"
                                         " requestAnimationFrame(frame); document.addEventListener('datastar-fetch', () => queueMicrotask(() => seen.add(read())));"
                                         " window.__stopSampling = () => { on = false; seen.add(read()); return [...seen]; }; return true; })()")
                    (extents v)))
        (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (lines "another row, and longer than it was" 400))
        (test-browser:wait-for-applied page)
        (frames! 3)
        (check-equal? "another row, and longer than it was 1"
          (test-browser:call (lambda () (element-text (car (page-query page (format "#view-~a .line" (views:id v))))))))
        (check-equal? showing (evaluate (format "document.getElementById('view-~a').getAttribute('showing')" (views:id v))))
        (check (pinned? v))
        (check-equal? (vector before) (evaluate "window.__stopSampling()")))
      (release! at)
      (check-equal? #f (pinned? v))
      (settle! v)
      (check-equal? (list (views:id v)) (rests-from from)))))

(test "a view whose element a layout change moves while a hand holds it keeps its element, its pin and the offset the hand gave it, and tells one rest at the release"
  (let* ([v (layout:selected-view)] [at (bar v)])
    (settle! v)
    (evaluate (format "document.getElementById('view-~a').__kept = true" (views:id v)))
    (let ([from (posts)])
      (press! at)
      (wheel! v 1300)
      (test-runner:wait-until (lambda () (> (scroll-top v) 1000)))
      (frames! 3)
      (let ([offset (scroll-top v)])
        (layout-split:split-view! v (layout-split:direction row))
        (test-browser:wait-for-applied page)
        (frames! 3)
        (check-equal? (list #t #t offset)
                      (list (evaluate (format "document.getElementById('view-~a').__kept === true" (views:id v))) (pinned? v) (scroll-top v)))
        (release! at)
        (check-equal? #f (pinned? v))
        (settle! v)
        (check-equal? offset (scroll-top v))
        (check-equal? (list (views:id v)) (rests-from from))))))
