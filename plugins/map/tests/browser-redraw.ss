#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (buffers) (document) (views) (layout)
        (keys) (editing) (options) (tables) (design-tokens) (ui) (map) (map-test) (map-test page))

(define-values (b m) (map-test:show!))

(define view (layout:selected-view))

(define page (map-test/page:open-map-page))

(define (js expression) (map-test/page:js page expression))

(define (applied!)
  (test-browser:wait-for-applied page))

(define (wait expression) (map-test/page:wait page expression))

(define (zoom) (map-test/page:zoom page 0))

(define (longitude) (map-test/page:longitude page 0))

(define (inside)
  (map-test/page:centre page "tuna-map .map-canvas"))

(test "the map is drawn"
  (applied!)
  (map-test/page:wait-for-maps page 1))

(test "a map hidden and shown again comes back where it was left"
  (let-values ([(x y) (inside)])
    (map-test/page:drag! page x y -80 0))
  (applied!)
  (test-runner:wait-until (lambda () (> (longitude) 10.001)))
  (let ([at (longitude)] [scale (zoom)])
    (layout:switch-to-buffer (buffers:make "elsewhere" "nothing here\n"))
    (applied!)
    (wait "document.querySelectorAll('tuna-map').length === 0")
    (layout:switch-to-buffer b)
    (applied!)
    (map-test/page:wait-for-maps page 1)
    (test-runner:wait-until (lambda () (and (map-test/page:near? at (longitude)) (map-test/page:near? scale (zoom))))))
  (layout:switch-to-buffer b))

(test "two maps on one page each draw, and a command acts on the one at point"
  (let ([second (map-test:add! b)])
    (applied!)
    (map-test/page:wait-for-maps page 2)
    (check-equal? 2 (js "document.querySelectorAll('canvas.maplibregl-canvas').length"))
    (check (js "document.querySelectorAll('tuna-map')[0].id !== document.querySelectorAll('tuna-map')[1].id"))
    (views:set-point! view (map-test:atom-position b))
    (test-browser:press! page "0")
    (applied!)
    (let ([first (zoom)] [last (map-test/page:zoom page 1)])
      (test-browser:press! page "+")
      (test-runner:wait-until (lambda () (map-test/page:near? (+ first 1) (zoom))))
      (check (map-test/page:near? last (map-test/page:zoom page 1))))))

(test "a map removed gives up its WebGL context, and drawn again many times keeps one canvas a map"
  (js "window.removed = [...document.querySelectorAll('canvas.maplibregl-canvas')].map((c) => c.getContext('webgl2')); true")
  (layout:switch-to-buffer (buffers:find "elsewhere"))
  (applied!)
  (wait "window.removed.length === 2 && window.removed.every((context) => context.isContextLost())")
  (layout:switch-to-buffer b)
  (applied!)
  (do ([i 0 (+ i 1)]) ((= i 20))
    (layout:switch-to-buffer (buffers:find "elsewhere"))
    (applied!)
    (layout:switch-to-buffer b)
    (applied!))
  (map-test/page:wait-for-maps page 2)
  (check-equal? 2 (js "document.querySelectorAll('canvas.maplibregl-canvas').length"))
  (check-equal? #t (js "[...document.querySelectorAll('canvas.maplibregl-canvas')].every((c) => !c.getContext('webgl2').isContextLost())")))

(buffers:define-kind sheet (content nodes))

;; Where a map stands alone, the cursor is an outline on it, which the
;; map's canvas would cover.
(test "the cursor's outline is drawn over a map that stands alone"
  (let* ([alone (buffers:make "alone" (sheet '()))]
         [m (map:make alone)])
    (buffers:insert! alone 1 (map:atom m))
    (map:set-tracks! m (list (map-test:loop-track)))
    (map:set-points! m '((9.97 50.0 "w") (10.03 50.0 "e")))
    (layout:switch-to-buffer alone)
    (views:set-point! view 1)
    (applied!)
    (map-test/page:wait-for-maps page 1)
    (check-equal? #t (js "document.querySelector('tuna-map').parentElement.classList.contains('at-cursor')"))
    (let ([cursor (map-test/page:colour page "var(--tuna-cursor)")]
          [box (js "(() => { const b = document.querySelector('tuna-map').getBoundingClientRect();
                      return [b.x + 1, b.y + 1, b.right - 2, b.bottom - 2, b.x + b.width / 2, b.y + b.height / 2]; })()")])
      (for-each
        (lambda (x y)
          (test-runner:wait-until (lambda () (equal? cursor (map-test/page:pixel page (vector-ref box x) (vector-ref box y))))))
        '(0 2 4 4) '(5 5 1 3)))))

(test "a browser with no WebGL says so where the map would be"
  (let ([bare (test-browser:open
                (page-options)
                "const get = HTMLCanvasElement.prototype.getContext;
                 HTMLCanvasElement.prototype.getContext = function (kind, ...rest) { return kind === 'webgl2' ? null : get.call(this, kind, ...rest); };")])
    (map-test/page:wait bare "document.querySelector('tuna-map .map-note')?.textContent.includes('no WebGL') === true")
    (check-equal? 0 (map-test/page:js bare "document.querySelectorAll('canvas.maplibregl-canvas').length"))))
