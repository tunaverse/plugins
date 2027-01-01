#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (web) (hooks) (buffers) (options) (tables) (design-tokens) (map) (map-test) (map-test page))

;; Before any page opens, since a change of scripts reloads the pages.
(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/marking.js")
  (lambda (p)
    (put-string p "import { mark, shade, highlight } from 'map';\nimport { action } from 'datastar';\n")
    (put-string p "action({ name: 'mapMark', apply: (ctx, value) => mark(value.id, value.place, value.sure ?? true) });\n")
    (put-string p "action({ name: 'mapShade', apply: (ctx, value) => shade(value.id, value.shares) });\n")
    (put-string p "action({ name: 'mapHighlight', apply: (ctx, value) => highlight(value.id, value.from, value.to) });\n")))

(tables:set! web:scripts 'marking "marking.js")

(define-values (b m) (map-test:show!))

(define page (map-test/page:open-map-page))

(define other (map-test/page:open-map-page))

(define (marker-x page)
  (map-test/page:js page "document.querySelector('.map-marker')?.getBoundingClientRect().x ?? null"))

(define (call-mark! place)
  (web:call-page! (test-browser:client page) "mapMark"
    (list (cons "id" (map-test/page:js page "document.querySelector('tuna-map').id")) (cons "place" place))))

(test "a page's mark shows in that page alone and gives way to Tuna's marker"
  (test-browser:wait-for-applied page)
  (test-browser:wait-for-applied other)
  (map-test/page:wait-for-maps page 1)
  (map-test/page:wait-for-maps other 1)
  (check-equal? 0 (map-test/page:js page "document.querySelectorAll('.map-marker').length"))
  (map:set-marker! m '(9.98 . 50.0))
  (buffers:insert! b 1 "z")
  (test-browser:wait-for-applied page)
  (test-browser:wait-for-applied other)
  (test-runner:wait-until (lambda () (and (number? (marker-x page)) (number? (marker-x other)))))
  (let ([tunas (marker-x page)] [others (marker-x other)])
    (call-mark! (vector 10.02 50.0))
    (test-runner:wait-until (lambda () (> (marker-x page) (+ tunas 20))))
    (check (map-test/page:near? others (marker-x other)))
    (call-mark! 'null)
    (test-runner:wait-until (lambda () (map-test/page:near? tunas (marker-x page))))))

(define (call! name . values)
  (web:call-page! (test-browser:client page) name
    (cons (cons "id" (map-test/page:js page "document.querySelector('tuna-map').id")) values)))

(test "a mark that is only the last place known is told apart"
  (call! "mapMark" (cons "place" (vector 10.02 50.0)) (cons "sure" #f))
  (map-test/page:wait page "document.querySelector('.map-marker')?.hasAttribute('data-unsure')")
  (call! "mapMark" (cons "place" (vector 10.02 50.0)))
  (map-test/page:wait page "document.querySelector('.map-marker')?.hasAttribute('data-unsure') === false")
  (call! "mapMark" (cons "place" 'null)))

;; The made-up track's 10th point and its 50th.
(define (track-colours)
  (list (map-test/page:colour-at page 10.01902 50.003708) (map-test/page:colour-at page 10.0 50.012)))

(test "shares colour the track from the ramp's first colour to its last, until they are taken back"
  (map-test/page:settled page 0)
  (let ([plain (track-colours)])
    (check-equal? (car plain) (cadr plain))
    (call! "mapShade" (cons "shares" (list->vector (map (lambda (i) (if (< i 25) 0 1)) (iota 162)))))
    (test-runner:wait-until
      (lambda () (equal? (list (map-test/page:colour page "var(--tuna-blue-9)") (map-test/page:colour page "var(--tuna-red-9)")) (track-colours)))
      track-colours)
    (call! "mapShade" (cons "shares" 'null))
    (test-runner:wait-until (lambda () (equal? plain (track-colours))) track-colours)))

(test "a stretch highlighted keeps its colour while the rest of the track pales"
  (let ([plain (track-colours)])
    (call! "mapHighlight" (cons "from" 25) (cons "to" 75))
    (test-runner:wait-until
      (lambda () (let ([now (track-colours)]) (and (not (equal? (car plain) (car now))) (equal? (cadr plain) (cadr now)))))
      track-colours)
    (call! "mapHighlight" (cons "from" 'null))
    (test-runner:wait-until (lambda () (equal? plain (track-colours))) track-colours)))

(define (scale-text) (map-test/page:js page "document.querySelector('.maplibregl-ctrl-scale')?.textContent ?? null"))

(define (ends-with? text end)
  (let ([n (- (string-length text) (string-length end))]) (and (>= n 0) (string=? end (substring text n (string-length text))))))

(test "a scale tells lengths in map:units"
  (check (ends-with? (scale-text) "m"))
  (options:set! map:units 'imperial)
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (or (ends-with? (scale-text) "ft") (ends-with? (scale-text) "mi")))))

(test "a point without room for its label beside the others is a dot until there is some"
  (map:set-points! m '((9.97 50.0 "w") (10.03 50.0 "e") (10.0301 50.0 "too near")))
  (test-browser:wait-for-applied page)
  (map-test/page:wait page "document.querySelectorAll('.map-point').length === 3")
  (check-equal? '#(#f #f #t) (map-test/page:js page "[...document.querySelectorAll('.map-point')].map((e) => e.hasAttribute('data-dot'))")))

(define pressed '())

(hooks:add! map:point-pressed (lambda (m key posn) (set! pressed (cons key pressed))))

(define switched 0)

(hooks:add! map:switched (lambda (m) (set! switched (+ switched 1))))

(define (press! selector)
  (let-values ([(x y) (map-test/page:centre page selector)])
    (map-test/page:click! page x y)))

(test "a pressed point says its key, and the selected one and one pointed at elsewhere on the page are marked"
  (map:set-points! m '((9.97 50.0 "w" 1) (10.03 50.0 "e" "east")))
  (map:select-point! m "east")
  (test-browser:wait-for-applied page)
  (map-test/page:wait page "document.querySelector('.map-point[data-current]')?.textContent === 'e'")
  (press! ".map-point[data-map-point=\"1\"]")
  (test-runner:wait-until (lambda () (equal? '(1) pressed)) (lambda () pressed))
  (map-test/page:js page "const row = document.body.appendChild(document.createElement('div'));
                          row.dataset.mapPoint = '1'; row.dispatchEvent(new MouseEvent('mouseover', { bubbles: true })); true")
  (check-equal? "w" (map-test/page:js page "document.querySelector('.map-point[data-pointed]')?.textContent ?? null"))
  (map-test/page:js page "document.body.dispatchEvent(new MouseEvent('mouseover', { bubbles: true })); true")
  (check-equal? #f (map-test/page:js page "document.querySelector('.map-point[data-pointed]') !== null")))

(test "a layer's button shows it in its paints with its legend, and a ground's button changes the ground"
  (let* ([square "{\"type\":\"Feature\",\"properties\":{\"kind\":\"field\"},\"geometry\":{\"type\":\"Polygon\",\"coordinates\":[[[9.99,49.99],[10.01,49.99],[10.01,50.01],[9.99,50.01],[9.99,49.99]]]}}"]
         [path (web:publish! (string->utf8 square) "application/geo+json" #f)]
         [plain (map-test/page:colour-at page 10.0 50.0)])
    (map:set-layers! m (list (map:layer 'fields "Fields" path "Made up" "kind" (list (map:paint 'green 1 "grass" '("field"))))))
    (test-browser:wait-for-applied page)
    (map-test/page:wait page "document.querySelector('.map-switches button[data-layer=fields]') !== null")
    (check-equal? plain (map-test/page:colour-at page 10.0 50.0))
    (press! ".map-switches button[data-layer=fields]")
    (test-runner:wait-until (lambda () (equal? '(fields) (map:shown-layers m))))
    (test-runner:wait-until
      (lambda () (equal? (map-test/page:colour page "var(--tuna-green-9)") (map-test/page:colour-at page 10.0 50.0))))
    (check-equal? "grass" (map-test/page:js page "document.querySelector('.map-legend-entry')?.textContent ?? null"))
    (press! ".map-switches button[data-ground=aerial]")
    (test-runner:wait-until (lambda () (eq? 'aerial (map:ground m))))
    (map-test/page:wait page "document.querySelector('.maplibregl-ctrl-attrib').textContent.includes('Esri')")
    (check-equal? 2 switched)))
