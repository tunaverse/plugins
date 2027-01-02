#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (buffers) (document) (views) (layout)
        (keys) (editing) (options) (tables) (design-tokens) (ui) (map) (map-test) (map-test page))

(define-values (b m) (map-test:show!))

(define page (map-test/page:open-map-page))

(define (js expression) (map-test/page:js page expression))

(define (land-colour page)
  (map-test/page:js page "(() => { const c = new OffscreenCanvas(1, 1).getContext('2d'); c.fillStyle = getComputedStyle(document.querySelector('tuna-map')).backgroundColor;
                                   c.fillRect(0, 0, 1, 1); return Array.from(c.getImageData(0, 0, 1, 1).data).slice(0, 3).join(','); })()"))

(define (applied!)
  (test-browser:wait-for-applied page))

(define (wait expression) (map-test/page:wait page expression))

(define (zoom) (map-test/page:zoom page 0))

(define (longitude) (map-test/page:longitude page 0))

(test "a map draws its track with one canvas, fitted to its points, over the recoloured background with its attribution"
  (applied!)
  (map-test/page:wait-for-maps page 1)
  (check-equal? 1 (js "document.querySelectorAll('tuna-map canvas.maplibregl-canvas').length"))
  (check (map-test/page:near? 10.0 (longitude)))
  (wait "document.querySelector('.maplibregl-ctrl-attrib').textContent.includes('Made up')")
  (test-runner:wait-until
    (lambda () (equal? (land-colour page) (map-test/page:above page "e"))))
  (check-equal? (map-test/page:colour page "light-dark(oklch(from var(--tuna-blue-9) 0.87 0.03 235), oklch(from var(--tuna-blue-9) 0.29 0.035 245))") (map-test/page:above page "w")))

;; The loop's points 101 to 139 are not recorded: its west side is in the
;; water, where the arc would be, and the dashes cut straight across.
(test "a track is drawn in its colour, and a dashed line joins the end of a stretch to the next one's start"
  (let ([track (map-test/page:colour page "var(--tuna-accent)")]
        [water (map-test/page:colour page "light-dark(oklch(from var(--tuna-blue-9) 0.87 0.03 235), oklch(from var(--tuna-blue-9) 0.29 0.035 245))")])
    (test-runner:wait-until (lambda () (equal? track (map-test/page:colour-at page 10.0 50.012))))
    (check-equal? water (map-test/page:colour-at page 9.9838 49.99295))
    (check (exists (lambda (i)
                     (let ([t (+ 0.3 (* i 0.02))])
                       (equal? track (map-test/page:colour-at page (+ 9.98 (* t 0.01382)) (- 50.0 (* t 0.01141))))))
                   (iota 20)))))

(define (viewport! width height)
  (map-test/page:cdp page "Emulation.setDeviceMetricsOverride"
    (list (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" 1) (cons "mobile" #f))))

(test "a fitted map fits the page's own size again as it changes"
  (let ([wide (map-test/page:settled page 0)])
    (viewport! 390 844)
    (test-runner:wait-until (lambda () (< (map-test/page:settled page 0) (- wide 0.5))))
    (check (map-test/page:near? 10.0 (longitude)))
    (check-equal? #t (js "(() => { const box = document.querySelector('tuna-map').getBoundingClientRect();
                              return box.width <= 390 && [...document.querySelectorAll('.map-point')].every((p) => {
                                const b = p.getBoundingClientRect(); return b.left >= box.left && b.right <= box.right; }); })()"))
    (viewport! 1000 800)
    (test-runner:wait-until (lambda () (map-test/page:near? wide (map-test/page:settled page 0))))))

(test "twenty redraws keep the one canvas and the camera"
  (let ([before (zoom)])
    (js "window.canvas = document.querySelector('canvas.maplibregl-canvas'); true")
    (do ([i 0 (+ i 1)]) ((= i 20))
      (map:set-marker! m (cons (+ 9.98 (* i 0.002)) 50.0))
      (buffers:insert! b 1 "x")
      (applied!))
    (check-equal? #t (js "window.canvas.isConnected"))
    (check-equal? 1 (js "document.querySelectorAll('tuna-map canvas.maplibregl-canvas').length"))
    (check-equal? 1 (js "document.querySelectorAll('.map-marker').length"))
    (check (map-test/page:near? before (zoom)))))

(test "the background's colours follow the dark setting, and a palette set while Tuna runs"
  (test-browser:press! page "0")
  (test-runner:wait-until (lambda () (map-test/page:near? 10.0 (longitude))))
  (let ([light (map-test/page:above page "e")])
    (map-test/page:cdp page "Emulation.setEmulatedMedia"
      (list (cons "features" (vector (list (cons "name" "prefers-color-scheme") (cons "value" "dark"))))))
    (test-runner:wait-until
      (lambda () (equal? (land-colour page) (map-test/page:above page "e"))))
    (check (not (equal? light (map-test/page:above page "e")))))
  (call-with-output-file (string-append (getenv "HOME") "/.config/tuna/palette.css")
    (lambda (p) (put-string p ":root { --map-land: rgb(10, 200, 30); --map-water: rgb(200, 10, 30); }\n")))
  (tables:set! web:stylesheets 'palette "palette.css")
  (buffers:insert! b 1 "y")
  (applied!)
  (test-runner:wait-until (lambda () (equal? "10,200,30" (map-test/page:above page "e"))))
  (check-equal? "200,10,30" (map-test/page:above page "w"))
  (tables:remove! web:stylesheets 'palette)
  (map-test/page:cdp page "Emulation.setEmulatedMedia"
    (list (cons "features" (vector (list (cons "name" "prefers-color-scheme") (cons "value" "light")))))))

(test "with no ground, the background is not asked for and the track stays"
  (map:set-ground! m #f)
  (buffers:insert! b 1 "a")
  (applied!)
  (wait "document.querySelector('.maplibregl-ctrl-attrib') === null")
  (layout:switch-to-buffer (buffers:make "elsewhere" "nothing here\n"))
  (applied!)
  (layout:switch-to-buffer b)
  (applied!)
  (map-test/page:wait-for-maps page 1)
  (js "window.groundAsked = 0; true")
  (test-runner:wait-until
    (lambda () (equal? (land-colour page) (map-test/page:above page "w"))))
  (check-equal? 0 (js "window.groundAsked"))
  (map:set-ground! m 'streets)
  (buffers:insert! b 1 "b")
  (applied!)
  (wait "document.querySelector('.maplibregl-ctrl-attrib') !== null"))

(test "a background that cannot be had says so over the track, and is asked for again once online"
  (map:set-ground! m #f)
  (buffers:insert! b 1 "c")
  (applied!)
  (wait "document.querySelector('.maplibregl-ctrl-attrib') === null")
  (js "localStorage.setItem('ground', 'no-tiles'); true")
  (map:set-ground! m 'streets)
  (buffers:insert! b 1 "d")
  (applied!)
  (wait "document.querySelector('.map-note').textContent === 'No background map' && !document.querySelector('.map-note').hidden")
  (check-equal? #t (js "document.querySelector('.maplibregl-ctrl-attrib') === null"))
  (check-equal? (land-colour page) (map-test/page:above page "w"))
  (js "localStorage.removeItem('ground'); window.dispatchEvent(new Event('online')); true")
  (wait "document.querySelector('.map-note').hidden && document.querySelector('.maplibregl-ctrl-attrib') !== null")
  (let ([offline (map-test/page:open-map-page "localStorage.setItem('ground', 'offline');")])
    (map-test/page:wait offline "document.querySelector('.map-note')?.textContent === 'No background map' && document.querySelector('.map-point') !== null")))

;; A vector tile whose one polygon covers it, in a layer named x. A
;; worker fetches it, which a page's own rules for requests do not reach,
;; so it fails by holding what is no tile.
(define (tile! bytes)
  (call-with-port (open-file-output-port (string-append (getenv "HOME") "/.config/tuna/tile.pbf") (file-options no-fail))
    (lambda (p) (put-bytevector p bytes))))

(test "tiles of the background that failed while offline are asked for again once online"
  (map:set-ground! m #f)
  (buffers:insert! b 1 "e")
  (applied!)
  (wait "document.querySelector('.maplibregl-ctrl-attrib') === null")
  (tile! (string->utf8 "not a tile"))
  (tables:set! web:files 'tile "tile.pbf")
  (js (format "localStorage.setItem('ground', 'tiles'); localStorage.setItem('tile', '~a');
               window.warned = 0; const warn = console.warn; console.warn = (...a) => { window.warned++; warn(...a); }; true"
              (web:file-url 'tile)))
  (map:set-ground! m 'streets)
  (buffers:insert! b 1 "f")
  (applied!)
  (wait "window.warned > 0")
  (map-test/page:settled page 0)
  (check-equal? (land-colour page) (map-test/page:above page "e"))
  (tile! #vu8(26 28 10 1 120 18 18 24 3 34 14 9 0 0 26 128 64 0 0 128 64 255 63 0 15 40 128 32 120 2))
  (js "window.dispatchEvent(new Event('online')); true")
  (test-runner:wait-until
    (lambda () (equal? (map-test/page:colour page "light-dark(oklch(from var(--tuna-blue-9) 0.87 0.03 235), oklch(from var(--tuna-blue-9) 0.29 0.035 245))") (map-test/page:above page "e"))))
  (js "localStorage.removeItem('ground'); true"))

(test "a track whose address cannot be fetched says so over the background"
  (let ([failing (map-test/page:open-map-page
                   "const fetched = window.fetch;
                    window.fetch = (address, options) =>
                      String(address).startsWith('/published/') ? Promise.reject(new TypeError('gone')) : fetched(address, options);")])
    (map-test/page:wait failing "document.querySelector('.map-note')?.textContent === 'The track could not be loaded' && !document.querySelector('.map-note').hidden")))

(test "a map given no layers yet has the buttons of its ground, and one never given any has none"
  (check-equal? #t (js "document.querySelector('.map-switches').hidden"))
  (map:set-layers! m '())
  (buffers:insert! b 1 "g")
  (applied!)
  (wait "!document.querySelector('.map-switches').hidden && document.querySelector('.map-switches button[data-ground=\"aerial\"]').title === 'Aerial  v'"))

(test "a narrow map keeps the buttons of its ground behind one, which opens them"
  (define (shown selector)
    (js (format "(() => { const e = document.querySelector('~a'); return Boolean(e) && getComputedStyle(e).display !== 'none'; })()" selector)))
  (map:set-buttons! m '(ground zoom fit))
  (buffers:insert! b 1 "n")
  (applied!)
  (wait "document.querySelector('.map-unfold button') !== null")
  (check-equal? #f (shown ".map-unfold"))
  (check-equal? #t (shown ".map-switches"))
  (viewport! 390 844)
  (test-runner:wait-until (lambda () (shown ".map-unfold")))
  (check-equal? #f (shown ".map-switches"))
  (let-values ([(x y) (map-test/page:centre page ".map-unfold button")])
    (map-test/page:click! page x y))
  (test-runner:wait-until (lambda () (shown ".map-switches")))
  (applied!)
  ;; A press on the map beside them only folds them.
  (let-values ([(x y) (map-test/page:centre page "tuna-map")])
    (map-test/page:click! page x y))
  (test-runner:wait-until (lambda () (not (shown ".map-switches"))))
  (viewport! 1000 800))

(test "a fit the page asks as it shrinks the map fits the size it then has"
  (define (all-in-view?)
    (js "(() => { const m = document.querySelector('tuna-map').getBoundingClientRect();
           return [...document.querySelectorAll('tuna-map .map-point')].every((e) => {
             const r = e.getBoundingClientRect(), y = r.y + r.height / 2;
             return y > m.top && y < m.bottom; }); })()"))
  (map:set-points! m '((10.0 50.012 "n") (10.0 49.988 "s")))
  (map:set-follows! m #f)
  (map:refit! m)
  (applied!)
  (test-runner:wait-until (lambda () (all-in-view?)))
  ;; The new height and camera reach the page's component before MapLibre
  ;; has looked at its size again, as one patch of the screen brings them.
  (js "const h = document.querySelector('tuna-map');
       h.style.height = '160px'; h.style.minHeight = '0';
       h.setAttribute('camera', JSON.stringify({ n: 1000, by: null, fit: true }))")
  (js "new Promise((done) => setTimeout(() => done(true), 500))")
  (check (all-in-view?)))
