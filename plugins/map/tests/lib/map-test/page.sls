#!tuna
(plugin (map-test page))
(import (test-runner) (test-browser) (cdp) (cdp page))

;; OpenFreeMap is stood in for, so no test uses the network. Its tiles are
;; of one zoom, so no coarser tile fills in for one that failed.
(define stand-in
  "window.groundAsked = 0;
   {
   const real = window.fetch;
   window.fetch = (address, options) => {
     const url = String(address?.url ?? address);
     if (!url.startsWith('https://tiles.openfreemap.org/')) return real(address, options);
     window.groundAsked++;
     if (localStorage.getItem('ground') === 'offline') return Promise.reject(new TypeError('offline'));
     // A path across the middle of each zoom-13 tile, but for every other
     // column's, which cannot be had.
     if (url.startsWith('https://tiles.openfreemap.org/stand/')) {
       const [z, x, y] = url.split('/stand/')[1].split('/').map(Number);
       if (z !== 13 || x % 2 === 0) return Promise.resolve(new Response('', { status: 404 }));
       (window.beneath ??= []).push(x + '/' + y);
       const field = (number, bytes) => [number * 8 + 2, bytes.length, ...bytes];
       const text = (s) => [...new TextEncoder().encode(s)];
       const line = [9, 0, 0x80, 0x20, 10, 0x80, 0x40, 0];
       const layer = [0x78, 2, ...field(1, text('transportation')), ...field(2, [...field(2, [0, 0]), 0x18, 2, ...field(4, line)]),
                      ...field(3, text('class')), ...field(4, field(1, text('path'))), 0x28, 0x80, 0x20];
       return Promise.resolve(new Response(new Uint8Array(field(3, layer))));
     }
     if (url.endsWith('/planet')) return Promise.reject(new TypeError('offline'));
     const water = [[[9.9, 49.9], [9.985, 49.9], [9.985, 50.1], [9.9, 50.1], [9.9, 49.9]]];
     const sources = { drawn: { type: 'geojson', attribution: '<a href=\"https://example.org\" target=\"_blank\">Made up</a>',
                                data: { type: 'Feature', geometry: { type: 'Polygon', coordinates: water } } } };
     if (localStorage.getItem('ground') === 'paths') sources.openmaptiles = { type: 'vector', maxzoom: 14, tiles: ['https://tiles.openfreemap.org/stand/{z}/{x}/{y}'] };
     if (localStorage.getItem('ground') === 'no-tiles') sources.far = { type: 'vector', url: 'https://tiles.openfreemap.org/planet' };
     if (localStorage.getItem('ground') === 'tiles') {
       sources.tiles = { type: 'vector', minzoom: 11, maxzoom: 11, tiles: [location.origin + localStorage.getItem('tile') + '?{z}/{x}/{y}'] };
     }
     const layers = [{ id: 'background', type: 'background', paint: { 'background-color': 'red' } },
                     { id: 'water', type: 'fill', source: 'drawn', paint: { 'fill-color': 'red' } }];
     if (localStorage.getItem('ground') === 'tiles') layers.push({ id: 'water_tiles', type: 'fill', source: 'tiles', 'source-layer': 'x', paint: {} });
     if (localStorage.getItem('ground') === 'no-tiles') layers.push({ id: 'far', type: 'line', source: 'far', 'source-layer': 'water', paint: {} });
     return Promise.resolve(new Response(JSON.stringify({ version: 8, sources, layers })));
   };
   }")

;; A page has storage of its own, so what one of its own scripts keeps
;; there, as the ground being offline, is set by FIRST.
(define open-map-page
  (case-lambda
    [() (open-map-page "")]
    [(first)
     (let ([page (test-browser:open (page-options [width 1000] [height 800] [color-scheme (color-scheme light)])
                                    (string-append first stand-in))])
       (cdp page "Network.setBlockedURLs" (list (cons "urls" (vector "*openfreemap*" "*arcgisonline*"))))
       page)]))

(define (cdp page method parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (field alist name)
  (cond [(assoc name alist) => cdr] [else #f]))

(define (js page expression)
  (let ([answer (cdp page "Runtime.evaluate"
                  (list (cons "expression" expression) (cons "returnByValue" #t) (cons "awaitPromise" #t)))])
    (when (field answer "exceptionDetails")
      (error 'js "the page raised" expression (field answer "exceptionDetails")))
    (field (field answer "result") "value")))

(define (wait page expression)
  (test-runner:wait-until (lambda () (eq? #t (js page expression)))))

;; A map is drawn once its attribution or its note says how the
;; background went, and its points stand where its camera puts them.
(define (wait-for-maps page n)
  (wait page (format "[...document.querySelectorAll('tuna-map')].filter((h) => h.querySelector('.map-point')
                        && (h.querySelector('.maplibregl-ctrl-attrib') || !h.getAttribute('ground')
                            || !h.querySelector('.map-note').hidden)).length === ~a" n)))

;; Read from where the points of known longitude are drawn, since a page
;; reaches no map by name.
(define (camera page n)
  (let ([v (js page (format "(() => {
                 const h = document.querySelectorAll('tuna-map')[~a];
                 const box = h.getBoundingClientRect();
                 const at = (text) => { const b = [...h.querySelectorAll('.map-point')].find((e) => e.textContent === text).getBoundingClientRect();
                                        return [b.x + b.width / 2, b.y + b.height / 2]; };
                 const west = at('w'), east = at('e'), d = east[0] - west[0];
                 return [Math.log2(d * 360 / (512 * 0.06)), 9.97 + (box.x + box.width / 2 - west[0]) * 0.06 / d,
                         box.y + box.height / 2 - west[1]]; })()" n))])
    (values (vector-ref v 0) (vector-ref v 1) (vector-ref v 2))))

(define (zoom page n)
  (let-values ([(zoom longitude rise) (camera page n)]) zoom))

(define (longitude page n)
  (let-values ([(zoom longitude rise) (camera page n)]) longitude))

(define (near? a b)
  (< (abs (- a b)) 0.02))

(define (settled page n)
  (let loop ([last (zoom page n)])
    (js page "new Promise((done) => setTimeout(() => done(true), 250))")
    (let ([now (zoom page n)])
      (if (< (abs (- now last)) 0.001) now (loop now)))))

(define (pixel page x y)
  (let ([png (field (cdp page "Page.captureScreenshot"
                      (list (cons "format" "png")
                            (cons "clip" (list (cons "x" x) (cons "y" y) (cons "width" 1) (cons "height" 1) (cons "scale" 1)))))
                    "data")])
    (js page (format "(async () => { const i = new Image(); i.src = 'data:image/png;base64,~a'; await i.decode();
                        const c = new OffscreenCanvas(1, 1).getContext('2d'); c.drawImage(i, 0, 0);
                        return Array.from(c.getImageData(0, 0, 1, 1).data).slice(0, 3).join(','); })()" png))))

(define (colour page value)
  (js page (format "(() => { const probe = document.querySelector('tuna-map').appendChild(document.createElement('i'));
                      probe.style.color = '~a';
                      const c = new OffscreenCanvas(1, 1).getContext('2d');
                      c.fillStyle = getComputedStyle(probe).color; c.fillRect(0, 0, 1, 1); probe.remove();
                      return Array.from(c.getImageData(0, 0, 1, 1).data).slice(0, 3).join(','); })()" value)))

(define (place page longitude latitude)
  (let ([at (js page (format "(() => { const h = document.querySelector('tuna-map');
                 const at = (text) => { const b = [...h.querySelectorAll('.map-point')].find((e) => e.textContent === text).getBoundingClientRect();
                                        return [b.x + b.width / 2, b.y + b.height / 2]; };
                 const west = at('w'), scale = (at('e')[0] - west[0]) / 0.06;
                 return [west[0] + (~a - 9.97) * scale, west[1] - (~a - 50) * scale / Math.cos(50 * Math.PI / 180)]; })()"
                       longitude latitude))])
    (values (vector-ref at 0) (vector-ref at 1))))

(define (colour-at page longitude latitude)
  (let-values ([(x y) (place page longitude latitude)])
    (pixel page x y)))

(define (above page text)
  (let ([at (js page (format "(() => { const b = [...document.querySelectorAll('.map-point')].find((e) => e.textContent === '~a').getBoundingClientRect();
                                return [b.x + b.width / 2, b.y - 8]; })()" text))])
    (pixel page (vector-ref at 0) (vector-ref at 1))))

(define (mouse page type x y . more)
  (cdp page "Input.dispatchMouseEvent"
    (append (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))) more)))

(define (centre page selector)
  (let ([at (js page (format "(() => { const b = document.querySelector('~a').getBoundingClientRect();
                                return [b.x + b.width / 2, b.y + b.height / 2]; })()" selector))])
    (values (vector-ref at 0) (vector-ref at 1))))

(define (press! page x y . more)
  (mouse page "mouseMoved" x y)
  (apply mouse page "mousePressed" x y '("button" . "left") '("buttons" . 1) '("clickCount" . 1) more))

(define (release! page x y . more)
  (apply mouse page "mouseReleased" x y '("button" . "left") '("buttons" . 0) '("clickCount" . 1) more))

(define (drag! page x y dx dy)
  (press! page x y)
  (do ([i 1 (+ i 1)]) ((> i 8))
    (mouse page "mouseMoved" (+ x (* dx (/ i 8))) (+ y (* dy (/ i 8))) '("button" . "left") '("buttons" . 1)))
  (release! page (+ x dx) (+ y dy)))

(define (click! page x y . more)
  (apply press! page x y more)
  (apply release! page x y more))

(define (other-click! page x y button buttons)
  (mouse page "mouseMoved" x y)
  (mouse page "mousePressed" x y (cons "button" button) (cons "buttons" buttons) '("clickCount" . 1))
  (mouse page "mouseReleased" x y (cons "button" button) '("buttons" . 0) '("clickCount" . 1)))

(define (double-click! page x y)
  (click! page x y)
  (mouse page "mousePressed" x y '("button" . "left") '("buttons" . 1) '("clickCount" . 2))
  (mouse page "mouseReleased" x y '("button" . "left") '("buttons" . 0) '("clickCount" . 2)))

(define (wheel! page x y delta control?)
  (mouse page "mouseMoved" x y)
  (mouse page "mouseWheel" x y (cons "deltaX" 0) (cons "deltaY" delta) (cons "modifiers" (if control? 2 0))))

(define (watch-posts! page)
  (js page "window.posts = [];
            if (!window.watched) {
              window.watched = window.fetch;
              window.fetch = (address, options) => {
                if (String(address).endsWith('/input') && options?.body) window.posts.push(options.body);
                return window.watched(address, options);
              };
            } true"))

(define (posts page text)
  (js page (format "window.posts.filter((body) => body.includes('~a')).length" text)))
