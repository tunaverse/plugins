#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (buffers) (views) (layout)
        (editing) (options) (tables) (design-tokens) (ui) (map) (map-test) (map-test page))

(define-values (b m) (map-test:show!))

(define page (map-test/page:open-map-page "localStorage.setItem('ground', 'paths');"))

(define (js expression) (map-test/page:js page expression))

;; The zoom-13 row just south of the track's middle.
(define row 2778)

(define latitude
  (* (/ 180 (acos -1)) (atan (sinh (* (acos -1) (- 1 (/ (* 2 (+ row 0.5)) 8192)))))))

;; The 60 by 5 pixels about a place, as the count that differs from the
;; commonest colour among them.
(define (drawn-about longitude latitude)
  (let-values ([(x y) (map-test/page:place page longitude latitude)])
    (let ([png (cdr (assoc "data" (map-test/page:cdp page "Page.captureScreenshot"
                                    (list (cons "clip" (list (cons "x" (- x 30)) (cons "y" (- y 2)) (cons "width" 60) (cons "height" 5) (cons "scale" 1)))))))])
      (js (format "(async () => { const i = new Image(); i.src = 'data:image/png;base64,~a'; await i.decode();
                     const c = new OffscreenCanvas(i.width, i.height).getContext('2d'); c.drawImage(i, 0, 0);
                     const data = c.getImageData(0, 0, i.width, i.height).data, count = new Map();
                     for (let k = 0; k < data.length; k += 4) { const key = String(data.slice(k, k + 3)); count.set(key, (count.get(key) ?? 0) + 1); }
                     return data.length / 4 - Math.max(...count.values()); })()" png)))))

;; The columns either side of the track's middle, of which the west one
;; cannot be had.
(define (longitude-of column) (- (* (/ (+ column 0.5) 8192) 360) 180))

(test "below zoom 13 the paths are those of the zoom-13 tiles beneath, drawn though one of them cannot be had"
  (map-test/page:wait-for-maps page 1)
  (map:set-follows! m #f)
  (map:set-camera! m 10.0 50.0 12.5)
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (> (drawn-about (longitude-of 4323) latitude) 20))
    (lambda () (list (js "String(window.beneath)") (drawn-about (longitude-of 4323) latitude))))
  (check-equal? 0 (drawn-about (longitude-of 4322) latitude))
  (check (js "window.beneath.includes('4323/2778') && !window.beneath.includes('4322/2778')")))

(test "from zoom 13 up no tile of paths is made"
  (map:set-camera! m 10.0 50.0 14)
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (< 13.9 (map-test/page:zoom page 0))))
  (let ([asked (js "window.beneath.length")])
    (map:set-camera! m 10.05 50.0 14)
    (test-browser:wait-for-applied page)
    (js "new Promise((done) => setTimeout(() => done(true), 500))")
    (check-equal? asked (js "window.beneath.length"))))
