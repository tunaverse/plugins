#!tuna
(plugin (views-test pixels))
(import (tuna) (test-browser) (cdp) (cdp page) (views-test settled))

(define install-js
  (string-append
    "(() => { if (window.__pixels) return true;"
    " let shot = null;"
    " window.__pixels = {"
    "   take: async (data) => {"
    "     const bytes = Uint8Array.from(atob(data), (c) => c.charCodeAt(0));"
    "     const image = await createImageBitmap(new Blob([bytes], { type: 'image/png' }), { colorSpaceConversion: 'none' });"
    "     const canvas = new OffscreenCanvas(image.width, image.height); const context = canvas.getContext('2d');"
    "     context.drawImage(image, 0, 0);"
    "     shot = context.getImageData(0, 0, image.width, image.height); return true; },"
    "   counts: (left, top, right, bottom) => {"
    "     const scale = devicePixelRatio; const counts = new Map();"
    "     for (let y = Math.ceil(top * scale - 0.01); y < Math.floor(bottom * scale + 0.01); y++)"
    "       for (let x = Math.ceil(left * scale - 0.01); x < Math.floor(right * scale + 0.01); x++) {"
    "         const i = (y * shot.width + x) * 4; const c = shot.data.slice(i, i + 3).join();"
    "         counts.set(c, (counts.get(c) ?? 0) + 1); }"
    "     return [...counts].sort((a, b) => b[1] - a[1]); },"
    "   colours: (...box) => window.__pixels.counts(...box).map(([c]) => c.split(',').map(Number)),"
    "   others: (left, top, right, bottom, colour) => window.__pixels.counts(left, top, right, bottom)"
    "     .reduce((n, [c, k]) => (c === colour.join() ? n : n + k), 0) };"
    " return true; })()"))

(define (take! page)
  (views-test/settled:evaluate page install-js)
  (let ([data (cdr (assoc "data" (test-browser:call
                                   (lambda () (cdp-call (page-session page) "Page.captureScreenshot" '(("format" . "png")))))))])
    (views-test/settled:evaluate page (string-append "window.__pixels.take('" data "')"))))

(define (colours page left top right bottom)
  (map vector->list
       (vector->list
         (views-test/settled:evaluate page
           (format "window.__pixels.colours(~a, ~a, ~a, ~a)" (inexact left) (inexact top) (inexact right) (inexact bottom))))))

(define (other-pixels page left top right bottom colour)
  (views-test/settled:evaluate page
    (format "window.__pixels.others(~a, ~a, ~a, ~a, [~a, ~a, ~a])" (inexact left) (inexact top) (inexact right) (inexact bottom)
            (car colour) (cadr colour) (caddr colour))))

(define (emulate! page scheme forced?)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features"
                    (vector (list (cons "name" "prefers-color-scheme") (cons "value" (symbol->string scheme)))
                            (list (cons "name" "forced-colors") (cons "value" (if forced? "active" "none")))))))))
  (void))

(define (resize! page width height scale)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" scale) (cons "mobile" #f)))))
  (void))

(define (near? a b) (for-all (lambda (x y) (<= (abs (- x y)) 2)) a b))

(define (wcag-contrast a b)
  (define (light c)
    (apply + (map (lambda (part share)
                    (let ([v (/ part 255.0)]) (* share (if (<= v 0.04045) (/ v 12.92) (expt (/ (+ v 0.055) 1.055) 2.4)))))
                  c '(0.2126 0.7152 0.0722))))
  (let ([x (light a)] [y (light b)])
    (/ (+ (max x y) 0.05) (+ (min x y) 0.05))))
