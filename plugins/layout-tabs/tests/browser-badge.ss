#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (options) (layout) (layout-tabs) (views) (buffers) (layout-tabs-test panels))

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define panel layout-tabs-test/panels:tabs-panel)

(layout:display-buffer panel layout-tabs-test/panels:placement)

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (the selector) (car (query selector)))
(define (box selector) (let ([e (the selector)]) (test-browser:call (lambda () (element-box e)))))
(define (style selector property) (let ([e (the selector)]) (test-browser:call (lambda () (element-style e property)))))
(define (right r) (+ (rectangle-x r) (rectangle-width r)))
(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))

(define (set-badge! badge)
  (buffers:with-buffer panel (options:set-local! layout-tabs:badge badge))
  (test-browser:wait-for-applied page))

(define (resize! width)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" width) (cons "height" 800) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))))
  (test-browser:wait-for-applied page))

(test "a badge of one, two or three characters is whole inside its strip of icons, over the icon's lower corner, at any window's width"
  (for-each
    (lambda (width)
      (resize! width)
      (for-each
        (lambda (badge)
          (set-badge! badge)
          (let ([strip (box ".tabs-strip")] [icon (box ".layout-tabs-icon")] [b (box ".layout-tabs-badge")])
            (check-equal? (list width badge #t) (list width badge (<= (rectangle-x strip) (rectangle-x b) (right b) (right strip))))
            (check (< (rectangle-x icon) (right b)))
            (check (< (rectangle-y icon) (rectangle-y b) (bottom icon)))))
        '("5" "10" "99+")))
    '(1200 390)))

(test "under forced colours, which drop its fill, a badge has an outline"
  (check-equal? "none" (style ".layout-tabs-badge" "outline-style"))
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list (cons "name" "forced-colors") (cons "value" "active"))))))))
  (check-equal? "solid" (style ".layout-tabs-badge" "outline-style")))
