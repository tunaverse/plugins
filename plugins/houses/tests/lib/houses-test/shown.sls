#!tuna
(plugin (houses-test shown))
(import (houses store) (houses zillow) (houses-test fixtures) (test-runner) (test-browser) (cdp page) (map-test page))

;; Three homes, the cheapest first, and a browser page that reaches neither
;; the maps' grounds nor the homes' photos.
(define (homes!)
  (let-values ([(listings total shown)
                (houses/zillow:parse-reply
                  (houses-test/fixtures:reply
                    (map (lambda (zpid line price latitude longitude)
                           (houses-test/fixtures:home zpid line price
                             `("geoRegion" . (("latLong" . (("latitude" . ,latitude) ("longitude" . ,longitude)))))))
                      '(1 2 3) '("12 N Birch Ln" "20 N Alder Ct" "31 E Cedar Rd")
                      '(200000 300000 400000) '(47.60 47.65 47.70) '(-117.50 -117.45 -117.40))
                    3 3))])
    (houses/store:record-look! (houses/zillow:make-search "Spokane, WA" #f 425000 '("singleFamily")) listings #t)))

(define (browser)
  (let ([page (map-test/page:open-map-page)])
    (map-test/page:cdp page "Network.setBlockedURLs"
      (list (cons "urls" (vector "*openfreemap*" "*arcgisonline*" "*photos.example*"))))
    page))

(define (js page expression) (map-test/page:js page expression))

(define (wait-for page expression)
  (test-runner:wait-until
    (lambda () (eq? #t (js page expression)))
    (lambda () (js page "document.querySelector('.houses-page, .houses-list')?.innerText ?? null"))))

(define (resize! page width height)
  (map-test/page:cdp page "Emulation.setDeviceMetricsOverride"
    `(("width" . ,width) ("height" . ,height) ("deviceScaleFactor" . 1) ("mobile" . #f))))

(define (open-list! page)
  (test-browser:press! page "M-x")
  (test-browser:type! page "houses")
  (test-browser:press! page "RET")
  (wait-for page "document.querySelectorAll('.houses-row').length > 0"))

(define (click! page selector)
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page selector))))))
