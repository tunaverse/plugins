#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (buffers) (layout) (editing) (echo-area) (web) (rich-text) (rich-text-test page))

(define page (test-browser:open (page-options [width 600] [height 500] [color-scheme (color-scheme light)])))

;; Of 7 pixels by 5, from ImageMagick.
(define red-png
  "89504e470d0a1a0a0000000d4948445200000007000000050103000000b354649b000000206348524d00007a26000080840000fa00000080e8000075300000ea6000003a98000017709cba513c00000006504c5445ff0000ffffff411d341100000001624b474401ff022dde0000000774494d4507ea0c161735392fd4884d0000000b4944415408d76360800100000a0001e7f8dafa0000000049454e44ae426082")

(define red
  (web:publish!
    (u8-list->bytevector (map (lambda (i) (string->number (substring red-png (* 2 i) (* 2 (+ i 1))) 16)) (iota (quotient (string-length red-png) 2))))
    "image/png" #f))

(define (cdp method . parameters) (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (field alist name) (cdr (assoc name alist)))

(define (evaluate js)
  (field (field (cdp "Runtime.evaluate" (cons "expression" js) '("awaitPromise" . #t) '("returnByValue" . #t)) "result") "value"))

(define (show! . attributes)
  (layout:switch-to-buffer
    (rich-text-test/page:make (buffers:free-name "picture")
      (rich-text:paragraph '() "before " (rich-text:image (cons (cons 'src red) attributes)) " after\n")))
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (evaluate "[...document.querySelectorAll('.rich-text-image')].every((i) => i.complete && i.naturalWidth === 7)"))))

(define (size) (evaluate "(() => { const r = document.querySelector('.rich-text-image').getBoundingClientRect(); return [Math.round(r.width), Math.round(r.height)]; })()"))

(test "a picture has both sides it is given whatever its own, and its own proportions when it is given one or none"
  (show! '(width . 140) '(height . 20))
  (check-equal? '#(140 20) (size))
  (show! '(width . 140))
  (check-equal? '#(140 100) (size))
  (show!)
  (check-equal? '#(7 5) (size)))

(test "a picture wider than its view is made smaller in the proportions it is given"
  (show! '(width . 2000) '(height . 1000))
  (check (evaluate "(() => { const r = document.querySelector('.rich-text-image').getBoundingClientRect(); return r.right <= 600 && Math.abs(r.width / r.height - 2) < 0.02; })()")))

(define (middle)
  (let* ([at (evaluate "(() => { const r = document.querySelector('.rich-text-image').getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()")]
         [shot (field (cdp "Page.captureScreenshot"
                        (list "clip" (cons "x" (vector-ref at 0)) (cons "y" (vector-ref at 1)) '("width" . 1) '("height" . 1) '("scale" . 1)))
                 "data")])
    (evaluate
      (format "(async () => { const i = new Image(); i.src = 'data:image/png;base64,~a'; await i.decode(); const c = new OffscreenCanvas(1, 1).getContext('2d'); c.drawImage(i, 0, 0); return [...c.getImageData(0, 0, 1, 1).data].slice(0, 3); })()"
        shot))))

(test "a picture in the region is still seen, and is told from one that is not"
  (show! '(width . 70) '(height . 50))
  (check-equal? '#(255 0 0) (middle))
  (test-browser:press! page "M-< C-SPC M->")
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (evaluate "document.querySelector('.node[data-region] > .rich-text-image') !== null")))
  (let ([seen (middle)])
    (check (and (< 170 (vector-ref seen 0)) (< 40 (vector-ref seen 1) 140) (< 40 (vector-ref seen 2) 140)))))
