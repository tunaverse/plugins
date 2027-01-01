#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (options) (ask) (brouter) (keys) (buffers) (views)
        (layout) (minibuffer) (command-picker) (echo-area) (map) (routes) (routes model) (routes page)
        (routes-test server))

(define server (start-stand-in))
(options:set! brouter:server-address (stand-in-url server))
(options:set! routes/terrain:address (string-append (stand-in-url server) "/terrain/{z}/{x}/{y}.png"))
(options:set! routes/search:address (string-append (stand-in-url server) "/"))

(define (field key alist) (cdr (assq key alist)))
(define (positions) (map (lambda (p) (field 'position p)) (routes/model:points)))

(define a '(-105.28 . 40.015))
(define b '(-105.29 . 40.03))

;; The background map is stood in for, so no test uses the network.
(define stand-in-ground
  "{ const real = window.fetch;
     window.fetch = (address, options) => {
       if (!String(address?.url ?? address).startsWith('https://tiles.openfreemap.org/')) return real(address, options);
       const style = { version: 8, sources: {}, layers: [], glyphs: 'https://tiles.openfreemap.org/{fontstack}/{range}.pbf' };
       return Promise.resolve(new Response(JSON.stringify(style)));
     }; }")

(define page (test-browser:open (page-options [width 1440] [height 900]) stand-in-ground))

(define (cdp method parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(cdp "Network.setBlockedURLs" (list (cons "urls" (vector "*openfreemap*" "*arcgisonline*"))))

(define (result alist name)
  (cond [(assoc name alist) => cdr] [else #f]))

(define (js expression)
  (let ([answer (cdp "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t)))])
    (when (result answer "exceptionDetails")
      (error 'js "the page raised" expression (result answer "exceptionDetails")))
    (result (result answer "result") "value")))

(define (wait expression)
  (test-runner:wait-until (lambda () (eq? #t (js expression)))))

(define (applied!)
  (test-user:settle)
  (test-browser:wait-for-applied page))

;; The middle of the pin of the point with the number TEXT.
(define (pin text)
  (let ([at (js (format "(() => { const b = document.querySelector('.map-pin[aria-label=\"Point ~a\"]').getBoundingClientRect();
                                   return [b.x + b.width / 2, b.y + b.height / 2]; })()" text))])
    (values (vector-ref at 0) (vector-ref at 1))))

;; A pin is drawn before the camera has reached it.
(define (pins-settled)
  (let loop ([last (let-values ([(x y) (pin "1")]) (list x y))])
    (cdp "Runtime.evaluate" (list (cons "expression" "new Promise((done) => setTimeout(() => done(true), 300))")
                                  (cons "awaitPromise" #t)))
    (let ([now (let-values ([(x y) (pin "1")]) (list x y))])
      (unless (equal? last now) (loop now)))))

(define (drawn!)
  (applied!)
  (wait "Boolean(document.querySelector('tuna-map .maplibregl-canvas')) && document.querySelectorAll('.map-point').length >= 2")
  (pins-settled))

(define (question)
  (js "document.querySelector('.minibuffer-question')?.textContent ?? false"))

(define (asks! text)
  (test-runner:wait-until (lambda () (equal? text (question)))))

(define (answered!)
  (test-runner:wait-until (lambda () (not (question))))
  (applied!))

(define (type-key! . keys)
  (for-each (lambda (key) (test-browser:press! page key)) keys))

(define (run! command)
  (type-key! "M-x")
  (test-browser:type! page command)
  (type-key! "RET")
  (applied!))

(define (list-shown!)
  (run! "routes:show")
  (wait "document.querySelectorAll('.routes-list .routes-row').length > 0"))

(define (clear-by-menu!)
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".map-controls button[aria-label=More]")))))
  (wait "Boolean(document.querySelector('.transient-menu'))")
  (applied!)
  (test-browser:click! page
    (find (lambda (e) (string=? "Clear the route…" (element-text e)))
      (test-browser:call (lambda () (page-query page ".transient-menu .ui-label"))))))

(define (not-saved name points)
  (format "~a, ~a points, is not saved.  [s]ave it, [g]o on without saving, or [c]ancel " name points))

(test "only the menu behind the dots and C-c C-k clear the route, each after asking what goes"
  (routes/model:plan! (list a b) 'hiking)
  (routes/model:wait)
  (run! "routes:plan")
  (drawn!)
  (let ([before (positions)])
    (check-equal? #f (keys:lookup-in (list routes/page:keymap) "k"))
    (type-key! "C-c" "C-k")
    (asks! "Clear this route and its 2 points? (y or n) ")
    (type-key! "C-g")
    (answered!)
    (check-equal? before (positions))
    (clear-by-menu!)
    (asks! "Clear this route and its 2 points? (y or n) ")
    (type-key! "y")
    (test-runner:wait-until (lambda () (null? (positions))))
    (applied!)
    (type-key! "C-/")
    (test-runner:wait-until (lambda () (equal? before (positions))))))

(test "a new route is planned without asking only when the one before is as saved"
  (routes/model:plan! (list a b) 'hiking)
  (routes/model:wait)
  (routes/model:save-as! "Kept")
  (list-shown!)
  (type-key! "+")
  (test-runner:wait-until (lambda () (null? (positions))))
  (routes/model:plan! (list a b) 'hiking)
  (routes/model:set-name! "Walk")
  (routes/model:wait)
  (let ([before (positions)] [count (length (routes/model:saved))])
    (list-shown!)
    (type-key! "+")
    (asks! (not-saved "Walk" 2))
    (type-key! "c")
    (answered!)
    (check-equal? before (positions))
    (type-key! "+")
    (asks! (not-saved "Walk" 2))
    (type-key! "C-g")
    (answered!)
    (check-equal? before (positions))
    (type-key! "+")
    (asks! (not-saved "Walk" 2))
    (type-key! "g")
    (test-runner:wait-until (lambda () (null? (positions))))
    (check-equal? count (length (routes/model:saved)))))

(test "changing a saved route asks about the route it would replace"
  (routes/model:plan! (list a b) 'hiking)
  (routes/model:set-name! "Walk")
  (routes/model:wait)
  (let ([before (positions)]
        [kept (find (lambda (r) (string=? "Kept" (field 'name r))) (routes/model:saved))])
    (list-shown!)
    (test-browser:click! page
      (find (lambda (e) (string=? "Kept" (element-text e)))
        (test-browser:call (lambda () (page-query page ".routes-title")))))
    (drawn!)
    (type-key! "e")
    (asks! (not-saved "Walk" 2))
    (type-key! "C-g")
    (answered!)
    (check-equal? before (positions))
    (type-key! "e")
    (asks! (not-saved "Walk" 2))
    (type-key! "s")
    (asks! "Save as (default Walk): ")
    (type-key! "RET")
    (test-runner:wait-until (lambda () (eqv? (field 'id kept) (field 'id (routes/model:summary)))))
    (check (exists (lambda (r) (string=? "Walk" (field 'name r))) (routes/model:saved)))))

(test "an imported file replaces a route not saved only after asking"
  (let ([path (string-append (getenv "HOME") "/imported.gpx")])
    (routes/model:plan! (list a b) 'hiking)
    (routes/model:wait)
    (routes/model:export-gpx! path)
    (routes/model:plan! (list a b '(-105.27 . 40.008)) 'hiking)
    (routes/model:set-name! "Three")
    (routes/model:wait)
    (options:set! ask:file-name-reader (lambda (question . folder) path))
    (run! "routes:plan")
    (drawn!)
    (let ([before (positions)])
      (type-key! "i")
      (asks! (not-saved "Three" 3))
      (type-key! "c")
      (answered!)
      (check-equal? before (positions))
      (type-key! "i")
      (asks! (not-saved "Three" 3))
      (type-key! "g")
      (test-runner:wait-until (lambda () (not (equal? before (positions))))))
    (options:unset! ask:file-name-reader)
    (delete-file path)))

(test "a saved route is deleted from the list only after asking"
  (let ([count (length (routes/model:saved))])
    (list-shown!)
    (test-browser:click! page
      (find (lambda (e) (string=? "Kept" (element-text e)))
        (test-browser:call (lambda () (page-query page ".routes-title")))))
    (applied!)
    (list-shown!)
    (type-key! "d")
    (asks! "Delete Kept? (y or n) ")
    (type-key! "n")
    (answered!)
    (check-equal? count (length (routes/model:saved)))
    (type-key! "d")
    (asks! "Delete Kept? (y or n) ")
    (type-key! "y")
    (test-runner:wait-until (lambda () (= (- count 1) (length (routes/model:saved)))))
    (applied!)
    (type-key! "u")
    (test-runner:wait-until (lambda () (= count (length (routes/model:saved)))))
    (applied!)
    (type-key! "n" "m" "m" "d")
    (asks! "Delete these 2 routes? (y or n) ")
    (type-key! "n")
    (answered!)
    (check-equal? count (length (routes/model:saved)))))

(stand-in-stop! server)
