#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (layout) (buffers) (editing) (views-test settled))

(define early
  (string-append
    "window.__errors = []; window.__patches = 0;"
    " document.addEventListener('datastar-fetch', (e) => { if (e.detail.type === 'datastar-patch-elements') window.__patches++; });"
    " window.addEventListener('error', (e) => window.__errors.push(e.message));"
    " window.addEventListener('unhandledrejection', (e) => window.__errors.push(String(e.reason)));"))

(define page (test-browser:open (page-options [width 800] [height 500]) early))

(define (evaluate js) (views-test/settled:evaluate page js))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

;; Loads the page as far as its request for a module of FILE's name, which
;; waits, and returns the request.
(define (load-up-to! file)
  (cdp! "Fetch.enable" (cons "patterns" (vector (list (cons "urlPattern" (string-append "*/" file "*"))))))
  (test-browser:call
    (lambda ()
      (let ([session (page-session page)])
        (with-events (requests session "Fetch.requestPaused")
          (cdp-call session "Page.reload" (list (cons "ignoreCache" #t)))
          (cdr (assoc "requestId" (event-params (events-wait requests (lambda (e) #t))))))))))

(define (load-on! request)
  (cdp! "Fetch.continueRequest" (cons "requestId" request))
  (cdp! "Fetch.disable"))

(define shown 0)

(define (another-screen!)
  (set! shown (+ shown 1))
  (layout:switch-to-buffer (buffers:make (buffers:free-name "loaded") (format "text ~a\n" shown))))

(define (wait-for js) (test-runner:wait-until (lambda () (evaluate js)) (lambda () (list js (evaluate "document.querySelector('main#screen').textContent")))))

(test "a page raises no error as it loads, though a screen comes before a module of views has"
  (for-each
    (lambda (file)
      (let ([request (load-up-to! file)])
        (another-screen!)
        (wait-for "window.__patches > 0")
        (load-on! request))
      (wait-for "document.readyState === 'complete' && customElements.get('tuna-scroller') !== undefined")
      (another-screen!)
      (wait-for (format "document.activeElement?.matches('.view-lines[contenteditable=\"true\"]') === true && document.activeElement.textContent.startsWith('text ~a')" shown))
      (cdp! "Input.insertText" (cons "text" "typed "))
      (wait-for (format "document.activeElement.textContent.startsWith('typed text ~a')" shown))
      (check-equal? (list file '#()) (list file (evaluate "window.__errors"))))
    '("input.js" "layer.js" "scroller.js" "spot.js" "keys.js")))
