#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (houses) (houses list) (houses store) (houses zillow) (houses-test fixtures)
        (houses-test shown) (map-test page) (design-tokens) (ui) (codicons) (buffers) (views) (layout) (options) (minibuffer)
        (completion) (command-picker))

;; More homes than a view draws, so that the list's first line leaves the page.
(let-values ([(listings total shown)
              (houses/zillow:parse-reply
                (houses-test/fixtures:reply
                  (map (lambda (i)
                         (houses-test/fixtures:home (+ i 1) (format "~a N Birch Ln" (+ 1000 i)) (+ 100000 (* i 1000))
                           (cons "bedroomCount" (if (even? i) 3.0 2.0))))
                    (iota 300))
                  300 300))])
  (houses/store:record-look! (houses/zillow:make-search "Spokane, WA" #f 425000 '("singleFamily")) listings #t))

(define page (houses-test/shown:browser))

(define (js expression) (houses-test/shown:js page expression))

(define (wait-for expression) (houses-test/shown:wait-for page expression))

(define (click! selector)
  (wait-for (format "document.querySelector('~a') !== null" selector))
  (houses-test/shown:click! page selector))

(define (on-screen selector)
  (format "(() => { const e = document.querySelector('~a'); if (!e) return false; const r = e.getBoundingClientRect();
             return r.width > 0 && r.height > 0 && r.top >= 0 && r.bottom <= innerHeight && r.left >= 0 && r.right <= innerWidth + 1
               && e.contains(document.elementFromPoint(r.left + 4, r.top + r.height / 2)); })()" selector))

(define (heads-on-screen)
  (wait-for (on-screen ".header-line .houses-terms"))
  (wait-for (on-screen ".header-line .houses-heading[data-column=\"price\"]")))

;; The first row wholly in the list's view, and the row of point.
(define top-row
  "(() => { const view = document.querySelector('.houses-list').closest('.view').getBoundingClientRect();
     const row = [...document.querySelectorAll('.houses-row')].find((r) => r.getBoundingClientRect().top >= view.top - 1);
     return row?.querySelector('[data-column=\"address\"]').textContent.trim() ?? ''; })()")

(define current-row
  "document.querySelector('.houses-row[aria-current] [data-column=\"address\"]')?.textContent.trim() ?? ''")

(define (at-the-end)
  (wait-for "document.querySelector('.houses-filter-text-hidden') === null")
  (wait-for "[...document.querySelectorAll('.houses-row')].some((r) => r.textContent.includes('1299 N Birch Ln'))"))

(define (wheel-far)
  (let ([x (js "Math.round(document.querySelector('.houses-list').getBoundingClientRect().left) + 60")])
    (do ([i 0 (+ i 1)]) ((= i 6))
      (map-test/page:wheel! page x 400 700 #f)))
  (wait-for "document.querySelector('.houses-filter-text-hidden') === null")
  (settle))

;; The page reports a hand's scroll, and point follows it, a while after.
(define (settle)
  (define (state)
    (js "new Promise((done) => setTimeout(done, 700))")
    (list (js current-row) (js top-row)))
  (let loop ([before (state)])
    (let ([after (state)])
      (unless (equal? before after) (loop after)))))

(define (type-filter text)
  (do ([i 1 (+ i 1)]) ((> i (string-length text)))
    (test-browser:type! page (substring text (- i 1) i))
    (wait-for (format "document.querySelector('.houses-filter-field .line')?.textContent.startsWith('~a')" (substring text 0 i)))
    (wait-for (on-screen ".houses-filter-field"))))

(override-set! houses/zillow:send
  (lambda (body) (values 200 "{\"result\":{\"structuredContent\":{\"result\":\"An account\"}}}")))

(houses-test/shown:resize! page 1000 700)
(houses-test/shown:open-list! page)

(test "far down the list, the terms and headings stay over it"
  (heads-on-screen)
  (test-browser:press! page "M->")
  (at-the-end)
  (heads-on-screen)
  (wheel-far)
  (heads-on-screen))

(test "a click on a heading far down sorts and shows the first home"
  (test-browser:press! page "M->")
  (at-the-end)
  (click! ".header-line .houses-heading[data-column=\"price\"]")
  (wait-for "document.querySelector('.header-line .houses-heading[aria-sort=\"descending\"]') !== null")
  (wait-for (string-append "(" top-row ") === '1299 N Birch Ln'"))
  (click! ".header-line .houses-heading[data-column=\"price\"]")
  (wait-for (string-append "(" top-row ") === '1000 N Birch Ln'")))

(test "/ far down shows the filter as it is typed, and RET keeps it"
  (test-browser:press! page "M->")
  (at-the-end)
  (test-browser:press! page "/")
  (wait-for (on-screen ".houses-filter-field"))
  (type-filter "beds>=3")
  (wait-for "document.querySelector('.houses-filter-field').closest('.houses-terms').textContent.includes('150 of 300')")
  (test-browser:press! page "RET")
  (wait-for "document.querySelector('.header-line .houses-term')?.textContent.startsWith('beds>=3')")
  (heads-on-screen)
  (test-browser:press! page "K")
  (wait-for "document.querySelector('.header-line .houses-term') === null"))

(test "C-g puts back the filter, the row and the rows in view"
  (wheel-far)
  (let ([row (js current-row)] [top (js top-row)])
    (test-browser:press! page "/")
    (wait-for (on-screen ".houses-filter-field"))
    (type-filter "price<150k")
    (wait-for "document.querySelectorAll('.houses-row').length <= 50")
    (test-browser:press! page "C-g")
    (when (js "document.querySelector('.houses-terms[data-editing]') !== null")
      (test-browser:press! page "C-g"))
    (wait-for "document.querySelector('.houses-terms[data-editing]') === null && document.querySelector('.header-line .houses-term') === null")
    (wait-for (format "(~a) === '~a' && (~a) === '~a'" current-row row top-row top))
    (heads-on-screen)))

(test "with the mouse alone, a term edited far down ends at a click on a row"
  (test-browser:press! page "/")
  (type-filter "beds>=3 ")
  (test-browser:press! page "RET")
  (wait-for "document.querySelector('.header-line .houses-term') !== null")
  (wheel-far)
  (click! ".header-line .houses-term > button")
  (wait-for (on-screen ".houses-filter-field"))
  ;; Editing goes to the top, so the row is chosen once its rows are there.
  ;; The fifth home has sorted to the sixth row or above, so it is in view.
  (wait-for (string-append "(" top-row ") === '1000 N Birch Ln'"))
  (click! ".houses-row[data-map-point=\"11\"] [data-column=\"sqft\"]")
  (wait-for "document.querySelector('.houses-terms[data-editing]') === null")
  (heads-on-screen)
  (wheel-far)
  (click! ".header-line .houses-term > button + button")
  (wait-for "document.querySelector('.header-line .houses-term') === null")
  (heads-on-screen))

;; As wide as 16 characters in the address cell's own font.
(define address-room
  "(() => { const cell = document.querySelector('.houses-row [data-column=\"address\"]');
     const probe = document.createElement('span'); probe.style.cssText = 'position:absolute;width:16ch;font:' + getComputedStyle(cell.parentElement).font;
     cell.parentElement.append(probe); const room = probe.getBoundingClientRect().width; probe.remove();
     return cell.getBoundingClientRect().width >= room - 1; })()")

(define (shows column)
  (format "[...document.querySelectorAll('.header-line .houses-heading[data-column=\"~a\"], .houses-row [data-column=\"~a\"]')].some((e) => e.getBoundingClientRect().width > 0)"
    column column))

(define (in-view column)
  (format "(() => { const view = document.querySelector('.houses-list').closest('.view').getBoundingClientRect();
             const cell = document.querySelector('.houses-row[aria-current] [data-column=\"~a\"]').getBoundingClientRect();
             const head = document.querySelector('.header-line .houses-heading[data-column=\"~a\"]').getBoundingClientRect();
             return cell.width > 0 && cell.left >= view.left - 1 && cell.right <= view.right + 1 && Math.abs(cell.left - head.left) < 2; })()"
    column column))

(test "a list beside the page keeps the address's room and leaves out later columns"
  (wait-for address-room)
  (check-equal? #f (js (shows "other")))
  (wait-for (in-view "address"))
  (houses-test/shown:resize! page 1440 800)
  (wait-for (shows "other"))
  (wait-for (shows "reduced"))
  (wait-for address-room)
  (houses-test/shown:resize! page 1000 700)
  (wait-for (string-append "!(" (shows "other") ")")))

(test "an added column leaves the address within reach of the keys that move across the columns"
  (houses/list:set-columns! '(price beds baths sqft built garage days reduced other lot tax address))
  (for-each (lambda (i) (test-browser:press! page "<right>")) (iota 14))
  (wait-for (in-view "address"))
  (wait-for address-room)
  (for-each (lambda (i) (test-browser:press! page "<left>")) (iota 14))
  (wait-for (in-view "price"))
  (houses/list:set-columns! '(price beds baths sqft built garage days reduced other address)))

(test "on a phone too, the terms, headings and filter stay on screen far down"
  (test-browser:press! page "q")
  (wait-for "document.querySelector('.houses-list') === null")
  (houses-test/shown:resize! page 390 800)
  (houses-test/shown:open-list! page)
  (test-browser:press! page "M->")
  (at-the-end)
  (heads-on-screen)
  (wait-for (on-screen ".header-line .houses-heading[data-column=\"address\"]"))
  (test-browser:press! page "/")
  (wait-for (on-screen ".houses-filter-field"))
  (type-filter "beds>=3")
  (test-browser:press! page "C-g")
  (when (js "document.querySelector('.houses-terms[data-editing]') !== null")
    (test-browser:press! page "C-g"))
  (wait-for "document.querySelector('.houses-terms[data-editing]') === null")
  (heads-on-screen))
