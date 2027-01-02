#!tuna
(import (tuna) (test) (test-runner) (test-user) (ask) (buffers) (layout) (options) (views) (houses)
        (houses county) (houses list) (houses page) (houses store) (houses zillow) (houses-test fixtures)
        (map))

;; Going into a page asks Zillow for its account of the home's Zestimate.
(override-set! houses/zillow:send
  (lambda (body) (values 200 "{\"result\":{\"structuredContent\":{\"result\":\"An account\"}}}")))

(define said '())
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

;; What the next prompts are answered with: a line, a choice's label or an
;; option's key.
(define answers '())
(define (next-answer!) (let ([answer (car answers)]) (set! answers (cdr answers)) answer))
(define (answering! . texts) (set! answers texts))
(options:set! ask:line-reader (lambda (question default) (next-answer!)))
(options:set! ask:choice-reader (lambda (question choices) (cdr (assoc (next-answer!) choices))))
(options:set! ask:multiple-choice-reader
  (lambda (question options . default)
    (let ([key (next-answer!)])
      (ask:option-value (find (lambda (o) (string=? key (ask:option-key o))) options)))))

(define (home zpid line price . changes)
  (apply houses-test/fixtures:home zpid line price changes))

(let-values ([(listings total shown)
              (houses/zillow:parse-reply
                (houses-test/fixtures:reply
                  (list (home 1 "12 N Birch Ln" 200000) (home 2 "20 N Alder Ct" 300000)
                    (home 3 "31 E Cedar Rd" 400000 '("geoRegion" . (("latLong" . (("latitude" . 47.6) ("longitude" . -117.4)))))))
                  3 3))])
  (houses/store:record-look! (houses/zillow:make-search "Spokane, WA" #f 425000 '("singleFamily")) listings #t))

(define (list-addresses) (map houses/store:home-address (houses/list:homes)))

(define (decisions) (map (lambda (zpid) (houses/store:home-decision (houses/store:find-home zpid))) '(1 2 3)))

(define (press! keys) (test-user:press! keys))

(define (tab name)
  (find (lambda (e)
          (string=? name (let ([text (test-user:element-text e)])
                           (substring text 0 (min (string-length name) (string-length text))))))
    (test-user:elements (test-user:screen) "houses-tab")))

(define (selected)
  (test-user:element-attribute (car (test-user:elements-with (test-user:screen) "selected")) "selected"))

(define (shown-buffer) (buffers:name (views:buffer (layout:selected-view))))

(define (shown-buffers)
  (remove " *Minibuf*" (map (lambda (v) (buffers:name (views:buffer v))) (layout:views))))

(test "the list opens on the homes not decided, cheapest first, with the map beside it"
  (test-user:show! "|")
  (commands:run houses:houses)
  (test-user:settle)
  (check-equal? "*Houses*" (shown-buffer))
  (check-equal? '("12 N Birch Ln" "20 N Alder Ct" "31 E Cedar Rd") (list-addresses))
  (check-equal? '("*House*" "*Houses map*" "*Houses*") (list-sort string<? (shown-buffers)))
  (check-equal? "[1]" (selected))
  (check-equal? "12 N Birch Ln" (houses/store:home-address (houses/page:home))))

;; What the map's element was last asked to bring into view, but for its number.
(define (panned-to)
  (let walk ([x (test-user:screen)])
    (cond
      [(not (pair? x)) #f]
      [(eq? (car x) 'tuna-map)
       (let ([pan (test-user:element-attribute x "pan")])
         (and (not (string=? pan "[]")) (substring pan (+ 1 (let comma ([i 0]) (if (char=? (string-ref pan i) #\,) i (comma (+ i 1))))) (string-length pan))))]
      [else (or (walk (car x)) (walk (cdr x)))])))

(test "the page and the map follow point"
  (press! "n")
  (test-user:settle)
  (check-equal? "[2]" (selected))
  (check-equal? "-117.5,47.5]" (panned-to))
  (check-equal? "20 N Alder Ct" (houses/store:home-address (houses/page:home)))
  (press! "p")
  (test-user:settle)
  (check-equal? "[1]" (selected)))

(test "q closes the list, its page and its map"
  (press! "RET")
  (check-equal? "*House*" (shown-buffer))
  (press! "q")
  (check-equal? "*Houses*" (shown-buffer))
  (press! "q")
  (check-equal? '("*test*") (shown-buffers))
  (commands:run houses:houses)
  (test-user:settle))

(test "k keeps and x rejects the home at point, and u takes the last back"
  (press! "k")
  (check-equal? '(kept new new) (decisions))
  (press! "x")
  (check-equal? '(kept rejected new) (decisions))
  (check-equal? '("31 E Cedar Rd") (list-addresses))
  (press! "u")
  (check-equal? '(kept new new) (decisions))
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses)))

(test "a click on a view's name above the list shows its homes"
  (test-user:click-element! (tab "Kept"))
  (check-equal? '("12 N Birch Ln") (list-addresses))
  (test-user:click-element! (tab "New"))
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses)))

(test "j shows the homes of the view chosen by its first letter"
  (answering! "k")
  (press! "j")
  (check-equal? '("12 N Birch Ln") (list-addresses))
  (answering! "n")
  (press! "j")
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses)))

(test "/ filters the list by what is typed, RET keeps it and C-g puts the old one back"
  (press! "/")
  (test-user:type! "cedar")
  (check-equal? '("31 E Cedar Rd") (list-addresses))
  (press! "RET")
  (check-equal? "cedar" (houses/list:filter-text))
  (press! "/")
  (test-user:type! " none")
  (check-equal? '() (list-addresses))
  (press! "C-g")
  (check-equal? "cedar" (houses/list:filter-text))
  (press! "/")
  (press! "C-a C-k RET")
  (check-equal? "" (houses/list:filter-text))
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses)))

(test "RET opens the page of a home, where a note is added and q goes back"
  (press! "RET")
  (check-equal? "*House*" (shown-buffer))
  (answering! "Roof looks new")
  (press! "e")
  (check-equal? '("Roof looks new") (map cadr (houses/store:home-notes (houses/store:find-home 2))))
  (press! "q")
  (check-equal? "*Houses*" (shown-buffer)))

(test "n on the page goes to the next home, and q goes back to the list at that home"
  (press! "RET")
  (press! "n")
  (press! "q")
  (check-equal? "31 E Cedar Rd" (houses/store:home-address (houses/list:home-at (layout:selected-view)))))

(define (heading column)
  (find (lambda (e) (equal? column (test-user:element-attribute e "data-column")))
    (test-user:elements (test-user:screen) "houses-heading")))

(test "s sorts by the column chosen, and a click on its heading or the same choice again reverses"
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses))
  (answering! "Price")
  (press! "s")
  (check-equal? '("31 E Cedar Rd" "20 N Alder Ct") (list-addresses))
  (test-user:click-element! (heading "price"))
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses))
  (test-user:click-element! (heading "address"))
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses))
  (test-user:click-element! (heading "address"))
  (check-equal? '("31 E Cedar Rd" "20 N Alder Ct") (list-addresses))
  (answering! "Price")
  (press! "s")
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses)))

(test "c adds a column before the address, removes one and moves one"
  (let ([before (houses/list:columns)])
    (answering! "a" "Heating")
    (press! "c")
    (check (memq 'heating (houses/list:columns)))
    (check-equal? 'address (car (reverse (houses/list:columns))))
    (answering! "r" "Heating")
    (press! "c")
    (check-equal? before (houses/list:columns))
    (answering! "m" "Built" "Price")
    (press! "c")
    (check-equal? (cons 'built (remq 'built before)) (houses/list:columns))
    (answering! "m" "Built" "Garage")
    (press! "c")
    (check-equal? before (houses/list:columns))))

(define (question-answers zpid)
  (let ([home (houses/store:find-home zpid)])
    (map (lambda (q) (cdr (assq (houses/store:question-name q) (houses/store:home-answers home))))
      (houses/store:questions))))

(test "+ adds a question as a column, and a answers it or says what the garage is"
  (houses/list:select! 2 (layout:selected-view))
  (answering! "Workshop?")
  (press! "+")
  (check-equal? '("Workshop?") (map houses/store:question-text (houses/store:questions)))
  (check (memq (houses/store:question-name (car (houses/store:questions))) (houses/list:columns)))
  (answering! "1" "y")
  (press! "a")
  (check-equal? '(yes) (question-answers 2))
  (answering! "g" "d")
  (press! "a")
  (check-equal? 'detached (houses/store:home-garage (houses/store:find-home 2))))

(test "u says which home came back, and goes to it from another view's home"
  (houses/list:select! 2 (layout:selected-view))
  (press! "k")
  (set! said '())
  (press! "u")
  (check-equal? '("20 N Alder Ct is back: not decided") said)
  (check-equal? "20 N Alder Ct" (houses/store:home-address (houses/list:home-at (layout:selected-view)))))

(test "a filter that cannot be read says what is wrong and keeps the text"
  (press! "/")
  (test-user:type! "price<cheap")
  (press! "RET")
  (check-equal? "price<cheap" (houses/list:filter-text))
  (check (find (lambda (e) (test-user:element-attribute e "data-problem"))
           (test-user:elements (test-user:screen) "houses-note")))
  (press! "/")
  (press! "C-a C-k RET"))

(test "a term half typed is left out, and its column's values are offered as it is typed"
  (press! "/")
  (test-user:type! "price<")
  (test-user:settle)
  (check-equal? 2 (length (houses/list:homes)))
  (check (not (find (lambda (e) (test-user:element-attribute e "data-problem"))
                (test-user:elements (test-user:screen) "houses-note"))))
  (test-user:type! "350k")
  (check-equal? '("20 N Alder Ct") (list-addresses))
  (press! "RET")
  (check-equal? "price<350k" (houses/list:filter-text)))

(define (term-buttons)
  (map test-user:element-text (test-user:elements (test-user:screen) "houses-term")))

(test "the filter's terms stand above the list, and a click on a term's cross takes it out"
  (houses/list:set-filter! "price<350k alder")
  (test-user:settle)
  (check-equal? 2 (length (term-buttons)))
  (houses/list:remove-term! 0)
  (check-equal? "alder" (houses/list:filter-text))
  (press! "K")
  (check-equal? "" (houses/list:filter-text)))

(test "f filters by the cell the arrows are at, writing a term"
  (houses/list:select! 2 (layout:selected-view))
  (press! "<right>")
  (check-equal? 'price (houses/list:column))
  (press! "f")
  (press! ">")
  (check-equal? "price>=300k" (houses/list:filter-text))
  (press! "f")
  (press! "K")
  (press! "<right>")
  (press! "f")
  (press! "=")
  (check-equal? "beds:3" (houses/list:filter-text))
  (press! "K"))

(test "f on a text cell writes a term that means the whole value"
  (houses/list:select! 2 (layout:selected-view))
  (houses/list:set-column! 'address)
  (press! "f")
  (press! "=")
  (check-equal? "address=\"20 N Alder Ct\"" (houses/list:filter-text))
  (check-equal? '("20 N Alder Ct") (list-addresses))
  (press! "K")
  (houses/list:select! 2 (layout:selected-view))
  (press! "f")
  (press! "!")
  (check-equal? "!address=\"20 N Alder Ct\"" (houses/list:filter-text))
  (check-equal? '("31 E Cedar Rd") (list-addresses))
  (press! "K"))

(test "v switches the map beside the list between streets and photos from above"
  (check-equal? 'streets (map:ground (houses/list:shown-map)))
  (press! "v")
  (check-equal? 'aerial (map:ground (houses/list:shown-map)))
  (press! "v")
  (check-equal? 'streets (map:ground (houses/list:shown-map))))

(test "S changes what a look asks for, and New holds only that"
  (press! "S")
  (press! "1")
  (check-equal? 300000 (houses/zillow:search-highest (houses/zillow:current-search)))
  (check-equal? '("20 N Alder Ct") (list-addresses))
  (press! "S")
  (press! "0")
  (check-equal? '("20 N Alder Ct" "31 E Cedar Rd") (list-addresses)))
