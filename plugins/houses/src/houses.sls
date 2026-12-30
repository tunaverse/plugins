#!tuna
(plugin houses)
(import (houses fields) (houses filter) (houses list) (houses look) (houses page) (houses store) (houses text) (houses zillow)
        (ask) (browse-url) (buffers) (views) (commands) (editing) (completion) (hooks) (keys) (layout) (layout-split)
        (map) (tables) (transient) (web))

;; A list, a page and a map side by side need this many columns.
(define %side-by-side 100)

(define (%columns view)
  (let ([client (web:current-client)])
    (and client (let-values ([(columns lines) (views:body-size view client)]) columns))))

(define (%in? buffer) (and buffer (eq? (buffers:current) buffer)))

(define (%home-here who)
  (or (cond
        [(%in? (houses/list:buffer)) (houses/list:home-at (views:command-view who))]
        [(%in? (houses/page:buffer)) (houses/page:home)]
        [else #f])
      (error who "No home here")))

(define (%address home) (houses/store:home-address home))

(define (%go-to! who home)
  (when (houses/list:buffer)
    (houses/list:select! (houses/store:home-zpid home) (views:command-view who)))
  (when (%in? (houses/page:buffer))
    (houses/page:open! home)))

;; The next home is chosen before the change, which may take this one out of
;; the list.
(define (%decide! who decision)
  (let* ([zpid (houses/store:home-zpid (%home-here who))]
         [next (houses/list:after zpid)])
    (houses/store:decide! zpid decision)
    (when next (%go-to! who next))))

(commands:define-command (keep)
  "Keeps the home here and goes to the next one."
  (%decide! 'houses:keep 'kept))

(commands:define-command (reject)
  "Rejects the home here, until its price or status changes, and goes to the next one."
  (%decide! 'houses:reject 'rejected))

(commands:define-command (undo)
  "Takes back the last decision to keep or reject, and goes to its home."
  (let ([zpid (houses/store:undo!)])
    (if (not zpid)
        (ask:message "No decision to take back")
        (let ([home (houses/store:find-home zpid)])
          (houses/list:refresh!)
          (when (and (houses/list:buffer) (not (houses/list:position zpid))
                     (not (%in? (houses/page:buffer))))
            (houses/list:show-view! (houses/store:home-view home)))
          (%go-to! 'houses:undo home)
          (ask:message
            (format "~a is back: ~a" (%address home)
              (case (houses/store:home-decision home)
                [(new) "not decided"]
                [(kept) "kept"]
                [else "rejected"])))))))

(define (%blank? text) (for-all char-whitespace? (string->list text)))

(commands:define-command (add-note)
  "Adds a note to the home here."
  (let* ([home (%home-here 'houses:add-note)]
         [text (ask:line (format "Note on ~a: " (%address home)))])
    (unless (%blank? text)
      (houses/store:note! (houses/store:home-zpid home) text))))

(define (%question-options questions)
  (map (lambda (question key)
         (ask:option (string key) (houses/store:question-text question) (houses/store:question-name question)))
    questions
    (list-head (string->list "123456789defhijklmnopqrstuvwxyz") (length questions))))

(commands:define-command (answer)
  "Answers one of your questions for the home here, or says what garage it has."
  (let* ([home (%home-here 'houses:answer)]
         [zpid (houses/store:home-zpid home)]
         [questions (houses/store:questions)]
         [asked (ask:multiple-choice (format "~a, answer: " (%address home))
                  (append (%question-options questions) (list (ask:option "g" "Garage" #f))))])
    (if asked
        (houses/store:answer! zpid asked
          (ask:multiple-choice
            (string-append
              (houses/store:question-text (find (lambda (q) (eq? (houses/store:question-name q) asked)) questions))
              " ")
            (list (ask:option "y" "yes" 'yes) (ask:option "n" "no" 'no) (ask:option "u" "unknown" 'unknown))))
        (houses/store:set-garage! zpid
          (ask:multiple-choice (format "Garage at ~a: " (%address home))
            (list (ask:option "n" "none" 'none) (ask:option "a" "attached" 'attached)
              (ask:option "d" "detached" 'detached) (ask:option "b" "both" 'both)
              (ask:option "c" "as the county says" #f)))))))

(define (%insert-before names name before)
  (cond
    [(null? names) (list name)]
    [(eq? (car names) before) (cons name names)]
    [else (cons (car names) (%insert-before (cdr names) name before))]))

(define (%add-column! name)
  (houses/list:set-columns! (%insert-before (remq name (houses/list:columns)) name 'address)))

(commands:define-command (add-question)
  "Adds a question of your own, a column from then on."
  (let ([text (ask:line "New question: ")])
    (unless (%blank? text)
      (%add-column! (houses/fields:add-question! text))
      (houses/list:refresh!)
      (ask:message "Answer it for a home with a"))))

(define (%field-choices names)
  (filter values
    (map (lambda (name)
           (let ([f (houses/list:field name)])
             (and f (cons (houses/fields:field-label f) name))))
      names)))

(commands:define-command (choose-columns)
  "Adds a column to the list of homes, removes one or moves one."
  (let ([shown (houses/list:columns)])
    (case (ask:multiple-choice "Columns: "
            (list (ask:option "a" "add" 'add) (ask:option "r" "remove" 'remove) (ask:option "m" "move" 'move)))
      [(add)
       (%add-column!
         (ask:choice "Add column: "
           (%field-choices (remp (lambda (name) (memq name shown)) (map houses/fields:field-name (houses/list:fields))))))]
      [(remove) (houses/list:set-columns! (remq (ask:choice "Remove column: " (%field-choices shown)) shown))]
      [else
       (let* ([name (ask:choice "Move column: " (%field-choices shown))]
              [others (remq name shown)]
              [before (ask:choice "To before: " (append (%field-choices others) (list (cons "the end" #f))))])
         (houses/list:set-columns! (%insert-before others name before)))])))

(define (%sort-by! name)
  (let ([order (houses/list:order)])
    (if (and (eq? name (car order)) (not (cdr order)))
        (houses/list:sort-descending! name)
        (houses/list:sort! name))))

(commands:define-command (sort-homes)
  "Sorts the list of homes by a column; by the same one again, the other way around."
  (%sort-by! (ask:choice "Sort by: " (%field-choices (map houses/fields:field-name (houses/list:fields))))))

(commands:define-command (change-view)
  "Shows the new, changed, kept, rejected or gone homes."
  (houses/list:show-view!
    (ask:multiple-choice "Show: "
      (map (lambda (entry)
             (let ([name (string-downcase (cdr entry))])
               (ask:option (substring name 0 1) name (car entry))))
        houses/list:view-names))))

(define (%move! who step)
  (let* ([home (cond
                 [(%in? (houses/list:buffer)) (houses/list:home-at (views:command-view who))]
                 [else (houses/page:home)])]
         [i (and home (houses/list:position (houses/store:home-zpid home)))]
         [next (houses/list:at (cond [i (+ i step)] [(> step 0) 0] [else -1]))])
    (cond
      [next (%go-to! who next)]
      [(and home (not i)) (ask:message "This home is not in the list as it is shown")]
      [else (ask:message (if (> step 0) "No more homes" "This is the first home"))])))

(commands:define-command (next-home [n (commands:prefix-number)])
  "Goes to the next home of the list."
  (%move! 'houses:next-home n))

(commands:define-command (previous-home [n (commands:prefix-number)])
  "Goes to the home before this one in the list."
  (%move! 'houses:previous-home (- n)))

(commands:define-command (column-left)
  "Moves to the column left of the one the keys are at, which f filters by."
  (houses/list:move-column! -1))

(commands:define-command (column-right)
  "Moves to the column right of the one the keys are at, which f filters by."
  (houses/list:move-column! 1))

;; views:showing gives other windows' views too, which cannot be selected here.
(define (%views-of b)
  (if b (filter (lambda (view) (eq? (views:buffer view) b)) (layout:views)) '()))

;; The list beside its map is itself narrow, so a map shown says there was room.
(define (%no-room? view)
  (and (null? (%views-of (buffers:find houses/list:map-name)))
       (let ([columns (%columns view)]) (and columns (< columns %side-by-side)))))

;; The page at the top right of the list and the map under it, when the
;; list is wide enough and no page is shown yet.
(define (%show-beside! view)
  (unless (%no-room? view)
    (let ([home (or (houses/list:home-at view) (houses/list:at 0))]
          [map-buffer (houses/list:map-buffer)])
      (when (null? (%views-of (houses/page:buffer)))
        ;; A map shown alone, over no home yet, is moved under the page.
        (when home
          (for-each (lambda (map-view) (layout:select! map-view) (commands:run layout:delete-view))
            (%views-of map-buffer)))
        (layout:select! view)
        (cond
          [home
           (layout:select! (layout:display-buffer (houses/page:open! home) layout-split:display-right))
           (layout:display-buffer map-buffer layout-split:display-below)]
          [(null? (%views-of map-buffer)) (layout:display-buffer map-buffer layout-split:display-right)])
        (layout:select! view)
        ;; The page was written before the map showed, so it drew its own.
        (houses/page:refresh!)))))

(define (%list-view)
  (let ([shown (%views-of (houses/list:buffer))])
    (and (pair? shown) (car shown))))

(commands:define-command (open-home)
  "Goes into the page of the home here, asking Zillow how its Zestimate changed; in a narrow window the page takes the list's place."
  (let* ([home (%home-here 'houses:open-home)]
         [view (views:command-view 'houses:open-home)])
    (houses/look:learn-home! home)
    (houses/list:select! (houses/store:home-zpid home) view)
    (let* ([page (houses/page:open! home)] [shown (%views-of page)])
      (cond
        [(pair? shown) (layout:select! (car shown))]
        [(%no-room? view) (layout:switch-to-buffer page) (houses/page:refresh!)]
        [else (%show-beside! view) (let ([shown (%views-of page)]) (when (pair? shown) (layout:select! (car shown))))]))))

(commands:define-command (browse-home)
  "Opens the home's page on Zillow in the browser."
  (let ([url (houses/store:home-url (%home-here 'houses:browse-home))])
    (if url
        (browse-url:open url (web:current-client))
        (ask:message "Zillow gave no page for this home"))))

(commands:define-command (switch-ground)
  "Switches the map beside the list between streets and photos from above."
  (map:switch-ground! (houses/list:shown-map)))

(commands:define-command (toggle-layer)
  "Shows or hides flood zones or zoning on the map beside the list."
  (map:choose-layer! (houses/list:shown-map)))

(commands:define-command (close-page)
  "Leaves the page of a home for the list."
  (cond
    [(%list-view) => (lambda (view) (layout:select! view))]
    [else (layout:quit-view)]))

(define (%start! start!)
  (ask:message
    (if (start!)
        (houses/look:running)
        "A look or a county download is going on"))
  (houses/list:redraw!))

(define (%finished outcome)
  (ask:message (houses/list:status))
  (cond [(%list-view) => (lambda (view)
                           (when (null? (%views-of (houses/page:buffer)))
                             (let ([selected (layout:selected-view)])
                               (%show-beside! view)
                               (layout:select! selected))))]))

(commands:define-command (look)
  "Asks Zillow for the homes for sale, and saves what is new or changed."
  (%start! houses/look:look!))

(commands:define-command (fetch-county)
  "Downloads the county's records again."
  (when (ask:y-or-n? "Download the county's file, 292 MB? ")
    (%start! houses/look:fetch-county!)))

;;; The search

(define (%search-with! region lowest highest types)
  (houses/zillow:set-search! (houses/zillow:make-search region lowest highest types))
  (houses/list:refresh!)
  (ask:message "The next look asks for this; press g to look now"))

(define (%change-search! proc)
  (let ([search (houses/zillow:current-search)])
    (proc (houses/zillow:search-region search) (houses/zillow:search-lowest search)
      (houses/zillow:search-highest search) (houses/zillow:search-types search))))

(commands:define-command (set-highest-price price)
  "Sets the highest price a look asks Zillow for."
  (%change-search! (lambda (region lowest highest types) (%search-with! region lowest price types))))

;; 425k, $1.2m or 425000; nothing is no limit.
(define (%read-price question)
  (let* ([text (ask:line question)]
         [digits (list->string (remp (lambda (c) (memv c '(#\$ #\, #\space))) (string->list text)))]
         [n (string-length digits)]
         [unit (and (> n 0) (case (char-downcase (string-ref digits (- n 1))) [(#\k) 1000] [(#\m) 1000000] [else #f]))]
         [number (string->number (if unit (substring digits 0 (- n 1)) digits) 10)])
    (cond
      [(= n 0) #f]
      [(and number (real? number) (>= number 0)) (exact (round (* number (or unit 1))))]
      [else (errorf 'houses "~a is not a price" text)])))

(commands:define-command (ask-highest-price)
  "Asks for the highest price a look searches for."
  (let ([price (%read-price "Highest price, or nothing for no limit: ")])
    (%change-search! (lambda (region lowest highest types) (%search-with! region lowest price types)))))

(commands:define-command (ask-lowest-price)
  "Asks for the lowest price a look searches for."
  (let ([price (%read-price "Lowest price, or nothing for no limit: ")])
    (%change-search! (lambda (region lowest highest types) (%search-with! region price highest types)))))

(commands:define-command (ask-place)
  "Asks for the place a look searches, as Zillow's search box takes it."
  (let ([place (ask:line "Place: " (houses/zillow:search-region (houses/zillow:current-search)))])
    (unless (%blank? place)
      (%change-search! (lambda (region lowest highest types) (%search-with! place lowest highest types))))))

(commands:define-command (toggle-home-type type)
  "Adds a kind of home to what a look searches for, or takes it out."
  (%change-search!
    (lambda (region lowest highest types)
      (let ([types (if (member type types) (remove type types) (append types (list type)))])
        (if (null? types)
            (ask:message "A look searches for at least one kind of home")
            (%search-with! region lowest highest types))))))

(define (%type-text type label)
  (lambda ()
    (string-append (if (member type (houses/zillow:search-types (houses/zillow:current-search))) "✓ " "  ") label)))

(transient:define-menu search-menu "What a look asks Zillow for." (title "Search"))

(define (%price-entry key price)
  (transient:command key (if price (string-append "Up to " (houses/text:money price)) "No limit") set-highest-price price))


(commands:define-command (choose-search)
  "Changes the place, prices and kinds of home a look asks Zillow for."
  (transient:show! search-menu))

;;; The filter

(define (%field-name-of f) (houses/fields:field-name f))

;; The home at point and the column the keys are at, or the garage's.
(define (%cell)
  (let* ([view (or (%list-view) (error 'houses "No list of homes is shown"))]
         [home (or (houses/list:home-at view) (error 'houses "No home here"))]
         [name (or (houses/list:column)
                   (if (memq 'garage (houses/list:columns)) 'garage (car (houses/list:columns))))])
    (values view home (or (houses/list:field name) (error 'houses "No such column" name)))))

;; The value of HOME's cell as a term writes it.
(define (%term-value field home)
  (let ([v ((houses/fields:field-value field) home)])
    (cond
      [(symbol? v) (symbol->string v)]
      [(string? v) (houses/filter:quoted v)]
      [(and (>= v 10000) (= 0 (mod v 1000))) (format "~ak" (div v 1000))]
      [(integer? v) (number->string (exact v))]
      [else (number->string v)])))

;; : finds a text within a longer one, as condition:good does very good.
(define (%exactly field)
  (if (eq? (houses/fields:field-kind field) 'text) "=" ":"))

(define (%comparable? field) (memq (houses/fields:field-kind field) '(number money year percent)))

;; A term's value as the menu shows it.
(define (%shown-value field value)
  (let ([text (houses/filter:unquoted value)])
    (if (eq? (houses/fields:field-name field) 'status) (houses/text:status-words text) text)))

(define (%cell-value)
  (guard (c [(error? c) #f])
    (let-values ([(view home field) (%cell)])
      (let ([v (%term-value field home)])
        (and (not (string=? v "")) (%shown-value field v))))))

(define (%column-name)
  (guard (c [(error? c) ""])
    (let-values ([(view home field) (%cell)])
      (symbol->string (%field-name-of field)))))

(define (%column-label)
  (guard (c [(error? c) "Column"])
    (let-values ([(view home field) (%cell)])
      (houses/fields:field-label field))))

;; Puts WORD among the terms, in place of those of its column that
;; OPERATORS match.
(define (%put-term! word operators)
  (let* ([fields (houses/list:fields)]
         [field (houses/filter:column-of word fields)]
         [kept (remp (lambda (other)
                       (let-values ([(not? name operator value) (houses/filter:term-parts other)])
                         (and (eq? field (houses/filter:column-of other fields)) operator (member operator operators))))
                 (houses/list:terms))])
    (houses/list:set-filter!
      (fold-left (lambda (text term) (if (string=? text "") term (string-append text " " term))) ""
        (append kept (list word))))))

(define (%filter-cell! operator not?)
  (let-values ([(view home field) (%cell)])
    (let ([name (symbol->string (%field-name-of field))]
          [value (%term-value field home)])
      (when (string=? value "")
        (errorf 'houses "Nothing in this cell to filter by"))
      (%put-term! (string-append (if not? "!" "") name operator value)
        (cond [not? '()] [(member operator '(":" "=")) '(":" "=" "<" "<=" ">" ">=")]
              [(string=? operator "<=") '("<" "<=")] [else '(">" ">=")])))))

(define (%filter-value! not?)
  (let-values ([(view home field) (%cell)])
    (%filter-cell! (%exactly field) not?)))

(commands:define-command (filter-only)
  "Shows only homes with the value of the cell at point."
  (%filter-value! #f))

(commands:define-command (filter-not)
  "Leaves out homes with the value of the cell at point."
  (%filter-value! #t))

(commands:define-command (filter-at-most)
  "Shows homes whose value in the column at point is at most that of the cell."
  (%filter-cell! "<=" #f))

(commands:define-command (filter-at-least)
  "Shows homes whose value in the column at point is at least that of the cell."
  (%filter-cell! ">=" #f))

;; The other values of the column at point, each with how many homes of
;; those the other columns' terms keep have it.
(define (%other-values)
  (guard (c [(error? c) '()])
    (let-values ([(view home field) (%cell)])
      (let* ([fields (houses/list:fields)]
             [name (symbol->string (%field-name-of field))]
             [others (remp (lambda (term) (eq? field (houses/filter:column-of term fields))) (houses/list:terms))]
             [matches (houses/filter:matcher (fold-left (lambda (text term) (string-append text " " term)) "" others) fields)]
             [value (%term-value field home)])
        (let-values ([(start found) (houses/filter:completions (string-append name (%exactly field)) fields
                                      (houses/list:view-homes) matches)])
          (let ([others (remp (lambda (offer) (string-ci=? (car offer) value)) found)])
            (if (> (length others) 8) (list-head others 8) others)))))))

(define (%nth-value i)
  (let ([values (%other-values)])
    (and (< i (length values)) (list-ref values i))))

(commands:define-command (filter-other i)
  "Shows only homes with another value of the column at point."
  (let ([offer (%nth-value i)])
    (when offer
      (let-values ([(view home field) (%cell)])
        (%put-term! (string-append (symbol->string (%field-name-of field)) (%exactly field) (car offer))
          '(":" "=" "<" "<=" ">" ">="))))))

(commands:define-command (clear-column)
  "Takes the terms of the column at point out of the filter."
  (let-values ([(view home field) (%cell)])
    (houses/list:set-filter!
      (fold-left (lambda (text term) (if (string=? text "") term (string-append text " " term))) ""
        (remp (lambda (term) (eq? field (houses/filter:column-of term (houses/list:fields)))) (houses/list:terms))))))

(commands:define-command (clear-filter)
  "Clears the filter."
  (houses/list:set-filter! ""))

(commands:define-command (start-filter)
  "Takes text to filter the list of homes by."
  (houses/list:start-filter!))

(commands:define-command (finish-filter)
  "Keeps the filter typed and goes back to the homes."
  (houses/list:end-filter!))

(commands:define-command (cancel-filter)
  "Puts back the filter from before typing."
  (houses/list:cancel-filter!))

(commands:define-command (kill-filter)
  "Kills the filter from point to its end."
  (let* ([view (views:command-view 'houses:kill-filter)] [range (houses/list:filter-range (views:buffer view))])
    (when range
      (editing:kill-range! view (min (max (views:point view) (car range)) (cdr range)) (cdr range)))))

(transient:define-menu cell-menu "Ways to filter the homes by the cell at point." (title "Filter"))

(define (%shown-if predicate key text command . arguments)
  (transient:shown-if predicate (apply transient:command key text command arguments)))

(define (%text-if-value format-string)
  (lambda () (format format-string (or (%cell-value) ""))))


(define (%other-entry i)
  (%shown-if (lambda () (%nth-value i)) (number->string (+ i 1))
    (lambda ()
      (let ([offer (%nth-value i)])
        (if offer
            (let-values ([(view home field) (%cell)])
              (format "~a  (~a)" (%shown-value field (car offer)) (cdr offer)))
            "")))
    filter-other i))



(define (%show-cell-menu!)
  (let ([view (or (%list-view) (error 'houses "No list of homes is shown"))])
    (layout:select! view)
    (unless (houses/list:column)
      (houses/list:set-column! (if (memq 'garage (houses/list:columns)) 'garage (car (houses/list:columns)))))
    (transient:call-at view (houses/list:cell-position view (houses/list:column))
      (lambda () (transient:show! cell-menu)))))

(commands:define-command (filter-menu)
  "Opens a menu of ways to filter the homes by the cell at point."
  (%show-cell-menu!))

(commands:define-command (show-menu)
  "Lists what can be done with the homes."
  (transient:show! home-menu))

(transient:define-menu home-menu "What can be done with the homes." (title "Houses"))


;;; The mouse

(define (%clicked-view event)
  "Selects and returns the view clicked, or #f."
  ;; A click in the header line is in the layout's own view, at the part of the view below it.
  (let* ([posn (keys:event-start event)] [node (views:posn-node posn)] [clicked (views:posn-view posn)]
         [view (if (and node clicked (eq? (views:buffer clicked) layout:buffer)) (layout:part-view node) clicked)])
    (when view (layout:select! view))
    view))

(define (%part event) (views:posn-part (keys:event-start event)))

(define (%point-clicked! view event)
  (let ([point (views:posn-point (keys:event-start event))])
    (when point
      (views:set-point! view point)
      (cond [(houses/list:column-at point) => houses/list:set-column!]))
    point))

;; A narrow window shows no page beside the list, so a tap opens it.
(commands:define-command (row-clicked [event (keys:command-event)])
  "Goes to the home clicked."
  (let ([view (%clicked-view event)])
    (when (and view (%point-clicked! view event) (null? (%views-of (houses/page:buffer))) (%no-room? view))
      (views:with-view view (commands:run open-home)))))

(commands:define-command (row-double-clicked [event (keys:command-event)])
  "Opens on Zillow the home double-clicked."
  (let ([view (%clicked-view event)])
    (when (and view (%point-clicked! view event))
      (views:with-view view (commands:run browse-home)))))

(commands:define-command (cell-clicked [event (keys:command-event)])
  "Opens the filter's menu for the cell clicked with the right button."
  (let ([view (%clicked-view event)])
    (when (and view (%point-clicked! view event))
      (%show-cell-menu!))))

(commands:define-command (sort-clicked [event (keys:command-event)])
  "Sorts the homes by the column whose heading was clicked; again, the other way around."
  (when (and (%clicked-view event) (%part event))
    (%sort-by! (string->symbol (%part event)))))

(commands:define-command (view-clicked [event (keys:command-event)])
  "Shows the homes of the view clicked."
  (when (and (%clicked-view event) (%part event))
    (houses/list:show-view! (string->symbol (%part event)))))

(commands:define-command (term-clicked [event (keys:command-event)])
  "Edits the filter, at the end of the term clicked."
  (let ([view (%clicked-view event)] [part (%part event)])
    (when view
      (houses/list:start-filter!)
      (let ([i (and part (string->number part))])
        (when i
          (let* ([range (houses/list:filter-range (views:buffer view))]
                 [terms (houses/list:terms)]
                 [end (fold-left + i (map string-length (list-head terms (+ i 1))))])
            (views:set-point! view (min (cdr range) (+ (car range) end)))))))))

(commands:define-command (remove-term-clicked [event (keys:command-event)])
  "Takes the term whose cross was clicked out of the filter."
  (when (and (%clicked-view event) (%part event))
    (houses/list:remove-term! (string->number (%part event)))))

;; A button's command runs in the view the button stands over, which a
;; click in the header line has not selected.
(define-syntax define-button-command
  (syntax-rules ()
    [(_ name command)
     (commands:define-command (name [event (keys:command-event)])
       "Runs the command of a button, in the view it stands over."
       (let ([view (%clicked-view event)])
         (when view (views:with-view view (commands:run command)))))]))

(define-button-command look-clicked look)
(define-button-command filter-menu-clicked filter-menu)
(define-button-command columns-clicked choose-columns)
(define-button-command menu-clicked show-menu)
(define-button-command search-clicked choose-search)
(define-button-command back-clicked close-page)
(define-button-command keep-clicked keep)
(define-button-command reject-clicked reject)
(define-button-command note-clicked add-note)

(commands:define-command (houses)
  "Shows the homes for sale, with the page and a map of the home at point beside the list."
  (let* ([b (houses/list:open!)] [shown (%views-of b)])
    (if (pair? shown) (layout:select! (car shown)) (layout:switch-to-buffer b))
    (let ([view (layout:selected-view)])
      (%show-beside! view)
      (layout:select! view)
      ;; After the map is made, as selecting a home is what marks it there.
      (let ([home (or (houses/list:home-at view) (houses/list:at 0))])
        (when home (houses/list:select! (houses/store:home-zpid home) view))))))

(define (%close-views! b)
  (for-each
    (lambda (view)
      (layout:select! view)
      (commands:run layout:quit-view)
      (when (and (memq view (layout:views)) (eq? (views:buffer view) (houses/list:buffer)))
        (layout:select! view)
        (commands:run layout:delete-view)))
    (%views-of b)))

(commands:define-command (quit)
  "Closes the list of homes, its map and the page of a home."
  (%close-views! (houses/page:buffer))
  (%close-views! (buffers:find houses/list:map-name))
  (cond [(%list-view) => (lambda (view) (layout:select! view) (commands:run layout:quit-view))]))

(define (%bind-click! keymap command)
  (keys:bind! keymap "<mouse-1>" command)
  (keys:bind! keymap "<down-mouse-1>" keys:ignore)
  (keys:bind! keymap "<drag-mouse-1>" keys:ignore))

(transient:add! search-menu "Highest price"
  (%price-entry "1" 300000) (%price-entry "2" 350000) (%price-entry "3" 400000) (%price-entry "4" 425000)
  (%price-entry "5" 450000) (%price-entry "6" 500000) (%price-entry "7" 600000) (%price-entry "0" #f)
  (transient:command "o" "Another price…" ask-highest-price))
(transient:add! search-menu "Kinds of home"
  (transient:staying-command "h" (%type-text "singleFamily" "Houses") toggle-home-type "singleFamily")
  (transient:staying-command "t" (%type-text "townhome" "Townhomes") toggle-home-type "townhome")
  (transient:staying-command "c" (%type-text "condo" "Condos") toggle-home-type "condo")
  (transient:staying-command "m" (%type-text "multiFamily" "Multi-family") toggle-home-type "multiFamily")
  (transient:staying-command "u" (%type-text "manufactured" "Manufactured") toggle-home-type "manufactured"))
(transient:add! search-menu "Also"
  (transient:command "l" "Lowest price…" ask-lowest-price)
  (transient:command "p" "Place…" ask-place))
(transient:add! cell-menu %column-label
  (%shown-if %cell-value "=" (%text-if-value "Only ~a") filter-only)
  (%shown-if %cell-value "!" (%text-if-value "All but ~a") filter-not)
  (%shown-if (lambda () (and (%cell-value) (guard (c [(error? c) #f]) (let-values ([(v h f) (%cell)]) (%comparable? f)))))
    "<" (%text-if-value "At most ~a") filter-at-most)
  (%shown-if (lambda () (and (%cell-value) (guard (c [(error? c) #f]) (let-values ([(v h f) (%cell)]) (%comparable? f)))))
    ">" (%text-if-value "At least ~a") filter-at-least))
(transient:add! cell-menu "Instead"
  (%other-entry 0) (%other-entry 1) (%other-entry 2) (%other-entry 3) (%other-entry 4) (%other-entry 5) (%other-entry 6)
  (%other-entry 7))
(transient:add! cell-menu "Filter"
  (transient:command "k" (lambda () (format "Clear ~a" (%column-name))) clear-column)
  (transient:command "K" "Clear all" clear-filter)
  (transient:command "/" "Edit" start-filter))
(transient:add! home-menu "This home"
  (transient:command "k" "Keep" keep) (transient:command "x" "Reject" reject) (transient:command "u" "Undo" undo)
  (transient:command "b" "Open on Zillow" browse-home) (transient:command "e" "Note" add-note)
  (transient:command "a" "Answer a question" answer) (transient:command "RET" "Into the panel" open-home))
(transient:add! home-menu "The list"
  (transient:command "/" "Edit the filter" start-filter) (transient:command "f" "Filter by this cell" filter-menu)
  (transient:command "K" "Clear the filter" clear-filter) (transient:command "s" "Sort" sort-homes)
  (transient:command "c" "Columns" choose-columns) (transient:command "j" "New to rejected" change-view)
  (transient:command "+" "Add a question" add-question))
(transient:add! home-menu "The map"
  (transient:command "v" "Streets or photos from above" switch-ground)
  (transient:command "l" "A layer" toggle-layer))
(transient:add! home-menu "Looking"
  (transient:command "g" "Look for new homes" look) (transient:command "S" "What to search for" choose-search)
  (transient:command "G" "Download the county's file again" fetch-county) (transient:command "q" "Quit" quit))

(for-each
  (lambda (keymap)
    (for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
      (list (cons "g" look) (cons "G" fetch-county) (cons "k" keep) (cons "x" reject) (cons "u" undo)
        (cons "e" add-note) (cons "a" answer) (cons "+" add-question) (cons "b" browse-home)
        (cons "n" next-home) (cons "p" previous-home) (cons "?" show-menu) (cons "S" choose-search))))
  (list houses/list:keymap houses/page:keymap))

(for-each (lambda (binding) (keys:bind! houses/list:keymap (car binding) (cdr binding)))
  (list (cons "/" start-filter) (cons "f" filter-menu) (cons "K" clear-filter) (cons "s" sort-homes)
    (cons "c" choose-columns) (cons "j" change-view) (cons "v" switch-ground) (cons "l" toggle-layer) (cons "RET" open-home) (cons "q" quit) (cons "SPC" next-home)
    (cons "<down>" next-home) (cons "<up>" previous-home) (cons "<left>" column-left) (cons "<right>" column-right)))

(keys:bind! houses/page:keymap "q" close-page)

(for-each (lambda (key command) (keys:bind! houses/list:filter-keymap key command))
  '("<printing-char>" "SPC" "DEL" "RET" "TAB" "<home>" "<end>" "<left>" "<right>")
  (list editing:self-insert editing:self-insert editing:delete-backward-char finish-filter completion:complete-at-point
    editing:move-beginning-of-line editing:move-end-of-line editing:backward-char editing:forward-char))
;; modes:special gives editing:self-insert's keys to keys:undefined, in
;; whichever keymap binds them.
(keys:remap! houses/list:filter-keymap editing:self-insert editing:self-insert)
(for-each (lambda (pair) (keys:remap! houses/list:filter-keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit cancel-filter) (cons editing:next-line finish-filter)
    (cons editing:previous-line finish-filter) (cons editing:kill-line kill-filter)))

(%bind-click! houses/list:row-keymap row-clicked)
(keys:bind! houses/list:row-keymap "<double-mouse-1>" row-double-clicked)
(keys:bind! houses/list:row-keymap "<double-down-mouse-1>" keys:ignore)
(keys:bind! houses/list:row-keymap "<mouse-3>" cell-clicked)
(keys:bind! houses/list:row-keymap "<down-mouse-3>" keys:ignore)
(%bind-click! houses/list:heading-keymap sort-clicked)
(%bind-click! houses/list:tab-keymap view-clicked)
(%bind-click! houses/list:term-keymap term-clicked)
(%bind-click! houses/list:remove-term-keymap remove-term-clicked)
(for-each (lambda (button) (%bind-click! (car button) (cdr button)))
  (list (cons houses/list:look-keymap look-clicked) (cons houses/list:filter-menu-keymap filter-menu-clicked)
    (cons houses/list:columns-keymap columns-clicked) (cons houses/list:menu-keymap menu-clicked)
    (cons houses/list:search-keymap search-clicked) (cons houses/page:back-keymap back-clicked)
    (cons houses/page:keep-keymap keep-clicked) (cons houses/page:reject-keymap reject-clicked)
    (cons houses/page:note-keymap note-clicked)))

(hooks:add! houses/look:finished %finished)
(tables:set! commands:command-modes houses #t)
(for-each (lambda (command) (tables:set! commands:command-modes command (list houses/list:mode)))
  (list ask-highest-price ask-lowest-price ask-place filter-only filter-not filter-at-most filter-at-least clear-column))
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list row-clicked row-double-clicked cell-clicked sort-clicked view-clicked term-clicked remove-term-clicked
    look-clicked filter-menu-clicked columns-clicked menu-clicked search-clicked back-clicked keep-clicked reject-clicked
    note-clicked finish-filter cancel-filter kill-filter set-highest-price toggle-home-type filter-other))
