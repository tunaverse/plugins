#!tuna
(plugin (database arranging))
(import (buffers) (document) (views) (layout) (layout-float) (ask) (commands) (keys) (hooks) (options) (tables) (transient) (completion) (minibuffer) (saved)
        (isearch) (search) (kill-ring) (ui) (icons) (haml) (web)
        (faces) (only (sql completion) make-catalogue completions candidate-text candidate-kind candidate-note) (only (sql scanner) scan-tokens token-type token-start token-end token-word)
        (database shown) (database driver) (database catalogue) (database terms) (database rows) (database connections) (database session)
        (except (database pages) count-rows) (database table) (database grid) (database look) (database going))

(define %self (current-owner))

(define (%here who)
  (let ([g (database/grid:here who)])
    (unless (database/grid:relation g) (error who (format "The rows of ~a are not here yet" (database/table:name (database/grid:grid-table g)))))
    g))

(define (%row-here who)
  (let ([g (%here who)])
    (unless (database/grid:some-row? g) (error who (format "~a has no row here" (database/table:name (database/grid:grid-table g)))))
    g))

(define (%place g) (database/grid:point-cell g (views:current)))

;;; What is said of the rows

(define (count-text g)
  (let* ([t (database/grid:grid-table g)] [n (database/table:held-rows t)] [all? (database/table:all-read? t)] [counted (database/table:counted t)]
         [estimate (database/table:estimate t)])
    (cond
      [(pair? (database/table:terms t))
       (cond
         [(and all? (fx= n 0)) "no row matches"]
         [all? (string-append (plural n "row") (if (fx= n 1) " matches" " match"))]
         [counted (format "~a of ~a rows that match" (grouped n) (grouped counted))]
         [else (format "~a rows read, more match" (grouped n))])]
      [all? (plural n "row")]
      [counted (format "~a of ~a rows" (grouped n) (grouped counted))]
      [(and estimate (> estimate n)) (format "~a of about ~a rows" (grouped n) (rounded-text estimate))]
      [else (format "~a rows read, there are more" (grouped n))])))

;; Of thousands of marks it takes long to tell which are among the rows
;; read, and this is said at each draw.
(define %marks-texts (make-weak-eq-hashtable))
(define (%forget-marks-text! t what) (unless (eq? what 'about) (eq-hashtable-delete! %marks-texts t)))
(define (%note-marks! g) (%forget-marks-text! (database/grid:grid-table g) 'marked))

(define (marks-text g)
  (let* ([t (database/grid:grid-table g)] [n (hashtable-size (database/table:marks t))])
    (and (fx> n 0)
         (or (eq-hashtable-ref %marks-texts t #f)
             (let* ([away (length (remp (lambda (key) (database/table:row-index t key)) (vector->list (hashtable-keys (database/table:marks t)))))]
                    [text (string-append (grouped n) " marked" (if (fx= away 0) "" (format ", ~a not shown" (grouped away))))])
               (eq-hashtable-set! %marks-texts t text)
               text)))))

;;; Sorting

(define (%order-text order)
  (if (null? order)
      "In no order"
      (string-append "order by "
        (database/going:join-names (map (lambda (o) (string-append (car o) (if (cdr o) "" " desc"))) order)))))

(define (%rows-again! g doing place order terms)
  (let ([t (database/grid:grid-table g)])
    (database/going:needs-connection! t)
    (database/table:while-waiting t doing (lambda () (database/table:read! t place order terms)))))

(define (%next-order t name add?)
  (let* ([order (database/table:coming-order t)] [shown (database/table:coming-shown-order t)] [key? (null? order)]
         [had (cond [(not key?) order] [add? shown] [(and (pair? shown) (string=? name (caar shown))) (list (car shown))] [else '()])]
         [now (assoc name had)])
    (cond
      [(not now) (if add? (append had (list (cons name #t))) (list (cons name #t)))]
      [(not (cdr now)) (remq now had)]
      [add? (map (lambda (o) (if (eq? o now) (cons name #f) o)) had)]
      [else (list (cons name #f))])))

(define (%sort! who g index add?)
  (let* ([view (views:current)] [t (database/grid:grid-table g)] [order (%next-order t (field-name (relation-column (database/grid:relation g) index)) add?)])
    (database/going:needs-connection! t)
    (let-values ([(i k) (%place g)])
      (let ([left (database/going:place-of g view)] [first? (and (fx= i 0) (not (database/table:more-before? t)))])
        (%rows-again! g (if (null? order) "Sorting by the key" (string-append "Sorting" (substring (%order-text order) 5 (string-length (%order-text order))))) 'first order (database/table:coming-terms t))
        (database/grid:remember! g)
        (when (database/going:shows? view g)
          (database/going:note-sorting! g view left first?)
          (database/grid:go! g view 0 k)
          (ask:message
            (string-append (%order-text (database/table:shown-order t))
              (let ([back (database/going:step-back-text g)]) (if back (string-append ". M-, goes " (string (char-downcase (string-ref back 0))) (substring back 1 (string-length back))) "")))))))))

(commands:define-command (sort)
  "Sorts by the column at point, then the other way, then in the key's order again."
  (let ([g (%here 'database/arranging:sort)])
    (let-values ([(i k) (%place g)]) (%sort! 'database/arranging:sort g (database/grid:column-index g k) #f))))

(commands:define-command (sort-too)
  "Adds the column at point to those the rows are sorted by, turns it round, then takes it out."
  (let ([g (%here 'database/arranging:sort-too)])
    (let-values ([(i k) (%place g)]) (%sort! 'database/arranging:sort-too g (database/grid:column-index g k) #t))))

(define (%name-clicked)
  (let* ([posn (keys:event-start (keys:command-event))] [view (database/look:turn-to! posn)])
    (values view (database/grid:in view) (string->number (views:posn-part posn)))))

(define (%sort-clicked! add?)
  (let-values ([(view g k) (%name-clicked)])
    (views:with-view view
      (let-values ([(i old) (%place g)]) (database/grid:go! g view i k))
      (%sort! 'database/arranging:sort-clicked g (database/grid:column-index g k) add?))))

(commands:define-command (sort-clicked) "Sorts by the column whose name was clicked." (%sort-clicked! #f))
(commands:define-command (sort-clicked-too) "Adds the column whose name was clicked to those the rows are sorted by." (%sort-clicked! #t))

;;; Filtering

(define (terms g) (database/table:terms (database/grid:grid-table g)))

(define (%filter! g wanted)
  (let* ([view (views:current)] [t (database/grid:grid-table g)])
    (database/going:needs-connection! t)
    (let-values ([(i k) (%place g)])
      (let* ([key (and (database/grid:some-row? g) (database/table:row-key t i))]
             ;; Nobody chose the first row of a table as it opened; the first
             ;; that a filter found is what he looked for.
             [fewer? (for-all (lambda (term) (memq term (terms g))) wanted)]
             [top? (or (not key) (and (not fewer?) (fx= i 0) (not (database/table:more-before? t))))]
             [there? (%rows-again! g "Filtering" (if (and (not top?) (database/table:named-row? key)) (list key) 'first) (database/table:coming-order t) wanted)])
        (when (database/going:shows? view g)
          (database/grid:go! g view (or (and (not top?) there? (database/table:row-index t key)) 0) k)
          (views:place! view (views:point view) (views:edge center))
          (ask:message
            (if (null? wanted)
                "No filter"
                (let ([text (count-text g)])
                  (string-append (string (char-upcase (string-ref text 0))) (substring text 1 (string-length text))
                    (if (or top? there? (fx= 0 (database/table:count t))) "" ". The row point was on does not match"))))))))))

(define (%coming-terms g) (database/table:coming-terms (database/grid:grid-table g)))

(define (add-term! g term) (%filter! g (append (%coming-terms g) (list term))))

(define (%cell-value who)
  (let* ([g (%row-here who)] [t (database/grid:grid-table g)])
    (let-values ([(i k) (%place g)])
      (when (database/table:new-row t i) (error who "This row is not in the table yet"))
      (let ([index (database/grid:column-index g k)])
        (values g (field-name (database/grid:field g k)) (database/table:stored t i index) (database/table:stored-cut t i index))))))

(define (%against who same?)
  (let-values ([(g name v cut) (%cell-value who)])
    (cond
      [(not v) (add-term! g (make-term (if same? 'null 'not-null) name #f))]
      [(or cut (bytevector? v)) (error who "This value is too long to compare with; ~ looks for a part of it")]
      [else (add-term! g (make-term (if same? 'equal 'not-equal) name v))])))

(commands:define-command (filter-same) "Shows only the rows with the value at point in its column." (%against 'database/arranging:filter-same #t))
(commands:define-command (filter-other) "Leaves out the rows with the value at point in its column." (%against 'database/arranging:filter-other #f))

(define (%read-number text)
  (let* ([n (string-length text)] [digits (lambda (i) (let loop ([j i]) (if (and (fx< j n) (char<=? #\0 (string-ref text j) #\9)) (loop (fx+ j 1)) j)))]
         [start (if (and (fx> n 0) (memv (string-ref text 0) '(#\+ #\-))) 1 0)] [whole (digits start)]
         [point? (and (fx< whole n) (char=? #\. (string-ref text whole)))] [fraction (if point? (digits (fx+ whole 1)) whole)]
         [exponent? (and (fx< fraction n) (memv (string-ref text fraction) '(#\e #\E)) #t)]
         [power (if exponent? (let ([i (fx+ fraction 1)]) (if (and (fx< i n) (memv (string-ref text i) '(#\+ #\-))) (fx+ i 1) i)) fraction)] [end (if exponent? (digits power) fraction)])
    (and (fx= end n) (fx> (fx- fraction start (if point? 1 0)) 0) (or (not exponent?) (fx> end power))
         (let ([value (string->number (if point? (string-append (substring text 0 start) "0" (substring text start whole) "." (substring text (fx+ whole 1) fraction) "0" (substring text fraction n)) text))])
           (and value
                (if (and (exact? value) (<= (- (expt 2 63)) value (- (expt 2 63) 1))) value (inexact value)))))))

(define (%ask-term who operator words)
  (let* ([g (%here who)] [t (database/grid:grid-table g)])
    (let*-values ([(i k) (%place g)] [(name) (values (field-name (database/grid:field g k)))] [(kind) (values (database/grid:column-kind g k))])
      (let* ([v (and (database/grid:some-row? g) (database/grid:value g i k))] [cut (and v (database/grid:cut g i k))]
             [given (and v (not cut) (not (bytevector? v)) (let ([s (whole-text kind v)]) (and (fx< 0 (string-length s) 60) s)))]
             [answer (ask:line (format "Rows where ~a ~a~a: " name words (if given (format " (~a)" given) "")) given)])
        (when (and (eq? kind 'number) (eq? 'postgres (database/table:dialect t)) (not (eq? operator 'contains)) (not (%read-number answer))
                   (not (member (string-downcase answer) '("nan" "infinity" "-infinity"))))
          (error who (format "~a is not a ~a" (if (string=? answer "") "Nothing" answer) (field-short-type (database/grid:field g k)))))
        (add-term! g (if (eq? 'sqlite (database/table:dialect t)) (%sqlite-term operator name (database/grid:field g k) kind answer) (make-term operator name answer)))))))

;; SQLite finds no text equal to a number, nor any more than one, but
;; where a column's type has it turn the one into the other: a column
;; declared as text makes a number text, which "007" is not. One with no
;; type, as a view's count is, turns nothing, and may hold both.
(define (%sqlite-term operator name f kind answer)
  (let ([n (and (not (eq? operator 'contains)) (%read-number answer))])
    (cond
      [(and n (eq? kind 'number)) (make-term operator name n)]
      [(or (not n) (not (eq? 'none (field-bind-type f))) (%code? answer)) (make-term operator name answer)]
      [(eq? operator 'equal) (make-term 'one-of name (list n answer))]
      [else (make-term operator name n)])))

(define (%code? digits) (and (fx> (string-length digits) 1) (char=? #\0 (string-ref digits 0)) (char-numeric? (string-ref digits 1))))

(commands:define-command (filter-equal) "Shows the rows where the column at point is a value asked for." (%ask-term 'database/arranging:filter-equal 'equal "is"))
(commands:define-command (filter-less) "Shows the rows where the column at point is less than a value asked for." (%ask-term 'database/arranging:filter-less 'less "is less than"))
(commands:define-command (filter-more) "Shows the rows where the column at point is more than a value asked for." (%ask-term 'database/arranging:filter-more 'greater "is more than"))
(commands:define-command (filter-contains) "Shows the rows where the column at point contains a text asked for." (%ask-term 'database/arranging:filter-contains 'contains "contains"))

(define (%filter-null! who operator)
  (let ([g (%here who)]) (let-values ([(i k) (%place g)]) (add-term! g (make-term operator (field-name (database/grid:field g k)) #f)))))

(commands:define-command (filter-null) "Shows the rows where the column at point is NULL." (%filter-null! 'database/arranging:filter-null 'null))
(commands:define-command (filter-not-null) "Shows the rows where the column at point is not NULL." (%filter-null! 'database/arranging:filter-not-null 'not-null))

(commands:define-command (remove-column-terms)
  "Takes the terms on the column at point out of the filter."
  (let ([g (%here 'database/arranging:remove-column-terms)])
    (let*-values ([(i k) (%place g)] [(name) (values (field-name (database/grid:field g k)))])
      (%filter! g (remp (lambda (term) (equal? name (term-column term))) (%coming-terms g))))))

(commands:define-command (clear-filter)
  "Shows every row of the table again."
  (%filter! (%here 'database/arranging:clear-filter) '()))

(commands:define-command (remove-term-clicked)
  "Takes the term whose cross was clicked out of the filter."
  (let-values ([(view g n) (%name-clicked)])
    (views:with-view view
      (%filter! g (remq (list-ref (terms g) n) (%coming-terms g))))))

;;; A condition typed as SQL

(saved:define-saved condition-history '() (lambda (v) (and (list? v) (for-all string? v))))

(completion:define-category column-category "Columns of the table whose rows are filtered, and the values one may have.")

(define (%open-value text)
  (let loop ([i 0] [open #f])
    (cond
      [(fx= i (string-length text)) (and open (cons (fx+ open 1) (%word-before text open)))]
      [(char=? #\' (string-ref text i)) (loop (fx+ i 1) (if open #f i))]
      [else (loop (fx+ i 1) open)])))

(define (%name-letter? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))

(define (%word-before text end)
  (define (back pred i) (if (and (fx> i 0) (pred (string-ref text (fx- i 1)))) (back pred (fx- i 1)) i))
  (let skip ([i end])
    (let* ([to (back (lambda (c) (not (or (%name-letter? c) (char=? c #\')))) i)])
      (cond
        [(fx= to 0) #f]
        [(char=? #\' (string-ref text (fx- to 1)))
         (let ([open (back (lambda (c) (not (char=? c #\'))) (fx- to 1))]) (and (fx> open 0) (skip (fx- open 1))))]
        [else
         (let* ([from (back %name-letter? to)] [word (substring text from to)])
           (if (member (string-downcase word) '("in" "not" "like" "ilike")) (skip from) word))]))))

(define (%compared-choices dialect r text)
  (let ([n (string-length text)] [end (let loop ([i (string-length text)]) (if (and (fx> i 0) (char-whitespace? (string-ref text (fx- i 1)))) (loop (fx- i 1)) i))])
    (and (fx> end 0) (memv (string-ref text (fx- end 1)) '(#\= #\> #\())
         (let* ([name (%word-before text n)] [index (and name (relation-column-index r name))] [choices (and index (field-labels (relation-column r index)))])
           (and choices (map (lambda (v) (let ([v (string-append "'" v "'")]) (vector v v "value"))) choices))))))

(define (%catalogue-of g)
  (let* ([r (database/grid:relation g)] [columns (map (lambda (f) (list (field-name f) (field-short-type f))) (vector->list (relation-columns r)))])
    (make-catalogue (list (list (relation-schema r) (relation-name r) 'table columns)) '() '() '() (list (relation-schema r)))))

(define (%condition-completions g)
  (let* ([catalogue (%catalogue-of g)] [t (database/grid:grid-table g)] [r (database/grid:relation g)] [dialect (database/table:dialect t)]
         [before (format "select * from \"~a\" where " (relation-name r))] [n (string-length before)])
    (define (at text)
      (cond
        [(%open-value text)
         => (lambda (found)
              (let* ([index (and (cdr found) (relation-column-index r (cdr found)))] [f (and index (relation-column r index))])
                (values (car found) (if f (map (lambda (v) (vector (string-append v "'") (string-append v "'") "value")) (or (field-choices dialect f) '())) '()))))]
        [(%compared-choices dialect r text) => (lambda (found) (values (string-length text) found))]
        [else
         (let-values ([(start found) (completions catalogue (string-append before text) (fx+ n (string-length text)) dialect)])
           (values (fxmax 0 (fx- start n))
             (let-values ([(columns others) (partition (lambda (c) (eq? 'column (candidate-kind c))) found)])
               (append
                 (map (lambda (c) (let ([index (relation-column-index r (candidate-text c))]) (vector (candidate-text c) (candidate-text c) (if index (field-short-type (relation-column r index)) "column")))) columns)
                 (map (lambda (c) (vector (candidate-text c) (candidate-text c) (symbol->string (candidate-kind c)))) others)))))]))
    (completion:source
      ;; What a candidate stands for is all of the text with it, since a
      ;; text that ends in one is answered with what that one is.
      (candidates (lambda (kept) (let-values ([(start found) (at kept)]) (vector-map (lambda (c) (vector (vector-ref c 0) (string-append kept (vector-ref c 1)) (vector-ref c 2))) (list->vector found)))))
      (split (lambda (text) (let-values ([(start found) (at text)]) start)))
      (in-order)
      (category column-category))))

(define (%annotator session) (lambda (value details) (if details (list (cons 'shadow details)) '())))

(define %condition-prompt #f)

(define (%condition-spans view client start end)
  (let ([p %condition-prompt])
    (if (and p (eq? p (minibuffer:current-prompt)) (eq? view (minibuffer:prompt-view p)))
        (let* ([text (minibuffer:input p)] [from (minibuffer:input-start p)])
          (let loop ([tokens (scan-tokens text 'postgres)] [spans '()])
            (if (null? tokens)
                (reverse spans)
                (let* ([t (car tokens)]
                       [face (case (token-type t)
                               [(string) faces:string]
                               [(number) faces:number]
                               [(word) (and (member (token-word text t) %condition-words) faces:keyword)]
                               [else #f])])
                  (loop (cdr tokens) (if face (cons (list (fx+ from (token-start t)) (fx+ from (token-end t)) (list (cons 'face face))) spans) spans))))))
        '())))

(define %condition-words
  '("and" "or" "not" "in" "is" "null" "like" "ilike" "between" "exists" "select" "from" "where" "case" "when" "then" "else" "end" "true" "false" "any" "all" "distinct"))

(define (%ask-condition g text problem)
  (let ([task (current-task)] [ours #f])
    (dynamic-wind
      void
      (lambda ()
        (minibuffer:call-with-setup
          (lambda (p)
            (set! ours p)
            (set! %condition-prompt p)
            (minibuffer:set-input! p text)
            (when problem (minibuffer:message! p problem)))
          (lambda ()
            (options:with ([completion:read-preselect 'none])
              (completion:read-or-input (format "Rows of ~a where: " (database/table:name (database/grid:grid-table g))) (list (%condition-completions g)) condition-history)))))
      (lambda ()
        (unless (memq (task-state task) '(paused woken))
          (when (eq? %condition-prompt ours) (set! %condition-prompt #f)))))))

;; Terms whose text is as it was stay what they were, so that one the menu
;; made is still one of its column's.
(define (%edit-condition! g)
  (let* ([t (database/grid:grid-table g)] [had (terms g)] [text (if (null? had) "" (database/going:terms-text t had))])
    (database/going:needs-connection! t)
    (let ask ([typed text] [problem #f])
      (let ([answer (%ask-condition g typed problem)])
        (cond
          [(for-all char-whitespace? (string->list answer)) (%filter! g '())]
          [(string=? answer text) (void)]
          [else
           (let ([read (guard (c [(failure? c) c]) (%read-terms t had answer))])
             (if (failure? read) (ask answer (failure-message read)) (%filter! g read)))])))))

(define (%read-terms t had answer)
  (let ([had (map cons (append (database/going:term-texts t had) (map (lambda (term) (database/going:terms-text t (list term))) had)) (append had had))])
    (map (lambda (text)
           (cond [(assoc text had) => cdr] [else (database/table:read-condition-term t text)]))
         (or (conjuncts (database/table:dialect t) answer) (list answer)))))

(commands:define-command (edit-condition)
  "Asks for the condition the rows meet, as SQL, beginning with the one they meet now."
  (%edit-condition! (%here 'database/arranging:edit-condition)))

(commands:define-command (edit-condition-clicked)
  "Edits the condition whose term was clicked."
  (let-values ([(view g n) (%name-clicked)]) (views:with-view view (%edit-condition! g))))

;;; From isearch

(define (%note-search s cancelled?)
  (let ([g (database/grid:in (isearch:search-view s))])
    (when g (database/grid:set-searched! g (search:query-text (isearch:search-query s))))))

(define (%failure-note s)
  (let* ([g (database/grid:in (isearch:search-view s))] [t (and g (database/grid:grid-table g))])
    (and g (database/grid:relation g)
         (if (database/table:all-read? t)
             (format "Not in ~a" (database/table:name t))
             (format "Not in the ~a rows read. M-s f filters by it" (grouped (database/table:held-rows t)))))))

(commands:define-command (filter-by-search)
  "Shows only the rows with the text searched for last in any column."
  (let* ([g (%here 'database/arranging:filter-by-search)] [text (database/grid:searched g)])
    (when (or (not text) (string=? text "")) (error 'database/arranging:filter-by-search "Nothing was searched for here"))
    (%filter! g (append (remp (lambda (term) (eq? 'anywhere (term-operator term))) (%coming-terms g)) (list (make-term 'anywhere #f text))))))

(define (%set-options) (options:set-local! isearch:failure-note %failure-note))

;;; Columns

(define (%column-here who)
  (let ([g (%here who)]) (let-values ([(i k) (%place g)]) (values g k))))

(define (%change-width! who by)
  (let-values ([(g k) (%column-here who)]) (database/grid:set-width! g k (fx+ by (database/grid:column-width g k)))))

(commands:define-command (widen [n (commands:prefix-number)]) "Widens the column at point by 2N letters." (%change-width! 'database/arranging:widen (fx* 2 n)))
(commands:define-command (narrow [n (commands:prefix-number)]) "Narrows the column at point by 2N letters." (%change-width! 'database/arranging:narrow (fx* -2 n)))

(commands:define-command (fit-width)
  "Makes the column at point as wide as its name and the values read need."
  (let-values ([(g k) (%column-here 'database/arranging:fit-width)])
    (database/grid:set-width! g k (fxmin 60 (database/grid:content-width g (database/grid:column-index g k))))))

(commands:define-command (hide-column)
  "Hides the column at point."
  (let-values ([(g k) (%column-here 'database/arranging:hide-column)])
    (when (fx= 1 (database/grid:column-count g)) (error 'database/arranging:hide-column "The last column stays"))
    (let* ([name (field-name (database/grid:field g k))] [hidden (append (database/grid:hidden g) (list name))])
      (database/grid:hide! g hidden)
      (transient:move-to! (views:current) (%cell-position g (views:current)))
      (ask:message (format "~a is hidden, ~a in all" name (length hidden))))))

(commands:define-command (show-all-columns)
  "Shows every column again."
  (database/grid:hide! (%here 'database/arranging:show-all-columns) '()))

(commands:define-command (freeze-columns)
  "Keeps the columns up to the one at point in place while the others scroll, or, when they are those that stay, lets all of them scroll."
  (let-values ([(g k) (%column-here 'database/arranging:freeze-columns)])
    (let* ([n (fx+ k 1)] [n (if (fx= n (database/grid:frozen g)) 0 n)])
      (when (fx>= n (database/grid:column-count g)) (error 'database/arranging:freeze-columns "The last column has none after it to scroll"))
      (database/grid:freeze! g n)
      (ask:message (if (fx= n 0) "Every column scrolls" (format "The first ~a in place" (if (fx= n 1) "column stays" (format "~a columns stay" n))))))))

;;; A list whose rows are turned on and off, at a cell

(tables:define-table chooser-keymap "Keys while a list whose rows are turned on and off is open.")

;; rows is a vector of (name . note), on? and toggle! take a name, and
;; done is called when the user has chosen, unless he left the list.
(define-record-type %chooser (sealed #t) (fields view buffer title rows on? toggle! done label every end))

(define %chooser-now #f)

(define (%draw-chooser node view) (haml (:div.database-chooser (views:draw-children view node))))

(define (%draw-title node view) (haml (:div.database-chooser-title (document:node-attribute node 'text))))

(define (%draw-chooser-foot node view)
  (let ([c %chooser-now])
    (if (not c)
        '()
        (haml (:div.database-edit-help
                (:span (:kbd.database-key "SPC") " turns one on or off")
                (when (%chooser-every c) (database/look:button turn-all-on "All" "a" "Turn every one on"))
                (database/look:button finish-choosing (%chooser-label c) "RET" (%chooser-label c)))))))

(buffers:define-kind %chooser-page (content nodes) (draw %draw-chooser))
(buffers:define-kind %choice-title (content atom) (stops none) (draw %draw-title))
(buffers:define-kind %choice-foot (content atom) (stops none) (draw %draw-chooser-foot))

(define (%chooser-list b)
  (let ([doc (buffers:document b)]) (document:token doc 2)))

(define (%draw-choice c i)
  (let* ([row (vector-ref (%chooser-rows c) i)] [on? ((%chooser-on? c) (car row))])
    (haml (:span.database-choice-row ([aria-selected (if on? "true" "false")])
            (:span.database-chooser-check (when on? (icons:icon 'check "on"))) (:span (car row)) (:span.database-muted (cdr row))))))

(define (%choose! view position title rows at on? toggle! label every done)
  (%close-chooser! #f)
  (let* ([b (buffers:make (buffers:free-name " *choose*") (%chooser-page '() (%choice-title (list (cons 'text title))) (ui:list '()) (%choice-foot '())))])
    (buffers:with-buffer b (options:set-local! views:cursor-visible #f))
    (let* ([client (web:current-client)] [popup #f] [c #f])
      (set! popup (layout-float:show-at! view position b 'content 'content))
      (set! c (make-%chooser popup b title rows on? toggle! done label every
                (keys:push-keymap! client chooser-keymap (lambda (found command) (or (eq? found chooser-keymap) (memq command (list database/look:press ui:choose-row keys:ignore)))) (lambda () (%end-chooser! c)))))
      (set! %chooser-now c)
      (ui:set-rows! b (%chooser-list b) (vector-length rows) (lambda (i) (%draw-choice c i)) (lambda (i) (%toggle-row! c i)))
      (ui:select-row! (%chooser-list b) popup at))))

(define (%end-chooser! c)
  (when (and c (eq? c %chooser-now))
    (set! %chooser-now #f)
    (when (buffers:live? (%chooser-buffer c))
      (layout-float:close! (%chooser-view c))
      (buffers:kill! (%chooser-buffer c)))))

(define (%close-chooser! done?)
  (let ([c %chooser-now])
    (when c
      ((%chooser-end c))
      (when done? ((%chooser-done c))))))

(define (%toggle-row! c i) ((%chooser-toggle! c) (car (vector-ref (%chooser-rows c) i))))

(define (%move-choice! n)
  (let ([c %chooser-now])
    (when c
      (let ([list (%chooser-list (%chooser-buffer c))])
        (ui:select-row! list (%chooser-view c) (fxmax 0 (fx+ n (or (ui:selected-row list (%chooser-view c)) 0))))))))

(commands:define-command (next-choice) "Selects the next row of the list." (%move-choice! 1))
(commands:define-command (previous-choice) "Selects the row before in the list." (%move-choice! -1))
(commands:define-command (toggle-choice)
  "Turns the selected row on or off and selects the next."
  (let ([c %chooser-now])
    (when c
      (let ([i (ui:selected-row (%chooser-list (%chooser-buffer c)) (%chooser-view c))])
        (when i (%toggle-row! c i) (%move-choice! 1))))))
(commands:define-command (turn-all-on) "Turns every row of the list on." (let ([c %chooser-now]) (when (and c (%chooser-every c)) ((%chooser-every c)))))
(commands:define-command (finish-choosing) "Takes what is chosen in the list." (%close-chooser! #t))
(commands:define-command (leave-choosing) "Leaves the list." (%close-chooser! #f))

(define (%cell-position g view) (let-values ([(i k) (database/grid:point-cell g view)]) (if (database/grid:some-row? g) (car (database/grid:cell-range g i k)) 0)))

(commands:define-command (choose-columns)
  "Lists every column, to be shown or hidden."
  (let-values ([(g k) (%column-here 'database/arranging:choose-columns)])
    (let ([view (views:current)] [fields (relation-columns (database/grid:relation g))])
      (define (hidden? name) (and (member name (database/grid:hidden g)) #t))
      (%choose! view (%cell-position g view) (string-append "Columns of " (database/table:name (database/grid:grid-table g)))
        (vector-map (lambda (f) (cons (field-name f) (field-short-type f))) fields) (database/grid:column-index g k)
        (lambda (name) (not (hidden? name)))
        (lambda (name)
          (cond
            [(hidden? name) (database/grid:hide! g (remove name (database/grid:hidden g)))]
            [(fx> (database/grid:column-count g) 1) (database/grid:hide! g (append (database/grid:hidden g) (list name)))]))
        "Done" (lambda () (database/grid:hide! g '())) void))))

(commands:define-command (filter-one-of)
  "Shows the rows where the column at point is one of those chosen from its values."
  (let-values ([(g k) (%column-here 'database/arranging:filter-one-of)])
    (let* ([view (views:current)] [f (database/grid:field g k)] [t (database/grid:grid-table g)] [choices (field-choices (database/table:dialect t) f)]
           [here (let-values ([(i k) (%place g)]) (and (database/grid:some-row? g) (whole-text (database/grid:column-kind g k) (database/grid:value g i k))))]
           [chosen (if (and here (member here choices)) (list here) '())])
      (unless choices (error 'database/arranging:filter-one-of (format "~a has no list of values" (field-name f))))
      (%choose! view (%cell-position g view) (format "Rows where ~a is one of" (field-name f))
        (list->vector (map (lambda (c) (cons c "")) choices)) (let loop ([c choices] [i 0]) (cond [(null? c) 0] [(equal? here (car c)) i] [else (loop (cdr c) (fx+ i 1))]))
        (lambda (name) (and (member name chosen) #t))
        (lambda (name) (set! chosen (if (member name chosen) (remove name chosen) (append chosen (list name)))))
        "Show them" #f
        (lambda ()
          (unless (null? chosen)
            (views:with-view view
              (add-term! g
                (if (null? (cdr chosen))
                    (make-term 'equal (field-name f) (car chosen))
                    (make-term 'one-of (field-name f) (filter (lambda (c) (member c chosen)) choices)))))))))))

;;; Going to a column

(commands:define-command (go-to-column)
  "Goes to a column read by its name, showing it when it is hidden."
  (let* ([g (%here 'database/arranging:go-to-column)] [view (views:current)] [t (database/grid:grid-table g)] [fields (vector->list (relation-columns (database/grid:relation g)))])
    (let ([index (completion:read "Column: "
                   (list (completion:source
                           (candidates
                             (list->vector
                               (map (lambda (f index)
                                      (let ([key (database/table:foreign-key-of t index)])
                                        (vector (field-name f) index
                                          (string-append (field-short-type f)
                                            (cond [(member (field-name f) (database/grid:hidden g)) "  hidden, will be shown"] [(database/table:key-column? t index) "  primary key"]
                                                  [key (string-append "  references " (foreign-key-other-table key))] [else ""])))))
                                    fields (iota (length fields)))))
                           (category column-category) (in-order)))
                   #f)])
      (database/going:go-to-column! g view index))))

;;; Counting and reading on

(commands:define-command (count-every-row)
  "Counts the rows of the table, or those that match the filter."
  (let* ([g (%here 'database/arranging:count-every-row)] [t (database/grid:grid-table g)] [start (current-time 'time-utc)])
    (database/going:needs-connection! t)
    (let ([n (database/table:while-waiting t "Counting" (lambda () (database/table:count! t)))])
      (ask:message (format "~a~a, counted in ~a" (plural n "row") (if (null? (terms g)) "" (if (= n 1) " matches" " match")) (database/look:milliseconds-text (database/look:seconds-since start)))))))

(commands:define-command (read-on)
  "Reads more rows, past the limit where reading stops by itself."
  (let* ([g (%here 'database/arranging:read-on)] [t (database/grid:grid-table g)])
    (database/going:needs-connection! t)
    (when (database/table:all-read? t) (error 'database/arranging:read-on "Every row is read"))
    (when (database/table:full? t) (database/table:allow-more! t))
    (database/table:read-more! t (if (database/table:more-after? t) 'below 'above))))

(commands:define-command (refresh)
  "Reads the rows again, or connects again when the connection is lost."
  (let* ([g (database/grid:here 'database/arranging:refresh)] [view (views:current)] [t (database/grid:grid-table g)] [start (current-time 'time-utc)]
         [c (database/table:connection t)] [lost? (and c (or (not (memq c (database/connections:all))) (database/look:lost-session c)) #t)])
    (when (and lost? (memq c (database/connections:all))) (database/connections:reopen! c))
    (if (not (database/table:held t))
        (database/table:read! t 'first (database/grid:remembered-order t) '())
        (let-values ([(i k) (%place g)])
          (let* ([key (and (database/grid:some-row? g) (database/table:row-key t i))] [top? (and (fx= i 0) (not (database/table:more-before? t)))])
            (database/table:while-waiting t (if lost? "Connecting again" "Reading again")
              (lambda () (database/table:read! t (if (and key (not top?) (database/table:named-row? key)) (list key) 'first) (database/table:coming-order t) (%coming-terms g))))
            (when (database/going:shows? view g)
              (database/grid:go! g view (or (and key (database/table:row-index t key)) (if (database/table:named-row? (or key '())) 0 i)) k)))))
    (if lost? (database/table:note-again! t) (database/table:forget-again! t))
    (when (database/going:shows? view g) (ask:message (format "~a ~a, ~a" (if lost? "Connected again and read" "Refreshed") (database/table:name t) (database/look:milliseconds-text (database/look:seconds-since start)))))))

(commands:define-command (stop)
  "Stops what is waited for: a sort, a filter, a count or the first rows."
  (unless (database/table:stop! (database/grid:grid-table (database/grid:here 'database/arranging:stop))) (error 'database/arranging:stop "Nothing is being read"))
  (ask:message "Stopped"))

;;; Marks

(define (%marks g) (database/table:marks (database/grid:grid-table g)))
(define (%key g i) (database/table:row-key (database/grid:grid-table g) i))

(define (%rows-meant g)
  (let ([r (database/grid:rectangle g (views:current))])
    (if r (map (lambda (n) (fx+ n (vector-ref r 0))) (iota (fx+ 1 (fx- (vector-ref r 1) (vector-ref r 0))))) (let-values ([(i k) (%place g)]) (list i)))))

(define (%mark-rows! who on?)
  (let* ([g (%row-here who)] [rows (%rows-meant g)] [view (views:current)])
    (for-each (lambda (i) (if on? (hashtable-set! (%marks g) (%key g i) #t) (hashtable-delete! (%marks g) (%key g i)))) rows)
    (%note-marks! g)
    (if (null? (cdr rows))
        (let-values ([(i k) (%place g)]) (database/grid:go! g view (fx+ i 1) k))
        (views:set-mark! view #f))))

(commands:define-command (mark) "Marks the row at point, or those of the region, and goes to the next." (%mark-rows! 'database/arranging:mark #t))
(commands:define-command (unmark) "Takes the mark off the row at point, or those of the region, and goes to the next." (%mark-rows! 'database/arranging:unmark #f))

(commands:define-command (unmark-all)
  "Takes every mark off."
  (let* ([g (%here 'database/arranging:unmark-all)] [n (hashtable-size (%marks g))])
    (hashtable-clear! (%marks g))
    (%note-marks! g)
    (ask:message (if (fx= n 0) "No row is marked" (string-append (plural n "row") " unmarked")))))

(commands:define-command (mark-others)
  "Marks the rows here that are not marked, and takes the mark off the others."
  (let ([g (%here 'database/arranging:mark-others)])
    (for-each
      (lambda (i) (let ([key (%key g i)]) (if (hashtable-contains? (%marks g) key) (hashtable-delete! (%marks g) key) (hashtable-set! (%marks g) key #t))))
      (iota (database/grid:rows g)))
    (%note-marks! g)))

(commands:define-command (mark-clicked [event (keys:command-event)])
  "Marks the row clicked before, or takes its mark off."
  (let* ([posn (keys:event-start event)] [g (database/grid:in (views:posn-view posn))])
    (when (and g (database/grid:some-row? g) (views:posn-point posn))
      (let*-values ([(i k) (database/grid:cell-at g (views:posn-point posn))] [(key) (values (%key g i))])
        (if (hashtable-contains? (%marks g) key) (hashtable-delete! (%marks g) key) (hashtable-set! (%marks g) key #t))
        (%note-marks! g)))))

;;; Copying

(define (%taken g)
  (let* ([t (database/grid:grid-table g)] [r (database/grid:rectangle g (views:current))] [marks (%marks g)] [every (iota (database/grid:column-count g))])
    (cond
      [(fx> (hashtable-size marks) 0)
       (let ([rows (list-sort fx< (filter values (map (lambda (key) (database/table:row-index t key)) (vector->list (hashtable-keys marks)))))])
         (values rows every (fx- (hashtable-size marks) (length rows))))]
      [r (values (%rows-meant g) (filter (lambda (k) (fx<= (vector-ref r 2) k (vector-ref r 3))) every) 0)]
      [else (let-values ([(i k) (%place g)]) (values (list i) (list k) 0))])))

(define (copy-text)
  (let ([g (database/grid:in (views:current))])
    (if (or (not g) (not (database/grid:some-row? g)))
        "Copy the cell"
        (let-values ([(rows ks left) (%taken g)])
          (cond
            [(fx> (hashtable-size (%marks g)) 0) (string-append "Copy " (plural (length rows) "marked row"))]
            [(and (null? (cdr rows)) (null? (cdr ks))) "Copy the cell"]
            [else (format "Copy ~a × ~a cells" (length rows) (length ks))])))))

;; A value that was cut is read whole first: never is a part copied as if
;; it were all.
(define (%whole-rows t rows indexes)
  (define (cut? i) (exists (lambda (index) (database/table:cut t i index)) indexes))
  (define (shown i) (map (lambda (index) (database/table:value t i index)) indexes))
  (if (not (exists cut? rows))
      (map shown rows)
      (let ([places (map (lambda (i)
                           (and (cut? i)
                                (let-values ([(page row) (database/table:held-place t i)])
                                  (vector page row (map (lambda (index) (and (database/table:cut t i index) (field-name (relation-column (database/table:relation t) index)))) indexes)))))
                      rows)])
        (database/going:needs-connection! t)
        (let ([whole (database/session:call (database/connections:lookups (database/table:connection t)) #f
                       (lambda (link tell)
                         (map (lambda (place)
                                (and place
                                     (map (lambda (name) (and name (car (whole-values link (vector-ref place 0) (vector-ref place 1) (list name))))) (vector-ref place 2))))
                           places)))])
          (map (lambda (i read)
                 (if read
                     (map (lambda (v r index) (if (database/table:cut t i index) r v)) (shown i) read indexes)
                     (shown i)))
            rows whole)))))

(commands:define-command (copy)
  "Copies the cell at point, the region's cells or the marked rows, whole, as text with tabs between the values."
  (let* ([g (%row-here 'database/arranging:copy)] [view (views:current)] [t (database/grid:grid-table g)])
    (let-values ([(rows ks left) (%taken g)])
      (when (null? rows) (error 'database/arranging:copy (string-append (plural left "marked row") " not read, so nothing was copied")))
      (let* ([values-taken (%whole-rows t rows (map (lambda (k) (database/grid:column-index g k)) ks))]
             [text (copied-text values-taken (map (lambda (k) (database/grid:column-kind g k)) ks))] [one? (and (null? (cdr rows)) (null? (cdr ks)))] [v (caar values-taken)])
        (kill-ring:push! (list text))
        (views:set-mark! view #f)
        (ask:message
          (cond
            [(not one?)
             (string-append "Copied " (plural (length rows) "row") " of " (plural (length ks) "column")
               (if (fx= left 0) "" (format ". ~a not read ~a left" (plural left "marked row") (if (fx= left 1) "was" "were"))))]
            [(not v) "Copied NULL"]
            [(bytevector? v) (string-append "Copied as hexadecimal, " (size-text (bytevector-length v)))]
            [(string=? text "") "Copied an empty string"]
            [(database/table:cut t (car rows) (database/grid:column-index g (car ks))) (string-append "Read and copied the whole value, " (size-text (bytevector-length (string->utf8 text))))]
            [else (string-append "Copied " (let ([line (cell-text #f text #f)]) (if (fx> (string-length line) 80) (string-append (substring line 0 80) "…") line)))]))))))

;;; Menus

(define (%field-here)
  (let ([g (database/grid:in (views:current))])
    (if (and g (database/grid:relation g))
        (let-values ([(i k) (%place g)]) (values g i (database/grid:field g k) (database/grid:column-kind g k)))
        (values #f #f #f #f))))

(define (%value-shown)
  (let-values ([(g i f kind) (%field-here)])
    (and g (database/grid:some-row? g)
         (let-values ([(row k) (%place g)])
           (let* ([v (database/grid:value g i k)] [cut (database/grid:cut g i k)])
             (cond [(not v) "NULL"] [(or cut (bytevector? v)) #f] [(equal? v "") "an empty string"]
                   [else (let ([s (cell-text kind v #f)]) (if (fx> (string-length s) 24) (string-append (substring s 0 24) "…") s))]))))))

(transient:define-menu filter-menu "Ways to filter a table's rows, by the column at point." (title "Filter"))
(transient:define-menu columns-menu "What can be done with a table's columns." (title "Columns"))

(define (%column-heading) (let-values ([(g i f kind) (%field-here)]) (if f (field-name f) "")))
(define (%choices?) (let-values ([(g i f kind) (%field-here)]) (and g (field-choices (database/table:dialect (database/grid:grid-table g)) f) #t)))
(define (%nullable?) (let-values ([(g i f kind) (%field-here)]) (and f (field-nullable? f))))
(define (%filtered?) (let ([g (database/grid:in (views:current))]) (and g (pair? (terms g)))))
(define (%column-filtered?)
  (let-values ([(g i f kind) (%field-here)]) (and g (exists (lambda (term) (equal? (field-name f) (term-column term))) (terms g)))))

(define (%shown-if predicate key text command) (transient:shown-if predicate (transient:command key text command)))

(define (%equal-text) (if (%choices?) "Is one of…" "Equal to…"))
(commands:define-command (filter-by-value)
  "Shows the rows where the column at point is a value asked for, or one of several where the column has a list of them."
  (commands:run (if (%choices?) filter-one-of filter-equal)))

(define (%not-choices?) (not (%choices?)))

(define (%freeze-text)
  (let ([g (database/grid:in (views:current))])
    (if (and g (database/grid:relation g) (let-values ([(i k) (%place g)]) (fx= (fx+ k 1) (database/grid:frozen g)))) "Let every column scroll" "Freeze up to here")))
(define (%some-hidden?) (let ([g (database/grid:in (views:current))]) (and g (pair? (database/grid:hidden g)))))

(define (%show-at-cell! who menu)
  (let* ([g (%here who)] [view (views:current)])
    (transient:call-at view (%cell-position g view) (lambda () (transient:show! menu)))))

(define (%rows-in-view g view)
  (let* ([edges (views:edges view (web:current-client))] [row (lambda (p) (let-values ([(i k) (database/grid:cell-at g p)]) i))])
    (and (database/grid:some-row? g) (views:edges-last edges) (cons (row (views:edges-first edges)) (row (views:edges-last edges))))))

(commands:define-command (show-filter-menu) "Shows the ways to filter the rows, at the cell." (%show-at-cell! 'database/arranging:show-filter-menu filter-menu))
(commands:define-command (show-columns-menu) "Shows what can be done with the columns, at the cell." (%show-at-cell! 'database/arranging:show-columns-menu columns-menu))

(commands:define-command (columns-menu-clicked)
  "Shows what can be done with the column whose name was clicked."
  (let-values ([(view g k) (%name-clicked)])
    (views:with-view view
      (let-values ([(i old) (%place g)] [(shown) (values (%rows-in-view g view))])
        (database/grid:go! g view (if (and shown (not (fx<= (car shown) i (cdr shown)))) (car shown) i) k)
        (transient:call-at view (if shown (car (database/grid:cell-range g (car shown) k)) (%cell-position g view)) (lambda () (transient:show! columns-menu)))))))

(transient:add! filter-menu "This value"
  (%shown-if %value-shown "=" (lambda () (string-append "Only " (or (%value-shown) ""))) filter-same)
  (%shown-if %value-shown "!" (lambda () (string-append "All but " (or (%value-shown) ""))) filter-other))
(transient:add! filter-menu %column-heading
  (transient:command "e" %equal-text filter-by-value)
  (%shown-if %not-choices? "<" "Less than…" filter-less)
  (%shown-if %not-choices? ">" "More than…" filter-more)
  (%shown-if %not-choices? "~" "Contains…" filter-contains)
  (%shown-if %nullable? "n" "Is NULL" filter-null)
  (%shown-if %nullable? "N" "Is not NULL" filter-not-null))
(transient:add! filter-menu "Condition"
  (transient:command "/" "Edit as SQL" edit-condition)
  (%shown-if %column-filtered? "k" (lambda () (format "Remove ~a’s terms" (%column-heading))) remove-column-terms)
  (%shown-if %filtered? "K" "Clear" clear-filter))

(transient:add! columns-menu %column-heading
  (transient:staying-command "h" "Hide" hide-column)
  (transient:staying-command "{" "Narrower" narrow)
  (transient:staying-command "}" "Wider" widen)
  (transient:staying-command "=" "Fit the width" fit-width)
  (transient:command "f" %freeze-text freeze-columns))
(transient:add! columns-menu "All"
  (transient:command "o" "Show or hide…" choose-columns)
  (%shown-if %some-hidden? "a" "Show all" show-all-columns))

(tables:set! completion:annotators column-category %annotator)
(tables:set! views:span-sources %condition-spans 0)
(hooks:add! database/table:changed %forget-marks-text!)
(hooks:add! isearch:ended %note-search)
(hooks:add! database/grid:mode-hook %set-options)
(for-each (lambda (b) (keys:bind! chooser-keymap (car b) (cdr b)))
  (list (cons "n" next-choice) (cons "C-n" next-choice) (cons "<down>" next-choice) (cons "p" previous-choice) (cons "C-p" previous-choice) (cons "<up>" previous-choice)
        (cons "SPC" toggle-choice) (cons "a" turn-all-on) (cons "RET" finish-choosing) (cons "q" leave-choosing) (cons "C-g" leave-choosing) (cons "ESC" leave-choosing)))
(for-each (lambda (key) (keys:bind! database/grid:head-keymap key sort-clicked)) '("<mouse-1>" "<double-mouse-1>" "<triple-mouse-1>"))
(for-each (lambda (key) (keys:bind! database/grid:head-keymap key sort-clicked-too)) '("S-<mouse-1>" "S-<double-mouse-1>"))
(keys:bind! database/grid:head-keymap "<mouse-3>" columns-menu-clicked)
(keys:bind! database/grid:mark-keymap "<mouse-1>" mark-clicked)
(keys:bind! database/grid:mark-keymap "<double-mouse-1>" mark-clicked)
