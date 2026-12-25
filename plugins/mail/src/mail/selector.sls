(library (mail selector)
  (export element-html element-name element-classes element-id
          root-element child-elements
          selectors selector-weight selector-state selector-key selector-holds?)
  (import (chezscheme) (html tree) (mail css) (mail elements))

  ;; SIBLINGS is a vector of the elements of one parent, this one at INDEX.
  ;; AS-NAMED gives the form by which its classes and ids are compared.
  (define-record-type element
    (sealed #t)
    (fields html name classes id parent siblings index as-named))

  ;; PARTS are pairs of a combinator, how it stands to the part before it,
  ;; and the tests of one element, the last part first. STATE is a
  ;; pseudo-class or pseudo-element for the browser to match, or #f.
  (define-record-type selector
    (sealed #t)
    (fields parts weight state key))

  (define-record-type simple
    (sealed #t)
    (fields weight key holds? state))

  (define (without-repeats strings)
    (let loop ([strings (list-sort string<? strings)] [found '()])
      (cond
        [(null? strings) found]
        [(and (pair? found) (string=? (car strings) (car found))) (loop (cdr strings) found)]
        [else (loop (cdr strings) (cons (car strings) found))])))

  (define (words s)
    (let loop ([chars (string->list s)] [word '()] [found '()])
      (define (ended) (if (null? word) found (cons (list->string (reverse word)) found)))
      (cond
        [(null? chars) (reverse (ended))]
        [(white? (car chars)) (loop (cdr chars) '() (ended))]
        [else (loop (cdr chars) (cons (car chars) word) found)])))

  (define (new-element html parent siblings index as-named)
    (let ([id (attribute html "id")])
      (make-element html (html-element-name html) (without-repeats (words (as-named (or (attribute html "class") "")))) (and id (as-named id))
        parent siblings index as-named)))

  (define (root-element html as-named)
    (let ([siblings (make-vector 1)])
      (vector-set! siblings 0 (new-element html #f siblings 0 as-named))
      (vector-ref siblings 0)))

  (define (child-elements parent)
    (let* ([found (filter html-element? (contents (element-html parent)))] [siblings (make-vector (length found))])
      (for-each (lambda (html i) (vector-set! siblings i (new-element html parent siblings i (element-as-named parent)))) found (iota (length found)))
      (vector->list siblings)))

  (define (sibling e by)
    (let ([i (fx+ (element-index e) by)]) (and (fx< -1 i (vector-length (element-siblings e))) (vector-ref (element-siblings e) i))))

  (define (alone-of-name? e by tried!)
    (let loop ([e2 (sibling e by)])
      (tried! 1)
      (or (not e2) (and (not (string=? (element-name e2) (element-name e))) (loop (sibling e2 by))))))

  (define class-weight 1000)
  (define id-weight 1000000)

  ;; HOLDS? is a procedure of an element and of TRIED!, which it calls
  ;; with what else than one step its answer took: an element can have
  ;; thousands of siblings, attributes and classes.
  (define (never e tried!) #f)

  (define (attribute-tried e name tried!)
    (tried! (fxquotient (length (html-element-attributes (element-html e))) 8))
    (let ([v (attribute (element-html e) name)])
      (when v (tried! (fxquotient (string-length v) 8)))
      v))

  (define (link? e tried!) (and (string=? (element-name e) "a") (attribute-tried e "href" tried!) #t))

  (define (class-simple name)
    (make-simple class-weight (cons 'class name)
      (lambda (e tried!) (tried! (fxquotient (length (element-classes e)) 8)) (and (member name (element-classes e)) #t))
      #f))

  (define (test holds?) (make-simple class-weight #f holds? #f))

  (define (state name weight) (make-simple weight #f (lambda (e tried!) #t) name))

  (define (attribute-simple items)
    (let* ([items (without-blanks items)] [named (and (pair? items) (ident-text (car items)))]
           [name (and named (string-downcase named))])
      (define (compared how value)
        (test
          (lambda (e tried!)
            (let ([v (attribute-tried e name tried!)]) (and v (how v value))))))
      (define (searched value)
        (test
          (lambda (e tried!)
            (let ([v (attribute-tried e name tried!)])
              (and v
                   (not (string=? value ""))
                   (begin (tried! (fxquotient (fx* (string-length v) (string-length value)) 64)) (holds-text? v value)))))))
      (define (text item) (and (token? item) (memq (token-kind item) '(ident string)) (token-text item)))
      (cond
        [(not name) #f]
        [(null? (cdr items)) (compared (lambda (v value) #t) #f)]
        [(and (delim? (cadr items) "=") (pair? (cddr items)) (text (caddr items))) => (lambda (value) (compared string=? value))]
        [(and (fx>= (length items) 4) (delim? (cadr items) "~" "^" "$" "*" "|") (delim? (caddr items) "=") (text (cadddr items)))
         => (lambda (value)
              (if (delim? (cadr items) "*")
                  (searched value)
                  (compared
                    (case (token-text (cadr items))
                      [("~") (lambda (v value) (and (member value (words v)) #t))]
                      [("^") (lambda (v value) (and (not (string=? value "")) (starts? v value)))]
                      [("$") (lambda (v value) (and (not (string=? value "")) (holds-at-end? v value)))]
                      [else (lambda (v value) (or (string=? v value) (starts? v (string-append value "-"))))])
                    value)))]
        [else #f])))

  (define (starts? s part)
    (let ([n (string-length part)]) (and (fx<= n (string-length s)) (string=? part (substring s 0 n)))))

  (define (holds-at-end? s part)
    (let ([n (string-length s)] [m (string-length part)]) (and (fx<= m n) (string=? part (substring s (fx- n m) n)))))

  (define (holds-text? s part)
    (let ([m (string-length part)] [first (string-ref part 0)])
      (let loop ([i 0])
        (and (fx<= (fx+ i m) (string-length s))
             (or (and (char=? first (string-ref s i)) (string=? part (substring s i (fx+ i m)))) (loop (fx+ i 1)))))))

  (define (ident-text item) (and (token? item) (eq? (token-kind item) 'ident) (token-text item)))

  ;; What a sender could learn of the reader by (a link once followed, a
  ;; box checked, where the keys go) never holds, and the rest of its
  ;; list still does. A name no browser knows, by which senders write
  ;; for one program alone, takes its whole rule with it.
  (define (pseudo-class name)
    (case name
      [("root") (test (lambda (e tried!) (not (element-parent e))))]
      [("link" "any-link" "-webkit-any-link") (test link?)]
      [("first-child") (test (lambda (e tried!) (not (sibling e -1))))]
      [("last-child") (test (lambda (e tried!) (not (sibling e 1))))]
      [("only-child") (test (lambda (e tried!) (not (or (sibling e -1) (sibling e 1)))))]
      [("first-of-type") (test (lambda (e tried!) (alone-of-name? e -1 tried!)))]
      [("last-of-type") (test (lambda (e tried!) (alone-of-name? e 1 tried!)))]
      [("hover") (state ":hover" class-weight)]
      [("before" "after") (state (string-append "::" name) 1)]
      [("visited" "active" "focus" "focus-visible" "focus-within" "target" "checked" "disabled" "enabled" "empty" "first-letter" "first-line")
       (test never)]
      [else #f]))

  (define (pseudo-element name)
    (case name
      [("before" "after") (state (string-append "::" name) 1)]
      [("first-letter" "first-line" "marker" "selection" "placeholder" "backdrop") (test never)]
      [else #f]))

  (define (pseudo-function name items as-named)
    (case name
      [("not")
       (let ([inside (map (lambda (part) (simples-of (trimmed-items part) as-named)) (split-at items ","))])
         (and (for-all pair? inside)
              (let ([weight (apply max (map weight-of inside))])
                (make-simple weight #f (lambda (e tried!) (not (exists (lambda (simples) (all-hold? simples e tried!)) inside))) #f))))]
      [("nth-child" "nth-last-child" "nth-of-type" "nth-last-of-type" "lang" "is" "where" "has") (test never)]
      [else #f]))

  (define (trimmed-items items)
    (define (drop items) (if (and (pair? items) (blank? (car items))) (drop (cdr items)) items))
    (reverse (drop (reverse (drop items)))))

  (define (weight-of simples) (fold-left (lambda (n simple) (fx+ n (simple-weight simple))) 0 simples))

  (define (all-hold? simples e tried!) (for-all (lambda (simple) (tried! 1) ((simple-holds? simple) e tried!)) simples))

  (define (simples-of items as-named)
    (let loop ([items items] [found '()])
      (define (take simple rest) (and simple (loop rest (cons simple found))))
      (cond
        [(null? items) (reverse found)]
        [(ident-text (car items))
         => (lambda (name)
              (let ([name (string-downcase name)])
                (and (null? found) (take (make-simple 1 (cons 'name name) (lambda (e tried!) (string=? name (element-name e))) #f) (cdr items)))))]
        [(delim? (car items) "*") (and (null? found) (take (make-simple 0 #f (lambda (e tried!) #t) #f) (cdr items)))]
        [(and (token? (car items)) (eq? (token-kind (car items)) 'hash))
         (let ([id (as-named (token-text (car items)))])
           (take (make-simple id-weight (cons 'id id) (lambda (e tried!) (equal? id (element-id e))) #f) (cdr items)))]
        [(and (group? (car items)) (eq? (group-kind (car items)) 'square)) (take (attribute-simple (group-items (car items))) (cdr items))]
        [(null? (cdr items)) #f]
        [(delim? (car items) ".") (take (let ([name (ident-text (cadr items))]) (and name (class-simple (as-named name)))) (cddr items))]
        [(not (delim? (car items) ":")) #f]
        [(delim? (cadr items) ":")
         (and (pair? (cddr items))
              (take (let ([name (ident-text (caddr items))]) (and name (pseudo-element (string-downcase name)))) (cdddr items)))]
        [(ident-text (cadr items)) => (lambda (name) (take (pseudo-class (string-downcase name)) (cddr items)))]
        [(and (group? (cadr items)) (eq? (group-kind (cadr items)) 'function))
         (take (pseudo-function (group-name (cadr items)) (group-items (cadr items)) as-named) (cddr items))]
        [else #f])))

  (define (combinator item)
    (cond [(delim? item ">") 'child] [(delim? item "+") 'next] [(delim? item "~") 'after] [else #f]))

  (define (selector-of items as-named)
    (let loop ([items items] [combined 'descendant] [part '()] [parts '()])
      (define (with-part) (if (null? part) parts (cons (cons combined (reverse part)) parts)))
      (cond
        [(null? items)
         (and (pair? part)
              (let* ([parts (map (lambda (p) (let ([simples (simples-of (cdr p) as-named)]) (and simples (cons (car p) simples)))) (with-part))])
                (and (for-all values parts) (whole-selector parts))))]
        [(blank? (car items))
         (if (null? part) (loop (cdr items) combined part parts) (loop (cdr items) 'descendant '() (with-part)))]
        [(combinator (car items))
         => (lambda (c)
              (let ([parts (with-part)]) (and (pair? parts) (loop (cdr items) c '() parts))))]
        [else (loop (cdr items) combined (cons (car items) part) parts)])))

  ;; The browser is given a state of the element a rule styles; of one
  ;; around it, it would have to be told by the sender's own names.
  (define (whole-selector parts)
    (let* ([last (cdar parts)] [states (filter simple-state last)]
           [states-before? (exists (lambda (p) (exists simple-state (cdr p))) (cdr parts))])
      (make-selector (if states-before? (list (list 'descendant (test never))) parts)
        (fold-left (lambda (n p) (fx+ n (weight-of (cdr p)))) 0 parts)
        (and (pair? states) (apply string-append (map simple-state states)))
        (or (exists (lambda (simple) (let ([key (simple-key simple)]) (and key (not (eq? (car key) 'name)) key))) last)
            (exists simple-key last)))))

  ;; A list of selectors, or #f for one that holds what no browser reads,
  ;; which takes its rule with it.
  (define (selectors items as-named)
    (let ([found (map (lambda (part) (selector-of (trimmed-items part) as-named)) (split-at items ","))])
      (and (for-all values found) found)))

  ;; TRIED! is called with the steps taken, as they are taken, and may
  ;; raise: a few selectors that each go up through many elements could
  ;; else take hours.
  (define (selector-holds? selector e tried!)
    (let holds? ([parts (selector-parts selector)] [e e])
      (and (all-hold? (cdar parts) e tried!)
           (or (null? (cdr parts))
               (let ([next (cdr parts)])
                 (define (any-from e step) (and e (or (holds? next e) (any-from (step e) step))))
                 (case (caar parts)
                   [(child) (and (element-parent e) (holds? next (element-parent e)))]
                   [(descendant) (any-from (element-parent e) element-parent)]
                   [(next) (let ([before (sibling e -1)]) (and before (holds? next before)))]
                   [else (any-from (sibling e -1) (lambda (e) (sibling e -1)))])))))))
