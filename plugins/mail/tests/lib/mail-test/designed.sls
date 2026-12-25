#!tuna
(plugin (mail-test designed))
(import (mail html) (mail design))

(define make-spending make-design-spending)

(define (design html . options) (apply design-within (make-spending) html options))

(define (design-within spending html . options)
  (html->design html "m" (if (pair? options) (car options) 700)
    (if (and (pair? options) (pair? (cdr options))) (cadr options) (lambda (address) #f)) link-address 20000 spending))

(define (refusal thunk) (guard (c [(too-much-condition? c) (condition-message c)]) (thunk) 'drawn))

(define (attribute d name)
  (let ([a (assq name (if (vector? d) (vector-ref d 1) (cadr d)))]) (and a (cdr a))))

(define (written d name) (let ([a (assoc name (or (attribute d 'attributes) '()))]) (and a (cdr a))))

(define (inside d) (if (vector? d) '() (cddr d)))

(define (elements d)
  (cond [(string? d) '()] [else (cons d (apply append (map elements (inside d))))]))

(define (tagged page tag) (filter (lambda (d) (equal? tag (attribute d 'tag))) (elements page)))

(define (text-of d) (cond [(not d) ""] [(string? d) d] [(vector? d) (or (attribute d 'alt) "")] [else (apply string-append (map text-of (inside d)))]))

;; An element as its tag, or its kind where it has none, and what it holds.
(define (shape d)
  (cond
    [(string? d) d]
    [(vector? d) (list (vector-ref d 0))]
    [else (cons (string->symbol (or (attribute d 'tag) "page")) (%joined (map shape (inside d))))]))

(define (%joined items)
  (fold-right
    (lambda (item rest) (if (and (string? item) (pair? rest) (string? (car rest))) (cons (string-append item (car rest)) (cdr rest)) (cons item rest)))
    '() items))

(define (body page) (cdr (cadr (cadr (shape page)))))

(define (starts-at? s i part) (let ([end (+ i (string-length part))]) (and (<= end (string-length s)) (string=? part (substring s i end)))))

(define (index-of s part from)
  (let loop ([i from]) (cond [(> (+ i (string-length part)) (string-length s)) #f] [(starts-at? s i part) i] [else (loop (+ i 1))])))

(define %layer "@layer defaults.mail-original{")

;; Each rule of the page's style sheet, as the condition it stands in or
;; #f, its selectors and its declarations.
;; An @import's own are not among them.
(define (rules page) (apply append (map %rules-in (filter (lambda (s) (starts-at? s 0 %layer)) (attribute page 'styles)))))

(define (%rules-in s)
  (let* ([start (+ (index-of s %layer 0) (string-length %layer))])
    (let loop ([i start] [at #f] [found '()])
      (cond
        [(char=? #\} (string-ref s i)) (if at (loop (+ i 1) #f found) (reverse found))]
        [else
         (let* ([open (index-of s "{" i)] [head (substring s i open)])
           (if (starts-at? head 0 "@container mail-original ")
               (loop (+ open 1) (substring head 25 (string-length head)) found)
               (let ([close (index-of s "}" open)])
                 (loop (+ close 1) at (cons (list at head (substring s (+ open 1) close)) found)))))]))))

(define (%split s c)
  (let loop ([chars (string->list s)] [word '()] [words '()])
    (cond
      [(null? chars) (reverse (cons (list->string (reverse word)) words))]
      [(char=? (car chars) c) (loop (cdr chars) '() (cons (list->string (reverse word)) words))]
      [else (loop (cdr chars) (cons (car chars) word) words)])))

(define (%names? selectors class state)
  (exists (lambda (s) (string=? s (string-append "." class state))) (%split selectors #\,)))

;; What the style sheet says of an element, in the order it says it, the
;; widths a rule holds at before it.
(define said
  (case-lambda
    [(page d) (said page d "")]
    [(page d state)
     (let ([classes (%split (or (written d "class") "") #\space)])
       (fold-right
         (lambda (rule found)
           (if (exists (lambda (class) (%names? (cadr rule) class state)) classes)
               (cons (if (car rule) (string-append (car rule) " " (caddr rule)) (caddr rule)) found)
               found))
         '() (rules page)))]))
