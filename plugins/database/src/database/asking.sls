#!tuna
(plugin (database asking))
(import (views) (layout) (minibuffer) (commands) (keys) (tables) (options) (ask) (timers) (web)
        (only (sql parameters) statement-parameters bind-parameters sql-parameter-name)
        (database shown) (database driver) (database catalogue) (database session) (database connecting) (database going) (database editor) (database runs) (database results))

;;; Parameters

(tables:define-table parameter-keymap "Keys at the prompt for a parameter's value.")

;; The values given for each name, the last first, while Tuna runs. They
;; may be a customer's, so no file has them.
(define %values (make-hashtable string-hash string=?))
(define %most-values 30)

(define %null? #f)

(commands:define-command (answer-null)
  "Answers the prompt for a parameter with NULL, which is not the empty string."
  (set! %null? #t)
  (minibuffer:exit))

(define (%remember! name value)
  (let ([others (remp (lambda (v) (equal? v value)) (hashtable-ref %values name '()))])
    (hashtable-set! %values name (cons value (if (fx>= (length others) %most-values) (list-head others (fx- %most-values 1)) others)))))

;; Begins with the last value given under key, so that a statement is run
;; again with RET. before says which statement asks, where several run.
(define (%ask-value key name type before)
  (let* ([had (hashtable-ref %values key '())] [task (current-task)])
    (set! %null? #f)
    (let ([text (minibuffer:call-with-setup
                  (lambda (p)
                    (minibuffer:add-keymap! p parameter-keymap)
                    (when (and (pair? had) (car had)) (minibuffer:set-input! p (car had))))
                  (lambda ()
                    (let-values ([(text chosen recalled)
                                  (minibuffer:read-entry
                                    (let ([null-last? (and (pair? had) (not (car had)))])
                                      (format "~a~a (~aC-c C-n for NULL~a)~a: " before name (if type (string-append type ", ") "") (if null-last? ", as last time" "") (if null-last? ", RET for an empty string" "")))
                                    #f (filter values had))])
                      text)))])
      (let ([value (if %null? #f text)])
        (%remember! key value)
        value))))

;; A number where it is written as SQLite writes one: 007 is text.
(define (%sqlite-value text)
  (let ([n (and text (fx> (string-length text) 0) (for-all (lambda (c) (or (char<=? #\0 c #\9) (memv c '(#\- #\. #\e #\+)))) (string->list text)) (string->number text))])
    (if (and n (or (and (fixnum? n) (< (- (expt 2 63)) n (expt 2 63))) (flonum? n)) (string=? text (number->string n))) n text)))

(define (%positional name) (and name (fx> (string-length name) 1) (memv (string-ref name 0) '(#\$ #\?)) (string->number (substring name 1 (string-length name)))))

;; The names of a SQLite statement's parameters by their numbers: ? takes
;; the one after the greatest so far, ?5 the fifth, and a name used twice
;; one.
(define (%sqlite-slots parameters)
  (let loop ([ps parameters] [slots '()] [most 0])
    (if (null? ps)
        (map (lambda (n) (let ([s (assv n slots)]) (and s (cdr s)))) (map (lambda (i) (fx+ i 1)) (iota most)))
        (let* ([name (sql-parameter-name (car ps))] [n (and name (char=? #\? (string-ref name 0)) (%positional name))])
          (cond
            [n (loop (cdr ps) (if (assv n slots) slots (cons (cons n name) slots)) (fxmax most n))]
            [(not name) (loop (cdr ps) (cons (cons (fx+ most 1) (format "?~a" (fx+ most 1))) slots) (fx+ most 1))]
            [(find (lambda (s) (string=? name (cdr s))) slots) (loop (cdr ps) slots most)]
            [else (loop (cdr ps) (cons (cons (fx+ most 1) name) slots) (fx+ most 1))])))))

;; The names in the order of the numbers they are sent under, the text to
;; send and what takes a place in it to one in the SQL. The $1 of a function
;; or a prepared statement is its own.
(define (%parameters sql verb dialect)
  (if (eq? dialect 'sqlite)
      (values (%sqlite-slots (statement-parameters sql 'sqlite)) sql values)
      (let-values ([(sent names to-index)
                    (guard (c [(error? c) (error 'database (condition-text c))]) (bind-parameters sql))])
        (if (pair? names)
            (values names sent (lambda (index) (to-index (fx+ index 1))))
            (let ([most (if (member verb '("create" "prepare")) 0 (fold-left (lambda (most p) (fxmax most (or (%positional (sql-parameter-name p)) 0))) 0 (statement-parameters sql 'postgres)))])
              (values (map (lambda (i) (format "$~a" (fx+ i 1))) (iota most)) sql values))))))

;; Keys typed behind the command are for its prompts, so they are held
;; while the server is asked for the types. A locked table can keep it from
;; answering for as long as the lock lasts, and the types are only a help,
;; so the prompts then go without them rather than hold every key in Tuna.
(define %type-seconds 1)

;; Cancelling ask is what stops its request at the server.
(define (%within seconds late ask)
  (let* ([late? #f]
         [task (spawn-task (lambda (restore) (guard (c [(not (cancelled? c)) (cons 'raised c)]) (cons 'returned (restore ask)))))]
         [limit (timers:run-after seconds (lambda () (set! late? #t) (cancel-task task)))])
    (dynamic-wind
      void
      (lambda ()
        (let-values ([(how detail) (join-task task)])
          (cond
            [(eq? how 'returned)
             (let ([end (car detail)])
               (if (eq? (car end) 'raised) (raise (cdr end)) (cdr end)))]
            [late? late]
            [else (raise (make-cancelled detail))])))
      (lambda ()
        (unless (memq (task-state (current-task)) '(paused woken))
          (timers:cancel! limit)
          (cancel-task task))))))

;; What the server says of the parameters: their types' names, #f for those
;; not known, or its failure for a statement that is wrong whatever their
;; values, which class 42 is but for types that it could not guess. Asked
;; only while nothing runs, whose end it would wait for.
(define (%types e era sent count)
  (let ([none (make-list count #f)])
    (if (or (eq? 'sqlite (database/editor:kind e)) (database/runs:running e))
        none
        (let* ([session (database/editor:session! e era)]
               [ask (lambda ()
                      (database/connecting:raising-loss
                        (lambda ()
                          (database/session:call session #f
                            (lambda (link tell)
                              (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted)))) (if (%mistaken? c) c none)])
                                (link-parameter-types link sent count)))
                            (database/editor:link e)))))])
          ;; Connecting may ask for a password, at a prompt that held keys
          ;; would never reach.
          (if (memq (database/session:state session) '(ready busy))
              (web:holding-input 'database/asking:with-values (lambda () (%within %type-seconds none ask)))
              (ask))))))

(define (%mistaken? c)
  (let ([code (failure-code c)]) (and (string? code) (fx= 5 (string-length code)) (string=? "42" (substring code 0 2)) (not (member code '("42P18" "42P08"))))))

;; PREPARE takes no other, though EXPLAIN and CREATE TABLE AS have
;; parameters too.
(define %prepared-verbs '("select" "insert" "update" "delete" "merge"))

;; The statements with the values the user gave their parameters. A name is
;; asked for once; ? and $1 say only where a value goes in their own
;; statement, so each statement asks for its own.
(define (with-values e statements era)
  (let ([given '()] [dialect (database/runs:dialect-of e)] [several? (and (pair? statements) (pair? (cdr statements)))])
    (define (answered s number)
      (define own '())
      (define (value-of name type)
        (let* ([positional? (%positional name)] [known (assoc name (if positional? own given))])
          (if known
              (cdr known)
              (let ([v (database/editor:call-asking e
                         (lambda ()
                           (%ask-value (if positional? (string-append name "\n" (database/runs:statement-sql s)) name) name type
                             (if several? (format "Statement ~a, ~a: " number (database/runs:statement-summary s)) ""))))])
                (if positional? (set! own (cons (cons name v) own)) (set! given (cons (cons name v) given)))
                v))))
      (let-values ([(names sent to-index) (%parameters (database/runs:statement-sql s) (database/runs:statement-verb s) dialect)])
        (if (null? names)
            (database/runs:statement-with s sent '() to-index '())
            (let ([types (if (and (member (database/runs:statement-verb s) %prepared-verbs) (not (database/runs:selects-into? s))) (%types e era sent (length names)) (make-list (length names) #f))])
              (if (failure? types)
                  (database/runs:statement-wrong s sent to-index types)
                  (let ask ([names names] [types types] [answers '()] [asked '()])
                    (if (null? names)
                        (database/runs:statement-with s sent (let ([answers (reverse answers)]) (if (eq? dialect 'sqlite) (map %sqlite-value answers) answers)) to-index (reverse asked))
                        (ask (cdr names) (cdr types) (cons (and (car names) (value-of (car names) (car types))) answers) (cons (cons (car names) (car types)) asked)))))))))
    (let loop ([statements statements] [done '()] [number 1])
      (if (null? statements) (reverse done) (loop (cdr statements) (cons (answered (car statements) number) done) (fx+ number 1))))))

;;; Before a write on production

(define (%named t) (database/going:object-text (or (touched-schema t) "main") (touched-table t)))

(define (%verb-text t)
  (let* ([n (touched-rows t)] [rows (cond [(not n) "rows"] [(= n 1) "about 1 row"] [else (format "about ~a rows" (rounded-text n))])] [name (%named t)])
    (case (touched-verb t)
      [(insert) (format "Insert ~a into ~a" rows name)]
      [(update) (format "Update ~a of ~a" rows name)]
      [(delete) (format "Delete ~a of ~a" rows name)]
      [(merge) (format "Merge ~a into ~a" rows name)]
      [else #f])))

(define (%cascades link schema table)
  (let loop ([left (list (cons schema table))] [found '()])
    (if (null? left)
        (reverse (map (lambda (t) (database/going:object-text (car t) (cdr t))) found))
        (let* ([keys (filter (lambda (key) (equal? "cascade" (foreign-key-on-delete key))) (read-referrers link (caar left) (cdar left)))]
               [new (remp (lambda (t) (or (member t found) (equal? t (cons schema table)))) (map (lambda (key) (cons (foreign-key-schema key) (foreign-key-table key))) keys))])
          (loop (append (cdr left) new) (append (reverse new) found))))))

(define (question entry touched cascades)
  (let* ([verb (string->symbol (database/runs:entry-verb entry))] [main (or (find (lambda (t) (and (eq? verb (touched-verb t)) (%verb-text t))) touched) (find %verb-text touched))]
         [others (let loop ([left (if main (map %named touched) '())] [found '()])
                   (cond [(null? left) (reverse found)] [(or (string=? (car left) (%named main)) (member (car left) cascades) (member (car left) found)) (loop (cdr left) found)] [else (loop (cdr left) (cons (car left) found))]))])
    (format "~a is production. ~a? " (database/editor:name (database/runs:entry-editor entry))
      (if main
          (string-append (%verb-text main)
            (if (null? cascades) "" (format ", and their rows in ~a" (database/connecting:join-with-and cascades)))
            (if (null? others) "" (format ", and change ~a" (database/connecting:join-with-and others))))
          (let ([s (database/runs:entry-statement entry)])
            (format "Run “~a”~a, which changes it" (database/runs:statement-text s) (if (database/runs:cascades? s) ", with CASCADE" "")))))))

;; A question that came up over whatever else he does by then would take
;; the keys he types.
(define (%there? entry)
  (let ([b (views:buffer (layout:selected-view))] [e (database/runs:entry-editor entry)])
    (or (eq? b (database/editor:editor-buffer e)) (let ([results (database/results:of b)]) (and results (eq? e (database/results:editor results)))))))

(define (%touched-by entry)
  (let* ([e (database/runs:entry-editor entry)]
         [touched (database/session:call (database/editor:session! e (database/runs:entry-era entry)) #f (lambda (link tell) (link-touched link (database/runs:entry-parts entry))) (database/editor:link e))]
         [deleted (and (eq? 'postgres (database/editor:kind e)) (find (lambda (t) (eq? 'delete (touched-verb t))) touched))]
         [cascades (cond
                     [deleted (database/connecting:look-up! (database/editor:editor-subject e) #f (lambda (link tell) (%cascades link (touched-schema deleted) (touched-table deleted))))]
                     ;; SQLite names those too, after the table itself.
                     [(and (string=? "delete" (database/runs:entry-verb entry)) (pair? touched)) (map %named (filter (lambda (t) (eq? 'delete (touched-verb t))) (cdr touched)))]
                     [else '()])])
    (values touched cascades)))

(define (%approve? entry)
  (let-values ([(touched cascades) (guard (c [(failure? c) (values '() '())]) (%touched-by entry))])
    (cond
      [(not (%there? entry))
       (database/runs:set-entry-note! entry "It writes to production, and by the time that was known you were elsewhere. Run it again to be asked.")
       #f]
      [else (ask:yes-or-no? (question entry touched cascades))])))

(keys:bind! parameter-keymap "C-c C-n" answer-null)
(options:set! database/runs:approve? %approve?)

(tables:set! commands:command-modes answer-null (list minibuffer:mode))
