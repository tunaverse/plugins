#!tuna
(plugin (database history))
(import (plugins) (buffers) (views) (commands) (options) (tables) (hooks) (completion) (minibuffer) (ask)
        (only (sql scanner) scan-tokens token-word token-type token-text)
        (only (database driver) failure? failure-code) (database shown) (database private-files) (database connecting) (database editor) (database runs) (database results))

(options:define-option most 1000 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "How many statements are kept of each connection's history; 0 keeps none.")

(define %longest 20000)

;; A statement as it was run: its SQL, when in seconds since 1970, and
;; what came of it in words. The values of its parameters are left out.
(define (%item? v) (and (list? v) (= (length v) 3) (string? (car v)) (integer? (cadr v)) (exact? (cadr v)) (string? (caddr v))))

;; A statement may hold a customer's name, so other users cannot read it.
(define (%folder) (string-append (plugins:data-folder) "/database/history"))
(define (%file name) (private-file (%folder) name))

(define %known (make-hashtable string-hash string=?))

(define (%read name)
  (let ([text (read-private-file (%file name))])
    (if (not text)
        '()
        (let ([p (open-input-string text)])
          (let loop ([items '()])
            (let ([v (guard (c [#t (eof-object)]) (read p))]) (cond [(eof-object? v) (reverse items)] [(%item? v) (loop (cons v items))] [else (loop items)])))))))

;; The last first.
(define (items name)
  (or (hashtable-ref %known name #f)
      (let ([items (%read name)]) (hashtable-set! %known name items) items)))

(define (%write! name items)
  (hashtable-set! %known name items)
  (write-private-file! (%file name) (call-with-string-output-port (lambda (p) (for-each (lambda (item) (write item p) (newline p)) items)))))

(define %left-out '("begin" "start" "commit" "end" "rollback" "abort" "savepoint" "release"))

;; As mysql's client does, nothing is kept that sets a password, nor what
;; has one in a string, as a connection's settings and its URL do.
(define (%secret? sql)
  (exists
    (lambda (t)
      (cond
        [(token-word sql t) => (lambda (word) (member word '("password" "passwd" "identified")))]
        [(eq? 'string (token-type t)) (%holds-secret? (string-downcase (token-text sql t)))]
        [else #f]))
    (scan-tokens sql 'postgres)))

(define (%holds-secret? text)
  (define n (string-length text))
  (define (at? i part) (let ([end (fx+ i (string-length part))]) (and (fx<= end n) (string=? part (substring text i end)))))
  (define (skip i) (if (and (fx< i n) (char-whitespace? (string-ref text i))) (skip (fx+ i 1)) i))
  ;; user:secret@host, after ://
  (define (login? i)
    (let loop ([i i] [colon? #f])
      (and (fx< i n)
           (case (string-ref text i) [(#\:) (loop (fx+ i 1) #t)] [(#\@) colon?] [(#\/ #\space #\') #f] [else (loop (fx+ i 1) colon?)]))))
  (let loop ([i 0])
    (and (fx< i n)
         (or (exists (lambda (name) (and (at? i name) (at? (skip (fx+ i (string-length name))) "="))) '("password" "passwd" "pwd"))
             (and (at? i "://") (login? (fx+ i 3)))
             (loop (fx+ i 1))))))

(define (%note! entry)
  (let ([sql (database/runs:entry-sql entry)])
    (unless (or (fx= 0 (most)) (member (database/runs:entry-verb entry) %left-out) (fx> (string-length sql) %longest) (%secret? sql))
      (let* ([name (database/connecting:subject-text (database/runs:entry-subject entry))] [others (remp (lambda (item) (string=? sql (car item))) (items name))] [kept (fx- (most) 1)])
        (%write! name (cons (list sql (time-second (database/runs:entry-since entry)) (%outcome entry)) (if (fx> (length others) kept) (list-head others kept) others)))))))

;; The server's message can hold a parameter's value or a row's.
(define (%outcome entry)
  (let ([f (database/runs:entry-failure entry)])
    (cond
      [(eq? 'failed (database/runs:entry-state entry)) (if (and (failure? f) (string? (failure-code f))) (string-append "failed, SQLSTATE " (failure-code f)) "failed")]
      ;; What becomes of its transaction is not known yet.
      [(eq? 'open (database/runs:entry-standing entry)) "in a transaction"]
      [else (database/results:figures entry)])))

(define (%day-text seconds)
  (let* ([then (time-utc->date (make-time 'time-utc 0 seconds))] [now (current-date)] [day (lambda (d) (list (date-year d) (date-month d) (date-day d)))]
         [yesterday (time-utc->date (subtract-duration (current-time 'time-utc) (make-time 'time-duration 0 86400)))])
    (cond
      [(equal? (day then) (day now)) (format "today ~2,'0d:~2,'0d" (date-hour then) (date-minute then))]
      [(equal? (day then) (day yesterday)) "yesterday"]
      [else
       (format "~a ~a~a" (date-day then)
         (vector-ref '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December") (fx- (date-month then) 1))
         (if (= (date-year then) (date-year now)) "" (format " ~a" (date-year then))))])))

(completion:define-category history-category "Statements that were run on a connection.")

(define %shown 90)

(define %before 30)

(define (%line text)
  (let* ([n (string-length text)] [at (%place-of (%typed) text)] [from (if (fx< (fx+ at %before) %shown) 0 (fxmax 0 (fxmin (fx- at %before) (fx- n %shown))))] [to (fxmin n (fx+ from %shown))])
    (string-append (if (fx> from 0) "…" "") (substring text from to) (if (fx< to n) "…" ""))))

(define (%typed)
  (let* ([p (minibuffer:current-prompt)] [input (if p (minibuffer:input p) "")] [n (string-length input)])
    (let loop ([i 0]) (if (or (fx= i n) (char=? #\space (string-ref input i))) (substring input 0 i) (loop (fx+ i 1))))))

(define (%place-of word text)
  (let ([word (string-downcase word)] [text (string-downcase text)] [n (string-length word)])
    (let loop ([i 0]) (cond [(fx> (fx+ i n) (string-length text)) 0] [(string=? word (substring text i (fx+ i n))) i] [else (loop (fx+ i 1))]))))

(define (%annotator session) (lambda (value details) (list (cons 'shadow (car details)) (cons 'shadow (cdr details)))))

(commands:define-command (insert)
  "Inserts at point a statement that was run on the buffer's connection before, chosen from the history."
  (let* ([b (buffers:current)] [view (views:current)])
    (database/editor:need-sql! 'database/history:insert b)
    (let* ([e (or (database/editor:need! b) (error 'database/history:insert "No connection was chosen"))] [name (database/editor:name e)] [all (items name)])
      (when (null? all) (error 'database/history:insert (format "Nothing was run on ~a yet" name)))
      (let ([sql (completion:read (format "Insert from history of ~a: " name)
                   (list (completion:source
                           (candidates (list->vector (map (lambda (item) (vector (squeezed (car item)) (car item) (cons (%day-text (cadr item)) (caddr item)))) all)))
                           (category history-category) (group #f (lambda (text sql) (%line text))) (in-order) (styles (list completion:any-order))))
                   #f)])
        (when (eq? b (views:buffer view)) (buffers:insert! b (views:point view) sql))))))

(commands:define-command (clear)
  "Forgets every statement in the history of a connection, after asking."
  (let* ([name (database/connecting:subject-text (database/connecting:subject-or-ask))] [n (length (items name))])
    (when (fx= n 0) (error 'database/history:clear (format "~a has no history" name)))
    (when (ask:yes-or-no? (format "Forget the ~a in the history of ~a? " (plural n "statement") name))
      (%write! name '())
      (ask:message (format "The history of ~a is empty" name)))))

(define (%starts? text start) (let ([n (string-length start)]) (and (fx>= (string-length text) n) (string=? start (substring text 0 n)))))

;; The files of a connection: its own, and one for each other database of
;; its server.
(define (%files name)
  (let ([own (%file name)] [others (%file (string-append name "/"))])
    (filter (lambda (file) (or (string=? file own) (%starts? file others)))
      (if (file-directory? (%folder)) (map (lambda (file) (string-append (%folder) "/" file)) (directory-list (%folder))) '()))))

(define (rename! old new)
  (let ([n (string-length (%file old))])
    (for-each (lambda (file) (rename-file file (string-append (%file new) (substring file n (string-length file))))) (%files old))
    (hashtable-clear! %known)))

(define (forget! name)
  (for-each delete-file (%files name))
  (hashtable-clear! %known))

(tables:set! completion:annotators history-category %annotator)
(hooks:add! database/runs:statement-ended %note!)
