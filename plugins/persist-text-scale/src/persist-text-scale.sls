#!tuna
(plugin persist-text-scale)
(import (views) (buffers) (files) (modes) (commands) (ask) (hooks) (options) (saved) (plain-data) (tables))

(define (%default-category buffer)
  (let ([path (files:path buffer)] [name (buffers:name buffer)])
    (cond
      [path (list 'file path)]
      [(buffers:internal-name? name) #f]
      [else (list 'buffer name)])))

(options:define-option category %default-category procedure?
  "A procedure of a buffer that returns its category, plain data that buffers sharing a kept text scale share, or #f for a buffer whose scale is not kept.")

(options:define-option limit 100 (lambda (v) (or (not v) (and (fixnum? v) (fx>= v 0))))
  "How many categories' text scales persist-text-scale keeps, the most recently changed; #f keeps every one.")

(options:define-option fallback-to-previous? #t boolean?
  "Whether a buffer whose category has no kept text scale takes the last scale a text-scale command set, the first time it gets its major mode.")

;; A file's entry whose path is written in another form is written as a
;; vector, no entry's own shape, since the user's category procedure may
;; itself give a path that starts with ~.
(define (%entry->written e)
  (let* ([c (car e)] [path (and (list? c) (fx= (length c) 2) (eq? (car c) 'file) (string? (cadr c)) (cadr c))]
         [portable (and path (files:portable-path path))])
    (if (equal? path portable) e (vector portable (cdr e)))))

(define (%written->entry w)
  (if (vector? w) (cons (list 'file (files:expanded-path (vector-ref w 0))) (vector-ref w 1)) w))

(saved:define-saved scales '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e) (and (pair? e) (plain-data:plain-data? (car e)) (or (not (cdr e)) (fixnum? (cdr e))))) v)))
  (lambda (v) (map %entry->written v)) (lambda (v) (map %written->entry v)))

(saved:define-saved last-scale #f (lambda (v) (or (not v) (fixnum? v))))

;; Local, as the package's own mark is, so a buffer whose major mode
;; changes is checked again and may take the fallback again.
(options:define-option %checked? #f boolean? #f)

;; Whether a text-scale command set the buffer's own scale.
(options:define-option %chosen? #f boolean? #f)

(define (%category-of buffer)
  (let ([c ((category) buffer)])
    (unless (or (not c) (plain-data:plain-data? c))
      (assertion-violation 'persist-text-scale:category "not plain data or #f" c))
    c))

;; A reset is kept as #f, so the fallback does not undo it.
(define (%keep! c steps)
  (let* ([kept (cons (cons c steps) (remp (lambda (e) (equal? (car e) c)) (scales)))]
         [n (limit)])
    (let ([now (if (and n (> (length kept) n)) (list-head kept n) kept)])
      (unless (equal? now (scales))
        (saved:set! scales now)))))

(define (%own-scale buffer)
  (buffers:with-buffer buffer (and (options:local? views:text-scale) (views:text-scale))))

(define (%adjusted! buffer)
  (buffers:with-buffer buffer (options:set-local! %chosen? #t))
  (let ([c (%category-of buffer)] [steps (%own-scale buffer)])
    (saved:set! last-scale steps)
    (when c
      (%keep! c steps)
      (for-each (lambda (b)
                  (when (and (not (eq? b buffer)) (equal? (%category-of b) c))
                    (views:set-text-scale! b steps)))
                (buffers:all)))))

(define (%restore! buffer)
  (let* ([c (%category-of buffer)] [kept (and c (assoc c (scales)))]
         [first? (not (buffers:with-buffer buffer (%checked?)))])
    (when c
      (buffers:with-buffer buffer (options:set-local! %checked? #t))
      (cond
        [kept
         (unless (eqv? (cdr kept) (%own-scale buffer)) (views:set-text-scale! buffer (cdr kept)))
         ;; Restoring counts as a use, so a buffer opened often is not
         ;; pushed out by new ones the fallback adds.
         (%keep! c (cdr kept))]
        [(and first? (fallback-to-previous?) (last-scale))
         (views:set-text-scale! buffer (last-scale))
         (%keep! c (last-scale))]))))

(define (%keep-own! buffer)
  (let ([c (%category-of buffer)])
    (when c
      (%keep! c (%own-scale buffer)))))

(define (%path-changed! buffer old new) (%keep-own! buffer))

;; A buffer made under an internal name has no category until it takes
;; another; a scale chosen before then is the one it keeps.
(define (%renamed! buffer old)
  (when (buffers:internal-name? old)
    (if (buffers:with-buffer buffer (%chosen?))
        (%keep-own! buffer)
        (%restore! buffer))))

(commands:define-command (reset [confirmed? (ask:y-or-n? "Forget the kept text scale of every buffer? ")])
  "Forgets the text scale kept for every category, after asking unless CONFIRMED? is given; the last scale a text-scale command set stays for the fallback."
  (when confirmed?
    (saved:set! scales '())
    (for-each (lambda (b) (buffers:with-buffer b (options:unset-local! %checked?))) (buffers:all))))

(hooks:add! views:text-scale-adjusted %adjusted!)
(hooks:add! modes:major-mode-changed %restore!)
(hooks:add! files:after-visit %restore!)
(hooks:add! files:after-temporary-visit %restore!)
(hooks:add! files:visited-path-changed %path-changed!)
(hooks:add! buffers:renamed %renamed!)

(tables:set! commands:command-modes reset #t)
