#!tuna
(plugin folding-test)
(import (buffers) (document) (modes) (hooks) (tables) (views) (layout) (keys) (commands) (options) (ask) (test-runner) (test-user)
        (outline) (folding))

(tables:define-table keymap "Keys in star buffers.")
(hooks:define-hook mode-hook "Called in each star buffer.")
(modes:define-major-mode mode (keymap keymap) (hook mode-hook))

(define (%text doc) (buffers:text-between doc 0 (document:length doc)))

(define (%position doc i) (document:position doc i (document:unit characters)))

(define (%index doc p) (string-length (buffers:text-between doc 0 p)))

(define (%lines text)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length text)) (reverse (if (< start i) (cons start acc) acc))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons start acc))]
      [else (loop (+ i 1) start acc)])))

(define (%stars text i)
  (let loop ([j i]) (if (and (< j (string-length text)) (char=? (string-ref text j) #\*)) (loop (+ j 1)) (- j i))))

(define %while-asked #f)

;; THUNK runs when the source is next asked, while a command waits for
;; the outline, as a hand's scroll may run then.
(define (while-next-asked! thunk) (set! %while-asked thunk))

(define (source b)
  (when %while-asked
    (let ([thunk %while-asked]) (set! %while-asked #f) (thunk)))
  (and (eq? (modes:major-mode b) mode)
       (let* ([doc (buffers:document b)] [text (%text doc)]
              [headings (filter (lambda (l) (> (%stars text l) 0)) (%lines text))])
         (outline:make-outline b (buffers:version b)
           (outline:nest
             (let loop ([hs headings] [acc '()])
               (if (null? hs)
                   (reverse acc)
                   (let* ([l (car hs)] [level (%stars text l)]
                          [next (find (lambda (h) (<= (%stars text h) level)) (cdr hs))]
                          [end (or next (string-length text))]
                          [line-end (let find-end ([j l]) (if (and (< j (string-length text)) (not (char=? (string-ref text j) #\newline))) (find-end (+ j 1)) j))]
                          [name (substring text (+ l level) line-end)])
                     (loop (cdr hs)
                           (cons (outline:make-entry (if (for-all char-whitespace? (string->list name)) "-" name) 'heading
                                   (%position doc l) (%position doc end) (%position doc l))
                                 acc))))))))))

(define (%line-text text l)
  (let loop ([j l]) (if (and (< j (string-length text)) (not (char=? (string-ref text j) #\newline))) (loop (+ j 1)) (substring text l j))))

(define (%trim s)
  (let loop ([i 0]) (if (and (< i (string-length s)) (char=? (string-ref s i) #\space)) (loop (+ i 1)) (substring s i (string-length s)))))

(define (block-source b)
  (and (eq? (modes:major-mode b) mode)
       (let* ([doc (buffers:document b)] [text (%text doc)] [lines (%lines text)])
         (define (after l)
           (let loop ([ls (cdr (memv l lines))])
             (cond
               [(null? ls) (string-length text)]
               [(string=? (%trim (%line-text text (car ls))) "") (loop (cdr ls))]
               [else (car ls)])))
         (let loop ([ls lines] [open '()] [acc '()])
           (if (null? ls)
               (reverse acc)
               (let ([word (%trim (%line-text text (car ls)))])
                 (cond
                   [(string=? word "begin") (loop (cdr ls) (cons (car ls) open) acc)]
                   [(and (string=? word "end") (pair? open))
                    (loop (cdr ls) (cdr open) (cons (cons (%position doc (car open)) (%position doc (after (car ls)))) acc))]
                   [(string=? word "block")
                    (loop (cdr ls) open (cons (cons (%position doc (car ls)) (%position doc (+ (car ls) 5))) acc))]
                   [else (loop (cdr ls) open acc)])))))))

(define (view) (layout:selected-view))

(define (%hidden-positions v)
  (let* ([doc (buffers:document (views:buffer v))] [n (document:length doc)])
    (let loop ([p 0] [acc '()])
      (if (> p n)
          acc
          (loop (+ p 1)
                (if (exists (lambda (f) (and (<= (car f) p) (< p (cdr f)))) (views:folds-at v p)) (cons p acc) acc))))))

(define (hidden v)
  (let* ([doc (buffers:document (views:buffer v))]
         [indices (sort < (map (lambda (p) (%index doc p)) (%hidden-positions v)))])
    (let loop ([is indices] [acc '()])
      (cond
        [(null? is) (reverse acc)]
        [(and (pair? acc) (= (car is) (cdar acc))) (loop (cdr is) (cons (cons (caar acc) (+ (car is) 1)) (cdr acc)))]
        [else (loop (cdr is) (cons (cons (car is) (+ (car is) 1)) acc))]))))

(define (drawn v)
  (let ([text (%text (buffers:document (views:buffer v)))])
    (let loop ([runs (hidden v)] [at 0] [acc ""])
      (if (null? runs)
          (string-append acc (substring text at (string-length text)))
          (loop (cdr runs) (cdar runs) (string-append acc (substring text at (caar runs)) "…"))))))

(define (point-index v) (%index (buffers:document (views:buffer v)) (views:point v)))

(define (show! text major)
  (test-user:show! text)
  (let ([b (views:buffer (view))])
    (modes:set-major-mode major b)
    (buffers:with-buffer b (options:set-local! folding:mode #t))
    (test-user:settle)
    b))

(define %ended 0)

;; A folding command waits a turn for the outline after its key, so the
;; step ends when the command its last key runs has ended.
(define (press-command! keys)
  (let ([ks (keys:sequence-keys keys)])
    (for-each test-user:press! (reverse (cdr (reverse ks))))
    (let ([n %ended])
      (test-user:press! (car (reverse ks)))
      (test-runner:wait-until (lambda () (> %ended n)))
      (test-user:settle))))

(define (%said-during thunk)
  (let ([said '()] [error #f])
    (options:set! ask:message-writer (lambda (text) (set! said (cons text said))))
    (let ([reports (test-runner:reports-during thunk)])
      (for-each (lambda (c) (when (message-condition? c) (set! error (condition-message c)))) reports))
    (values (reverse said) error)))

(define (%result v said error) (list (drawn v) (hidden v) (point-index v) said error))

(define (press-all! steps)
  (let-values ([(said error) (%said-during (lambda () (for-each press-command! steps)))])
    (%result (view) said error)))

;; Keys typed faster than a screen comes back reach Tuna in one batch.
(define (press-together! keys count)
  (let-values ([(said error)
                (%said-during
                  (lambda ()
                    (let ([n %ended])
                      (test-user:press-together! keys)
                      (test-runner:wait-until (lambda () (>= %ended (+ n count))))
                      (test-user:settle))))])
    (%result (view) said error)))

(define (run-in! v command)
  (let-values ([(said error)
                (%said-during
                  (lambda ()
                    (let ([n %ended])
                      (views:with-view v (keys:run-as-input (test-user:client) command))
                      (test-runner:wait-until (lambda () (> %ended n)))
                      (test-user:settle))))])
    (%result v said error)))

(define (run text steps)
  (show! text mode)
  (press-all! steps))

(hooks:add! outline:sources source)
(hooks:add! folding:block-sources block-source)
(keys:bind! keymap "C-c x c" folding:cycle)
(keys:bind! keymap "C-c x b" folding:cycle-buffer)
(keys:bind! keymap "C-c x e" folding:show-entry)
(hooks:add! commands:after-command (lambda (command) (set! %ended (+ %ended 1))))
