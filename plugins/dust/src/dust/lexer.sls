(library (dust lexer)
  (export lex start-state state-open-start)
  (import (chezscheme))

  ;; A frame is a list or tag group the text holds open. A map's frame
  ;; knows whether a key or a value comes next, since a bare key holds
  ;; brackets and semicolons that a value does not; an invocation's knows
  ;; whether its head is still to come, since a head may start with / or
  ;; < and be one name; a form embedded in a pointer goes on with the
  ;; pointer after its closing bracket.
  (define-record-type frame
    (sealed #t)
    (fields shape slot head? standalone? resume?))

  ;; The state at a line start: the frames open there, their bracket
  ;; depth, and the multiline string the line is inside, by the position
  ;; its text starts, as a resumed lex reads it whole.
  (define-record-type state
    (sealed #t)
    (fields frames depth open open-start))

  (define start-state (make-state '() 0 #f #f))

  (define (control? c) (char<=? c #\space))

  (define (closer? c) (memv c '(#\) #\] #\})))

  (define (opener? c) (memv c '(#\( #\[ #\{)))

  (define (shape-of closer)
    (case closer [(#\)) #\(] [(#\]) #\[] [else #\{]))

  (define (hex? c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f) (char<=? #\A c #\F)))

  ;; Text that is not the last may end inside a token the text after it
  ;; decides, a multiline string or a template, so the lex returns #f and
  ;; the caller reads more.
  (define (lex text state start-of end-of last? emit! line-started!)
    (define n (string-length text))
    (define (at i) (and (fx< i n) (string-ref text i)))
    (define (at? i c) (and (fx< i n) (char=? (string-ref text i) c)))
    (define (line-break? i) (or (fx>= i n) (memv (string-ref text i) '(#\newline #\return))))
    (define (space? i) (and (fx< i n) (memv (string-ref text i) '(#\space #\tab))))
    (call/1cc
      (lambda (return)
        (define (more i) (if last? i (return #f)))
        ;; A template that ends is one string and one that does not is read
        ;; again as a line's, so its first line reads by all the text up to
        ;; where that was decided, and no line start before there has a
        ;; state. A < that a > on a later line may close is alike.
        (define decided 0)
        (define (look! i) (when (fx>= i decided) (set! decided (fx+ i 1))))
        (define (line! i state) (line-started! i (and (fx>= i decided) state)))
        (define (emit class start end depth open-ended? mismatched?)
          (emit! class (start-of start) (end-of end) depth open-ended? mismatched?))
        (define (run-end i c) (let loop ([j i]) (if (at? j c) (loop (fx+ j 1)) j)))
        (define (line-end i) (let loop ([j i]) (if (or (fx= j n) (char=? (string-ref text j) #\newline)) j (loop (fx+ j 1)))))

        ;; A backslash before a character that is no escape makes a
        ;; template invalid, as the reference grammar reads it.
        (define (escape-end i)
          (let ([c (at (fx+ i 1))])
            (cond
              [(not c) (more i) #f]
              [(memv c '(#\\ #\/ #\b #\f #\n #\r #\t)) (fx+ i 2)]
              [(char=? c #\u)
               (let loop ([j (fx+ i 2)] [k 0])
                 (cond
                   [(fx= k 4) j]
                   [(fx= j n) (more j) #f]
                   [(hex? (string-ref text j)) (loop (fx+ j 1) (fx+ k 1))]
                   [else #f]))]
              [else #f])))

        (define (empty-after-pair? j)
          (or (fx= j n) (let ([c (string-ref text j)]) (or (control? c) (memv c '(#\, #\] #\} #\) #\>))))))

        (define (string-end i)
          (let* ([j (run-end i #\')] [fence (fx- j i)])
            (cond
              [(fx= fence 1)
               (let loop ([k j])
                 (cond
                   [(fx= k n) (values n #t)]
                   [(char=? (string-ref text k) #\newline) (values k #t)]
                   [(char=? (string-ref text k) #\') (values (fx+ k 1) #f)]
                   [(and (char=? (string-ref text k) #\\) (fx< (fx+ k 1) n) (not (char=? (string-ref text (fx+ k 1)) #\newline)))
                    (loop (fx+ k 2))]
                   [else (loop (fx+ k 1))]))]
              [(and (fx= fence 2) (empty-after-pair? j)) (values j #f)]
              [(and (fx>= fence 3) (multiline-opener? j)) (multiline-end j fence)]
              [else
               (let loop ([k j])
                 (cond
                   [(fx= k n) (values n #t)]
                   [(char=? (string-ref text k) #\newline) (values k #t)]
                   [(char=? (string-ref text k) #\')
                    (let ([e (run-end k #\')]) (if (fx>= (fx- e k) fence) (values e #f) (loop e)))]
                   [(and (char=? (string-ref text k) #\\) (fx< (fx+ k 1) n) (not (char=? (string-ref text (fx+ k 1)) #\newline)))
                    (loop (fx+ k 2))]
                   [else (loop (fx+ k 1))]))])))

        (define (multiline-opener? j)
          (let* ([k (let skip ([k j]) (if (space? k) (skip (fx+ k 1)) k))]
                 [k (if (at? k #\,) (let skip ([k (fx+ k 1)]) (if (space? k) (skip (fx+ k 1)) k)) k)])
            (line-break? k)))

        ;; A closing fence may be followed on its line by a comma, a closing
        ;; bracket or a comment.
        (define (multiline-end j fence)
          (let loop ([k (line-end j)])
            (if (fx= k n)
                (values (more n) #t)
                (let* ([s (let skip ([s (fx+ k 1)]) (if (space? s) (skip (fx+ s 1)) s))]
                       [e (run-end s #\')])
                  (if (fx= (fx- e s) fence)
                      (let* ([t (let skip ([t e]) (if (space? t) (skip (fx+ t 1)) t))]
                             [t (if (at? t #\,) (let skip ([t (fx+ t 1)]) (if (space? t) (skip (fx+ t 1)) t)) t)])
                        (if (or (fx= t n) (memv (string-ref text t) '(#\newline #\return #\} #\] #\) #\;)))
                            (values e #f)
                            (loop (line-end e))))
                      (loop (line-end e)))))))

        ;; The template rules are the reference grammar's, so a template
        ;; ends where it ends there; #f is where the grammar reads none.
        (define (string-rest-end k fence)
          (if (and (fx= fence 2) (empty-after-pair? k))
              k
              (let loop ([k k])
                (look! k)
                (cond
                  [(fx= k n) (more k) #f]
                  [(char=? (string-ref text k) #\\) (let ([e (escape-end k)]) (and e (loop e)))]
                  [(not (char=? (string-ref text k) #\')) (loop (fx+ k 1))]
                  [(fx= fence 1) (fx+ k 1)]
                  [else (let ([e (run-end k #\')]) (if (fx>= (fx- e k) fence) e (loop e)))]))))

        (define (nested-template-end k)
          (let* ([e (run-end k #\')] [fence (fx- e k)])
            (if (and (fx= fence 2) (empty-after-pair? e)) e (template-quoted-end e fence))))

        (define (quote-boundary? earlier previous)
          (or (control? previous) (memv previous '(#\( #\[ #\{ #\, #\<))
              (and (char=? previous #\@) (char=? earlier #\,))))

        (define (embed-terminator? c)
          (or (memv c '(#\space #\tab #\newline #\return #\, #\' #\( #\) #\[ #\] #\{ #\}))))

        (define (embed-end k)
          (let prefixes ([k k])
            (let ([c (at k)])
              (cond
                [(not c) (more k) #f]
                [(memv c '(#\` #\~ #\\))
                 (if (and (char=? c #\~) (at? (fx+ k 1) #\'))
                     (nested-template-end (fx+ k 1))
                     (prefixes (fx+ k 1)))]
                [(char=? c #\') (let ([e (run-end k #\')]) (string-rest-end e (fx- e k)))]
                [(opener? c) (embedded-form-end k)]
                [(embed-terminator? c) #f]
                [else
                 (let loop ([k k])
                   (cond
                     [(fx= k n) (more k) #f]
                     [(embed-terminator? (string-ref text k)) (if (char=? (string-ref text k) #\,) (fx+ k 1) k)]
                     [else (loop (fx+ k 1))]))]))))

        (define (embedded-form-end k)
          (let loop ([k k] [stack '()] [earlier #\space] [previous #\space] [prefix-boundary? #f])
            (look! k)
            (if (fx= k n)
                (begin (more k) #f)
                (let* ([c (string-ref text k)]
                       [boundary? (if (memv previous '(#\\ #\` #\~)) prefix-boundary? (quote-boundary? earlier previous))])
                  (cond
                    [(and (char=? c #\') (char=? previous #\~) boundary?)
                     (let ([e (nested-template-end k)]) (and e (loop e stack #\' #\' #f)))]
                    [(and (char=? c #\') (or boundary? (and (char=? previous #\!) (or (control? earlier) (char=? earlier #\<)))))
                     (let* ([e (run-end k #\')] [r (string-rest-end e (fx- e k))]) (and r (loop r stack #\' #\' #f)))]
                    [(and (char=? c #\;) (pair? stack) (control? previous))
                     (loop (line-end k) stack #\space #\space #f)]
                    [(opener? c) (loop (fx+ k 1) (cons c stack) previous c boundary?)]
                    [(closer? c)
                     (and (pair? stack) (char=? (car stack) (shape-of c))
                          (if (null? (cdr stack)) (fx+ k 1) (loop (fx+ k 1) (cdr stack) previous c boundary?)))]
                    [else (loop (fx+ k 1) stack previous c boundary?)])))))

        (define (template-quoted-end k fence)
          (let loop ([k k])
            (look! k)
            (cond
              [(fx= k n) (more k) #f]
              [(char=? (string-ref text k) #\\) (let ([e (escape-end k)]) (and e (loop e)))]
              [(char=? (string-ref text k) #\')
               (if (fx= fence 1)
                   (fx+ k 1)
                   (let ([e (run-end k #\')]) (if (fx>= (fx- e k) fence) e (loop e))))]
              [(char=? (string-ref text k) #\,)
               (let* ([k (fx+ k 1)] [c (at k)])
                 (cond
                   [(not c) (more k) #f]
                   [(char=? c #\,) (loop (fx+ k 1))]
                   [(memv c '(#\space #\tab #\newline #\return)) (loop k)]
                   [(char=? c #\')
                    (if (fx= fence 1)
                        (loop k)
                        (let* ([e (run-end k #\')] [run (fx- e k)])
                          (if (fx>= run fence) e (let ([r (string-rest-end e run)]) (and r (loop r))))))]
                   [else (let ([e (embed-end k)]) (and e (loop e)))]))]
              [else (loop (fx+ k 1))])))

        ;; #f where ~ is a prefix of an empty or multiline string, or the
        ;; text is no template.
        (define (template-end i)
          (let* ([j (run-end i #\')] [fence (fx- j i)])
            (cond
              [(and (fx= fence 2) (empty-after-pair? j)) #f]
              [(and (fx>= fence 3) (let skip ([k j]) (if (space? k) (skip (fx+ k 1)) (line-break? k)))) #f]
              [else (template-quoted-end j fence)])))

        ;; An angle bracket followed by a blank is a name, such as the
        ;; operator in (< n 1), unless a > closes it as a tag group before
        ;; a bracket does.
        (define (angle-name-end i)
          (let ([k (if (at? (fx+ i 1) #\=) (fx+ i 2) (fx+ i 1))])
            (and (or (fx= k n) (let ([c (string-ref text k)]) (or (control? c) (memv c '(#\] #\))))))
                 (let loop ([j k] [quoted? #f] [escaped? #f] [comment? #f] [boundary? #t])
                   (look! j)
                   (if (fx= j n)
                       (begin (more j) k)
                       (let ([c (string-ref text j)])
                         (cond
                           [comment? (loop (fx+ j 1) #f #f (not (char=? c #\newline)) boundary?)]
                           [quoted?
                            (cond
                              [escaped? (loop (fx+ j 1) #t #f #f boundary?)]
                              [(char=? c #\\) (loop (fx+ j 1) #t #t #f boundary?)]
                              [else (loop (fx+ j 1) (not (char=? c #\')) #f #f boundary?)])]
                           [(and (char=? c #\') boundary?) (loop (fx+ j 1) #t #f #f #f)]
                           [(and (char=? c #\;) boundary?) (loop (fx+ j 1) #f #f #t #f)]
                           [(char=? c #\>) #f]
                           [(or (opener? c) (closer? c) (char=? c #\<)) k]
                           [else (loop (fx+ j 1) #f #f #f (control? c))])))))))

        (define (name-end i stop?)
          (let loop ([j i]) (if (or (fx= j n) (stop? (string-ref text j))) j (loop (fx+ j 1)))))

        (define (word-stop? c) (or (char-whitespace? c) (memv c '(#\, #\{ #\} #\[ #\] #\( #\)))))

        (define (tag-stop? c) (or (char-whitespace? c) (memv c '(#\, #\< #\> #\[ #\] #\{ #\} #\'))))

        (define (prefix-stop? c) (or (control? c) (memv c '(#\, #\< #\> #\[ #\] #\{ #\} #\( #\)))))

        ;; A bare key runs to the blank before its value. Brackets after
        ;; its first character are part of it, but a } that no { in the
        ;; key opened closes the map, so a map being typed, as {a}, keeps
        ;; its brackets paired.
        (define (key-end i)
          (let loop ([j (fx+ i 1)] [inner 0])
            (if (fx= j n)
                j
                (let ([c (string-ref text j)])
                  (cond
                    [(or (char-whitespace? c) (memv c '(#\, #\'))) j]
                    [(char=? c #\{) (loop (fx+ j 1) (fx+ inner 1))]
                    [(char=? c #\}) (if (fx= inner 0) j (loop (fx+ j 1) (fx- inner 1)))]
                    [else (loop (fx+ j 1) inner)])))))

        (define (with-slot f slot)
          (make-frame (frame-shape f) slot (frame-head? f) (frame-standalone? f) (frame-resume? f)))

        (define (headless frames)
          (if (and (pair? frames) (frame-head? (car frames)))
              (let ([f (car frames)])
                (cons (make-frame (frame-shape f) (frame-slot f) #f (frame-standalone? f) (frame-resume? f)) (cdr frames)))
              frames))

        (define (completed frames)
          (let ([frames (headless frames)])
            (if (and (pair? frames) (eqv? (frame-shape (car frames)) #\{))
                (cons (with-slot (car frames) (if (eq? (frame-slot (car frames)) 'key) 'value 'key)) (cdr frames))
                frames)))

        (define (record-lines! start end frames depth)
          (let loop ([k start])
            (when (fx< k end)
              (when (char=? (string-ref text k) #\newline)
                (line! (fx+ k 1) (make-state frames depth 'multiline (start-of start))))
              (loop (fx+ k 1)))))

        (define (string! start frames depth)
          (let-values ([(end open?) (string-end start)])
            (emit 'string start end depth open? #f)
            (record-lines! start end frames depth)
            end))

        (define (template! start frames depth)
          (let* ([j (run-end start #\')] [end (template-quoted-end j (fx- j start))])
            (if end
                (begin
                  (emit 'string start end depth #f #f)
                  (record-lines! start end frames depth)
                  end)
                (string! start frames depth))))

        (define (prefix! start end frames depth)
          (emit 'prefix start end depth #f #f)
          (if (at? end #\;)
              (let ([e (name-end end word-stop?)])
                (emit 'atom end e depth #f #f)
                (scan e (completed frames) depth))
              (scan end (headless frames) depth)))

        (define (close! i c frames depth)
          (let ([frames (if (and (pair? frames) (eqv? (frame-shape (car frames)) #\<)) (cdr frames) frames)])
            (if (null? frames)
                (begin (emit 'close i (fx+ i 1) 0 #f #f) (scan (fx+ i 1) frames 0))
                (let ([f (car frames)])
                  (emit 'close i (fx+ i 1) depth #f (not (char=? (frame-shape f) (shape-of c))))
                  (cond
                    [(frame-resume? f) (pointer-after-embed (fx+ i 1) (cdr frames) (fx- depth 1))]
                    [(frame-standalone? f) (scan (fx+ i 1) (cdr frames) (fx- depth 1))]
                    [else (scan (fx+ i 1) (completed (cdr frames)) (fx- depth 1))])))))

        (define (open! i c frames depth standalone? resume?)
          (emit 'open i (fx+ i 1) (fx+ depth 1) #f #f)
          (scan (fx+ i 1)
                (cons (make-frame c (and (char=? c #\{) 'key) (char=? c #\() standalone? resume?) (headless frames))
                (fx+ depth 1)))

        ;; Parentheses in a pointer's text are text while they pair, as
        ;; in /a(b)c; a comma before a form embeds the form.
        (define (pointer-text-end j)
          (let loop ([j j] [inner 0])
            (if (fx= j n)
                j
                (let ([c (string-ref text j)])
                  (cond
                    [(char=? c #\,) (if (at? (fx+ j 1) #\,) (loop (fx+ j 2) inner) j)]
                    [(or (char-whitespace? c) (memv c '(#\[ #\] #\}))) j]
                    [(char=? c #\/) (if (fx= inner 0) j (loop (fx+ j 1) inner))]
                    [(char=? c #\)) (if (fx= inner 0) j (loop (fx+ j 1) (fx- inner 1)))]
                    [(char=? c #\() (loop (fx+ j 1) (fx+ inner 1))]
                    [(char=? c #\~) (if (memv (at (fx+ j 1)) '(#\0 #\1)) (loop (fx+ j 2) inner) j)]
                    [(char=? c #\\) (if (memv (at (fx+ j 1)) '(#\{ #\} #\\)) (loop (fx+ j 2) inner) j)]
                    [else (loop (fx+ j 1) inner)])))))

        (define (pointer-end j)
          (let loop ([j j])
            (cond
              [(at? j #\/) (loop (fx+ j 1))]
              [(and (at? j #\,) (at? (fx+ j 1) #\,)) (loop (fx+ j 2))]
              [else (let ([e (pointer-text-end j)]) (if (fx> e j) (loop e) j))])))

        (define (embed-comma? j)
          (and (at? j #\,)
               (let ([c (at (fx+ j 1))])
                 (and c (not (char-whitespace? c)) (not (memv c '(#\/ #\] #\} #\))))))))

        (define (pointer! start j frames depth)
          (let ([e (pointer-end j)])
            (emit 'atom start e depth #f #f)
            (if (embed-comma? e)
                (embed! e frames depth)
                (scan e (completed frames) depth))))

        (define (embed! comma frames depth)
          (emit 'prefix comma (fx+ comma 1) depth #f #f)
          (let ([k (fx+ comma 1)])
            (let ([c (string-ref text k)])
              (cond
                [(opener? c) (open! k c frames depth #f #t)]
                [(char=? c #\')
                 (pointer-after-embed (string! k frames depth) frames depth)]
                [(and (char=? c #\~) (at? (fx+ k 1) #\') (template-end (fx+ k 1)))
                 (emit 'prefix k (fx+ k 1) depth #f #f)
                 (pointer-after-embed (template! (fx+ k 1) frames depth) frames depth)]
                [else
                 (let ([e (name-end k word-stop?)])
                   (emit 'atom k e depth #f #f)
                   (pointer-after-embed e frames depth))]))))

        (define (pointer-after-embed i frames depth)
          (let ([i (if (at? i #\,) (fx+ i 1) i)])
            (let ([e (pointer-end i)])
              (cond
                [(fx> e i) (pointer! i i frames depth)]
                [(embed-comma? i) (embed! i frames depth)]
                [else (scan i (completed frames) depth)]))))

        (define (top frames) (and (pair? frames) (car frames)))

        (define (scan i frames depth)
          (if (fx= i n)
              (make-state frames depth #f #f)
              (let ([c (string-ref text i)] [f (top frames)])
                (cond
                  [(char=? c #\newline)
                   (let ([frames (headless frames)])
                     (line! (fx+ i 1) (make-state frames depth #f #f))
                     (scan (fx+ i 1) frames depth))]
                  [(char-whitespace? c) (scan (fx+ i 1) frames depth)]
                  [(char=? c #\;)
                   (let ([e (line-end i)])
                     (emit 'comment i e depth #t #f)
                     (scan e frames depth))]
                  [(closer? c) (close! i c frames depth)]
                  [(char=? c #\') (scan (string! i frames depth) (completed frames) depth)]
                  [(and f (eqv? (frame-shape f) #\<)) (tag! i c frames depth)]
                  [(and f (eqv? (frame-shape f) #\{) (eq? (frame-slot f) 'key)) (key! i c frames depth)]
                  [else (value! i c frames depth)]))))

        (define (tag! i c frames depth)
          (cond
            [(char=? c #\>)
             (emit 'atom i (fx+ i 1) depth #f #f)
             (scan (fx+ i 1) (if (frame-standalone? (car frames)) (cdr frames) (completed (cdr frames))) depth)]
            [(char=? c #\!) (emit 'prefix i (fx+ i 1) depth #f #f) (scan (fx+ i 1) frames depth)]
            [(opener? c) (open! i c frames depth #f #f)]
            [(char=? c #\,) (scan (fx+ i 1) frames depth)]
            [else
             (let ([e (if (char=? c #\<) (fx+ i 1) (name-end i tag-stop?))])
               (emit 'atom i e depth #f #f)
               (scan e frames depth))]))

        (define (key! i c frames depth)
          (cond
            [(char=? c #\<) (tag-group! i frames depth #t)]
            [(char=? c #\[) (open! i c frames depth #t #f)]
            [(or (opener? c) (memv c '(#\\ #\` #\~ #\,))) (value! i c frames depth)]
            [else
             (let ([e (key-end i)])
               (emit 'atom i e depth #f #f)
               (scan e (completed frames) depth))]))

        (define (tag-group! i frames depth standalone?)
          (emit 'atom i (fx+ i 1) depth #f #f)
          (scan (fx+ i 1) (cons (make-frame #\< #f #f standalone? #f) (headless frames)) depth))

        (define (value! i c frames depth)
          (let ([head? (and (pair? frames) (frame-head? (car frames)))])
            (cond
              [(opener? c) (open! i c frames depth #f #f)]
              [(char=? c #\~)
               (if (and (at? (fx+ i 1) #\') (template-end (fx+ i 1)))
                   (begin
                     (emit 'prefix i (fx+ i 1) depth #f #f)
                     (scan (template! (fx+ i 1) frames depth) (completed frames) depth))
                   (prefix! i (fx+ i 1) frames depth))]
              [(memv c '(#\` #\\)) (prefix! i (fx+ i 1) frames depth)]
              [(char=? c #\,)
               (cond
                 [(at? (fx+ i 1) #\@) (prefix! i (fx+ i 2) frames depth)]
                 [(let ([d (at (fx+ i 1))]) (or (not d) (char-whitespace? d) (closer? d))) (scan (fx+ i 1) frames depth)]
                 [else (prefix! i (fx+ i 1) frames depth)])]
              [(char=? c #\#)
               (let ([e (name-end (fx+ i 1) prefix-stop?)])
                 (if (fx> e (fx+ i 1))
                     (begin (emit 'prefix i e depth #f #f) (scan e (headless frames) depth))
                     (begin (emit 'atom i e depth #f #f) (scan e (completed frames) depth))))]
              [(and (char=? c #\/) head?)
               (let ([e (name-end i (lambda (c) (or (word-stop? c) (char=? c #\'))))])
                 (emit 'atom i e depth #f #f)
                 (scan e (completed frames) depth))]
              [(char=? c #\/) (pointer! i (fx+ i 1) frames depth)]
              [(char=? c #\<)
               (cond
                 [(angle-name-end i)
                  => (lambda (e) (emit 'atom i e depth #f #f) (scan e (completed frames) depth))]
                 [head?
                  (let ([e (name-end (fx+ i 1) (lambda (c) (or (word-stop? c) (memv c '(#\' #\< #\>)))))])
                    (if (fx> e (fx+ i 1))
                        (begin (emit 'atom i e depth #f #f) (scan e (completed frames) depth))
                        (tag-group! i frames depth #f)))]
                 [else (tag-group! i frames depth #f)])]
              [else
               (let ([e (name-end i word-stop?)])
                 (emit 'atom i e depth #f #f)
                 (scan e (completed frames) depth))])))

        (let ([frames (state-frames state)] [depth (state-depth state)])
          (if (eq? (state-open state) 'multiline)
              (scan (string! 0 frames depth) (completed frames) depth)
              (scan 0 frames depth)))))))
