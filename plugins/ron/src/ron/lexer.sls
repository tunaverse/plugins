(library (ron lexer)
  (export lex start-state state-open-start)
  (import (chezscheme))

  ;; A frame is the document, a list, a map or a tag group the text holds
  ;; open. A map's frame, and the document's, knows whether a key or a
  ;; value comes next, since a bare key holds brackets and semicolons
  ;; that a value does not. A block, a container whose opening bracket
  ;; ends its line, reads each value to the end of its line, where a
  ;; packed or compact container reads words.
  (define-record-type frame
    (sealed #t)
    (fields shape slot block? standalone?))

  ;; The state at a line start: the frames open there, their bracket
  ;; depth, and the multiline string the line is inside, by the position
  ;; its text starts, as a resumed lex reads it whole.
  (define-record-type state
    (sealed #t)
    (fields frames depth open open-start))

  (define document (make-frame 'document 'key #t #f))

  (define start-state (make-state (list document) 0 #f #f))

  (define (control? c) (char<=? c #\space))

  (define (closer? c) (memv c '(#\] #\})))

  (define (opener? c) (memv c '(#\[ #\{)))

  ;; Text that is not the last may end inside a multiline string, which
  ;; the text after it decides, so the lex returns #f and the caller reads
  ;; more.
  (define (lex text state start-of end-of last? emit! line-started!)
    (define n (string-length text))
    (define (at? i c) (and (fx< i n) (char=? (string-ref text i) c)))
    (define (line-break? i) (or (fx>= i n) (memv (string-ref text i) '(#\newline #\return))))
    (define (space? i) (and (fx< i n) (memv (string-ref text i) '(#\space #\tab))))
    (call/1cc
      (lambda (return)
        (define (more i) (if last? i (return #f)))
        (define (emit class start end depth open-ended? mismatched?)
          (emit! class (start-of start) (end-of end) depth open-ended? mismatched?))
        (define (run-end i c) (let loop ([j i]) (if (at? j c) (loop (fx+ j 1)) j)))
        (define (line-end i) (let loop ([j i]) (if (or (fx= j n) (char=? (string-ref text j) #\newline)) j (loop (fx+ j 1)))))
        (define (skip-spaces i) (if (space? i) (skip-spaces (fx+ i 1)) i))

        (define (empty-after-pair? j)
          (or (fx= j n) (let ([c (string-ref text j)]) (or (control? c) (memv c '(#\, #\] #\} #\) #\>))))))

        (define (escaped-end k) (if (and (fx< (fx+ k 1) n) (not (char=? (string-ref text (fx+ k 1)) #\newline))) (fx+ k 2) (fx+ k 1)))

        (define (string-end i)
          (let* ([j (run-end i #\')] [fence (fx- j i)])
            (cond
              [(fx= fence 1)
               (let loop ([k j])
                 (cond
                   [(fx= k n) (values n #t)]
                   [(char=? (string-ref text k) #\newline) (values k #t)]
                   [(char=? (string-ref text k) #\') (values (fx+ k 1) #f)]
                   [(char=? (string-ref text k) #\\) (loop (escaped-end k))]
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
                   [(char=? (string-ref text k) #\\) (loop (escaped-end k))]
                   [else (loop (fx+ k 1))]))])))

        (define (multiline-opener? j)
          (let* ([k (skip-spaces j)] [k (if (at? k #\,) (skip-spaces (fx+ k 1)) k)])
            (line-break? k)))

        ;; A closing fence may be followed on its line by a comma, a closing
        ;; bracket or a comment.
        (define (multiline-end j fence)
          (let loop ([k (line-end j)])
            (if (fx= k n)
                (values (more n) #t)
                (let* ([s (skip-spaces (fx+ k 1))] [e (run-end s #\')])
                  (if (fx= (fx- e s) fence)
                      (let* ([t (skip-spaces e)] [t (if (at? t #\,) (skip-spaces (fx+ t 1)) t)])
                        (if (or (fx= t n) (memv (string-ref text t) '(#\newline #\return #\} #\] #\;)))
                            (values e #f)
                            (loop (line-end e))))
                      (loop (line-end e)))))))

        ;; A quoted word on a line read as one value: where it ends, as the
        ;; grammar's scanner skips it, so its brackets close nothing.
        (define (quoted-word-end i)
          (let* ([j (run-end i #\')] [fence (fx- j i)])
            (cond
              [(and (fx= fence 2) (empty-after-pair? j)) j]
              [(fx= fence 1)
               (let loop ([k j])
                 (cond
                   [(line-break? k) k]
                   [(char=? (string-ref text k) #\\) (if (line-break? (fx+ k 1)) (fx+ k 1) (loop (fx+ k 2)))]
                   [(char=? (string-ref text k) #\') (fx+ k 1)]
                   [else (loop (fx+ k 1))]))]
              [else
               (let loop ([k j])
                 (cond
                   [(line-break? k) k]
                   [(char=? (string-ref text k) #\\) (if (line-break? (fx+ k 1)) (fx+ k 1) (loop (fx+ k 2)))]
                   [(char=? (string-ref text k) #\')
                    (let ([e (run-end k #\')]) (if (fx>= (fx- e k) fence) e (loop e)))]
                   [else (loop (fx+ k 1))]))])))

        ;; A value that runs to its line's end, a closing bracket or a
        ;; comment after a blank, less trailing blanks and commas. A line
        ;; of a block list is one value only when none of its words starts
        ;; a container; its quoted words are skipped whole.
        (define (line-value-end i item?)
          (let loop ([j i] [after-space? #t] [end #f])
            (if (line-break? j)
                end
                (let ([c (string-ref text j)])
                  (cond
                    [(space? j) (loop (fx+ j 1) #t end)]
                    [(closer? c) end]
                    [(and item? after-space? (memv c '(#\{ #\[ #\<))) #f]
                    [(and item? after-space? (char=? c #\')) (let ([e (quoted-word-end j)]) (loop e #f e))]
                    [(and after-space? (char=? c #\;)) end]
                    [(char=? c #\,) (loop (fx+ j 1) #f end)]
                    [else (loop (fx+ j 1) #f (fx+ j 1))])))))

        ;; A bracket followed on its line by text but not by its closing
        ;; bracket opens a packed container, and one followed by its
        ;; closing bracket a compact one; one followed by nothing opens a
        ;; block.
        (define (block-opener? i)
          (let loop ([j (fx+ i 1)])
            (cond
              [(line-break? j) #t]
              [(space? j) (loop (fx+ j 1))]
              [else (char=? (string-ref text j) #\;)])))

        (define (name-end i stop?)
          (let loop ([j i]) (if (or (fx= j n) (stop? (string-ref text j))) j (loop (fx+ j 1)))))

        (define (word-stop? c) (or (char-whitespace? c) (memv c '(#\, #\{ #\} #\[ #\]))))

        (define (tag-stop? c) (or (char-whitespace? c) (memv c '(#\, #\< #\> #\[ #\] #\{ #\} #\'))))

        (define (prefix-stop? c) (or (control? c) (memv c '(#\, #\< #\> #\[ #\] #\{ #\} #\( #\)))))

        ;; A bare key runs to the blank before its value. Brackets after
        ;; its first character are part of it, but a } that no { in the
        ;; key opened closes the map, so a map being typed, as {a}, keeps
        ;; its brackets paired. A key holds no apostrophe, but a value read
        ;; alone from its start reads as a key, as an edit's text is read
        ;; when the question names another mode than the buffer's, so an
        ;; apostrophe in its first word stays text.
        (define (key-end i)
          (let loop ([j (fx+ i 1)] [inner 0])
            (if (fx= j n)
                j
                (let ([c (string-ref text j)])
                  (cond
                    [(or (char-whitespace? c) (char=? c #\,)) j]
                    [(char=? c #\{) (loop (fx+ j 1) (fx+ inner 1))]
                    [(char=? c #\}) (if (fx= inner 0) j (loop (fx+ j 1) (fx- inner 1)))]
                    [else (loop (fx+ j 1) inner)])))))

        (define (with-slot f slot) (make-frame (frame-shape f) slot (frame-block? f) (frame-standalone? f)))

        (define (map-frame? f) (memq (frame-shape f) '(#\{ document)))

        (define (completed frames)
          (let ([f (car frames)])
            (if (map-frame? f)
                (cons (with-slot f (if (eq? (frame-slot f) 'key) 'value 'key)) (cdr frames))
                frames)))

        ;; Each line of a map starts with a key.
        (define (line-frames frames)
          (let ([f (car frames)])
            (if (and (map-frame? f) (eq? (frame-slot f) 'value))
                (cons (with-slot f 'key) (cdr frames))
                frames)))

        (define (record-lines! start end frames depth)
          (let loop ([k start])
            (when (fx< k end)
              (when (char=? (string-ref text k) #\newline)
                (line-started! (fx+ k 1) (make-state frames depth 'multiline (start-of start))))
              (loop (fx+ k 1)))))

        (define (string! start frames depth)
          (let-values ([(end open?) (string-end start)])
            (emit 'string start end depth open? #f)
            (record-lines! start end frames depth)
            end))

        (define (close! i c frames depth)
          (let ([frames (if (eqv? (frame-shape (car frames)) #\<) (cdr frames) frames)])
            (if (eq? (frame-shape (car frames)) 'document)
                (begin (emit 'close i (fx+ i 1) 0 #f #f) (scan (fx+ i 1) frames 0 #f))
                (let ([f (car frames)])
                  (emit 'close i (fx+ i 1) depth #f (not (char=? (frame-shape f) (if (char=? c #\]) #\[ #\{))))
                  (scan (fx+ i 1) (if (frame-standalone? f) (cdr frames) (completed (cdr frames))) (fx- depth 1) #f)))))

        (define (open! i c frames depth standalone?)
          (emit 'open i (fx+ i 1) (fx+ depth 1) #f #f)
          (scan (fx+ i 1) (cons (make-frame c (and (char=? c #\{) 'key) (block-opener? i) standalone?) frames) (fx+ depth 1) #f))

        (define (atom! i e frames depth)
          (emit 'atom i e depth #f #f)
          (scan e (completed frames) depth #f))

        (define (tag-group! i frames depth standalone?)
          (emit 'atom i (fx+ i 1) depth #f #f)
          (scan (fx+ i 1) (cons (make-frame #\< #f #f standalone?) frames) depth #f))

        (define (scan i frames depth line-start?)
          (if (fx= i n)
              (make-state frames depth #f #f)
              (let ([c (string-ref text i)] [f (car frames)])
                (cond
                  [(char=? c #\newline)
                   (let ([frames (line-frames frames)])
                     (line-started! (fx+ i 1) (make-state frames depth #f #f))
                     (scan (fx+ i 1) frames depth #t))]
                  [(char-whitespace? c) (scan (fx+ i 1) frames depth line-start?)]
                  [(char=? c #\;)
                   (let ([e (line-end i)])
                     (emit 'comment i e depth #t #f)
                     (scan e frames depth line-start?))]
                  [(char=? c #\,) (scan (fx+ i 1) frames depth #f)]
                  [(closer? c) (close! i c frames depth)]
                  [(char=? c #\') (scan (string! i frames depth) (completed frames) depth #f)]
                  [(eqv? (frame-shape f) #\<) (tag! i c frames depth)]
                  [(and (map-frame? f) (eq? (frame-slot f) 'key)) (key! i c frames depth)]
                  [(and line-start? (eqv? (frame-shape f) #\[) (frame-block? f) (not (memv c '(#\{ #\[ #\< #\#))) (line-value-end i #t))
                   => (lambda (e) (atom! i e frames depth))]
                  [else (value! i c frames depth (and (map-frame? f) (frame-block? f)))]))))

        (define (tag! i c frames depth)
          (cond
            [(char=? c #\>)
             (emit 'atom i (fx+ i 1) depth #f #f)
             (scan (fx+ i 1) (if (frame-standalone? (car frames)) (cdr frames) (completed (cdr frames))) depth #f)]
            [(char=? c #\!) (emit 'prefix i (fx+ i 1) depth #f #f) (scan (fx+ i 1) frames depth #f)]
            [(opener? c) (open! i c frames depth #f)]
            [else
             (let ([e (if (char=? c #\<) (fx+ i 1) (name-end i tag-stop?))])
               (emit 'atom i e depth #f #f)
               (scan e frames depth #f))]))

        (define (key! i c frames depth)
          (cond
            [(char=? c #\<) (tag-group! i frames depth #t)]
            [(opener? c) (open! i c frames depth #f)]
            [else (atom! i (key-end i) frames depth)]))

        (define (value! i c frames depth line-value?)
          (cond
            [(opener? c) (open! i c frames depth #f)]
            [(char=? c #\<) (tag-group! i frames depth #f)]
            [(and (char=? c #\#) (fx> (name-end (fx+ i 1) prefix-stop?) (fx+ i 1)))
             (let ([e (name-end (fx+ i 1) prefix-stop?)])
               (emit 'prefix i e depth #f #f)
               (let ([j (skip-spaces e)])
                 (if (or (line-break? j) (memv (string-ref text j) '(#\; #\, #\' #\{ #\[ #\] #\} #\<)))
                     (scan j frames depth #f)
                     (value! j (string-ref text j) frames depth #f))))]
            [line-value? (atom! i (or (line-value-end i #f) (fx+ i 1)) frames depth)]
            [else (atom! i (name-end i word-stop?) frames depth)]))

        (let ([frames (state-frames state)] [depth (state-depth state)])
          (if (eq? (state-open state) 'multiline)
              (scan (string! 0 frames depth) (completed frames) depth #f)
              (scan 0 frames depth #t)))))))
