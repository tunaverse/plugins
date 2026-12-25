(library (at-syntax lexer)
  (export lex state-open-start header-limit make-header header-command)
  (import (chezscheme))

  ;; How many of a text's first characters its header is looked for in.
  (define header-limit 1000)

  (define-record-type header
    (sealed #t)
    (fields command page? pieces))

  ;; In @@a{b}{c} the form @a{b} is another's command, so its frames count in
  ;; pending the forms that still want their arguments and body.
  (define-record-type frame
    (sealed #t)
    (fields kind closer opening command then pending))

  ;; A lex cannot start inside a string or comment, so a line that is inside
  ;; one is read again from open-start, where it starts.
  (define-record-type state
    (sealed #t)
    (fields frames depth open-start))

  (define code-frame (make-frame 'code #f #f #f 'end 0))

  (define prefixes '("'" "`" ",@" "," "#'" "#`" "#,@" "#,"))

  (define (mirror c)
    (case c
      [(#\() #\)] [(#\)) #\(]
      [(#\[) #\]] [(#\]) #\[]
      [(#\{) #\}] [(#\}) #\{]
      [(#\<) #\>] [(#\>) #\<]
      [else c]))

  (define (closing-for opening)
    (list->string (map mirror (reverse (string->list opening)))))

  (define (delimiter-char? c command)
    (and (char<? c #\delete)
         (not (char-alphabetic? c))
         (not (char-numeric? c))
         (not (char-whitespace? c))
         (not (char=? c #\@))
         (not (char=? c command))))

  (define (command-delimiter? c)
    (or (char-whitespace? c)
        (and (memv c '(#\( #\) #\[ #\] #\{ #\} #\" #\' #\` #\, #\; #\|)) #t)))

  ;; A chunk that is not last may end inside a token or comment the text
  ;; after it ends, so the lex returns #f and the caller reads more. Text
  ;; being edited is often broken, so nothing raises. A line start before
  ;; the end of the header has no state, as the lines after it can make
  ;; the ones before it no header.
  (define (lex text state header read-scheme last? start-of emit! line-started!)
    (define n (string-length text))
    (define command (header-command header))
    (define top-command (string command))
    (define comment #f)
    (define comment-start 0)

    (define (at i) (string-ref text i))

    (define (is? i c) (and (fx< i n) (char=? (at i) c)))

    (define (text-at? i s)
      (let ([m (string-length s)])
        (and (fx<= (fx+ i m) n)
             (let loop ([j 0])
               (or (fx= j m) (and (char=? (at (fx+ i j)) (string-ref s j)) (loop (fx+ j 1))))))))

    (define (line-end i)
      (if (or (fx= i n) (char=? (at i) #\newline)) i (line-end (fx+ i 1))))

    (define (emit class start end depth open-ended? mismatched? role)
      (unless comment (emit! class start end depth open-ended? mismatched? role)))

    (define (newline! i frames depth restart)
      (line-started! (fx+ i 1) (and frames (or comment (make-state frames depth (and restart (start-of restart)))))))

    (define (lines! start end frames depth restart)
      (do ([i start (fx+ i 1)]) ((fx= i end))
        (when (char=? (at i) #\newline) (newline! i frames depth restart))))

    (define (text-context? frames)
      (or (null? frames) (and (memq (frame-kind (car frames)) '(body brace)) #t)))

    (define (body-opening i)
      (cond
        [(is? i #\{) "{"]
        [(is? i #\|)
         (let loop ([j (fx+ i 1)])
           (cond
             [(fx= j n) #f]
             [(char=? (at j) #\{) (substring text i (fx+ j 1))]
             [(delimiter-char? (at j) command) (loop (fx+ j 1))]
             [else #f]))]
        [else #f]))

    (call/1cc
      (lambda (return)
        (define (whole end)
          (when (and (fx= end n) (not last?)) (return #f)))

        (define (scan i frames depth)
          (cond
            [(fx= i n) (finish frames depth)]
            [(text-context? frames) (text-step i frames depth)]
            [else (code-step i frames depth)]))

        (define (finish frames depth)
          (cond
            [(not comment) (make-state frames depth #f)]
            [last?
             (let ([outer comment])
               (set! comment #f)
               (emit 'comment comment-start n (state-depth outer) #t #f 'comment)
               outer)]
            [else #f]))

        (define (text-step i frames depth)
          (let* ([c (at i)]
                 [f (and (pair? frames) (car frames))]
                 [command-text (if f (frame-command f) top-command)])
            (cond
              [(char=? c #\newline)
               (newline! i frames depth #f)
               (scan (fx+ i 1) frames depth)]
              [(and f (text-at? i (frame-opening f)))
               (let ([end (fx+ i (string-length (frame-opening f)))])
                 (emit 'open i end (fx+ depth 1) #f #f 'bracket)
                 (scan end (cons (make-frame 'brace (frame-closer f) (frame-opening f) (frame-command f) 'end 0) frames)
                       (fx+ depth 1)))]
              [(and f (text-at? i (frame-closer f)))
               (let ([end (fx+ i (string-length (frame-closer f)))])
                 (emit 'close i end depth #f #f 'bracket)
                 (cond
                   [(eq? (frame-kind f) 'brace)
                    (scan end (cdr frames) (fx- depth 1))]
                   [else (closed f end (cdr frames) (fx- depth 1))]))]
              [(text-at? i command-text)
               (parse-form i (fx+ i (fx- (string-length command-text) 1)) frames depth)]
              [(char-whitespace? c) (scan (fx+ i 1) frames depth)]
              [else
               (let word ([j (fx+ i 1)])
                 (if (or (fx= j n)
                         (char-whitespace? (at j))
                         (and f (or (text-at? j (frame-opening f)) (text-at? j (frame-closer f))))
                         (text-at? j command-text))
                     (begin
                       (emit 'atom i j depth #f #f 'text)
                       (scan j frames depth))
                     (word (fx+ j 1))))])))

        (define (code-step i frames depth)
          (let ([c (at i)] [f (car frames)])
            (cond
              [(char=? c #\newline)
               (newline! i frames depth #f)
               (scan (fx+ i 1) frames depth)]
              [(char-whitespace? c) (scan (fx+ i 1) frames depth)]
              [(char=? c command) (parse-form i i frames depth)]
              [(and (char=? c #\|) (eq? (frame-kind f) 'escape)) (close i (fx+ i 1) frames depth)]
              [(and (char=? c #\]) (eq? (frame-kind f) 'args)) (close i (fx+ i 1) frames depth)]
              [else (token i frames depth)])))

        (define (close start end frames depth)
          (let ([f (car frames)])
            (cond
              [(eq? (frame-kind f) 'code)
               (emit 'close start end 0 #f #f 'bracket)
               (scan end frames depth)]
              [else
               (emit 'close start end depth #f (not (eqv? (at (fx- end 1)) (frame-closer f))) 'bracket)
               (closed f end (cdr frames) (fx- depth 1))])))

        (define (closed f i frames depth)
          (case (frame-then f)
            [(args) (args-stage i (frame-pending f) frames depth)]
            [(body) (body-stage i (frame-pending f) frames depth)]
            [(end) (end-stage i (frame-pending f) frames depth)]
            [(comment)
             (set! comment #f)
             (emit 'comment comment-start i depth #f #f 'comment)
             (scan i frames depth)]))

        (define (open-list start end closer then pending frames depth)
          (emit 'open start end (fx+ depth 1) #f #f 'bracket)
          (scan end (cons (make-frame 'list closer #f #f then pending) frames) (fx+ depth 1)))

        (define (closer-of opening)
          (case opening [(#\() #\)] [(#\[) #\]] [else #\}]))

        ;; A Scheme reader takes an escape's closing bar as the start of a
        ;; |...| symbol and reads on to the next, so it is given the text
        ;; before the bar. A blank ends that text too, or each word after an
        ;; unclosed @| would copy the rest of the page.
        (define (read-in-escape i)
          (let ([stop (let loop ([j i])
                        (if (or (fx= j n) (char=? (at j) #\|) (char-whitespace? (at j))) j (loop (fx+ j 1))))])
            (let-values ([(kind start end open-ended?) (read-scheme (substring text i stop) 0)])
              (values kind (fx+ i start) (fx+ i end) open-ended?))))

        (define (token i frames depth)
          (let-values ([(kind start end open-ended?)
                        ;; A string, a # form or a comment may hold a bar or a blank.
                        (if (and (eq? (frame-kind (car frames)) 'escape) (not (memv (at i) '(#\" #\# #\;))))
                            (read-in-escape i)
                            (read-scheme text i))])
            (whole end)
            (case kind
              [(#f) (scan n frames depth)]
              [(open) (open-list start end (closer-of (at (fx- end 1))) 'end 0 frames depth)]
              [(close) (close start end frames depth)]
              [(prefix)
               (emit 'prefix start end depth #f #f 'prefix)
               (scan end frames depth)]
              [(string)
               (emit 'string start end depth open-ended? #f 'string)
               (lines! start end frames depth start)
               (scan end frames depth)]
              [(line-comment block-comment datum-comment directive)
               (emit 'comment start end depth open-ended? #f 'comment)
               (lines! start end frames depth start)
               (scan end frames depth)]
              [else
               ;; A bar ends a # form's symbol in an escape, as in @|#t|.
               (let ([cut (if (eq? (frame-kind (car frames)) 'escape)
                              (let bar ([j (fx+ start 1)])
                                (cond [(fx= j end) end] [(char=? (at j) #\|) j] [else (bar (fx+ j 1))]))
                              end)])
                 (emit 'atom start cut depth (and open-ended? (fx= cut end)) #f 'code)
                 (lines! start cut frames depth start)
                 (scan cut frames depth))])))

        (define (parse-form start at frames depth)
          (let ([j (fx+ at 1)])
            (if (is? j #\;)
                (comment-form start j frames depth)
                (begin
                  (emit 'prefix start j depth #f #f 'command)
                  ;; In a body, a bar right after the command character is
                  ;; an escape even where a brace follows it.
                  (if (and (text-context? frames) (is? j #\|))
                      (escape j 0 frames depth)
                      (prefixed j start 0 frames depth))))))

        (define (comment-form start semicolon frames depth)
          (let ([opening (body-opening (fx+ semicolon 1))])
            (cond
              [(not opening)
               (let ([end (line-end semicolon)])
                 (emit 'comment start end depth #t #f 'comment)
                 (scan end frames depth))]
              [else
               (let ([then (if comment 'end 'comment)])
                 (unless comment
                   (set! comment (make-state frames depth (start-of start)))
                   (set! comment-start start))
                 (open-body (fx+ semicolon 1) opening then 0 frames depth))])))

        ;; restart is where the whole form starts, which a lex resumed
        ;; inside one of its strings reads from.
        (define (prefixed i restart pending frames depth)
          (cond
            [(find (lambda (s) (text-at? i s)) prefixes)
             => (lambda (s)
                  (let ([end (fx+ i (string-length s))])
                    (emit 'prefix i end depth #f #f 'prefix)
                    (prefixed end restart pending frames depth)))]
            [else (command-part i restart pending frames depth)]))

        (define (command-part i restart pending frames depth)
          (cond
            [(body-opening i) (body-stage i pending frames depth)]
            [(is? i #\[) (args-stage i pending frames depth)]
            [(is? i #\|) (escape i pending frames depth)]
            [(is? i command)
             (emit 'prefix i (fx+ i 1) depth #f #f 'command)
             (prefixed (fx+ i 1) restart (fx+ pending 1) frames depth)]
            [(or (fx= i n) (char-whitespace? (at i)) (memv (at i) '(#\) #\] #\} #\;)))
             (scan i frames depth)]
            [else (command-datum i restart pending frames depth)]))

        (define (command-datum i restart pending frames depth)
          (let ([end (let loop ([k (if (text-at? i "#\\") (fxmin n (fx+ i 3)) i)])
                       (if (or (fx= k n) (command-delimiter? (at k))) k (loop (fx+ k 1))))])
            (if (or (memv (at i) '(#\( #\"))
                    (and (char=? (at i) #\#) (fx< end n) (memv (at end) '(#\( #\[ #\{ #\"))))
                (let-values ([(kind start end open-ended?) (read-scheme text i)])
                  (whole end)
                  (case kind
                    [(open) (open-list start end (closer-of (at (fx- end 1))) 'args pending frames depth)]
                    [else
                     (emit (if (eq? kind 'string) 'string 'atom) start end depth open-ended? #f
                           (if (eq? kind 'string) 'string 'command))
                     (lines! start end frames depth restart)
                     (args-stage end pending frames depth)]))
                ;; The Scheme reader says where the name ends, since Chez's
                ;; ends a symbol at # and Racket's does not.
                (let-values ([(kind start length open-ended?) (read-scheme (substring text i end) 0)])
                  (let ([end (fx+ i (fxmax length 1))])
                    (emit 'atom i end depth #f #f 'command)
                    (lines! i end frames depth restart)
                    (args-stage end pending frames depth))))))

        (define (escape i pending frames depth)
          (emit 'open i (fx+ i 1) (fx+ depth 1) #f #f 'bracket)
          (scan (fx+ i 1) (cons (make-frame 'escape #\| #f #f 'end pending) frames) (fx+ depth 1)))

        (define (args-stage i pending frames depth)
          (cond
            [(is? i #\[)
             (emit 'open i (fx+ i 1) (fx+ depth 1) #f #f 'bracket)
             (scan (fx+ i 1) (cons (make-frame 'args #\] #f #f 'body pending) frames) (fx+ depth 1))]
            [else (body-stage i pending frames depth)]))

        (define (body-stage i pending frames depth)
          (cond
            [(body-opening i) => (lambda (opening) (open-body i opening 'end pending frames depth))]
            [else (end-stage i pending frames depth)]))

        (define (end-stage i pending frames depth)
          (if (fx> pending 0)
              (args-stage i (fx- pending 1) frames depth)
              (scan i frames depth)))

        (define (open-body i opening then pending frames depth)
          (let* ([end (fx+ i (string-length opening))]
                 [prefix (substring opening 0 (fx- (string-length opening) 1))])
            (emit 'open i end (fx+ depth 1) #f #f 'bracket)
            (scan end
                  (cons (make-frame 'body (closing-for opening) opening (string-append prefix top-command) then pending)
                        frames)
                  (fx+ depth 1))))

        (cond
          [(eq? state 'fragment)
           (let ([opening (body-opening 0)])
             (if opening
                 (open-body 0 opening 'end 0 '() 0)
                 (scan 0 (list code-frame) 0)))]
          [state (scan 0 (state-frames state) (state-depth state))]
          [else
           (let ([frames (if (header-page? header) '() (list code-frame))])
             (let pieces ([rest (header-pieces header)] [i 0])
               (cond
                 [(pair? rest)
                  (let-values ([(start end role) (apply values (car rest))])
                    (when (fx> end n) (return #f))
                    (lines! i start #f 0 #f)
                    (emit (if (eq? role 'comment) 'comment 'atom) start end 0 (eq? role 'comment) #f role)
                    (pieces (cdr rest) end))]
                 [else (scan i frames 0)])))])))))
