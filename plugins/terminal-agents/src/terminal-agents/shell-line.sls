#!tuna
(plugin (terminal-agents shell-line))

(define (%check-line who line)
  (unless (string? line)
    (assertion-violation who "not a string" line)))

;; A word begins with its first character or its first quote, so '' is a
;; word too. The second value is whether a & alone ends a command.
(define (%read-line line)
  (let ([n (string-length line)])
    (define (next-to? i . chars) (and (fx<= 0 i) (fx< i n) (memv (string-ref line i) chars)))
    (let loop ([i 0] [quote-open #f] [word #f] [words '()] [commands '()] [background? #f])
      (define (with-word) (if word (cons (list->string (reverse word)) words) words))
      (define (with-command) (let ([words (with-word)]) (if (null? words) commands (cons (reverse words) commands))))
      (if (fx= i n)
          (values (reverse (with-command)) background?)
          (let ([c (string-ref line i)] [next (fx+ i 1)])
            (cond
              [(eqv? c quote-open) (loop next #f word words commands background?)]
              [(and (char=? c #\\) (not (eqv? quote-open #\')) (fx< next n))
               (loop (fx+ i 2) quote-open (cons (string-ref line next) (or word '())) words commands background?)]
              [quote-open (loop next quote-open (cons c word) words commands background?)]
              [(memv c '(#\' #\")) (loop next c (or word '()) words commands background?)]
              [(memv c '(#\; #\& #\| #\( #\) #\` #\newline))
               (loop next #f #f '() (with-command)
                 (or background?
                     (and (char=? c #\&) (not (next-to? (fx- i 1) #\& #\> #\< #\|)) (not (next-to? next #\& #\>)))))]
              [(or (char-whitespace? c) (memv c '(#\< #\>))) (loop next #f #f (with-word) commands background?)]
              [else (loop next #f (cons c (or word '())) words commands background?)]))))))

(define (commands line)
  (%check-line 'terminal-agents/shell-line:commands line)
  (let-values ([(commands background?) (%read-line line)]) commands))

(define (%assignment? word)
  (let ([n (string-length word)])
    (let loop ([i 0])
      (and (fx< i n)
           (let ([c (string-ref word i)])
             (or (and (char=? c #\=) (fx> i 0))
                 (and (or (char-alphabetic? c) (char=? c #\_) (and (char-numeric? c) (fx> i 0))) (loop (fx+ i 1)))))))))

(define %before-a-program
  '("env" "sudo" "exec" "command" "time" "nohup" "nice" "npx" "pnpx" "bunx" "uvx" "while" "until" "if" "then" "else" "do" "!" "{"))

(define (%option? word) (and (fx> (string-length word) 0) (char=? (string-ref word 0) #\-)))

(define (%program words)
  (cond
    [(null? words) #f]
    [(or (%assignment? (car words)) (%option? (car words)) (member (path-last (car words)) %before-a-program)) (%program (cdr words))]
    [else (path-last (car words))]))

(define (programs line)
  (%check-line 'terminal-agents/shell-line:programs line)
  (filter values (map %program (commands line))))

(define (starts-with-setting? line)
  (%check-line 'terminal-agents/shell-line:starts-with-setting? line)
  (let ([commands (commands line)]) (and (pair? commands) (%assignment? (caar commands)))))

;; fg and %, with nothing after them, mean the job stopped last, as %+ and
;; %% do.
(define (job-brought-back line)
  (%check-line 'terminal-agents/shell-line:job-brought-back line)
  (let ([commands (commands line)])
    (and (pair? commands)
         (let ([words (car commands)])
           (cond
             [(string=? (car words) "fg") (if (null? (cdr words)) "%" (cadr words))]
             [(and (fx> (string-length (car words)) 0) (char=? (string-ref (car words) 0) #\%)) (car words)]
             [else #f])))))

;; After a line that starts a job in the background, takes one from the
;; shell's list or hides what it does, the numbers in use are not known.
(define (hides-jobs? line)
  (%check-line 'terminal-agents/shell-line:hides-jobs? line)
  (let-values ([(commands background?) (%read-line line)])
    (or background? (null? commands)
        (exists (lambda (program) (and (member program '("bg" "disown" "kill" "pkill" "killall")) #t)) (programs line)))))
