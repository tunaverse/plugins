(library (sql lexer)
  (export lex start-state state-open-start)
  (import (chezscheme) (sql scanner))

  ;; A state keeps where an open string or comment starts, not what is
  ;; inside it, so a resumed lex reads it whole.
  (define-record-type state
    (sealed #t)
    (fields open-start escape shapes depth))

  (define start-state (make-state #f #f '() 0))

  (define (closer open)
    (if (eq? open 'open) #\) #\]))

  ;; Where the parts of a quoted token meet: at each doubled quote, as
  ;; Emacs reads 'it''s' as two strings side by side.
  (define (parts text t)
    (let* ([start (token-start t)] [end (token-end t)]
           [quote-at (let loop ([i start]) (if (memv (string-ref text i) '(#\' #\" #\`)) i (loop (fx+ i 1))))]
           [q (string-ref text quote-at)]
           [last (if (token-closed? t) (fx- end 1) end)])
      (let loop ([i (fx+ quote-at 1)] [from start] [found '()])
        (cond
          [(fx>= i (fx- last 1)) (reverse (cons (cons from end) found))]
          [(and (char=? (string-ref text i) q) (char=? (string-ref text (fx+ i 1)) q))
           (loop (fx+ i 2) (fx+ i 1) (cons (cons from (fx+ i 1)) found))]
          [else (loop (fx+ i 1) from found)]))))

  ;; An E string's doubled quote stays inside it, since its second part
  ;; read alone would lose the backslash escapes.
  (define (split-string? text t continued?)
    (and (not continued?)
         (memq (token-type t) '(string quoted))
         (not (memv (string-ref text (token-start t)) '(#\e #\E #\$)))))

  ;; Text that is not the last may end inside a string or comment, which
  ;; the text after it decides, so the lex returns #f and the caller reads
  ;; more. It reads PostgreSQL's rules, and backquoted names, for every
  ;; SQL buffer.
  (define (lex text state start-of end-of last? emit! line-started!)
    (let ([n (string-length text)])
      (define (emit class start end depth open-ended? mismatched?)
        (emit! class (start-of start) (end-of end) depth open-ended? mismatched?))
      (define (flush-atom start end depth)
        (when start (emit 'atom start end depth #f #f)))
      (define (lines! from to line-state)
        (do ([i from (fx+ i 1)]) ((fx>= i to))
          (when (char=? (string-ref text i) #\newline)
            (line-started! (fx+ i 1) line-state))))
      (let loop ([i 0] [atom #f] [escape (state-escape state)] [shapes (state-shapes state)] [depth (state-depth state)])
        (if (fx= i n)
            (begin
              (flush-atom atom n depth)
              (make-state #f escape shapes depth))
            (let* ([continued? (escape-continued? escape)]
                   [t (next-token text i (if (char=? (string-ref text i) #\`) 'sqlite 'postgres) continued? #f)]
                   [type (token-type t)]
                   [end (token-end t)]
                   [next-escape (escape-state-after escape text t)])
              (cond
                [(not (or (token-closed? t) last?)) #f]
                [else
                 (case type
                   [(space)
                    (flush-atom atom i depth)
                    (do ([k i (fx+ k 1)]) ((fx= k end))
                      (when (char=? (string-ref text k) #\newline)
                        (line-started! (fx+ k 1) (make-state #f next-escape shapes depth))))
                    (loop end #f next-escape shapes depth)]
                   [(comment)
                    (flush-atom atom i depth)
                    (emit 'comment i end depth
                      (or (not (token-closed? t)) (char=? (string-ref text i) #\-)) #f)
                    (lines! i end (make-state (start-of i) escape shapes depth))
                    (loop end #f next-escape shapes depth)]
                   [(string quoted)
                    (flush-atom atom i depth)
                    (for-each
                      (lambda (part)
                        (emit 'string (car part) (cdr part) depth
                          (and (fx= (cdr part) end) (not (token-closed? t))) #f)
                        (lines! (car part) (cdr part) (make-state (start-of (car part)) escape shapes depth)))
                      (if (split-string? text t continued?) (parts text t) (list (cons i end))))
                    (loop end #f next-escape shapes depth)]
                   [(open open-bracket)
                    (flush-atom atom i depth)
                    (emit 'open i end (fx+ depth 1) #f #f)
                    (loop end #f next-escape (cons (closer type) shapes) (fx+ depth 1))]
                   [(close close-bracket)
                    (flush-atom atom i depth)
                    (if (null? shapes)
                        (begin
                          (emit 'close i end 0 #f #f)
                          (loop end #f next-escape shapes 0))
                        (begin
                          (emit 'close i end depth #f (not (char=? (string-ref text i) (car shapes))))
                          (loop end #f next-escape (cdr shapes) (fx- depth 1))))]
                   [(command)
                    (flush-atom atom i depth)
                    (emit 'atom i end depth #f #f)
                    (loop end #f next-escape shapes depth)]
                   [else (loop end (or atom i) next-escape shapes depth)])])))))))
