#!tuna
(plugin sexp)
(import (syntax) (indentation) (editing) (buffers) (document) (views) (modes) (commands) (keys) (tables) (hooks))

(define (%check-count who n)
  (unless (and (integer? n) (exact? n))
    (assertion-violation who "not an exact integer" n)))

(define (%has-lexer? buffer) (and (syntax:lexer (modes:major-mode buffer)) #t))

(define (%check-lexer who buffer)
  (unless (%has-lexer? buffer)
    (error who "the mode has no lexer")))

(define (%class? lexeme class) (eq? (syntax:lexeme-class lexeme) class))

;; A comment holds no sexps, so a cursor in one moves as from its start.
(define (%code-position buffer p)
  (let ([l (syntax:string-or-comment-at buffer p)])
    (if (and l (%class? l (syntax:class comment))) (syntax:lexeme-start l) p)))

(define (%inside-message buffer p)
  (let ([l (syntax:string-or-comment-at buffer p)])
    (and l (if (%class? l (syntax:class string)) "in a string" "in a comment"))))

(define %unbalancing "the brackets would not balance")

(define %unbalanced-region "the region is not balanced")

(define (%escape-at? buffer escape q) (eqv? (document:token (buffers:document buffer) q) escape))

;; An escaped character, as the ( of #\(, is text only while it follows its
;; escape, so a bracket put or a kill cut inside the literal frees it.
(define (%literal-at buffer p)
  (let ([escape (syntax:mode-escape (modes:major-mode buffer))] [l (syntax:lexeme-at buffer p)])
    (and escape l (%class? l (syntax:class atom))
         (let ([start (syntax:lexeme-start l)])
           (or (and (fx= p (fx+ start 1)) (%escape-at? buffer escape p))
               (let odd-before? ([q (fx- p 1)] [odd? #f])
                 (if (and (fx>= q start) (%escape-at? buffer escape q))
                     (odd-before? (fx- q 1) (not odd?))
                     odd?))))
         l)))

(define (%line-comment-at buffer p)
  (let ([l (syntax:string-or-comment-at buffer p)])
    (and l (%class? l (syntax:class comment)) (syntax:lexeme-open-ended? l) l)))

(define (%sound? doc lexemes)
  (define (spans-lines? l)
    (let loop ([q (syntax:lexeme-start l)])
      (and (fx< q (syntax:lexeme-end l)) (or (eqv? (document:token doc q) #\newline) (loop (fx+ q 1))))))
  (let loop ([ls lexemes] [depth 0])
    (if (null? ls)
        (fx= depth 0)
        (let ([l (car ls)])
          (cond
            [(%class? l (syntax:class open)) (loop (cdr ls) (fx+ depth 1))]
            [(%class? l (syntax:class close))
             (and (fx> depth 0) (not (syntax:lexeme-mismatched? l)) (loop (cdr ls) (fx- depth 1)))]
            [(and (syntax:lexeme-open-ended? l) (or (not (%class? l (syntax:class comment))) (spans-lines? l))) #f]
            [else (loop (cdr ls) depth)])))))

;; A lexeme left open on the text's last line takes in what follows the text
;; there, though the text alone reads as whole.
(define (%ends-open? doc lexemes)
  (and (pair? lexemes)
       (let ([l (car (last-pair lexemes))])
         (and (syntax:lexeme-open-ended? l)
              (let loop ([q (syntax:lexeme-end l)])
                (or (fx>= q (document:length doc))
                    (and (not (eqv? (document:token doc q) #\newline)) (loop (fx+ q 1)))))))))

(define (%around buffer from to)
  (let-values ([(start first-end) (syntax:form-range buffer from)]
               [(last-start end) (syntax:form-range buffer to)])
    (values (fxmin start from) (fxmax to (fxmin end (fx- (document:length (buffers:document buffer)) 1))))))

(define (%stays-sound buffer doc from to text)
  (let* ([lex (lambda (doc) (vector->list ((syntax:lexer (modes:major-mode buffer)) doc)))]
         [old (lex doc)])
    (if (not (%sound? doc old))
        'unsound
        (let* ([new-doc (document:replace doc from to (document:from-datum text))]
               [new (lex new-doc)])
          (and (%sound? new-doc new) (or (%ends-open? doc old) (not (%ends-open? new-doc new))))))))

;; The mode's lexer reads the whole of the forms around the edit, since
;; syntax:balanced? misses an edit that changes where a symbol, comment or
;; string ends, as one inside \x41; or |a b| does. Where those forms are not
;; sound alone, the whole text is read, and one already unbalanced is not
;; held to it.
(define (%balanced? buffer from to text)
  (let*-values ([(doc) (buffers:document buffer)]
                [(start end) (%around buffer from to)]
                [(around) (%stays-sound buffer (document:slice doc start end) (fx- from start) (fx- to start) text)])
    (if (eq? around 'unsound)
        (and (%stays-sound buffer doc from to text) #t)
        around)))

(define (%edited-text buffer from to edits)
  (let ([doc (buffers:document buffer)])
    (let loop ([edits (list-sort (lambda (x y) (fx< (car x) (car y))) edits)] [q from] [parts '()])
      (if (null? edits)
          (apply string-append (reverse (cons (buffers:text-between doc q to) parts)))
          (let ([e (car edits)])
            (loop (cdr edits) (cadr e) (cons* (caddr e) (buffers:text-between doc q (car e)) parts)))))))

;; `from` to `to` must hold whole every list and string the plan's edits
;; change, as syntax:balanced? judges a bracket with its partner outside
;; the range lost.
(define (%checked buffer from to plan)
  (let* ([edits (car plan)]
         [from (fold-left (lambda (q e) (fxmin q (car e))) from edits)]
         [to (fold-left (lambda (q e) (fxmax q (cadr e))) to edits)])
    (if (%balanced? buffer from to (%edited-text buffer from to edits)) plan %unbalancing)))

(define (%sexp-start buffer end) (syntax:sexp-before buffer end))

(define (%sexp-head buffer start end)
  (find (lambda (l) (not (or (%class? l (syntax:class prefix)) (%class? l (syntax:class comment)))))
        (syntax:lexemes buffer start end)))

(define (%list-sexp? buffer start end)
  (let ([head (%sexp-head buffer start end)])
    (and head (%class? head (syntax:class open)) head)))

(define (%sexps-from buffer p n)
  (let loop ([p (%code-position buffer p)] [n n])
    (cond
      [(= n 0) (values p 0)]
      [(> n 0) (let ([e (syntax:sexp-after buffer p)]) (if e (loop e (- n 1)) (values p n)))]
      [else (let ([s (syntax:sexp-before buffer p)]) (if s (loop s (+ n 1)) (values p n)))])))

(define (%sexp-target buffer p n)
  (let-values ([(q left) (%sexps-from buffer p n)])
    (if (= left n) p q)))

(define (%sexp-end buffer p n)
  (let-values ([(q left) (%sexps-from buffer p n)])
    (and (= left 0) q)))

(define (%next-sexp-message n) (if (> n 0) "no next sexp" "no previous sexp"))

(define (%move who n target message)
  (%check-count who n)
  (let* ([view (views:command-view who)] [b (views:buffer view)])
    (%check-lexer who b)
    (editing:move-cursors! who view n
      (lambda (c doc lo hi) (values (target b (views:cursor-point c)) #f))
      message)))

(commands:define-command (forward [n (commands:prefix-number)])
  "Moves each cursor to the end of the Nth sexp after it."
  (%move 'sexp:forward n (lambda (b p) (%sexp-target b p n)) %next-sexp-message))

(commands:define-command (backward [n (commands:prefix-number)])
  "Moves each cursor to the start of the Nth sexp before it."
  (%move 'sexp:backward (- n) (lambda (b p) (%sexp-target b p (- n))) %next-sexp-message))

(define (%lists-from buffer p n)
  (let loop ([p (%code-position buffer p)] [n n] [moved #f])
    (cond
      [(= n 0) moved]
      [(> n 0)
       (let ([e (syntax:sexp-after buffer p)])
         (cond
           [(not e) moved]
           [(%list-sexp? buffer (%sexp-start buffer e) e) (loop e (- n 1) e)]
           [else (loop e n moved)]))]
      [else
       (let ([s (syntax:sexp-before buffer p)])
         (cond
           [(not s) moved]
           [(%list-sexp? buffer s (syntax:sexp-after buffer s))
            => (lambda (open) (loop s (+ n 1) (syntax:lexeme-start open)))]
           [else (loop s n moved)]))])))

(define (%next-list-message n) (if (> n 0) "no next list" "no previous list"))

(commands:define-command (forward-list [n (commands:prefix-number)])
  "Moves each cursor to the end of the Nth list after it, among the sexps of the list holding it."
  (%move 'sexp:forward-list n (lambda (b p) (or (%lists-from b p n) p)) %next-list-message))

(commands:define-command (backward-list [n (commands:prefix-number)])
  "Moves each cursor to the opening bracket of the Nth list before it."
  (%move 'sexp:backward-list (- n) (lambda (b p) (or (%lists-from b p (- n)) p)) %next-list-message))

(define (%list-end buffer open) (syntax:sexp-after buffer (syntax:lexeme-start open)))

(define (%up-from buffer p n backward?)
  (let* ([in (syntax:string-or-comment-at buffer p)]
         [string? (and in (%class? in (syntax:class string)))])
    (let loop ([p (cond [(not string?) (%code-position buffer p)] [backward? (syntax:lexeme-start in)] [else (syntax:lexeme-end in)])]
               [n (if string? (- n 1) n)])
      (let ([openings (syntax:openings buffer p)])
        (if (or (= n 0) (null? openings))
            p
            (let ([open (car (last-pair openings))])
              (loop (if backward? (syntax:lexeme-start open) (or (%list-end buffer open) p)) (- n 1))))))))

(commands:define-command (up-list [n (commands:prefix-number)])
  "Moves each cursor out of N lists, to the end of the Nth list holding it."
  (%move 'sexp:up-list n (lambda (b p) (%up-from b p n #f)) "at top level"))

(commands:define-command (backward-up-list [n (commands:prefix-number)])
  "Moves each cursor back out of N lists, to the opening bracket of the Nth list holding it."
  (%move 'sexp:backward-up-list n (lambda (b p) (%up-from b p n #t)) "at top level"))

(define (%down-from buffer p n)
  (let loop ([p p] [n n])
    (cond
      [(= n 0) p]
      [(> n 0)
       (let next ([q p])
         (let ([e (syntax:sexp-after buffer q)])
           (cond
             [(not e) p]
             [(%list-sexp? buffer (%sexp-start buffer e) e) => (lambda (open) (loop (syntax:lexeme-end open) (- n 1)))]
             [else (next e)])))]
      [else
       (let previous ([q p])
         (let ([s (syntax:sexp-before buffer q)])
           (cond
             [(not s) p]
             [(let ([e (syntax:sexp-after buffer s)])
                (and (%list-sexp? buffer s e)
                     (let ([last (syntax:lexeme-ending-at buffer e)]) (and last (%class? last (syntax:class close)) last))))
              => (lambda (close) (loop (syntax:lexeme-start close) (+ n 1)))]
             [else (previous s)])))])))

(commands:define-command (down-list [n (commands:prefix-number)])
  "Moves each cursor into the next list after it, past its opening bracket, then on down N levels in all; with a negative N, into the previous list, before its closing bracket."
  (let ([view (views:command-view 'sexp:down-list)])
    (%check-lexer 'sexp:down-list (views:buffer view))
    (when (%inside-message (views:buffer view) (views:point view))
      (error 'sexp:down-list "not in a string or comment"))
    (%move 'sexp:down-list n (lambda (b p) (if (%inside-message b p) p (%down-from b p n))) "at bottom level")))

(define (%forms buffer)
  (syntax:top-level-forms buffer 0 (document:length (buffers:document buffer))))

(define (%nth-or-last items n)
  (if (null? items) #f (list-ref items (fxmin (fx- n 1) (fx- (length items) 1)))))

(define (%defun-start buffer p n)
  (let ([forms (%forms buffer)])
    (cond
      [(= n 0) p]
      [(> n 0)
       (let ([f (%nth-or-last (reverse (filter (lambda (f) (fx< (car f) p)) forms)) n)]) (if f (car f) p))]
      [else
       (let ([f (%nth-or-last (filter (lambda (f) (fx> (car f) p)) forms) (- n))]) (if f (car f) p))])))

(define (%past-line-end buffer end)
  (let* ([doc (buffers:document buffer)] [n (fx- (document:length doc) 1)])
    (let loop ([q end])
      (let ([t (and (fx< q n) (document:token doc q))])
        (cond
          [(eqv? t #\newline) (fx+ q 1)]
          [(memv t '(#\space #\tab)) (loop (fx+ q 1))]
          [(and t (let ([l (syntax:lexeme-starting-at buffer q)]) (and l (%class? l (syntax:class comment)) l)))
           => (lambda (l) (loop (syntax:lexeme-end l)))]
          [(not t) q]
          [else end])))))

(define (%defun-end buffer p n)
  (let ([forms (%forms buffer)])
    (cond
      [(= n 0) p]
      [(> n 0)
       (let ([f (%nth-or-last (filter (lambda (f) (fx> (cdr f) p)) forms) n)]) (if f (%past-line-end buffer (cdr f)) p))]
      [else
       (let ([f (%nth-or-last (reverse (filter (lambda (f) (fx< (%past-line-end buffer (cdr f)) p)) forms)) (- n))])
         (if f (%past-line-end buffer (cdr f)) p))])))

(define (%defun-message n) (if (> n 0) "no previous top-level form" "no next top-level form"))

(commands:define-command (beginning-of-defun [n (commands:prefix-number)])
  "Moves each cursor to the start of the Nth top-level form that starts before it; with a negative N, to the start of the -Nth that starts after it."
  (%move 'sexp:beginning-of-defun n (lambda (b p) (%defun-start b p n)) %defun-message))

(commands:define-command (end-of-defun [n (commands:prefix-number)])
  "Moves each cursor to the end of the Nth top-level form that ends after it, and to the next line's start when only blanks and a comment follow it there."
  (%move 'sexp:end-of-defun n (lambda (b p) (%defun-end b p n)) (lambda (n) (%defun-message (- n)))))

;; The primary cursor is planned first, so a command it cannot do raises
;; before anything changes.
(define (%check-primary who view plan)
  (let* ([c (car (views:cursors view))]
         [result (plan (views:buffer view) (views:cursor-point c) (views:cursor-mark c))])
    (when (string? result)
      (error who result))))

(define (%for-each-planned view plan act)
  (let ([b (views:buffer view)])
    (editing:for-each-cursor view
      (lambda (c p m)
        (let ([result (plan b p m)])
          (unless (string? result)
            (act c result)))))))

(commands:define-command (mark [n (commands:prefix-number)])
  "Sets each cursor's mark at the end of the Nth sexp after point, or N sexps past its mark."
  (%check-count 'sexp:mark n)
  (let* ([view (views:command-view 'sexp:mark)] [b (views:buffer view)])
    (define (plan buffer point mark)
      (or (%inside-message buffer point) (%sexp-end buffer (or mark point) n) (%next-sexp-message n)))
    (%check-lexer 'sexp:mark b)
    (%check-primary 'sexp:mark view plan)
    (editing:set-marks! view
      (lambda (buffer point mark)
        (let ([result (plan buffer point mark)]) (if (string? result) mark result))))))

(define (%comments-above buffer start)
  (let ([doc (buffers:document buffer)])
    (let loop ([start start])
      (let ([line (document:line doc start)])
        (if (fx<= line 1)
            start
            (let* ([above (document:line-start doc (fx- line 1))]
                   [text (let skip ([q above]) (if (memv (document:token doc q) '(#\space #\tab)) (skip (fx+ q 1)) q))]
                   [l (syntax:lexeme-starting-at buffer text)])
              (if (and l (%class? l (syntax:class comment)) (fx= (syntax:lexeme-end l) (fx- (document:line-start doc line) 1)))
                  (loop above)
                  start)))))))

(commands:define-command (mark-defun [n (commands:prefix-number)])
  "Puts each cursor's point at the start of the top-level form around or after it, with the comment lines above it, and its mark past N forms; a cursor with a mark moves its mark past the next N forms."
  (%check-count 'sexp:mark-defun n)
  (let* ([view (views:command-view 'sexp:mark-defun)] [b (views:buffer view)])
    (define (ends c)
      (let* ([p (views:cursor-point c)] [m (views:cursor-mark c)]
             [forms (%forms b)]
             [first (if m
                        (find (lambda (f) (fx> (cdr f) m)) forms)
                        (or (find (lambda (f) (fx<= (car f) p (cdr f))) forms) (find (lambda (f) (fx> (car f) p)) forms)))])
        (and first
             (let ([after (memq first forms)])
               (and (fx<= n (length after))
                    (cons (if m p (%comments-above b (car first)))
                          (%past-line-end b (cdr (list-ref after (fx- n 1))))))))))
    (%check-lexer 'sexp:mark-defun b)
    (unless (ends (car (views:cursors view)))
      (error 'sexp:mark-defun "no next top-level form"))
    (for-each
      (lambda (c)
        (let ([e (ends c)])
          (when e (editing:place-cursor! view c (car e) (cdr e)))))
      (views:cursors view))))

;; A string may open with more than its quote, as Racket's #rx"a" does,
;; and with no quote, as SQL's $$a$$ does, but closes with what it opened.
(define (%opening-quote buffer string)
  (let* ([doc (buffers:document buffer)] [mark (document:token doc (fx- (syntax:lexeme-end string) 1))])
    (let loop ([q (syntax:lexeme-start string)])
      (if (eqv? (document:token doc q) mark) q (loop (fx+ q 1))))))

(define (%string-at buffer p)
  (let ([l (syntax:string-or-comment-at buffer p)])
    (and l (%class? l (syntax:class string)) (not (syntax:lexeme-open-ended? l))
         (fx< (%opening-quote buffer l) p)
         l)))

(define (%escaped-in-string? buffer string p)
  (let ([escape (syntax:mode-escape (modes:major-mode buffer))] [s (syntax:lexeme-start string)])
    (and escape
         (let odd-before? ([q (fx- p 1)] [odd? #f])
           (if (and (fx> q s) (%escape-at? buffer escape q)) (odd-before? (fx- q 1) (not odd?)) odd?)))))

(define (%string-start buffer p)
  (let ([l (%string-at buffer p)])
    (and l (syntax:lexeme-start l))))

;; A kill that starts inside a character literal would cut its escape from
;; the character, so it takes the whole literal, as paredit-kill does.
(define (%kill-plan buffer p n)
  (or (%inside-message buffer p)
      (let* ([literal (and (not (= n 0)) (%literal-at buffer p))]
             [start (cond [(not literal) p] [(> n 0) (syntax:lexeme-start literal)] [else (syntax:lexeme-end literal)])]
             [end (%sexp-end buffer start n)])
        (cond
          [(not end) (%next-sexp-message n)]
          [(%balanced? buffer (fxmin start end) (fxmax start end) "") (cons start end)]
          [else %unbalancing]))))

(define (%kill who n)
  (%check-count who n)
  (let* ([view (views:command-view who)] [b (views:buffer view)])
    (define (plan buffer p m) (%kill-plan buffer p n))
    (%check-lexer who b)
    (%check-primary who view plan)
    (editing:kill-ranges! view
      (lambda (buffer p)
        (let ([result (plan buffer p #f)])
          (if (string? result) (values p p) (values (car result) (cdr result))))))))

(commands:define-command (kill [n (commands:prefix-number)])
  "Kills from each cursor to the end of the Nth sexp after it; from inside a character literal, from its start."
  (%kill 'sexp:kill n))

(commands:define-command (backward-kill [n (commands:prefix-number)])
  "Kills from each cursor back to the start of the Nth sexp before it; from inside a character literal, from its end."
  (%check-count 'sexp:backward-kill n)
  (%kill 'sexp:backward-kill (- n)))

(define (%transpose-plan buffer p m)
  (or (%inside-message buffer p)
      (let* ([s1 (syntax:sexp-before buffer p)]
             [e1 (and s1 (syntax:sexp-after buffer s1))]
             [e2 (and e1 (syntax:sexp-after buffer (if (fx< p e1) e1 p)))]
             [s2 (and e2 (syntax:sexp-before buffer e2))])
        (and s2 (fx<= e1 s2)
             (let ([doc (buffers:document buffer)])
               (if (%balanced? buffer s1 e2
                     (string-append (buffers:text-between doc s2 e2) (buffers:text-between doc e1 s2) (buffers:text-between doc s1 e1)))
                   (list s1 e1 s2 e2)
                   %unbalancing))))
      "no two sexps to swap"))

(commands:define-command (transpose)
  "Swaps the sexp before or around each cursor with the sexp after it, and moves the cursor past both."
  (let* ([view (views:command-view 'sexp:transpose)] [b (views:buffer view)])
    (%check-lexer 'sexp:transpose b)
    (%check-primary 'sexp:transpose view %transpose-plan)
    (%for-each-planned view %transpose-plan
      (lambda (c found)
        (apply (lambda (s1 e1 s2 e2)
                 (let ([first (buffers:piece b s1 e1)] [second (buffers:piece b s2 e2)])
                   (buffers:replace! b s2 e2 first)
                   (buffers:replace! b s1 e1 second)
                   (editing:place-cursor! view c e2 #f)))
               found)))))

(define (%raise-plan n)
  (lambda (buffer p m)
    (or (%inside-message buffer p)
        (let ([openings (syntax:openings buffer p)])
          (if (null? openings)
              "at top level"
              (let* ([open (car (last-pair openings))]
                     [start (syntax:lexeme-start open)]
                     [end (%list-end buffer open)]
                     [keeping (lambda (from to cursor unbalanced)
                                (if (%balanced? buffer start end (buffers:text-between (buffers:document buffer) from to))
                                    (list start end from to cursor)
                                    unbalanced))])
                (cond
                  [(and m (not (fx= m p)))
                   (cond
                     [(or (%literal-at buffer p) (%literal-at buffer m)) "in a character literal"]
                     ;; A region that ends inside a string can still balance
                     ;; alone, as a\"b" does, and would turn text into code.
                     [(or (%string-at buffer m) (not (syntax:balanced? buffer (fxmin p m) (fxmax p m) "")))
                      %unbalanced-region]
                     [else (keeping (fxmin p m) (fxmax p m) start %unbalanced-region)])]
                  [else
                   (let* ([literal (%literal-at buffer p)]
                          [p (if literal (syntax:lexeme-start literal) p)]
                          [e (%sexp-end buffer p n)])
                     (if e (keeping (fxmin p e) (fxmax p e) start %unbalancing) (%next-sexp-message n)))])))))))

(commands:define-command (raise [n (commands:prefix-number)])
  "Replaces the list holding each cursor with the N sexps after the cursor, or with the cursor's region, and puts the cursor before them."
  (%check-count 'sexp:raise n)
  (let* ([view (views:command-view 'sexp:raise)] [b (views:buffer view)] [plan (%raise-plan n)])
    (%check-lexer 'sexp:raise b)
    (%check-primary 'sexp:raise view plan)
    (%for-each-planned view plan
      (lambda (c found)
        (apply (lambda (start end from to cursor)
                 (buffers:replace! b start end (buffers:piece b from to))
                 (editing:place-cursor! view c cursor #f))
               found)))))

;; An opening bracket typed after # or #vu8 joins them into one lexeme,
;; such as a vector's #(, which a space between would split.
(define (%joins-before? buffer p open)
  (let ([l (syntax:inserted-lexeme buffer p open)])
    (and l (%class? l (syntax:class open)) (fx< (syntax:lexeme-start l) p))))

(hooks:define-hook space-before-pair?
  "Predicates of a buffer, a position and the opening bracket sexp:insert-pair would insert there after an atom or a closing bracket; when an entry returns #f, no space goes before it.")

(define (%space-before? buffer p open)
  (let ([l (syntax:lexeme-ending-at buffer p)])
    (and l (or (%class? l (syntax:class atom)) (%class? l (syntax:class close)))
         (not (%joins-before? buffer p open))
         (buffers:with-buffer buffer (for-all (lambda (entry) (entry buffer p open)) (hooks:entries space-before-pair?))))))

(define (%space-after? buffer p)
  (let ([l (syntax:lexeme-starting-at buffer p)])
    (and l (or (%class? l (syntax:class atom)) (%class? l (syntax:class open))))))

(define (%pair-plan n open close)
  (lambda (buffer p m)
    (define (pair start end spaces? unbalanced)
      (let ([before (if (and spaces? (%space-before? buffer start open)) (string-append " " open) open)]
            ;; A closer inside a line comment would leave its list open.
            [after (let ([comment (and (%has-lexer? buffer) (%line-comment-at buffer end))])
                     (cond
                       [(and comment (not (%line-comment-at buffer start))) (string-append "\n" close)]
                       [(and spaces? (%space-after? buffer end)) (string-append close " ")]
                       [else close]))])
        (if (or (not (%has-lexer? buffer))
                (let ([text (%edited-text buffer start end (list (list start start before) (list end end after)))])
                  ;; An empty pair typed between lexemes is what every typed
                  ;; bracket inserts, so it does not read the whole text.
                  (if (and (fx= start end) (= n 0) (not (syntax:lexeme-at buffer start)))
                      (syntax:balanced? buffer start end text)
                      (%balanced? buffer start end text))))
            (list start end before after)
            unbalanced)))
    ;; In a string, a bracket put after an escape would free the
    ;; character it escapes, a quote among them.
    (define (refusal-at q)
      (and (%has-lexer? buffer)
           (cond
             [(%literal-at buffer q) "in a character literal"]
             [(%string-at buffer q) => (lambda (string) (and (%escaped-in-string? buffer string q) "in an escape"))]
             [else #f])))
    (cond
      [(or (refusal-at p) (and m (refusal-at m)))]
      ;; A region that opens or closes a list it does not hold whole is not
      ;; wrapped, though the pair around it would balance.
      [(and m (not (fx= m p)))
       ;; Ends in two strings balance alone too, and the pair would turn
       ;; their text into code.
       (if (or (not (%has-lexer? buffer))
               (and (eqv? (%string-start buffer p) (%string-start buffer m))
                    (syntax:balanced? buffer (fxmin p m) (fxmax p m) "")))
           (pair (fxmin p m) (fxmax p m) #f %unbalanced-region)
           %unbalanced-region)]
      [(not (%has-lexer? buffer)) (if (= n 0) (pair p p #f %unbalancing) "the mode has no lexer")]
      [(= n 0) (pair p p #t %unbalancing)]
      [(%inside-message buffer p)]
      [(> n 0)
       (let* ([start (indentation:blanks-end (buffers:document buffer) p (fx- (document:length (buffers:document buffer)) 1))] [end (%sexp-end buffer start n)])
         (if end (pair start end #t %unbalancing) (%next-sexp-message n)))]
      [else
       (let ([start (%sexp-end buffer p n)])
         (if start (pair start p #t %unbalancing) (%next-sexp-message n)))])))

(define (insert-pair view n open close)
  (unless (views:view? view)
    (assertion-violation 'sexp:insert-pair "not a view" view))
  (%check-count 'sexp:insert-pair n)
  (unless (and (string? open) (string? close))
    (assertion-violation 'sexp:insert-pair "not two strings" open close))
  (let ([b (views:buffer view)] [plan (%pair-plan n open close)])
    (unless b
      (assertion-violation 'sexp:insert-pair "the view shows no buffer" view))
    (%check-primary 'sexp:insert-pair view plan)
    (%for-each-planned view plan
      (lambda (c found)
        (apply (lambda (start end before after)
                 (buffers:replace! b end end after)
                 (buffers:replace! b start start before)
                 (editing:place-cursor! view c (fx+ start (string-length before)) #f))
               found)))))

(commands:define-command (insert-parentheses [n (if (commands:prefix-argument) (commands:prefix-number) 0)])
  "Inserts ( and ) around the N sexps after each cursor, or together at it for 0, or around the cursor's region."
  (insert-pair (views:command-view 'sexp:insert-parentheses) n "(" ")"))

(define (%delete-pair-plan buffer p m)
  (or (%inside-message buffer p)
      (let* ([q (indentation:blanks-end (buffers:document buffer) p (fx- (document:length (buffers:document buffer)) 1))] [l (syntax:lexeme-starting-at buffer q)])
        (cond
          [(and l (%class? l (syntax:class open)))
           (let ([close (syntax:match buffer l)])
             (cond
               [(or (not close) (syntax:lexeme-mismatched? close)) "the brackets do not match"]
               [(string? (%checked buffer (syntax:lexeme-start l) (syntax:lexeme-end close)
                           (list (list (list (syntax:lexeme-start l) (syntax:lexeme-end l) "")
                                       (list (syntax:lexeme-start close) (syntax:lexeme-end close) "")))))
                %unbalancing]
               [else (list (syntax:lexeme-start l) (syntax:lexeme-end l) (syntax:lexeme-start close) (syntax:lexeme-end close))]))]
          [(and l (%class? l (syntax:class string)) (not (syntax:lexeme-open-ended? l)))
           (let ([q (%opening-quote buffer l)])
             (list q (fx+ q 1) (fx- (syntax:lexeme-end l) 1) (syntax:lexeme-end l)))]
          [else "not before a list or string"]))))

(commands:define-command (delete-pair)
  "Deletes the brackets of the list after each cursor, or the quotes of the string there."
  (let* ([view (views:command-view 'sexp:delete-pair)] [b (views:buffer view)])
    (%check-lexer 'sexp:delete-pair b)
    (%check-primary 'sexp:delete-pair view %delete-pair-plan)
    (%for-each-planned view %delete-pair-plan
      (lambda (c found)
        (apply (lambda (open-start open-end close-start close-end)
                 (buffers:replace! b close-start close-end "")
                 (buffers:replace! b open-start open-end ""))
               found)))))

(define (%first-unmatched buffer)
  (let loop ([ls (syntax:lexemes buffer 0 (document:length (buffers:document buffer)))] [open '()])
    (if (null? ls)
        (and (pair? open) (syntax:lexeme-start (car (last-pair open))))
        (let ([l (car ls)])
          (cond
            [(%class? l (syntax:class open)) (loop (cdr ls) (cons l open))]
            [(%class? l (syntax:class close))
             (if (or (fx= (syntax:lexeme-depth l) 0) (null? open) (syntax:lexeme-mismatched? l))
                 (syntax:lexeme-start l)
                 (loop (cdr ls) (cdr open)))]
            [(and (%class? l (syntax:class string)) (syntax:lexeme-open-ended? l))
             (if (pair? open) (fxmin (syntax:lexeme-start l) (syntax:lexeme-start (car (last-pair open)))) (syntax:lexeme-start l))]
            [else (loop (cdr ls) open)])))))

(commands:define-command (check-parens)
  "Moves the primary cursor to the first bracket or quote without its match and raises; does nothing when there is none."
  (let* ([view (views:command-view 'sexp:check-parens)] [b (views:buffer view)])
    (%check-lexer 'sexp:check-parens b)
    (let ([at (%first-unmatched b)])
      (when at
        (for-each (lambda (c) (views:remove-cursor! view c)) (cdr (views:cursors view)))
        (editing:place-cursor! view (car (views:cursors view)) at #f)
        (error 'sexp:check-parens "unmatched bracket or quote")))))

(define (%text-of buffer lexeme)
  (buffers:text-between (buffers:document buffer) (syntax:lexeme-start lexeme) (syntax:lexeme-end lexeme)))

;; A blank inside a lexeme is not layout: the space of #\  is the
;; literal's, and a line comment holds its line's trailing blanks and ends
;; at its line break.
(define (%blanks-back buffer q low)
  (let ([doc (buffers:document buffer)])
    (let loop ([q q])
      (if (and (fx> q low) (memv (document:token doc (fx- q 1)) '(#\space #\tab #\newline))
               (not (syntax:lexeme-at buffer (fx- q 1))))
          (loop (fx- q 1))
          q))))

(define (%holding-list buffer p)
  (let ([openings (syntax:openings buffer p)])
    (and (pair? openings)
         (let* ([open (car (last-pair openings))] [close (syntax:match buffer open)])
           (and close (cons open close))))))

(define (%structure-plan make)
  (lambda (buffer p m)
    (or (%inside-message buffer p)
        (let ([brackets (%holding-list buffer p)])
          (if brackets
              (let ([plan (make buffer p (car brackets) (cdr brackets))])
                (if (string? plan)
                    plan
                    (%checked buffer (syntax:lexeme-start (car brackets)) (syntax:lexeme-end (cdr brackets)) plan)))
              "at top level")))))

(define (%apply-structure! view c plan)
  (let* ([b (views:buffer view)]
         [edits (list-sort (lambda (x y) (fx> (car x) (car y))) (car plan))]
         [place (buffers:anchor b (cadr plan))]
         [from (buffers:anchor b (cadddr plan))]
         [to (buffers:anchor-after b (car (cddddr plan)))])
    (for-each (lambda (e) (buffers:replace! b (car e) (cadr e) (caddr e))) edits)
    (indentation:lines! b (buffers:anchor-position from) (buffers:anchor-position to))
    (editing:place-cursor! view c (%past-bracket b (buffers:anchor-position place) (caddr plan)) #f)))

;; Reindenting puts blanks before a bracket that starts its line, which a
;; count from the line's start would land among.
(define (%past-bracket buffer q count)
  (let ([doc (buffers:document buffer)])
    (fx+ (if (and (fx> count 0) (fx= q (document:line-start doc (document:line doc q))) (not (%inside-message buffer q)))
             (indentation:blanks-end doc q (fx- (document:length doc) 1))
             q)
         count)))

(define (%structure-command who plan)
  (let* ([view (views:command-view who)] [b (views:buffer view)])
    (%check-lexer who b)
    (%check-primary who view plan)
    (%for-each-planned view plan (lambda (c found) (%apply-structure! view c found)))))

(define (%outer-start buffer open)
  (let ([outer (syntax:openings buffer (syntax:lexeme-start open))])
    (if (null? outer) (syntax:lexeme-start open) (syntax:lexeme-start (car (last-pair outer))))))

(define (%slurp-forward-plan n)
  (%structure-plan
    (lambda (buffer p open close)
      (let ([e (%sexp-end buffer (syntax:lexeme-end close) n)])
        (if e
            (list (list (list (syntax:lexeme-start close) (syntax:lexeme-end close) "") (list e e (%text-of buffer close)))
                  p 0 (syntax:lexeme-start open) e)
            "no next sexp")))))

(define (%barf-forward-plan n)
  (%structure-plan
    (lambda (buffer p open close)
      (let ([s (%sexp-end buffer (syntax:lexeme-start close) (- n))])
        (if (and s (fx>= s (syntax:lexeme-end open)))
            (let* ([q (%blanks-back buffer s (syntax:lexeme-end open))]
                   ;; A closer inside a line comment would leave its list
                   ;; open, so it goes on a line of its own.
                   [comment (or (%line-comment-at buffer q)
                                (and (fx> q (syntax:lexeme-end open)) (%line-comment-at buffer (fx- q 1))))]
                   [closer (if comment
                               (let ([e (syntax:lexeme-end comment)]) (list e e (string-append "\n" (%text-of buffer close))))
                               (list q q (%text-of buffer close)))])
              (list (list (list (syntax:lexeme-start close) (syntax:lexeme-end close) "") closer)
                    p 0 (syntax:lexeme-start open) (syntax:lexeme-end close)))
            "no sexp to give up")))))

(define (%slurp-backward-plan n)
  (%structure-plan
    (lambda (buffer p open close)
      (let ([s (%sexp-end buffer (syntax:lexeme-start open) (- n))])
        (if s
            (list (list (list (syntax:lexeme-start open) (syntax:lexeme-end open) "") (list s s (%text-of buffer open)))
                  p 0 s (syntax:lexeme-end close))
            "no previous sexp")))))

(define (%barf-backward-plan n)
  (%structure-plan
    (lambda (buffer p open close)
      (let ([e (%sexp-end buffer (syntax:lexeme-end open) n)])
        (if (and e (fx<= e (syntax:lexeme-start close)))
            (let* ([q (%after-blanks-and-breaks buffer e (syntax:lexeme-start close))]
                   [text (%text-of buffer open)]
                   ;; #( put right after an atom would join it as 1#, and
                   ;; leave a list where a vector was.
                   [joined (syntax:inserted-lexeme buffer q text)]
                   [opener (if (and joined (fx< (syntax:lexeme-start joined) q)) (string-append " " text) text)])
              (list (list (list (syntax:lexeme-start open) (syntax:lexeme-end open) "") (list q q opener))
                    p (if (fx= q p) (string-length opener) 0)
                    (syntax:lexeme-start open) (syntax:lexeme-end close)))
            "no sexp to give up")))))

(define (%after-blanks-and-breaks buffer q high)
  (let ([doc (buffers:document buffer)])
    (let loop ([q q]) (if (and (fx< q high) (memv (document:token doc q) '(#\space #\tab #\newline))) (loop (fx+ q 1)) q))))

(define (%slurp who plan-of barf-plan-of n)
  (%check-count who n)
  (%structure-command who (if (< n 0) (barf-plan-of (- n)) (plan-of n))))

(commands:define-command (slurp-forward [n (commands:prefix-number)])
  "Moves the closing bracket of the list holding each cursor past the N sexps after it."
  (%slurp 'sexp:slurp-forward %slurp-forward-plan %barf-forward-plan n))

(commands:define-command (barf-forward [n (commands:prefix-number)])
  "Moves the closing bracket of the list holding each cursor back before its last N sexps."
  (%slurp 'sexp:barf-forward %barf-forward-plan %slurp-forward-plan n))

(commands:define-command (slurp-backward [n (commands:prefix-number)])
  "Moves the opening bracket of the list holding each cursor back over the N sexps before it."
  (%slurp 'sexp:slurp-backward %slurp-backward-plan %barf-backward-plan n))

(commands:define-command (barf-backward [n (commands:prefix-number)])
  "Moves the opening bracket of the list holding each cursor forward past its first N sexps."
  (%slurp 'sexp:barf-backward %barf-backward-plan %slurp-backward-plan n))

(define (%splice-plan buffer p m)
  (let ([string (%string-at buffer p)])
    (cond
      [string
       (let ([s (syntax:lexeme-start string)] [e (syntax:lexeme-end string)] [q (%opening-quote buffer string)])
         (list (list (list q (fx+ q 1) "") (list (fx- e 1) e "")) p 0 s e))]
      [(%inside-message buffer p)]
      [(%holding-list buffer p)
       => (lambda (brackets)
            (let ([open (car brackets)] [close (cdr brackets)])
              (%checked buffer (syntax:lexeme-start open) (syntax:lexeme-end close)
                (list (list (list (syntax:lexeme-start open) (syntax:lexeme-end open) "")
                            (list (syntax:lexeme-start close) (syntax:lexeme-end close) ""))
                      p 0 (%outer-start buffer open) (syntax:lexeme-end close)))))]
      [else "at top level"])))

(commands:define-command (splice)
  "Deletes the brackets of the list holding each cursor, keeping what is inside; inside a string, deletes its quotes."
  (%structure-command 'sexp:splice %splice-plan))

(define (%split-plan buffer p m)
  (let ([string (%string-at buffer p)])
    (cond
      [string
       (let* ([doc (buffers:document buffer)]
              [s (syntax:lexeme-start string)] [e (syntax:lexeme-end string)]
              [mark (buffers:text-between doc (fx- e 1) e)]
              ;; A quote between an escape and its character would be the
              ;; escaped one, so it goes after the character, as
              ;; paredit-doublequote puts it.
              [at (if (%escaped-in-string? buffer string p) (fx+ p 1) p)])
         (%checked buffer s e
           (list (list (list at at (string-append mark " " mark))) at (string-length mark) at at)))]
      [(%inside-message buffer p)]
      [(%literal-at buffer p) "in a character literal"]
      [(%holding-list buffer p)
       => (lambda (brackets)
            (let* ([open (car brackets)] [close (cdr brackets)]
                   [open-text (%text-of buffer open)]
                   [close-text (%text-of buffer close)]
                   [opening (substring open-text (fx- (string-length open-text) 1) (string-length open-text))]
                   [start (%after-blanks-and-breaks buffer p (syntax:lexeme-start close))]
                   [at (%blanks-back buffer p (syntax:lexeme-end open))])
              (%checked buffer (syntax:lexeme-start open) (syntax:lexeme-end close)
                (list (if (fx= at start)
                          (list (list at at (string-append close-text " " opening)))
                          (list (list at at close-text) (list start start opening)))
                      at (fx- (syntax:lexeme-end close) (syntax:lexeme-start close)) (syntax:lexeme-start open) (syntax:lexeme-end close)))))]
      [else "at top level"])))

(commands:define-command (split)
  "Closes the list or string holding each cursor at the cursor and opens one of the same kind after it, so one becomes two."
  (%structure-command 'sexp:split %split-plan))

;; A join keeps the first's opening bracket and the second's closing one, so
;; a second that opens with #( or closes with another bracket would not match.
(define (%one-kind? buffer first-end second-start)
  (let ([close (syntax:match buffer second-start)])
    (and close
         (fx= (fx- (syntax:lexeme-end second-start) (syntax:lexeme-start second-start)) 1)
         (string=? (%text-of buffer first-end) (%text-of buffer close)))))

(define (%blank-at? buffer q)
  (and (memv (document:token (buffers:document buffer) q) '(#\space #\tab #\newline)) #t))

(define (%join-lists buffer first-end second-start)
  (let* ([close-start (syntax:lexeme-start first-end)]
         ;; As paredit-join-lists-internal, so (a)(b) does not become (ab),
         ;; nor (#)(|x|) a block comment.
         [space? (and (fx= (syntax:lexeme-end first-end) (syntax:lexeme-start second-start))
                      (not (%blank-at? buffer (fx- close-start 1)))
                      (not (%blank-at? buffer (syntax:lexeme-end second-start))))])
    (list (list close-start (syntax:lexeme-end first-end) (if space? " " ""))
          (list (syntax:lexeme-start second-start) (syntax:lexeme-end second-start) ""))))

(define (%join-plan buffer p m)
  (or (%inside-message buffer p)
      (let* ([first (syntax:sexp-before buffer p)]
             [before (and first (syntax:sexp-after buffer first))]
             [after (syntax:sexp-after buffer p)]
             [first-end (and before (syntax:lexeme-ending-at buffer before))]
             [second (and after (syntax:sexp-before buffer after))]
             [second-start (and second (syntax:lexeme-starting-at buffer second))])
        (cond
          [(and first-end second-start (%class? first-end (syntax:class close)) (%class? second-start (syntax:class open)))
           (if (%one-kind? buffer first-end second-start)
               (%checked buffer first after
                 (list (%join-lists buffer first-end second-start)
                       (syntax:lexeme-start first-end) 0 (syntax:lexeme-start first-end) after))
               "the lists are of different kinds")]
          [(and first-end second-start (%class? first-end (syntax:class string)) (%class? second-start (syntax:class string)))
           (if (string=? (buffers:text-between (buffers:document buffer) (fx- before 1) before)
                         (buffers:text-between (buffers:document buffer) second (fx+ second 1)))
               (%checked buffer first after
                 (list (list (list (fx- before 1) (fx+ second 1) ""))
                       (fx- before 1) 0 (fx- before 1) after))
               "the strings are of different kinds")]
          [else "no list or string to join"]))))

(commands:define-command (join)
  "Joins the two lists, or the two strings, of one kind on either side of each cursor into one."
  (%structure-command 'sexp:join %join-plan))

(keys:bind! keys:global "C-M-f" forward)
(keys:bind! keys:global "C-M-<right>" forward)
(keys:bind! keys:global "C-M-b" backward)
(keys:bind! keys:global "C-M-<left>" backward)
(keys:bind! keys:global "C-M-n" forward-list)
(keys:bind! keys:global "C-M-p" backward-list)
(keys:bind! keys:global "C-M-u" backward-up-list)
(keys:bind! keys:global "C-M-<up>" backward-up-list)
(keys:bind! keys:global "C-M-d" down-list)
(keys:bind! keys:global "C-M-<down>" down-list)
(keys:bind! keys:global "C-M-a" beginning-of-defun)
(keys:bind! keys:global "C-M-<home>" beginning-of-defun)
(keys:bind! keys:global "C-M-e" end-of-defun)
(keys:bind! keys:global "C-M-<end>" end-of-defun)
(keys:bind! keys:global "C-M-SPC" mark)
(keys:bind! keys:global "C-M-@" mark)
(keys:bind! keys:global "C-M-h" mark-defun)
(keys:bind! keys:global "C-M-k" kill)
(keys:bind! keys:global "C-M-DEL" backward-kill)
(keys:bind! keys:global "C-M-<delete>" backward-kill)
(keys:bind! keys:global "C-M-t" transpose)
(keys:bind! keys:global "M-(" insert-parentheses)
(for-each (lambda (command) (tables:set! commands:region-commands command #t))
          (list raise insert-parentheses))

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list barf-backward barf-forward check-parens delete-pair join raise slurp-backward slurp-forward splice split
        up-list))
