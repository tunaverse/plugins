(define-values (libraries config record) (apply values (list-head (command-line-arguments) 3)))

(define mode (list-tail (command-line-arguments) 3))

(library-directories (call-with-input-file libraries read))

(import (json-rpc framing) (json-rpc) (json) (net) (net tcp))

;; Each process, and each connection to a listening one, writes a record
;; of its own, numbered in the order they start.
(define claiming (make-mutex))

(define (claim-record)
  (with-mutex claiming
    (let claim ([n 1])
      (let ([path (format "~a.~a" record n)])
        (guard (c [(i/o-file-already-exists-error? c) (claim (+ n 1))])
          (close-port (open-file-output-port path))
          path)))))

(define (setting key default)
  (let ([e (assq key (if (file-exists? config) (call-with-input-file config read) '()))]) (if e (cdr e) default)))

(define (ref v . keys)
  (let loop ([v v] [keys keys])
    (cond
      [(null? keys) v]
      [(and (list? v) (assoc (car keys) v)) => (lambda (p) (loop (cdr p) (cdr keys)))]
      [else #f])))

(define (split s c)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) c) (loop (+ i 1) (+ i 1) (cons (substring s start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (trim s)
  (let* ([n (string-length s)]
         [a (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref s i))) (loop (+ i 1)) i))]
         [b (let loop ([i n]) (if (and (> i a) (char-whitespace? (string-ref s (- i 1)))) (loop (- i 1)) i))])
    (substring s a b)))

(define (collapse s)
  (let loop ([cs (string->list (trim s))] [acc '()])
    (cond
      [(null? cs) (list->string (reverse acc))]
      [(and (char=? (car cs) #\space) (pair? acc) (char=? (car acc) #\space)) (loop (cdr cs) acc)]
      [else (loop (cdr cs) (cons (car cs) acc))])))

(define (comment-or-blank? line) (let ([t (trim line)]) (or (string=? t "") (and (>= (string-length t) 2) (string=? (substring t 0 2) ";;")))))

(define (position line character) `(("line" . ,line) ("character" . ,character)))

(define (prefix? p s) (and (<= (string-length p) (string-length s)) (string=? p (substring s 0 (string-length p)))))

(define (suffix? p s)
  (let ([n (string-length s)] [m (string-length p)]) (and (<= m n) (string=? p (substring s (- n m) n)))))

(define (position-of part s)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length part)) (string-length s)) #f]
      [(string=? part (substring s i (+ i (string-length part)))) i]
      [else (loop (+ i 1))])))

;; A text holding !! stands for one with a syntax error.
(define (folding-ranges lines)
  (define (block start-line start-character end-line end-character summary)
    `(("startLine" . ,start-line) ("startCharacter" . ,start-character) ("endLine" . ,end-line) ("endCharacter" . ,end-character)
      ("kind" . "docs") ("collapsedText" . ,summary)))
  (define (closing n rest)
    (cond
      [(null? rest) #f]
      [(prefix? "}" (trim (car rest))) n]
      [else (closing (+ n 1) (cdr rest))]))
  (if (exists (lambda (l) (position-of "!!" l)) lines)
      'null
      (let loop ([n 0] [rest lines] [acc '()])
        (cond
          [(null? rest) (list->vector (reverse acc))]
          [(and (suffix? "{" (car rest)) (pair? (cdr rest)) (prefix? "'" (trim (cadr rest))) (closing (+ n 1) (cdr rest)))
           => (lambda (end)
                (let ([t (trim (cadr rest))])
                  (loop (+ n 1) (cdr rest) (cons (block n (string-length (car rest)) end 0 (substring t 1 (- (string-length t) 1))) acc))))]
          [(position-of "{'" (car rest))
           => (lambda (from)
                (let ([to (position-of "'}" (car rest))])
                  (loop (+ n 1) (cdr rest)
                    (if to (cons (block n (+ from 1) n (+ to 1) (substring (car rest) (+ from 2) to)) acc) acc))))]
          [else (loop (+ n 1) (cdr rest) acc)]))))

;; A statement's value is its text in capitals; "multi" and "long" give
;; a value of two lines and one of 200 characters, and a statement
;; holding "boom" fails, as Ion fails at the first statement that does.
(define (evaluate lines numbers)
  (let loop ([numbers numbers] [results '()])
    (if (null? numbers)
        (values (reverse results) #f)
        (let ([n (car numbers)])
          (if (comment-or-blank? (list-ref lines n))
              (loop (cdr numbers) results)
              (let statement ([parts (map trim (split (list-ref lines n) #\;))] [results results])
                (cond
                  [(null? parts) (loop (cdr numbers) results)]
                  [(string=? (car parts) "boom")
                   (values (reverse (cons `(("line" . ,n) ("value" . "boom: no such command")) results)) "boom: no such command")]
                  [else
                   (statement (cdr parts)
                     (cons `(("line" . ,n) ("value" . ,(cond
                                                          [(string=? (car parts) "multi") "first\nsecond"]
                                                          [(string=? (car parts) "long") (make-string 200 #\x)]
                                                          [else (string-upcase (car parts))])))
                           results))])))))))

(define (serve in out end! live?)
  (define own-record (claim-record))
  (define documents '())
  (define held '())
  (define held-ranges '())
  (define evaluated 0)
  (define (note! text)
    (call-with-port (open-file-output-port own-record (file-options no-fail no-truncate append) (buffer-mode block) (native-transcoder))
      (lambda (p) (put-string p text) (newline p))))
  (define (send! message)
    (put-bytevector out (body->frame (json-rpc-message->bytevector message)))
    (flush-output-port out))
  (define (document uri) (cdr (or (assoc uri documents) (cons uri (cons 0 "")))))
  (define (lines-of uri) (split (cdr (document uri)) #\newline))
  (define (answer id method params)
    (let ([uri (ref params "textDocument" "uri")])
      (cond
        [(string=? method "initialize")
         `(("capabilities" ("textDocumentSync" ("openClose" . #t) ("change" . 1) ("willSaveWaitUntil" . #t))
            ("codeLensProvider" ("resolveProvider" . #f))
            ("documentFormattingProvider" . #t) ("hoverProvider" . #t) ("foldingRangeProvider" . #t))
           ("serverInfo" ("name" . "fake-ion")))]
        [(string=? method "textDocument/foldingRange")
         (if (setting 'fold-holds #f)
             (begin (set! held-ranges (cons (list id uri) held-ranges)) 'hold)
             (folding-ranges (lines-of uri)))]
        [(string=? method "textDocument/codeLens")
         (let ([id `(("uri" . ,uri) ("version" . ,(car (document uri))))])
           (list->vector
             (cons `(("range" ("start" . ,(position 0 0)) ("end" . ,(position 0 0)))
                     ("command" ("title" . "Evaluate All") ("command" . "ion.evaluateAll") ("arguments" . #((("textDocument" . ,id))))))
                   (let loop ([n 0] [lines (lines-of uri)] [acc '()])
                     (cond
                       [(null? lines) (reverse acc)]
                       [(comment-or-blank? (car lines)) (loop (+ n 1) (cdr lines) acc)]
                       [else (loop (+ n 1) (cdr lines)
                               (cons `(("range" ("start" . ,(position n 0)) ("end" . ,(position n 0)))
                                       ("command" ("title" . "Evaluate") ("command" . "ion.evaluateForm")
                                        ("arguments" . #((("textDocument" . ,id) ("position" . ,(position n 0)))))))
                                     acc))])))))]
        [(member method '("textDocument/formatting" "textDocument/willSaveWaitUntil"))
         (cond
           [(setting 'format-hangs #f) 'hold]
           [(setting 'format-fails #f) (make-json-rpc-error -32603 "Format failed")]
           [else
            (let ([text (cdr (document uri))] [lines (lines-of uri)])
              (vector `(("range" ("start" . ,(position 0 0)) ("end" . ,(position (length lines) 0)))
                        ("newText" . ,(apply string-append (map (lambda (l) (string-append (collapse l) "\n"))
                                                                (if (string=? (list-ref lines (- (length lines) 1)) "") (reverse (cdr (reverse lines))) lines)))))))])]
        [(string=? method "ion/evaluate")
         (set! evaluated (+ evaluated 1))
         (let* ([lines (lines-of uri)] [range (ref params "range")] [at (ref params "position")])
           (if (not (eqv? (ref params "textDocument" "version") (car (document uri))))
               (make-json-rpc-error -32801 "Document changed")
               (let*-values ([(from to) (cond
                                          [range (let ([a (ref range "start" "line")] [b (ref range "end" "line")])
                                                   (values a (if (and (> b a) (eqv? (ref range "end" "character") 0)) (- b 1) b)))]
                                          [at (values (ref at "line") (ref at "line"))]
                                          [else (values 0 (- (length lines) 1))])]
                             [(results failure) (evaluate lines (map (lambda (i) (+ from i)) (iota (- (min to (- (length lines) 1)) from -1))))])
                 (cond
                   [(member "slow" (map trim lines))
                    (set! held (cons (list id (list->vector results)) held))
                    'hold]
                   [failure
                    (make-json-rpc-error -32001 failure `(("results" . ,(list->vector results))))]
                   [else
                    `(("value" . ,(if (null? results) "" (ref (list-ref results (- (length results) 1)) "value")))
                      ("range" ("start" . ,(position from 0)) ("end" . ,(position to 1000)))
                      ("results" . ,(list->vector results)))]))))]
        ;; The shape of the real server's answer for a reference in an
        ;; argument, with text of its own.
        [(string=? method "ion/describe")
         `(("token" ("text" . "$x") ("kind" . "Reference"))
           ("binding" ("name" . "x") ("line" . 0) ("value" . "21") ("parameter" . #f) ("type" . "i64") ("argument" . "items")
            ("accepts" . "[i64]") ("fits" . "i64") ("outside" . "") ("mismatch" . #f))
           ,@(if (> evaluated 0) `(("runtime" ("name" . "x") ("value" ("type" . "i64") ("text" . ,(format "evaluation ~a" evaluated))))) '())
           ("command" ("path" . "list sum") ("package" . "list") ("name" . "sum")
            ("doc" . "The sum of an i64 list.\nitems: the numbers to add\nexample: list sum [1 2]\n  => 3") ("grant" . "")
            ("signatures" . #((("active" . #t) ("result" . "i64") ("parts" . #((("text" . "items:$numbers") ("name" . "items") ("marker" . #f))))
                               ("args" . #((("name" . "items") ("type" . "$numbers") ("fallback" . "") ("marker" . #f) ("many" . #f) ("optional" . #f)))))))
            ("schemas" . #((("name" . "numbers") ("doc" . "") ("type" . "[i64]"))))
            ("argument" . "items") ("reasons" . #((("code" . "list/empty") ("class" . "invalid")))))
           ("ast" ("path" . #()) ("tree" ("kind" . "Statement") ("text" . "") ("line" . 0) ("character" . 0) ("cursor" . #f) ("path" . #t) ("children" . #())))
           ("focus" . "binding"))]
        [(string=? method "textDocument/hover")
         '(("contents" ("kind" . "markdown") ("value" . "```ion\nlist sum items:$numbers -> i64\n```\n\nWords of the hover.\n\nResult type i64")))]
        [(string=? method "ion/status")
         (if live? '(("version" . 1) ("tier" . "native") ("superseded" . 0) ("edit_ms" . 14.576882) ("builds" . #()) ("timer" . null)) (make-json-rpc-error -32601 "Passive editor connection"))]
        [else 'null])))
  (let loop ()
    (let ([body (read-frame in)])
      (unless (eof-object? body)
        (note! (utf8->string body))
        (let ([m (bytevector->json-rpc-message body)])
          (cond
            [(json-rpc-request? m)
             (let ([id (json-rpc-request-id m)] [method (json-rpc-request-method m)] [params (json-rpc-request-params m)])
               (let ([result (answer id method params)])
                 (cond
                   [(eq? result 'hold) (void)]
                   [(json-rpc-error? result) (send! (make-json-rpc-error-response id result))]
                   [else (send! (make-json-rpc-response id result))])))]
            [(json-rpc-notification? m)
             (let ([method (json-rpc-notification-method m)] [params (json-rpc-notification-params m)])
               (cond
                 [(string=? method "exit") (end!)]
                 [(string=? method "fake/release")
                  (for-each (lambda (h) (send! (make-json-rpc-response (car h) `(("value" . "") ("results" . ,(cadr h)))))) held)
                  (set! held '())
                  (for-each (lambda (h) (send! (make-json-rpc-response (car h) (folding-ranges (lines-of (cadr h)))))) held-ranges)
                  (set! held-ranges '())]
                 [(member method '("textDocument/didOpen" "textDocument/didChange"))
                  (let ([uri (ref params "textDocument" "uri")])
                    (set! documents (cons (cons uri (cons (ref params "textDocument" "version")
                                                          (or (ref params "textDocument" "text") (ref (vector-ref (ref params "contentChanges") 0) "text"))))
                                          documents)))]))])
          (loop))))))

(define (help-json . name)
  (if (null? name)
      (begin
        (call-with-port (open-file-output-port (string-append record ".help") (file-options no-fail no-truncate append) (buffer-mode block) (native-transcoder))
          (lambda (p) (put-string p (string-append (current-directory) "\n"))))
        (vector '(("name" . "geo") ("kind" . "library") ("summary" . "Shapes."))
                '(("name" . "geo box") ("kind" . "command") ("summary" . "Makes a   box.\nSecond line."))
                '(("name" . "geo box") ("kind" . "handle") ("summary" . "A box."))
                '(("name" . "set") ("kind" . "command") ("summary" . "Binds."))))
      (and (member (car name) '("geo box" "set"))
           `(("name" . ,(car name)) ("kind" . "command") ("summary" . "Makes a box.") ("body" . #((("kind" . "text") ("body" . "Of any size.")))) ("examples" . #())))))

(cond
  [(and (pair? mode) (equal? (car mode) "help"))
   (let ([answer (apply help-json (cddr mode))])
     (cond
       [answer
        (put-bytevector (standard-output-port) (string->utf8 (json->string answer)))
        (flush-output-port (standard-output-port))
        (exit 0)]
       [else
        (put-bytevector (standard-error-port) (string->utf8 (format "There are no docs of ~a\n" (caddr mode))))
        (flush-output-port (standard-error-port))
        (exit 1)]))]
  [(equal? mode '("live"))
   (let ([listener (tcp-listen "127.0.0.1" 0)])
     (let-values ([(address port) (tcp-socket-address listener)])
       (put-string (current-output-port) (format "~a\n" port))
       (flush-output-port (current-output-port))
       (fork-thread
         (lambda ()
           (let accept ()
             (let ([s (socket-accept listener)])
               (fork-thread
                 (lambda ()
                   (guard (c [(i/o-error? c) (void)])
                     (call/1cc (lambda (k) (serve (socket-input-port s) (socket-output-port s) (lambda () (k (void))) #t))))
                   (socket-close! s)))
               (accept)))))
       ;; LSP's exit ends one connection; the test ends the server by
       ;; closing its standard input.
       (get-u8 (standard-input-port))
       (exit 0)))]
  [else (serve (standard-input-port) (standard-output-port) (lambda () (exit 0)) #f)])
