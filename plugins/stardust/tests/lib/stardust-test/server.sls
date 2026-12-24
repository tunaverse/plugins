#!tuna
(plugin (stardust-test server))
(import (buffers) (document) (layout) (files) (auto-mode) (hooks) (options) (commands) (ask) (processes) (test-runner) (test-user)
        (lsp) (stardust))

(define home (getenv "HOME"))

(define project (string-append home "/proj"))

(define (in-project name) (string-append project "/" name))

(define (%config) (string-append home "/stardust.config"))

(define (%record) (string-append home "/stardust.record"))

;; The fake server reads its settings again before each message, and the
;; file is replaced by a rename, so a message finds the old settings or
;; the new, never a part.
(define (configure! . settings)
  (let ([new (string-append (%config) ".new")])
    (when (file-exists? new) (delete-file new))
    (with-output-to-file new (lambda () (write settings)))
    (rename-file new (%config))))

(define (%fake) (string-append (path-parent (path-parent (module-file '(stardust-test server)))) "/fake-stardust.ss"))

(define (listen!)
  (let ([said #f] [ended #f])
    (processes:start (car (command-line))
      (list "--script" (%fake) (test-runner:roots-file) (%config) (%record))
      (processes:line-receiver (lambda (line end) (unless (or said (eof-object? line)) (set! said line))))
      (lambda (status) (set! ended status))
      (processes:options [query-on-exit #f]))
    (test-runner:wait-until (lambda () (or said ended)))
    (unless said (error 'stardust-test/server:listen! "the fake server ended before it listened" ended))
    (string->number said)))

;; Each connection writes a record of its own; text after the last line
;; break is a message still being written.
(define (received)
  (let next ([n 1] [acc '()])
    (let ([path (format "~a.~a" (%record) n)])
      (if (file-exists? path)
          (let ([all (call-with-input-file path get-string-all)])
            (let loop ([start 0] [i 0] [acc acc])
              (cond
                [(or (eof-object? all) (= i (string-length all))) (next (+ n 1) acc)]
                [(char=? (string-ref all i) #\newline)
                 (loop (+ i 1) (+ i 1) (cons (read (open-string-input-port (substring all start i))) acc))]
                [else (loop start (+ i 1) acc)])))
          (reverse acc)))))

(define (connections-made) (let loop ([n 1]) (if (file-exists? (format "~a.~a" (%record) n)) (loop (+ n 1)) (- n 1))))

;; The fake records a connection only once it serves it, which may be
;; after Tuna has made it.
(define (wait-for-connections n) (test-runner:wait-until (lambda () (>= (connections-made) n))))

(define (ref v . keys)
  (let loop ([v v] [keys keys])
    (cond
      [(null? keys) v]
      [(and (list? v) (assoc (car keys) v)) => (lambda (p) (loop (cdr p) (cdr keys)))]
      [(and (vector? v) (fixnum? (car keys)) (< (car keys) (vector-length v))) (loop (vector-ref v (car keys)) (cdr keys))]
      [else #f])))

(define (of-method method) (filter (lambda (m) (equal? (ref m "method") method)) (received)))

(define (wait-for method count) (test-runner:wait-until (lambda () (>= (length (of-method method)) count))))

(define (commands-sent)
  (map (lambda (m) (list (ref m "params" "command") (ref m "params" "arguments" 0))) (of-method "workspace/executeCommand")))

(define (last-command) (let ([all (commands-sent)]) (and (pair? all) (list-ref all (- (length all) 1)))))

(define (write-file! path content)
  (let loop ([folder (path-parent path)])
    (unless (file-exists? folder)
      (loop (path-parent folder))
      (mkdir folder)))
  (when (file-exists? path) (delete-file path))
  (with-output-to-file path (lambda () (display content))))

(define (text b) (document:text (buffers:document b)))

(define (visit! path)
  (let ([b (files:visit path)])
    (layout:switch-to-buffer b)
    (test-user:settle)
    b))

(define %said '())

(define (said!)
  (let ([s (reverse %said)])
    (set! %said '())
    s))

(define (wait-to-say text) (test-runner:wait-until (lambda () (member text %said))))

(define %answers '())

(define %asked '())

(define (answer! . answers) (set! %answers (append %answers answers)))

(define (asked!)
  (let ([a (reverse %asked)])
    (set! %asked '())
    a))

(define (%next-answer question)
  (set! %asked (cons question %asked))
  (when (null? %answers) (error 'stardust-test/server "no answer is given for" question))
  (let ([a (car %answers)])
    (set! %answers (cdr %answers))
    a))

(define %ended '())

;; A command waits for the server past test-user:settle.
(define (press-until-ended! keys command)
  (set! %ended '())
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (memq command %ended))))

(define (stardust-connection b)
  (find (lambda (c) (eq? (lsp:connection-server c) stardust:server)) (lsp:buffer-connections b)))

(define (run-program) (list (car (command-line)) "--script" (%fake) (test-runner:roots-file) (%config) (%record)))

(define (configure-run! root . settings)
  (write-file! (string-append root ".fake-run-settings") (let-values ([(p get) (open-string-output-port)]) (write settings p) (get))))

(define (run-events root)
  (let ([path (string-append root ".fake-run")])
    (if (file-exists? path)
        (call-with-input-file path
          (lambda (p) (let loop ([acc '()]) (let ([d (read p)]) (if (eof-object? d) (reverse acc) (loop (cons d acc)))))))
        '())))

(define (run-signals root) (map cadr (filter (lambda (e) (eq? (car e) 'signal)) (run-events root))))

(define (run-pid root)
  (let ([started (filter (lambda (e) (eq? (car e) 'started)) (run-events root))])
    (and (pair? started) (cadr (list-ref started (- (length started) 1))))))

(define (run-starts root) (filter (lambda (e) (eq? (car e) 'started)) (run-events root)))

(hooks:add! commands:after-command (lambda (command) (set! %ended (cons command %ended))))

(options:set! ask:message-writer (lambda (text) (set! %said (cons text %said))))

(options:set! ask:line-reader (lambda (question default) (let ([a (%next-answer (list question default))]) (if (eq? a 'default) "" a))))

(options:set! ask:line-with-candidates-reader
  (lambda (question candidates default) (%next-answer (list question default))))

(options:set! ask:yes-or-no-reader (lambda (question) (%next-answer question)))

(options:set! ask:file-name-reader (lambda (question . rest) (%next-answer (list question (and (pair? rest) (car rest))))))

(options:set! ask:choice-reader
  (lambda (question choices)
    (let ([a (%next-answer (cons question (map car choices)))])
      (cdr (assoc a choices)))))

(write-file! (in-project "config.dust") "{plugins {<stdlib io events> database {path 'live.db'}}}\n")

(options:set! stardust:program (run-program))
