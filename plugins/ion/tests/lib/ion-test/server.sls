#!tuna
(plugin (ion-test server))
(import (buffers) (document) (layout) (files) (auto-mode) (hooks) (options) (commands) (ask) (processes) (test-runner) (test-user) (json)
        (lsp) (ion))

(define home (getenv "HOME"))

(define project (string-append home "/proj"))

(define (in-project name) (string-append project "/" name))

(define (%config) (string-append home "/ion.config"))

(define (%record) (string-append home "/ion.record"))

;; The fake reads its settings again before each message; the file is
;; replaced by a rename, so a message finds the old settings or the new.
(define (configure! . settings)
  (let ([new (string-append (%config) ".new")])
    (when (file-exists? new) (delete-file new))
    (with-output-to-file new (lambda () (write settings)))
    (rename-file new (%config))))

(define (%fake-arguments)
  (list "--script" (string-append (path-parent (path-parent (module-file '(ion-test server)))) "/fake-ion.ss")
        (test-runner:roots-file) (%config) (%record)))

;; Returns the port and the process of a fake ion live.
(define (listen!)
  (let* ([said #f] [ended #f]
         [p (processes:start (car (command-line)) (append (%fake-arguments) '("live"))
              (processes:line-receiver (lambda (line end) (unless (or said (eof-object? line)) (set! said line))))
              (lambda (status) (set! ended status))
              (processes:options [query-on-exit #f]))])
    (test-runner:wait-until (lambda () (or said ended)))
    (unless said (error 'ion-test/server:listen! "the fake server ended before it listened" ended))
    (values (string->number said) p)))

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
                [(char=? (string-ref all i) #\newline) (loop (+ i 1) (+ i 1) (cons (cons n (string->json (substring all start i))) acc))]
                [else (loop start (+ i 1) acc)])))
          (reverse acc)))))

(define (ref v . keys)
  (let loop ([v v] [keys keys])
    (cond
      [(null? keys) v]
      [(and (list? v) (assoc (car keys) v)) => (lambda (p) (loop (cdr p) (cdr keys)))]
      [(and (vector? v) (fixnum? (car keys)) (< (car keys) (vector-length v))) (loop (vector-ref v (car keys)) (cdr keys))]
      [else #f])))

(define (of-method method) (map cdr (filter (lambda (m) (equal? (ref (cdr m) "method") method)) (received))))

(define (connection-of method) (let ([ms (filter (lambda (m) (equal? (ref (cdr m) "method") method)) (received))]) (and (pair? ms) (car (list-ref ms (- (length ms) 1))))))

(define (wait-for method count) (test-runner:wait-until (lambda () (>= (length (of-method method)) count))))

(define (last-params method) (let ([all (of-method method)]) (and (pair? all) (ref (list-ref all (- (length all) 1)) "params"))))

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

(define (ion-connection b) (find (lambda (c) (eq? (lsp:connection-server c) ion:server)) (lsp:buffer-connections b)))

(define %said '())

(define (said!)
  (let ([s (reverse %said)])
    (set! %said '())
    s))

(define (wait-to-say text) (test-runner:wait-until (lambda () (member text %said))))

(define %answers '())

(define (answer! . answers) (set! %answers (append %answers answers)))

(define %ended '())

;; A command waits for the server past test-user:settle.
(define (start! keys)
  (set! %ended '())
  (test-user:press! keys))

(define (wait-for-end command) (test-runner:wait-until (lambda () (memq command %ended))))

(define (press-until-ended! keys command)
  (start! keys)
  (wait-for-end command))

(define (contains? s part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

(define (reports-of thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(define (hints)
  (test-user:settle)
  (map (lambda (e) (list (test-user:element-text e) (exists (lambda (t) (test-user:element-attribute t "title")) (test-user:elements-with e "title"))))
       (test-user:elements (test-user:screen) "ion-value")))

(define (program) (cons (car (command-line)) (%fake-arguments)))

(hooks:add! commands:after-command (lambda (command) (set! %ended (cons command %ended))))

(options:set! ask:message-writer (lambda (text) (set! %said (cons text %said))))

(options:set! ask:line-reader
  (lambda (question default)
    (when (null? %answers) (error 'ion-test/server "no answer is given for" question))
    (let ([a (car %answers)]) (set! %answers (cdr %answers)) a)))

(options:set! ion:program (program))

(hooks:add! ion:mode-hook lsp:ensure)
