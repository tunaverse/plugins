#!tuna
(import (editing) (agents) (chat) (projects) (completion) (commands) (keys) (views) (buffers) (document) (faces) (hooks) (tables))

(define %self (current-owner))

(completion:define-category command-category "An agent's commands, valued by the name and its description.")

(define (%first-line s)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length s)) s]
      [(char=? (string-ref s i) #\newline) (substring s 0 i)]
      [else (loop (fx+ i 1))])))

(define (%check-chat who c)
  (unless (chat:conversation? c)
    (assertion-violation who "not a chat" c)))

(define (%region who)
  (let* ([v (views:current)] [mark (and v (views:mark v))])
    (unless mark
      (error who "the region is empty"))
    (values (views:buffer v) (fxmin mark (views:point v)) (fxmax mark (views:point v)))))

;; Chats are read as the agents they are, so their rows and the actions on
;; them are those of every agent.
(define (%agent-of c) (let ([agents (agents:in-buffer (chat:buffer c))]) (and (pair? agents) (car agents))))

(define (%read-region-chat)
  (let-values ([(b start end) (%region 'chat-picker:add-region-to)])
    (let ([agents (filter values (map %agent-of (chat:chats-for b)))])
      (when (null? agents)
        (error 'chat-picker:add-region-to "no chat is open"))
      (let* ([a (completion:read "Add the region to chat: "
                  (list (completion:source
                          (candidates (list->vector (map (lambda (a) (cons (buffers:name (agents:buffer a)) a)) agents)))
                          (in-order)
                          (category completion:agent-category)))
                  #f
                  #f)]
             [shown (agents:buffer a)])
        (and shown (chat:conversation-of shown))))))

(commands:define-command (add-region-to [c (%read-region-chat)])
  "Adds the region to the prompt of C, as chat:add-region does, clears the mark, and shows the chat."
  (%check-chat 'chat-picker:add-region-to c)
  (let-values ([(b start end) (%region 'chat-picker:add-region-to)])
    (chat:add-to-prompt! c (chat:region-text c b start end))
    (editing:clear-marks! (views:current))
    (chat:show! c)))

(define (%word-start doc from point)
  (let loop ([i point])
    (if (and (fx> i from) (not (char-whitespace? (document:token doc (fx- i 1)))))
        (loop (fx- i 1))
        i)))

(define (%word-end doc point to)
  (let loop ([i point])
    (if (and (fx< i to) (not (char-whitespace? (document:token doc i))))
        (loop (fx+ i 1))
        i)))

(define (%with-slash dir)
  (if (and (fx> (string-length dir) 0) (char=? (string-ref dir (fx- (string-length dir) 1)) #\/))
      dir
      (string-append dir "/")))

(define (%starts-with? s part)
  (let ([n (string-length part)])
    (and (fx<= n (string-length s))
         (let loop ([i 0])
           (or (fx= i n) (and (char=? (string-ref s i) (string-ref part i)) (loop (fx+ i 1))))))))

(define (%mention-receiver emit root folder)
  (let ([under (and (%starts-with? folder root) (substring folder (string-length root) (string-length folder)))]
        [folders (projects:make-folder-collector)])
    (lambda (files)
      (cond
        [(eof-object? files) (emit 'done)]
        [under
         (let ([texts (fold-right
                        (lambda (path acc)
                          (if (%starts-with? path under)
                              (cons (substring path (string-length under) (string-length path)) acc)
                              acc))
                        '() (vector->list files))])
           (unless (null? texts)
             (emit (list->vector
                     (map (lambda (text) (cons text (string-append folder text)))
                          (append texts (vector->list (folders (list->vector texts)))))))))]))))

(define (%mention-stream folder)
  (lambda (emit)
    (let ([asking #f] [stop void])
      (define (stop!)
        (when asking (cancel-task asking))
        (set! asking #f)
        (stop)
        (set! stop void))
      (define (list-files!)
        (let ([project (guard (c [(not (or (cancelled? c) (warning-only? c))) (emit 'done) (raise c)]) (projects:find folder))])
          (set! asking #f)
          (if project
              (set! stop (projects:list-files project (%mention-receiver emit (projects:root project) folder)))
              (emit 'done))))
      (lambda (prefix)
        (stop!)
        (unless (eof-object? prefix)
          (set! asking (call-as-owner %self (lambda () (spawn-task (lambda (restore) (list-files!)))))))))))

(define (%point-in-prompt c)
  (let ([point (views:point (views:current))])
    (and (fx<= (chat:prompt-start c) point (chat:prompt-end c)) point)))

;; An @ inside a word, as in an address, starts no mention.
(define (complete-mention)
  (let* ([c (chat:current)] [point (and c (%point-in-prompt c))])
    (and point
         (let* ([b (chat:buffer c)] [doc (buffers:document b)]
                [start (%word-start doc (chat:prompt-start c) point)])
           (and (fx< start point)
                (eqv? (document:token doc start) #\@)
                (completion:region (fx+ start 1) (%word-end doc point (chat:prompt-end c))
                  (list (completion:source
                          (stream (%mention-stream (%with-slash (chat:folder-for b))))
                          (category completion:relative-file-category)))))))))

(define (%command-choices c)
  (list->vector (map (lambda (command) (cons (string-append "/" (car command)) command)) (chat:commands c))))

(define (complete-command)
  (let* ([c (chat:current)] [point (and c (%point-in-prompt c))])
    (and point
         (let ([doc (buffers:document (chat:buffer c))] [start (chat:prompt-start c)])
           (and (eqv? (document:token doc start) #\/)
                (fx= (%word-start doc start point) start)
                (completion:region start (%word-end doc point (chat:prompt-end c))
                  (list (completion:source
                          (candidates (lambda (prefix) (%command-choices c)))
                          (category command-category)))))))))

(define (annotate-command session)
  (lambda (command details)
    (if (string? (cdr command))
        (list (cons faces:shadow (%first-line (cdr command))))
        '())))

(tables:set! completion:annotators command-category annotate-command)

(hooks:add! completion:find-region complete-mention)
(hooks:add! completion:find-region complete-command)

(keys:bind! chat:prompt-keymap "TAB" completion:complete-at-point)

(tables:set! commands:region-commands add-region-to #t)
