#!tuna
(plugin (chai drawing))
(import (chai records) (chai client) (buffers) (document) (views) (web) (haml) (tables)
        (chat drawing) (chat pictures) (chat text))

(define (%refuse-edits node edit) #f)

(define (%draw-block node view)
  (haml (:div.chai-block.chat-block ([data-open (document:node-attribute node 'open #f)]) (views:draw-children view node))))

(buffers:define-kind block (content nodes) (consent %refuse-edits) (draw %draw-block))

(define (%draw-running node view)
  (haml (:div.chai-command.chat-block ([data-open (document:node-attribute node 'open #f)]) (views:draw-children view node))))

(buffers:define-kind running (content nodes) (consent %refuse-edits) (draw %draw-running))

(define (short-argument call folder)
  "The path of CALL's chai/records:argument as it is shown, short when it is under FOLDER, or the first line of its main argument."
  (let ([path (chai/records:argument call "path")])
    (if (and path (string=? path (chai/records:main-argument call)))
        (chat/drawing:path-subject (chat/drawing:short-path path folder))
        (first-line (chai/records:main-argument call)))))

(define (%output-block text)
  (if (string=? text "") '() (list (chat/drawing:output '((key . output)) (ended-line text)))))

;;; What a call draws

(define (result-drawing call folder unfolded?)
  "Draws a call as its main chai/records:argument and, unfolded, its result."
  (values (short-argument call folder) (if unfolded? (%output-block (chai/records:call-output call)) '())))

(define (%edits call)
  (let ([v (assoc "edits" (chai/records:call-arguments call))])
    (if (and v (vector? (cdr v))) (vector->list (cdr v)) '())))

(define (%field object name)
  (let ([v (and (pair? object) (assoc name object))])
    (and v (string? (cdr v)) (cdr v))))

;; A change that did not happen says why.
(define (%failure-blocks call)
  (if (memq (chai/records:call-state call) '(done running called)) '() (%output-block (chai/records:call-output call))))

(define (edit-drawing call folder unfolded?)
  "Draws an edit as a diff of each of its replacements."
  (values (short-argument call folder)
    (if unfolded?
        (cons (apply chat/drawing:diff '((key . diff))
                (apply append
                  (map (lambda (e) (chat/drawing:changed-lines (%field e "oldText") (or (%field e "newText") ""))) (%edits call))))
              (%failure-blocks call))
        '())))

(define (write-drawing call folder unfolded?)
  "Draws a write as the lines that it writes."
  (values (short-argument call folder)
    (if unfolded?
        (cons (apply chat/drawing:diff '((key . diff)) (chat/drawing:changed-lines #f (or (chai/records:argument call "content") "")))
              (%failure-blocks call))
        '())))

(define (agent-drawing call folder unfolded?)
  "Draws the start of a subagent as its title, or the first line of its task, and, unfolded, what was said of it."
  (values (let ([title (chai/records:argument call "title")]) (first-line (if (and title (not (string=? title ""))) title (chai/records:main-argument call))))
          (if unfolded? (%output-block (chai/records:call-output call)) '())))

(define (command-drawing call folder unfolded?)
  "Draws a command as its first line and, unfolded, its output."
  (values (first-line (chai/records:main-argument call)) (if unfolded? (%output-block (chai/records:call-output call)) '())))

;;; The frame around it

(define (model-name model)
  "MODEL without its vendor; a ChatGPT model keeps the @ and the name of its account."
  (let loop ([i 0])
    (cond
      [(= i (string-length model)) model]
      [(char=? (string-ref model i) #\/) (substring model (+ i 1) (string-length model))]
      [else (loop (+ i 1))])))

;; Nothing until Chai has said, as the model of the chat above it may not be its own.
(define (%child-choices id)
  (let* ([s (chai/client:session id)] [state (and s (chai/client:session-state s))]
         [model (chai/records:ref state "model")] [effort (chai/records:ref state "effort")])
    (append (if model (list (model-name model)) '()) (if effort (list effort) '()))))

(define (%duration call)
  (let ([started (chai/records:call-started call)] [ended (chai/records:call-ended call)])
    (and started ended
         (let ([d (time-difference ended started)])
           (chat/drawing:seconds-text (+ (time-second d) (/ (time-nanosecond d) 1000000000)))))))

(define (%state-word call)
  (case (chai/records:call-state call)
    [(running) "running"]
    [(failed) "failed"]
    [(refused) "refused"]
    [(not-run) "not run"]
    [(stopped) "stopped"]
    [(unknown) "outcome unknown"]
    [(background) "goes on"]
    [else #f]))

(define (%exit-status call)
  (let ([data (chai/records:call-data call)])
    (let ([v (and (pair? data) (assoc "exit-status" data))])
      (and v (number? (cdr v)) (not (= (cdr v) 0)) (format "exit ~a" (cdr v))))))

(define (%details call)
  (filter values
    (list (%duration call)
          (let ([n (length (chai/records:call-images call))]) (and (> n 0) (string-append (number->string n) (if (= n 1) " image" " images"))))
          (%exit-status call)
          (%state-word call))))

(define (%shown-state call)
  (case (chai/records:call-state call)
    [(called running done) (chai/records:call-state call)]
    [(background) 'running]
    [else 'failed]))

(define (%call-kind name)
  (case name
    [("bash") (chat/drawing:call-kind command)]
    [("read") (chat/drawing:call-kind read)]
    [("edit" "write") (chat/drawing:call-kind edit)]
    [("grep" "find" "web_search" "recall") (chat/drawing:call-kind search)]
    [("fetch") (chat/drawing:call-kind fetch)]
    [else (chat/drawing:call-kind other)]))

(define (%targets call)
  (let ([path (and (member (chai/records:call-name call) '("read" "edit" "write")) (chai/records:argument call "path"))])
    (if path (list path) '())))

(define (%pictures files)
  (map (lambda (file) (chat/pictures:from-file (chai/client:picture-path file))) (filter values files)))

(define (%figures s images)
  (if (null? images) '() (list (chat/pictures:figures s 'images images))))

;; An image is what a call that gives one was for, so it is not folded.
(define (%call-datum s j call open? drawing-of)
  (let* ([unfolded? (and (open? j (pair? (chai/records:call-images call))) #t)]
         [folder (chai/client:session-folder s)]
         [draw (or (drawing-of (chai/records:call-name call)) result-drawing)])
    (let-values ([(subject body) (draw call folder unfolded?)])
      (let* ([child (chai/records:call-child call)]
             [header ((if child chat/drawing:subagent-call-header chat/drawing:call-header) (chai/records:call-name call) subject
                       (append (%details call) (if child (%child-choices child) '())))]
             [input (if unfolded? (chat/drawing:call-input (chat/drawing:subject-text subject) (chai/records:main-argument call)) '())]
             [last (if (and (not unfolded?) (eq? (chai/records:call-state call) 'running) (not (string=? (chai/records:call-output call) "")))
                       (list (chat/drawing:output '((key . last)) (ended-line (last-line (chai/records:call-output call)))))
                       '())])
        (apply chat/drawing:tool-call
          (append
            (list (cons 'key j) (cons 'state (%shown-state call)) (cons 'open unfolded?) (cons 'call-kind (%call-kind (chai/records:call-name call)))
                  (cons 'targets (%targets call)) (cons 'pictures (pair? (chai/records:call-images call))))
            (if child (list (cons 'subagent child)) '()))
          (cons header
            (append input body last (if unfolded? (%figures s (%pictures (chai/records:call-images call))) '()))))))))

(define (command-block call unfolded? output since button)
  "A command that goes on, above the prompt: its first line, since when, BUTTON, and unfolded its last output."
  (apply running (list (cons 'key (chai/records:call-id call)) (cons 'open unfolded?))
    (chat/drawing:header '()
      (chat/drawing:name '() (chai/records:call-name call)) " "
      (chat/drawing:subject '() (shortened (first-line (chai/records:main-argument call)) 48))
      (chat/drawing:detail '() (if (string=? since "") "" (string-append " · since " since)))
      " " button "\n")
    (if unfolded?
        (list (chat/drawing:output '((key . output)) (ended-line (if (string=? output "") "Nothing written yet" output))))
        '())))

;;; Items

;; What was there when a session was opened may be long, so its Markdown is
;; converted away from the editor; what comes after is converted at once.
(define (%text-state s item)
  (if (and (chai/records:item-time item) (time<? (chai/records:item-time item) (chai/client:session-opened s)))
      (chat/drawing:text-state history)
      (chat/drawing:text-state live)))

(define (%reply-datum s item open? drawing-of sign-in-button)
  (let* ([pending? (eq? (chai/records:reply-stop item) 'pending)] [state (if pending? (chat/drawing:text-state streaming) (%text-state s item))])
    (apply chat/drawing:reply (list (cons 'key (chai/records:item-key item)) (cons 'stop (chai/records:reply-stop item)))
      (append
        (let loop ([parts (chai/records:reply-parts item)] [j 0])
          (if (null? parts)
              '()
              (let ([p (car parts)])
                (append
                  (cond
                    [(chai/records:text? p) (chat/drawing:markdown-blocks (chai/records:text-string p) state j)]
                    [(chai/records:thinking? p)
                     (let ([unfolded? (open? j (chat/drawing:thinking-shown?))])
                       (list (chat/drawing:thought j (chai/records:thinking-string p) (%text-state s item) unfolded? #f)))]
                    [else (list (%call-datum s j p open? drawing-of))])
                  (loop (cdr parts) (+ j 1))))))
        (case (chai/records:reply-stop item)
          [(stopped) (list (chat/drawing:notice '((key . stopped) (level . error)) "Stopped\n"))]
          [(failed)
           (cons (chat/drawing:notice '((key . stopped) (level . error))
                   (ended-line (string-append "Failed" (if (chai/records:reply-error item) (string-append ": " (chai/records:reply-error item)) ""))))
             (let ([wanted (chai/records:reply-sign-in item)])
               (if wanted
                   (list (chat/drawing:actions '((key . sign-in))
                           (sign-in-button (list (cons 'vendor (car wanted)) (cons 'account (cdr wanted))) "Sign in") "\n"))
                   '())))]
          [else '()])))))

(define (%sender from)
  (let* ([id (and (prefix? "the agent " from) (substring from 10 (string-length from)))]
         [c (and id (chai/client:session id))] [title (and c (chai/client:session-title c))])
    (cond
      [(and title (not (string=? title ""))) (string-append "From the subagent " title)]
      [id "From a subagent"]
      [else (string-append "From " from)])))

(define (%news-datum s item open?)
  (let* ([text (chai/records:news-text item)] [unfolded? (and (open? 0 (chat/drawing:short-text? text)) #t)]
         [command? (prefix? "the background call" (chai/records:news-from item))])
    (apply block (list (cons 'key (chai/records:item-key item)) (cons 'open unfolded?))
      (chat/drawing:header '()
        (chat/drawing:name '() (if command? "A command that went on has ended" (%sender (chai/records:news-from item))))
        (if command? (chat/drawing:detail '() (string-append " · " (chai/records:news-call item))) "")
        "\n")
      (if unfolded?
          (if command?
              (list (chat/drawing:output '((key . output)) (ended-line text)))
              (chat/drawing:markdown-blocks text (%text-state s item) 0))
          '()))))

(define (item s item open? drawing-of sign-in-button)
  "The datum of ITEM of the session S; OPEN? says of a part whether it is unfolded, DRAWING-OF gives a tool's drawing or #f, and SIGN-IN-BUTTON makes the button under a reply that failed for want of a sign-in."
  (cond
    [(chai/records:message? item)
     (apply chat/drawing:user-message (list (cons 'key (chai/records:item-key item)))
       (append (chat/drawing:message-blocks (chai/records:message-text item) (%text-state s item) 0)
               (%figures s (%pictures (chai/records:message-images item)))))]
    [(chai/records:reply? item) (%reply-datum s item open? drawing-of sign-in-button)]
    [(chai/records:news? item) (%news-datum s item open?)]
    [(chai/records:summary? item)
     (let ([unfolded? (and (open? 0 #f) #t)] [tokens (chai/records:summary-tokens item)])
       (apply block (list (cons 'key (chai/records:item-key item)) (cons 'open unfolded?))
         (chat/drawing:header '() (if (chai/records:summary-branch? item) "A branch that was left, summarised" "Chai summarised the conversation")
           (if (number? tokens) (chat/drawing:detail '() (string-append " · " (chat/drawing:tokens-text tokens))) "")
           "\n")
         (if unfolded? (chat/drawing:markdown-blocks (chai/records:summary-text item) (%text-state s item) 0) '())))]
    [(chai/records:notice? item)
     (chat/drawing:notice (list (cons 'key (chai/records:item-key item)) (cons 'level (chai/records:notice-level item))) (ended-line (chai/records:notice-text item)))]
    [else #f]))

(define (text item)
  (cond
    [(chai/records:message? item) (chai/records:message-text item)]
    [(chai/records:reply? item) (chai/records:reply-text item)]
    [(chai/records:news? item) (chai/records:news-text item)]
    [(chai/records:summary? item) (chai/records:summary-text item)]
    [else (chai/records:notice-text item)]))

(define (location item part-key)
  (and (chai/records:reply? item) (fixnum? part-key) (< part-key (length (chai/records:reply-parts item)))
       (let ([p (list-ref (chai/records:reply-parts item) part-key)])
         (and (chai/records:call? p)
              (let ([path (chai/records:argument p "path")] [offset (assoc "offset" (chai/records:call-arguments p))])
                (and path (cons path (if (and offset (fixnum? (cdr offset)) (> (cdr offset) 0)) (cdr offset) 1))))))))

(tables:set! chat/drawing:block-kinds block)
(tables:set! chat/drawing:block-kinds running)
(tables:set! web:stylesheets 'chai "chai.css")
