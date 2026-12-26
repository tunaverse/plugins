#!tuna
(plugin (pi drawing))
(import (pi client) (buffers) (document) (views) (web) (haml) (tables) (chat drawing) (chat pictures) (chat questions) (chat text))

(define (%refuse-edits node edit) #f)

(define (%attribute node name) (document:node-attribute node name #f))

(define (%draw-summary node view)
  (haml (:div.pi-summary.chat-block ([data-open (%attribute node 'open)]) (views:draw-children view node))))

(define (%draw-extension-message node view)
  (haml (:div.pi-extension-message.chat-block ([data-open (%attribute node 'open)]) (views:draw-children view node))))

(define (%draw-widget node view)
  (haml (:div.pi-widget (views:draw-children view node))))

(buffers:define-kind summary (content nodes) (consent %refuse-edits) (draw %draw-summary))
(buffers:define-kind extension-message (content nodes) (consent %refuse-edits) (draw %draw-extension-message))
(buffers:define-kind widget (consent %refuse-edits) (draw %draw-widget))

;; What is folded unless asked for: a command may write one endless line.
(define (%short? s)
  (let ([n (string-length s)])
    (let loop ([i 0] [lines 1])
      (cond [(or (fx> n 3000) (fx> lines 12)) #f] [(fx= i n) #t] [else (loop (fx+ i 1) (if (char=? (string-ref s i) #\newline) (fx+ lines 1) lines))]))))

(define (%end-of-line s)
  (let ([n (string-length s)]) (if (fx> n 300) (string-append "…" (substring s (fx- n 299) n)) s)))

(define (argument arguments name)
  (let ([a (and (pair? arguments) (assoc name arguments))])
    (and a (string? (cdr a)) (cdr a))))

(define (main-argument call)
  (let ([arguments (pi/client:tool-call-arguments call)])
    (or (argument arguments "command") (argument arguments "path")
        (let ([s (find (lambda (a) (and (pair? a) (string? (cdr a)))) (if (list? arguments) arguments '()))])
          (and s (cdr s)))
        "")))

(define (%seconds s)
  (cond
    [(< s 1/10) (string-append (number->string (exact (round (* s 1000)))) " ms")]
    [(< s 10) (string-append (number->string (/ (round (* (inexact s) 10)) 10)) " s")]
    [else (string-append (number->string (exact (round s))) " s")]))

(define (%call-kind tool)
  (case tool
    [("bash") (chat/drawing:call-kind command)]
    [("read") (chat/drawing:call-kind read)]
    [("edit" "write") (chat/drawing:call-kind edit)]
    [("grep" "find") (chat/drawing:call-kind search)]
    [else (chat/drawing:call-kind other)]))

(define (%targets call)
  (let ([path (and (member (pi/client:tool-call-name call) '("read" "edit" "write")) (argument (pi/client:tool-call-arguments call) "path"))])
    (if path (list path) '())))

(define (header-subject chat call)
  (let ([path (argument (pi/client:tool-call-arguments call) "path")] [main (main-argument call)])
    (if (and path (string=? main path))
        (chat/drawing:path-subject (chat/drawing:short-path path (pi/client:chat-directory chat)))
        (first-line main))))

(define (figures chat images)
  (if (null? images) '() (list (chat/pictures:figures chat 'images (map chat/pictures:from-base64 images)))))

(define (%tool-header chat call)
  (let* ([images (length (pi/client:tool-call-images call))]
         [details (filter values
                   (list (and (pi/client:tool-call-duration call) (%seconds (pi/client:tool-call-duration call)))
                         (and (fx> images 0) (string-append (number->string images) (if (fx= images 1) " image" " images")))
                         (let ([state (pi/client:tool-call-state call)])
                           (cond
                             [(eq? state (pi/client:tool-state failed)) "failed"]
                             [(eq? state (pi/client:tool-state running)) "running"]
                             [else #f]))))])
    (chat/drawing:call-header (pi/client:tool-call-name call) (header-subject chat call) details)))

(define (%edit-diff call)
  (let ([edits (let ([a (and (pair? (pi/client:tool-call-arguments call)) (assoc "edits" (pi/client:tool-call-arguments call)))])
                 (if (and a (vector? (cdr a))) (vector->list (cdr a)) '()))])
    (apply chat/drawing:diff '((key . diff))
      (apply append
        (map (lambda (e) (chat/drawing:changed-lines (argument e "oldText") (or (argument e "newText") ""))) edits)))))

;; An image is what a call that gives one was for, so it is not folded.
(define (%tool-datum chat j call open?)
  (let* ([images (pi/client:tool-call-images call)] [unfolded? (open? j (pair? images))] [output (pi/client:tool-call-output call)]
         [input (if unfolded? (chat/drawing:call-input (chat/drawing:subject-text (header-subject chat call)) (main-argument call)) '())]
         [body (cond
                 [(and unfolded? (equal? (pi/client:tool-call-name call) "edit")) (list (%edit-diff call))]
                 [(and unfolded? (not (string=? output ""))) (list (chat/drawing:output '((key . output)) (ended-line output)))]
                 [(and (eq? (pi/client:tool-call-state call) (pi/client:tool-state running)) (not (string=? output "")))
                  (list (chat/drawing:output '((key . last)) (ended-line (last-line output))))]
                 [else '()])])
    (apply chat/drawing:tool-call
      (list (cons 'key j) (cons 'state (pi/client:tool-call-state call)) (cons 'open unfolded?)
            (cons 'call-kind (%call-kind (pi/client:tool-call-name call))) (cons 'targets (%targets call)) (cons 'pictures (pair? images)))
      (%tool-header chat call) (append input body (if unfolded? (figures chat images) '())))))

(define (%text-state item)
  (if (pi/client:item-entry-id item) (chat/drawing:text-state history) (chat/drawing:text-state live)))

(define (%reply-datum chat item open?)
  (let* ([k (pi/client:item-key item)] [pending? (eq? (pi/client:reply-stop item) (pi/client:stop pending))] [parts (pi/client:reply-parts item)]
         [last-part (and (pair? parts) (car (last-pair parts)))]
         [state (if pending? (chat/drawing:text-state streaming) (%text-state item))])
    (apply chat/drawing:reply (list (cons 'key k) (cons 'stop (pi/client:reply-stop item)))
      (append
        (let loop ([parts parts] [j 0] [acc '()])
          (if (null? parts)
              (apply append (reverse acc))
              (let ([p (car parts)])
                (loop (cdr parts) (fx+ j 1)
                      (cons
                        (cond
                          [(pi/client:text? p) (chat/drawing:markdown-blocks (pi/client:text-string p) state j)]
                          [(pi/client:thinking? p)
                           (let* ([streaming? (and pending? (eq? p last-part))]
                                  [unfolded? (open? j (or streaming? (chat/drawing:thinking-shown?)))])
                             (list (chat/drawing:thought j (pi/client:thinking-string p)
                                     (if streaming? (chat/drawing:text-state streaming) (%text-state item)) unfolded? streaming?)))]
                          [else (list (%tool-datum chat j p open?))])
                        acc)))))
        (let ([stop (pi/client:reply-stop item)])
          (if (memq stop (list (pi/client:stop error) (pi/client:stop aborted)))
              (list (chat/drawing:notice '((key . stopped) (level . error))
                                          (string-append (if (eq? stop (pi/client:stop error)) "Failed" "Stopped")
                                                         (let ([e (pi/client:reply-error item)]) (if e (string-append ": " e) "")) "\n")))
              '()))))))

(define (item chat item open?)
  (cond
    [(pi/client:user-message? item)
     (apply chat/drawing:user-message (list (cons 'key (pi/client:item-key item)))
       (append (chat/drawing:message-blocks (pi/client:user-message-text item) (%text-state item) 0)
               (figures chat (pi/client:user-message-images item))))]
    [(pi/client:reply? item) (%reply-datum chat item open?)]
    [(pi/client:shell-command? item)
     (let* ([output (pi/client:shell-command-output item)] [unfolded? (open? 0 (%short? output))]
            [state (pi/client:shell-command-state item)] [exit (pi/client:shell-command-exit item)] [failed? (and (number? exit) (not (= exit 0)))]
            [details (filter values
                       (list (and failed? (string-append "exit " (number->string exit)))
                             (and (not (eq? state (pi/client:shell-state done))) (symbol->string state))
                             (and (not (pi/client:shell-command-told? item)) "the model is not told")))])
       (apply chat/drawing:tool-call
         (list (cons 'key (pi/client:item-key item)) (cons 'state (if failed? (pi/client:tool-state failed) state)) (cons 'open unfolded?))
         (chat/drawing:call-header "!" (first-line (pi/client:shell-command-line item)) details)
         (append
           (if unfolded? (chat/drawing:call-input (first-line (pi/client:shell-command-line item)) (pi/client:shell-command-line item)) '())
           (cond
             [(string=? output "") '()]
             [unfolded? (list (chat/drawing:output '((key . output)) (ended-line output)))]
             [else (list (chat/drawing:output '((key . last)) (ended-line (%end-of-line (last-line output)))))]))))]
    [(pi/client:summary? item)
     (let ([unfolded? (open? 0 #f)])
       (apply summary (list (cons 'key (pi/client:item-key item)) (cons 'open unfolded?))
         (chat/drawing:header '()
           (if (eq? (pi/client:summary-kind item) 'compaction) "Pi summarised the conversation" "Pi summarised a branch left behind")
           (let ([tokens (pi/client:summary-tokens-before item)])
             (if (number? tokens) (chat/drawing:detail '() (string-append " · " (number->string tokens) " tokens before")) ""))
           "\n")
         (if unfolded? (chat/drawing:markdown-blocks (pi/client:summary-text item) (%text-state item) 0) '())))]
    [(pi/client:extension-message? item)
     (let* ([text (pi/client:extension-message-text item)] [unfolded? (open? 0 (%short? text))])
       (apply extension-message (list (cons 'key (pi/client:item-key item)) (cons 'open unfolded?))
         (chat/drawing:header '() (chat/drawing:name '() (pi/client:extension-message-type item)) "\n")
         (if unfolded?
             (append (chat/drawing:markdown-blocks text (%text-state item) 0) (figures chat (pi/client:extension-message-images item)))
             '())))]
    [(pi/client:notice? item)
     (chat/drawing:notice (list (cons 'key (pi/client:item-key item)) (cons 'level (pi/client:notice-level item))) (ended-line (pi/client:notice-text item)))]
    [else #f]))

(define (dialog chat d)
  (let ([method (pi/client:dialog-method d)] [title (pi/client:dialog-title d)])
    (apply chat/drawing:question (list (cons 'method method))
      (chat/drawing:header '() title
        (if (and (eq? method (pi/client:method input)) (pi/client:dialog-text d))
            (chat/drawing:detail '() (string-append " · " (pi/client:dialog-text d)))
            "")
        "\n")
      (append
        (if (pi/client:dialog-message d) (list (chat/drawing:message '() (ended-line (pi/client:dialog-message d)))) '())
        (cond
          [(eq? method (pi/client:method select))
           (list (chat/drawing:answers
                   (list (cons 'key 'answers)
                         (cons 'answers (map (lambda (option) (list (cons 'label option) (cons 'key #f) (cons 'value option)))
                                             (pi/client:dialog-options d))))))]
          [(eq? method (pi/client:method input)) (list (chat/drawing:field '((key . field)) "\n"))]
          [(eq? method (pi/client:method editor)) (list (chat/drawing:field '((key . field) (lines . #t)) (or (pi/client:dialog-text d) "") "\n"))]
          [else '()])
        (list
          (cond
            [(eq? method (pi/client:method confirm))
             (chat/drawing:actions '() (chat/questions:answer-button '((value . #t)) "Yes") " " (chat/questions:answer-button '((value . #f)) "No") "\n")]
            [(eq? method (pi/client:method select)) (chat/drawing:actions '() (chat/questions:cancel-button '() "Cancel") "\n")]
            [else (chat/drawing:actions '() (chat/questions:answer-button '((value . field)) "Answer") " " (chat/questions:cancel-button '() "Cancel") "\n")]))))))

(define (%widget-datums chat placement)
  (map (lambda (w)
         (widget (list (cons 'key (pi/client:widget-key w)))
                 (apply string-append (map ended-line (if (null? (pi/client:widget-lines w)) '("") (pi/client:widget-lines w))))))
       (filter (lambda (w) (eq? (pi/client:widget-placement w) placement)) (pi/client:chat-widgets chat))))

(define (above chat open?) (%widget-datums chat 'above))

(define (below chat open?) (%widget-datums chat 'below))

(define (markdown item)
  (cond
    [(pi/client:user-message? item) (pi/client:user-message-text item)]
    [(pi/client:reply? item)
     (joined (map (lambda (p) (if (pi/client:text? p) (pi/client:text-string p) ""))
                   (filter pi/client:text? (pi/client:reply-parts item)))
              "\n\n")]
    [(pi/client:summary? item) (pi/client:summary-text item)]
    [(pi/client:extension-message? item) (pi/client:extension-message-text item)]
    [(pi/client:notice? item) (pi/client:notice-text item)]
    [(pi/client:shell-command? item) (pi/client:shell-command-output item)]
    [else #f]))

(tables:set! chat/drawing:block-kinds summary)
(tables:set! chat/drawing:block-kinds extension-message)
(tables:set! web:stylesheets 'pi "pi.css")
