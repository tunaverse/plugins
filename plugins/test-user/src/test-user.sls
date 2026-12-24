#!tuna
(plugin test-user)
(import (web) (keys) (layout) (views) (buffers) (document) (haml) (json) (test-runner))

(define-record-type %page
  (sealed #t)
  (fields (mutable screen) (mutable sxml) (mutable title) (mutable calls) (mutable screened) (mutable held) answered))

(define %pages (make-weak-eq-hashtable))

(define %answered? #f)

(define open-client
  (case-lambda
    [() (%open-client #f)]
    [(screened)
     (unless (procedure? screened)
       (assertion-violation 'test-user:open-client "not a procedure" screened))
     (%open-client screened)]))

(define (%open-client screened)
  (letrec* ([page (make-%page #f #f #f '()
                              (or screened (lambda (client) (%answer-asked! page client)))
                              #f (make-eqv-hashtable))]
            [client (web:open-client
                      (lambda (client screen title)
                        (%page-screen-set! page screen)
                        (%page-sxml-set! page #f)
                        (%page-title-set! page title)
                        ;; What the page posts in answer resumes a command,
                        ;; which continues in a later batch.
                        (when ((%page-screened page) client) (set! %answered? #t)))
                      ;; A call is something the page was given, as a
                      ;; screen is, and may want an answer; a page answers
                      ;; after the command that made the call has gone on
                      ;; to wait for it.
                      (lambda (client name value)
                        (%page-calls-set! page (cons (cons name value) (%page-calls page)))
                        (spawn-task
                          (lambda (restore)
                            (when (and (%page-screen page) ((%page-screened page) client)) (set! %answered? #t))))))])
    (hashtable-set! %pages client page)
    client))

;; This page runs none of a browser page's code, so nothing in it reads
;; a view's layout or follows a pointer, and it says so to each question
;; its screens bring, once: a command that asks is told at once, as on a
;; page that could answer, and does not wait out its limit.
(define (%answer-asked! page client)
  (and (%asks? (%page-screen page))
       (%answer-questions! page client)))

(define (%holds? text word)
  (let ([n (string-length word)] [end (string-length text)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) end)
           (or (let match ([j 0])
                 (or (fx= j n)
                     (and (char=? (string-ref word j) (string-ref text (fx+ i j)))
                          (match (fx+ j 1)))))
               (loop (fx+ i 1)))))))

;; Most screens ask nothing, and a test may send one no reader of HTML
;; takes, so a screen is read only when it can hold a question.
(define (%asks? html)
  (let ([text (utf8->string (if (bytevector? html) html (html->bytevector html)))])
    (or (%holds? text " question=\"") (%holds? text " drag=\""))))

(define (%answer-questions! page client)
  (define (answer! answered? attribute item)
    (fold-left
      (lambda (answered? element)
        (let ([q (cdr (assoc "q" (string->json (element-attribute element attribute))))])
          (cond
            [(hashtable-contains? (%page-answered page) q) answered?]
            [else
             (hashtable-set! (%page-answered page) q #t)
             (web:post-report! client (item element q))
             #t])))
      answered?
      (elements-with (screen client) attribute)))
  (answer!
    (answer! #f "question"
      (lambda (element q)
        (list (cons "type" "view") (cons "id" (string->number (element-attribute element "data-view")))
              (cons "q" q) (cons "state" "unsupported"))))
    "drag"
    (lambda (element q) (list (cons "type" "drag") (cons "q" q) (cons "changes" 'null)))))

;; What a client does with each screen it is given is its test's to say,
;; also for a client another aid opened, such as the first.
(define (set-screened! client screened)
  (unless (procedure? screened)
    (assertion-violation 'test-user:set-screened! "not a procedure" screened))
  (%page-screened-set! (%page-of 'test-user:set-screened! client) screened))

(define %first (open-client))

(define (client) %first)

(define (%page-of who client)
  (or (hashtable-ref %pages client #f)
      (assertion-violation who "not a client test-user opened" client)))

;; A batch draws its screens as it ends. A task the batch woke, such as
;; a command that a key's read or a prompt's answer resumed, continues
;; only in the next batch, and no kernel name tells whether one was woken,
;; so a second wait always follows. A page answers in a draw, so a
;; command that asked it more than once continues later still.
;; A command that holds the input has not shown its prompt, which a user
;; would wait for, and which is drawn only in a batch after its wait ends; a
;; test may mean to type behind one, so this waits a second at most.
(define (settle)
  (let ([until (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 1))])
    (define (command-waited?)
      (test-runner:wait-for-batch)
      (and (exists web:command-waits? (web:clients)) (time<? (current-time 'time-monotonic) until)))
    (let loop ()
      (set! %answered? #f)
      (let* ([first (command-waited?)] [second (command-waited?)])
        (when (or %answered? first second) (loop))))))

(define (%post-key! client key)
  (web:post-input! client (list (cons "type" "key") (cons "name" key))))

;; Each key is posted once Tuna has handled the one before, as a user who
;; types after the screen changes does.
(define (%press-key! client key)
  (%post-key! client key)
  (settle))

(define press!
  (case-lambda
    [(keys) (press! %first keys)]
    [(client keys)
     (%page-of 'test-user:press! client)
     (for-each (lambda (key) (%press-key! client key)) (keys:sequence-keys keys))]))

;; Keys posted together reach Tuna in one batch, as keys typed faster
;; than a screen comes back do. What they do may take several batches,
;; so the caller waits for what it expects.
(define press-together!
  (case-lambda
    [(keys) (press-together! %first keys)]
    [(client keys)
     (%page-of 'test-user:press-together! client)
     (for-each (lambda (key) (%post-key! client key)) (keys:sequence-keys keys))]))

(define (%char-key c)
  (case c
    [(#\space) "SPC"]
    [(#\newline) "RET"]
    [(#\tab) "TAB"]
    [else (and (keys:printing-char? c) (string c))]))

(define type!
  (case-lambda
    [(text) (type! %first text)]
    [(client text)
     (%page-of 'test-user:type! client)
     (unless (string? text)
       (assertion-violation 'test-user:type! "not a string" text))
     (let ([keys (map %char-key (string->list text))])
       (unless (for-all values keys)
         (assertion-violation 'test-user:type! "a character that is no key" text))
       (for-each (lambda (key) (%press-key! client key)) keys))]))

(define (%check-point-mark who point-mark)
  (unless (char? point-mark)
    (assertion-violation who "not a character" point-mark)))

(define show!
  (case-lambda
    [(text) (show! text #\|)]
    [(text point-mark)
     (unless (string? text)
       (assertion-violation 'test-user:show! "not a string" text))
     (%check-point-mark 'test-user:show! point-mark)
     (let ([marks (filter (lambda (i) (char=? (string-ref text i) point-mark)) (iota (string-length text)))])
       (unless (= (length marks) 1)
         (assertion-violation 'test-user:show! "not one point mark in the text" text point-mark))
       (let* ([at (car marks)]
              [b (buffers:make (buffers:free-name "*test*")
                   (string-append (substring text 0 at) (substring text (fx+ at 1) (string-length text))))]
              [v (layout:selected-view)])
         (views:set-buffer! v b)
         (views:set-point! v (document:position (buffers:document b) at (document:unit characters)))))]))

(define text
  (case-lambda
    [() (text #\|)]
    [(point-mark)
     (%check-point-mark 'test-user:text point-mark)
     (let* ([v (layout:selected-view)] [doc (buffers:document (views:buffer v))] [at (views:point v)])
       (string-append (buffers:text-between doc 0 at) (string point-mark)
                      (buffers:text-between doc at (document:length doc))))]))

(define (%given who client accessor)
  (let ([page (%page-of who client)])
    (unless (%page-screen page)
      (assertion-violation who "no screen has been given to the client" client))
    (accessor page)))

(define (%sxml who client)
  (let ([page (%page-of who client)])
    (or (%page-sxml page)
        (let ([sxml (html->sxml (%given who client %page-screen))])
          (%page-sxml-set! page sxml)
          sxml))))

(define screen
  (case-lambda
    [() (screen %first)]
    [(client) (%sxml 'test-user:screen client)]))

(define title
  (case-lambda
    [() (title %first)]
    [(client) (%given 'test-user:title client %page-title)]))

(define (%element? v)
  (and (list? v) (pair? v) (symbol? (car v)) (not (eq? (car v) '\x40;))))

(define (%check-element who v)
  (unless (%element? v)
    (assertion-violation who "not an SXML element" v)))

(define (%attributes element)
  (let ([rest (cdr element)])
    (if (and (pair? rest) (pair? (car rest)) (eq? (caar rest) '\x40;)) (cdar rest) '())))

(define (%children element)
  (let ([rest (cdr element)])
    (if (and (pair? rest) (pair? (car rest)) (eq? (caar rest) '\x40;)) (cdr rest) rest)))

(define (%attribute element name)
  (let ([a (find (lambda (a) (string=? (symbol->string (car a)) name)) (%attributes element))])
    (and a (cadr a))))

(define (%words value)
  (let loop ([chars (string->list value)] [word '()] [words '()])
    (let ([add (lambda () (if (null? word) words (cons (list->string (reverse word)) words)))])
      (cond
        [(null? chars) (reverse (add))]
        [(char-whitespace? (car chars)) (loop (cdr chars) '() (add))]
        [else (loop (cdr chars) (cons (car chars) word) words)]))))

(define (%elements-where sxml keep?)
  (let walk ([node sxml])
    (if (%element? node)
        (let ([below (apply append (map walk (%children node)))])
          (if (keep? node) (cons node below) below))
        '())))

(define (elements sxml class)
  (%check-element 'test-user:elements sxml)
  (unless (string? class)
    (assertion-violation 'test-user:elements "not a string" class))
  (%elements-where sxml
    (lambda (node)
      (let ([value (%attribute node "class")])
        (and value (member class (%words value)))))))

(define (elements-with sxml name)
  (%check-element 'test-user:elements-with sxml)
  (unless (string? name)
    (assertion-violation 'test-user:elements-with "not a string" name))
  (%elements-where sxml (lambda (node) (%attribute node name))))

(define (element-text element)
  (%check-element 'test-user:element-text element)
  (call-with-string-output-port
    (lambda (p)
      (let walk ([node element])
        (cond
          [(string? node) (put-string p node)]
          [(%element? node) (for-each walk (%children node))])))))

(define (element-attribute element name)
  (%check-element 'test-user:element-attribute element)
  (unless (string? name)
    (assertion-violation 'test-user:element-attribute "not a string" name))
  (%attribute element name))

(define (%ancestry root element)
  (let walk ([node root] [above '()])
    (cond
      [(eq? node element) (cons node above)]
      [(%element? node) (exists (lambda (child) (walk child (cons node above))) (%children node))]
      [else #f])))

;; The marks a page sends for a point are those of the innermost marked
;; element under it and of every marked element around it, out to the
;; page's root.
(define (%names e)
  (let ([at (%attribute e "data-tuna-at")] [piece (%attribute e "data-tuna-piece")] [row (%attribute e "data-tuna-row")])
    (append (if at (list at) '())
            (if piece (list (string-append "p" piece)) '())
            (if row (list (string-append "r" row)) '()))))

(define (%marks chain)
  (list->vector (apply append (map %names chain))))

(define (%marked? e) (pair? (%names e)))

(define (%chain who client element)
  (or (%ancestry (%sxml who client) element)
      (assertion-violation who "not an element of the client's last screen" element)))

(define (%view-element who client view)
  (let ([id (number->string (views:id view))])
    (or (find (lambda (e) (equal? id (%attribute e "data-view")))
              (%elements-where (%sxml who client) (lambda (e) (%attribute e "data-view"))))
        (assertion-violation who "the view is not on the client's last screen" view))))

;; A view's own elements stop at a view drawn inside it, whose clicks are
;; its own.
(define (%own-elements view-element keep?)
  (let walk ([node view-element])
    (if (and (%element? node) (or (eq? node view-element) (not (%attribute node "data-view"))))
        (let ([below (apply append (map walk (%children node)))])
          (if (and (not (eq? node view-element)) (keep? node)) (cons node below) below))
        '())))

;; A text mark is a letter, where its text starts and, for a run of
;; escapes, how many characters each token is drawn as.
(define (%text-mark e)
  (let ([at (%attribute e "data-tuna-at")])
    (and at (fx> (string-length at) 1) (char=? (string-ref at 0) #\t)
         (let* ([body (substring at 1 (string-length at))]
                [x (let loop ([i 0]) (cond [(fx= i (string-length body)) #f] [(char=? (string-ref body i) #\x) i] [else (loop (fx+ i 1))]))])
           (cons (string->number (if x (substring body 0 x) body))
                 (if x (string->number (substring body (fx+ x 1) (string-length body))) 1))))))

;; A user clicks what the client was last drawn, so a position is pressed
;; on the stretch of text that holds it on that screen, the pointer over
;; that stretch and the caret in it, counted from its start; text on a
;; line not drawn cannot be clicked. The pointer is over the middle of the
;; position's character, as if the stretch were one row.
;; A position at a stretch's end, with no character of its own, is past
;; the end of its line's text: the pointer is over the line there, not
;; over the stretch or anything marked around it, and the caret is still
;; in the stretch. In text of no characters a page finds no caret.
(define (%text-spot who client view position)
  (unless (views:view? view)
    (assertion-violation who "not a view" view))
  (let ([b (views:buffer view)])
    (unless b
      (assertion-violation who "a view showing no buffer" view))
    (unless (and (fixnum? position) (fx<= 0 position) (fx< position (document:length (buffers:document b))))
      (assertion-violation who "not a position in the view's buffer" position))
    (let* ([leaves (%own-elements (%view-element who client view)
                     (lambda (e) (and (%text-mark e) (not (exists %marked? (cdr (%elements-where e %marked?)))))))]
           [spans (map (lambda (e)
                         (let ([m (%text-mark e)])
                           (list e (car m) (cdr m) (fxquotient (string-length (element-text e)) (cdr m)))))
                       leaves)]
           [on (find (lambda (s) (fx<= (cadr s) position (fx- (fx+ (cadr s) (cadddr s)) 1))) spans)]
           [found (or on (find (lambda (s) (fx= position (fx+ (cadr s) (cadddr s)))) spans))])
      (unless found
        (assertion-violation who "the position's line is not drawn" position))
      (let* ([chain (%chain who client (car found))] [count (cadddr found)] [offset (fx- position (cadr found))])
        (values (%marks (if on chain (%from-line chain)))
                (and (fx> count 0) (vector (%attribute (car found) "data-tuna-at") (fx* offset (caddr found))))
                (if on (vector (inexact (/ (+ offset 1/2) count)) 0.5) (vector 1.0 0.5)))))))

;; Text drawn in no line element is its own line.
(define (%from-line chain)
  (or (memp (lambda (e) (let ([class (%attribute e "class")]) (and class (member "line" (%words class)) #t))) chain)
      chain))

;; An element is pressed at its middle, off any text of its own, where the
;; page names the marks from the innermost marked element around it.
(define (%element-spot who client element)
  (let* ([chain (%chain who client element)] [from (memp %marked? chain)])
    (unless (and from (exists (lambda (e) (%attribute e "data-view")) from))
      (assertion-violation who "an element in no view" element))
    (%marks from)))

(define (%modifier-names event)
  (list->vector
    (fold-right (lambda (m names)
                  (case m
                    [(control) (cons "control" names)]
                    [(meta) (cons "alt" names)]
                    [(shift) (cons "shift" names)]
                    [(super) (cons "super" names)]
                    [else names]))
                '() (keys:event-modifiers event))))

;; keys reads a mouse key's parts only from an event, so the key is put
;; in one; the event made of them must name the key back.
(define (%button-fields who key action)
  (let ([event (and (string? key) (if (eq? action 'drag) (list key #t #t) (list key #t)))])
    (unless (and event (keys:event? event) (memq action (keys:event-modifiers event)))
      (assertion-violation who
        (case action
          [(drag) "not a mouse drag key"]
          [(down) "not a mouse press key"]
          [else "not a mouse click key"])
        key))
    (let* ([type (symbol->string (keys:event-basic-type event))]
           [fields (list (cons "button" (string->number (substring type 6 (string-length type))))
                         (cons "clicks" (keys:event-clicks event))
                         (cons "mods" (%modifier-names event)))])
      (unless (equal? key (keys:item-key (cons* (cons "type" "pointer") (cons "action" (if (eq? action 'down) "down" "up"))
                                                (cons "drag" (eq? action 'drag)) fields)))
        (assertion-violation who "not a mouse key a page sends" key))
      fields)))

(define (%spot-fields at caret in)
  (append (list (cons "at" at))
          (if caret (list (cons "caret" caret)) '())
          (if in (list (cons "in" in)) '())))

;; A page keeps a press until its release: the button's fields, which the
;; release repeats, the view pressed, and whether the pointer moved, which
;; makes the release a drag.
(define-record-type %held
  (sealed #t)
  (fields button-fields view (mutable moved?)))

(define (%held-of who client)
  (or (%page-held (%page-of who client))
      (assertion-violation who "no button is held" client)))

(define (%post-press! who client button-fields view spot)
  (let ([page (%page-of who client)])
    (when (%page-held page)
      (assertion-violation who "a button is already held" client))
    (%page-held-set! page (make-%held button-fields view #f))
    (web:post-input! client (append (list (cons "type" "pointer") (cons "action" "down")) button-fields spot))))

(define (%post-move! who client spot)
  (let ([held (%held-of who client)])
    (%held-moved?-set! held #t)
    (web:post-input! client (append (list (cons "type" "pointer") (cons "action" "move") (cons "mods" (vector))) spot))))

(define (%post-release! who client spot)
  (let* ([page (%page-of who client)] [held (%held-of who client)])
    (%page-held-set! page #f)
    (web:post-input! client
      (append (list (cons "type" "pointer") (cons "action" "up"))
              (if (%held-moved? held) (list (cons "drag" #t)) '())
              (%held-button-fields held) spot))))

;; A whole gesture, press to release, is posted at once, so one cut
;; short between its events leaves no button held.
(define (%post-gesture! who client button-fields start end moved?)
  (when (%page-held (%page-of who client))
    (assertion-violation who "a button is already held" client))
  (web:post-input! client (append (list (cons "type" "pointer") (cons "action" "down")) button-fields start))
  (when moved?
    (web:post-input! client (append (list (cons "type" "pointer") (cons "action" "move") (cons "mods" (vector))) end)))
  (web:post-input! client
    (append (list (cons "type" "pointer") (cons "action" "up")) (if moved? (list (cons "drag" #t)) '()) button-fields end)))

(define (%text-fields who client view position)
  (let-values ([(at caret in) (%text-spot who client view position)])
    (%spot-fields at caret in)))

(define %middle (vector 0.5 0.5))

(define click!
  (case-lambda
    [(view position) (click! %first view position "<mouse-1>")]
    [(view position key) (click! %first view position key)]
    [(client view position key)
     (let ([spot (%text-fields 'test-user:click! client view position)])
       (%post-gesture! 'test-user:click! client (%button-fields 'test-user:click! key 'click) spot spot #f)
       (settle))]))

(define click-element!
  (case-lambda
    [(element) (click-element! %first element "<mouse-1>")]
    [(element key) (click-element! %first element key)]
    [(client element key)
     (let ([spot (%spot-fields (%element-spot 'test-user:click-element! client element) #f %middle)])
       (%post-gesture! 'test-user:click-element! client (%button-fields 'test-user:click-element! key 'click) spot spot #f)
       (settle))]))

(define drag!
  (case-lambda
    [(view from to) (drag! %first view from to "<drag-mouse-1>")]
    [(view from to key) (drag! %first view from to key)]
    [(client view from to key)
     (let ([fields (%button-fields 'test-user:drag! key 'drag)]
           [start (%text-fields 'test-user:drag! client view from)]
           [end (%text-fields 'test-user:drag! client view to)])
       (%post-gesture! 'test-user:drag! client fields start end #t)
       (settle))]))

(define press-button!
  (case-lambda
    [(view position) (press-button! %first view position "<down-mouse-1>")]
    [(view position key) (press-button! %first view position key)]
    [(client view position key)
     (%post-press! 'test-user:press-button! client (%button-fields 'test-user:press-button! key 'down) view
                   (%text-fields 'test-user:press-button! client view position))
     (settle)]))

(define (%pressed-view who client)
  (%held-view (%held-of who client)))

;; The pointer moves over the text of the view pressed.
(define move-pointer!
  (case-lambda
    [(position) (move-pointer! %first position)]
    [(client position)
     (%post-move! 'test-user:move-pointer! client
                  (%text-fields 'test-user:move-pointer! client (%pressed-view 'test-user:move-pointer! client) position))
     (settle)]))

;; A page sends no marks for a release off every marked element.
(define release-button!
  (case-lambda
    [(position) (release-button! %first position)]
    [(client position)
     (%post-release! 'test-user:release-button! client
                     (if position
                         (%text-fields 'test-user:release-button! client (%pressed-view 'test-user:release-button! client) position)
                         '()))
     (settle)]))

(define (%check-cell who column row)
  (unless (and (fixnum? column) (fx>= column 0) (fixnum? row) (fx>= row 0))
    (assertion-violation who "not a cell's column and row" column row)))

;; A grid names its cells in its mark, and a point at a cell's middle is
;; that share of the grid.
(define (%cell-spot who client element column row)
  (%check-cell who column row)
  (let* ([at (%element-spot who client element)]
         [size (exists (lambda (word) (and (fx> (string-length word) 6) (string=? "cells-" (substring word 0 6))
                                           (substring word 6 (string-length word))))
                       (%words (vector-ref at 0)))])
    (unless size
      (assertion-violation who "an element that is no grid" element))
    (let* ([x (let loop ([i 0]) (if (char=? (string-ref size i) #\x) i (loop (fx+ i 1))))]
           [columns (string->number (substring size 0 x))] [rows (string->number (substring size (fx+ x 1) (string-length size)))])
      (%spot-fields at #f (vector (inexact (/ (+ column 1/2) columns)) (inexact (/ (+ row 1/2) rows)))))))

(define click-cell!
  (case-lambda
    [(element column row) (click-cell! %first element column row "<mouse-1>")]
    [(element column row key) (click-cell! %first element column row key)]
    [(client element column row key)
     (let ([spot (%cell-spot 'test-user:click-cell! client element column row)])
       (%post-gesture! 'test-user:click-cell! client (%button-fields 'test-user:click-cell! key 'click) spot spot #f)
       (settle))]))

(define drag-cells!
  (case-lambda
    [(element from-column from-row to-column to-row)
     (drag-cells! %first element from-column from-row to-column to-row "<drag-mouse-1>")]
    [(element from-column from-row to-column to-row key)
     (drag-cells! %first element from-column from-row to-column to-row key)]
    [(client element from-column from-row to-column to-row key)
     (let ([fields (%button-fields 'test-user:drag-cells! key 'drag)]
           [start (%cell-spot 'test-user:drag-cells! client element from-column from-row)]
           [end (%cell-spot 'test-user:drag-cells! client element to-column to-row)])
       (%post-gesture! 'test-user:drag-cells! client fields start end #t)
       (settle))]))

(define (%wheel-fields who key)
  (let ([event (and (string? key) (list key #t))])
    (unless (and event (keys:event? event)
                 (memq (keys:event-basic-type event) '(wheel-up wheel-down wheel-left wheel-right)))
      (assertion-violation who "not a wheel key" key))
    (let* ([fields (list (cons "turn" (case (keys:event-basic-type event)
                                        [(wheel-up) (vector 0 -1)]
                                        [(wheel-down) (vector 0 1)]
                                        [(wheel-left) (vector -1 0)]
                                        [else (vector 1 0)]))
                         (cons "mods" (%modifier-names event)))])
      (unless (equal? key (keys:item-key (cons* (cons "type" "pointer") (cons "action" "wheel") fields)))
        (assertion-violation who "not a wheel key a page sends" key))
      fields)))

(define (%takes-wheel? e)
  (exists (lambda (a) (let ([name (symbol->string (car a))]) (and (fx>= (string-length name) 13) (string=? "data-on:wheel" (substring name 0 13)))))
          (%attributes e)))

(define (%grid? mark) (and mark (member "grid" (%words mark)) #t))

;; A page sends a wheel's turn only from an element that takes the wheel,
;; with that element's marks, and over a grid the cell it is turned in.
(define wheel!
  (case-lambda
    [(element column row key) (wheel! %first element column row key)]
    [(client element column row key)
     (let ([fields (%wheel-fields 'test-user:wheel! key)] [chain (and (%element? element) (%chain 'test-user:wheel! client element))])
       (let ([part (and chain (find %takes-wheel? chain))])
         (unless part
           (assertion-violation 'test-user:wheel! "an element in none that takes the wheel" element))
         (web:post-input! client
           (append (list (cons "type" "pointer") (cons "action" "wheel")) fields
                   (if (%grid? (%attribute part "data-tuna-at"))
                       (%cell-spot 'test-user:wheel! client part column row)
                       (%spot-fields (%element-spot 'test-user:wheel! client part) #f #f))))
         (settle)))]))

(define take-page-calls!
  (case-lambda
    [() (take-page-calls! %first)]
    [(client)
     (let* ([page (%page-of 'test-user:take-page-calls! client)] [calls (reverse (%page-calls page))])
       (%page-calls-set! page '())
       calls)]))
