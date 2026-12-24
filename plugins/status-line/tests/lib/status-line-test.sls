#!tuna
(plugin status-line-test)
(import (buffers) (document) (views) (layout) (web) (test-user) (status-line))

(define (view) (layout:selected-view))

(define (segments footer)
  (map (lambda (e) (cons (test-user:element-attribute e "data-segment") (test-user:element-text e)))
       (test-user:elements footer "status-line-segment")))

(define (footers-in element) (test-user:elements element "status-line"))

(define status-lines
  (case-lambda
    [() (status-lines (test-user:client))]
    [(client)
     (test-user:settle)
     (map segments (footers-in (test-user:screen client)))]))

(define (%window-element client window)
  (let ([at (number->string (document:node-start (layout:view-node window)))])
    (find (lambda (e) (equal? at (test-user:element-attribute e "data-at")))
          (test-user:elements (test-user:screen client) "layout-view"))))

(define (footer window)
  (test-user:settle)
  (let ([e (%window-element (test-user:client) window)])
    (and e (let ([fs (footers-in e)]) (and (pair? fs) (car fs))))))

(define (status window)
  (let ([f (footer window)])
    (and f (segments f))))

(define (segment-names window) (map car (status window)))

(define (segment-text window name)
  (let ([s (assoc (if (symbol? name) (symbol->string name) name) (status window))])
    (and s (cdr s))))

;; A keymap's mark is "k", its number and its state.
(define (mark-number keymap)
  (let ([mark (views:keymap-mark keymap)])
    (string->number (substring mark 1 (let loop ([i 1]) (if (and (< i (string-length mark)) (char-numeric? (string-ref mark i))) (loop (+ i 1)) i))))))

;; The release a page sends for a click on a window's line, as the last
;; screen has it: the marks of the line and of everything around it.
(define (release-item window button)
  (test-user:settle)
  (let* ([f (footer window)]
         [names (lambda (e)
                  (let ([at (test-user:element-attribute e "data-tuna-at")]) (if at (list at) '())))]
         [chain (let walk ([node (test-user:screen (test-user:client))] [above '()])
                  (cond
                    [(eq? node f) (cons node above)]
                    [(and (pair? node) (symbol? (car node)))
                     (exists (lambda (child) (walk child (cons node above))) (cdr node))]
                    [else #f]))])
    (list (cons "type" "pointer") (cons "action" "up") (cons "button" button) (cons "clicks" 1) (cons "mods" '#())
          (cons "at" (list->vector (apply append (map names chain)))) (cons "in" '#(0.5 0.5)))))

;; A user clicks a segment where it is drawn, or the line off every
;; segment, so the page sends the marks of what was clicked.
(define (click! window button . segment-keymaps)
  (test-user:settle)
  (let* ([client (test-user:client)] [f (footer window)]
         [element (if (null? segment-keymaps)
                      f
                      (let ([word (format "k~a" (mark-number (car segment-keymaps)))])
                        (find (lambda (e)
                                (let ([mark (test-user:element-attribute e "data-tuna-at")])
                                  (and mark (member word (%words mark)))))
                              (test-user:elements-with f "data-tuna-at"))))])
    (test-user:click-element! client element (format "<mouse-~a>" button))))

(define (%words s)
  (let loop ([cs (string->list s)] [word '()] [acc '()])
    (cond
      [(null? cs) (reverse (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [(char=? (car cs) #\space) (loop (cdr cs) '() (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [else (loop (cdr cs) (cons (car cs) word) acc)])))

(define (raised? who message)
  (lambda (c)
    (and (who-condition? c) (eq? who (condition-who c))
         (message-condition? c) (string=? message (condition-message c)))))
