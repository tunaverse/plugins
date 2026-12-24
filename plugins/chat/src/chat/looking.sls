#!tuna
(plugin (chat looking))
(import (hooks) (saved) (chat source) (chat rows))

(hooks:define-hook changed "Called with a conversation when the place its chat shows, or its tree, changes.")

(hooks:define-hook tree-read "Called with a conversation once its tree was read.")

;; A place in a conversation's tree that its chat shows in place of its
;; end. The agent is not told until something is sent from there. One seen
;; in passing, as point moves in the tree, stands over the look before it,
;; whose edit is still in the prompt; its place is #f for the end.
(define-record-type (%look %make-look look?)
  (sealed #t)
  (fields (immutable place look-place) (immutable edit look-edit) (immutable passing? look-passing?) (immutable under look-under)
          (mutable from look-from look-from-set!) (mutable items look-items look-items-set!)))

(define-record-type (%edit %make-edit edit?)
  (sealed #t)
  (fields (immutable given edit-given) (immutable aside edit-aside)))

(define (edit given aside) (%make-edit given aside))

(define (look place edit from items) (%make-look place edit #f #f from items))

(define (%passing-look place from items under) (%make-look place #f #t under from items))

(define %looks (make-weak-eq-hashtable))

(define (look-of c) (hashtable-ref %looks c #f))

(define (%place-kept? v)
  (and (vector? v) (fx= (vector-length v) 5) (symbol? (vector-ref v 0)) (string? (vector-ref v 1)) (string? (vector-ref v 2))
       (or (not (vector-ref v 3)) (string? (vector-ref v 3)))
       (let ([e (vector-ref v 4)])
         (or (not e) (and (list? e) (fx= (length e) 2) (for-all chat/source:content? e))))))

;; What is typed in a prompt is meant for the place its chat shows, so a
;; place is kept as the draft is.
(saved:define-saved %places '() (lambda (v) (and (list? v) (for-all %place-kept? v))))

(define (kept-contents)
  (apply append (map (lambda (p) (let ([e (vector-ref p 4)]) (or e '()))) (%places))))

(define (%keep-place! entry id l)
  (when id
    (let* ([others (remp (lambda (p) (and (eq? (vector-ref p 0) (car entry)) (equal? (vector-ref p 1) id))) (%places))]
           [e (and l (look-edit l))]
           [places (if l
                       (cons (vector (car entry) id (look-place l) (look-from l) (and e (list (edit-given e) (edit-aside e)))) others)
                       others)])
      (unless (equal? places (%places)) (saved:set! %places places)))))

(define (show-in-passing! c place from items)
  (let ([l (look-of c)])
    (hashtable-set! %looks c (%passing-look place from items (if (and l (look-passing? l)) (look-under l) l)))
    (changed c)))

(define (over-an-edit? c)
  (let ([l (look-of c)]) (and l (look-passing? l) (look-under l) (look-edit (look-under l)) #t)))

(define (end-passing! c)
  (let ([l (look-of c)])
    (when (and l (look-passing? l))
      (if (look-under l) (hashtable-set! %looks c (look-under l)) (hashtable-delete! %looks c))
      (changed c))))

;; What is typed is meant for what the chat shows, unless it is an edit's.
(define (settle-passing! entry c)
  (let ([l (look-of c)])
    (when (and l (look-passing? l))
      (cond
        [(over-an-edit? c) (end-passing! c)]
        [(look-place l) (look! entry c (look (look-place l) #f (look-from l) (look-items l)))]
        [else
         (hashtable-delete! %looks c)
         (%keep-place! entry (chat/source:id entry c) #f)
         (changed c)]))))

(define (look! entry c l)
  (hashtable-set! %looks c l)
  (%keep-place! entry (chat/source:id entry c) l)
  (changed c))

;; For chat/conversation:end-look! alone, which gives back the draft that
;; an edit set aside. ID is the session the place was in, which a chat may
;; have left.
(define (forget-look! entry c id)
  (let* ([l (look-of c)] [l (if (and l (look-passing? l) (look-under l)) (look-under l) l)])
    (when l
      (hashtable-delete! %looks c)
      (%keep-place! entry id #f)
      (changed c))
    l))

(define (set-from! entry c id)
  (let ([l (look-of c)])
    (look-from-set! l id)
    (unless (look-passing? l)
      (%keep-place! entry (chat/source:id entry c) l))))

;; A place kept by an earlier Tuna, or by a chat closed since.
(define (take-kept! entry c)
  (let* ([id (chat/source:id entry c)]
         [p (and id (find (lambda (p) (and (eq? (vector-ref p 0) (car entry)) (equal? (vector-ref p 1) id))) (%places)))])
    (and p
         (let ([l (look (vector-ref p 2) (and (vector-ref p 4) (apply %make-edit (vector-ref p 4))) (vector-ref p 3) #f)])
           (hashtable-set! %looks c l)
           l))))

(define (%node-of entry c item) ((chat/source:tree-node-of (cdr entry)) c item))

(define (items-before entry c items id)
  (let loop ([items items] [acc '()])
    (if (or (null? items) (equal? (%node-of entry c (car items)) id))
        (reverse acc)
        (loop (cdr items) (cons (car items) acc)))))

(define (read-items! entry c l)
  (let ([items ((chat/source:tree-items-at (cdr entry)) c (look-place l))])
    (look-items-set! l (if (look-edit l) (items-before entry c items (look-place l)) items))
    (changed c)))

(define (items entry c)
  (let ([l (look-of c)])
    (or (and l (look-items l)) ((chat/source:transcript-items (cdr entry)) c))))

;;; The tree

(define-record-type (%known %make-known %known?)
  (sealed #t)
  (fields (mutable key) (mutable reading?) (mutable tree) (mutable versions))
  (protocol (lambda (new) (lambda () (new #f #f #f (make-hashtable string-hash string=?))))))

(define %all-known (make-weak-eq-hashtable))

(define (%known-of c)
  (or (hashtable-ref %all-known c #f)
      (let ([k (%make-known)]) (hashtable-set! %all-known c k) k)))

(define (tree c) (%known-tree (%known-of c)))

(define (read-tree! entry c)
  (let-values ([(nodes current) ((chat/source:tree-nodes (cdr entry)) c)])
    (let ([k (%known-of c)] [t (chat/rows:tree nodes current)])
      (%known-tree-set! k t)
      (%known-versions-set! k (make-hashtable string-hash string=?))
      (changed c)
      (tree-read c)
      t)))

;; KEY says what the tree depends on, as the caller sees it. One read runs
;; at a time, and one more when the key has changed meanwhile.
(define (keep-tree! entry c key)
  (let ([k (%known-of c)])
    (unless (equal? key (%known-key k))
      (%known-key-set! k key)
      (unless (%known-reading? k)
        (%known-reading?-set! k #t)
        (spawn-task
          (lambda (restore)
            (let loop ()
              (let ([key (%known-key k)])
                ;; An agent that is not connected yet is asked again at its
                ;; next change.
                (guard (e [(%cannot-read? entry e) (when (equal? key (%known-key k)) (set! key #f) (%known-key-set! k #f))]
                          [else (%known-reading?-set! k #f) (raise e)])
                  (read-tree! entry c))
                (unless (equal? key (%known-key k)) (loop))))
            (%known-reading?-set! k #f)))))))

(define (%cannot-read? entry e)
  (or (chat/source:refused? e) (let ([refused? (chat/source:prompt-refused? (cdr entry))]) (and refused? (refused? e)))))

(define (versions c id)
  (let* ([k (%known-of c)] [t (%known-tree k)] [found (hashtable-ref (%known-versions k) id 'unset)])
    (cond
      [(not t) #f]
      [(not (eq? found 'unset)) found]
      [else
       (let* ([all (chat/rows:versions t id)] [after (member id all)]
              [v (and after (pair? (cdr all)) (cons (fx- (fx+ (length all) 1) (length after)) (length all)))])
         (hashtable-set! (%known-versions k) id v)
         v)])))

(define (label c id)
  (let* ([t (tree c)] [n (and t (chat/rows:node-of t id))]) (and n (chat/source:node-label n))))
