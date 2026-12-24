#!tuna
(plugin (chat moves))
(import (hooks) (saved) (chat source))

(hooks:define-hook changed "Called with a conversation when a move of its agent begins, goes on or ends.")

(define-enumeration state (asking stopping moving waiting) %states)

;; content is held from the moment it leaves the prompt until the agent has
;; it or the prompt has it back; it is #f to move alone. unsent? says of a
;; move from before that its agent was asked for nothing.
(define-record-type (%move %make-move move?)
  (sealed #t)
  (fields (immutable session %move-session) (immutable place move-place) (immutable content move-content) (mutable from move-from %move-from-set!)
          (mutable state move-state %move-state-set!) (mutable summary? move-summary? %move-summary?-set!) (mutable task move-task %move-task-set!)
          (immutable unsent? move-unsent?) (mutable stopped? move-stopped? %move-stopped?-set!)))

(define %moves (make-weak-eq-hashtable))

(define (move-of c) (hashtable-ref %moves c #f))

(define (under-way? c)
  (let ([m (move-of c)]) (and m (memq (move-state m) (list (state stopping) (state moving))) #t)))

(define (%kept? v)
  (and (vector? v) (fx= (vector-length v) 6) (memq (vector-ref v 5) (list (state asking) (state stopping) (state moving) (state waiting))) (symbol? (vector-ref v 0)) (string? (vector-ref v 1)) (string? (vector-ref v 2))
       (or (not (vector-ref v 3)) (string? (vector-ref v 3))) (chat/source:content? (vector-ref v 4))))

(saved:define-saved %kept '() (lambda (v) (and (list? v) (for-all %kept? v))))

(define (kept-contents) (map (lambda (v) (vector-ref v 4)) (%kept)))

(define (%others entry id) (remp (lambda (v) (and (eq? (vector-ref v 0) (car entry)) (equal? (vector-ref v 1) id))) (%kept)))

(define (%keep! entry m)
  (when (and (move-content m) (%move-session m))
    (saved:set! %kept
      (cons (vector (car entry) (%move-session m) (move-place m) (move-from m) (move-content m) (move-state m)) (%others entry (%move-session m))))))

(define (begin! entry c place content)
  (when (move-of c)
    (assertion-violation 'chat/moves:begin! "a move is under way" c))
  (let ([m (%make-move (chat/source:id entry c) place content #f (state asking) #f (current-task) #f #f)])
    (hashtable-set! %moves c m)
    (%keep! entry m)
    (changed c)
    m))

(define (go-on! entry c m now summary?)
  (%move-state-set! m now)
  (%move-summary?-set! m summary?)
  (%move-task-set! m (current-task))
  (%keep! entry m)
  (changed c))

(define (stop! m) (%move-stopped?-set! m #t))

(define (set-from! entry m from)
  (%move-from-set! m from)
  (%keep! entry m))

(define (end! entry c m)
  (when (eq? (move-of c) m) (hashtable-delete! %moves c))
  (when (%move-session m)
    (let ([others (%others entry (%move-session m))])
      (unless (equal? others (%kept)) (saved:set! %kept others))))
  (changed c))

;; Gives the move that an earlier Tuna, or a chat closed since, did not see
;; end.
(define (take-kept! entry c)
  (let* ([id (chat/source:id entry c)]
         [v (and id (find (lambda (v) (and (eq? (vector-ref v 0) (car entry)) (equal? (vector-ref v 1) id))) (%kept)))])
    (and v (not (move-of c))
         (let ([m (%make-move id (vector-ref v 2) (vector-ref v 4) (vector-ref v 3) (state waiting) #f #f
                    (and (memq (vector-ref v 5) (list (state asking) (state stopping))) #t) #f)])
           (hashtable-set! %moves c m)
           (changed c)
           m))))
