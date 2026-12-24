#!tuna
(import (tuna) (test) (test-user) (buffers) (views) (layout))

(define (view) (layout:selected-view))

(define (place-mark v position)
  (format "t~a v~a.~a.~a" position (views:id v) (views:shown-count v) (buffers:version (views:buffer v))))

(test "item-posn gives the view and the position an item's at names, and its caret's count from the mark"
  (test-user:show! "one |two")
  (let* ([v (view)] [posn (views:item-posn (list (cons "at" (vector (place-mark v 2)))))])
    (check-equal? (list v 2) (list (views:posn-view posn) (views:posn-point posn))))
  (let* ([v (view)] [mark (place-mark v 0)]
         [posn (views:item-posn (list (cons "at" (vector mark)) (cons "caret" (vector mark 5))))])
    (check-equal? 5 (views:posn-point posn))))

(test "a position named before an edit is followed through it"
  (test-user:show! "one |two")
  (let* ([v (view)] [item (list (cons "at" (vector (place-mark v 4))))])
    (buffers:replace! (views:buffer v) 1 1 "zero ")
    (check-equal? 9 (views:posn-point (views:item-posn item)))))

(test "an item naming no view gives #f"
  (test-user:show! "one |two")
  (check-equal? #f (views:item-posn (list (cons "at" (vector "t3" "part:status"))))))

(test "a view that shows other text since raises an error"
  (test-user:show! "one |two")
  (let* ([v (view)] [item (list (cons "at" (vector (place-mark v 2))))])
    (test-user:show! "other|")
    (check-raises (lambda (c) (and (error? c) (string=? "Stale place: what the page pointed at is gone" (condition-message c))))
      (views:item-posn item))))

(test "an item without at, or with a malformed caret, is refused"
  (for-each
    (lambda (item)
      (check-raises (lambda (c) (and (assertion-violation? c) (string=? "not an item naming a place" (condition-message c))))
        (views:item-posn item)))
    (list '() '(("at" . "t1")) (list (cons "at" (vector "t1")) (cons "caret" (vector "t1"))) 'item)))
