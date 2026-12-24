#!tuna
(import (tuna) (test) (buffers) (document) (buffers key-hash) (buffers-test md) (buffers-test))

(define (root-node b) (document:token (buffers:document b) 0))

(define (pick choices) (vector-ref choices (random (vector-length choices))))

;; Two keys may be equal, and a key may change its node's kind, since a
;; caller's data may.
(define (random-children n)
  (map (lambda (i)
         (let ([kind (pick '#(buffers-test/md:para buffers-test/md:para buffers-test/md:item))]
               [key (pick '#(#f "a" "b" "c" "d" ("d" . 1) ("d" . 2) e))]
               [content (pick '#(() ("one") ("one two") ("one " (buffers-test/md:link () "li") "nk") ("two " (buffers-test/md:link () "link"))))])
           `(,kind ,(if key `((key . ,key)) '()) ,@content "\n")))
       (iota n)))

(test "reconcile! gives the document a plain replacement does, for random lists of keyed and unkeyed children, and then makes no edit"
  (random-seed 11)
  (let ([b (buffers-test:fresh '(buffers-test/md:doc ()))])
    (do ([i 0 (+ i 1)]) ((= i 2000))
      (let ([children (random-children (random 9))])
        (buffers:reconcile! b (root-node b) children)
        (unless (document:same-tokens? (document:from-datum `(buffers-test/md:doc () ,@children)) (buffers:document b))
          (check-equal? `(buffers-test/md:doc () ,@children) (buffers-test:root b)))
        (let ([version (buffers:version b)])
          (buffers:reconcile! b (root-node b) children)
          (check-equal? version (buffers:version b)))))))

(test "a list with one child more is one insertion, and the anchors on both sides of it stay in their children"
  (let* ([para (lambda (name) `(buffers-test/md:para ((key . ,name)) ,name "\n"))]
         [b (buffers-test:fresh `(buffers-test/md:doc () ,@(map para '("a" "b" "d"))))]
         [in-a (buffers:anchor b 3)] [in-d (buffers:anchor b 11)])
    (buffers:reconcile! b (root-node b) (map para '("a" "b" "c" "d")))
    (check-equal? '(1 3 15 #f)
      (list (buffers:version b) (buffers:anchor-position in-a) (buffers:anchor-position in-d) (buffers:anchor-deleted? in-d)))))

(test "keys are told apart by all their characters, and equal keys share a hash"
  (let ([hashes (make-eqv-hashtable)])
    (do ([i 0 (+ i 1)]) ((= i 10000))
      (hashtable-set! hashes (key-hash (string-append "/home/groucho/archive/photograph-" (number->string (+ 10000 i)) "-from-the-camera.jpeg")) #t))
    (check (> (hashtable-size hashes) 9990)))
  (for-each
    (lambda (key) (check-equal? (key-hash key) (key-hash (document:node-attribute (document:token (document:from-datum `(x ((key . ,key)))) 0) 'key))))
    (list "path" 'name 12 1.5 '("a" b (3 . "c")) '#("a" 1) '() #t #\a)))
