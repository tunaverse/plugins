#!tuna
(import (tuna) (test-user) (test-runner) (buffers) (document) (views) (layout) (layout-split) (chat) (chat conversation) (acp client) (acp-test) (acp-test chat)
        (views-test page))

(define (long name)
  (apply string-append (map (lambda (i) (format "~a paragraph **~a** of a long reply\n\n- one of ~a\n- two of ~a\n\n" name i i i)) (iota 20))))

(define (shown-reply name)
  (let ([s (acp-test/chat:shown (getenv "HOME"))])
    (acp-test:turn! s (format "(say \"m-~a\" ~s)" name (long name)))
    (test-user:settle)
    s))

(define first (shown-reply "First"))

(layout-split:split-view! (layout:selected-view) (layout-split:direction row))

(define second (shown-reply "Second"))

(define (view-of s) (find (lambda (v) (eq? (views:buffer v) (chat/conversation:buffer s))) (layout:views)))
(define first-view (view-of first))
(define second-view (view-of second))

(define (position-of view text)
  (let* ([b (views:buffer view)] [doc (buffers:document b)] [whole (buffers:text-between doc 0 (document:length doc))])
    (let loop ([i 0])
      (if (string=? text (substring whole i (+ i (string-length text))))
          (document:position doc i (document:unit characters))
          (loop (+ i 1))))))

(define (top view)
  (let* ([doc (buffers:document (views:buffer view))] [n (document:line doc (views:edges-start (views:edges view #f)))])
    (list n (buffers:text-between doc (document:line-start doc n) (document:line-start doc (+ n 3))))))

(views-test/page:report! (views-test/page:open 200) first-view
  (document:line (buffers:document (views:buffer first-view)) (position-of first-view "First paragraph 7")) 0 #t)

(call-with-output-file "left"
  (lambda (p)
    (write (list (cons (views:id first-view) (acp/client:session-id first)) (cons (views:id second-view) (acp/client:session-id second)) (top first-view)) p))
  'replace)

(test-runner:wait-for-batch)
