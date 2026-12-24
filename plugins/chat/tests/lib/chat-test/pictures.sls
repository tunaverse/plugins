#!tuna
(plugin (chat-test pictures))
(import (editing) (keys) (views) (layout) (test-user) (chat-test))

;; The beginning of a PNG, which says its size, as long as is wanted.
(define (png width height length)
  (let ([b (make-bytevector length 0)])
    (bytevector-copy! #vu8(#x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a 0 0 0 13 #x49 #x48 #x44 #x52) 0 b 0 16)
    (bytevector-u32-set! b 16 width (endianness big))
    (bytevector-u32-set! b 20 height (endianness big))
    b))

(define (paste! name type bytes)
  (let ([reports (chat-test:reports-during
                   (lambda ()
                     (views:call-with-view (layout:selected-view)
                       (lambda () (keys:run-as-input (test-user:client) editing:paste-media (list (editing:make-media type name (bytevector-length bytes) (lambda () bytes))))))
                     (test-user:settle)))])
    reports))

;; A browser that has yet to send the picture: gives what sends BYTES then,
;; or #f for one that fails.
(define (paste-slowly! name)
  (let ([came #f] [size 400])
    (spawn-task
      (lambda (restore)
        (views:call-with-view (layout:selected-view)
          (lambda ()
            (keys:run-as-input (test-user:client) editing:paste-media
              (list (editing:make-media "image/png" name size
                      (lambda () (or (suspend (lambda (resume) (set! came (lambda (bytes) (resume (lambda () bytes)))))) (error 'paste "the browser is gone"))))))))))
    (test-user:settle)
    (lambda (bytes) (came bytes) (test-user:settle))))
