#!tuna
(plugin clipboard)
(import (web) (views) (layout) (keys) (editing) (kill-ring) (ask) (hooks) (options) (tables))

;; A paste puts its text on the kill ring, where this plugin would copy
;; it back to the computer's clipboard, which holds it already.
(define %pasting (make-thread-parameter #f))

(define (%text item key)
  (let ([text (cdr (or (assoc key item) '(#f . #f)))])
    (unless (string? text)
      (assertion-violation 'clipboard "not a clipboard item" item))
    text))

(define (%paste client item)
  (let ([text (%text item "text")])
    (parameterize ([%pasting text])
      (views:call-with-view (layout:selected-view)
        (lambda () (keys:run-as-input client editing:paste text))))))

(define (copy-to! client text)
  (unless (web:client? client)
    (assertion-violation 'clipboard:copy-to! "not a client" client))
  (unless (string? text)
    (assertion-violation 'clipboard:copy-to! "not a string" text))
  (web:call-page! client "tunaCopy" text))

(define (copy entry)
  (let ([text (kill-ring:text entry)] [client (web:current-client)])
    (when (and client (not (equal? text (%pasting))))
      (copy-to! client text))))

;; A browser offers its clipboard only to a page served over HTTPS or
;; from localhost, and may refuse it when the page is not focused.
(define (%failed client item)
  (ask:message
    (if (equal? (cdr (or (assoc "outcome" item) '(#f . #f))) "unavailable")
        "Copy failed: the page has no clipboard, which needs HTTPS or localhost"
        (format "Copy failed: the browser refused the clipboard (~a)" (%text item "reason")))))

;; The command that copied has said it did, which was only half true.
(define (%refused client name)
  (when (string=? name "tunaCopy")
    (ask:message "Copied in Tuna; too large for the computer's clipboard")))

(options:define-option media-size-limit 25000000 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "The most bytes one paste or drop puts in buffers, all its files together; a larger one is refused with a message before any byte is sent.")

(options:define-option media-seconds 60 (lambda (v) (and (real? v) (< 0 v 3600)))
  "The seconds a paste or drop waits for its page to send the files' bytes; then it fails and the keys typed meanwhile are not run.")

;; An upload runs on a server thread, so the bytes it brings for the
;; question a command waits on are kept under the lock. A client waits
;; on one question at a time.
(define %lock (make-mutex))
(define %waiting (make-eq-hashtable))

(define (%waited-slot client q i size)
  (with-mutex %lock
    (let ([w (eq-hashtable-ref %waiting client #f)])
      (and w (eqv? (car w) q) (fx< i (vector-length (cdr w)))
           (let ([slot (vector-ref (cdr w) i)]) (and (fx= (car slot) size) slot))))))

(define (%upload client body)
  (let ([n (bytevector-length body)])
    (when (fx>= n 8)
      (let* ([q (bytevector-u32-ref body 0 (endianness little))] [i (bytevector-u32-ref body 4 (endianness little))]
             [slot (%waited-slot client q i (fx- n 8))])
        (when slot
          (let ([bytes (make-bytevector (fx- n 8))])
            (bytevector-copy! body 8 bytes 0 (fx- n 8))
            (with-mutex %lock (set-cdr! slot bytes))))))))

;; The registration outlives the wait's pauses, at each of which the
;; task's continuation is left and the after thunk runs.
(define (%fetch client id sizes asked!)
  (let ([slots (vector-map (lambda (size) (cons size #f)) sizes)] [t (current-task)])
    (dynamic-wind
      void
      (lambda ()
        (let ([answer (options:with ([web:answer-seconds (media-seconds)])
                        (web:await client 'clipboard
                          (lambda (q)
                            (with-mutex %lock (eq-hashtable-set! %waiting client (cons q slots)))
                            (asked!)
                            (web:call-page! client "tunaSendMedia" (list (cons "q" q) (cons "id" id))))))])
          (unless (eq? (cdr (or (assoc "sent" answer) '(#f . #f))) #t)
            (error 'clipboard "the page could not send the files"))
          (let ([bytes (with-mutex %lock (vector-map cdr slots))])
            (unless (for-all values (vector->list bytes))
              (error 'clipboard "the page did not send every file"))
            bytes)))
      (lambda ()
        (unless (and t (memq (task-state t) '(paused woken)))
          (with-mutex %lock
            (let ([w (eq-hashtable-ref %waiting client #f)])
              (when (and w (eq? (cdr w) slots))
                (eq-hashtable-delete! %waiting client)))))))))

(define (%malformed item)
  (assertion-violation 'clipboard "not a clipboard item" item))

(define (%field item key) (cdr (or (assoc key item) '(#f . #f))))

(define (%media-file item value)
  (unless (and (list? value) (for-all pair? value))
    (%malformed item))
  (let ([type (%field value "type")] [name (%field value "name")] [size (%field value "size")])
    (unless (and (string? type) (string? name) (fixnum? size) (fx>= size 0))
      (%malformed item))
    (vector type name size)))

(define (%megabytes bytes) (format "~,1f MB" (/ bytes 1e6)))

(define (%too-large total limit)
  (let ([sizes (if (string=? (%megabytes total) (%megabytes limit))
                   (cons (format "~a bytes" total) (format "~a bytes" limit))
                   (cons (%megabytes total) (%megabytes limit)))])
    (errorf 'clipboard "A paste or drop of ~a is over clipboard:media-size-limit (~a)" (car sizes) (cdr sizes))))

(define (%made-by-make-media? c)
  (and (assertion-violation? c) (who-condition? c) (eq? (condition-who c) 'editing:make-media)))

;; A page keeps a paste's files until it is asked for them or told to
;; forget them, so it is told however the item's handling ends, but for a
;; pause, after which the handling goes on. A stop calls no handler,
;; only winders.
(define (%media client item)
  (let ([id (%field item "id")] [asked? #f] [t (current-task)])
    (dynamic-wind
      void
      (lambda ()
        (let ([files (%field item "files")])
          (unless (and (fixnum? id) (fx> id 0) (vector? files) (fx> (vector-length files) 0))
            (%malformed item))
          (let* ([described (map (lambda (value) (%media-file item value)) (vector->list files))]
                 [sizes (list->vector (map (lambda (d) (vector-ref d 2)) described))]
                 [fetched #f])
            (define (bytes-of i)
              (unless fetched
                (set! fetched (%fetch client id sizes (lambda () (set! asked? #t)))))
              (vector-ref fetched i))
            (let ([media (guard (c [(%made-by-make-media? c) (%malformed item)])
                           (let loop ([ds described] [i 0])
                             (if (null? ds)
                                 '()
                                 (let ([d (car ds)])
                                   (cons (editing:make-media (vector-ref d 0) (vector-ref d 1) (vector-ref d 2) (lambda () (bytes-of i)))
                                         (loop (cdr ds) (fx+ i 1)))))))]
                  [total (apply + (vector->list sizes))])
              (when (> total (media-size-limit))
                (%too-large total (media-size-limit)))
              (let ([posn (and (assoc "at" item) (views:item-posn item))])
                (if posn
                    (keys:run-as-input client editing:drop-media posn media)
                    (views:call-with-view (layout:selected-view)
                      (lambda () (keys:run-as-input client editing:paste-media media)))))))))
      (lambda ()
        (unless (or asked? (and t (memq (task-state t) '(paused woken)))
                    (not (and (fixnum? id) (fx> id 0))) (not (memq client (web:clients))))
          (web:call-page! client "tunaForgetMedia" id))))))

(tables:set! web:scripts 'clipboard "clipboard/clipboard.js")
(tables:set! web:page-attributes "data-on:click__window" "@tunaBeginCopy(evt)")
(tables:set! web:page-attributes "data-on:paste__window__prevent" "@tunaPaste(evt)")
(tables:set! web:page-attributes "data-on:dragover__window" "@tunaDragOver(evt)")
(tables:set! web:page-attributes "data-on:drop__window" "@tunaDrop(evt)")
(tables:set! web:input-handlers "paste" %paste)
(tables:set! web:input-handlers "clipboard" %failed)
(tables:set! web:input-handlers "clipboard-media" %media)
(tables:set! web:upload-handlers "clipboard-media" %upload)
(hooks:add! kill-ring:after-push copy)
(hooks:add! web:call-refused %refused)
