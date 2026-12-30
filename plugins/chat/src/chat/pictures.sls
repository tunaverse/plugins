#!tuna
(plugin (chat pictures))
(import (commands) (files) (hooks) (rich-text) (rich-text picture) (ui) (web) (saved) (base64) (plugins) (only (plugins files) make-folders!)
        (chat source) (chat looking) (chat moves) (chat drawing) (chat text))

(hooks:define-hook changed "Called with a conversation when a picture it draws is read, or is let go.")

(define %folder (string-append (plugins:data-folder) "/chat/pictures"))

(define %private (file-options perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))

(define %largest 10000000)

(define %most-shown 50)

(define %most-bytes-shown 100000000)

(define %unused-days 30)

(define %most-bytes-sent 20000000)

(define (%points width height) (* (or width 0) (or height 0)))

(define (size-text n)
  (cond
    [(< n 1000) (format "~a bytes" n)]
    [(< n 999500) (format "~a kB" (round (/ n 1000)))]
    [else (format "~,1f MB" (/ n 1000000.0))]))

;;; Pictures given

;; read is called on another thread.
(define-record-type (%given %make-given given?)
  (sealed #t)
  (fields (immutable key given-key) (immutable size %given-size) (immutable read %given-read) (immutable kept %given-kept)))

(define (from-bytes bytes)
  (unless (bytevector? bytes) (assertion-violation 'chat/pictures:from-bytes "not a bytevector" bytes))
  (%make-given #f (bytevector-length bytes) (lambda () bytes) #f))

(define (from-base64 text)
  (unless (string? text) (assertion-violation 'chat/pictures:from-base64 "not a string" text))
  (%make-given text (fx- (fxquotient (fx* 3 (string-length text)) 4) 2) (lambda () (base64->bytevector text)) #f))

(define (from-file path)
  "A picture in a file that stays as it is, such as one named by its content."
  (unless (string? path) (assertion-violation 'chat/pictures:from-file "not a string" path))
  (%make-given path (if (file-regular? path) (call-with-port (open-file-input-port path) port-length) 0) (lambda () (%file-bytes path)) #f))

(define (from-kept picture)
  (%make-given (chat/source:picture-name picture) (chat/source:picture-size picture) (lambda () (%file-bytes (path picture))) picture))

(define (path picture) (string-append %folder "/" (chat/source:picture-name picture)))

(define (%file-bytes path)
  (cond
    [(not (file-regular? path)) (%no-picture "is no longer there")]
    [else
     (call-with-port (open-file-input-port path)
       (lambda (port)
         (let ([bytes (get-bytevector-all port)]) (if (eof-object? bytes) (bytevector) bytes))))]))

(define-condition-type &no-picture &error %make-no-picture %no-picture?)

(define (%no-picture why) (raise (condition (%make-no-picture) (make-message-condition why))))

(define (%too-large size) (format "is too large: ~a, and ~a is the most" (size-text size) (size-text %largest)))

;; What it is, from its bytes alone: an agent may call anything a picture.
(define-record-type (%read-picture %make-read %read?) (sealed #t) (fields bytes type width height base64))

(define (%read given encode?)
  (guard (c [(%no-picture? c) (condition-message c)]
            [(invalid-base64? c) "came broken"]
            [(i/o-error? c) "cannot be read"])
    (when (> (%given-size given) %largest) (%no-picture (%too-large (%given-size given))))
    (let ([bytes ((%given-read given))])
      (let-values ([(type width height) (picture-facts bytes)])
        (unless type (%no-picture "is not a PNG, JPEG, GIF or WebP picture"))
        (unless (and width height) (%no-picture "does not say how large it is"))
        (unless (picture-points-fit? (%points width height) 0)
          (%no-picture (format "is too large: ~a, and ~a million points are the most" (dimensions-text width height) (quotient most-picture-points 1000000))))
        (%make-read bytes type width height (and encode? (bytevector->base64 bytes)))))))

(define (%on-thread thunk)
  (let-values ([(how detail)
                (join-task (fork-task (lambda (restore) (guard (c [(not (cancelled? c)) (cons 'raised c)]) (cons 'returned (thunk))))))])
    (cond
      [(not (eq? how 'returned)) (error 'chat/pictures (format "the work was ~a" how))]
      [(eq? (caar detail) 'raised) (raise (cdar detail))]
      [else (cdar detail)])))

;;; Pictures kept

(define %types '(("image/png" . "png") ("image/jpeg" . "jpg") ("image/gif" . "gif") ("image/webp" . "webp")))

(define (%type picture)
  (let ([name (chat/source:picture-name picture)])
    (car (find (lambda (t) (suffix? (string-append "." (cdr t)) name)) %types))))

(define (%keep-read! r)
  (make-folders! %folder #o700)
  (let* ([t (current-time 'time-utc)] [name (format "~a-~a.~a" (time-second t) (time-nanosecond t) (cdr (assoc (%read-picture-type r) %types)))]
         [path (files:write-new! %folder name (%read-picture-bytes r) %private)])
    (%sweep-once!)
    (let ([picture (chat/source:picture (path-last path) (%read-picture-width r) (%read-picture-height r) (bytevector-length (%read-picture-bytes r)))])
      (%note-base64! picture r)
      picture)))

;; Made where a picture is read, away from the main loop, and let go once
;; it is sent: it takes five times the picture's size.
(define %base64s (make-weak-eq-hashtable))

(define (%note-base64! picture r) (when (%read-picture-base64 r) (hashtable-set! %base64s picture (%read-picture-base64 r))))

(define (keep! given what)
  (or (%given-kept given)
      (let ([r (%on-thread (lambda () (%read given #t)))])
        (when (string? r) (chat/source:refuse (string-append what " " r)))
        (%keep-read! r))))

;; What comes back to the prompt keeps its words whatever becomes of its
;; pictures.
(define (content text givens)
  (let loop ([givens givens] [kept '()])
    (cond
      [(null? givens) (chat/source:content text (reverse kept))]
      [else
       (loop (cdr givens)
         (guard (c [(chat/source:refused? c) (report-warning 'chat "An image that came back ~a" (condition-message c)) kept])
           (cons (keep! (car givens) "") kept)))])))

;; Each picture's media type and its bytes as base64. It does not pause:
;; what is said next would overtake what waits here.
(define (encoded pictures)
  (map (lambda (p)
         (let ([made (hashtable-ref %base64s p #f)])
           (hashtable-delete! %base64s p)
           (cons (%type p)
             (or made
                 (bytevector->base64
                   (guard (c [(%no-picture? c) (chat/source:refuse (string-append "An attached image " (condition-message c) "; take it out to send the rest"))])
                     (%file-bytes (path p))))))))
       pictures))

;; Why C cannot be sent PICTURES, or #f.
(define (refusal entry c pictures)
  (let ([size (apply + (map chat/source:picture-size pictures))])
    (cond
      [(null? pictures) #f]
      [(chat/source:pictures-refusal entry c pictures)]
      [(> size %most-bytes-sent) (format "a message holds ~a of images at most, and these are ~a" (size-text %most-bytes-sent) (size-text size))]
      [else #f])))

;; A source that is not loaded may name files that nobody sees here, so
;; nothing is let go until each that was ever here is.
(saved:define-saved %sources '() (lambda (v) (and (list? v) (for-all symbol? v))))

(define %swept? #f)

(define (%all-sources-here?)
  (let ([here (map car (chat/source:source-entries))])
    (and (for-all (lambda (name) (memq name here)) (%sources))
         (begin (saved:set! %sources here) #t))))

(define (%sweep-once!)
  (unless (or %swept? (not (%all-sources-here?)))
    (set! %swept? #t)
    (let ([named (map chat/source:picture-name
                   (apply append
                     (map chat/source:content-pictures
                       (append (apply append (map (lambda (e) (append (map cdr ((chat/source:prompt-drafts (cdr e)))) (let ([holds (chat/source:prompt-holds (cdr e))]) (if holds (holds) '()))))
                                       (chat/source:source-entries)))
                               (chat/moves:kept-contents) (chat/looking:kept-contents)))))]
          [before (- (time-second (current-time 'time-utc)) (* 86400 %unused-days))])
      (fork-task
        (lambda (restore)
          (for-each
            (lambda (name)
              (guard (c [(i/o-error? c) (void)])
                (let ([path (string-append %folder "/" name)])
                  (when (and (not (member name named)) (< (time-second (file-modification-time path)) before))
                    (delete-file path)))))
            (directory-list %folder)))))))

;;; Pictures drawn

(define-record-type (%drawn %make-drawn %drawn?)
  (sealed #t)
  (fields (immutable given %drawn-given) (mutable number %drawn-number %drawn-number-set!) (mutable state %drawn-state %drawn-state-set!)
          (mutable address %drawn-address %drawn-address-set!) (mutable size %drawn-size %drawn-size-set!)
          (mutable width %drawn-width %drawn-width-set!) (mutable height %drawn-height %drawn-height-set!)))

(define %last-number 0)

(define (%next-number!) (set! %last-number (fx+ %last-number 1)) %last-number)

;; Each conversation's pictures by their keys. An agent tells a picture
;; again as another string, and hashing one whole takes long.
(define %albums (make-weak-eq-hashtable))

(define (%key-hash key)
  (let ([n (string-length key)])
    (string-hash (string-append (number->string n) (substring key 0 (fxmin n 200)) (substring key (fxmax 0 (fx- n 200)) n)))))

(define (%new-album) (make-hashtable %key-hash (lambda (a b) (or (eq? a b) (string=? a b)))))

(define (%drawn-of c) (let ([album (hashtable-ref %albums c #f)]) (if album (vector->list (hashtable-values album)) '())))

(define %version 0)

(define (version) %version)

(define (%changed! c)
  (set! %version (fx+ %version 1))
  (changed c))

(define %noted #f)

(define (call-noting-pictures thunk)
  (fluid-let ([%noted '()])
    (let ([v (thunk)]) (values v %noted))))

(define (%drawn-for! c given)
  (let* ([album (or (hashtable-ref %albums c #f) (let ([a (%new-album)]) (hashtable-set! %albums c a) a))]
         [d (or (hashtable-ref album (given-key given) #f)
                (let ([d (%make-drawn given (%next-number!) 'waiting #f #f #f #f)]) (hashtable-set! album (given-key given) d) d))])
    (when (and %noted (not (memq d %noted))) (set! %noted (cons d %noted)))
    d))

(define (%image d words) (rich-text:image (list (cons 'src (%drawn-address d)) (cons 'alt words) (cons 'width (%drawn-width d)) (cons 'height (%drawn-height d)))))

(define (dimensions-text width height) (and width height (format "~a × ~a" width height)))

(define (image c given)
  (let* ([d (%drawn-for! c given)] [state (%drawn-state d)] [dimensions (dimensions-text (%drawn-width d) (%drawn-height d))])
    (case state
      [(shown) (list (%image d (if dimensions (string-append "Image, " dimensions) "Image")))]
      [(waiting reading) (list (%image d "Image…"))]
      [(let-go) (list (%image d "Image, not shown beside so many newer ones") " " (%show-button (list (cons 'number (%drawn-number d))) "Show"))]
      [else (list (%image d (string-append "An image that " state)))])))

;; In their order, which numbers them: the last is the newest.
(define (figures c key givens)
  (apply chat/drawing:pictures (list (cons 'key key))
    (let loop ([givens givens] [found '()])
      (if (null? givens)
          (reverse (cons "\n" found))
          (loop (cdr givens) (cons " " (append (reverse (image c (car givens))) found)))))))

(define (%let-go! d)
  (when (%drawn-address d) (web:withdraw! (%drawn-address d)))
  (%drawn-address-set! d #f)
  (%drawn-state-set! d 'let-go))

(define (%choose! c)
  (let loop ([ds (list-sort (lambda (a b) (fx> (%drawn-number a) (%drawn-number b)))
                   (filter (lambda (d) (memq (%drawn-state d) '(waiting reading shown))) (%drawn-of c)))]
             [count 0] [bytes 0] [points 0])
    (unless (null? ds)
      (let* ([d (car ds)] [bytes (+ bytes (or (%drawn-size d) (%given-size (%drawn-given d)) 0))] [own (%points (%drawn-width d) (%drawn-height d))])
        (when (or (fx>= count %most-shown) (> bytes %most-bytes-shown) (not (picture-points-fit? own points))) (%let-go! d))
        (loop (cdr ds) (fx+ count 1) bytes (+ points own))))))

(define (read-waiting! c)
  (when (exists (lambda (d) (eq? (%drawn-state d) 'waiting)) (%drawn-of c))
    (%choose! c)
    (let ([waiting (filter (lambda (d) (eq? (%drawn-state d) 'waiting)) (%drawn-of c))])
      (for-each (lambda (d) (%drawn-state-set! d 'reading)) waiting)
      (spawn-task
        (lambda (restore)
          (let* ([unsent (filter (lambda (d) (let ([kept (%given-kept (%drawn-given d))]) (and kept (not (hashtable-contains? %base64s kept))))) waiting)]
                 [read (%on-thread (lambda () (map (lambda (d) (%read (%drawn-given d) (and (memq d unsent) #t))) waiting)))])
            (for-each (lambda (d r)
                        (when (memq d (%drawn-of c))
                          (%show! d r)
                          (when (and (memq d unsent) (%read? r)) (%note-base64! (%given-kept (%drawn-given d)) r))))
                      waiting read)
            (%choose! c)
            (%changed! c)))))))

(define (%show! d r)
  (cond
    [(string? r) (%drawn-state-set! d r)]
    [(eq? (%drawn-state d) 'reading)
     (%drawn-address-set! d (web:publish! (%read-picture-bytes r) (%read-picture-type r) #f))
     (%drawn-size-set! d (bytevector-length (%read-picture-bytes r)))
     (%drawn-width-set! d (%read-picture-width r))
     (%drawn-height-set! d (%read-picture-height r))
     (%drawn-state-set! d 'shown)]))

(define (keep-only! c drawn)
  (let ([album (hashtable-ref %albums c #f)])
    (when album
      (for-each
        (lambda (d)
          (unless (memq d drawn)
            (when (%drawn-address d) (web:withdraw! (%drawn-address d)))
            (set! %version (fx+ %version 1))
            (hashtable-delete! album (given-key (%drawn-given d)))))
        (%drawn-of c)))))

(define (draws-pictures? c) (let ([album (hashtable-ref %albums c #f)]) (and album (fx> (hashtable-size album) 0))))

(commands:define-command (%show)
  "Shows the picture beside the button, in place of the oldest one shown."
  (let ([number (chat/drawing:attribute (ui:pushed-button) 'number)])
    (let-values ([(conversations albums) (hashtable-entries %albums)])
      (vector-for-each
        (lambda (c album)
          (let ([d (find (lambda (d) (eqv? (%drawn-number d) number)) (vector->list (hashtable-values album)))])
            (when (and d (eq? (%drawn-state d) 'let-go))
              (%drawn-number-set! d (%next-number!))
              (%drawn-state-set! d 'waiting)
              (%changed! c))))
        conversations albums))))

(ui:define-button %show-button %show)
