(library (files mac-trash)
  (export move-to-mac-trash)
  (import (chezscheme) (files attributes) (files system))

  ;; Only a Mac has these, so each is looked up when it is called.
  (define (push-pool) ((foreign-procedure "objc_autoreleasePoolPush" () uptr)))
  (define (pop-pool pool) ((foreign-procedure "objc_autoreleasePoolPop" (uptr) void) pool))

  (define (objc-class name)
    (call-with-c-string name (lambda (p) ((foreign-procedure __collect_safe "objc_getClass" (uptr) uptr) p))))

  (define (selector name)
    (call-with-c-string name (lambda (p) ((foreign-procedure __collect_safe "sel_registerName" (uptr) uptr) p))))

  ;; objc_msgSend takes its arguments and returns its result as the method
  ;; it calls does, so each signature is a foreign procedure of its own. A
  ;; BOOL is one byte, and the rest of its register is undefined; as an
  ;; argument it is widened to an int.
  (define (send target name)
    (let ([s (selector name)])
      ((foreign-procedure __collect_safe "objc_msgSend" (uptr uptr) uptr) target s)))

  (define (start-thread! thread)
    (let ([s (selector "start")])
      ((foreign-procedure __collect_safe "objc_msgSend" (uptr uptr) void) thread s)))

  (define (file-url path folder?)
    (let ([class (objc-class "NSURL")] [s (selector "fileURLWithFileSystemRepresentation:isDirectory:relativeToURL:")])
      (call-with-c-string path
        (lambda (p)
          ((foreign-procedure __collect_safe "objc_msgSend" (uptr uptr uptr int uptr) uptr) class s p (if folder? 1 0) 0)))))

  (define (trash-item url error-place)
    (let ([manager (send (objc-class "NSFileManager") "defaultManager")]
          [s (selector "trashItemAtURL:resultingItemURL:error:")])
      (not (eqv? 0 ((foreign-procedure __collect_safe "objc_msgSend" (uptr uptr uptr uptr uptr) unsigned-8) manager s url 0 error-place)))))

  (define (error-text e)
    (c-string->string (send (send e "localizedDescription") "UTF8String")))

  ;; A stop can land anywhere in the body, and a pool left pushed would
  ;; keep its objects as long as the thread lives.
  (define (call-with-autorelease-pool thunk)
    (let ([pool #f])
      (dynamic-wind #t
        (lambda () (set! pool (push-pool)))
        thunk
        (lambda () (pop-pool pool)))))

  ;; Foundation takes a while to load, so the first file trashed loads it.
  (define loaded? #f)
  (define loading (make-mutex))

  (define (load-foundation!)
    (with-mutex loading
      (unless loaded?
        (load-shared-object "/usr/lib/libobjc.A.dylib")
        (load-shared-object "/System/Library/Frameworks/Foundation.framework/Foundation")
        (set! loaded? #t))))

  ;; Foundation makes its locks when an NSThread first starts, and never
  ;; hears of a thread Chez makes, so one that does nothing is started
  ;; before two jobs can call it at once.
  (define threads-announced? #f)

  (define (announce-threads!)
    (with-mutex loading
      (unless threads-announced?
        (start-thread! (send (objc-class "NSThread") "new"))
        (set! threads-announced? #t))))

  ;; The pool frees the error with everything else, so what it says is
  ;; copied out, and raised once the pool is gone.
  (define (refusal path folder?)
    (call-with-autorelease-pool
      (lambda ()
        (announce-threads!)
        (call-with-buffer (foreign-sizeof 'uptr)
          (lambda (error-place)
            (if (trash-item (file-url path folder?) error-place)
                #f
                (error-text (foreign-ref 'uptr error-place 0))))))))

  (define (move-to-mac-trash path)
    (let ([folder? (eq? (file-attributes-type (read-file-attributes path)) (file-type folder))])
      (load-foundation!)
      (let ([text (refusal path folder?)])
        (when text
          (raise (condition (make-i/o-filename-error path) (make-who-condition 'trash-path) (make-message-condition text)
                            (make-irritants-condition (list path)))))))))
