#!tuna
(import (web) (keys) (views) (hooks) (tables))

(define-enumeration ability (open-url) %abilities)

(define %known-abilities (enum-set-universe (%abilities)))

(define-record-type (%buttons %make-buttons buttons?)
  (sealed #t)
  (fields (immutable left buttons-left) (immutable right buttons-right) (immutable height buttons-height)))

(define-record-type (%app %make-app %app?)
  (sealed #t)
  (fields system abilities buttons))

;; Weak, so a client web has removed leaves no entry behind.
(define %apps (make-weak-eq-hashtable))

(define (%app-of who client)
  (unless (web:client? client)
    (assertion-violation who "not a client" client))
  (eq-hashtable-ref %apps client #f))

(define (%able? who client ability)
  (let ([app (%app-of who client)])
    (unless (and (symbol? ability) (enum-set-member? ability %known-abilities))
      (assertion-violation who "not an ability" ability))
    (and app (member (symbol->string ability) (%app-abilities app)) #t)))

(define (can? client ability) (%able? 'native:can? client ability))

(define (system client)
  (let ([app (%app-of 'native:system client)])
    (and app (%app-system app))))

(define (buttons client)
  (let ([app (%app-of 'native:buttons client)])
    (and app (%app-buttons app))))

(define (tell! client ability fields)
  (unless (%able? 'native:tell! client ability)
    (assertion-violation 'native:tell! "the client's app does not take this" client ability))
  (unless (and (list? fields) (for-all (lambda (f) (and (pair? f) (string? (car f)))) fields))
    (assertion-violation 'native:tell! "not an association list with string keys" fields))
  (%tell-page! client (cons (cons "type" (symbol->string ability)) fields)))

(hooks:define-hook open-files
  "Called with a client and a list of absolute paths when the user has opened files with the app that shows the client's page.")

(define (%tell-page! client message) (web:call-page! client "tunaTellApp" message))

;; Weak, as %apps is.
(define %connected-before (make-weak-eq-hashtable))

;; The page says hello itself as it loads: a call made as its first
;; stream opens may reach it before its scripts have run, and is lost.
(define (%connected client)
  (if (eq-hashtable-ref %connected-before client #f)
      (%tell-page! client '(("type" . "hello")))
      (eq-hashtable-set! %connected-before client #t)))

(define (%message-received client item)
  (define (field alist name) (cond [(assoc name alist) => cdr] [else #f]))
  (define (object? v) (and (list? v) (for-all pair? v)))
  (define (length? v) (and (real? v) (finite? v) (>= v 0)))
  (define (path? v) (and (string? v) (> (string-length v) 0) (char=? (string-ref v 0) #\/)))
  (define (malformed) (assertion-violation 'native "not a message of an app" item))
  (let ([message (field item "message")])
    (unless (and (object? message) (string? (field message "type")))
      (malformed))
    (when (string=? (field message "type") "open-files")
      (let ([paths (field message "paths")])
        (unless (and (%app-of 'native client) (vector? paths) (for-all path? (vector->list paths)))
          (malformed))
        (parameterize ([web:current-client client]) (open-files client (vector->list paths)))))
    (when (string=? (field message "type") "app")
      (let ([system (field message "system")] [abilities (field message "abilities")] [buttons (field message "buttons")])
        (unless (and (string? system)
                     (vector? abilities) (for-all string? (vector->list abilities))
                     (or (eq? buttons 'null)
                         (and (object? buttons)
                              (for-all (lambda (name) (length? (field buttons name))) '("left" "right" "height")))))
          (malformed))
        (eq-hashtable-set! %apps client
          (%make-app (cond
                       [(assoc system '(("macos" . macos) ("linux" . linux) ("windows" . windows) ("ios" . ios) ("android" . android))) => cdr]
                       [else #f])
                     (vector->list abilities)
                     (and (pair? buttons)
                          (%make-buttons (field buttons "left") (field buttons "right") (field buttons "height")))))))))

(tables:set! web:scripts 'native "native/native.js")
(tables:set! web:input-handlers "native" %message-received)
(hooks:add! web:client-connected %connected)
