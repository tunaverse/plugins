#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (layout) (options)
        (web) (mail) (mail store) (mail sync) (mail list) (mail view) (mail html) (mail-test maildir) (mail-test corpus) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch" "python3"))
(mail-test/corpus:make!)
(options:set! mail/sync:command #f)

(define all (mail/list:show! "everything" "*" #t))

(define (open! thread)
  (mail/view:show! thread all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view)))
  (test-user:settle)
  (mail-test/screens:shown))

(define (leaves message)
  (let walk ([parts (mail/store:message-parts message)])
    (apply append
      (map (lambda (p)
             (cond
               [(pair? (mail/store:part-children p)) (walk (mail/store:part-children p))]
               [(mail-test/maildir:contains? (mail/store:part-type p) "multipart/") '()]
               [else (list p)]))
           parts))))

(define (nodes b keep?)
  (let ([found '()])
    (let walk ([node (document:token (buffers:document b) 0)])
      (when (keep? node) (set! found (cons node found)))
      (unless (document:atom? node)
        (document:for-each-child node (+ (document:node-start node) 1) (- (document:node-end node) 1)
          (lambda (child at) (when (document:node? child) (walk child))))))
    found))

(define (saved-parts b id)
  (map (lambda (n) (document:node-attribute n 'part))
       (nodes b (lambda (n) (and (document:node-attribute n 'part) (equal? id (document:node-attribute n 'message)))))))

(define names (make-hashtable string-hash string=?))

(define (note-name next bytes type name) (let ([path (next bytes type name)]) (hashtable-set! names path name) path))

(define (drawn-names b)
  (map (lambda (n) (hashtable-ref names (document:node-attribute n 'src) #f)) (nodes b (lambda (n) (document:node-attribute n 'src #f)))))

(define (first-word text)
  (let* ([letter? (lambda (c) (or (char-alphabetic? c) (char-numeric? c)))]
         [chars (or (memp letter? (string->list text)) '())] [end (memp (lambda (c) (not (letter? c))) chars)])
    (list->string (list-head chars (- (length chars) (length (or end '())))))))

(define (page-text html)
  (apply string-append
    (map (lambda (d) (let text ([d d]) (cond [(string? d) d] [(vector? d) ""] [else (apply string-append (map text (cddr d)))])))
         (html->blocks html (lambda (address) #f) link-address))))

(define (text-of-both-forms b)
  (let ([readable (mail-test/screens:text-of b)])
    (options:set! mail/view:form 'plain)
    (mail/view:refresh! b)
    (options:unset! mail/view:form)
    (string-append readable (mail-test/screens:text-of b))))

(define threads (mail/store:search "*" 500 #t))

(test "every message of every shape opens, each of its parts a text shown in one of its forms, a picture in its place or a button"
  (advice-add! web:publish! note-name)
  (check (> (length threads) 60))
  (check-equal? '()
    (map condition-message
      (test-runner:reports-during
        (lambda ()
          (for-each
            (lambda (thread)
              (let* ([b (open! thread)] [messages (mail-test/maildir:thread-messages (mail/store:thread-id thread) #t)]
                     [buttons (map (lambda (m) (saved-parts b (mail/store:message-id m))) messages)] [pictures (drawn-names b)]
                     [text (text-of-both-forms b)])
                (for-each
                  (lambda (message buttons)
                    (for-each
                      (lambda (part)
                        (check-equal? (list (mail/store:message-id message) (mail/store:part-type part) #t)
                          (list (mail/store:message-id message) (mail/store:part-type part)
                            (or (and (memv (mail/store:part-id part) buttons) #t)
                                (= (length buttons) 200)
                                (and (mail/store:part-content-id part) (member (mail/store:part-file-name part) pictures) #t)
                                (and (string=? "text/html" (mail/store:part-type part))
                                     (let ([shown (page-text (mail/store:part-text part))])
                                       (and (not (string=? "" shown)) (mail-test/maildir:contains? text (first-word shown)))))
                                (and (string=? "text/plain" (mail/store:part-type part))
                                     (mail-test/maildir:contains? text (first-word (mail/store:part-text part))))))))
                      (leaves message)))
                  messages buttons)
                (buffers:kill! b)))
            threads))))))
