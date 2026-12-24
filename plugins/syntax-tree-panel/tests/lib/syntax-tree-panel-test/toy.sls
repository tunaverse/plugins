#!tuna
(plugin (syntax-tree-panel-test toy))
(import (buffers) (document) (modes) (hooks) (tables) (test-user) (syntax-tree))

(tables:define-table keymap "Keys in toy buffers.")
(hooks:define-hook mode-hook "Called in each toy buffer.")
(modes:define-major-mode mode (lighter "Toy") (keymap keymap) (hook mode-hook))
(hooks:define-hook other-mode-hook "Called in each buffer of the mode no source knows.")
(modes:define-major-mode other-mode (lighter "Other") (keymap keymap) (hook other-mode-hook))

(define %asked '())
(define %opened '())
(define %lazy? #f)
(define %held? #f)
(define %failing #f)
(define %server? #f)
(define %resume #f)

(define (asked) (reverse %asked))
(define (opened) (reverse %opened))

(define (set-lazy! on?) (set! %lazy? on?))
(define (set-failing! message) (set! %failing message))
(define (set-server! on?) (set! %server? on?))
(define (hold!) (set! %held? #t))
(define (waiting?) (and %resume #t))
(define (release-one!) (let ([resume %resume]) (set! %resume #f) (resume void)))
(define (release!) (set! %held? #f) (release-one!))
(define (forget-asked!) (set! %asked '()) (set! %opened '()))

(define (buffer name text)
  (let ([b (buffers:make name text)])
    (modes:set-major-mode mode b)
    b))

(define (position b text)
  (let* ([whole (document:text (buffers:document b))] [n (string-length text)])
    (let loop ([i 0]) (if (string=? text (substring whole i (+ i n))) (+ i 1) (loop (+ i 1))))))

(define (%node kind start end children role minor? problem)
  (let ([options (syntax-tree:node-options [role role] [minor minor?] [problem problem] [count (length children)]
                   [minor-count (length (filter syntax-tree:node-minor? children))])])
    (syntax-tree:make-node kind (+ start 1) (+ end 1)
      (if (and %lazy? (pair? children)) (lambda () (set! %opened (cons (+ start 1) %opened)) children) children)
      options)))

(define (%token text i role) (%node (format "~s" (string (string-ref text i))) i (+ i 1) '() role (not role) #f))

;; A form is a word, or words and forms in brackets: (sum a b) is a list
;; whose first word is its head; a list no bracket closes is an error, and
;; so is a word that starts with !.
;; Returns the node at i and where it ends.
(define (%parse text i role)
  (let ([n (string-length text)])
    (if (char=? (string-ref text i) #\()
        (let loop ([j (+ i 1)] [children (list (%token text i #f))] [head "head"])
          (cond
            [(= j n)
             (let ([end (syntax-tree:node-end (car children))])
               (values (%node "ERROR" i (- end 1) (reverse children) role #f 'error) n))]
            [(char-whitespace? (string-ref text j)) (loop (+ j 1) children head)]
            [(char=? (string-ref text j) #\))
             (let ([children (reverse (cons (%token text j #f) children))])
               (values (%node "list" i (+ j 1) children role #f (and (exists syntax-tree:node-problem children) 'inside)) (+ j 1)))]
            [(memv (string-ref text j) '(#\+ #\,)) (loop (+ j 1) (cons (%token text j (and (char=? #\+ (string-ref text j)) "operator")) children) head)]
            [else (let-values ([(child end) (%parse text j head)]) (loop end (cons child children) #f))]))
        (let ([end (let loop ([j i]) (if (or (= j n) (char-whitespace? (string-ref text j)) (memv (string-ref text j) '(#\( #\) #\+ #\,))) j (loop (+ j 1))))])
          (if (char=? (string-ref text i) #\!)
              (values (%node "ERROR" i end '() role #f 'error) end)
              (values (%node "word" i end '() role #f #f) (max end (+ i 1))))))))

(define (%forms text)
  (let ([n (string-length text)])
    (let loop ([i 0] [acc '()])
      (cond
        [(= i n) (reverse acc)]
        [(char-whitespace? (string-ref text i)) (loop (+ i 1) acc)]
        [else (let-values ([(form end) (%parse text i #f)]) (loop end (cons form acc)))]))))

(define (%form-at b position)
  (fold-left (lambda (found f) (if (<= (syntax-tree:node-start f) position) f found)) #f (%forms (document:text (buffers:document b)))))

(define (%ask b position)
  (set! %asked (cons position %asked))
  (let ([form (%form-at b position)])
    (when %held? (suspend (lambda (resume) (set! %resume resume))))
    (when %failing (error 'toy %failing))
    form))

(define grammar (syntax-tree:make-source "Toy grammar" %ask))
(define server
  (syntax-tree:make-source "Toy server"
    (lambda (b position)
      (let ([f (%form-at b position)])
        (and f (syntax-tree:make-node "Statement" (syntax-tree:node-start f) (syntax-tree:node-end f) (list f)))))))

(define (%toy? b) (eq? (modes:major-mode b) mode))

(hooks:add! syntax-tree:sources (lambda (b) (and (%toy? b) grammar)) 10)
(hooks:add! syntax-tree:sources (lambda (b) (and %server? (%toy? b) server)) -10)
