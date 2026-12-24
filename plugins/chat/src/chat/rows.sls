#!tuna
(plugin (chat rows))
(import (agents) (chat source) (chat text))

(define-record-type (%tree %make-tree tree?)
  (sealed #t)
  (fields (immutable nodes nodes) (immutable current current) (immutable table %table) (immutable below %below)
          (immutable newest %newest) (immutable path %path) (immutable on-path %on-path)))

(define (%string-table) (make-hashtable string-hash string=?))

;; Nodes come oldest first, each after the one it hangs from.
(define (tree nodes current)
  (let ([table (%string-table)] [below (%string-table)] [newest (%string-table)] [on-path (%string-table)])
    (for-each
      (lambda (n)
        (when (hashtable-contains? table (chat/source:node-id n))
          (assertion-violation 'chat/rows:tree "two nodes have one id" (chat/source:node-id n)))
        (unless (or (not (chat/source:node-parent n)) (hashtable-contains? table (chat/source:node-parent n)))
          (assertion-violation 'chat/rows:tree "a node comes before the one it hangs from" (chat/source:node-id n)))
        (hashtable-set! table (chat/source:node-id n) n))
      nodes)
    (unless (or (not current) (hashtable-contains? table current))
      (assertion-violation 'chat/rows:tree "no such node" current))
    ;; Newest first, so each list of what hangs from a node ends oldest
    ;; first, and the first to reach a node is its newest descendant.
    (for-each
      (lambda (n)
        (let ([id (chat/source:node-id n)] [parent (or (chat/source:node-parent n) "")])
          (unless (hashtable-contains? newest id) (hashtable-set! newest id id))
          (unless (hashtable-contains? newest parent) (hashtable-set! newest parent (hashtable-ref newest id #f)))
          (hashtable-update! below parent (lambda (others) (cons n others)) '())))
      (reverse nodes))
    (let ([path (%path-to table (and current (hashtable-ref table current #f)) #f)])
      (for-each (lambda (n) (hashtable-set! on-path (chat/source:node-id n) #t)) path)
      (%make-tree nodes current table below newest path on-path))))

(define (%path-to table to from)
  (let loop ([n to] [acc '()])
    (if (or (not n) (eq? n from))
        acc
        (loop (and (chat/source:node-parent n) (hashtable-ref table (chat/source:node-parent n) #f)) (cons n acc)))))

(define (node-of t id) (hashtable-ref (%table t) id #f))

(define (%parent t n) (and (chat/source:node-parent n) (node-of t (chat/source:node-parent n))))

(define (current? t id) (hashtable-contains? (%on-path t) id))

(define (newest t id) (hashtable-ref (%newest t) id id))

(define (path t id) (%path-to (%table t) (node-of t id) #f))

(define (kind? n kind) (eq? (chat/source:node-kind-of n) kind))

(define (%bookkeeping? n) (kind? n (chat/source:node-kind other)))

;; A move notes a summary, and an agent its settings, between a message
;; and the place it was said at.
(define (%passed-over? n) (or (%bookkeeping? n) (kind? n (chat/source:node-kind summary))))

;; Where the conversation stands, whatever the agent has noted since.
(define (standing t id)
  (let loop ([n (and id (node-of t id))])
    (cond [(not n) #f] [(%bookkeeping? n) (loop (%parent t n))] [else (chat/source:node-id n)])))

(define (%fork-of t n)
  (let loop ([p (%parent t n)]) (if (and p (%passed-over? p)) (loop (%parent t p)) p)))

(define (%below-of t n) (hashtable-ref (%below t) (if n (chat/source:node-id n) "") '()))

(define (%ways-on t n all?)
  (fold-right
    (lambda (child ways)
      (cond
        [(not (%passed-over? child)) (cons child ways)]
        [else
         (let ([further (%ways-on t child all?)])
           (cond
             [(pair? further) (append further ways)]
             [(or all? (not (%bookkeeping? child))) (cons child ways)]
             [else ways]))]))
    '() (%below-of t n)))

;;; Messages

(define (versions t id)
  (let ([n (node-of t id)])
    (if (and n (kind? n (chat/source:node-kind message)))
        (map chat/source:node-id
             (filter (lambda (way) (kind? way (chat/source:node-kind message))) (%ways-on t (%fork-of t n) #f)))
        '())))

;; Going to a message of yours is going to the place before it.
(define (%place t id)
  (let ([n (and id (node-of t id))])
    (if (and n (kind? n (chat/source:node-kind message))) (%parent t n) n)))

(define (leaves-finished-turn? t from id)
  (let ([kept (%string-table)] [place (%place t id)])
    (when place
      (for-each (lambda (n) (hashtable-set! kept (chat/source:node-id n) #t)) (path t (chat/source:node-id place))))
    (exists (lambda (n) (and (eq? (chat/source:node-ended n) (agents:outcome finished)) (not (hashtable-contains? kept (chat/source:node-id n)))))
            (if from (path t from) '()))))

;; An agent may write a compaction between a place and what is said there,
;; or go to a copy of the place.
(define (%talk-above t n)
  (let loop ([n n])
    (cond
      [(not n) #f]
      [(memq (chat/source:node-kind-of n) (list (chat/source:node-kind message) (chat/source:node-kind reply) (chat/source:node-kind tool))) n]
      [else (loop (%parent t n))])))

;; An agent may give the beginning of a long message alone, on one line.
(define (%beginning text) (one-line text 200))

(define (said-since? t from id text)
  (let ([at (%talk-above t (%place t id))] [before (map chat/source:node-id (path t from))])
    (exists (lambda (n)
              (and (kind? n (chat/source:node-kind message)) (not (member (chat/source:node-id n) before))
                   (eq? (%talk-above t (%parent t n)) at)
                   (string=? (%beginning (chat/source:node-text n)) (%beginning text))))
            (%path t))))

(define (%said-at t place)
  (let loop ([n place]) (cond [(not n) #f] [(%passed-over? n) (loop (%parent t n))] [else (chat/source:node-id n)])))

;; At a place, at a summary made there, or at a copy of what stands
;; there, which is how an agent may go to it.
(define (at-place? t id)
  (let* ([place (%place t id)] [at (standing t (current t))] [n (and at (node-of t at))])
    (or (equal? at (and place (standing t (chat/source:node-id place))))
        (and n (kind? n (chat/source:node-kind summary)) (equal? (%fork-of t n) (and (%said-at t place) (node-of t (%said-at t place)))))
        (and n place (kind? n (chat/source:node-kind note)) (kind? place (chat/source:node-kind note))
             (string=? (chat/source:node-text n) (chat/source:node-text place)) (eq? (%fork-of t n) (%fork-of t place))))))

;; An agent goes on after all that its reply's tools gave, or it would
;; lack a call's result.
(define (last-result t id)
  (let loop ([n (node-of t id)])
    (let ([next (find (lambda (child) (kind? child (chat/source:node-kind tool))) (%below-of t n))])
      (if (and next (kind? n (chat/source:node-kind tool))) (loop next) (chat/source:node-id n)))))

;;; Rows

(define-enumeration view (default no-tools yours labelled all) %views)

(define (view? v) (and (symbol? v) (enum-set-member? v (enum-set-universe (%views)))))

;; The node is #f in the row that says where you are.
(define-record-type (%row %make-row row?)
  (sealed #t)
  (fields (immutable node row-node) (immutable ways row-ways) (immutable inside row-inside)))

(define (row-key r) (if (row-node r) (chat/source:node-id (row-node r)) 'here))

(define (%only-calls-tools? n)
  (and (kind? n (chat/source:node-kind reply)) (string=? (chat/source:node-text n) "")
       (not (memq (chat/source:node-ended n) (list (agents:outcome failed) (agents:outcome cancelled))))))

(define (%shows? standing v n)
  (and (or (not (%only-calls-tools? n)) (equal? (chat/source:node-id n) standing))
       (case v
         [(default) (not (%bookkeeping? n))]
         [(no-tools) (not (or (%bookkeeping? n) (kind? n (chat/source:node-kind tool))))]
         [(yours) (kind? n (chat/source:node-kind message))]
         [(labelled) (and (chat/source:node-label n) #t)]
         [else #t])))

(define (count-rows rows) (fold-left (lambda (count r) (fx+ count 1 (count-rows (row-inside r)) (count-rows (row-ways r)))) 0 rows))

;; The current branch is at the top, one row after another, and a way
;; that was left hangs from what was gone on with in its stead.
(define rows
  (case-lambda
    [(t v) (rows t v #f)]
    [(t v match?)
     (let* ([here (standing t (current t))] [shown? (lambda (n) (and (%shows? here v n) (or (not match?) (match? n))))]
           [all? (eq? v 'all)] [narrowed? (or (eq? v 'labelled) (and match? #t))] [summaries (%string-table)])
       (define (way n fork)
         (let* ([before (filter (lambda (s)
                                  (and (kind? s (chat/source:node-kind summary)) (not (current? t (chat/source:node-id s)))
                                       (not (hashtable-contains? summaries (chat/source:node-id s)))
                                       (begin (hashtable-set! summaries (chat/source:node-id s) #t) #t)))
                                (%path-to (%table t) (%parent t n) fork))]
                [inside (append (map (lambda (s) (%make-row s '() '())) (filter shown? before))
                                (follow (%path-to (%table t) (node-of t (newest t (chat/source:node-id n))) n) #f))])
           (and (or (not narrowed?) (shown? n) (pair? inside))
                (%make-row n '() inside))))
       (define (ways-beside n fork)
         (filter values (map (lambda (other) (way other fork)) (remq n (%ways-on t fork all?)))))
       (define (ways-from-here)
         (let* ([at (and (current t) (node-of t (current t)))] [fork (if (and at (%passed-over? at)) (%fork-of t at) at)])
           (filter values
             (map (lambda (n) (way n fork))
                  (remp (lambda (n) (current? t (chat/source:node-id n))) (%ways-on t fork all?))))))
       ;; Ways beside a node that this view leaves out hang from the next
       ;; row, or none would lead to them.
       (define (follow nodes here?)
         (let loop ([nodes nodes] [waiting '()] [acc '()])
           (cond
             [(null? nodes)
              (cond
                [here? (reverse (cons (%make-row #f (append waiting (ways-from-here)) '()) acc))]
                [(null? waiting) (reverse acc)]
                [(null? acc) waiting]
                [else (reverse (cons (%make-row (row-node (car acc)) (append (row-ways (car acc)) waiting) '()) (cdr acc)))])]
             [else
              (let* ([n (car nodes)] [beside (if (%passed-over? n) '() (ways-beside n (%fork-of t n)))] [ways (append waiting beside)])
                ;; Where little is shown, a fork stays on the way to what is.
                (if (or (shown? n) (and narrowed? (pair? beside)))
                    (loop (cdr nodes) '() (cons (%make-row n ways '()) acc))
                    (loop (cdr nodes) ways acc)))])))
       (follow (%path t) #t))]))

;; A stretch runs from a fork, or the first row, to the next fork.
(define (stretch-start rows key)
  (let loop ([rows rows] [start #f])
    (and (pair? rows)
         (let ([start (if (or (not start) (pair? (row-ways (car rows))) (not (row-node (car rows)))) (row-key (car rows)) start)])
           (if (equal? (row-key (car rows)) key) start (loop (cdr rows) start))))))

(define (next-stretch rows key)
  (let ([after (member key (map row-key rows))])
    (and after
         (find (lambda (k) (and (not (equal? k key)) (equal? (stretch-start rows k) k))) (cdr after)))))
