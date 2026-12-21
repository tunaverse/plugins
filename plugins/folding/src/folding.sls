#!tuna
(import (buffers) (document) (indentation) (views) (outline) (commands) (keys) (modes) (hooks) (tables) (ask) (web))

(define %self (current-owner))

(tables:define-table keymap "Keys in buffers where folding:mode is on.")

(tables:define-table prefix-keymap "Keys after C-c @ where folding:mode is on.")

(modes:define-minor-mode mode
  "Whether C-c @ holds the folding commands in the buffer, as outline-minor-mode and hs-minor-mode give them."
  (keymap keymap))

(hooks:define-hook block-sources
  "Called with a buffer, current, in order, until an entry returns the buffer's foldable blocks, a list of pairs of a block's start and end; an entry returns #f when it has no answer, and may pause.")

(define (%char doc p)
  (and (fx>= p 0) (fx< p (document:length doc))
       (let ([t (document:token doc p)]) (and (char? t) t))))

(define (%line-end doc p)
  (let loop ([p p])
    (let ([c (%char doc p)]) (if (and c (not (char=? c #\newline))) (loop (fx+ p 1)) p))))

(define (%line-start doc p) (indentation:text-start doc (document:line doc p)))

;; outline:get and a block source may pause in a plain suspend, which
;; lets the client's later keys run first; a cycle acts on the folds and
;; the last command the key before it left, so later keys wait here.
(define (%held thunk)
  (let ([left? #f])
    (guard (c [(cancelled? c) (set! left? #t) (raise c)])
      (web:suspend-holding-input
        (lambda (resume)
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (let ([answer (guard (c [else (lambda () (raise c))])
                                  (let ([v (thunk)]) (lambda () v)))])
                    (unless left? (resume answer))))))))))))

(define (%shown-buffer who v)
  (or (views:buffer v) (assertion-violation who "the view shows no buffer" v)))

(define-record-type %node
  (sealed #t)
  (fields start end heading-end subtree-end body-end depth children))

(define (%nodes o doc)
  (if (not o)
      '()
      (let build ([entries (outline:roots o)] [depth 1])
        (fold-right
          (lambda (e acc)
            (let ([s (outline:map o (outline:entry-start e))] [x (outline:map o (outline:entry-end e))])
              (if (and s x (fx<= s x))
                  ;; A start before the first line's text, at the document's
                  ;; opening, is on the first line.
                  (let* ([children (build (outline:entry-children e) (fx+ depth 1))]
                         [he (fxmin x (%line-end doc (fxmax s (%line-start doc s))))]
                         [se (if (and (fx> x he) (eqv? (%char doc (fx- x 1)) #\newline)) (fx- x 1) x)]
                         [be (if (pair? children)
                                 (fxmax he (fxmin se (fx- (%line-start doc (%node-start (car children))) 1)))
                                 se)])
                    (cons (make-%node s x he se be depth children) acc))
                  acc)))
          '() entries))))

(define (%last-starting nodes p)
  (let loop ([ns nodes] [found #f])
    (if (and (pair? ns) (fx<= (%node-start (car ns)) p)) (loop (cdr ns) (car ns)) found)))

(define (%node-at nodes p)
  (let ([top (%last-starting nodes p)])
    (and top
         (let down ([n top])
           (let ([c (%last-starting (%node-children n) p)])
             (if (and c (fx<= p (%node-end c))) (down c) n))))))

(define (%subtree n) (cons n (apply append (map %subtree (%node-children n)))))

(define (%all nodes) (apply append (map %subtree nodes)))

(define (%range n state)
  (let ([he (%node-heading-end n)] [se (%node-subtree-end n)] [be (%node-body-end n)])
    (case state
      [(whole) (and (fx< he se) (cons he se))]
      [(body) (and (fx< he be) (cons he be))]
      [(rest) (and (fx< be se) (cons be se))]
      [else #f])))

;; Text typed at a fold's start moves the start past it, so a fold this
;; plugin made is kept as anchors that move as the view's fold does, and
;; found by them; Emacs marks its outline overlays for the same reason. A
;; kept fold the view no longer has, opened by a cursor or gone with its
;; text, is dropped when read.
(define-record-type %kept
  (sealed #t)
  (fields kind start end))

(define %kept-by-view (make-weak-eq-hashtable))

(define (%kept-of v b)
  (let ([t (eq-hashtable-ref %kept-by-view v #f)])
    (if t (eq-hashtable-ref t b '()) '())))

(define (%set-kept! v b kept)
  (let ([t (or (eq-hashtable-ref %kept-by-view v #f)
               (let ([t (make-ephemeron-eq-hashtable)]) (eq-hashtable-set! %kept-by-view v t) t))])
    (eq-hashtable-set! t b kept)))

(define (%kept-range k) (cons (buffers:anchor-position (%kept-start k)) (buffers:anchor-position (%kept-end k))))

(define (%has-fold? v r) (and (member r (views:folds-at v (car r))) #t))

(define (%live v b kind)
  (let ([kept (filter (lambda (k) (%has-fold? v (%kept-range k))) (%kept-of v b))])
    (%set-kept! v b kept)
    (fold-right (lambda (k acc)
                  (let ([r (%kept-range k)]) (if (and (eq? (%kept-kind k) kind) (not (member r acc))) (cons r acc) acc)))
                '() kept)))

(define (%keep! v b kind ranges)
  (%set-kept! v b (append (map (lambda (r) (make-%kept kind (buffers:anchor-after b (car r)) (buffers:anchor b (cdr r)))) ranges)
                          (%kept-of v b))))

(define (%drop! v b kind ranges)
  (%set-kept! v b (filter (lambda (k) (not (and (eq? (%kept-kind k) kind) (member (%kept-range k) ranges)))) (%kept-of v b))))

;; A view keeps its folds across sessions where this plugin keeps none, so
;; a fold that starts where the plugin starts its own is taken as its own.
(define (%adopt! v b kind starts)
  (let* ([mine (append (%live v b 'outline) (%live v b 'block))]
         [found (fold-left
                  (lambda (acc p)
                    (fold-left (lambda (acc f) (if (or (not (fx= (car f) p)) (member f mine) (member f acc)) acc (cons f acc)))
                               acc (views:folds-at v p)))
                  '() starts)])
    (unless (null? found) (%keep! v b kind found))))

(define (%line-start-target doc) (lambda (f) (%line-start doc (car f))))

(define (%fold-end-target f) (cdr f))

;; views:unfold! opens every fold holding a position, ends included, so
;; the folds it opens that are not removed are made again. Every fold is
;; read before any changes, so the view's fold index is built once.
(define (%refold! v b kind remove made target)
  (let* ([remove (filter (lambda (r) (%has-fold? v r)) remove)]
         [others (fold-left
                   (lambda (acc r)
                     (fold-left (lambda (acc f) (if (or (member f remove) (member f acc)) acc (cons f acc)))
                                acc (views:folds-at v (car r))))
                   '() remove)])
    (for-each (lambda (r) (views:unfold! v (car r))) remove)
    (for-each (lambda (f) (views:fold! v (car f) (cdr f))) others)
    (for-each (lambda (f) (views:fold! v (car f) (cdr f))) made)
    (%drop! v b kind remove)
    (%keep! v b kind made)
    (for-each
      (lambda (c)
        (let* ([p (views:cursor-point c)] [f (find (lambda (f) (fx< (car f) p (cdr f))) made)])
          (when f (views:set-cursor! c (target f) (views:cursor-mark c)))))
      (views:cursors v))))

;; A key acts where it was typed, as Emacs runs a command before the
;; events after its key: a hand's scroll or another page may move point
;; while the command waits, so point goes back, moved only by edits.
(define (%wait-at-point who v thunk)
  (let* ([b (%shown-buffer who v)]
         [kept (let ([p (views:point v)])
                 (if (buffers:with-buffer b (views:point-after-insertion?)) (buffers:anchor-after b p) (buffers:anchor b p)))]
         [answer (%held (lambda () (thunk b)))])
    (unless (eq? (views:buffer v) b)
      (error who "The view no longer shows the buffer the command was given"))
    (let ([p (buffers:anchor-position kept)])
      (unless (fx= p (views:point v)) (views:set-point! v p)))
    (values b answer)))

;; An entry's folds start between its heading's end and its body's end,
;; where text typed at a fold's start puts them.
(define (%outline-folds v b nodes)
  (let ([all (%all nodes)])
    (%adopt! v b 'outline
      (apply append (map (lambda (n) (list (%node-heading-end n) (%node-body-end n))) all)))
    (let ([attached (make-eq-hashtable)])
      (for-each
        (lambda (r)
          (let ([n (%node-at nodes (car r))])
            (when (and n (fx<= (%node-heading-end n) (car r) (%node-body-end n)))
              (eq-hashtable-set! attached n (cons r (eq-hashtable-ref attached n '()))))))
        (%live v b 'outline))
      attached)))

(define (%state-from n folds)
  (let* ([he (%node-heading-end n)] [se (%node-subtree-end n)] [be (%node-body-end n)]
         [rest? (lambda (r) (and (fx< he be se) (fx>= (car r) be) (fx>= (cdr r) se)))]
         [whole? (lambda (r) (and (fx>= (cdr r) se) (not (rest? r))))]
         [body? (lambda (r) (fx< (cdr r) se))])
    (cond
      [(exists whole? folds) 'whole]
      [(and (exists rest? folds) (exists body? folds)) 'whole]
      [(exists body? folds) 'body]
      [(exists rest? folds) 'rest]
      [else 'none])))

(define (%outline-context who)
  (let ([v (views:command-view who)])
    (let-values ([(b o) (%wait-at-point who v outline:get)])
      (values v b (buffers:document b) (%nodes o (buffers:document b))))))

;; Commands that set the whole buffer's visibility, as outline-show-all
;; and outline-hide-sublevels do, also open the plugin's folds that no
;; entry holds any more.
(define (%change-outline! who proc)
  (let-values ([(v b doc nodes) (%outline-context who)])
    (let* ([folds (%outline-folds v b nodes)] [all (%all nodes)]
           [old (make-eq-hashtable)] [new (make-eq-hashtable)] [strays? #f])
      (for-each (lambda (n) (let ([s (%state-from n (eq-hashtable-ref folds n '()))]) (eq-hashtable-set! old n s) (eq-hashtable-set! new n s)))
                all)
      (let ([result (proc v doc nodes (lambda (n) (eq-hashtable-ref new n 'none)) (lambda (n s) (eq-hashtable-set! new n s))
                          (lambda () (set! strays? #t)))])
        (let ([changed (filter (lambda (n) (not (eq? (eq-hashtable-ref old n 'none) (eq-hashtable-ref new n 'none)))) all)])
          (%refold! v b 'outline
            (append (apply append (map (lambda (n) (eq-hashtable-ref folds n '())) changed))
                    (if strays?
                        (let ([attached (apply append (vector->list (hashtable-values folds)))])
                          (filter (lambda (r) (not (member r attached))) (%live v b 'outline)))
                        '()))
            (fold-right (lambda (n acc) (let ([r (%range n (eq-hashtable-ref new n 'none))]) (if r (cons r acc) acc))) '() changed)
            (%line-start-target doc)))
        result))))

(define (%entry-here who v nodes)
  (or (%node-at nodes (views:point v)) (error who "Before first heading")))

(define (%hide-subtree! n get set)
  (for-each (lambda (d) (set d 'none)) (%subtree n))
  (set n 'whole))

(define (%show-subtree! n get set)
  (for-each (lambda (d) (set d 'none)) (%subtree n)))

(define (%show-children! n level get set)
  (when (fx>= level 1)
    (let ([children (%node-children n)])
      (case (get n)
        [(whole) (when (pair? children) (set n 'body) (for-each (lambda (c) (set c 'whole)) children))]
        [(rest) (set n 'none) (for-each (lambda (c) (set c 'whole)) children)])
      (for-each (lambda (c) (%show-children! c (fx- level 1) get set)) children))))

(define (%hide-body! nodes get set)
  (for-each
    (lambda (n)
      (case (get n)
        [(none) (set n (if (pair? (%node-children n)) 'body 'whole))]
        [(rest) (set n 'whole)]))
    (%all nodes)))

(define (%hide-sublevels! who nodes levels get set)
  (unless (and (fixnum? levels) (fx>= levels 1))
    (error who "Must keep at least one level of headers"))
  (for-each
    (lambda (n)
      (let ([depth (%node-depth n)])
        (set n (cond
                 [(fx= depth levels) 'whole]
                 [(fx< depth levels) (if (pair? (%node-children n)) 'body 'whole)]
                 [else 'none]))))
    (%all nodes)))

(define (%show-all! nodes get set)
  (for-each (lambda (n) (set n 'none)) (%all nodes)))

(define (%visibility n get)
  (cond
    [(fx>= (%node-heading-end n) (%node-subtree-end n)) 'empty]
    [(eq? (get n) 'whole) 'hidden]
    [(exists (lambda (d) (not (eq? (get d) 'none))) (%subtree n)) 'partly]
    [else 'shown]))

(define (subtree-visibility view position)
  (unless (views:view? view)
    (assertion-violation 'folding:subtree-visibility "not a view" view))
  (unless (and (fixnum? position) (fx>= position 0))
    (assertion-violation 'folding:subtree-visibility "not a position" position))
  (let* ([b (%shown-buffer 'folding:subtree-visibility view)] [kept (buffers:anchor b position)]
         [o (%held (lambda () (outline:get b)))] [nodes (%nodes o (buffers:document b))]
         [n (%node-at nodes (buffers:anchor-position kept))])
    (and n
         (let ([folds (%outline-folds view b nodes)])
           (%visibility n (lambda (n) (%state-from n (eq-hashtable-ref folds n '()))))))))

(commands:define-command (hide-subtree)
  "Hides everything after the heading of the entry at point."
  (%change-outline! 'folding:hide-subtree
    (lambda (v doc nodes get set strays!) (%hide-subtree! (%entry-here 'folding:hide-subtree v nodes) get set))))

(commands:define-command (show-subtree)
  "Shows everything after the heading of the entry at point."
  (%change-outline! 'folding:show-subtree
    (lambda (v doc nodes get set strays!) (%show-subtree! (%entry-here 'folding:show-subtree v nodes) get set))))

(commands:define-command (show-children [level (if (commands:prefix-argument) (commands:prefix-number) 1)])
  "Shows the headings of the entry's children, or of its descendants down to LEVEL levels."
  (unless (fixnum? level)
    (assertion-violation 'folding:show-children "not a number of levels" level))
  (%change-outline! 'folding:show-children
    (lambda (v doc nodes get set strays!) (%show-children! (%entry-here 'folding:show-children v nodes) level get set))))

(commands:define-command (show-entry)
  "Shows the text between the entry's heading and its first child's."
  (%change-outline! 'folding:show-entry
    (lambda (v doc nodes get set strays!)
      (let ([n (%entry-here 'folding:show-entry v nodes)])
        (case (get n)
          [(whole) (set n (if (pair? (%node-children n)) 'rest 'none))]
          [(body) (set n 'none)])))))

(commands:define-command (hide-body)
  "Hides every entry's text before its first child, leaving every heading shown."
  (%change-outline! 'folding:hide-body (lambda (v doc nodes get set strays!) (%hide-body! nodes get set))))

(commands:define-command (hide-sublevels [levels (and (commands:prefix-argument) (commands:prefix-number))])
  "Shows only the headings LEVELS deep or less, by default the depth of the entry whose heading line holds point, or 1."
  (unless (or (not levels) (fixnum? levels))
    (assertion-violation 'folding:hide-sublevels "not a number of levels" levels))
  (%change-outline! 'folding:hide-sublevels
    (lambda (v doc nodes get set strays!)
      (strays!)
      (%hide-sublevels! 'folding:hide-sublevels nodes
        (or levels
            (let* ([p (views:point v)] [n (%node-at nodes p)])
              (if (and n (fx= (document:line doc (%node-start n)) (document:line doc p))) (%node-depth n) 1)))
        get set))))

(commands:define-command (show-all)
  "Shows every heading and its text."
  (%change-outline! 'folding:show-all (lambda (v doc nodes get set strays!) (strays!) (%show-all! nodes get set))))

(commands:define-command (cycle)
  "Cycles the entry at point: everything after its heading hidden, its children's headings only, everything shown."
  (let ([said (%change-outline! 'folding:cycle
                (lambda (v doc nodes get set strays!)
                  (let ([n (%node-at nodes (views:point v))])
                    (and n
                         (case (%visibility n get)
                           [(hidden)
                            (if (pair? (%node-children n))
                                (begin (%show-children! n 1 get set) "Only headings")
                                (begin (%show-subtree! n get set) "Show all"))]
                           [(partly) (%show-subtree! n get set) "Show all"]
                           [else (%hide-subtree! n get set) "Hide all"])))))])
    (when said (ask:message said))))

;; outline--cycle-buffer-state is the buffer's, and a view's folds are
;; its own, so the state is the view's while it shows that buffer.
(define %buffer-states (make-weak-eq-hashtable))

(commands:define-command (cycle-buffer [level (and (commands:prefix-argument) (commands:prefix-number))])
  "Cycles the buffer: top-level headings, all headings, everything."
  (unless (or (not level) (fixnum? level))
    (assertion-violation 'folding:cycle-buffer "not a number of levels" level))
  (let ([v (views:command-view 'folding:cycle-buffer)])
    (let ([next (%change-outline! 'folding:cycle-buffer
                  (lambda (v doc nodes get set strays!)
                    (let ([state (let ([kept (eq-hashtable-ref %buffer-states v #f)])
                                   (if (and kept (eq? (car kept) (views:buffer v))) (cdr kept) 'show-all))])
                      (cond
                        [level
                         (strays!)
                         (%hide-sublevels! 'folding:cycle-buffer nodes level get set)
                         (cons 'all-heading (format "All headings up to level ~a" level))]
                        [(and (eq? state 'show-all) (pair? nodes))
                         (strays!)
                         (%hide-sublevels! 'folding:cycle-buffer nodes 1 get set)
                         (cons 'top-level "Top level headings")]
                        [(memq state '(show-all top-level))
                         (strays!)
                         (%show-all! nodes get set)
                         (%hide-body! nodes get set)
                         (cons 'all-heading "All headings")]
                        [else (strays!) (%show-all! nodes get set) (cons 'show-all "Show all")]))))])
      (eq-hashtable-set! %buffer-states v (cons (views:buffer v) (car next)))
      (ask:message (cdr next)))))

(define-record-type %block
  (sealed #t)
  (fields start fold-start fold-end))

;; A block folds from the end of its first line to the end of its last
;; line holding more than blanks, as VS Code folds a range; parsers give
;; a block the blank lines after it.
(define (%block-fold doc block)
  (let* ([s (car block)] [a (%line-end doc s)]
         [last (let loop ([q (cdr block)])
                 (if (and (fx> q a) (memv (%char doc (fx- q 1)) '(#\space #\tab #\newline #\return))) (loop (fx- q 1)) q))])
    (and (fx> last a) (let ([b (%line-end doc (fx- last 1))]) (and (fx> b a) (make-%block s a b))))))

(define (%blocks-answer who b)
  (let loop ([entries (hooks:entries block-sources)])
    (if (null? entries)
        '()
        (let ([answer ((car entries) b)])
          (cond
            [(not answer) (loop (cdr entries))]
            [(and (list? answer)
                  (for-all (lambda (x) (and (pair? x) (fixnum? (car x)) (fixnum? (cdr x)) (fx<= 0 (car x) (cdr x)))) answer))
             answer]
            [else (assertion-violation who "a block source returned neither a list of pairs of positions nor #f" answer)])))))

(define (%block-context who)
  (let ([v (views:command-view who)])
    (let again ()
      (let-values ([(b answer) (%wait-at-point who v
                                 (lambda (b)
                                   (let ([version (buffers:version b)])
                                     (cons version (buffers:with-buffer b (%blocks-answer who b))))))])
        (if (fx= (car answer) (buffers:version b))
            (let* ([doc (buffers:document b)]
                   [blocks (fold-right (lambda (x acc) (let ([f (%block-fold doc x)]) (if f (cons f acc) acc))) '() (cdr answer))])
              (%adopt! v b 'block (map %block-fold-start blocks))
              (values v b doc blocks (%live v b 'block)))
            (again))))))

(define (%starting-within folds lo hi) (filter (lambda (f) (fx<= lo (car f) hi)) folds))

(define (%innermost folds)
  (fold-left (lambda (best f) (if (fx> (car f) (car best)) f best)) (car folds) (cdr folds)))

;; As hs-hide-block, point goes to the fold's end.
(define (%hide-block! v b blocks folds)
  (let* ([p (views:point v)]
         [holding (filter (lambda (f) (fx<= (%block-start f) p (%block-fold-end f))) blocks)])
    (when (pair? holding)
      (let* ([f (fold-left (lambda (best f) (if (fx> (%block-start f) (%block-start best)) f best)) (car holding) (cdr holding))]
             [made (cons (%block-fold-start f) (%block-fold-end f))])
        (%refold! v b 'block (%starting-within folds (%block-start f) (%block-fold-end f)) (list made) %fold-end-target)
        (views:set-point! v (cdr made))))))

;; As hs-show-block, a block whose first line holds point is found at
;; the line's end; a fold's end holds point too, where hiding put it.
(define (%show-block! v b doc folds)
  (let* ([p (views:point v)] [q (%line-end doc p)]
         [found (filter (lambda (f) (or (fx<= (car f) p (cdr f)) (fx<= (car f) q (cdr f)))) folds)])
    (and (pair? found)
         (let ([f (%innermost found)])
           (%refold! v b 'block (%starting-within folds (car f) (cdr f)) '() %fold-end-target)
           #t))))

(commands:define-command (hide-block)
  "Hides the innermost block at point."
  (let-values ([(v b doc blocks folds) (%block-context 'folding:hide-block)])
    (%hide-block! v b blocks folds)))

(commands:define-command (show-block)
  "Shows the hidden block that holds point or starts on point's line, and the blocks inside it."
  (let-values ([(v b doc blocks folds) (%block-context 'folding:show-block)])
    (%show-block! v b doc folds)
    (void)))

(commands:define-command (toggle-block)
  "Shows the hidden block show-block would show, else hides the block at point."
  (let-values ([(v b doc blocks folds) (%block-context 'folding:toggle-block)])
    (unless (%show-block! v b doc folds)
      (%hide-block! v b blocks folds))))

(commands:define-command (hide-all-blocks)
  "Hides every outermost block."
  (let-values ([(v b doc blocks folds) (%block-context 'folding:hide-all-blocks)])
    (%refold! v b 'block folds
      (fold-right
        (lambda (f acc)
          (if (exists (lambda (g) (and (not (eq? f g)) (fx< (%block-fold-start g) (%block-fold-start f) (%block-fold-end g)))) blocks)
              acc
              (cons (cons (%block-fold-start f) (%block-fold-end f)) acc)))
        '() blocks)
      (%line-start-target doc))
    (ask:message "Hiding all blocks...done")))

(commands:define-command (show-all-blocks)
  "Shows every block."
  (let-values ([(v b doc blocks folds) (%block-context 'folding:show-all-blocks)])
    (%refold! v b 'block folds '() %fold-end-target)
    (ask:message "Showing all blocks ... done")))

(keys:bind! keymap "C-c @" prefix-keymap)

(for-each (lambda (binding) (keys:bind! prefix-keymap (car binding) (cdr binding)))
  (list (cons "C-d" hide-subtree) (cons "C-s" show-subtree) (cons "C-i" show-children) (cons "TAB" show-children)
        (cons "C-t" hide-body) (cons "C-q" hide-sublevels) (cons "C-a" show-all) (cons "C-h" hide-block)
        (cons "C-c" toggle-block) (cons "C-e" toggle-block) (cons "C-M-h" hide-all-blocks) (cons "C-M-s" show-all-blocks)))
