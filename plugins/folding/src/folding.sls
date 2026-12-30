#!tuna
(plugin folding)
(import (buffers) (document) (indentation) (views) (outline) (commands) (keys) (modes) (hooks) (tables) (ask) (web))

(tables:define-table keymap "Keys in buffers where folding:mode is on.")

(tables:define-table prefix-keymap "Keys after C-c @ where folding:mode is on.")

(modes:define-minor-mode mode
  "Whether C-c @ holds the folding commands in the buffer, as outline-minor-mode and hs-minor-mode give them."
  (keymap keymap))

(hooks:define-hook block-sources
  "Called with a buffer, current, in order, until an entry returns the buffer's foldable blocks, a list whose elements are pairs of a block's start and end or folding:make-block values; an entry returns #f when it has no answer, and may pause.")

(define-record-type (%block %make-block %block?)
  (sealed #t)
  (fields start end kind label))

(define (make-block start end kind label)
  (unless (and (fixnum? start) (fixnum? end) (fx<= 0 start end))
    (assertion-violation 'folding:make-block "not a start and an end" start end))
  (unless (or (not kind) (symbol? kind))
    (assertion-violation 'folding:make-block "a kind is neither a symbol nor #f" kind))
  (unless (or (not label) (string? label))
    (assertion-violation 'folding:make-block "a label is neither a string nor #f" label))
  (%make-block start end kind label))

(define (%char doc p)
  (and (fx>= p 0) (fx< p (document:length doc))
       (let ([t (document:token doc p)]) (and (char? t) t))))

(define (%line-end doc p)
  (let loop ([p p])
    (let ([c (%char doc p)]) (if (and c (not (char=? c #\newline))) (loop (fx+ p 1)) p))))

(define (%line-start doc p) (indentation:text-start doc (document:line doc p)))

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

;; A fold's maker is saved with it, so a fold kept from an earlier
;; session is still known for what it is.
(define %outline-maker 'folding:outline)

(define (%block-maker kind) (cons 'folding:block kind))

(define (%outline-fold? f) (eq? (views:fold-maker f) %outline-maker))

(define (%block-fold? f)
  (let ([maker (views:fold-maker f)]) (and (pair? maker) (eq? (car maker) 'folding:block))))

(define (%folds-of v own?) (filter own? (views:folds v)))

(define (%line-start-target doc) (lambda (f) (%line-start doc (views:fold-start f))))

;; One replacement, so a command that changes many folds redraws once.
(define (%refold! v remove made target)
  (views:replace-folds! v remove made)
  (for-each
    (lambda (c)
      (let* ([p (views:cursor-point c)] [f (find (lambda (f) (fx< (views:fold-start f) p (views:fold-end f))) made)])
        (when f (views:set-cursor! c (target f) (views:cursor-mark c)))))
    (views:cursors v)))

;; A key acts where it was typed, as Emacs runs a command before the
;; events after its key: a hand's scroll or another page may move point
;; while the command waits, so point goes back, moved only by edits. A
;; cycle acts on the folds and the last command the key before it left, so
;; later keys are held.
(define (%wait-at-point who v thunk)
  (let* ([b (%shown-buffer who v)]
         [kept (let ([p (views:point v)])
                 (if (buffers:with-buffer b (views:point-after-insertion?)) (buffers:anchor-after b p) (buffers:anchor b p)))]
         [answer (web:holding-input who (lambda () (thunk b)))])
    (unless (eq? (views:buffer v) b)
      (error who "The view no longer shows the buffer the command was given"))
    (let ([p (buffers:anchor-position kept)])
      (unless (fx= p (views:point v)) (views:set-point! v p)))
    (values b answer)))

;; An entry's folds start between its heading's end and its body's end,
;; where text typed at a fold's start puts them.
(define (%outline-folds v nodes)
  (let ([attached (make-eq-hashtable)])
    (for-each
      (lambda (f)
        (let* ([s (views:fold-start f)] [n (%node-at nodes s)])
          (when (and n (fx<= (%node-heading-end n) s (%node-body-end n)))
            (eq-hashtable-set! attached n (cons f (eq-hashtable-ref attached n '()))))))
      (%folds-of v %outline-fold?))
    attached))

(define (%state-from n folds)
  (let* ([he (%node-heading-end n)] [se (%node-subtree-end n)] [be (%node-body-end n)]
         [rest? (lambda (f) (and (fx< he be se) (fx>= (views:fold-start f) be) (fx>= (views:fold-end f) se)))]
         [whole? (lambda (f) (and (fx>= (views:fold-end f) se) (not (rest? f))))]
         [body? (lambda (f) (fx< (views:fold-end f) se))])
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
    (let* ([folds (%outline-folds v nodes)] [all (%all nodes)]
           [old (make-eq-hashtable)] [new (make-eq-hashtable)] [strays? #f])
      (for-each (lambda (n) (let ([s (%state-from n (eq-hashtable-ref folds n '()))]) (eq-hashtable-set! old n s) (eq-hashtable-set! new n s)))
                all)
      (let ([result (proc v doc nodes (lambda (n) (eq-hashtable-ref new n 'none)) (lambda (n s) (eq-hashtable-set! new n s))
                          (lambda () (set! strays? #t)))])
        (let ([changed (filter (lambda (n) (not (eq? (eq-hashtable-ref old n 'none) (eq-hashtable-ref new n 'none)))) all)])
          (%refold! v
            (append (apply append (map (lambda (n) (eq-hashtable-ref folds n '())) changed))
                    (if strays?
                        (let ([attached (apply append (vector->list (hashtable-values folds)))])
                          (filter (lambda (f) (not (memq f attached))) (%folds-of v %outline-fold?)))
                        '()))
            (fold-right (lambda (n acc)
                          (let ([r (%range n (eq-hashtable-ref new n 'none))])
                            (if r (cons (views:make-fold v (car r) (cdr r) #f %outline-maker) acc) acc)))
                        '() changed)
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
         [o (web:holding-input 'folding:subtree-visibility (lambda () (outline:get b)))] [nodes (%nodes o (buffers:document b))]
         [n (%node-at nodes (buffers:anchor-position kept))])
    (and n
         (let ([folds (%outline-folds view nodes)])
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

;; A block as the commands fold it: LINE-START is where the line holding
;; its start starts, which is what "point is on the block" counts from,
;; and FROM and TO what its fold hides.
(define-record-type %foldable
  (sealed #t)
  (fields line-start from to kind label))

;; A pair's block folds from the end of its first line to the end of its
;; last line holding more than blanks, as VS Code folds a range; parsers
;; give a block the blank lines after it. A make-block's ends are exact.
;; A block of one line has no fold.
(define (%foldable-of doc block)
  (if (%block? block)
      (let ([s (%block-start block)] [e (%block-end block)])
        (and (fx< (document:line doc s) (document:line doc e))
             (make-%foldable (%line-start doc s) s e (%block-kind block) (%block-label block))))
      (let* ([s (car block)] [a (%line-end doc s)]
             [last (let loop ([q (cdr block)])
                     (if (and (fx> q a) (memv (%char doc (fx- q 1)) '(#\space #\tab #\newline #\return))) (loop (fx- q 1)) q))])
        (and (fx> last a) (let ([b (%line-end doc (fx- last 1))]) (and (fx> b a) (make-%foldable s a b #f #f)))))))

(define (%block-answer? x)
  (or (%block? x)
      (and (pair? x) (fixnum? (car x)) (fixnum? (cdr x)) (fx<= 0 (car x) (cdr x)))))

;; #f when no source answered, so nothing is known to hide.
(define (%blocks-answer who b)
  (let loop ([entries (hooks:entries block-sources)])
    (and (pair? entries)
         (let ([answer ((car entries) b)])
           (cond
             [(not answer) (loop (cdr entries))]
             [(and (list? answer) (for-all %block-answer? answer)) answer]
             [else (assertion-violation who "a block source returned neither a list of blocks nor #f" answer)])))))

(define (%foldables doc answer)
  (and answer
       (fold-right (lambda (x acc) (let ([f (%foldable-of doc x)]) (if f (cons f acc) acc))) '() answer)))

(define (%make-block-fold v f)
  (views:make-fold v (%foldable-from f) (%foldable-to f) (%foldable-label f) (%block-maker (%foldable-kind f))))

;; The blocks the user showed in a buffer, in any view, so hide-kind!
;; leaves them open, also in a view that copied another's folds: anchors
;; at their folds' starts, with their kinds. The folds themselves are
;; views' to keep; this lasts while Tuna runs.
(define %opened (make-ephemeron-eq-hashtable))

(define (%opened-of b) (eq-hashtable-ref %opened b '()))

(define (%opened-at? o p) (fx= (buffers:anchor-position (car o)) p))

(define (%forget-opened! b drop?)
  (eq-hashtable-set! %opened b (filter (lambda (o) (not (drop? o))) (%opened-of b))))

(define (%note-opened! b folds)
  (let ([starts (map views:fold-start folds)])
    (%forget-opened! b (lambda (o) (memv (buffers:anchor-position (car o)) starts)))
    (eq-hashtable-set! %opened b
      (append (map (lambda (f) (cons (buffers:anchor-after b (views:fold-start f)) (cdr (views:fold-maker f)))) folds)
              (%opened-of b)))))

(define (%note-fold-opened view f)
  (when (%block-fold? f) (%note-opened! (views:buffer view) (list f))))

(define (%forget-opened-at! b starts)
  (%forget-opened! b (lambda (o) (exists (lambda (s) (%opened-at? o s)) starts))))

(define (%block-context who)
  (let ([v (views:command-view who)])
    (let again ()
      (let-values ([(b answer) (%wait-at-point who v
                                 (lambda (b)
                                   (let ([version (buffers:version b)])
                                     (cons version (buffers:with-buffer b (%blocks-answer who b))))))])
        (if (fx= (car answer) (buffers:version b))
            (let ([doc (buffers:document b)])
              (values v b doc (%foldables doc (cdr answer)) (%folds-of v %block-fold?)))
            (again))))))

(define (%starting-within folds lo hi) (filter (lambda (f) (fx<= lo (views:fold-start f) hi)) folds))

(define (%innermost folds)
  (fold-left (lambda (best f) (if (fx> (views:fold-start f) (views:fold-start best)) f best)) (car folds) (cdr folds)))

;; As hs-hide-block, point goes to the fold's end.
(define (%hide-block! v b blocks folds)
  (let* ([p (views:point v)]
         [holding (filter (lambda (f) (fx<= (%foldable-line-start f) p (%foldable-to f))) (or blocks '()))])
    (when (pair? holding)
      (let ([f (fold-left (lambda (best f)
                            (if (or (fx> (%foldable-line-start f) (%foldable-line-start best))
                                    (and (fx= (%foldable-line-start f) (%foldable-line-start best))
                                         (fx> (%foldable-from f) (%foldable-from best))))
                                f
                                best))
                          (car holding) (cdr holding))])
        (let ([made (%make-block-fold v f)])
          (%forget-opened-at! b (list (%foldable-from f)))
          (%refold! v (%starting-within folds (%foldable-from f) (%foldable-to f)) (list made) views:fold-end)
          (views:set-point! v (views:fold-end made)))))))

;; As hs-show-block, a block whose first line holds point is found at
;; the line's end; a fold's end holds point too, where hiding put it.
(define (%show-block! v b doc folds)
  (let* ([p (views:point v)] [q (%line-end doc p)]
         [found (filter (lambda (f)
                          (let ([s (views:fold-start f)] [e (views:fold-end f)]) (or (fx<= s p e) (fx<= s q e))))
                        folds)])
    (and (pair? found)
         (let* ([f (%innermost found)] [opened (%starting-within folds (views:fold-start f) (views:fold-end f))])
           (%note-opened! b opened)
           (%refold! v opened '() views:fold-end)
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
    (cond
      [(not blocks) (ask:message "No blocks to hide")]
      [else
       (%forget-opened! b (lambda (o) #t))
       (%refold! v folds
         (fold-right
           (lambda (f acc)
             (if (exists (lambda (g) (and (not (eq? f g)) (fx< (%foldable-from g) (%foldable-from f) (%foldable-to g)))) blocks)
                 acc
                 (cons (%make-block-fold v f) acc)))
           '() blocks)
         (%line-start-target doc))
       (ask:message "Hiding all blocks...done")])))

(commands:define-command (show-all-blocks)
  "Shows every block."
  (let-values ([(v b doc blocks folds) (%block-context 'folding:show-all-blocks)])
    (%note-opened! b folds)
    (%refold! v folds '() views:fold-end)
    (ask:message "Showing all blocks ... done")))

(define (%check-kind who view kind)
  (unless (views:view? view) (assertion-violation who "not a view" view))
  (unless (symbol? kind) (assertion-violation who "not a kind" kind)))

;; A source may pause, so the view may have moved on or been dropped, and
;; the text may have changed under the answer.
(define (%view-blocks who view)
  (let again ()
    (let* ([b (%shown-buffer who view)] [version (buffers:version b)]
           [answer (buffers:with-buffer b (%blocks-answer who b))])
      (cond
        [(not (memq view (views:showing b))) (values b #f '())]
        [(fx= version (buffers:version b))
         (values b (%foldables (buffers:document b) answer) (%folds-of view %block-fold?))]
        [else (again)]))))

(define (%hide-kind! who view kind spare-cursors?)
  (%check-kind who view kind)
  (let-values ([(b blocks folds) (%view-blocks who view)])
    (and blocks
         (let* ([opened (%opened-of b)]
                [points (if spare-cursors? (map views:cursor-point (views:cursors view)) '())]
                [chosen (filter (lambda (f)
                                  (and (eq? (%foldable-kind f) kind)
                                       (not (exists (lambda (o) (%opened-at? o (%foldable-from f))) opened))
                                       (not (exists (lambda (p) (fx< (%foldable-from f) p (%foldable-to f))) points))))
                                blocks)]
                [starts (map %foldable-from chosen)])
           (%refold! view
             (filter (lambda (f) (memv (views:fold-start f) starts)) folds)
             (map (lambda (f) (%make-block-fold view f)) chosen)
             (%line-start-target (buffers:document b)))
           #t))))

(define (hide-kind! view kind) (%hide-kind! 'folding:hide-kind! view kind #f))

;; A block holding a cursor stays shown, for hiding that the cursor's
;; owner did not just ask for.
(define (hide-kind-sparing-cursors! view kind) (%hide-kind! 'folding:hide-kind-sparing-cursors! view kind #t))

(define (show-kind! view kind)
  (%check-kind 'folding:show-kind! view kind)
  (let ([b (%shown-buffer 'folding:show-kind! view)])
    (%forget-opened! b (lambda (o) (eq? (cdr o) kind)))
    (%refold! view
      (filter (lambda (f) (eq? (cdr (views:fold-maker f)) kind)) (%folds-of view %block-fold?))
      '()
      views:fold-end)))

;; The blocks change as the text does, in another view or on disk, so a
;; fold takes the block of its kind that starts where it does, else one
;; that overlaps it, and opens when there is none or a cursor would be
;; inside: it never hides what is no block of its kind.
(define (%refit! view b blocks folds)
  (let ([points (map views:cursor-point (views:cursors view))] [opened (%opened-of b)])
    (define (holds-cursor? x) (exists (lambda (p) (fx< (%foldable-from x) p (%foldable-to x))) points))
    (define (block-of f)
      (let ([kind (cdr (views:fold-maker f))] [s (views:fold-start f)] [e (views:fold-end f)])
        (or (find (lambda (x) (and (eq? (%foldable-kind x) kind) (fx= (%foldable-from x) s))) blocks)
            (find (lambda (x)
                    (and (eq? (%foldable-kind x) kind) (fx< (%foldable-from x) e) (fx< s (%foldable-to x))
                         (not (exists (lambda (o) (%opened-at? o (%foldable-from x))) opened))))
              blocks))))
    (let loop ([folds folds] [taken '()] [stale '()] [made '()])
      (if (null? folds)
          (views:replace-folds! view stale made)
          (let* ([f (car folds)] [x (block-of f)])
            (cond
              [(or (not x) (memq x taken) (holds-cursor? x)) (loop (cdr folds) taken (cons f stale) made)]
              [(and (fx= (%foldable-from x) (views:fold-start f)) (fx= (%foldable-to x) (views:fold-end f))
                    (equal? (%foldable-label x) (views:fold-label f)))
               (loop (cdr folds) (cons x taken) stale made)]
              [else (loop (cdr folds) (cons x taken) (cons f stale) (cons (%make-block-fold view x) made))]))))))

(define (%refresh-view! view buffer)
  (or (not (and (memq view (views:showing buffer)) (exists %block-fold? (views:folds view))))
      (let-values ([(b blocks folds) (%view-blocks 'folding:refresh! view)])
        (and blocks
             (begin (%refit! view b blocks folds) #t)))))

;; #f when a view's blocks could not be known, its folds left as they are.
(define (refresh! buffer)
  (unless (buffers:buffer? buffer) (assertion-violation 'folding:refresh! "not a buffer" buffer))
  (fold-left (lambda (known? view) (and (%refresh-view! view buffer) known?))
    #t (views:showing buffer)))

(keys:bind! keymap "C-c @" prefix-keymap)

(for-each (lambda (binding) (keys:bind! prefix-keymap (car binding) (cdr binding)))
  (list (cons "C-d" hide-subtree) (cons "C-s" show-subtree) (cons "C-i" show-children) (cons "TAB" show-children)
        (cons "C-t" hide-body) (cons "C-q" hide-sublevels) (cons "C-a" show-all) (cons "C-h" hide-block)
        (cons "C-c" toggle-block) (cons "C-e" toggle-block) (cons "C-M-h" hide-all-blocks) (cons "C-M-s" show-all-blocks)))
(hooks:add! views:fold-opened %note-fold-opened)
;; The mode, off by default, only puts these on keys.
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list hide-subtree show-subtree show-children hide-body hide-sublevels show-all hide-block toggle-block
        hide-all-blocks show-all-blocks cycle cycle-buffer show-block show-entry))
