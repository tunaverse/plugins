#!tuna
(plugin top)
(import (sampler) (system-processes) (buffers) (document) (views) (layout) (editing) (keys) (commands) (modes) (transient) (ask)
        (web) (haml) (hooks) (options) (tables) (undo) (top figures) (top rows) (top readings) (top screen))

(define %self (current-owner))

(define %all-sections '(cpu memory disks network processes gpu))

(define (%sections? v) (and (list? v) (for-all (lambda (s) (memq s %all-sections)) v) #t))

(define (%seconds? v) (and (real? v) (finite? v) (positive? v)))

(options:define-option interval 2 %seconds?
  "Seconds between readings while a browser shows top. Processes are read at most twice a second and sensors, load and file systems once, however short it is."
  (lambda (v) (%follow-drawing! #f)))

(options:define-option sections '(cpu memory disks network processes) %sections?
  "The sections top shows, a list of cpu, memory, disks, network, processes and gpu; without gpu, graphics cards show under the CPU."
  (lambda (v) (%take-once!) (%follow-drawing! #f)))

(options:define-option interface #f (lambda (v) (or (not v) (string? v)))
  "The network interface top shows, such as \"enp2s0\", or #f for the one with the default route."
  (lambda (v) (%take-network!)))

(options:define-option shared-scale? #f boolean?
  "Whether the network's two graphs have one scale, or each its own.")

(options:define-option split-traffic? #f boolean?
  "Whether a disk's graph shows bytes read and written apart, or the share of the time it was busy.")

(options:define-option motion? #t boolean?
  "Whether graphs slide steadily from reading to reading, or stand still between them.")

(options:define-option sort 'cpu column?
  "The column processes sort by: pid, name, command, threads, user, memory or cpu."
  (lambda (v) (%order-again!)))

(options:define-option reversed? #f boolean?
  "Whether processes are in the reverse of their column's order, which is the largest figure or the first name on top."
  (lambda (v) (%order-again!)))

(options:define-option tree? #f boolean?
  "Whether processes show as a tree, each under its parent."
  (lambda (v) (%order-again!)))

(options:define-option details? #f boolean?
  "Whether the selected process's details show above the list.")

(options:define-option follow? #f boolean?
  "Whether the list scrolls with each reading to keep the selected process in view.")

(options:define-option per-core? #f boolean?
  "Whether a process's CPU share is of one core, so that it can pass 100, or of the whole machine."
  (lambda (v) (%order-again!)))

(options:define-option memory-share? #f boolean?
  "Whether a process's memory shows as a percentage of the machine's, or in bytes.")

(options:define-option cpu-window 5 (lambda (v) (and (real? v) (finite? v) (>= v 0)))
  "Seconds a process's CPU share is averaged over, so that rows sorted by it keep their places; 0 shows each reading."
  (lambda (v) (%take-once!)))

(tables:define-table keymap "Keys in the *top* buffer.")

(tables:define-table filter-keymap "Keys while the filter takes text, before those of the *top* buffer.")

(hooks:define-hook mode-hook "Called in the *top* buffer as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Top") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %filtering? #f)

(modes:define-minor-mode filtering? "Whether the filter of top's process list takes text."
  (state () (and %filtering? (eq? (buffers:current) (buffer))))
  (depth -10)
  (keymap filter-keymap))

(define (%refuse-edits node edit) #f)

;; A line break would hide what is before it.
(define (%filter-edit? node edit)
  (and %filtering?
       (let ([doc (buffers:piece-document (buffers:edit-inserted edit))]) (= 1 (document:line doc (document:length doc))))))

(define (%draw-filter node view) (haml (:span.top-filter (views:draw-children view node))))

(define (%draw-whole-page node view) (%draw-page node view))

(define (%draw-root node view) (haml (:div.top-screen (views:draw-children view node))))

(define (%draw-list node view)
  (haml (:ul.top-rows ([style (format "--top-count:~a" (vector-length %entries))]) (views:draw-children view node))))

(define (%draw-list-row node view) (%draw-row (- (document:node-start node) 1)))

(buffers:define-kind %filter (inline) (consent %filter-edit?) (draw %draw-filter))

;; Each part of the page a draw places on its own is in a node of its
;; own: the filter, and for each view of the buffer the view of the list
;; in it.
(buffers:define-kind %slot (content nodes) (consent %refuse-edits))

(buffers:define-kind %page (content nodes) (whole) (consent %refuse-edits) (draw %draw-whole-page))

;; Views gives a node drawn whole its own row, which a buffer's root is not.
(buffers:define-kind %root (content nodes) (consent %refuse-edits) (draw %draw-root))

;; The list is a buffer of its own, a row for each process, so that each
;; page scrolls it as it scrolls any view, by hand too, and draws the rows
;; near those in view. A row is known by its place, and what stands there
;; is drawn from %entries.
(buffers:define-kind %list (content nodes) (consent %refuse-edits) (draw %draw-list))

(buffers:define-kind %list-row (content atom) (draw %draw-list-row))

(tables:define-table list-keymap "Clicks beside the rows of top's process list.")

(hooks:define-hook %list-mode-hook)

(modes:define-major-mode %list-mode (parent modes:special) (lighter "Processes") (keymap list-keymap) (hook %list-mode-hook) (plugin-only #t))

(define (buffer) (buffers:find "*top*"))

(define (%check-buffer who) (or (buffer) (error who "top is not shown")))

(define (%make-quiet-buffer! name content mode)
  (let ([b (buffers:make name content)])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    (buffers:with-buffer b (options:set-local! views:cursor-visible #f views:hand-scroll-moves-point #f undo:limit 0))
    b))

(define (%make-buffer!)
  (call-as-owner %self
    (lambda ()
      (let ([b (%make-quiet-buffer! "*top*" (%root '() (%page '() (%slot '() (%filter '() "")))) mode)])
        (buffers:with-buffer b (options:set-local! buffers:revert-function refresh))
        b))))

(define (%list-buffer)
  (or (buffers:find " *top processes*")
      (let ([b (%make-quiet-buffer! " *top processes*" (%list '()) %list-mode)])
        (buffers:with-buffer b (options:set-local! views:drawn-screens 1/2))
        b)))

(define (%set-list-length! n)
  (let* ([b (%list-buffer)] [end (- (document:length (buffers:document b)) 1)] [have (- end 1)])
    (cond
      [(< have n)
       (buffers:with-read-only-inhibited b
         (buffers:splice! b end end (apply document:from-datum (map (lambda (i) (%list-row '())) (iota (- n have))))))]
      [(> have n) (buffers:with-read-only-inhibited b (buffers:splice! b (+ n 1) end (document:from-datum)))])))

;; The root's, the page's, the slot's and the filter's openings stand
;; before the text.
(define %filter-start 4)

(define (%filter-end) (- (document:node-end (document:token (buffers:document (buffer)) (- %filter-start 1))) 1))

(define (filter-text)
  "What the process list is filtered by, or the empty text."
  (if (buffer) (buffers:text-between (buffers:document (buffer)) %filter-start (%filter-end)) ""))

(define (%write-filter! text)
  (buffers:with-read-only-inhibited (buffer)
    (buffers:splice! (buffer) %filter-start (%filter-end) (document:from-utf8 (string->utf8 text)))))

(define-syntax %here
  (syntax-rules () [(_ body ...) (buffers:with-buffer (buffer) body ...)]))

(define (%set! option v) (%here (options:set-local! option v)))

(define (%toggle! option) (%set! option (not (%here (option)))))

(define %lists '())

(define (%page-node) (document:token (buffers:document (buffer)) 1))

(define (%slots)
  (let ([slots '()])
    (document:for-each-child (%page-node) 2 (- (document:node-end (%page-node)) 1)
      (lambda (child at) (set! slots (cons child slots))))
    (reverse slots)))

(define (%list-view-of slot) (document:node-attribute slot 'list #f))

(define (%slot-for view)
  (let ([l (assq view %lists)]) (and l (let ([id (views:id (cdr l))]) (find (lambda (slot) (eqv? id (%list-view-of slot))) (cdr (%slots)))))))

(define (%splice-page! start end content)
  (buffers:with-read-only-inhibited (buffer) (buffers:splice! (buffer) start end content)))

(define (%add-list! view)
  (let* ([list-view (views:make (%list-buffer))] [id (views:id list-view)] [end (- (document:node-end (%page-node)) 1)])
    (set! %lists (cons (cons view list-view) %lists))
    (%splice-page! end end
      (document:from-datum
        (%slot (list (cons 'list id)) (views:view (list (cons 'view id) (cons 'buffer (buffers:name (%list-buffer))))))))))

(define (%remove-list! l)
  (let ([slot (%slot-for (car l))])
    (when slot (%splice-page! (document:node-start slot) (document:node-end slot) (document:from-datum)))
    (set! %lists (remq l %lists))
    (views:drop! (cdr l))))

(define (%keep-lists!)
  (let ([views (views:showing (buffer))])
    (for-each (lambda (l) (unless (memq (car l) views) (%remove-list! l))) %lists)
    (for-each (lambda (v) (unless (assq v %lists) (%add-list! v))) views)))

;; Taken from the readings once each has been taken, so that a screen is
;; of one time, and kept while the screen is held still.
(define %moment '())
(define %cpu #f)
(define %gpus '())
(define %memory #f)
(define %disks '())
(define %network #f)
(define %processes #f)
(define %readings-taken 0)

(define %new-readings? #f)
(define %take-once? #f)
(define %held? #f)

(define (held?) %held?)

(define %entries '#())
(define %order-old? #f)
(define %filtered-by "")

(define %folded '())

;; The selection stays on its process, wherever its row goes. One that
;; has ended keeps its last figures and its place in the list, so the next
;; row down is still next.
(define %selected #f)
(define %selected-in #f)
(define %selected-place 0)
(define %selected-ended? #f)
(define %selected-traffic #f)

(define (%take-once!) (set! %take-once? #t) (set! %new-readings? #t))

(define (%order-again!) (set! %order-old? #t))

(define (%shows? s) (and (memq s (%here (sections))) #t))

(define (%take-network!)
  (when (buffer)
    (set! %network (and (%shows? 'network) (top/readings:take-network %moment (%here (interval)) (%here (interface)))))))

(define (%take-readings! once?)
  (let ([step (%here (interval))] [before %moment])
    (set! %moment (top/readings:moment))
    (set! %cpu (and (%shows? 'cpu) (top/readings:take-cpu %moment step)))
    (set! %gpus (if (or (%shows? 'gpu) (%shows? 'cpu)) (top/readings:take-gpus %moment step) '()))
    (set! %memory (and (%shows? 'memory) (top/readings:take-memory %moment step)))
    (set! %disks (if (%shows? 'disks) (top/readings:take-disks %moment step) '()))
    (%take-network!)
    ;; After the list was hidden for a while, no share is known until the
    ;; second reading, and the rows from before stay until then.
    (unless (and %processes (%shows? 'processes)
                 (or (top/readings:cold?) (not (or once? (top/readings:read-between? before %moment system-processes:source)))))
      (set! %processes (and (%shows? 'processes) (top/readings:take-processes (%here (cpu-window)))))
      (set! %order-old? #t))
    (set! %readings-taken (+ %readings-taken 1))))

(define (%descending?) (if (column-descending? (sort)) (not (reversed?)) (reversed?)))

(define (%unit) (if (%here (per-core?)) 1 (top/readings:processors)))

(define (%key p) (cons (process-pid p) (process-start p)))

(define (%folded? p) (and (member (%key p) %folded) #t))

(define (%places)
  (let ([places (make-eqv-hashtable)])
    (let loop ([i 0])
      (when (< i (vector-length %entries))
        (hashtable-set! places (process-pid (entry-process (vector-ref %entries i))) i)
        (loop (+ i 1))))
    (lambda (pid) (hashtable-ref places pid #f))))

(define (%order!)
  (unless (string=? %filtered-by (filter-text))
    (set! %filtered-by (filter-text))
    (%show-first!))
  (set! %entries
    (if %processes
        (let ([all (top/readings:processes-list %processes)] [words (search-words %filtered-by)])
          (%here
            (list->vector
              (if (tree?)
                  (tree-entries all words %folded? (sort) (%descending?) (%unit) (%places))
                  (list-entries (matching all words) (sort) (%descending?) (%unit) (%places))))))
        '#()))
  (%set-list-length! (vector-length %entries))
  (set! %order-old? #f))

(define (%place-of p)
  (let loop ([i 0])
    (cond
      [(= i (vector-length %entries)) #f]
      [(same-process? p (entry-process (vector-ref %entries i))) i]
      [else (loop (+ i 1))])))

(define (%settle-selection!)
  (when (and %selected %processes)
    (let ([p (find (lambda (p) (same-process? p %selected)) (top/readings:processes-list %processes))] [place (%place-of %selected)])
      (set! %selected-ended? (not p))
      (when p
        (set! %selected p)
        (set! %selected-in %processes))
      (when place (set! %selected-place place)))))

(define (%read-traffic!)
  (unless %selected-ended?
    (set! %selected-traffic
      (and %selected (%here (details?))
           (let ([io (system-processes:io-bytes (process-row %selected))]) (and (pair? io) io))))))

(define (%in-view? list-view position)
  (let* ([client (web:current-client)] [edges (views:edges list-view client)] [first (views:edges-first edges)] [last (views:edges-last edges)])
    (and first last (<= first position last))))

;; A view shows its point when the point moves, so a point already there
;; and scrolled away from is brought back.
(define (%reveal! place)
  (for-each
    (lambda (l)
      (let ([list-view (cdr l)] [position (+ place 1)])
        (if (= position (views:point list-view))
            (unless (%in-view? list-view position) (views:place! list-view position 'center))
            (views:set-point! list-view position))))
    %lists))

(define (%show-first!) (for-each (lambda (l) (views:place! (cdr l) 1 'start)) %lists))

(define (%follow!)
  (let ([place (and %selected (%here (follow?)) (%place-of %selected))])
    (when place
      (for-each
        (lambda (l)
          (views:set-point! (cdr l) (+ place 1))
          (views:place! (cdr l) (+ place 1) 'center))
        %lists))))

;; The list on the page a command acts on, which is the selected view's.
(define (%current-list)
  (cond
    [(assq (layout:selected-view) %lists) => cdr]
    [(pair? %lists) (cdar %lists)]
    [else #f]))

(define %usual-rows 20)

(define (%rows-shown)
  (let ([client (web:current-client)] [list-view (%current-list)])
    (or (and client list-view (let-values ([(columns lines) (views:body-size list-view client)]) lines))
        %usual-rows)))

(define (%note-reading source time)
  (when (top/readings:wanted? source) (set! %new-readings? #t)))

(define (%keep-up!)
  (when (and %new-readings? (not (top/readings:under-way?))
             (or %take-once? (and (not %held?) (top/readings:due? %moment (%here (interval))))))
    (let ([once? %take-once?])
      (set! %new-readings? #f)
      (set! %take-once? #f)
      (%take-readings! once?))
    (%settle-selection!)
    (%read-traffic!))
  (when (or %order-old? (not (string=? %filtered-by (filter-text))))
    (%order!)
    (%settle-selection!)
    (%follow!)))

;; A raise here would skip the advice inside, which draws every client.
(define (%batch-ended ended)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
    (let ([b (buffer)])
      (when b
        (call-as-owner %self
          (lambda ()
            (%keep-lists!)
            (when (views:drawn? b) (%keep-up!)))))))
  (ended))

(define (%follow-drawing! killed)
  (let ([b (buffer)])
    (if (and b (not (eq? b killed)) (views:drawn? b))
        (top/readings:want! (%here (sections)) (%here (interval)) (lambda () (unless %held? (%take-once!))))
        (top/readings:want! '() 1 void))))

(define (%drawn-ranges-changed view b) (when (eq? b (buffer)) (%follow-drawing! #f)))

;; A buffer made later starts as the first did.
(define (%killed b)
  (when (eq? b (buffer))
    (%follow-drawing! b)
    (set! %filtering? #f)
    (set! %held? #f)
    (set! %folded '())
    (set! %selected #f)
    (set! %lists '())
    (let ([list-buffer (buffers:find " *top processes*")]) (when list-buffer (buffers:kill! list-buffer)))))

(define (%take-soon!)
  (%take-once!)
  (top/readings:read-now!))

(define (%details-shown?) (and %selected (%shows? 'processes) (%here (details?))))

(define (%parent-text)
  (let* ([pid (process-parent %selected)]
         [parent (find (lambda (p) (eqv? pid (process-pid p))) (top/readings:processes-list %selected-in))])
    (if parent (process-name parent) (number->string pid))))

(define (%detail)
  (let ([row (process-row %selected)])
    (top/screen:make-detail %selected %selected-ended? (system-processes:row-state row) (%parent-text)
      (system-processes:row-etime row) (system-processes:row-nice row)
      (and %selected-traffic (car %selected-traffic)) (and %selected-traffic (cdr %selected-traffic))
      (top/readings:share-history %selected-in %selected %moment (interval)) (top/readings:memory-history %selected-in %selected %moment (interval)))))

(define (%draw-row place)
  (if (and (< place (vector-length %entries)) (buffer))
      (%here
        (let* ([e (vector-ref %entries place)] [selected? (and %selected (same-process? (entry-process e) %selected))])
          (top/screen:row e %processes selected? (and selected? (follow?)) (tree?) (%unit) (memory-share?))))
      '()))

(define (%cpu-meaning)
  (format "Share of ~a~a" (if (per-core?) "one core" "the machine")
    (if (> (cpu-window) (interval)) (format ", the mean of ~a seconds" (cpu-window)) "")))

(define (%state-text)
  (let ([following (and (follow?) %selected (not %selected-ended?) (string-append "Following " (process-name %selected)))])
    (cond
      [(and %held? following) (string-append "Held still · " following)]
      [%held? "Held still"]
      [else following])))

(define (%draw-processes view controls)
  (list
    (if (%details-shown?) (top/screen:detail-section (%detail) (follow?)) '())
    (top/screen:processes-section (vector-length %entries) (%state-text)
      (top/screen:filter-field (views:draw-children view (car (%slots))) (string=? "" (filter-text)) %filtering?)
      (per-core?) (tree?) (reversed?) (follow?)
      (top/screen:headings (sort) (%descending?) (%cpu-meaning))
      (let ([slot (%slot-for view)]) (if slot (views:draw-children view slot) '()))
      controls)))

;; The controls of the whole screen stand at its top right, in whichever
;; section is there.
(define (%corner)
  (find (lambda (s) (and (%shows? s) (or (not (eq? s 'gpu)) (pair? %gpus)))) '(cpu gpu processes disks memory network)))

(define (%draw-page node view)
  (top/screen:call-with-page (number->string (views:id view)) %key-of
    (and (%here (motion?)) (cons %readings-taken (top/readings:past-grid %moment (%here (interval)))))
    (lambda ()
      (%here
        (let* ([controls (top/screen:screen-controls (interval) %held? (eq? (transient:scope) %menu-scope))] [corner (%corner)]
               [controls-in (lambda (s) (if (eq? s corner) controls '()))]
               [section (lambda (s draw) (if (%shows? s) (list (draw (controls-in s))) '()))])
          (top/screen:page (interval) %held? controls
            (append
              (section 'cpu (lambda (controls) (top/screen:cpu-section %cpu (if (%shows? 'gpu) '() %gpus) controls)))
              (if (%shows? 'gpu)
                  (map (lambda (g) (top/screen:gpu-section g (pair? (cdr %gpus)) (if (eq? g (car %gpus)) (controls-in 'gpu) '()))) %gpus)
                  '()))
            (append
              (section 'memory (lambda (controls) (top/screen:memory-section %memory controls)))
              (section 'disks (lambda (controls) (top/screen:disks-section %disks (split-traffic?) controls))))
            (section 'network (lambda (controls) (top/screen:network-section %network (shared-scale?) controls)))
            (if (%shows? 'processes) (%draw-processes view (controls-in 'processes)) '())))))))

(commands:define-command (show)
  "Shows top, a monitor of this machine: its processors, memory, disks, network and processes."
  (let* ([b (or (buffer) (%make-buffer!))] [shown (layout:reuse-view b)])
    (if shown (layout:select! shown) (layout:switch-to-buffer b))))

(commands:define-command (refresh)
  "Reads everything again now, and shows it even while the screen is held still."
  (%check-buffer 'top:refresh)
  (%take-soon!))

(commands:define-command (toggle-hold)
  "Holds the screen still, or lets it go on; readings go on meanwhile."
  (%check-buffer 'top:toggle-hold)
  (set! %held? (not %held?))
  ;; A reading asked for before, as for a section just shown, would still
  ;; change the screen.
  (if %held? (set! %take-once? #f) (%take-once!)))

(define %intervals '(1/10 1/5 1/2 1 2 3 5 10 30 60))

(commands:define-command (faster)
  "Reads more often, up to ten times a second."
  (%check-buffer 'top:faster)
  (let ([shorter (filter (lambda (s) (< s (%here (interval)))) %intervals)])
    (unless (null? shorter) (options:set! interval (car (last-pair shorter))))))

(commands:define-command (slower)
  "Reads less often, up to once a minute."
  (%check-buffer 'top:slower)
  (let ([longer (filter (lambda (s) (> s (%here (interval)))) %intervals)])
    (unless (null? longer) (options:set! interval (car longer)))))

(define (%toggle-section! who s)
  (%check-buffer who)
  (let ([shown (%here (sections))])
    (%set! sections (if (memq s shown) (remq s shown) (filter (lambda (x) (or (eq? x s) (memq x shown))) %all-sections)))))

(commands:define-command (toggle-cpu) "Shows or hides the processors." (%toggle-section! 'top:toggle-cpu 'cpu))

(commands:define-command (toggle-memory) "Shows or hides memory." (%toggle-section! 'top:toggle-memory 'memory))

(commands:define-command (toggle-disks) "Shows or hides the disks." (%toggle-section! 'top:toggle-disks 'disks))

(commands:define-command (toggle-network) "Shows or hides the network." (%toggle-section! 'top:toggle-network 'network))

(commands:define-command (toggle-processes) "Shows or hides the processes." (%toggle-section! 'top:toggle-processes 'processes))

(commands:define-command (toggle-gpu) "Shows or hides the graphics cards." (%toggle-section! 'top:toggle-gpu 'gpu))

(commands:define-command (toggle-motion)
  "Makes graphs move from one reading to the next, or change at once."
  (%check-buffer 'top:toggle-motion)
  (%toggle! motion?))

(define (%step-interface! who n)
  (%check-buffer who)
  (let* ([names (if %network (top/readings:network-interfaces %network) '())] [count (length names)])
    (when (> count 1)
      (let loop ([i 0])
        (if (string=? (list-ref names i) (top/readings:network-interface %network))
            (%set! interface (list-ref names (mod (+ i n) count)))
            (loop (+ i 1)))))))

(commands:define-command (next-interface [n (commands:prefix-number)])
  "Shows the network interface N after this one, among those that ever carried anything."
  (%step-interface! 'top:next-interface n))

(commands:define-command (previous-interface [n (commands:prefix-number)])
  "Shows the network interface N before this one."
  (%step-interface! 'top:previous-interface (- n)))

(commands:define-command (toggle-shared-scale)
  "Gives the network's two graphs one scale, or each its own."
  (%check-buffer 'top:toggle-shared-scale)
  (%toggle! shared-scale?))

(commands:define-command (toggle-split-traffic)
  "Shows bytes read from and written to each disk apart, or the share of the time it was busy."
  (%check-buffer 'top:toggle-split-traffic)
  (%toggle! split-traffic?))

(define (%select-place! place)
  (when (> (vector-length %entries) 0)
    (let ([place (max 0 (min place (- (vector-length %entries) 1)))])
      (set! %selected (%own-figures (entry-process (vector-ref %entries place))))
      (set! %selected-in %processes)
      (set! %selected-place place)
      (set! %selected-ended? #f)
      (%read-traffic!)
      (%reveal! place))))

;; A folded row shows its descendants' figures with its own.
(define (%own-figures p) (find (lambda (q) (same-process? p q)) (top/readings:processes-list %processes)))

(define (%select! place)
  (%end-following!)
  (%select-place! place))

(define (%end-following!) (when (%here (follow?)) (%set! follow? #f)))

(define (%selected-shown?) (and %selected (%shows? 'processes) (%place-of %selected) #t))

;; The first row wholly in view on the page of the client whose key ran
;; the command.
(define (%first-in-view)
  (let* ([list-view (%current-list)] [first (and list-view (views:edges-first (views:edges list-view (web:current-client))))])
    (if first (max 0 (- first 1)) 0)))

;; With nothing selected in the list, a move starts at the first row in
;; view; from a process that has ended, its place is already the next's.
(define (%move! who n)
  (%check-buffer who)
  (%select!
    (cond
      [(%selected-shown?) (+ (%place-of %selected) n)]
      [(and %selected %selected-ended?) (if (> n 0) (+ %selected-place n -1) (+ %selected-place n))]
      [else (%first-in-view)])))

(commands:define-command (next-process [n (commands:prefix-number)])
  "Selects the process N rows down."
  (%move! 'top:next-process n))

(commands:define-command (previous-process [n (commands:prefix-number)])
  "Selects the process N rows up."
  (%move! 'top:previous-process (- n)))

(define (%page-length) (max 1 (- (%rows-shown) 1)))

(commands:define-command (next-page)
  "Selects the process a page down."
  (%move! 'top:next-page (%page-length)))

(commands:define-command (previous-page)
  "Selects the process a page up."
  (%move! 'top:previous-page (- (%page-length))))

(commands:define-command (first-process)
  "Selects the first process."
  (%check-buffer 'top:first-process)
  (%select! 0))

(commands:define-command (last-process)
  "Selects the last process."
  (%check-buffer 'top:last-process)
  (%select! (- (vector-length %entries) 1)))

(define (%clicked-place event)
  (let* ([part (views:posn-part (keys:event-start event))] [pid (and part (string->number part))])
    (and pid
         (let loop ([i 0])
           (cond
             [(= i (vector-length %entries)) #f]
             [(eqv? pid (process-pid (entry-process (vector-ref %entries i)))) i]
             [else (loop (+ i 1))])))))

(define (%check-event who event) (unless (keys:event? event) (assertion-violation who "not a mouse event" event)))

;; A click in the list is in a view of its own, which is no part of the
;; layout.
(define (%page-view event)
  (let* ([view (views:posn-view (keys:event-start event))] [l (find (lambda (l) (eq? view (cdr l))) %lists)]) (if l (car l) view)))

(define (%select-view! event) (let ([view (%page-view event)]) (when view (layout:select! view))))

(commands:define-command (select-view [event (keys:command-event)])
  "Selects the view of top whose process list was clicked."
  (%check-event 'top:select-view event)
  (%select-view! event))

(commands:define-command (select-clicked [event (keys:command-event)])
  "Selects the process clicked."
  (%check-event 'top:select-clicked event)
  (%select-view! event)
  (when %filtering? (%end-filter!))
  (let ([place (%clicked-place event)]) (when place (%select! place))))

(commands:define-command (show-clicked [event (keys:command-event)])
  "Selects the process clicked and shows its details, or hides them."
  (select-clicked event)
  (toggle-details))

(commands:define-command (toggle-details)
  "Shows the selected process's details above the list, or hides them; with none selected, selects the first in view."
  (%check-buffer 'top:toggle-details)
  (let ([selected-before? %selected])
    (unless selected-before? (%select-place! (%first-in-view)))
    (if selected-before? (%toggle! details?) (%set! details? #t)))
  (%read-traffic!)
  (let ([place (and %selected (%place-of %selected))]) (when place (%reveal! place))))

(commands:define-command (toggle-follow)
  "Scrolls the list with each reading to keep the selected process in view, or stops."
  (%check-buffer 'top:toggle-follow)
  (unless (%selected-shown?) (%select-place! (%first-in-view)))
  (%toggle! follow?)
  (%follow!))

(commands:define-command (start-filter)
  "Takes text to filter the processes by: those with every word of it in their pid, name, user or command line stay."
  (%check-buffer 'top:start-filter)
  (unless (%shows? 'processes) (error 'top:start-filter "the processes are hidden"))
  (set! %filter-before (filter-text))
  (set! %filtering? #t)
  (buffers:set-read-only! (buffer) #f)
  (call-as-owner %self (lambda () (%set! views:cursor-visible #t)))
  (for-each (lambda (view) (views:set-point! view (%filter-end))) (views:showing (buffer))))

(define %filter-before "")

(define (%end-filter!)
  (set! %filtering? #f)
  (buffers:set-read-only! (buffer) #t)
  (call-as-owner %self (lambda () (%set! views:cursor-visible #f))))

(commands:define-command (finish-filter)
  "Keeps the filter as typed, and gives the keys back to the list."
  (%check-buffer 'top:finish-filter)
  (%end-filter!))

(commands:define-command (cancel-filter)
  "Puts back the filter from before typing, and gives the keys back to the list."
  (%check-buffer 'top:cancel-filter)
  (%write-filter! %filter-before)
  (%end-filter!))

(commands:define-command (finish-filter-and-move)
  "Keeps the filter as typed and selects the first process it leaves."
  (finish-filter)
  (%order!)
  (%select! 0))

(commands:define-command (clear-filter)
  "Shows every process again."
  (%check-buffer 'top:clear-filter)
  (%write-filter! "")
  (when %filtering? (%end-filter!)))

(define (%check-column who v) (unless (column? v) (assertion-violation who "not a column" v)))

(define (%read-column)
  (string->symbol (ask:choice "Sort by: " (map (lambda (c) (let ([name (symbol->string c)]) (cons name name))) columns))))

(commands:define-command (sort-by [column (%read-column)])
  "Sorts the processes by COLUMN, the largest figures or the first names on top; again reverses them."
  (%check-buffer 'top:sort-by)
  (%check-column 'top:sort-by column)
  (if (eq? column (%here (sort)))
      (%toggle! reversed?)
      (%here (options:set-local! sort column reversed? #f)))
  (%show-first!))

(commands:define-command (sort-by-next)
  "Sorts the processes by the column after the one they are sorted by, and after the last by the first."
  (%check-buffer 'top:sort-by-next)
  (let ([rest (cdr (memq (%here (sort)) columns))]) (sort-by (if (null? rest) (car columns) (car rest)))))

(commands:define-command (sort-by-pid) "Sorts the processes by process id; again reverses them." (sort-by 'pid))

(commands:define-command (sort-by-name) "Sorts the processes by name; again reverses them." (sort-by 'name))

(commands:define-command (sort-by-command) "Sorts the processes by command line; again reverses them." (sort-by 'command))

(commands:define-command (sort-by-threads) "Sorts the processes by their number of threads; again reverses them." (sort-by 'threads))

(commands:define-command (sort-by-user) "Sorts the processes by user; again reverses them." (sort-by 'user))

(commands:define-command (sort-by-memory) "Sorts the processes by memory; again reverses them." (sort-by 'memory))

(commands:define-command (sort-by-cpu) "Sorts the processes by CPU share; again reverses them." (sort-by 'cpu))

(commands:define-command (sort-by-clicked [event (keys:command-event)])
  "Sorts the processes by the column whose heading was clicked; again reverses them."
  (%check-event 'top:sort-by-clicked event)
  (%select-view! event)
  (let ([part (views:posn-part (keys:event-start event))])
    (when part (sort-by (string->symbol part)))))

(commands:define-command (reverse-order)
  "Reverses the order of the processes."
  (%check-buffer 'top:reverse-order)
  (%toggle! reversed?))

(commands:define-command (toggle-tree)
  "Shows the processes as a tree, each under its parent, or as a list."
  (%check-buffer 'top:toggle-tree)
  (%toggle! tree?))

(define (%fold! who p)
  (unless (%here (tree?)) (error who "the processes do not show as a tree"))
  (set! %folded (if (%folded? p) (remove (%key p) %folded) (cons (%key p) %folded)))
  (%order-again!))

(commands:define-command (toggle-subtree)
  "In the tree, hides the selected process's descendants, whose figures its row then includes, or shows them."
  (%check-buffer 'top:toggle-subtree)
  (%fold! 'top:toggle-subtree (%target 'top:toggle-subtree)))

(commands:define-command (toggle-clicked-subtree [event (keys:command-event)])
  "Hides the descendants of the process whose mark was clicked, or shows them."
  (%check-event 'top:toggle-clicked-subtree event)
  (%select-view! event)
  (let ([place (%clicked-place event)])
    (when place (%fold! 'top:toggle-clicked-subtree (entry-process (vector-ref %entries place))))))

(commands:define-command (toggle-per-core)
  "Shows each process's CPU share of one core, or of the whole machine."
  (%check-buffer 'top:toggle-per-core)
  (%toggle! per-core?))

(commands:define-command (toggle-memory-share)
  "Shows each process's memory as a percentage of the machine's, or in bytes."
  (%check-buffer 'top:toggle-memory-share)
  (%toggle! memory-share?))

(define (%label p) (format "~a (~a)" (process-pid p) (one-line (process-name p))))

;; What a command acts on is on the screen: a selected process the filter
;; hides is none, unless its details show.
(define (%target who)
  (%check-buffer who)
  (cond
    [(not (and %selected (or (%details-shown?) (%selected-shown?)))) (error who "no process is selected")]
    [%selected-ended? (errorf who "~a has ended" (%label %selected))]
    [else %selected]))

(define (%check-process who p) (unless (process? p) (assertion-violation who "not a process" p)))

(define (%signal-of answer)
  (let ([n (string->number answer)]) (if (and n (fixnum? n) (> n 0)) n (string->symbol (string-downcase answer)))))

(define (%signal-name signal) (if (symbol? signal) (string-upcase (symbol->string signal)) (number->string signal)))

(define (%reason c)
  (cond
    [(not (message-condition? c)) (format "~s" c)]
    [(and (format-condition? c) (irritants-condition? c)) (apply format (condition-message c) (condition-irritants c))]
    [else (condition-message c)]))

;; ACT! returns #f for a process that has ended.
(define (%act! what done p act!)
  (let ([failure (guard (c [(not (cancelled? c)) (%reason c)]) (if (act! (process-row p)) #f "it has ended"))])
    (ask:message (if failure (format "~a ~a failed: ~a" what (%label p) failure) (format "~a ~a" done (%label p))))
    (%take-soon!)))

(define (%read-signal)
  (let* ([p (%target 'top:send-signal)]
         [answer (ask:line-with-candidates (format "Send signal to ~a (default TERM): " (%label p))
                   (map (lambda (e) (vector (car e) (cdr e))) (system-processes:signals)) "TERM")])
    (values (%signal-of (if (string=? answer "") "TERM" answer)) p)))

(commands:define-command (send-signal [(signal process) (%read-signal)])
  "Sends SIGNAL, a name such as term or a number, to PROCESS, the selected one, if it is still the same process."
  (unless (or (symbol? signal) (and (fixnum? signal) (> signal 0)))
    (assertion-violation 'top:send-signal "not a signal name or number" signal))
  (%check-process 'top:send-signal process)
  (%act! (format "Sending ~a to" (%signal-name signal)) (format "Sent ~a to" (%signal-name signal)) process
         (lambda (row) (system-processes:signal! row signal))))

(define (%read-nice)
  (let ([p (%target 'top:renice)])
    (values (ask:number (format "New nice value of ~a, now ~a: " (%label p) (system-processes:row-nice (process-row p)))) p)))

(commands:define-command (renice [(nice process) (%read-nice)])
  "Sets the nice value of PROCESS, the selected one, to NICE: from -20, which runs first, to 19."
  (unless (and (integer? nice) (<= -20 nice 19)) (error 'top:renice "a nice value is a whole number from -20 to 19" nice))
  (%check-process 'top:renice process)
  (%act! "Renicing" "Reniced" process (lambda (row) (system-processes:set-priority! row (exact nice)))))

(transient:define-menu menu "What top shows and how, and what is done with the selected process.")

(define %menu-scope 'top)

(commands:define-command (show-menu)
  "Shows the menu of everything top can do, with each setting as it is; the menu stays open while they change."
  (%check-buffer 'top:show-menu)
  (transient:show! menu %menu-scope))

(define (%read-value question choices) (ask:choice question (map (lambda (c) (cons c c)) choices)))

;; A value past the last choice comes as #f, and is the first again.
(define (%choice-entry key description choices current choose!)
  (transient:variable key description current choices (lambda (v) (choose! (or v (car choices)))) %read-value))

(define (%switch-entry key description option)
  (%choice-entry key description '("on" "off") (lambda () (if (option) "on" "off")) (lambda (v) (%set! option (string=? v "on")))))

(define (%section-entry key description s)
  (%choice-entry key description '("on" "off") (lambda () (if (%shows? s) "on" "off"))
    (lambda (v) (unless (eq? (string=? v "on") (%shows? s)) (%toggle-section! 'top:show-menu s)))))

(define (%with-value name value) (string-append name " (" value ")"))

(define (%interval-text)
  (let ([v (interval)]) (format "every ~a s" (if (integer? v) (exact v) (inexact v)))))

(define (%interface-name) (if (and %network (top/readings:network-interface %network)) (top/readings:network-interface %network) "none"))

(define (%selected-name) (if %selected (format "~a ~a" (process-name %selected) (process-pid %selected)) "none"))

(define (%selected-nice) (if %selected (number->string (system-processes:row-nice (process-row %selected))) "none"))

(define (%column-name c) (let ([title (top/screen:column-title c)]) (if (eq? c 'cpu) "CPU" title)))

;; Each button of the screen by the part its mark names.
(define %controls
  (list (cons "faster" faster) (cons "slower" slower) (cons "hold" toggle-hold) (cons "menu" show-menu)
        (cons "disks" toggle-split-traffic) (cons "scales" toggle-shared-scale)
        (cons "previous-interface" previous-interface) (cons "next-interface" next-interface)
        (cons "filter" start-filter) (cons "clear-filter" clear-filter) (cons "share" toggle-per-core) (cons "tree" toggle-tree)
        (cons "reverse" reverse-order) (cons "follow" toggle-follow) (cons "details" toggle-details)
        (cons "signal" send-signal) (cons "renice" renice)
        (cons "cpu" toggle-cpu) (cons "memory" toggle-memory) (cons "disks-shown" toggle-disks) (cons "network" toggle-network)
        (cons "processes" toggle-processes)))

(commands:define-command (press-button [event (keys:command-event)])
  "Runs the command of the button clicked, in its view."
  (%check-event 'top:press-button event)
  (let ([c (assoc (views:posn-part (keys:event-start event)) %controls)] [view (%page-view event)])
    (when (and c view)
      (layout:select! view)
      (views:with-view view (commands:run (cdr c))))))

;; The key of each command, as the keymap is now: the first bound, since
;; a later one is another way to it.
(define %known-keys (cons #f '()))

(define (%keys-of-commands)
  (let ([version (tables:version keymap)])
    (unless (eqv? version (car %known-keys))
      (set! %known-keys
        (cons version (fold-left (lambda (known b) (if (assq (cdr b) known) known (cons (cons (cdr b) (car b)) known))) '() (keys:bindings keymap)))))
    (cdr %known-keys)))

(define (%key-of part)
  (let* ([c (assoc part %controls)] [k (and c (assq (cdr c) (%keys-of-commands)))]) (and k (cdr k))))

(define (%bind-click! keymap command)
  (keys:bind! keymap "<mouse-1>" command)
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>")))

(transient:add! menu "Update"
  (transient:staying-command "-" "Faster" faster)
  (transient:staying-command "+" (lambda () (%with-value "Slower" (%interval-text))) slower)
  (%choice-entry "z" "Hold still" '("on" "off") (lambda () (if %held? "on" "off"))
    (lambda (v) (unless (eq? (string=? v "on") %held?) (toggle-hold))))
  (transient:staying-command "g" "Refresh" refresh)
  (%switch-entry "a" "Motion" motion?))
(transient:add! menu "Show"
  (%section-entry "1" "CPU" 'cpu)
  (%section-entry "2" "Memory" 'memory)
  (%section-entry "3" "Disks" 'disks)
  (%section-entry "4" "Network" 'network)
  (%section-entry "5" "Processes" 'processes)
  (%section-entry "6" "GPU" 'gpu))
(transient:add! menu "Network and disks"
  (transient:staying-command "]" (lambda () (%with-value "Next interface" (%interface-name))) next-interface)
  (transient:staying-command "[" "Previous interface" previous-interface)
  (%choice-entry "y" "Scales" '("one" "two") (lambda () (if (shared-scale?) "one" "two")) (lambda (v) (%set! shared-scale? (string=? v "one"))))
  (%choice-entry "i" "Disks" '("activity" "reads and writes") (lambda () (if (split-traffic?) "reads and writes" "activity"))
    (lambda (v) (%set! split-traffic? (string=? v "reads and writes")))))
(transient:add! menu "Processes"
  (transient:command "/" (lambda () (%with-value "Filter" (if (string=? "" (filter-text)) "none" (filter-text)))) start-filter)
  (transient:shown-if (lambda () (not (string=? "" (filter-text)))) (transient:staying-command "c" "Clear the filter" clear-filter))
  (transient:staying-command "s" (lambda () (%with-value "Sort by" (%column-name (sort)))) sort-by-next)
  (%switch-entry "R" "Reversed" reversed?)
  (%switch-entry "T" "Tree" tree?)
  (transient:shown-if (lambda () (tree?)) (transient:staying-command "TAB" "Fold or unfold" toggle-subtree))
  (%choice-entry "%" "Share of" '("machine" "one core") (lambda () (if (per-core?) "one core" "machine"))
    (lambda (v) (%set! per-core? (string=? v "one core"))))
  (%choice-entry "m" "Memory in" '("bytes" "percent") (lambda () (if (memory-share?) "percent" "bytes"))
    (lambda (v) (%set! memory-share? (string=? v "percent")))))
(transient:add! menu "Selected process"
  (transient:staying-command "RET" (lambda () (%with-value "Details" (%selected-name))) toggle-details)
  (%choice-entry "F" "Follow" '("on" "off") (lambda () (if (follow?) "on" "off"))
    (lambda (v) (unless (eq? (string=? v "on") (%here (follow?))) (toggle-follow))))
  (transient:command "k" "Signal" send-signal)
  (transient:command "r" (lambda () (%with-value "Renice" (%selected-nice))) renice))
(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "?" show-menu) (cons "g" refresh) (cons "z" toggle-hold) (cons "-" faster) (cons "+" slower) (cons "=" slower)
        (cons "a" toggle-motion)
        (cons "1" toggle-cpu) (cons "2" toggle-memory) (cons "3" toggle-disks) (cons "4" toggle-network) (cons "5" toggle-processes)
        (cons "6" toggle-gpu)
        (cons "]" next-interface) (cons "[" previous-interface) (cons "y" toggle-shared-scale) (cons "i" toggle-split-traffic)
        (cons "n" next-process) (cons "p" previous-process) (cons "SPC" next-page) (cons "S-SPC" previous-page) (cons "DEL" previous-page)
        (cons "<home>" first-process) (cons "<end>" last-process)
        (cons "RET" toggle-details) (cons "F" toggle-follow) (cons "/" start-filter) (cons "c" clear-filter)
        (cons "s p" sort-by-pid) (cons "s n" sort-by-name) (cons "s a" sort-by-command) (cons "s t" sort-by-threads)
        (cons "s u" sort-by-user) (cons "s m" sort-by-memory) (cons "s c" sort-by-cpu) (cons "s s" sort-by)
        (cons "R" reverse-order) (cons "T" toggle-tree) (cons "TAB" toggle-subtree) (cons "%" toggle-per-core) (cons "m" toggle-memory-share)
        (cons "k" send-signal) (cons "r" renice)))
(for-each (lambda (pair) (keys:remap! keymap (car pair) (cdr pair)))
  (list (cons editing:next-line next-process) (cons editing:previous-line previous-process)
        (cons views:scroll-up next-page) (cons views:scroll-down previous-page)
        (cons editing:beginning-of-buffer first-process) (cons editing:end-of-buffer last-process)))
(for-each (lambda (binding) (keys:bind! filter-keymap (car binding) (cdr binding)))
  (list (cons "<printing-char>" editing:self-insert) (cons "SPC" editing:self-insert) (cons "DEL" editing:delete-backward-char)
        (cons "RET" finish-filter) (cons "TAB" keys:ignore) (cons "<home>" editing:move-beginning-of-line) (cons "<end>" editing:move-end-of-line)))
;; modes:special gives editing:self-insert's keys to keys:undefined, in
;; whichever keymap binds them.
(keys:remap! filter-keymap editing:self-insert editing:self-insert)
(for-each (lambda (pair) (keys:remap! filter-keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit cancel-filter) (cons editing:next-line finish-filter-and-move) (cons editing:previous-line finish-filter)))
(%bind-click! top/screen:control-keys press-button)
(keys:bind! top/screen:control-keys "<double-mouse-1>" press-button)
(%bind-click! top/screen:heading-keys sort-by-clicked)
(keys:bind! top/screen:heading-keys "<double-mouse-1>" sort-by-clicked)
(%bind-click! top/screen:fold-keys toggle-clicked-subtree)
(%bind-click! top/screen:row-keys select-clicked)
(keys:bind! top/screen:row-keys "<double-mouse-1>" show-clicked)
(%bind-click! list-keymap select-view)

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list refresh toggle-hold faster slower toggle-cpu toggle-memory toggle-disks toggle-network toggle-processes toggle-gpu toggle-motion
        next-interface previous-interface toggle-shared-scale toggle-split-traffic next-process previous-process next-page previous-page
        first-process last-process toggle-details toggle-follow start-filter clear-filter
        sort-by sort-by-next sort-by-pid sort-by-name sort-by-command sort-by-threads sort-by-user sort-by-memory sort-by-cpu reverse-order
        toggle-tree toggle-subtree toggle-per-core toggle-memory-share send-signal renice show-menu))
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list press-button select-view select-clicked show-clicked sort-by-clicked toggle-clicked-subtree finish-filter cancel-filter finish-filter-and-move))

(tables:set! web:stylesheets 'top "top/top.css")
(hooks:add! views:drawn-ranges-changed %drawn-ranges-changed)
(hooks:add! buffers:killed %killed)
(hooks:add! sampler:sampled %note-reading)
(advice-add! batch-ended %batch-ended)
