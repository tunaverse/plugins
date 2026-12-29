#!tuna
(plugin org)
(import (ask) (browse-url) (buffers) (commands) (comment) (document) (editing) (faces) (files) (folding)
        (hooks) (indentation) (jobs) (jump-history) (keys) (languages) (layout) (modes) (options) (outline) (syntax)
        (syntax-highlighting) (only (syntax-highlighting job) position-mapping) (tables) (text) (undo) (views) (web)
        (org-syntax) (org table) (only (paths text) computer-length))

(tables:define-table keymap "Keys in Org buffers.")
(tables:define-table link-keymap "Keys on an Org link.")
(tables:define-table checkbox-keymap "Keys on an Org check box.")
(hooks:define-hook mode-hook "Called in each buffer that turns on org:mode, after text:mode-hook.")

(modes:define-major-mode mode
  (parent text:mode)
  (lighter "Org")
  (keymap keymap)
  (hook mode-hook))

(languages:define-language "org"
  (mode mode)
  (file-names "org")
  (line-comments ("#")))

(define (%org? b) (memq mode (modes:ancestry (modes:major-mode b))))

(options:define-option todo-keywords '("TODO" "DONE")
  (lambda (words) (and (list? words) (for-all (lambda (s) (and (string? s) (not (string=? s "")))) words)))
  "Task states unless the file gives its own. A | separates unfinished and finished words; without it the last word is finished."
  (lambda (words)
    (for-each (lambda (b) (when (%org? b) (outline:forget! b) (syntax-highlighting:input-changed! b))) (buffers:all))))

(buffers:define-layer links (evaporate) (keymap link-keymap))

(buffers:define-layer checkboxes (evaporate) (keymap checkbox-keymap))

(jobs:define-worker (%highlighter input emit receive)
  (import (syntax-highlighting job) (org highlight))
  (serve input emit receive make-highlight))

(define %faces
  `((bold . ,faces:markup.strong) (italic . ,faces:markup.italic) (underline . ,faces:markup.underline)
    (strike-through . ,faces:markup.strikethrough) (code . ,faces:markup.raw) (link . ,faces:markup.link)
    (comment . ,faces:comment)))

(define-record-type (%reading %make-reading %reading?)
  (sealed #t)
  (fields version words text tree start-of end-of))

(define %readings (make-weak-eq-hashtable))

(define (%parse doc words version)
  (let ([text (document:text doc)])
    (let-values ([(start end) (position-mapping doc (string-length text))])
      (%make-reading version words text (org-parse text words '("denote")) start end))))

(define (%read b)
  (let ([version (buffers:version b)] [words (buffers:with-buffer b (todo-keywords))]
        [known (eq-hashtable-ref %readings b #f)])
    (if (and known (fx= version (%reading-version known)) (equal? words (%reading-words known)))
        known
        (let ([r (%parse (buffers:document b) words version)])
          (eq-hashtable-set! %readings b r)
          r))))

(define (%start r node) ((%reading-start-of r) (org-start node)))
(define (%end r node) ((%reading-end-of r) (org-end node)))
(define (%part r node name)
  (let ([p (org-part node name)]) (and p (substring (%reading-text r) (org-start p) (org-end p)))))

(define (%path r doc p)
  (let ([i (document:offset doc p (document:unit characters))])
    (vector->list (org-path-at (%reading-tree r) i))))

(define (%headings tree visit)
  (let loop ([n tree])
    (vector-for-each
      (lambda (child)
        (when (eq? (org-kind child) 'headline)
          (visit child)
          (loop child)))
      (org-children n))))

(define (%outline b)
  (and (%org? b)
       (let ([r (%read b)] [entries '()])
         (%headings (%reading-tree r)
           (lambda (h)
             (let* ([title (%part r h 'title)] [start (%start r h)]
                    [name (if (for-all char-whitespace? (string->list title)) "-" title)])
               (set! entries (cons (outline:make-entry name 'heading start (%end r h) start) entries)))))
         (outline:make-outline b (%reading-version r) (outline:nest (reverse entries))))))

(define (%opener n)
  (case (org-kind n)
    [(item) (org-part n 'bullet)]
    [(drawer property-drawer src-block example-block export-block comment-block quote-block verse-block special-block dynamic-block)
     (org-part n 'open)]
    [else #f]))

(define (%blocks b)
  (and (%org? b)
       (let ([r (%read b)] [blocks '()])
         (let visit ([n (%reading-tree r)])
           (let ([open (%opener n)])
             (when open (set! blocks (cons (cons (%start r open) (%end r n)) blocks))))
           (vector-for-each visit (org-children n)))
         (reverse blocks))))

(define (%custom-id? r h name)
  (define (has-child? n kind pred)
    (exists (lambda (x) (and (eq? (org-kind x) kind) (pred x))) (vector->list (org-children n))))
  (has-child? h 'section
    (lambda (s)
      (has-child? s 'property-drawer
        (lambda (d)
          (has-child? d 'node-property
            (lambda (p)
              (and (string-ci=? (%part r p 'key) "CUSTOM_ID")
                   (string-ci=? (%part r p 'value) name)))))))))

(define (%jump b r name matches? message)
  (let ([target (call/cc
                  (lambda (found)
                    (%headings (%reading-tree r)
                      (lambda (h) (when (matches? r h name) (found (%start r h)))))
                    #f))])
    (unless target (error 'org:open-at-point message name))
    (jump-history:jump-to b target)))

(define (%title? r h name) (string-ci=? name (%part r h 'title)))

(commands:define-command (open-at-point)
  "Follows a web, file or denote link, or jumps to a #custom-id or *heading in this buffer."
  (let* ([who 'org:open-at-point] [view (views:command-view who)] [b (views:buffer view)] [r (%read b)]
         [link (find (lambda (n) (eq? (org-kind n) 'link)) (%path r (buffers:document b) (views:point view)))])
    (unless link (error who "Point is not on an Org link"))
    (let ([type (string-downcase (org-property link 'type))] [path (org-property link 'path)])
      (cond
        [(member type '("http" "https" "denote"))
         (let ([address (string-append type ":" path)])
           (when (and (string=? type "denote") (not (browse-url:openable? address)))
             (error who "Load denote to open note links"))
           (browse-url:open address (web:current-client)))]
        [(string=? type "file")
         (when (or (org-property link 'search) (string=? path "") (fx> (computer-length path) 0)
                   (and (fx>= (string-length path) 2) (string=? (substring path 0 2) "//")))
           (error who "Expected a local file link without a search"))
         (layout:switch-to-buffer (files:visit (files:expanded-path path (files:directory b))))]
        [(string=? type "custom-id") (%jump b r path %custom-id? "No heading has this CUSTOM_ID")]
        [(and (string=? type "fuzzy") (fx> (string-length path) 1) (char=? (string-ref path 0) #\*))
         (%jump b r (substring path 1 (string-length path)) %title? "No heading has this title")]
        [else (error who "Unsupported Org link" (%part r link 'address))]))))

(define (%children n kind)
  (filter (lambda (child) (eq? (org-kind child) kind)) (vector->list (org-children n))))

(define (%ancestor path kind)
  (find (lambda (n) (eq? (org-kind n) kind)) path))

(define (%edit-path r doc p)
  (let ([i (document:offset doc p (document:unit characters))])
    (vector->list (org-path-at (%reading-tree r) (fxmin i (fxmax 0 (fx- (string-length (%reading-text r)) 1)))))))

(define (%paths r view)
  (let ([doc (buffers:document (views:buffer view))])
    (map (lambda (c) (%edit-path r doc (views:cursor-point c))) (views:cursors view))))

(define (%distinct nodes)
  (let ([seen (make-eq-hashtable)])
    (filter (lambda (n)
              (and (not (eq-hashtable-contains? seen n))
                   (begin (eq-hashtable-set! seen n #t) #t)))
            nodes)))

(define-record-type (%change %replace %change?)
  (sealed #t)
  (fields start end text))

(define (%change-part r part text) (%replace (%start r part) (%end r part) text))

(define (%ordered changes) (list-sort (lambda (x y) (fx> (%change-start x) (%change-start y))) changes))

;; A command may have several cursors in one subtree. Check the whole
;; set before moving any cursor or deleting a fold.
(define (%checked-changes who view changes)
  (let ([b (views:buffer view)] [ordered (%ordered changes)])
    (let-values ([(lo hi) (views:bounds view)])
      (let loop ([xs ordered] [limit hi])
        (unless (null? xs)
          (let ([a (%change-start (car xs))] [z (%change-end (car xs))])
            (unless (fx<= lo a z hi) (error who "The edit goes outside the view"))
            (when (or (fx> z limit) (and (fx= a limit) (not (eq? xs ordered))))
              (error who "The edits overlap"))
            (buffers:check-takes-text who b a z)
            (loop (cdr xs) a)))))
    ordered))

(define (%apply! who view changes)
  (let ([b (views:buffer view)])
    (for-each (lambda (x) (buffers:replace! b (%change-start x) (%change-end x) (%change-text x)))
              (%checked-changes who view changes))))

(define (%todo-words r) (vector->list (org-property (%reading-tree r) 'todo-words)))

(define (%blanks-end doc p) (indentation:blanks-end doc p (document:length doc)))

(define (%next-state old words done)
  (let ([tail (if old (cdr (member old words)) words)])
    (and (pair? tail) (not (and (member old done) (not (member (car tail) done)))) (car tail))))

(define (%todo-change r doc heading next)
  (let* ([part (org-part heading 'todo)]
         [a (if part (%start r part) (%blanks-end doc (%end r (org-part heading 'stars))))]
         [z (if part (%blanks-end doc (%end r part)) a)])
    (%replace a z (if next (string-append next " ") ""))))

(define (%each-cookie r n visit)
  (define end (case (org-kind n)
                [(headline) (org-end (org-part n 'line))]
                [else (let ([s (%reading-text r)])
                        (let loop ([i (org-start n)])
                          (if (or (fx= i (org-end n)) (char=? (string-ref s i) #\newline)) i (loop (fx+ i 1)))))]))
  (let walk ([node n])
    (vector-for-each
      (lambda (child)
        (when (fx< (org-start child) end)
          (case (org-kind child)
            [(statistics-cookie) (visit child)]
            [else (walk child)])))
      (org-children node))))

(define (%counts r n done total)
  (let ([changes '()])
    (%each-cookie r n
      (lambda (child)
        (let ([value (if (org-part child 'percent)
                         (format "~a%" (if (zero? total) 0 (quotient (* 100 done) total)))
                         (format "~a/~a" done total))])
          (unless (equal? value (%part r child 'value))
            (set! changes (cons (%change-part r (org-part child 'value) value) changes))))))
    changes))

(define (%parent-headings paths)
  (%distinct
    (filter values
      (map (lambda (path)
             (let ([h (%ancestor path 'headline)]) (and h (%ancestor (cdr (memq h path)) 'headline))))
           paths))))

(define (%task-counts r parents state)
  (let ([done (vector->list (org-property (%reading-tree r) 'done-words))])
    (apply append
      (map (lambda (parent)
             (let ([words (filter values (map state (%children parent 'headline)))])
               (%counts r parent (length (filter (lambda (s) (member s done)) words)) (length words))))
           parents))))

(commands:define-command (todo)
  "Cycles each heading through its task words and back to no state."
  (let* ([who 'org:todo] [v (views:command-view who)] [b (views:buffer v)] [r (%read b)]
         [paths (%paths r v)] [words (%todo-words r)] [done (vector->list (org-property (%reading-tree r) 'done-words))]
         [headings (%distinct (map (lambda (p) (or (%ancestor p 'headline) (error who "Before first heading"))) paths))])
    (define (state h)
      (let ([old (%part r h 'todo)]) (if (memq h headings) (%next-state old words done) old)))
    (when (null? words) (error who "No task words"))
    (let* ([changes (map (lambda (h) (%todo-change r (buffers:document b) h (state h))) headings)]
           [at-title (filter (lambda (c) (exists (lambda (x) (fx= (%change-start x) (%change-end x) (views:cursor-point c))) changes))
                             (views:cursors v))]
           [places (map (lambda (c) (buffers:anchor-after b (views:cursor-point c))) at-title)])
      (undo:with-edit-group b
        (%apply! who v (append changes (%task-counts r (%parent-headings paths) state)))
        (for-each (lambda (c a) (%place! v c (buffers:anchor-position a))) at-title places)))))

(define (%child-items n)
  (let ([holders (if (eq? (org-kind n) 'headline) (%children n 'section) (list n))])
    (apply append
      (map (lambda (holder)
             (apply append (map (lambda (group) (%children group 'item)) (%children holder 'plain-list))))
           holders))))

(define (%box-parents path)
  (let loop ([path path])
    (cond
      [(null? path) '()]
      [(eq? (org-kind (car path)) 'headline) (list (car path))]
      [(eq? (org-kind (car path)) 'item) (cons (car path) (loop (cdr path)))]
      [else (loop (cdr path))])))

(define (%box-changes r paths toggled emptied)
  (define states (make-eq-hashtable))
  (define changes '())
  (define (state n) (eq-hashtable-ref states n (org-property n 'checkbox)))
  (define (set-state! n s)
    (unless (eq? s (state n))
      (eq-hashtable-set! states n s)
      (let ([p (fx+ (%start r (org-part n 'checkbox)) 1)])
        (set! changes (cons (%replace p (fx+ p 1) (case s [(on) "X"] [(off) " "] [else "-"])) changes)))))
  (for-each
    (lambda (n)
      (let* ([children (filter values (map state (%child-items n)))] [total (length children)]
             [done (length (filter (lambda (s) (eq? s 'on)) children))])
        (cond
          [(pair? children)
           (when (state n)
             (set-state! n (cond [(fx= done total) 'on] [(or (fx> done 0) (memq 'trans children)) 'trans] [else 'off])))
           (set! changes (append (%counts r n done total) changes))]
          [(memq n toggled) (set-state! n (if (eq? (state n) 'on) 'off 'on))]
          [(memq n emptied) (set! changes (append (%counts r n 0 0) changes))])))
    (list-sort (lambda (a b) (fx> (org-start a) (org-start b))) (%distinct (apply append (map %box-parents paths)))))
  changes)

(define (%toggle! who view cursors)
  (let* ([b (views:buffer view)] [r (%read b)] [doc (buffers:document b)]
         [paths (map (lambda (c) (%edit-path r doc (views:cursor-point c))) cursors)]
         [items (map (lambda (path c)
                       (let ([item (%ancestor path 'item)])
                         (unless (and item (org-property item 'checkbox)
                                      (fx= (document:line doc (views:cursor-point c)) (document:line doc (%start r item))))
                           (error who "No check box on this item"))
                         item)) paths cursors)])
    (undo:with-edit-group b (%apply! who view (%box-changes r paths items '())))))

(commands:define-command (toggle-checkbox)
  "Toggles the check box on each item line and updates parent boxes and counts."
  (let ([v (views:command-view 'org:toggle-checkbox)]) (%toggle! 'org:toggle-checkbox v (views:cursors v))))

(commands:define-command (toggle-checkbox-at-mouse)
  "Toggles only the box the mouse pressed."
  (let* ([who 'org:toggle-checkbox-at-mouse] [v (views:command-view who)] [b (views:buffer v)]
         [r (%read b)] [p (views:point v)] [item (%ancestor (%edit-path r (buffers:document b) p) 'item)]
         [box (and item (org-part item 'checkbox))])
    (unless (and box (fx<= (%start r box) p) (fx< p (%end r box))) (error who "No check box here"))
    (%toggle! who v (list (car (views:cursors v))))))

(define (%bullet r item) (%part r item 'bullet))

(define (%ordered? bullet) (char-numeric? (string-ref bullet 0)))

(define (%indent b r item)
  (indentation:column b (%start r (org-part item 'bullet))))

(define (%indent-change who b doc line delta)
  (let* ([a (indentation:text-start doc line)] [z (%blanks-end doc a)]
         [column (document:column doc z (buffers:with-buffer b (views:tab-width)))])
    (and (char? (document:token doc z)) (not (eqv? (document:token doc z) #\newline))
         (not (fx= delta 0))
         (let ([target (fx+ column delta)])
           (when (fx< target 0)
             (errorf who "Line ~a is indented too little to move left with its item" line))
           (%replace a z (indentation:blanks b 0 target))))))

(define (%item-lines who b doc r item end delta)
  (let ([first (document:line doc (%start r item))] [last (document:line doc (fx- end 1))])
    (filter values (map (lambda (i) (%indent-change who b doc (fx+ first i 1) delta)) (iota (fx- last first))))))

(define (%number-changes who b doc r group)
  (let loop ([items (%children group 'item)] [number 1] [changes '()])
    (if (null? items)
        changes
        (let* ([item (car items)] [old (%bullet r item)] [number (or (org-property item 'counter) number)]
               [text (string-append (number->string number) (string (string-ref old (fx- (string-length old) 1))))])
          (loop (cdr items) (+ number 1)
            (cond
              [(or (not (%ordered? old)) (string=? text old)) changes]
              [else
               (let ([extra (fx- (string-length text) (string-length old))])
                 (cons (%change-part r (org-part item 'bullet) text)
                       (if (fx= extra 0) changes (append (%item-lines who b doc r item (%end r item) extra) changes))))]))))))

;; Indenting can split a numbered list in two. Track its items rather
;; than looking for every numbered list in the buffer after an edit.
(define (%list-starts r groups)
  (apply append
    (map (lambda (group)
           (let ([items (%children group 'item)])
             (if (exists (lambda (item) (%ordered? (%bullet r item))) items)
                 (map (lambda (item) (%start r item)) items)
                 '())))
         (%distinct (filter values groups)))))

;; Renumbering can shift a star bullet to column zero. Plan it on the
;; document the edit would give, before touching any points or folds.
(define (%preview doc changes starts)
  (let loop ([doc doc] [starts starts] [xs changes])
    (if (null? xs)
        (values doc starts)
        (let* ([x (car xs)] [a (%change-start x)] [z (%change-end x)] [text (%change-text x)]
               [in (if (buffers:piece? text) (buffers:piece-document text) (document:from-datum text))]
               [shift (fx- (document:length in) (fx- z a))])
          (define (move p) (cond [(fx<= p a) p] [(fx< p z) a] [else (fx+ p shift)]))
          (loop (document:replace doc a z in) (map move starts) (cdr xs))))))

(define (%heading-lines doc r)
  (let ([lines '()])
    (%headings (%reading-tree r) (lambda (h) (set! lines (cons (document:line doc (%start r h)) lines))))
    (reverse lines)))

(define (%check-headings who doc r next after)
  (let loop ([before (%heading-lines doc r)] [after (%heading-lines next after)])
    (cond
      [(and (null? before) (null? after)) (void)]
      [(or (null? before) (and (pair? after) (fx< (car after) (car before))))
       (errorf who "Indenting line ~a would turn it into a heading" (car after))]
      [(or (null? after) (fx< (car before) (car after)))
       (errorf who "Indenting line ~a would remove its heading" (car before))]
      [else (loop (cdr before) (cdr after))])))

(define (%check-item-lines who doc r next after item end reaches?)
  (let* ([line (document:line doc (%start r item))]
         [last (document:line doc (fx- end 1))]
         [moved (%ancestor (%edit-path after next (indentation:text-start next line)) 'item)])
    (unless (and moved (fx= line (document:line next (%start after moved)))
                 (reaches? (document:line next (fx- (%end after moved) 1)) last))
      (errorf who "Changing the indentation of the item on line ~a would separate it from its text" line))))

(define (%check-numbering who doc r groups changes)
  (unless (null? changes)
    (let*-values ([(next _) (%preview doc (%ordered changes) '())]
                  [(after) (%parse next (%reading-words r) #f)])
      (%check-headings who doc r next after)
      (for-each
        (lambda (group)
          (for-each
            (lambda (item) (%check-item-lines who doc r next after item (%end r item) fx=))
            (%children group 'item)))
        groups))))

(define (%plan-numbering who v r changes groups shifted)
  (let ([starts (%list-starts r groups)] [b (views:buffer v)])
    (if (and (null? starts) (null? shifted))
        '()
        (let*-values ([(doc) (buffers:document b)]
                      [(next places) (%preview doc (%checked-changes who v changes) starts)]
                      [(after) (%parse next (%reading-words r) #f)]
                      [(lists) (%distinct (filter values (map (lambda (p) (%ancestor (%edit-path after next p) 'plain-list)) places)))]
                      [(numbers) (apply append (map (lambda (g) (%number-changes who b next after g)) lists))])
          (unless (null? shifted)
            (%check-headings who doc r next after)
            (for-each (lambda (part) (%check-item-lines who doc r next after (car part) (cdr part) fx>=)) shifted))
          (%check-numbering who next after lists numbers)
          numbers))))

(define (%previous items item)
  (let loop ([items items] [prev #f])
    (cond [(null? items) #f] [(eq? item (car items)) prev] [else (loop (cdr items) (car items))])))

(define (%item-level who b r path item delta subtree?)
  (let* ([group (%ancestor path 'plain-list)] [above (cdr (memq group path))] [parent (%ancestor above 'item)]
         [previous (%previous (%children group 'item) item)] [out? (fx< delta 0)]
         [nested (%children item 'plain-list)] [old-indent (%indent b r item)]
         [children (and previous (%children previous 'plain-list))]
         [group-to (if out? (%ancestor above 'plain-list) (and (pair? children) (car (last-pair children))))])
    (when (and out? (not parent)) (error who "Cannot outdent a top-level item"))
    (when (and out? (not subtree?) (pair? nested)) (error who "Outdent this item with its children"))
    (when (and (not out?) (not previous)) (error who "Cannot indent the first item"))
    (let* ([sample (and group-to (car (%children group-to 'item)))]
           [column (if sample (%indent b r sample) (fx+ (indentation:column b (%end r (org-part previous 'bullet))) 1))]
           [old (%bullet r item)] [marker (if sample (%bullet r sample) old)]
           [end (if (or subtree? (null? nested)) (%end r item) (%start r (car nested)))]
           [shift (fx+ (fx- column old-indent) (fx- (string-length marker) (string-length old)))])
      (values (cons (%replace (%start r item) (%end r (org-part item 'bullet))
                             (string-append (indentation:blanks b 0 column) marker))
                    (%item-lines who b (buffers:document b) r item end shift))
              (list group group-to) end))))

(define (%heading-level who r h delta subtree?)
  (define changes '())
  (define (shift n)
    (let ([z (%end r (org-part n 'stars))])
      (set! changes (cons (if (fx< delta 0) (%replace (fx- z 1) z "") (%replace z z "*")) changes))))
  (when (and (fx< delta 0) (fx= 1 (org-property h 'level))) (error who "Cannot promote a level-one heading"))
  (shift h)
  (when subtree? (%headings h shift))
  changes)

(define (%at-start-line r doc path p)
  (find (lambda (n) (and (memq (org-kind n) '(item headline))
                         (fx= (document:line doc p) (document:line doc (%start r n)))))
        path))

(define (%refresh-level-boxes! who v anchors parents)
  (let* ([b (views:buffer v)] [r (%read b)] [doc (buffers:document b)])
    (define (at a) (%edit-path r doc (buffers:anchor-position a)))
    (let ([paths (map at anchors)] [old (map at parents)])
      (%apply! who v (%box-changes r (append paths old) '() (map (lambda (p) (%ancestor p 'item)) old))))))

;; Changing only the parent can leave a former child hidden beyond
;; the parent's new end, where cycling the parent cannot reach it.
(define (%separating-children who v r nodes)
  (let ([b (views:buffer v)] [places '()])
    (for-each
      (lambda (n)
        (for-each
          (lambda (child)
            (let ([p (%start r child)])
              (when (exists (lambda (f) (fx< (car f) p (cdr f))) (views:folds-at v p))
                (error who "Children are folded; open them or use Shift to include them"))
              (set! places (cons (cons (buffers:anchor b (%start r n)) (buffers:anchor b p)) places))))
          (if (eq? (org-kind n) 'headline) (%children n 'headline) (%child-items n))))
      nodes)
    places))

(define (%open-separated! view children)
  (define (covering? f)
    (let ([a (views:fold-start f)] [z (views:fold-end f)])
      (exists (lambda (pair)
                (and (fx<= (buffers:anchor-position (car pair)) a)
                     (fx< a (buffers:anchor-position (cdr pair)) z)))
              children)))
  (views:replace-folds! view (filter covering? (views:folds view)) '()))

(define (%level who delta subtree?)
  (let* ([v (views:command-view who)] [b (views:buffer v)] [r (%read b)] [doc (buffers:document b)]
         [paths (%paths r v)] [nodes (map (lambda (path c) (%at-start-line r doc path (views:cursor-point c))) paths (views:cursors v))]
         [changes '()] [groups '()] [shifted '()] [boxes '()] [parents '()])
    (cond
      [(and (not subtree?) (for-all not nodes))
       (if (fx< delta 0) (editing:backward-word (commands:prefix-number)) (editing:forward-word (commands:prefix-number)))]
      [else
       (when (memq #f nodes) (error who "Point is not on a heading or an item"))
       (for-each
         (lambda (n)
           (case (org-kind n)
             [(headline) (set! changes (append (%heading-level who r n delta subtree?) changes))]
             [else
              (let* ([path (find (lambda (p) (eq? (%ancestor p 'item) n)) paths)]
                     [parent (%ancestor (cdr (memq n path)) 'item)])
                (when (org-property n 'checkbox)
                  (set! boxes (cons (buffers:anchor b (%start r n)) boxes))
                  (when parent (set! parents (cons (buffers:anchor b (%start r parent)) parents))))
                (let-values ([(edits touched end) (%item-level who b r path n delta subtree?)])
                  (set! shifted (cons (cons n end) shifted))
                  (set! groups (append touched groups))
                  (set! changes (append edits changes))))]))
         (%distinct nodes))
       (let ([numbers (%plan-numbering who v r changes groups shifted)]
             [children (if subtree? '() (%separating-children who v r (%distinct nodes)))])
         (undo:with-edit-group b
           (%apply! who v changes)
           (%apply! who v numbers)
           (unless (null? boxes) (%refresh-level-boxes! who v boxes parents))
           (unless (null? children)
             (for-each (lambda (other) (unless (eq? other v) (%open-separated! other children)))
                       (views:showing b)))))])))

(commands:define-command (promote)
  "Promotes each heading or item one level, leaving its children in place."
  (%level 'org:promote -1 #f))
(commands:define-command (demote)
  "Demotes each heading or item one level, leaving its children in place."
  (%level 'org:demote 1 #f))
(commands:define-command (promote-subtree)
  "Promotes each heading or item together with its children."
  (%level 'org:promote-subtree -1 #t))
(commands:define-command (demote-subtree)
  "Demotes each heading or item together with its children."
  (%level 'org:demote-subtree 1 #t))

(define (%last-text doc end)
  (if (eqv? (document:token doc (fx- end 1)) #\newline) (fx- end 1) end))

(define (%place! view cursor p)
  (if (memq cursor (views:cursors view))
      (views:set-cursor! cursor p #f)
      (views:add-cursor! view p)))

(define (%visible? v p)
  (not (exists (lambda (range) (fx< p (cdr range))) (views:folds-at v p))))

(define (%heading-motion who n target)
  (unless (and (integer? n) (exact? n)) (assertion-violation who "not an exact integer" n))
  (let* ([v (views:command-view who)] [r (%read (views:buffer v))]
         [primary (car (views:cursors v))] [headings '()] [failure #f])
    (let-values ([(lo hi) (views:bounds v)])
      (%headings (%reading-tree r)
        (lambda (h)
          (let ([p (%start r h)])
            (when (and (fx<= lo p hi) (%visible? v p)) (set! headings (cons h headings)))))))
    (editing:move-cursors! who v 0
      (lambda (c doc lo hi)
        (let-values ([(p message) (target r doc headings (views:cursor-point c) lo hi)])
          (when (eq? c primary) (set! failure message))
          (values p #f))))
    (when failure (error who failure))))

(define (%visible-motion who n direction)
  (%heading-motion who n
    (lambda (r doc headings p lo hi)
      (let* ([forward? (>= (* n direction) 0)] [line (document:line doc p)] [past? (if forward? fx> fx<)])
        (let loop ([rest (if forward? (reverse headings) headings)] [left (abs n)])
          (cond
            [(zero? left)
             (let end ([q p])
               (if (or (fx>= q hi) (eqv? (document:token doc q) #\newline)) (values q #f) (end (fx+ q 1))))]
            [(null? rest) (values (if forward? hi lo) #f)]
            [(not (past? (document:line doc (%start r (car rest))) line)) (loop (cdr rest) left)]
            [(= left 1) (values (%start r (car rest)) #f)]
            [else (loop (cdr rest) (- left 1))]))))))

(define (%relative-motion who n choose)
  (%heading-motion who n
    (lambda (r doc headings p lo hi)
      (let ([h (find (lambda (h) (fx<= (%start r h) p)) headings)])
        (if h
            (choose r (%edit-path r doc (%start r h)) h headings)
            (values (indentation:text-start doc (document:line doc p)) "Before first heading"))))))

;; Two children of one parent can have different star counts. Exchanging
;; them would make one a child of the other.
(define (%siblings path h forward?)
  (let* ([parent (cadr (memq h path))]
         [children (%children parent 'headline)])
    (cdr (memq h (if forward? children (reverse children))))))

(define (%same-level? h other) (fx= (org-property h 'level) (org-property other 'level)))

(define (%same-level-motion who n forward?)
  (%relative-motion who n
    (lambda (r path h headings)
      (let loop ([rest (%siblings path h forward?)] [at h] [left n])
        (cond
          [(<= left 0) (values (%start r at) #f)]
          [(or (null? rest) (not (%same-level? h (car rest))))
           (values (%start r at) (if forward? "No following same-level heading" "No previous same-level heading"))]
          [(memq (car rest) headings) (loop (cdr rest) (car rest) (- left 1))]
          [else (loop (cdr rest) at left)])))))

(commands:define-command (next-visible-heading [n (commands:prefix-number)])
  "Moves each cursor to the Nth visible heading ahead, backward for negative N."
  (%visible-motion 'org:next-visible-heading n 1))

(commands:define-command (previous-visible-heading [n (commands:prefix-number)])
  "Moves each cursor to the Nth visible heading behind, forward for negative N."
  (%visible-motion 'org:previous-visible-heading n -1))

(commands:define-command (forward-same-level [n (commands:prefix-number)])
  "Moves each cursor forward N headings at the same level under the same parent."
  (%same-level-motion 'org:forward-same-level n #t))

(commands:define-command (backward-same-level [n (commands:prefix-number)])
  "Moves each cursor backward N headings at the same level under the same parent."
  (%same-level-motion 'org:backward-same-level n #f))

(commands:define-command (up-heading [n (commands:prefix-number)])
  "Moves each cursor up N visible parents, stopping at the top heading."
  (%relative-motion 'org:up-heading n
    (lambda (r path h headings)
      (let loop ([rest (cdr (memq h path))] [at h] [left n])
        (cond
          [(or (null? rest) (<= left 0))
           (values (%start r at) (and (eq? at h) (not (%ancestor rest 'headline)) "Already at top level of the outline"))]
          [(memq (car rest) headings) (loop (cdr rest) (car rest) (- left 1))]
          [else (loop (cdr rest) at left)])))))

(define-record-type (%swap %make-swap %swap?)
  (sealed #t)
  (fields start left-end right-start end))

(define (%swap-changes b swap)
  (let ([a (%swap-start swap)] [e (%swap-left-end swap)] [m (%swap-right-start swap)] [z (%swap-end swap)])
    (list (%replace a e (buffers:piece b m z)) (%replace m z (buffers:piece b a e)))))

;; A blank line separating two items belongs to neither. Moving it
;; against another blank line would end the list.
(define (%separator-shift s)
  (fx- (fx- (%swap-end s) (%swap-right-start s)) (fx- (%swap-left-end s) (%swap-start s))))

(define (%moved swaps p)
  (and p
       (let ([s (find (lambda (s) (fx<= (%swap-start s) p (%swap-end s))) swaps)])
         (cond
           [(not s) p]
           [(fx<= p (%swap-left-end s)) (fx+ p (fx- (%swap-end s) (%swap-left-end s)))]
           [(fx>= p (%swap-right-start s)) (fx- p (fx- (%swap-right-start s) (%swap-start s)))]
           [else (fx+ p (%separator-shift s))]))))

;; A fold straddling a cut would hide unrelated text. One enclosing
;; both siblings keeps its own bounds, even if they meet the cut.
(define (%moved-fold v swaps f)
  (define (keep a z) (lambda () (views:make-fold v a z (views:fold-label f) (views:fold-maker f))))
  (let ([a (views:fold-start f)] [z (views:fold-end f)])
    (let loop ([rest swaps])
      (if (null? rest)
          (keep a z)
          (let* ([s (car rest)] [start (%swap-start s)] [e (%swap-left-end s)] [m (%swap-right-start s)] [end (%swap-end s)])
            (cond
              [(or (fx<= z start) (fx<= end a) (fx<= a start end z)) (loop (cdr rest))]
              [(or (fx<= start a z e) (fx<= m a z end)) (keep (%moved swaps a) (%moved swaps z))]
              [(fx<= e a z m) (let ([shift (%separator-shift s)]) (keep (fx+ a shift) (fx+ z shift)))]
              [else #f]))))))

;; Replacing a range can merge its cursors before their text arrives.
(define (%view-restorer v invoking swaps)
  (let-values ([(lo hi) (views:bounds v)])
    (let* ([folds (views:folds v)] [make-folds (filter values (map (lambda (f) (%moved-fold v swaps f)) folds))]
           [cursors (if (or (eq? v invoking) (and (fx= lo 0) (fx= hi (document:length (buffers:document (views:buffer v))))))
                        (views:cursors v) '())]
           [points (map (lambda (c) (%moved swaps (views:cursor-point c))) cursors)]
           [marks (map (lambda (c) (%moved swaps (views:cursor-mark c))) cursors)])
      (lambda ()
        (views:replace-folds! v folds (map (lambda (make) (make)) make-folds))
        (for-each
          (lambda (c p m) (views:set-cursor! (if (memq c (views:cursors v)) c (views:add-cursor! v p)) p m))
          cursors points marks)
        (unless (null? cursors) (editing:keep-marks! v))))))

(define (%exchange! who v r swaps groups)
  (let* ([b (views:buffer v)] [end (fx- (document:length (buffers:document b)) 1)]
         [changes (apply append (map (lambda (s) (%swap-changes b s)) swaps))]
         [numbers (%plan-numbering who v r changes groups '())]
         [restore (map (lambda (other) (%view-restorer other v swaps)) (views:showing b))])
    (undo:with-edit-group b
      (%apply! who v changes)
      (for-each (lambda (restore!) (restore!)) restore)
      (when (and (null? groups) (exists (lambda (s) (fx= end (%swap-end s))) swaps))
        (buffers:insert! b end "\n"))
      (%apply! who v numbers)
      ;; An exchange already carried each view's folds. A source still
      ;; giving pre-move ranges would erase their labels and makers.
      (eq-hashtable-delete! %pending-refresh b))))

(define (%swap-items! who v r paths down?)
  (define b (views:buffer v))
  (define doc (buffers:document b))
  (define groups '())
  (define (swap item)
    (let* ([path (find (lambda (p) (eq? item (%ancestor p 'item))) paths)]
           [group (%ancestor path 'plain-list)] [items (%children group 'item)]
           [other (%previous (if down? (reverse items) items) item)])
      (unless other (error who "Cannot move past the end of this list"))
      (%check-insertion who v r path item #f)
      (set! groups (cons group groups))
      (let ([first (if down? item other)] [last (if down? other item)])
        (%make-swap (%start r first) (%last-text doc (%end r first)) (%start r last) (%last-text doc (%end r last))))))
  (let ([swaps (map swap (%distinct (map (lambda (p) (%ancestor p 'item)) paths)))])
    (%exchange! who v r swaps groups)))

(define (%swap-sections! who v r paths distance)
  (define doc (buffers:document (views:buffer v)))
  (define down? (positive? distance))
  (define (heading path) (or (%ancestor path 'headline) (error who "Before first heading")))
  (define (sections first middle last)
    (let ([m (%start r middle)])
      (%make-swap (%start r first) (fx- m 1) m (%last-text doc (%end r last)))))
  (define (swap h)
    (let* ([path (find (lambda (path) (eq? h (heading path))) paths)] [others (%siblings path h down?)])
      (let loop ([rest others] [left (abs distance)])
        (when (or (null? rest) (not (%same-level? h (car rest))) (not (%visible? v (%start r (car rest)))))
          (when (eq? path (car paths))
            (let-values ([(lo hi) (views:bounds v)])
              (when (fx<= lo (%start r h) hi) (views:set-point! v (%start r h)))))
          (error who "Cannot move past superior level"))
        (cond
          [(> left 1) (loop (cdr rest) (- left 1))]
          [down? (sections h (car others) (car rest))]
          [else (sections (car rest) h h)]))))
  (unless (%ancestor (car paths) 'headline)
    (views:set-point! v (indentation:text-start doc (document:line doc (views:point v))))
    (error who "Before first heading"))
  (if (zero? distance)
      (editing:move-cursors! who v 0
        (lambda (c doc lo hi) (values (%start r (heading (%edit-path r doc (views:cursor-point c)))) #f)))
      (%exchange! who v r (map swap (%distinct (map heading paths))) '())))

(define (%move who down?)
  (let* ([v (views:command-view who)] [b (views:buffer v)] [r (%read b)] [paths (%paths r v)]
         [items (map (lambda (path) (%ancestor path 'item)) paths)])
    (let-values ([(lo hi) (views:bounds v)])
      (unless (for-all (lambda (c) (fx<= lo (views:cursor-point c) hi)) (views:cursors v))
        (error who "The edit goes outside the view")))
    (cond
      [(for-all values items) (%swap-items! who v r paths down?)]
      [(exists values items) (error who "Cannot move both sections and items")]
      [else (%swap-sections! who v r paths (* (if down? 1 -1) (commands:prefix-number)))])))

(commands:define-command (move-up)
  "Moves each section or item above its previous sibling."
  (%move 'org:move-up #f))
(commands:define-command (move-down)
  "Moves each section or item below its next sibling."
  (%move 'org:move-down #t))

(define (%blank-before? doc start)
  (and (fx> start 1) (eqv? (document:token doc (fx- start 2)) #\newline)))

(define (%blank-after? doc end)
  (and (fx< (fx+ end 1) (document:length doc)) (eqv? (document:token doc (fx+ end 1)) #\newline)))

(define (%entry-after doc end marker gap after)
  (let* ([break? (eqv? (document:token doc (fx- end 1)) #\newline)]
         [before (cond [(fx= end 1) ""] [(not break?) "\n"]
                       [(%blank-before? doc end) ""] [else gap])])
    (values (%replace end end (string-append before marker "\n" after))
            (fx+ (string-length before) (string-length marker)))))

(define (%insert-heading who view r doc h p task? after?)
  (define line (and h (org-part h 'line)))
  (define stars (if h (%part r h 'stars) "*"))
  (define words (%todo-words r))
  (define marker (string-append stars " "
                   (cond [(not task?) ""] [(null? words) (error who "No task words")]
                         [else (string-append (car words) " ")])))
  (define size (string-length marker))
  (define end
    (cond [h (%end r h)]
          [(%ancestor (vector->list (org-children (%reading-tree r))) 'section) => (lambda (s) (%end r s))]
          [else 1]))
  (define gap (if (or (and h (%blank-before? doc (%start r h))) (%blank-before? doc end)) "\n" ""))
  (define (insert a before after)
    (values (%replace a a (string-append before marker after)) (fx+ (string-length before) size)))
  (let-values ([(a z) (editing:lines-bounds (views:buffer view) p #f)])
    (cond
      [(or after? (and h (fx= a (%start r h)) (views:folded? view z)))
       (if (and (not h) (fx< end (fx- (document:length doc) 1)))
           (insert end "" "\n\n")
           (%entry-after doc end marker gap gap))]
      [(and h (fx= p (%start r h))) (insert p "" (string-append "\n" gap))]
      [(and h (fx= a (%start r h)))
       (let* ([title (org-part h 'title)] [start (%start r title)] [end (%end r title)])
         (cond
           [(or (fx< p start) (fx>= p end))
            (insert (%end r line) (string-append "\n" gap)
                    (if (and (fx= (fx+ z 1) (%end r h)) (fx< (%end r h) (fx- (document:length doc) 1))) gap ""))]
           [else
            (let* ([rest (document:text doc p end)] [tags (document:text doc end z)]
                   [prefix (string-append tags "\n" marker)])
              (values (%replace p z (string-append prefix rest))
                      (fx+ (string-length prefix) (if task? 0 (string-length rest)))))]))]
      [(and (fx= p a z) (fx< z (fx- (document:length doc) 1)) (not (string=? gap "")))
       (insert p "\n" "\n")]
      [(fx= p a) (insert p "" "")]
      [else (insert p "\n" "")])))

(define (%insert-item view r doc item p task?)
  (let* ([bullet (org-part item 'bullet)] [start (%start r item)]
         [indent (document:text doc start (%start r bullet))]
         [marker (string-append indent (%bullet r item) (if task? " [ ] " " "))]
         [term (if (org-part item 'tag) " :: " "")]
         [size (string-length marker)]
         [gap (if (or (%blank-before? doc start) (%blank-after? doc (%last-text doc (%end r item)))) "\n" "")]
         [body (%start r (org-part item 'body))])
    (cond
      [(and (fx<= p body) (fx= (document:line doc p) (document:line doc start)))
       (values (%replace start start (string-append marker term "\n" gap)) size)]
      [(let-values ([(a z) (editing:lines-bounds (views:buffer view) p #f)]) (views:folded? view z))
       ;; Two blank lines end a list, so the separator that is there serves
       ;; the item that follows.
       (let* ([end (%end r item)] [separated? (eqv? (document:token doc (%blanks-end doc end)) #\newline)])
         (%entry-after doc end marker gap (if separated? "" gap)))]
      [else
       (let* ([a (indentation:blanks-start doc body p)]
              [before (if (eqv? (document:token doc (fx- a 1)) #\newline) "" (string-append "\n" gap))])
         (values (%replace a (%blanks-end doc p) (string-append before marker term)) (fx+ (string-length before) size)))])))

;; Undo rolls text back on failure, but not its version or the points
;; moved by the failed edit. Check the dependent edits before inserting.
(define (%check-insertion who v r path item task?)
  (let-values ([(lo hi) (views:bounds v)])
    (define (inside! part)
      (when (and part (not (fx<= lo (%start r part) (%end r part) hi)))
        (error who "The edit goes outside the view")))
    (when (or (fx> lo 1) (fx< hi (fx+ (string-length (%reading-text r)) 1)))
      (when item
        (for-each (lambda (child) (when (%ordered? (%bullet r child)) (inside! (org-part child 'bullet))))
                  (%children (%ancestor path 'plain-list) 'item)))
      (when task?
        (for-each
          (lambda (parent)
            (when item (inside! (org-part parent 'checkbox)))
            (%each-cookie r parent inside!))
          (if item (%box-parents (cdr (memq item path))) (%parent-headings (list path))))))))

(define (%insert-entry who task? after?)
  (let* ([v (views:command-view who)] [b (views:buffer v)] [r (%read b)] [doc (buffers:document b)]
         [changes '()] [places '()] [groups '()] [boxes '()] [tasks '()])
    (for-each
      (lambda (cursor path)
        (let* ([p (views:cursor-point cursor)] [item (and (not after?) (%ancestor path 'item))]
               [heading (%ancestor path 'headline)])
          (%check-insertion who v r path item task?)
          (when item (set! groups (cons (%ancestor path 'plain-list) groups)))
          (let-values ([(edit offset) (if item (%insert-item v r doc item p task?)
                                          (%insert-heading who v r doc heading p task? after?))])
            (let ([at (buffers:anchor b (%change-start edit))])
              (set! changes (cons edit changes))
              (when task?
                (if item (set! boxes (cons cursor boxes)) (set! tasks (cons cursor tasks))))
              (set! places (cons (lambda () (%place! v cursor (fx+ (buffers:anchor-position at) offset))) places))))))
      (views:cursors v) (%paths r v))
    (let ([numbers (%plan-numbering who v r changes groups '())])
      (undo:with-edit-group b
        (%apply! who v changes)
        (for-each (lambda (place) (place)) places)
        (%apply! who v numbers)
        (unless (null? boxes)
          (let* ([r (%read b)] [doc (buffers:document b)]
                 [paths (map (lambda (c) (%edit-path r doc (views:cursor-point c))) boxes)])
            (%apply! who v (%box-changes r paths '() '()))))
        (unless (null? tasks)
          (let* ([r (%read b)] [doc (buffers:document b)]
                 [paths (map (lambda (c) (%edit-path r doc (views:cursor-point c))) tasks)])
            (%apply! who v (%task-counts r (%parent-headings paths) (lambda (h) (%part r h 'todo))))))))))

(commands:define-command (insert-heading)
  "Splits the line into a heading of the same level or, in a list, another item."
  (%insert-entry 'org:insert-heading #f #f))
(commands:define-command (insert-heading-respect-content)
  "Inserts a heading after the whole section at each cursor."
  (%insert-entry 'org:insert-heading-respect-content #f #t))
(commands:define-command (insert-todo-heading)
  "Inserts a heading with the first task word or a list item with an unchecked box."
  (%insert-entry 'org:insert-todo-heading #t #f))

(define (%table-at r doc p)
  (let* ([path (%edit-path r doc p)] [row (%ancestor path 'table-row)] [table (%ancestor path 'table)])
    (and row table (eq? (org-property table 'type) 'org)
         (fx= (document:line doc p) (document:line doc (%start r row))) table)))

(define (%align! who v r groups move)
  (define b (views:buffer v))
  (define doc (buffers:document b))
  (define changes '())
  (define places '())
  (define (emit! a z text)
    (let ([end ((%reading-end-of r) z)])
      (set! changes (cons (%replace (if (fx= a z) end ((%reading-start-of r) a)) end text) changes))))
  (let-values ([(tables cursors) (hashtable-entries groups)])
    (vector-for-each
      (lambda (table cs)
        (let ([ps (map (lambda (c) (document:offset doc (views:cursor-point c) (document:unit characters))) cs)])
          (let-values ([(start offsets) (move (%reading-text r) table ps (buffers:with-buffer b (views:tab-width)) emit!)])
            (let ([at (buffers:anchor b ((%reading-start-of r) start))])
              (set! places
                (cons (lambda ()
                        (for-each (lambda (c off) (%place! v c (fx+ (buffers:anchor-position at) off))) cs offsets))
                      places))))))
      tables cursors))
  (undo:with-edit-group b
    (%apply! who v changes)
    (for-each (lambda (f) (f)) places)))

(define (%table-motion who v move in-cell?)
  (define b (views:buffer v))
  (define doc (buffers:document b))
  (define groups (make-eq-hashtable))
  (define r #f)
  (define (target p)
    (let ([a (%blanks-end doc (indentation:text-start doc (document:line doc p)))])
      (and (eqv? (document:token doc a) #\|)
           (or (not in-cell?)
               (and (fx> p a)
                    (not (and (eqv? (document:token doc (fx- p 1)) #\|)
                              (let ([c (document:token doc p)]) (or (not (char? c)) (char=? c #\newline)))))))
           (begin
             (unless r (set! r (%read b)))
             (%table-at r doc p)))))
  (for-each
    (lambda (c)
      (let ([table (target (views:cursor-point c))])
        (eq-hashtable-set! groups table (cons c (eq-hashtable-ref groups table '())))))
    (views:cursors v))
  (cond
    [(not (eq-hashtable-contains? groups #f)) (%align! who v r groups move) #t]
    [(fx> (hashtable-size groups) 1) (error who "Some cursors are outside the table")]
    [else #f]))

(define %cycles (make-weak-eq-hashtable))

;; Only Org's last step opens blocks as well as the outline. The
;; outline cycle's phase belongs to folding and is not its result.
(define (%cycle-buffer v)
  (let* ([b (views:buffer v)] [kept (eq-hashtable-ref %cycles v #f)]
         [last (and kept (eq? (car kept) b) (cdr kept))]
         [level (and (commands:prefix-argument) (commands:prefix-number))])
    (cond
      [level
       (folding:hide-sublevels level)
       (eq-hashtable-set! %cycles v (weak-cons b 'headings))
       (ask:message (format "All headings up to level ~a" level))]
      [(eq? last 'headings)
       (folding:show-all)
       (when (pair? (views:folds v))
         (folding:show-all-blocks)
         (views:replace-folds! v (views:folds v) '()))
       (eq-hashtable-delete! %cycles v)
       (ask:message "Show all")]
      [(or (eq? last 'top) (null? (%children (%reading-tree (%read b)) 'headline)))
       (folding:show-all)
       (folding:hide-body)
       (eq-hashtable-set! %cycles v (weak-cons b 'headings))
       (ask:message "All headings")]
      [else
       (folding:hide-sublevels 1)
       (eq-hashtable-set! %cycles v (weak-cons b 'top))
       (ask:message "Top level headings")])))

(commands:define-command (shifttab)
  "Aligns the table and goes back one cell, or cycles the file outside a table, opening every fold on Show all."
  (let ([v (views:command-view 'org:shifttab)])
    (unless (%table-motion 'org:shifttab v previous-cell #f) (%cycle-buffer v))))

(commands:define-command (return)
  "Aligns the table and moves down a row in a cell, or breaks the line elsewhere."
  (unless (%table-motion 'org:return (views:command-view 'org:return) next-row #t)
    (editing:newline (commands:prefix-number))))

(define (%cycle-heading view)
  (case (folding:subtree-visibility view (views:point view))
    [(empty) (folding:show-subtree) (ask:message "Empty entry")]
    [(hidden) (folding:show-entry) (folding:show-children 1)]
    [(partly) (folding:show-subtree)]
    [else (folding:hide-subtree)]))

(commands:define-command (cycle)
  "Aligns a table and advances one cell. Cycles a heading through folded, children and open. Toggles an item, drawer or block on its first line. Elsewhere indents."
  (let* ([view (views:command-view 'org:cycle)] [b (views:buffer view)] [doc (buffers:document b)]
         [r (%read b)] [p (views:point view)] [line (document:line doc p)]
         [path (%path r doc (indentation:text-start doc line))])
    (define (here? part) (and part (fx= line (document:line doc (%start r part)))))
    (cond
      [(%table-motion 'org:cycle view next-cell #f) (void)]
      [(exists (lambda (n) (and (eq? (org-kind n) 'headline) (here? n))) path) (%cycle-heading view)]
      [(find (lambda (n) (here? (%opener n))) path)
       => (lambda (n)
            ;; A single-line item is not a block to folding, so asking
            ;; it to toggle at that point would hide the parent instead.
            (cond
              [(fx= line (document:line doc (fx- (%end r n) 1))) (ask:message "Empty entry")]
              [else
               (views:set-point! view (%start r (%opener n)))
               (folding:toggle-block)
               (views:set-point! view p)]))]
      [else (editing:indent-for-tab-command #f)])))

(define (%comment? text i end)
  (and (fx< i end) (char=? (string-ref text i) #\#)
       (or (fx= (fx+ i 1) end) (memv (string-ref text (fx+ i 1)) '(#\space #\tab #\return #\newline)))))

(define (%lexer doc)
  (let* ([text (document:text doc)] [end (string-length text)]
         [plain (syntax:lexeme-marks)] [open (syntax:lexeme-marks open-ended)])
    (let-values ([(start-of end-of) (position-mapping doc end)])
      (let loop ([i 0] [first? #t] [acc '()])
        (cond
          [(fx= i end) (list->vector (reverse acc))]
          [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) #t acc)]
          [(memv (string-ref text i) '(#\space #\tab #\return)) (loop (fx+ i 1) first? acc)]
          [else
           (let* ([comment? (and first? (%comment? text i end))]
                  [j (let scan ([j (fx+ i 1)])
                       (if (or (fx= j end) (char=? (string-ref text j) #\newline)
                               (and (not comment?) (char-whitespace? (string-ref text j))))
                           j (scan (fx+ j 1))))])
             (loop j #f
               (cons (syntax:make-lexeme (if comment? (syntax:class comment) (syntax:class atom))
                       (start-of i) (end-of j) 0 (if comment? open plain)) acc)))])))))

(define (%comment-indent b r doc a start)
  (let* ([path (%edit-path r doc a)] [item (%ancestor path 'item)]
         [preceding (and item
                         (if (fx= a (%start r item))
                             (or (%previous (%children (%ancestor path 'plain-list) 'item) item)
                                 (%ancestor (cdr (memq item path)) 'item))
                             item))])
    (if preceding
        (indentation:blanks b 0 (fx+ 1 (indentation:column b (%end r (org-part preceding 'bullet)))))
        (document:text doc a start))))

(define (%comment-lines! who v b doc)
  (define r (%read b))
  (define changes '())
  (define places '())
  (define lines (make-eqv-hashtable))
  (for-each
    (lambda (c)
      (let-values ([(a z) (editing:lines-bounds b (views:cursor-point c) #f)])
        (let* ([start (%blanks-end doc a)] [text (document:text doc start z)]
               [existing? (%comment? text 0 (string-length text))]
               [prefix (and (not existing?) (string-append (%comment-indent b r doc a start) "# "))]
               [at (buffers:anchor b (if existing? (%blanks-end doc (fx+ start 1)) a))])
          (unless (or existing? (hashtable-contains? lines a))
            (hashtable-set! lines a #t)
            (set! changes (cons (if (fx= start z) (%replace a z prefix) (%replace a a (string-append prefix "\n"))) changes)))
          (set! places (cons (lambda () (%place! v c (fx+ (buffers:anchor-position at) (if prefix (string-length prefix) 0)))) places)))))
    (views:cursors v))
  (undo:with-edit-group b
    (%apply! who v changes)
    (for-each (lambda (place) (place)) places)))

(commands:define-command (comment-dwim)
  "Comments the region, moves into a comment or starts a comment on a line of its own."
  (define who 'org:comment-dwim)
  (define (region? c) (and (views:cursor-mark c) (not (fx= (views:cursor-point c) (views:cursor-mark c)))))
  (let* ([v (views:command-view who)] [b (views:buffer v)] [doc (buffers:document b)]
         [prefix (commands:prefix-argument)] [cs (views:cursors v)])
    (let-values ([(lo hi) (views:bounds v)])
      (for-each
        (lambda (c)
          (let* ([p (views:cursor-point c)]
                 [last (if (and (integer? prefix) (> prefix 1) (not (region? c)))
                           (document:line-start doc (min (document:line doc (fx- (document:length doc) 1))
                                                         (+ (document:line doc p) prefix -1)))
                           p)])
            (let*-values ([(a z) (editing:lines-bounds b p (views:cursor-mark c))]
                          [(from end) (editing:lines-bounds b last #f)])
              (unless (and (fx<= lo a z hi) (fx<= end hi)) (error who "The line goes outside the view")))))
        cs))
    (cond
      [(for-all region? cs) (comment:dwim prefix)]
      [(exists region? cs) (error who "Only some cursors have regions")]
      [prefix (comment:dwim prefix)]
      [else (%comment-lines! who v b doc)])))

(define %pending-refresh (make-eq-hashtable))

(define (%refresh-folds! b)
  (when (eq-hashtable-contains? %pending-refresh b)
    (eq-hashtable-delete! %pending-refresh b)
    (when (and (buffers:live? b) (%org? b)) (folding:refresh! b))))

;; An undo or a move can pass through text that has no such block.
;; Wait for the command to finish, or the next task for a raw edit.
(define (%edited b edit)
  (when (and (buffers:edit-moves? edit) (not (eq-hashtable-contains? %pending-refresh b))
             (exists (lambda (v) (pair? (views:folds v))) (views:showing b)))
    (eq-hashtable-set! %pending-refresh b #t)
    (spawn-task (lambda (restore) (%refresh-folds! b)))))

(define (%mode-settings)
  (hooks:add-local! buffers:after-edit %edited)
  (hooks:add-local! commands:after-command (lambda (command) (%refresh-folds! (buffers:current))))
  (options:set-local! files:require-final-newline (options:setting files:require-final-newline)))

(hooks:add! mode-hook %mode-settings)
(tables:set! syntax:lexers mode %lexer)
(keys:remap! keymap comment:dwim comment-dwim)
(tables:set! commands:region-commands comment-dwim #t)
(keys:bind! keymap "C-c C-t" todo)
(keys:bind! keymap "C-c C-c" toggle-checkbox)
(keys:bind! checkbox-keymap "<mouse-1>" toggle-checkbox-at-mouse)
(tables:set! commands:command-modes toggle-checkbox-at-mouse '())
(keys:bind! keymap "M-<left>" promote)
(keys:bind! keymap "M-<right>" demote)
(keys:bind! keymap "M-S-<left>" promote-subtree)
(keys:bind! keymap "M-S-<right>" demote-subtree)
(keys:bind! keymap "M-<up>" move-up)
(keys:bind! keymap "M-<down>" move-down)
(keys:bind! keymap "M-RET" insert-heading)
(keys:bind! keymap "C-RET" insert-heading-respect-content)
(keys:bind! keymap "M-S-RET" insert-todo-heading)
(keys:bind! keymap "TAB" cycle)
(keys:bind! keymap "S-TAB" shifttab)
(keys:bind! keymap "RET" return)
(keys:bind! keymap "C-c C-n" next-visible-heading)
(keys:bind! keymap "C-c C-p" previous-visible-heading)
(keys:bind! keymap "C-c C-f" forward-same-level)
(keys:bind! keymap "C-c C-b" backward-same-level)
(keys:bind! keymap "C-c C-u" up-heading)
(keys:bind! keymap "C-c C-o" open-at-point)
(keys:bind! link-keymap "<mouse-1>" open-at-point)

(tables:set! syntax-highlighting:highlighters mode
  (syntax-highlighting:make-highlighter %highlighter (list syntax-highlighting:faces links checkboxes syntax-highlighting:embedded)
    (lambda (buffer language data) (cons (todo-keywords) %faces))))
(tables:set! web:stylesheets 'org "org/org.css")

(hooks:add! outline:sources %outline)
(hooks:add! folding:block-sources %blocks)
