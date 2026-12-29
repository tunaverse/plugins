#!tuna
(plugin (mail view))
(import (buffers) (document) (views) (modes) (layout) (files) (ui) (commands) (keys) (hooks) (options) (tables) (web) (haml) (ask)
        (rich-text) (browse-url) (mail store) (mail list) (mail refresher) (mail cleanup) (mail holding)
        (mail html) (mail design) (mail original) (rich-text picture) (mail address) (mail parts))

(define %self (current-owner))

(define %forms '(readable original plain))

(options:define-option form 'readable (lambda (v) (and (memq v %forms) #t))
  "The form a message of several is shown in first: readable, its HTML as formatted text, original, its HTML as its sender designed it, or plain, its plain text.")

(options:define-option load-pictures? #f boolean?
  "Whether the pictures a message shows from the network are loaded without asking, which tells its sender that it is read, when and from where.")

(tables:define-table keymap "Keys in threads.")

(hooks:define-hook mode-hook "Called in each thread's buffer when its mode is set.")

(modes:define-major-mode mode (parent ui:section-mode) (lighter "Mail") (keymap keymap) (hook mode-hook) (plugin-only #t))

(tables:define-table raw-keymap "Keys in messages shown as they were sent.")

(hooks:define-hook raw-mode-hook "Called in each buffer of a message shown as it was sent when its mode is set.")

(modes:define-major-mode raw-mode (parent modes:special) (lighter "Mail") (keymap raw-keymap) (hook raw-mode-hook)
  (plugin-only #t))

(define %step-messages 100)
(define %step-characters 2000000)
(define %step-nodes 20000)
(define %most-characters 1000000)
(define %most-nodes 20000)
(define %most-buttons 200)
(define %most-people 20)
(define %deepest-message 8)
(define %largest-file 100000000)
(define %most-pictures 50)
(define %most-pictures-read 200)
(define %largest-picture 10000000)
(define %largest-published 100000000)

(define-record-type (%published %make-published %published?)
  (sealed #t)
  (fields message-id part-id path size width height))

(define-record-type (%pictures %make-pictures %pictures?)
  (sealed #t)
  (fields network-loaded? (mutable network-blocked) (mutable unread-until-open?) (mutable past-limit) (mutable drawn)))

(define-record-type (%entry %make-entry %entry?)
  (sealed #t)
  (fields message sender (mutable tags) forms form open? body files nodes characters pictures designs))

;; The text of the pages shown as their senders designed them is right from
;; the narrowest width to the widest.
(define-record-type (%designs %make-designs %designs?)
  (sealed #t)
  (fields (mutable names) (mutable narrowest) (mutable widest)))

(define-record-type (%thread %make-thread %thread?)
  (sealed #t)
  (fields id subject (mutable list) found (mutable ids) (mutable entries) (mutable older) (mutable more?) forms loaded opened
          marking (mutable published) (mutable tabs) (mutable pictures-to-read) (mutable refresher)
          (mutable width))
  (protocol
    (lambda (new)
      (lambda (id subject list found)
        (define (table) (make-hashtable string-hash string=?))
        (new id subject list found '() '() 0 #f (table) (table) (table) (table) '() '() 0 #f %width)))))

;; The width in pixels a page last told of one of these pages, by which a
;; thread not yet drawn is read.
(define %width 700)

(define %designs-made 0)

(define (%design-name!)
  (set! %designs-made (fx+ %designs-made 1))
  (format "mail~a" %designs-made))

;; A node's attributes hold only plain data, so a buffer's messages are
;; kept here, without their text, and a section holds its message's id. An
;; ephemeron table, since a thread's refresher holds its buffer.
(define %threads (make-ephemeron-eq-hashtable))

(define (%thread-of who b)
  (or (and (buffers:buffer? b) (eq-hashtable-ref %threads b #f)) (assertion-violation who "not a thread" b)))

(define (thread-id buffer) (%thread-id (%thread-of 'mail/view:thread-id buffer)))

(define (list-buffer buffer) (%thread-list (%thread-of 'mail/view:list-buffer buffer)))

(define (%open-buffer id)
  (find (lambda (b) (let ([t (eq-hashtable-ref %threads b #f)]) (and t (string=? (%thread-id t) id)))) (buffers:all)))

(define (%open-threads) (filter values (map (lambda (b) (eq-hashtable-ref %threads b #f)) (buffers:all))))

(define (%entry-id e) (mail/store:message-id (%entry-message e)))

(define (%entry-of t id) (find (lambda (e) (string=? (%entry-id e) id)) (%thread-entries t)))

(define (%unread? e) (and (member "unread" (%entry-tags e)) #t))

(define (%text-or default text) (if (string=? text "") default text))

(define (%check-message who v) (unless (mail/store:message? v) (assertion-violation who "not a message" v)))

(define (%shown who message)
  (%check-message who message)
  (let* ([id (mail/store:message-id message)] [t (find (lambda (t) (%entry-of t id)) (%open-threads))])
    (unless t (assertion-violation who "not a message on screen" message))
    (values t (%entry-of t id))))

(define (%message-gone) (error 'mail "This message is no longer here"))

;;; A message's text

(define (%forms-of parts)
  (define (both? part)
    (let ([children (mail/store:part-children part)])
      (or (and (mail/parts:alternative? part)
               (let ([html (mail/parts:last-holding children "text/html")] [text (mail/parts:last-holding children "text/plain")])
                 (and html text (not (eq? html text)))))
          (exists both? children))))
  (cond
    [(exists both? parts) %forms]
    [(exists (lambda (part) (mail/parts:holds? part "text/html")) parts) '(readable original)]
    [else '(plain)]))

(define (%sum count items) (fold-left (lambda (n item) (fx+ n (count item))) 0 items))

(define (%text-in d)
  (cond
    [(string? d) (string-length d)]
    [(vector? d) 1]
    [else (%sum %text-in (cddr d))]))

(define (%line-breaks s) (length (filter (lambda (c) (char=? c #\newline)) (string->list s))))

(define (%kind? d . kinds) (and (pair? d) (memq (car d) kinds) #t))

(define (%lines-in d)
  (cond
    [(string? d) (%line-breaks d)]
    [(vector? d) (if (eq? (vector-ref d 0) 'rich-text:rule) 1 0)]
    [(%kind? d 'rich-text:table) (length (cddr d))]
    [else (%sum %lines-in (cddr d))]))

(define (%keyed blocks)
  (define (with-key attributes key) (cons (cons 'key key) (remp (lambda (a) (eq? (car a) 'key)) attributes)))
  (map (lambda (d key)
         (if (pair? d)
             (cons* (car d) (with-key (cadr d) key) (cddr d))
             (vector (vector-ref d 0) (with-key (vector-ref d 1) key))))
       blocks (iota (length blocks))))

(define (%cut-string s lines)
  (let loop ([i 0] [n 0])
    (if (fx= n lines)
        (values (substring s 0 i) (substring s i (string-length s)))
        (loop (fx+ i 1) (if (char=? (string-ref s i) #\newline) (fx+ n 1) n)))))

;; The items up to the end of their Nth line, and the rest. Half a list
;; item would draw a marker of its own, and half a table lose its columns,
;; so one that holds the end goes whole to the rest, or with TO-FIRST? to
;; the first part.
(define (%cut items n to-first?)
  (let loop ([items items] [n n] [first '()])
    (if (or (null? items) (fx= n 0))
        (values (reverse first) items)
        (let* ([d (car items)] [lines (%lines-in d)])
          (define (split-at start end) (values (reverse (cons start first)) (cons end (cdr items))))
          (define (split-before) (values (reverse first) items))
          (define (split-after) (values (reverse (cons d first)) (cdr items)))
          (cond
            [(fx<= lines n) (loop (cdr items) (fx- n lines) (cons d first))]
            [(string? d) (let-values ([(start end) (%cut-string d n)]) (split-at start end))]
            [(%kind? d 'rich-text:table 'rich-text:item) (if to-first? (split-after) (split-before))]
            [else
             (let-values ([(start end) (%cut (cddr d) n to-first?)])
               (cond
                 [(null? start) (split-before)]
                 [(null? end) (split-after)]
                 [else (split-at (cons* (car d) (cadr d) start) (cons* (car d) (cadr d) end))]))])))))

(define %quoted-lines-shown 3)

(define (%folded-quotation d number)
  (if (fx<= (%lines-in d) (fx+ (fx* 2 %quoted-lines-shown) 1))
      d
      (let*-values ([(first rest) (%cut (cddr d) %quoted-lines-shown #f)]
                    [(middle last) (%cut rest (fx- (%sum %lines-in rest) %quoted-lines-shown) #t)]
                    [(hidden) (%sum %lines-in middle)])
        (if (fx<= hidden 1)
            d
            (cons* (car d) (cadr d)
              (append (%keyed first)
                      (list (apply ui:section (list '(type . citation) (cons 'value number) '(hidden . #t))
                              (format "~a more quoted lines" hidden) (%keyed middle)))
                      (%keyed last)))))))

(define (%offer-line text verb what . attributes) (%offer (cons (cons 'what what) attributes) text (%verb '() verb) "\n"))

(define (%note-line text) (%note '() text "\n"))

(define (%file-title part)
  (let ([name (clean-text (or (mail/store:part-file-name part) ""))])
    (if (string=? name "") (clean-text (mail/store:part-type part)) name)))

(define (%with-size text part)
  (let ([size (mail/store:part-size part)]) (if size (string-append text "  " (mail/parts:size-text size)) text)))

(define (%file-button message-id part)
  (%file (list (cons 'message message-id) (cons 'part (mail/store:part-id part))) (%with-size (%file-title part) part)))

(define (%file-line message-id files)
  (let* ([more (fxmax 0 (fx- (length files) %most-buttons))] [shown (list-head files (fx- (length files) more))])
    (apply %files '((key . files))
      (append (apply append (map (lambda (part) (list (%file-button message-id part) " ")) shown))
              (list (if (fx> more 0) (format "and ~:d more; w saves all\n" more) "\n"))))))

(define (%name-and-address person)
  (let-values ([(name address) (name-and-address person)]) (values (clean-text name) (clean-text address))))

;; In order, which map does not promise: what one part of a message spends
;; of its limits is not left for the next.
(define (%gather proc items)
  (let loop ([items items] [found '()])
    (if (null? items) (apply append (reverse found)) (loop (cdr items) (cons (proc (car items)) found)))))

(define (%joined items)
  (if (null? items) "" (fold-left (lambda (s item) (string-append s ", " item)) (car items) (cdr items))))

(define (%people-text people)
  (let* ([more (fxmax 0 (fx- (length people) %most-people))]
         [named (%joined (map clean-text (list-head people (fx- (length people) more))))])
    (if (fx> more 0) (string-append named (format " and ~:d more" more)) named)))

(define (%prefix-ci? prefix s)
  (let ([n (string-length prefix)]) (and (fx<= n (string-length s)) (string-ci=? prefix (substring s 0 n)))))

(define (%without-reply-marks subject)
  (let loop ([s (clean-text subject)])
    (if (%prefix-ci? "re:" s) (loop (clean-text (substring s 3 (string-length s)))) s)))

(define (%address person) (let-values ([(name address) (%name-and-address person)]) address))

;; A message inside a message has no THREAD-SUBJECT, since its own subject
;; and date stand nowhere else.
(define (%header-lines header thread-subject)
  (let* ([line (lambda (label text) (if (string=? text "") '() (list (string-append label " " text "\n"))))]
         [people (lambda (name) (split-people (or (header name) "")))]
         [sender (%address (or (header "From") ""))] [replies (map %address (people "Reply-To"))]
         [subject (clean-text (or (header "Subject") ""))]
         [same? (and thread-subject (string=? (%without-reply-marks subject) (%without-reply-marks thread-subject)))])
    (append
      (line "to" (%people-text (people "To")))
      (line "cc" (%people-text (people "Cc")))
      (if same? '() (line "subject" subject))
      (if thread-subject '() (line "date" (clean-text (or (header "Date") ""))))
      (if (for-all (lambda (address) (string-ci=? address sender)) replies)
          '()
          (line "Replies go to" (%people-text replies))))))

(define (%headers-node header thread-subject)
  (let ([lines (%header-lines header thread-subject)])
    (if (null? lines) '() (list (apply %headers '() lines)))))

(define (%sender-nodes sender unread?)
  (let ([name (car sender)] [address (cdr sender)] [from (lambda (text) (%from (list (cons 'unread unread?)) text))])
    (if (string=? name "")
        (list (from (%text-or "no sender" address)))
        (list (from name) (%address-text (list (cons 'address address)) "  " address)))))

(define (%sender-of from) (let-values ([(name address) (%name-and-address (or from ""))]) (cons name address)))

(define (%part-header part)
  (lambda (name)
    (let ([p (find (lambda (p) (string-ci=? (car p) name)) (mail/store:part-headers part))]) (and p (cdr p)))))

(define (%without-brackets id)
  (let ([n (string-length id)])
    (if (and (fx> n 1) (char=? (string-ref id 0) #\<) (char=? (string-ref id (fx- n 1)) #\>)) (substring id 1 (fx- n 1)) id)))

;; A message inside the message names its own parts, whose ids can be the
;; same as others'. A page can name thousands, so they are looked up in a
;; table.
(define (%parts-by-content-id parts)
  (let ([found (make-hashtable string-hash string=?)])
    (let walk ([parts parts])
      (for-each
        (lambda (part)
          (let ([id (mail/store:part-content-id part)])
            (when id (hashtable-update! found (%without-brackets id) (lambda (earlier) (or earlier part)) #f))
            (unless (mail/parts:enclosed-message? part) (walk (mail/store:part-children part)))))
        parts))
    found))

(define %widest 10000)

;; The room is kept before the picture arrives, so a side the message does
;; not give is worked out from the picture's own proportions.
(define (%room p width height)
  (let ([own-width (%published-width p)] [own-height (%published-height p)])
    (if (not (or own-width (and width height)))
        (values width height)
        (let* ([wide (cond [width width] [height (/ (* height own-width) own-height)] [else own-width])]
               [high (or (and width height) (/ (* wide own-height) own-width))] [shrink (min 1 (/ %widest (max wide high)))])
          (values (max 1 (round (* wide shrink))) (max 1 (round (* high shrink))))))))

(define (%drawn-picture p alt width height)
  (let-values ([(width height) (%room p width height)])
    (vector 'rich-text:image
      (cons* (cons 'alt alt) (cons 'part (%published-part-id p)) (cons 'src (%published-path p))
        (append (if width (list (cons 'width width)) '()) (if height (list (cons 'height height)) '()))))))

(define-record-type (%holder %make-holder %holder?)
  (sealed #t)
  (fields depth by-content-id))

;; HTML refused once it is read spends the message's limits too, or a
;; message of many such parts would take the time each of them takes.
;; READ-PICTURE, given a part, returns it published or #f, and is #f while
;; the message is folded.
(define (%message-body message form thread-subject pictures read-picture width designs)
  (let ([nodes %most-nodes] [characters %most-characters] [quotations 0] [all-files '()] [in-place (make-eqv-hashtable)]
        [id (mail/store:message-id message)] [spending (make-design-spending)] [refused? #f])
    (define (picture part)
      (let ([p (read-picture part)] [drawn (%pictures-drawn pictures)])
        (when (and p (not (memq p drawn))) (%pictures-drawn-set! pictures (cons p drawn)))
        p))
    (define (not-in-place files) (remp (lambda (part) (hashtable-contains? in-place (mail/store:part-id part))) files))
    (define (picture-in-place attributes named)
      (let* ([given (lambda (name) (let ([a (assq name attributes)]) (and a (cdr a))))]
             [part (hashtable-ref named (given 'src) #f)] [alt (%text-or (%file-title part) (given 'alt))]
             [described (lambda (alt) (vector 'rich-text:image (list (cons 'alt alt) (cons 'part (mail/store:part-id part)))))])
        (cond
          [(not read-picture)
           (%pictures-unread-until-open?-set! pictures #t)
           (described alt)]
          [(picture part)
           => (lambda (p)
                (hashtable-set! in-place (mail/store:part-id part) #t)
                (%drawn-picture p alt (given 'width) (given 'height)))]
          [else (described (%with-size alt part))])))
    (define (with-pictures blocks named)
      (%gather
        (lambda (d)
          (list
            (cond
              [(string? d) d]
              [(pair? d) (cons* (car d) (cadr d) (with-pictures (cddr d) named))]
              [(let ([src (assq 'src (vector-ref d 1))]) (and src (fixnum? (cdr src)))) (picture-in-place (vector-ref d 1) named)]
              [else d])))
        blocks))
    (define (picture-above-files part)
      (cond
        [(not (mail/parts:image? part)) '()]
        [(not read-picture) (%pictures-unread-until-open?-set! pictures #t) '()]
        [(picture part)
         => (lambda (p)
              (list (%attached-picture (list (cons 'key (cons 'picture (mail/store:part-id part))))
                      (%drawn-picture p (%file-title part) #f #f) "\n")))]
        [else '()]))
    (define (quotation d)
      (if (and (%kind? d 'rich-text:quote) (assq 'cited (cadr d)))
          (begin (set! quotations (fx+ quotations 1)) (%folded-quotation d quotations))
          d))
    (define (spent! text blocks)
      (set! characters (fx- characters (string-length text)))
      (set! nodes (fx- nodes (node-count blocks)))
      (%gather (lambda (d) (list (quotation d))) blocks))
    ;; A picture sent in the message is read only once the text has been
    ;; converted, which can be refused, and until then its part's number
    ;; stands for its address.
    (define (readable-blocks part text by-content-id)
      (guard (c [(too-much-condition? c)
                 (unless (fx> (string-length text) longest-html) (spent! text '()))
                 (let ([size (mail/parts:size-text (mail/store:part-size part))])
                   (list (%offer-line (format "The HTML is ~a, ~a to show. " size (condition-message c)) "Save it" 'part
                           (cons 'message id) (cons 'part (mail/store:part-id part)))))])
        (let* ([blocked 0] [named (make-eqv-hashtable)]
               [source (lambda (address)
                         (cond
                           [(content-id address)
                            => (lambda (id)
                                 (let* ([part (hashtable-ref by-content-id id #f)] [number (and part (mail/store:part-id part))])
                                   (when part (hashtable-set! named number part))
                                   number))]
                           [(picture-address address)
                            => (lambda (address)
                                 (or (and (%pictures-network-loaded? pictures) address) (begin (set! blocked (fx+ blocked 1)) #f)))]
                           [else #f]))]
               [blocks (html->blocks text source link-address nodes)])
          (%pictures-network-blocked-set! pictures (fx+ (%pictures-network-blocked pictures) blocked))
          (spent! text (with-pictures blocks named)))))
    (define (sent-path part)
      (cond
        [(not read-picture) (%pictures-unread-until-open?-set! pictures #t) #f]
        [(picture part) => (lambda (p) (hashtable-set! in-place (mail/store:part-id part) #t) (%published-path p))]
        [else #f]))
    ;; HTML that neither form can show is told of once, by the readable
    ;; one. After a page past a limit the message's others are readable
    ;; too: each would else be read as far as its limit.
    (define (design-blocks part text by-content-id)
      (guard (c [(too-much-condition? c)
                 (set! refused? #t)
                 (let ([blocks (readable-blocks part text by-content-id)])
                   (if (or (null? blocks) (offer? (car blocks)))
                       blocks
                       (cons (%note-line (format "The sender's design is ~a to show, so this is its formatted text" (condition-message c))) blocks)))])
        (let* ([blocked (make-hashtable string-hash string=?)] [name (%design-name!)]
               [source (lambda (address)
                         (cond
                           [(content-id address)
                            => (lambda (id) (let ([part (hashtable-ref by-content-id id #f)]) (and part (sent-path part))))]
                           [(picture-address address)
                            => (lambda (address)
                                 (or (and (%pictures-network-loaded? pictures) address) (begin (hashtable-set! blocked address #t) #f)))]
                           [else #f]))]
               [page (html->design text name width source link-address nodes spending)])
          (cond
            [(not page) (readable-blocks part text by-content-id)]
            [else
             (%pictures-network-blocked-set! pictures (fx+ (%pictures-network-blocked pictures) (hashtable-size blocked)))
             (%designs-names-set! designs (cons name (%designs-names designs)))
             (%designs-narrowest-set! designs (max (%designs-narrowest designs) (cdr (assq 'narrowest (cadr page)))))
             (%designs-widest-set! designs (min (%designs-widest designs) (cdr (assq 'widest (cadr page)))))
             (spent! text (list page))]))))
    (define (html-blocks part text by-content-id)
      ((if (and (eq? form 'original) (not refused?)) design-blocks readable-blocks) part text by-content-id))
    (define (plain-blocks part text)
      (let* ([shown (if (fx> (string-length text) characters) (substring text 0 characters) text)]
             [rest (- (mail/store:part-size part) (bytevector-length (string->utf8 shown)))]
             [cut? (not (eq? shown text))] [blocks (spent! shown (text->blocks shown link-address nodes))])
        (if cut?
            (append blocks
                    (list (%offer-line (format "The rest is ~a. " (mail/parts:size-text rest)) "Save it" 'part
                            (cons 'message id) (cons 'part (mail/store:part-id part)))))
            blocks)))
    (define (offer? block) (%kind? block %offer-kind))
    ;; A page of pictures alone shows nothing, so the plain text that came
    ;; with it stands in for it, as for one too large. The page may hide
    ;; more than pictures, so it is a file too.
    (define (text-blocks part holder instead file!)
      (let ([text (or (mail/store:part-text part) "")])
        (cond
          [(or (fx<= nodes 0) (fx<= characters 0)) (file! part) '()]
          [(mail/parts:of-type? part "text/html")
           (let ([blocks (html-blocks part text (%holder-by-content-id holder))])
             (when (null? blocks) (file! part))
             (if (or (null? blocks) (offer? (car blocks))) (append blocks (instead)) blocks))]
          [else (plain-blocks part text)])))
    (define (files-in part file!)
      (if (null? (mail/store:part-children part))
          (unless (mail/parts:multipart? part) (file! part))
          (for-each (lambda (child) (files-in child file!)) (mail/store:part-children part))))
    (define (files-but-text part file!)
      (files-in part (lambda (part) (unless (mail/parts:text? part) (file! part)))))
    ;; A page can be of several HTML parts, and one plain text stands in
    ;; for them all.
    (define (once thunk)
      (let ([done? #f]) (lambda () (if done? '() (begin (set! done? #t) (thunk))))))
    (define (alternative-blocks part holder file! instead)
      (let* ([children (mail/store:part-children part)] [html (mail/parts:last-holding children "text/html")]
             [plain (mail/parts:last-holding children "text/plain")]
             [chosen (if (eq? form 'plain) (or plain html) (or html plain))]
             [other (let ([other (if (eq? chosen html) plain html)]) (and (not (eq? other chosen)) other))]
             [text! (lambda (part) (when (mail/parts:text? part) (file! part)))]
             [instead (if (and other (eq? chosen html))
                          (once (lambda () (part-blocks other holder text! (lambda () '()))))
                          instead)])
        (%gather
          (lambda (child)
            (cond
              [(eq? child chosen) (part-blocks child holder file! instead)]
              [(eq? child other) (files-but-text child file!) '()]
              [else (files-in child file!) '()]))
          children)))
    (define (part-blocks part holder file! instead)
      (cond
        [(mail/parts:alternative? part) (alternative-blocks part holder file! instead)]
        [(and (mail/parts:enclosed-message? part) (fx< (%holder-depth holder) %deepest-message)) (list (enclosed-section part holder))]
        [(or (mail/parts:multipart? part) (mail/parts:enclosed-message? part))
         (%gather (lambda (child) (part-blocks child holder file! instead)) (mail/store:part-children part))]
        [(mail/parts:text? part) (text-blocks part holder instead file!)]
        [else (file! part) '()]))
    (define (body-of parts depth)
      (let* ([files '()] [holder (%make-holder depth (%parts-by-content-id parts))]
             [file! (lambda (part) (set! files (cons part files)) (set! all-files (cons part all-files)))]
             [blocks (%gather (lambda (part) (part-blocks part holder file! (lambda () '()))) parts)]
             [files (reverse (not-in-place files))])
        (append (%keyed (if (null? blocks) (list (%note-line "This message shows no text. V shows it as it was sent")) blocks))
                (%gather picture-above-files files)
                (if (null? files) '() (list (%file-line id files))))))
    (define (enclosed-section part holder)
      (let ([header (%part-header part)])
        (apply %message-section (list '(type . enclosed) (cons 'value (mail/store:part-id part))) (%sender-nodes (%sender-of (header "From")) #f)
          (append (%headers-node header #f)
                  (list (apply %body '() (body-of (mail/store:part-children part) (fx+ (%holder-depth holder) 1))))))))
    (let* ([blocks (if (mail/store:message-too-large? message)
                       (list (%offer-line "Too large to show. " "Save it" 'message (cons 'message id)))
                       (body-of (mail/store:message-parts message) 0))]
           [offer (lambda (count where what)
                    (if (fx= count 0)
                        '()
                        (list (%offer-line (format "~:d picture~a ~a not loaded. " count (if (fx= count 1) "" "s") where)
                                "Load" what (cons 'key what) (cons 'message id)))))]
           [body (append (%headers-node (lambda (name) (mail/store:message-header message name)) thread-subject)
                         (list (apply %body '()
                                 (append (offer (%pictures-network-blocked pictures) "on the network" 'network-pictures)
                                         (offer (%pictures-past-limit pictures) "sent in this message" 'sent-pictures)
                                         blocks))))])
      (values body (reverse all-files)))))

;;; Publishing

(define (%published-type part)
  (let* ([type (mail/store:part-type part)] [slashes (length (filter (lambda (c) (char=? c #\/)) (string->list type)))])
    (if (and (fx= slashes 1)
             (not (char=? #\/ (string-ref type 0)))
             (not (char=? #\/ (string-ref type (fx- (string-length type) 1))))
             (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\/ #\+ #\- #\. #\_))))
                      (string->list type)))
        type
        "application/octet-stream")))

(define (%publish id part bytes type width height)
  (%make-published id (mail/store:part-id part) (web:publish! bytes type (mail/parts:file-name part)) (bytevector-length bytes) width height))

(define (%published-among published id part)
  (find (lambda (p) (and (eqv? (%published-part-id p) (mail/store:part-id part)) (string=? (%published-message-id p) id))) published))

(define (%withdraw! published) (for-each (lambda (p) (web:withdraw! (%published-path p))) published))

(define (%published-points p) (* (%published-width p) (%published-height p)))

(define (%room-for? t size)
  (and (> size 0)
       (<= size %largest-picture)
       (<= (+ size (%sum %published-size (%thread-published t))) %largest-published)))

(define (%points-fit? t points) (picture-points-fit? points (%sum %published-points (%thread-published t))))

;; A picture that cannot be read shows its description, and the rest of
;; its message is still to be read. A page can name any file sent with
;; it, and one that is no picture would show as a broken one and lose its
;; button. One whose size its bytes do not tell, such as an SVG, which can
;; hold other pictures, could be of any size.
(define (%read-picture! t message part)
  (let ([bytes (guard (c [(mail/store:failed-condition? c) #f]) (mail/store:part-bytes message part))])
    (and bytes
         (%room-for? t (bytevector-length bytes))
         (let-values ([(type width height) (picture-facts bytes)])
           (and width
                (%points-fit? t (* width height))
                (let ([p (%publish (mail/store:message-id message) part bytes type width height)])
                  (%thread-published-set! t (cons p (%thread-published t)))
                  p))))))

;; A page can name one part thousands of times, and each reading is a run
;; of notmuch, so a refusal is remembered as well as a picture, and what
;; is read counts towards the limit whether it is drawn or not.
(define (%picture-reader t message pictures)
  (let ([answers (make-eqv-hashtable)] [count 0])
    (define (counted p) (set! count (fx+ count 1)) p)
    (define (answer part)
      (cond
        [(fx>= count %most-pictures) #f]
        [(%published-among (%thread-published t) (mail/store:message-id message) part) => counted]
        [(let ([size (mail/store:part-size part)]) (and size (not (%room-for? t size)))) #f]
        [(fx= 0 (%thread-pictures-to-read t)) (%pictures-past-limit-set! pictures (fx+ (%pictures-past-limit pictures) 1)) #f]
        [else
         (%thread-pictures-to-read-set! t (fx- (%thread-pictures-to-read t) 1))
         (counted (%read-picture! t message part))]))
    (lambda (part)
      (let ([number (mail/store:part-id part)])
        (unless (hashtable-contains? answers number) (hashtable-set! answers number (answer part)))
        (hashtable-ref answers number #f)))))

(define (%withdraw-undrawn! t)
  (let ([drawn (%gather (lambda (e) (%pictures-drawn (%entry-pictures e))) (%thread-entries t))])
    (let-values ([(kept undrawn) (partition (lambda (p) (memq p drawn)) (%thread-published t))])
      (%thread-published-set! t kept)
      (%withdraw! undrawn))))

(define (%close! t)
  (%thread-entries-set! t '())
  (%withdraw-undrawn! t)
  (%withdraw! (%thread-tabs t))
  (%thread-tabs-set! t '()))

;;; Reading a thread

(define (%wanted-form t id forms)
  (let ([form (or (hashtable-ref (%thread-forms t) id #f) (form))]) (if (memq form forms) form (car forms))))

(define (%loads-pictures? t id) (or (load-pictures?) (hashtable-contains? (%thread-loaded t) id)))

(define (%make-shown t message open?)
  (let* ([forms (%forms-of (mail/store:message-parts message))] [id (mail/store:message-id message)] [form (%wanted-form t id forms)]
         [pictures (%make-pictures (%loads-pictures? t id) 0 #f 0 '())]
         [read-picture (and (or open? (hashtable-contains? (%thread-opened t) id)) (%picture-reader t message pictures))]
         [designs (%make-designs '() 0 +inf.0)])
    (let-values ([(body files) (%message-body message form (%thread-subject t) pictures read-picture (%thread-width t) designs)])
      ;; Only a message opened once more reads the rest, or each refresh
      ;; would read as many again.
      (when (fx> (%pictures-past-limit pictures) 0) (hashtable-delete! (%thread-opened t) id))
      (%make-entry (mail/store:without-text message) (%sender-of (mail/store:message-header message "From"))
        (mail/store:message-tags message) forms form open? body files (node-count body) (%sum %text-in body) pictures designs))))

(define (%starts-open? t message newest-id)
  (let ([id (mail/store:message-id message)])
    (and (or (equal? id newest-id) (member "unread" (mail/store:message-tags message)) (member id (%thread-found t))) #t)))

(define (%pictures-unread? pictures) (or (%pictures-unread-until-open? pictures) (fx> (%pictures-past-limit pictures) 0)))

(define (%current? t e)
  (let ([id (%entry-id e)] [pictures (%entry-pictures e)])
    (and (eq? (%entry-form e) (%wanted-form t id (%entry-forms e)))
         (<= (%designs-narrowest (%entry-designs e)) (%thread-width t) (%designs-widest (%entry-designs e)))
         (or (fx= 0 (%pictures-network-blocked pictures)) (not (%loads-pictures? t id)))
         (not (and (%pictures-unread? pictures) (hashtable-contains? (%thread-opened t) id))))))

;; Turning one message into nodes can take half a second, so keys that
;; came meanwhile are served before the next.
(define (%let-keys-through) (suspend (lambda (resume) (resume void))))

(define (%by-id id-of items)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each (lambda (item) (hashtable-set! table (id-of item) item)) items)
    table))

;; A thread keeps what it shows when mail arrives, and shows more only when
;; asked, so a refresh looks no further back than its oldest message, but
;; in a thread shown whole, whose first message may be back from the trash.
(define (%candidates t ids shown more?)
  (let* ([known (memp (lambda (id) (hashtable-contains? shown id)) (reverse ids))]
         [ids (if (and known (not more?) (fx> (%thread-older t) 0)) (reverse known) ids)])
    (list-head ids (fxmin (length ids) (fx+ %step-messages (length (%thread-entries t)))))))

;; Every change to the mailbox is read here, a message's own read mark
;; among them, so the text of what is on screen is read again only when
;; another form of it or its pictures are wanted.
(define (%read-entries t ids more?)
  (let* ([entries (%thread-entries t)] [shown (%by-id %entry-id entries)] [candidates (%candidates t ids shown more?)]
         [kept (%by-id mail/store:message-id
                 (mail/store:messages
                   (filter (lambda (id) (let ([e (hashtable-ref shown id #f)]) (and e (%current? t e)))) candidates)))]
         [nodes (fx+ %step-nodes (%sum %entry-nodes entries))]
         [characters (fx+ %step-characters (%sum %entry-characters entries))] [taken '()] [rest candidates])
    (define (room?) (and (fx> nodes 0) (fx> characters 0)))
    (define (take! e)
      (set! nodes (fx- nodes (%entry-nodes e)))
      (set! characters (fx- characters (%entry-characters e)))
      (set! taken (cons e taken)))
    (define (take-kept-until! id)
      (when (and (pair? rest) (not (equal? (car rest) id)) (room?))
        (let ([message (hashtable-ref kept (car rest) #f)] [e (hashtable-ref shown (car rest) #f)])
          (when message
            (%entry-tags-set! e (mail/store:message-tags message))
            (take! e)))
        (set! rest (cdr rest))
        (take-kept-until! id)))
    (define (take-read! message)
      (let ([before (hashtable-ref shown (mail/store:message-id message) #f)])
        (take! (%make-shown t message (if before (%entry-open? before) (%starts-open? t message (car ids)))))
        (set! rest (cdr rest))))
    (mail/store:read-messages (filter (lambda (id) (not (hashtable-contains? kept id))) candidates)
      (lambda (message)
        (take-kept-until! (mail/store:message-id message))
        (when (room?)
          (%let-keys-through)
          (take-read! message))
        (room?)))
    (take-kept-until! #f)
    taken))

;; More may be asked for while a refresh that has chosen its messages goes
;; on, and is then left for the next reading.
(define (%read! t)
  (%thread-pictures-to-read-set! t %most-pictures-read)
  (let* ([ids (mail/store:thread-message-ids (%thread-id t) (mail/list:shows-hidden? (%thread-list t)))]
         [more? (%thread-more? t)] [entries (if (null? ids) '() (%read-entries t ids more?))])
    (%thread-ids-set! t ids)
    (%thread-entries-set! t entries)
    (%thread-older-set! t (if (null? entries) 0 (length (cdr (member (%entry-id (car entries)) ids)))))
    (when more? (%thread-more?-set! t #f))))

;;; Writing it

(define (%heading e now)
  (let ([message (%entry-message e)])
    (append (%sender-nodes (%entry-sender e) (%unread? e))
            (list (%when (list (cons 'date (mail/list:date-and-time (or (mail/store:message-date message) 0) now))))))))

(define (%entry-datum e now)
  (apply %message-section (list '(type . message) (cons 'value (%entry-id e)) (cons 'hidden (not (%entry-open? e))))
    (%heading e now) (%entry-body e)))

(define (%datums t)
  (let ([now (time-second (current-time))] [older (%thread-older t)])
    (append
      (list (%title '() (%text-or "no subject" (clean-text (%thread-subject t))) "\n"))
      (if (fx> older 0)
          (list (%offer-line (format "~:d older message~a. " older (if (fx= older 1) "" "s")) "Show more" 'older))
          '())
      (if (null? (%thread-entries t)) (list (%note-line "This thread is no longer here")) '())
      (map (lambda (e) (%entry-datum e now)) (%thread-entries t)))))

(define (%root b) (document:token (buffers:document b) 0))

(define (%message-section-at view)
  (let ([b (views:buffer view)])
    (let up ([s (ui:section-at view)])
      (and s (if (eq? (ui:section-type s) 'message) s (up (ui:section-parent s b)))))))

(define (%section-of b id) (ui:find-section b (list (cons 'message id))))

(define (%to-heading! view section) (views:set-point! view (ui:section-heading-start section)))

;; With its heading at the top, as notmuch.el has it, or a message whose
;; heading is at the bottom edge would count as read with none of it seen.
(define (%to-message! view section)
  (%to-heading! view section)
  (let* ([first (car (ui:top-sections (views:buffer view)))]
         [first? (fx= (document:node-start section) (document:node-start first))])
    (views:place! view (if first? 0 (views:point view)) (views:edge start))))

(define (%next-section b point)
  (let ([sections (ui:top-sections b)])
    (or (find (lambda (s) (fx> (document:node-end s) point)) sections)
        (and (pair? sections) (car (last-pair sections))))))

(define (%message-id-at view) (let ([s (%message-section-at view)]) (and s (ui:section-value s))))

;; An edit leaves point where it was in what stays, but not in a message
;; that has gone or is shown in another form.
(define (%write! b t)
  (let ([places (map (lambda (view) (cons view (%message-id-at view))) (views:showing b))])
    (buffers:reconcile! b (%root b) (%datums t))
    (for-each
      (lambda (place)
        (let ([view (car place)] [id (cdr place)])
          (when (and id (not (equal? (%message-id-at view) id)))
            (let ([section (or (%section-of b id) (%next-section b (views:point view)))])
              (when section (%to-heading! view section))))))
      places)))

(define %changes 0)

(define (%refresh-all!)
  (set! %changes (fx+ %changes 1))
  (for-each (lambda (t) (mail/refresher:request! (%thread-refresher t))) (%open-threads)))

(define (refresh! buffer) (mail/refresher:refresh! (%thread-refresher (%thread-of 'mail/view:refresh! buffer))))

(define (%free-name prefix subject)
  (buffers:free-name (string-append prefix (%text-or "no subject" (clean-text subject 80)) "*")))

(define (%make-buffer! t)
  (let ([b (buffers:make (%free-name "*mail: " (%thread-subject t)) (%page '()))])
    (buffers:set-silent! b #t)
    (eq-hashtable-set! %threads b t)
    (%thread-refresher-set! t
      (mail/refresher:make %self
        (lambda ()
          (when (buffers:live? b)
            (mail/cleanup:after
              (lambda () (%read! t))
              (lambda () (if (buffers:live? b) (%withdraw-undrawn! t) (%close! t))))
            (when (buffers:live? b) (%write! b t))))))
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    b))

;; A search the user typed found what the user is looking for; what the
;; list of a key finds is all its mail.
(define (%found-in list thread) (if (mail/list:saved? list) '() (mail/store:thread-matched-ids thread)))

(define (%open-message! view id)
  (let ([section (%section-of (views:buffer view) id)]) (when section (ui:show-section! view section))))

;; Read before its buffer is made, so a thread that cannot be read leaves
;; none behind. Meanwhile the same thread may have been asked for again
;; and made, and mail may have changed, of which a buffer not yet made is
;; not told.
(define (%open! thread list)
  (let ([t (%make-thread (mail/store:thread-id thread) (mail/store:thread-subject thread) list (%found-in list thread))]
        [changes %changes])
    (mail/cleanup:after
      (lambda ()
        (%read! t)
        (or (%open-buffer (%thread-id t))
            (and (pair? (%thread-entries t))
                 (let ([b (%make-buffer! t)])
                   (%write! b t)
                   (unless (fx= changes %changes) (mail/refresher:request! (%thread-refresher t)))
                   b))))
      (lambda () (unless (%thread-refresher t) (%close! t))))))

(define (%first-to-read b t)
  (let ([entry (or (find %unread? (%thread-entries t)) (find %entry-open? (%thread-entries t)))])
    (and entry (%section-of b (%entry-id entry)))))

(define (show! thread list display)
  (unless (mail/store:thread? thread) (assertion-violation 'mail/view:show! "not a thread" thread))
  (unless (procedure? display) (assertion-violation 'mail/view:show! "not a procedure" display))
  (let* ([open (%open-buffer (mail/store:thread-id thread))]
         ;; Keys typed while a thread is read are meant for the thread.
         [b (mail/holding:keys-while
              (lambda ()
                (if open
                    (begin (%thread-list-set! (eq-hashtable-ref %threads open #f) list) (refresh! open) open)
                    (%open! thread list))))]
         [t (and b (eq-hashtable-ref %threads b #f))])
    (and t (pair? (%thread-entries t))
         (let ([view (display b)])
           (when open (for-each (lambda (id) (%open-message! view id)) (%found-in list thread)))
           (when (or (not open) (exists %unread? (%thread-entries t)))
             (let ([section (%first-to-read b t)]) (when section (%to-message! view section))))
           (when (eq? view (layout:selected-view)) (%enter! view))
           b))))

(define (more! buffer)
  (let ([t (%thread-of 'mail/view:more! buffer)])
    (%thread-more?-set! t #t)
    (guard (c [#t (%thread-more?-set! t #f) (raise c)]) (refresh! buffer))))

;; Text a sender hides at one width and shows at another is in the buffer
;; at the one alone, so a new width past the next of the sender's bounds
;; reads the message again.
(define (%width-told client item)
  (let* ([field (lambda (name) (cdr (or (assoc name item) '(#f . #f))))] [name (field "name")] [width (field "width")])
    (when (and (string? name) (real? width) (< 0 width 100000))
      (set! %width width)
      (for-each
        (lambda (t)
          (when (exists (lambda (e) (member name (%designs-names (%entry-designs e)))) (%thread-entries t))
            (%thread-width-set! t width)
            (mail/refresher:request! (%thread-refresher t))))
        (%open-threads)))))

;;; What point is in

(define (selection view) (%thread-ids (%check-view 'mail/view:selection view)))

(define (%check-view who view)
  (unless (views:view? view) (assertion-violation who "not a view" view))
  (%thread-of who (views:buffer view)))

(define (message-at view)
  (let* ([t (%check-view 'mail/view:message-at view)] [id (%message-id-at view)] [e (and id (%entry-of t id))])
    (and e (%entry-message e))))

(define (go-to-message! view n)
  (%check-view 'mail/view:go-to-message! view)
  (unless (fixnum? n) (assertion-violation 'mail/view:go-to-message! "not a number" n))
  (let* ([b (views:buffer view)] [sections (ui:top-sections b)]
         [stop (lambda (p) (or (buffers:stop b p) p))]
         ;; A key can be handled after a re-read has written point's heading
         ;; anew and before views has put point back on a stop, and point
         ;; would then stand before its own heading.
         [point (stop (views:point view))]
         [at (lambda (s) (stop (ui:section-heading-start s)))]
         [candidates (if (fx< n 0)
                         (reverse (filter (lambda (s) (fx< (at s) point)) sections))
                         (filter (lambda (s) (fx> (at s) point)) sections))])
    (unless (or (fx= n 0) (null? candidates))
      (%to-message! view (list-ref candidates (fx- (fxmin (fxabs n) (length candidates)) 1))))
    (fx<= (fxabs n) (length candidates))))

(define (%mark-read! t id)
  (let ([marking (%thread-marking t)])
    (unless (hashtable-contains? marking id)
      (hashtable-set! marking id #t)
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (mail/cleanup:after
                (lambda () (mail/store:tag! (list id) '("-unread")))
                (lambda () (hashtable-delete! marking id))))))))))

;; The message point last entered in each view. Point also comes back to a
;; view, as after a question, to a message that may have been marked unread
;; since.
(define %entered (make-weak-eq-hashtable))

(define (%enter! view)
  (let* ([t (eq-hashtable-ref %threads (views:buffer view) #f)] [section (%message-section-at view)]
         [id (and section (ui:section-value section))] [e (and id (%entry-of t id))])
    (eq-hashtable-set! %entered view id)
    (when (and e (%unread? e) (not (ui:section-hidden? view section))) (%mark-read! t id))))

(define (%thread-view? view) (let ([b (views:buffer view)]) (and b (eq-hashtable-contains? %threads b))))

(define (%note-opened! t id)
  (hashtable-set! (%thread-opened t) id #t)
  (let ([e (%entry-of t id)])
    (when (and e (%pictures-unread? (%entry-pictures e))) (mail/refresher:request! (%thread-refresher t)))))

;; A message can open in a view that shows its thread beside the list, where
;; point has not gone.
(define (%note-shown view section)
  (when (%thread-view? view)
    (when (eq? (ui:section-type section) 'message)
      (%note-opened! (eq-hashtable-ref %threads (views:buffer view) #f) (ui:section-value section)))
    (when (eq? view (layout:selected-view)) (%enter! view))))

(define (%note-killed b) (let ([t (eq-hashtable-ref %threads b #f)]) (when t (%close! t))))

(define (%note-moved view other)
  (when (and (%thread-view? view) (not (equal? (%message-id-at view) (eq-hashtable-ref %entered view #f))))
    (%enter! view)))

(define (links view)
  (%check-view 'mail/view:links view)
  (let ([section (%message-section-at view)] [found '()])
    (define (walk node)
      (document:for-each-child node (fx+ (document:node-start node) 1) (fx- (document:node-end node) 1)
        (lambda (child at)
          (when (and (document:node? child) (not (document:atom? child)))
            (if (document:node-attribute child 'href #f) (set! found (cons child found)) (walk child))))))
    (when section (walk section))
    (reverse found)))

(define (link-text link)
  (unless (document:node? link) (assertion-violation 'mail/view:link-text "not a link" link))
  (%text-or "picture"
    (clean-text (buffers:text-between (document:node-document link) (document:node-start link) (document:node-end link)))))

;;; Other forms of a message

(define (toggle-form! message)
  (let-values ([(t e) (%shown 'mail/view:toggle-form! message)])
    (let ([forms (%entry-forms e)] [wanted (%thread-forms t)] [id (%entry-id e)])
      (cond
        [(null? (cdr forms)) (ask:message "This message has one form only")]
        [else
         (let ([before (hashtable-ref wanted id #f)] [next (memq (%wanted-form t id forms) forms)])
           (hashtable-set! wanted id (if (pair? (cdr next)) (cadr next) (car forms)))
           (hashtable-set! (%thread-opened t) id #t)
           (guard (c [#t (if before (hashtable-set! wanted id before) (hashtable-delete! wanted id)) (raise c)])
             (mail/refresher:refresh! (%thread-refresher t))))]))))

(define (load-pictures! message)
  (let-values ([(t e) (%shown 'mail/view:load-pictures! message)])
    (let ([loaded (%thread-loaded t)] [id (%entry-id e)] [pictures (%entry-pictures e)])
      (cond
        [(fx> (%pictures-network-blocked pictures) 0)
         (hashtable-set! loaded id #t)
         (hashtable-set! (%thread-opened t) id #t)
         (guard (c [#t (hashtable-delete! loaded id) (raise c)]) (mail/refresher:refresh! (%thread-refresher t)))]
        [(%pictures-unread? pictures) (%load-sent-pictures! message)]
        [else (ask:message "No pictures to load")]))))

(define (%load-sent-pictures! message)
  (let-values ([(t e) (%shown 'mail/view:load-pictures! message)]) (%note-opened! t (%entry-id e))))

;; notmuch says only that nothing matched.
(define (%reading message thunk)
  (guard (c [(and (mail/store:failed-condition? c) (null? (mail/store:messages (list (mail/store:message-id message)))))
             (%message-gone)])
    (thunk)))

(define (%subject-of message) (clean-text (or (mail/store:message-header message "Subject") "")))

(define (show-raw! message)
  (%check-message 'mail/view:show-raw! message)
  (let* ([bytes (%reading message (lambda () (mail/store:raw message)))] [size (bytevector-length bytes)]
         ;; No character takes more than four bytes.
         [text (utf8->string (bytevector-truncate! bytes (fxmin size (fx* 4 %most-characters))))]
         [cut? (fx> (string-length text) %most-characters)]
         [b (buffers:make (%free-name "*mail as sent: " (%subject-of message)) "")])
    (buffers:set-silent! b #t)
    (modes:set-major-mode raw-mode b)
    (buffers:reconcile! b (%root b)
      (if cut?
          (let ([shown (substring text 0 %most-characters)])
            (list shown (format "\nThe message is ~a, too long to show whole. " (mail/parts:size-text size))
                  (%save-raw (list (cons 'message (mail/store:message-id message))) "Save it") "\n"))
          (list text)))
    (buffers:set-read-only! b #t)
    (layout:switch-to-buffer b)
    b))

;;; Saving

(define %folder #f)

(define (%starting-folder)
  (or %folder
      (let ([downloads (files:expanded-path "~/Downloads/")])
        (if (file-directory? downloads) downloads (files:expanded-path "~/")))))

(define (%with-slash folder)
  (let ([n (string-length folder)])
    (if (and (fx> n 0) (char=? (string-ref folder (fx- n 1)) #\/)) folder (string-append folder "/"))))

(define (%no-folder path) (error 'mail (format "~a is no folder" (files:abbreviated-path path))))

(define (%save! name bytes-of)
  (let* ([path (files:expanded-path (ask:file-name (format "Save ~a to: " name) (%starting-folder) name))]
         [folder? (file-directory? path)] [folder (if folder? path (path-parent path))])
    (when (and (not folder?) (string=? (path-last path) "")) (%no-folder path))
    (let ([saved (files:write-new! folder (if folder? name (path-last path)) (bytes-of))])
      (set! %folder (%with-slash folder))
      (ask:message (format "Saved ~a" (files:abbreviated-path saved))))))

(define (%check-size part does)
  (let ([size (mail/store:part-size part)])
    (when (and size (> size %largest-file))
      (error 'mail
        (format "~a is ~a, and Tuna ~a up to ~a" (%file-title part) (mail/parts:size-text size) does (mail/parts:size-text %largest-file))))))

(define (save-part! message part)
  (%check-message 'mail/view:save-part! message)
  (unless (mail/store:part? part) (assertion-violation 'mail/view:save-part! "not a part" part))
  (%check-size part "saves")
  (%save! (mail/parts:file-name part) (lambda () (%reading message (lambda () (mail/store:part-bytes message part))))))

(define (save-raw! message)
  (%check-message 'mail/view:save-raw! message)
  (%save! (files:safe-file-name (string-append (%text-or "message" (%subject-of message)) ".eml") "message.eml")
    (lambda () (%reading message (lambda () (mail/store:raw message))))))

(define (save-parts! message)
  (let*-values ([(t e) (%shown 'mail/view:save-parts! message)] [(files) (%entry-files e)]
                [(count) (format "~a attachment~a" (length files) (if (fx= (length files) 1) "" "s"))])
    (when (null? files) (error 'mail "This message has no attachments"))
    (for-each (lambda (part) (%check-size part "saves")) files)
    (let ([folder (files:expanded-path (ask:file-name (format "Save ~a in folder: " count) (%starting-folder)))])
      (unless (file-directory? folder) (%no-folder folder))
      (for-each
        (lambda (part)
          (files:write-new! folder (mail/parts:file-name part) (%reading message (lambda () (mail/store:part-bytes message part)))))
        files)
      (set! %folder (%with-slash folder))
      (ask:message (format "Saved ~a in ~a" count (files:abbreviated-path folder))))))

;;; Opening in the browser

;; A click leaves point before a picture or after it, and a search that
;; finds one after it.
(define (%picture-at t doc point)
  (define (part-of node)
    (or (document:node-attribute node 'part #f)
        (let ([p (find (lambda (p) (equal? (%published-path p) (document:node-attribute node 'src #f))) (%thread-published t))])
          (and p (%published-part-id p)))))
  (define (picture p)
    (and (fx<= 0 p (fx- (document:length doc) 1))
         (let ([token (document:token doc p)])
           (and (document:node? token) (document:atom? token) (part-of token)))))
  (or (picture point) (picture (fx- point 1))))

(define (file-at view)
  (let* ([message (message-at view)] [doc (buffers:document (views:buffer view))]
         [number (let loop ([node (document:enclosing doc (views:point view))])
                   (cond
                     [(not node) (%picture-at (%check-view 'mail/view:file-at view) doc (views:point view))]
                     [(eq? (document:node-kind node) %file-kind) (document:node-attribute node 'part)]
                     [else (loop (document:enclosing doc (document:node-start node)))]))])
    (and message number (%part-with-id (mail/store:message-parts message) number))))

(define (%html-part? part) (and (mail/parts:text? part) (mail/parts:of-type? part "text/html")))

(define (%page-of parts)
  (define (own parts)
    (exists
      (lambda (part)
        (cond [(%html-part? part) part] [(mail/parts:enclosed-message? part) #f] [else (own (mail/store:part-children part))]))
      parts))
  (define (any parts) (exists (lambda (part) (if (%html-part? part) part (any (mail/store:part-children part)))) parts))
  (or (own parts) (any parts)))

(define (page-at view)
  (let* ([message (message-at view)] [parts (if message (mail/store:message-parts message) '())] [b (views:buffer view)])
    (let out ([section (ui:section-at view)])
      (cond
        [(not section) (%page-of parts)]
        [(and (eq? (ui:section-type section) 'enclosed)
              (%page-of (mail/store:part-children (%part-with-id parts (ui:section-value section)))))]
        [else (out (ui:section-parent section b))]))))

;; The file a page is saved in tells its browser no encoding, and many a
;; message names its own in a header alone. The mark at its start goes
;; before whatever the page says.
(define (%page-bytes message part)
  (let ([text #f])
    (mail/store:read-messages (list (mail/store:message-id message))
      (lambda (message)
        (let ([part (%part-with-id (mail/store:message-parts message) (mail/store:part-id part))])
          (set! text (and part (mail/store:part-text part))))
        #f))
    (if text (string->utf8 (string-append "\xFEFF;" text)) (mail/store:part-bytes message part))))

;; A tab fetches its file once it has opened, so the last files stay
;; served, up to a size that lets the largest be opened.
(define (%keep-in-tabs! t p)
  (let loop ([published (cons p (%thread-tabs t))] [size 0] [kept '()])
    (if (and (pair? published) (or (null? kept) (<= (+ size (%published-size (car published))) %largest-published)))
        (loop (cdr published) (+ size (%published-size (car published))) (cons (car published) kept))
        (begin
          (%thread-tabs-set! t (reverse kept))
          (%withdraw! published)))))

(define (open-part! message part)
  (let-values ([(t e) (%shown 'mail/view:open-part! message)] [(client) (web:current-client)])
    (unless (mail/store:part? part) (assertion-violation 'mail/view:open-part! "not a part" part))
    (unless client (error 'mail "No browser to open it in"))
    (%check-size part "opens")
    (let* ([id (%entry-id e)]
           [p (or (%published-among (%thread-tabs t) id part)
                  (let ([bytes (%reading message
                                 (lambda () (if (%html-part? part) (%page-bytes message part) (mail/store:part-bytes message part))))])
                    (unless (memq t (%open-threads)) (%message-gone))
                    (let*-values ([(type width height) (picture-facts bytes)]
                                  [(p) (%publish id part bytes (or type (%published-type part)) width height)])
                      (%keep-in-tabs! t p)
                      p)))])
      (browse-url:open-published (%published-path p) client))))

(define (%message-with-id id)
  (let ([e (exists (lambda (t) (%entry-of t id)) (%open-threads))]) (if e (%entry-message e) (%message-gone))))

(define (%part-with-id parts id)
  (exists (lambda (part) (if (eqv? (mail/store:part-id part) id) part (%part-with-id (mail/store:part-children part) id))) parts))

(commands:define-command (%save-pushed [file (ui:pushed-button)])
  "Saves the attachment whose button was pushed."
  (let ([message (%message-with-id (document:node-attribute file 'message))])
    (save-part! message (%part-with-id (mail/store:message-parts message) (document:node-attribute file 'part)))))

(commands:define-command (%save-raw-pushed [link (ui:pushed-button)])
  "Saves the message shown as it was sent."
  (let ([found (mail/store:messages (list (document:node-attribute link 'message)))])
    (if (null? found) (%message-gone) (save-raw! (car found)))))

(define (%offer-at view point)
  (let loop ([node (document:enclosing (buffers:document (views:buffer view)) point)])
    (cond
      [(not node) (error 'mail "Nothing to do here")]
      [(eq? (document:node-kind node) %offer-kind) node]
      [else (loop (document:enclosing (document:node-document node) (document:node-start node)))])))

(commands:define-command (%take-offer)
  "Does what the line at point, or the one clicked, offers."
  (let* ([event (keys:command-event)] [posn (and (keys:event? event) (keys:event-start event))]
         [view (if posn (views:posn-view posn) (views:current))]
         [offer (%offer-at view (if posn (views:posn-point posn) (views:point view)))])
    (case (document:node-attribute offer 'what)
      [(older) (more! (views:buffer view))]
      [(network-pictures) (load-pictures! (%message-with-id (document:node-attribute offer 'message)))]
      [(sent-pictures) (%load-sent-pictures! (%message-with-id (document:node-attribute offer 'message)))]
      [(message) (save-raw! (%message-with-id (document:node-attribute offer 'message)))]
      [(part)
       (let ([message (%message-with-id (document:node-attribute offer 'message))])
         (save-part! message (%part-with-id (mail/store:message-parts message) (document:node-attribute offer 'part))))])))

;;; Drawing

(define (%draw-page node view) (haml (:div.mail-thread (views:draw-children view node))))
(define (%draw-title node view) (haml (:h1.mail-thread-subject (views:draw-children view node))))
(define (%draw-from node view)
  (haml (:span.mail-message-from ([data-unread (and (document:node-attribute node 'unread) "true")])
          (views:draw-children view node))))
(define (%draw-address node view)
  (haml (:span.mail-message-address ([title (document:node-attribute node 'address)])
          (:span.mail-message-address-text (views:draw-children view node)))))
(define (%draw-when node view) (haml (:span.mail-message-date (document:node-attribute node 'date))))
(define (%draw-headers node view) (haml (:div.mail-message-headers (views:draw-children view node))))
(define (%draw-body node view) (haml (:div.mail-message-body (views:draw-children view node))))
(define (%draw-note node view) (haml (:div.mail-message-note (views:draw-children view node))))
(define (%draw-verb node view) (haml (:span.mail-message-verb (views:draw-children view node))))
(define (%draw-attached-picture node view) (haml (:div.mail-message-picture (views:draw-children view node))))
(define (%draw-files node view) (haml (:div.mail-message-files (views:draw-children view node))))

(tables:define-table offer-keymap "Keys on a line of a thread that offers something, such as Show more.")

(buffers:define-kind %page (content nodes) (draw %draw-page))
(buffers:define-kind %title (draw %draw-title))
(ui:define-section-kind %message-section)
(buffers:define-kind %from (inline) (draw %draw-from))
(buffers:define-kind %address-text (inline) (draw %draw-address))
(buffers:define-kind %when (content atom) (stops none) (draw %draw-when))
(buffers:define-kind %headers (draw %draw-headers))
(buffers:define-kind %body (content nodes) (draw %draw-body))
(buffers:define-kind %note (draw %draw-note))
(buffers:define-kind %offer (draw %draw-note) (keymap offer-keymap))
(buffers:define-kind %verb (inline) (draw %draw-verb))
(buffers:define-kind %attached-picture (draw %draw-attached-picture))
(buffers:define-kind %files (draw %draw-files))
(ui:define-button %file %save-pushed)
(ui:define-link %save-raw %save-raw-pushed)

(define %offer-kind (buffers:kind-name (buffers:constructor-kind %offer)))
(define %file-kind (buffers:kind-name (buffers:constructor-kind %file)))

(define (%set-local-options)
  (options:set-local! files:offer-save? #f views:wrap-lines #t ui:highlight-current-section? #f))

(define (%set-raw-options)
  (options:set-local! files:offer-save? #f views:wrap-lines #t))

(hooks:add! mode-hook %set-local-options)
(hooks:add! raw-mode-hook %set-raw-options)
(hooks:add! mail/store:changed %refresh-all!)
(hooks:add! ui:section-moved %note-moved)
(hooks:add! layout:selection-changed %note-moved)
(hooks:add! ui:section-shown %note-shown)
(hooks:add! buffers:killed %note-killed)
(keys:bind! offer-keymap "RET" %take-offer)
(keys:bind! offer-keymap "<mouse-1>" %take-offer)
(tables:set! web:input-handlers "mail-width" %width-told)
(tables:set! web:stylesheets 'mail-view "view.css")
