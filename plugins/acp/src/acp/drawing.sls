#!tuna
(plugin (acp drawing))
(import (acp client) (browse-url) (buffers) (document) (views) (web) (haml) (hooks) (tables) (only (json) json->string) (chat drawing) (chat pictures) (chat questions) (chat text))

(define (%refuse-edits node edit) #f)

(define (%attribute node name) (document:node-attribute node name #f))

(define (%draw-plan node view)
  (haml (:div.acp-plan.chat-block ([data-open (%attribute node 'open)]) (views:draw-children view node))))

(define (%draw-plan-entry node view)
  (haml (:div.acp-plan-entry ([data-status (symbol->string (%attribute node 'status))]) (views:draw-children view node))))

(buffers:define-kind plan (content nodes) (consent %refuse-edits) (draw %draw-plan))
(buffers:define-kind %plan-entry (consent %refuse-edits) (draw %draw-plan-entry))

;; chat keeps an item's datum until the item is a new value, and acp
;; changes no record when a reply stops being written or its turn ends,
;; so the item drawn carries both.
(define-record-type (%decorated %make-decorated %decorated?)
  (sealed #t)
  (fields item writing? stop))

(define (item-of x) (if (%decorated? x) (%decorated-item x) x))

(define (%ending-reply items)
  (let loop ([items items] [reply #f])
    (cond
      [(null? items) reply]
      [(acp/client:reply? (car items)) (loop (cdr items) (car items))]
      [(acp/client:user-message? (car items)) (loop (cdr items) #f)]
      [else (loop (cdr items) reply)])))

(define (items s)
  (let* ([items (acp/client:session-transcript s)]
         [last (and (pair? items) (car (last-pair items)))]
         [writing (and (acp/client:session-working? s) last (or (acp/client:reply? last) (acp/client:thought? last)) last)]
         [stop (and (not (acp/client:session-working? s)) (acp/client:session-last-stop s))]
         [ending (and stop (%ending-reply items))])
    (map (lambda (item)
           (cond
             [(eq? item writing) (%make-decorated item #t #f)]
             [(eq? item ending) (%make-decorated item #f stop)]
             [else item]))
         items)))

(define (item-key x) (acp/client:item-key (item-of x)))

;; A loaded session's replay can be long, so its Markdown is converted as
;; history, away from the editor; what the agent says after it is
;; converted at once, so a finished reply never shows unconverted.
(define %replayed (make-weak-eq-hashtable))

(define (%replayed! s old new)
  (when (eq? old (acp/client:activity starting))
    (let ([keys (make-hashtable equal-hash equal?)])
      (for-each (lambda (item) (hashtable-set! keys (acp/client:item-key item) #t)) (acp/client:session-transcript s))
      (hashtable-set! %replayed s keys))))

(define (%text-state s item writing?)
  (cond
    [writing? (chat/drawing:text-state streaming)]
    [(eq? (acp/client:session-activity s) (acp/client:activity starting)) (chat/drawing:text-state history)]
    [(let ([keys (hashtable-ref %replayed s #f)]) (and keys (hashtable-contains? keys (acp/client:item-key item))))
     (chat/drawing:text-state history)]
    [else (chat/drawing:text-state live)]))

(define (diffs call) (filter acp/client:diff? (acp/client:tool-call-content call)))

(define (%line-count text)
  (if (and text (fx> (string-length text) 0))
      (fx+ (fold-left (lambda (n c) (if (char=? c #\newline) (fx+ n 1) n)) 0 (string->list text))
           (if (char=? (string-ref text (fx- (string-length text) 1)) #\newline) 0 1))
      0))

(define (%call-kind call)
  (let ([kind (acp/client:tool-call-kind call)])
    (cond
      [(eq? kind (acp/client:tool-kind execute)) (chat/drawing:call-kind command)]
      [(eq? kind (acp/client:tool-kind read)) (chat/drawing:call-kind read)]
      [(eq? kind (acp/client:tool-kind edit)) (chat/drawing:call-kind edit)]
      [(eq? kind (acp/client:tool-kind search)) (chat/drawing:call-kind search)]
      [(eq? kind (acp/client:tool-kind fetch)) (chat/drawing:call-kind fetch)]
      [else (chat/drawing:call-kind other)])))

(define (%targets call)
  (case (%call-kind call)
    [(read edit) (append (map acp/client:diff-path (diffs call)) (map car (acp/client:tool-call-locations call)))]
    [(fetch)
     (let* ([input (acp/client:tool-call-input call)] [url (and (list? input) (assoc "url" input))])
       (if (and url (string? (cdr url))) (list (cdr url)) '()))]
    [else '()]))

(define (%replaced text old new)
  (let ([n (string-length text)] [m (string-length old)])
    (let loop ([i 0] [from 0] [acc '()])
      (cond
        [(fx> (fx+ i m) n) (apply string-append (reverse (cons (substring text from n) acc)))]
        [(string=? (substring text i (fx+ i m)) old) (loop (fx+ i m) (fx+ i m) (cons* new (substring text from i) acc))]
        [else (loop (fx+ i 1) from acc)]))))

;; A command's title is the command, which is shown as it is run. Longer
;; paths are replaced first, as one path may begin another.
(define (header-subject s call)
  (let ([title (first-line (acp/client:tool-call-title call))] [folder (acp/client:session-directory s)])
    (if (eq? (acp/client:tool-call-kind call) (acp/client:tool-kind execute))
        title
        (let* ([paths (list-sort (lambda (a b) (fx> (string-length a) (string-length b)))
                        (remp (lambda (p) (string=? p ""))
                          (append (map acp/client:diff-path (diffs call)) (map car (acp/client:tool-call-locations call)))))]
               [short (fold-left (lambda (title path) (%replaced title path (chat/drawing:short-path path folder))) title paths)])
          (if (exists (lambda (path) (suffix? (chat/drawing:short-path path folder) short)) paths)
              (chat/drawing:path-subject short)
              short)))))

(define (%tool-header s call)
  (let* ([diffs (diffs call)] [status (acp/client:tool-call-status call)]
         [details (filter values
                    (list (and (pair? diffs)
                               (string-append "+" (number->string (apply + (map (lambda (d) (%line-count (acp/client:diff-new-text d))) diffs)))
                                              " -" (number->string (apply + (map (lambda (d) (%line-count (acp/client:diff-old-text d))) diffs)))))
                          (let ([images (length (%images call))]) (and (fx> images 0) (string-append (number->string images) (if (fx= images 1) " image" " images"))))
                          (cond
                            [(eq? status (acp/client:tool-status done)) #f]
                            [(and (eq? status (acp/client:tool-status failed)) (acp/client:tool-call-declined? call)) "declined"]
                            [else (symbol->string status)])))])
    (chat/drawing:call-header #f (header-subject s call) details)))

(define (%diff-datums diffs)
  (let loop ([diffs diffs] [j 0] [acc '()])
    (if (null? diffs)
        (reverse acc)
        (let ([d (car diffs)])
          (loop (cdr diffs) (fx+ j 1)
                (cons (apply chat/drawing:diff (list (cons 'key (cons 'diff j))) (chat/drawing:changed-lines (acp/client:diff-old-text d) (acp/client:diff-new-text d)))
                      acc))))))

(define (%images call) (filter acp/client:image? (acp/client:tool-call-content call)))

(define (figures s images)
  (if (null? images) '() (list (chat/pictures:figures s 'images (map (lambda (i) (chat/pictures:from-base64 (acp/client:image-data i))) images)))))

(define (%backticks line)
  (let loop ([i 0]) (if (and (fx< i (string-length line)) (char=? (string-ref line i) #\`)) (loop (fx+ i 1)) i)))

;; Claude's adapter gives a tool's output as a fenced block of Markdown,
;; its fence longer than any in the output.
(define (%unfenced text)
  (let* ([all (lines text)] [n (if (null? all) 0 (%backticks (car all)))])
    (if (and (fx>= n 3) (pair? (cdr all)))
        (let* ([inner (cdr all)] [last (car (last-pair inner))] [inner (list-head inner (fx- (length inner) 1))])
          (if (and (fx= (string-length last) n) (fx= (%backticks last) n) (for-all (lambda (line) (fx< (%backticks line) n)) inner))
              (joined inner "\n")
              text))
        text)))

(define (%output call) (joined (map %unfenced (filter string? (acp/client:tool-call-content call))) "\n"))

(define (item s x open?)
  (let* ([item (item-of x)] [k (acp/client:item-key item)] [writing? (and (%decorated? x) (%decorated-writing? x))])
    (cond
      [(acp/client:user-message? item)
       (apply chat/drawing:user-message (list (cons 'key k))
         (append (chat/drawing:message-blocks (acp/client:user-message-text item) (%text-state s item #f) 0) (figures s (acp/client:user-message-images item))))]
      [(acp/client:reply? item)
       (apply chat/drawing:reply (list (cons 'key k) (cons 'stop (and (%decorated? x) (%decorated-stop x))))
         (append (chat/drawing:markdown-blocks (acp/client:reply-text item) (%text-state s item writing?) 0) (figures s (acp/client:reply-images item))))]
      [(acp/client:thought? item)
       (chat/drawing:thought k (acp/client:thought-text item) (%text-state s item writing?)
         (open? 0 (or writing? (chat/drawing:thinking-shown?))) writing?)]
      [(acp/client:tool-call? item) (%tool-datum s item open?)]
      [(acp/client:subagent-call? item) (%subagent-datum item open?)]
      [(acp/client:notice? item)
       (chat/drawing:notice (list (cons 'key k) (cons 'level (acp/client:notice-level item))) (ended-line (acp/client:notice-text item)))]
      [else #f])))

(define (text x)
  (let ([item (item-of x)])
    (cond
      [(acp/client:user-message? item) (acp/client:user-message-text item)]
      [(acp/client:reply? item) (acp/client:reply-text item)]
      [(acp/client:thought? item) (acp/client:thought-text item)]
      [else #f])))

(define (%answer-key option)
  (let ([kind (acp/client:permission-option-kind option)])
    (cond
      [(eq? kind (acp/client:permission-kind allow-once)) "y"]
      [(eq? kind (acp/client:permission-kind allow-always)) "!"]
      [(eq? kind (acp/client:permission-kind reject-once)) "n"]
      [else #f])))

;; A title may name the tool alone, as Claude's for an MCP tool does, so
;; what the tool is given is said unless the title or the content is it.
(define (%unsaid-fields call)
  (let ([input (acp/client:tool-call-input call)]
        [said (cons (acp/client:tool-call-title call)
                (append (acp/client:tool-call-content call) (map acp/client:diff-old-text (diffs call)) (map acp/client:diff-new-text (diffs call))))])
    (cond
      [(eq? input 'null) '()]
      [(list? input) (remp (lambda (field) (and (string? (cdr field)) (member (cdr field) said))) input)]
      [else (list (cons #f input))])))

(define (%field-line field)
  (let ([text (if (string? (cdr field)) (cdr field) (json->string (cdr field)))])
    (if (car field) (string-append (car field) ": " text) text)))

;; Text after a path may go on with it, as in /srv/app-old or in a name
;; that holds a space, so a title names a path only at its end.
(define (%ends-with-path? title path)
  (let* ([end (string-length title)] [start (fx- end (string-length path))])
    (and (fx>= start 0) (string=? (substring title start end) path)
         (or (fx= start 0) (char-whitespace? (string-ref title (fx- start 1)))))))

(define (%plan? call)
  (let ([input (acp/client:tool-call-input call)])
    (and (eq? (acp/client:tool-call-kind call) (acp/client:tool-kind switch-mode))
         (list? input) (or (assoc "plan" input) (assoc "planFilePath" input)) #t)))

;; Claude gives the plan it wrote, and the file it keeps it in, as what
;; its tool is given; the content says the plan.
(define (%without-plan fields)
  (remp (lambda (field) (member (car field) '("plan" "planFilePath"))) fields))

(define (%plan-text call)
  (let ([said (filter string? (acp/client:tool-call-content call))])
    (if (pair? said)
        (joined said "\n\n")
        (let ([plan (assoc "plan" (acp/client:tool-call-input call))])
          (and plan (string? (cdr plan)) (cdr plan))))))

(define (%input-text call)
  (let* ([input (let ([input (acp/client:tool-call-input call)]) (if (%plan? call) (%without-plan input) input))]
         [command (and (list? input) (assoc "command" input))])
    (cond
      [command (%field-line (cons #f (cdr command)))]
      [(eq? input 'null) ""]
      [(list? input)
       ;; A diff and the output show these.
       (let ([shown (append (acp/client:tool-call-content call) (map acp/client:diff-old-text (diffs call)) (map acp/client:diff-new-text (diffs call)))])
         (joined (map %field-line (remp (lambda (field) (and (string? (cdr field)) (member (cdr field) shown))) input)) "\n"))]
      [else (%field-line (cons #f input))])))

;; An image is what a call that gives one was for, so it is not folded.
(define (%tool-datum s call open?)
  (let* ([status (acp/client:tool-call-status call)] [unfolded? (open? 0 (pair? (%images call)))] [output (%output call)]
         [title (acp/client:tool-call-title call)])
    (apply chat/drawing:tool-call
      (list (cons 'key (acp/client:item-key call)) (cons 'state status) (cons 'open unfolded?)
            (cons 'call-kind (%call-kind call)) (cons 'targets (%targets call)) (cons 'pictures (pair? (%images call))))
      (%tool-header s call)
      (cond
        [unfolded?
         (append (let ([input (%input-text call)]) (chat/drawing:call-input (chat/drawing:subject-text (header-subject s call)) (if (string=? input "") title input)))
                 (if (string=? output "") '() (list (chat/drawing:output '((key . output)) (ended-line output))))
                 (%diff-datums (diffs call))
                 (figures s (%images call)))]
        [(and (eq? status (acp/client:tool-status running)) (not (string=? output "")))
         (list (chat/drawing:output '((key . last)) (ended-line (last-line output))))]
        [else '()]))))

(define (%subagent-datum call open?)
  (let ([unfolded? (open? 0 #f)] [status (acp/client:subagent-call-status call)]
        [title (acp/client:subagent-call-title call)])
    (apply chat/drawing:tool-call
      (list (cons 'key (acp/client:item-key call)) (cons 'state status) (cons 'open unfolded?)
            (cons 'subagent (acp/client:session-id (acp/client:subagent-call-session call))))
      (chat/drawing:subagent-call-header "agent" (first-line title)
        (if (eq? status (acp/client:tool-status done)) '() (list (symbol->string status))))
      (if unfolded? (chat/drawing:call-input (first-line title) title) '()))))

(define (%path-line path) (string-append "path: " path "\n"))

(define (%first-word s)
  (let loop ([i 0]) (if (or (fx= i (string-length s)) (char-whitespace? (string-ref s i))) (substring s 0 i) (loop (fx+ i 1)))))

;; A title may be a file's name alone, which does not say whether the file
;; is read or deleted. A command that is the title says what it does.
(define (%unsaid-kind call)
  (let* ([kind (acp/client:tool-call-kind call)] [title (acp/client:tool-call-title call)] [input (acp/client:tool-call-input call)]
         [name (if (eq? kind (acp/client:tool-kind switch-mode)) "switch mode" (symbol->string kind))])
    (if (or (eq? kind (acp/client:tool-kind other))
            (and (eq? kind (acp/client:tool-kind edit)) (pair? (diffs call)))
            (and (eq? kind (acp/client:tool-kind execute)) (list? input) (member (cons "command" title) input))
            (string-ci=? (%first-word title) (%first-word name)))
        '()
        (list (string-append "kind: " name)))))

(define (%subagent-title s) (or (acp/client:session-title s) "Subagent"))

(define (%titled-subagent s id)
  (exists (lambda (c) (or (and (equal? (acp/client:session-id c) id) (acp/client:session-title c)) (%titled-subagent c id)))
          (acp/client:session-subagents s)))

;; A question is drawn once, before an image of its call could be read.
(define (%omission-text s o)
  (let* ([image? (acp/client:image? o)] [kind (if image? (acp/client:content-kind image) (acp/client:omission-kind o))]
         [name (if image? (acp/client:image-name o) (acp/client:omission-name o))]
         [name (or (and (eq? kind (acp/client:content-kind session)) (%titled-subagent s name)) name)])
    (string-append "Not shown here: "
      (cond
        [(eq? kind (acp/client:content-kind image)) "an image"]
        [(eq? kind (acp/client:content-kind audio)) "a sound"]
        [(eq? kind (acp/client:content-kind link)) "a linked file"]
        [(eq? kind (acp/client:content-kind file)) "a file"]
        [(eq? kind (acp/client:content-kind terminal)) "a terminal"]
        [(eq? kind (acp/client:content-kind session)) "a session"]
        [else "something Tuna does not know"])
      (if name (string-append ", " name) ""))))

(define (%own-question? q) (and (acp/client:form? q) (exists acp/client:field-companion (acp/client:form-fields q))))

;; Claude does not say which of its servers asks. Unsaid, a server's words
;; could pass for a question of Tuna's about a permission.
(define (%asker s q)
  (let ([asker (acp/client:question-session q)])
    (if (eq? asker s)
        (if (or (acp/client:permission? q) (%own-question? q))
            '()
            (list (chat/drawing:asker '() (string-append (acp/client:agent-title (acp/client:session-agent s)) " asks, for itself or a server it uses\n"))))
        (list (chat/drawing:asker '() (string-append (first-line (%subagent-title asker)) " asks\n"))))))

(define (%heading s q text)
  (append (%asker s q) (list (chat/drawing:header '() (ended-line (first-line text))))
    (if (string=? (after-first-line text) "") '() (list (chat/drawing:message '() (ended-line (after-first-line text)))))))

(define (%field-text f only? marks-optional?)
  (string-append
    (let ([said (filter values (list (acp/client:field-title f) (acp/client:field-description f)))])
      (cond [(pair? said) (joined said ": ")] [only? ""] [else (acp/client:field-name f)]))
    (if (and marks-optional? (not (acp/client:field-required? f))) " (optional)" "")))

(define (%default-words f) (let ([d (acp/client:field-default f)]) (cond [(string? d) d] [(number? d) (number->string d)] [else ""])))

(define (%asked f only? marks-optional?)
  (let* ([kind (acp/client:field-kind-of f)] [default (acp/client:field-default f)] [companion (and (acp/client:field-companion f) "")]
         [chosen? (lambda (v) (if (vector? default) (and (member v (vector->list default)) #t) (and default (equal? v default))))]
         [offers (map (lambda (c)
                        (chat/drawing:offer (first-line (acp/client:field-choice-title c)) (acp/client:field-choice-value c)
                          (and (acp/client:field-choice-description c) (one-line (acp/client:field-choice-description c) 300))
                          (acp/client:field-choice-preview c) (chosen? (acp/client:field-choice-value c))))
                      (acp/client:field-choices f))])
    (let-values ([(offers words)
                  (cond
                    [(memq kind (list (acp/client:field-kind one) (acp/client:field-kind several))) (values offers companion)]
                    [(eq? kind (acp/client:field-kind yes-no))
                     (values (list (chat/drawing:offer "Yes" #t #f #f (eq? default #t)) (chat/drawing:offer "No" #f #f #f (and (acp/client:field-begins? f) (eq? default #f)))) #f)]
                    [else (values '() (%default-words f))])])
      (chat/drawing:asked (acp/client:field-name f) (%field-text f only? marks-optional?) offers (eq? kind (acp/client:field-kind several)) words
        (not (acp/client:field-required? f))))))

(define (%decline-button) (chat/questions:answer-button '((value . decline)) "Decline"))

(define (%form s q)
  (let* ([fields (acp/client:form-fields q)] [marks-optional? (exists acp/client:field-required? fields)] [only? (and (pair? fields) (null? (cdr fields)))])
    (chat/questions:asking (%heading s q (acp/client:form-message q))
      (map (lambda (f) (%asked f only? marks-optional?)) fields) (%decline-button))))

(define %longest-address 2000)

;; Spaces, controls and characters that turn text round show another
;; address than the one that would open.
(define (%hiding? c) (or (char-whitespace? c) (memq (char-general-category c) '(Cc Cf Zl Zp Zs Co Cn Cs))))

(define (%shown-address url)
  (let ([text (apply string-append
                (map (lambda (c)
                       (if (%hiding? c)
                           (apply string-append (map (lambda (byte) (string-append "%" (if (fx< byte 16) "0" "") (string-upcase (number->string byte 16)))) (bytevector->u8-list (string->utf8 (string c)))))
                           (string c)))
                     (string->list (if (fx> (string-length url) %longest-address) (substring url 0 %longest-address) url))))])
    (if (fx> (string-length url) %longest-address) (string-append text "…") text)))

(define (%visit s q)
  (let* ([url (acp/client:visit-url q)] [host (browse-url:url-host url)] [plain? (and (fx<= (string-length url) %longest-address) (not (exists %hiding? (string->list url))))]
         [opens? (and host plain?)])
    (apply chat/drawing:question '()
      (append (%heading s q (acp/client:visit-message q))
        (list (chat/drawing:message '((code . #t)) (ended-line (%shown-address url))))
        (if host (list (chat/drawing:message '((key . host)) (string-append "Goes to " host "\n"))) '())
        (cond
          [(not host) (list (chat/drawing:notice '((level . warning)) "Tuna opens web addresses alone\n"))]
          [(not plain?) (list (chat/drawing:notice '((level . warning)) "Tuna does not open this address: it is made so that it cannot be read whole\n"))]
          [else '()])
        (list (apply chat/drawing:actions '()
                (append (if opens? (list (chat/questions:answer-button '((value . open)) "Open it") " ") '()) (list (%decline-button) "\n"))))))))

(define (question s q)
  (cond
    [(acp/client:form? q) (%form s q)]
    [(acp/client:visit? q) (%visit s q)]
    [else (%permission s q)]))

;; What is allowed is shown whole, since a command's second line may do
;; what its first does not say. What cannot be shown is a notice, which
;; also keeps the question from being answered outside the chat. A
;; subagent may work in another folder than the chat, where the same
;; command does something else.
(define (%permission s p)
  (let* ([asker (acp/client:question-session p)] [call (acp/client:permission-tool-call p)] [content (acp/client:tool-call-content call)]
         [folder (acp/client:session-directory asker)] [plan? (%plan? call)]
         [fields (if plan? (%without-plan (%unsaid-fields call)) (%unsaid-fields call))]
         [diffs (diffs call)] [edited (map acp/client:diff-path diffs)]
         [said? (lambda (path)
                  (or (string=? path "") (%ends-with-path? (acp/client:tool-call-title call) path)
                      (exists (lambda (field) (equal? (cdr field) path)) fields)))]
         [others (remp (lambda (path) (or (said? path) (member path edited))) (map car (acp/client:tool-call-locations call)))]
         [lines (append (if plan? '() (append (%unsaid-kind call) (filter string? content))) (map %field-line fields)
                        (if (string=? folder (acp/client:session-directory s)) '() (list (string-append "folder: " folder))))]
         [texts (append (map ended-line lines) (map %path-line others))]
         [omissions (map (lambda (o) (%omission-text s o)) (filter (lambda (part) (or (acp/client:omission? part) (acp/client:image? part))) content))])
    (apply chat/drawing:question '()
      (append
        (%asker s p)
        (list (chat/drawing:header '() (ended-line (acp/client:tool-call-title call))))
        (let ([text (and plan? (%plan-text call))])
          (if text (chat/drawing:markdown-blocks text (chat/drawing:text-state live) 'plan) '()))
        (if (null? texts) '() (list (chat/drawing:message '() (apply string-append texts))))
        (if (null? omissions)
            '()
            (list (chat/drawing:notice '((level . warning)) (ended-line (joined omissions "\n")))))
        (apply append
          (map (lambda (path diff)
                 (if (and (said? path) (null? (cdr diffs))) (list diff) (list (chat/drawing:message '() (%path-line path)) diff)))
               edited (%diff-datums diffs)))
        (list (chat/drawing:answers
                (list (cons 'key 'answers)
                      (cons 'answers
                            (map (lambda (o j)
                                   (list (cons 'label (acp/client:permission-option-name o))
                                         (cons 'key (%answer-key o))
                                         (cons 'value j)))
                                 (acp/client:permission-options p) (iota (length (acp/client:permission-options p)))))))
              (chat/drawing:actions '() (chat/questions:cancel-button '() "Cancel") "\n"))))))

(define (%plan-marker status)
  (cond
    [(eq? status (acp/client:plan-status completed)) "✓ "]
    [(eq? status (acp/client:plan-status in-progress)) "→ "]
    [else "○ "]))

(define (above s open-plan?)
  (let ([entries (acp/client:session-plan s)])
    (if (null? entries)
        '()
        (let* ([open? (open-plan? 'plan #t)]
               [done? (lambda (e) (eq? (acp/client:plan-entry-status e) (acp/client:plan-status completed)))]
               [numbered (map cons (iota (length entries)) entries)]
               [shown (if open?
                          numbered
                          (let ([next (find (lambda (n) (not (done? (cdr n)))) numbered)]) (if next (list next) '())))])
          (list
            (apply plan (list (cons 'key 'plan) (cons 'open open?))
              (chat/drawing:header '() "Plan"
                (chat/drawing:detail '() (string-append " · " (number->string (length (filter done? entries))) " of "
                                                (number->string (length entries)) " done"))
                "\n")
              (map (lambda (n)
                     (let ([status (acp/client:plan-entry-status (cdr n))])
                       (%plan-entry (list (cons 'key (car n)) (cons 'status status))
                         (%plan-marker status) (ended-line (acp/client:plan-entry-text (cdr n))))))
                   shown)))))))

(tables:set! chat/drawing:block-kinds plan)
(tables:set! web:stylesheets 'acp "acp.css")
(hooks:add! acp/client:activity-changed %replayed!)
