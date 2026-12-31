#!tuna
(plugin (activities-garmin page))
(import (activities-garmin sync) (activities-garmin requests) (activities-garmin key) (activities-garmin on-thread)
        (activities store) (activities text) (activities) (buffers) (document) (views) (modes) (keys) (layout) (commands) (ask)
        (browse-url) (options) (ui) (icons) (haml) (tables) (hooks) (timers) (web))

(define %self (current-owner))

(define %name "*Garmin*")
;; Another Tuna's syncing tells of itself only in the data.
(define %refresh-seconds 3)

(tables:define-table keymap "Keys in *Garmin*.")
(tables:define-table link-keys "Keys on the link to the page where a key is made.")
(hooks:define-hook mode-hook "Called in *Garmin* as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Garmin") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %trying? #f)
(define %timer #f)
(define %refreshing? #f)
(define %again? #f)

(define (%attribute node name) (document:node-attribute node name ""))

(define (%draw-page node view) (haml (:div.activities-garmin-page (views:draw-children view node))))
(define (%draw-line node view) (haml (:div ([class (%attribute node 'class)]) (views:draw-children view node))))
(define (%draw-icon node view)
  (haml (:span.activities-garmin-icon
          (icons:icon (document:node-attribute node 'icon 'loading) (%attribute node 'label)))))
(define (%draw-bar node view)
  (haml (:progress.activities-garmin-bar
          ([max (document:node-attribute node 'max 1)] [value (document:node-attribute node 'value 0)]
           [aria-label "Workouts fetched"]))))
(define (%draw-anchor node view)
  (haml (:a.ui-link ([href (%attribute node 'href)] [target "_blank"] [rel "noopener noreferrer"])
          (views:draw-children view node))))

(buffers:define-kind %page (content nodes) (draw %draw-page))
(buffers:define-kind %line (draw %draw-line))
(buffers:define-kind %icon (content atom) (inline) (draw %draw-icon))
(buffers:define-kind %bar (content atom) (draw %draw-bar))
(buffers:define-kind %anchor (inline) (draw %draw-anchor) (keymap link-keys))

(define (%page-buffer) (buffers:find %name))

;; ---- what the buttons do

(define (paste-key!)
  "Asks a key, has Garmin try it and keeps it when Garmin accepts it."
  (let* ([pasted (ask:password "Garmin API key: ")]
         [key (let trim ([from 0] [to (string-length pasted)])
                (cond
                  [(and (< from to) (char-whitespace? (string-ref pasted from))) (trim (+ from 1) to)]
                  [(and (< from to) (char-whitespace? (string-ref pasted (- to 1)))) (trim from (- to 1))]
                  [else (substring pasted from to)]))])
    (if (not (activities-garmin/key:usable? key))
        (ask:message "That is no Garmin key")
        (begin
          (set! %trying? #t)
          (refresh!)
          (let-values ([(kind text)
                        (activities-garmin/on-thread:after
                          (lambda () (activities-garmin/sync:try-key! key))
                          (lambda () (set! %trying? #f)))])
            (ask:message
              (case kind
                [(accepted) "Garmin accepted the key"]
                [(refused) "Garmin refused this key, so it is not kept"]
                [(wait) "Garmin asks to wait, so the key is not kept yet: paste it again later"]
                [else (format "The key is not kept: ~a" text)])))
          (refresh!)))))

(define (check!)
  (cond
    [(not (activities-garmin/key:kept?)) (ask:message "Tuna has no Garmin key yet: paste one first")]
    [else
     (let ([status (activities-garmin/sync:status)])
       (cond
         [(cdr (assq 'refused status)) (ask:message "Garmin refused the key: paste a new one first")]
         [(cdr (assq 'paused status)) (ask:message "Syncing is paused: go on first")]
         [else (activities-garmin/sync:check!) (refresh!)]))]))

(define (toggle-pause!)
  (activities-garmin/sync:set-paused! (not (cdr (assq 'paused (activities-garmin/sync:status)))))
  (refresh!))

(define (forget-key!)
  (when (ask:y-or-n? "Forget the Garmin key? Every workout stays. ")
    (activities-garmin/sync:forget-key!)
    (refresh!)))

(define (retry! id)
  (activities-garmin/sync:retry! id)
  (refresh!))

(define (open-key-page! client)
  (commands:run browse-url:open (activities-garmin/sync:key-page) client))

(define (%open-workout! recordings)
  (let ([activity (exists activities/store:recording-activity recordings)])
    (if activity
        (activities:open activity)
        (ask:message "This workout was deleted in Tuna"))))

(commands:define-command (%press [button (ui:pushed-button)])
  "Does what a button or a link of the page says."
  (let ([part (%attribute button 'part)] [client (web:current-client)])
    (case (string->symbol part)
      [(close) (commands:run layout:quit-view)]
      [(key) (paste-key!)]
      [(check) (check!)]
      [(pause) (toggle-pause!)]
      [(forget) (forget-key!)]
      [(retry) (retry! (document:node-attribute button 'activity #f))]
      [(open) (%open-workout! (document:node-attribute button 'recordings '()))]
      [(page) (open-key-page! client)])))

(ui:define-button %button %press)
(ui:define-link %link %press)

;; ---- drawing

(define (%text key class . content)
  (apply %line (list (cons 'key key) (cons 'class class)) (append content '("\n"))))

(define (%action part text . more)
  (%button (cons* (cons 'key part) (cons 'part part) more) text))

(define (%spaced items)
  (if (or (null? items) (null? (cdr items)))
      items
      (cons* (car items) " " (%spaced (cdr items)))))

(define (%buttons key . buttons)
  (apply %text key "activities-garmin-buttons" (%spaced buttons)))

(define (%state icon label key text)
  (%text key "activities-garmin-state" (%icon (list (cons 'icon icon) (cons 'label label))) " " text))

(define (%time seconds)
  (let ([at (time-utc->date (make-time 'time-utc 0 seconds))]
        [today (time-utc->date (current-time 'time-utc))]
        [hours (lambda (d) (format "~2,'0d:~2,'0d" (date-hour d) (date-minute d)))])
    (if (and (= (date-year at) (date-year today)) (= (date-month at) (date-month today)) (= (date-day at) (date-day today)))
        (hours at)
        (format "~a ~a, ~a" (date-day at) (vector-ref %months (- (date-month at) 1)) (hours at)))))

(define %months '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

;; Garmin's local start, yyyy-MM-dd HH:mm:ss.
(define (%day local)
  (or (and (>= (string-length local) 10)
           (let ([month (string->number (substring local 5 7))] [day (string->number (substring local 8 10))])
             (and month day (<= 1 month 12)
                  (format "~a ~a ~a" day (vector-ref %months (- month 1)) (substring local 0 4)))))
      "an unknown day"))

(define (%name-of entry)
  (let ([name (cdr (assq 'name entry))])
    (if (string=? name "") (activities/text:sport-name (cdr (assq 'sport entry))) name)))

(define (%about entry)
  (string-append (activities/text:sport-name (cdr (assq 'sport entry))) " · " (%day (cdr (assq 'local entry)))))

(define (%status-datum status)
  (let ([get (lambda (name) (cdr (assq name status)))])
    (cond
      [%trying? (%state 'loading "working" "state" "Trying the key…")]
      [(get 'refused)
       (%state 'error "failed" "state" "Garmin refused the key: it has expired or was deleted. Make a new one and paste it.")]
      [(get 'paused) (%state 'debug-pause "paused" "state" "Paused: Tuna checks no more until you go on.")]
      [(get 'wait-until)
       (%state 'warning "waiting" "state" (format "~a. Trying again at ~a." (get 'wait-text) (%time (get 'wait-until))))]
      [(eq? (get 'phase) 'list)
       (%state 'loading "working" "state"
         (if (get 'history-read) "Reading Garmin's list…" (format "Reading Garmin's list: ~:d so far…" (get 'listed))))]
      [(eq? (get 'phase) 'fetch) (%state 'loading "working" "state" "Fetching workouts, newest first…")]
      [(and (get 'history-read) (= 0 (get 'wanted))) (%state 'check "done" "state" "Up to date")]
      [else (%state 'loading "working" "state" "Waiting to go on")])))

(define (%times-datum status)
  (let ([last (cdr (assq 'last-check status))] [next (cdr (assq 'next-check status))])
    (%text "times" "activities-garmin-muted"
      (string-append (if last (format "Last checked ~a" (%time last)) "Not checked yet")
        (if next (format " · Next check ~a" (%time next)) "")))))

(define (%history-datum status)
  (let* ([get (lambda (name) (cdr (assq name status)))]
         [listed (get 'listed)] [fetched (+ (get 'held) (get 'deleted))])
    (if (= listed 0)
        '()
        (list
          (%text "progress" "activities-garmin-progress" (format "~:d of ~:d workouts fetched" fetched listed))
          (%bar (list (cons 'key "bar") (cons 'value fetched) (cons 'max listed)))
          (%text "counts" "activities-garmin-muted"
            (format "Garmin lists ~:d: ~:d in Tuna, ~:d deleted here, ~:d failed, ~:d to fetch."
              listed (get 'held) (get 'deleted) (get 'failed) (get 'wanted)))))))

(define %most-failures 50)

(define (%failures-datum failures count)
  (if (null? failures)
      '()
      (append
        (list (%text "failed-heading" "activities-garmin-section" (format "Failed (~:d)" count)))
        (apply append
          (map (lambda (entry)
                 (let ([id (cdr (assq 'id entry))])
                   (list
                     (%text (format "failed-~a" id) "activities-garmin-row"
                       (%name-of entry) " " (format "· ~a" (%day (cdr (assq 'local entry)))) " "
                       (%button (list (cons 'key (format "retry-~a" id)) (cons 'part "retry") (cons 'activity id)) "Try again"))
                     (%text (format "reason-~a" id) "activities-garmin-muted" (cdr (assq 'reason entry))))))
            (if (> count %most-failures) (list-head failures %most-failures) failures)))
        (if (> count %most-failures)
            (list (%text "more-failed" "activities-garmin-muted" (format "and ~:d more" (- count %most-failures))))
            '())
        (list (%buttons "retry" (%action "retry" "Try all again  t"))))))

(define (%arrived-datum arrived)
  (if (null? arrived)
      '()
      (cons (%text "arrived-heading" "activities-garmin-section" "Arrived lately")
        (map (lambda (entry)
               (let ([id (cdr (assq 'id entry))])
                 (%text (format "arrived-~a" id) "activities-garmin-row"
                   (%link (list (cons 'key (format "open-~a" id)) (cons 'part "open")
                                (cons 'recordings (cdr (assq 'recordings entry))))
                     (%name-of entry))
                   " " (format "· ~a" (%about entry)))))
          arrived))))

(define (%anchor-datum text)
  (%anchor (list (cons 'key "page") (cons 'part "page") (cons 'href (activities-garmin/sync:key-page))) text))

(define (%no-key-datum)
  (list
    (%text "about" "activities-garmin-about"
      "Tuna brings your workouts from Garmin Connect by itself: every one Garmin lists, then each new one as it arrives.")
    (%text "step-1" "activities-garmin-step"
      "1. Make a key on Garmin Connect's Personal API page, and choose to keep it for one year.")
    (%text "open" "activities-garmin-open" (%anchor-datum "Open the key page") " (o)")
    (%text "step-2" "activities-garmin-step" "2. Garmin shows the key once: copy it, press k here, and paste it.")
    (%buttons "buttons" (%action "key" "Paste the key  k"))
    (if %trying? (%state 'loading "working" "state" "Trying the key…") "")))

(define (%keyed-datum status)
  (let ([get (lambda (name) (cdr (assq name status)))])
    (append
      (list (%status-datum status) (%times-datum status))
      (cond
        [(get 'refused)
         (list (%text "open" "activities-garmin-open" (%anchor-datum "Make a new key on Garmin Connect") " (o)")
           (%buttons "buttons" (%action "key" "Paste the new key  k") (%action "forget" "Forget the key  D")))]
        [else
         (list (%buttons "buttons" (%action "check" "Check now  g")
                 (%action "pause" (if (get 'paused) "Go on  P" "Pause  P"))
                 (%action "key" "Replace the key  k") (%action "forget" "Forget the key  D")))])
      (%history-datum status)
      (%failures-datum (get 'failures) (get 'failed))
      (%arrived-datum (get 'arrived)))))

(define (%page-datum status)
  (apply %page (list (cons 'key "page"))
    (remp string?
      (append
        (list (%text "close" "activities-garmin-close" (%action "close" "Close  q"))
          (%text "title" "activities-garmin-title" "Garmin Connect"))
        (if (cdr (assq 'key status)) (%keyed-datum status) (%no-key-datum))))))

;; ---- the buffer

(define (%node-at v)
  (let ([token (document:token (buffers:document (views:buffer v)) (views:point v))])
    (and (document:node? token) token)))

(define (%stop? token) (and (document:node? token) (document:node-attribute token 'part #f)))

(define (%position b keep?)
  (let ([doc (buffers:document b)])
    (let loop ([p 0])
      (let ([token (document:token doc p)])
        (cond
          [(eof-object? token) #f]
          [(and (document:node? token) (keep? token)) p]
          [else (loop (+ p 1))])))))

(define (%first-stop b)
  (or (%position b (lambda (node) (member (%attribute node 'part) '("key" "check"))))
      (%position b %stop?)
      0))

(define (step! v n)
  "Moves point of V to the button or link N on."
  (let ([doc (buffers:document (views:buffer v))])
    (let loop ([p (+ (views:point v) (if (> n 0) 1 -1))] [left (abs n)])
      (let ([token (and (>= p 0) (document:token doc p))])
        (when (and token (not (eof-object? token)) (> left 0))
          (cond
            [(%stop? token)
             (views:set-point! v p)
             (loop (+ p (if (> n 0) 1 -1)) (- left 1))]
            [else (loop (+ p (if (> n 0) 1 -1)) left)]))))))

(define (%draw! status)
  (let ([b (%page-buffer)])
    (when b
      (let ([places (map (lambda (v) (let ([node (%node-at v)]) (cons v (and node (%attribute node 'key)))))
                      (views:showing b))]
            [datum (%page-datum status)])
        (buffers:with-read-only-inhibited b
          (buffers:reconcile! b (document:token (buffers:document b) 0) (list datum)))
        (for-each
          (lambda (place)
            (let* ([v (car place)]
                   [key (cdr place)]
                   [position (or (and key (not (equal? key ""))
                                      (%position b (lambda (node) (equal? key (%attribute node 'key)))))
                                 (%first-stop b))])
              (unless (eqv? position (views:point v)) (views:set-point! v position))))
          places)))))

(define (refresh!)
  "Draws the page again from how the syncing stands, in a task of its own."
  (when (%page-buffer)
    (if %refreshing?
        (set! %again? #t)
        (begin
          (set! %refreshing? #t)
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (activities-garmin/on-thread:after
                    (lambda ()
                      (let loop ()
                        (set! %again? #f)
                        (%draw! (activities-garmin/sync:status))
                        (when %again? (loop))))
                    (lambda () (set! %refreshing? #f))))))))))) 

(define (%tick)
  (let ([b (%page-buffer)])
    (cond
      [(and b (pair? (views:showing b))) (refresh!)]
      [%timer (timers:cancel! %timer) (set! %timer #f)])))

(define (%watch!)
  (unless %timer
    (set! %timer (call-as-owner %self (lambda () (timers:run-after %refresh-seconds %tick %refresh-seconds))))))

(define (%make-buffer!)
  (let ([b (buffers:make %name (%page (list (cons 'key "page"))))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    ;; A key pasted at the page itself, and not at the prompt, would go on the
    ;; kill ring, which is kept on disk.
    (buffers:with-buffer b (options:set-local! keys:secret? #t))
    b))

(define (show!)
  "Shows the page, in the selected view."
  (let* ([b (or (%page-buffer) (call-as-owner %self %make-buffer!))]
         [shown (layout:reuse-view b)])
    (if shown (layout:select! shown) (layout:switch-to-buffer b))
    (%draw! (activities-garmin/sync:status))
    (let ([v (layout:selected-view)])
      (when (eq? (views:buffer v) b)
        (views:set-point! v (%first-stop b))))
    (%watch!)))

(define (%changed)
  (let ([b (%page-buffer)])
    (when (and b (pair? (views:showing b)))
      (refresh!))))

(keys:bind! link-keys "RET" %press)
(hooks:add! activities-garmin/sync:state-changed %changed)
(hooks:add! activities/store:changed (lambda (ids) (%changed)))
(tables:set! web:stylesheets 'activities-garmin "page.css")
