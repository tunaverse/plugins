#!tuna
(plugin (houses look))
(import (hooks) (houses city) (houses county) (houses helpers) (houses store) (houses zillow))

(hooks:define-hook progressed "Called on the main thread as a look or a county fetch goes on, at most once per batch.")

(hooks:define-hook finished "Called on the main thread with the outcome of a look or a county fetch when it ends.")

;; found, new, different and gone count homes, and are #f when Zillow was
;; not asked or could not answer. whole? says Zillow returned every home
;; that matches. failures holds a message for each part that failed.
(define-record-type (outcome %make-outcome outcome?)
  (sealed #t)
  (fields found new different gone whole? failures))

(define %mutex (make-mutex))
(define %task #f)
(define %stage #f)
(define %noticed? #f)

(define (running)
  "Returns what the look or county fetch going on is doing, or #f when none is."
  (with-mutex %mutex %stage))

(define (%stage! stage)
  (when (with-mutex %mutex
          (and (not (equal? stage %stage))
               (begin (set! %stage stage) (not %noticed?))
               (begin (set! %noticed? #t) #t)))
    (spawn-task
      (lambda (restore)
        (with-mutex %mutex (set! %noticed? #f))
        (progressed)))))

(define (%attempt thunk)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (reason c)])
    (thunk)
    #f))

(define (%today)
  (div (time-second (current-time 'time-utc)) 86400))

(define (%without table zpids)
  (remp (lambda (zpid) (hashtable-contains? table zpid)) zpids))

(define (%set zpids)
  (let ([table (make-eqv-hashtable)])
    (for-each (lambda (zpid) (hashtable-set! table zpid #t)) zpids)
    table))

;; A reply that did not hold every match says nothing of the homes it left
;; out. What did come is recorded before Zillow's refusal is raised.
(define (%ask! search filter zpids stage found-facts missing-facts)
  (%stage! stage)
  (let-values ([(listings whole? failure)
                (houses/zillow:fetch search (lambda (n) (%stage! (format "~a: ~a homes" stage n))) filter)])
    (let* ([found (%set (map houses/zillow:listing-zpid listings))]
           [facts (apply append
                    (map (lambda (zpid)
                           (cond
                             [(hashtable-contains? found zpid) (found-facts zpid)]
                             [whole? (missing-facts zpid)]
                             [else '()]))
                      zpids))])
      (unless (null? facts) (houses/store:learn! 'zillow facts))
      (when failure (errorf 'houses "~a" failure))
      (values found whole?))))

(define (%ask-changing! search zpids)
  (for-each
    (lambda (fact)
      (%ask! search (cdr fact) zpids (format "Asking Zillow: ~a" (car fact))
        (lambda (zpid) (list (list zpid (car fact) "yes")))
        (lambda (zpid) (list (list zpid (car fact) "no")))))
    houses/zillow:changing-facts))

;; Zillow says only that a home was listed within a range of days, so its
;; listing date is known to a range too.
(define (%ask-days! search zpids)
  (let ([today (%today)]
        [asked (houses/store:learned 'listed-asked)])
    (let loop ([bands houses/zillow:day-bands]
               [lacking (%without asked (%without (houses/store:learned 'listed-before) zpids))])
      (unless (null? lacking)
        (if (null? bands)
            (houses/store:learn! 'zillow (map (lambda (zpid) (list zpid 'listed-asked "yes")) lacking))
            (let ([from (caar bands)] [to (cdar bands)])
              (let-values ([(found whole?)
                            (%ask! search (houses/zillow:days-filter from to) lacking "Asking Zillow: days listed"
                              (lambda (zpid)
                                (list (list zpid 'listed-before (- today from))
                                  (list zpid 'listed-within (and to (- to from)))))
                              (lambda (zpid) '()))])
                (when whole?
                  (loop (cdr bands) (remp (lambda (zpid) (hashtable-contains? found zpid)) lacking))))))))))

(define (%oldest zpids)
  (let ([before (houses/store:learned 'listed-before)]
        [within (houses/store:learned 'listed-within)]
        [today (%today)])
    (fold-left
      (lambda (most zpid)
        (let ([last (hashtable-ref before zpid #f)] [width (hashtable-ref within zpid #f)])
          (and most last width (max most (+ (- today last) width)))))
      0 zpids)))

;; A filter whose answer does not change is asked only for the homes not yet
;; asked of, which a limit on days listed narrows to when they are new.
(define (%limited filter lacking)
  (let ([oldest (%oldest lacking)])
    (if (and oldest (< oldest 90))
        (append filter (houses/zillow:days-filter 0 (+ oldest 1)))
        filter)))

(define (%ask-listed! search zpids facts missing)
  (for-each
    (lambda (fact)
      (let* ([name (car fact)]
             [lacking (%without (houses/store:learned name) zpids)])
        (unless (null? lacking)
          (%ask! search (%limited (cdr fact) lacking) lacking (format "Asking Zillow: ~a" name)
            (lambda (zpid) (list (list zpid name "yes")))
            (lambda (zpid) (list (list zpid name missing)))))))
    facts))

(define (%ask-drive! search zpids)
  (let ([place (houses/zillow:commute-to)])
    (when place
      (let* ([text (format "~a,~a" (car place) (cdr place))]
             [places (houses/store:learned 'drive-place)]
             [lacking (remp (lambda (zpid) (equal? text (hashtable-ref places zpid #f))) zpids)])
        (let loop ([minutes houses/zillow:commute-minutes] [lacking lacking])
          (define (facts n) (lambda (zpid) (list (list zpid 'drive n) (list zpid 'drive-place text))))
          (unless (null? lacking)
            (let-values ([(found whole?)
                          (%ask! search
                            (%limited (houses/zillow:commute-filter place (car minutes)) lacking)
                            lacking "Asking Zillow: drive time" (facts (car minutes))
                            ;; Past the longest asked is kept as one minute more.
                            (if (null? (cdr minutes)) (facts (+ (car minutes) 1)) (lambda (zpid) '())))])
              (when (and whole? (pair? (cdr minutes)))
                (loop (cdr minutes) (remp (lambda (zpid) (hashtable-contains? found zpid)) lacking))))))))))

(define (%ask-zillow! search zpids)
  (%ask-changing! search zpids)
  (%ask-days! search zpids)
  (%ask-listed! search zpids houses/zillow:listed-facts "no")
  (%ask-listed! search zpids houses/zillow:word-facts #f)
  (%ask-drive! search zpids))

(define (%matched zpids)
  (let ([wanted (%set zpids)])
    (filter (lambda (home)
              (and (hashtable-contains? wanted (houses/store:home-zpid home))
                   (houses/county:facts? (houses/store:home-facts home))))
      (houses/store:homes))))

;; The city holds no permits of a home outside its zoning, where an empty
;; answer would read as none taken out.
(define (%ask-permits! zpids)
  (%stage! "Asking the city: permits")
  (let ([parcels (let ([zones (houses/store:learned 'zone)])
                   (map (lambda (home) (houses/county:facts-parcel (houses/store:home-facts home)))
                     (filter (lambda (home) (hashtable-ref zones (houses/store:home-zpid home) #f))
                       (%matched zpids))))])
    (unless (null? parcels)
      (houses/store:save-permits! parcels (houses/city:permits parcels)))))

;; The city redraws its layers seldom.
(define (%stale? file)
  (or (not (file-exists? file))
      (> (- (time-second (current-time 'time-utc)) (time-second (file-modification-time file)))
         (* 30 86400))))

(define (%layer-fact name properties)
  (define (text key) (cond [(and properties (assoc key properties)) => (lambda (p) (and (string? (cdr p)) (cdr p)))] [else #f]))
  (case name
    [(flood)
     (let ([zone (text "FloodZone")])
       (cond [(not properties) "none"] [(equal? zone "100 Year") "100-year"] [(equal? zone "500 Year") "500-year"] [else zone]))]
    [else
     (let ([code (text "ZoneCode")] [kind (text "ZoneGen")])
       (cond [(and code kind) (string-append code " " kind)] [else (or code kind)]))]))

(define (%ask-layers! zpids)
  (for-each
    (lambda (name fact)
      (let ([fetched? (%stale? (houses/city:layer-file name))])
        (when fetched?
          (%stage! (format "Asking the city: ~a" name))
          (houses/city:fetch-layer! name))
        (let ([shape (houses/city:layer name)]
              [known (if fetched? (make-eqv-hashtable) (houses/store:learned fact))]
              [wanted (%set zpids)])
          (houses/store:learn! 'city
            (fold-left
              (lambda (facts home)
                (let ([zpid (houses/store:home-zpid home)] [place (houses/store:home-place home)])
                  (if (and place (hashtable-contains? wanted zpid) (not (hashtable-contains? known zpid)))
                      (cons (list zpid fact (%layer-fact name (shape (car place) (cdr place)))) facts)
                      facts)))
              '() (houses/store:homes))))))
    '(flood zoning)
    '(flood zone)))

(define (%copy-photos! listings)
  (define failed 0)
  (define why #f)
  (let* ([copied (houses/store:learned 'photo)]
         [wanted (filter (lambda (listing)
                           (let ([url (houses/zillow:listing-photo listing)])
                             (and url (not (equal? url (hashtable-ref copied (houses/zillow:listing-zpid listing) #f))))))
                   listings)]
         [n (length wanted)])
    (let loop ([wanted wanted] [i 1])
      (unless (null? wanted)
        (%stage! (format "Copying photos: ~a of ~a" i n))
        (guard (c [(not (or (cancelled? c) (warning-only? c)))
                   (set! failed (+ failed 1))
                   (set! why (reason c))])
          (let ([url (houses/zillow:listing-photo (car wanted))])
            (houses/store:save-photo! (houses/zillow:listing-zpid (car wanted)) url (houses/zillow:fetch-photo url))))
        (loop (cdr wanted) (+ i 1))))
    (when (< failed n) (houses/store:announce!))
    (when (> failed 0)
      (errorf 'houses "~a of ~a photos could not be copied: ~a" failed n why))))

(define (%fetch-county!)
  (%stage! "Downloading the county file")
  (houses/county:fetch!
    (lambda (what a b)
      (case what
        [(download)
         (%stage! (if b
                      (format "Downloading the county file: ~a of ~a MB" (div a 1000000) (div b 1000000))
                      (format "Downloading the county file: ~a MB" (div a 1000000))))]
        [(build) (%stage! (format "Reading the county file: ~a" a))])))
  (houses/store:announce!))

;; %task is cleared before the finished hook runs, so that what it calls can
;; start another.
(define (%start! stage work)
  (with-mutex %mutex
    (and (not %task)
         (begin
           (set! %stage stage)
           (set! %task
             (fork-task
               (lambda (restore)
                 (let ([outcome
                        (dynamic-wind
                          void
                          work
                          (lambda ()
                            (with-mutex %mutex
                              (set! %task #f)
                              (set! %stage #f))))])
                   (spawn-task (lambda (restore) (finished outcome)))
                   outcome))))
           %task))))

(define (learn-home! home)
  "Asks Zillow, on a thread of its own, how HOME's Zestimate changed and for its account of it, unless both are known."
  (unless (assq 'zestimate-report (houses/store:home-learned home))
    (let ([zpid (houses/store:home-zpid home)]
          [address (format "~a, ~a, ~a ~a" (houses/store:home-address home) (houses/store:home-city home)
                     (or (houses/store:home-state home) "") (or (houses/store:home-zip home) ""))])
      (fork-task
        (lambda (restore)
          (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
            (houses/store:learn! 'zillow
              (list (list zpid 'zestimate-history (houses/zillow:zestimate-history address))
                    (list zpid 'zestimate-report (houses/zillow:zestimate-report address))))))))))

(define (look!)
  "Starts a look on a thread of its own: asks Zillow for the homes the options search for, saves them, and fetches the county file if there is none. Returns the task, whose value is the outcome, or #f when a look or a county fetch is going on."
  (let ([search (houses/zillow:current-search)])
    (%start! "Asking Zillow"
      (lambda ()
        (let* ([found #f]
               [tally (list #f #f #f)]
               [whole? #f]
               [listings '()]
               [search-failure #f]
               [zillow-failure
                (%attempt
                  (lambda ()
                    (let-values ([(came all? failure)
                                  (houses/zillow:fetch search
                                    (lambda (n) (%stage! (format "Asking Zillow: ~a homes" n))))])
                      (set! search-failure failure)
                      (unless (and failure (null? came))
                        (let-values ([(new different gone) (houses/store:record-look! search came all?)])
                          (set! listings came)
                          (set! found (length came))
                          (set! tally (list new different gone))
                          (set! whole? all?))))))]
               [county-failure (and (not (houses/county:ready?)) (%attempt %fetch-county!))]
               [zpids (map houses/zillow:listing-zpid listings)]
               ;; Once Zillow or the city has refused, it is not asked again
               ;; by this look.
               [facts-failure
                (and (pair? zpids) (not search-failure)
                     (%attempt (lambda () (%ask-zillow! search zpids))))]
               [city-failure
                (and (pair? zpids)
                     (%attempt (lambda () (%ask-layers! zpids) (%ask-permits! zpids))))]
               [photo-failure
                (and (pair? zpids) (not search-failure) (not facts-failure)
                     (%attempt (lambda () (%copy-photos! listings))))])
          (%make-outcome found (car tally) (cadr tally) (caddr tally) whole?
            (filter values (list search-failure zillow-failure county-failure facts-failure city-failure photo-failure))))))))

(define (fetch-county!)
  "Starts fetching a new county file on a thread of its own. Returns the task, whose value is the outcome, or #f when a look or a county fetch is going on."
  (%start! "Downloading the county file"
    (lambda ()
      (let ([failure (%attempt %fetch-county!)])
        (%make-outcome #f #f #f #f #f (if failure (list failure) '()))))))
