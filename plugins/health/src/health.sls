#!tuna
(plugin health)
(import (health data) (health overview) (health measure) (health pairing) (health parts) (health series) (health days)
        (health measures) (health store) (health receiver) (health text)
        (buffers) (commands) (haml) (hooks) (keys) (layout) (layout-tabs) (mode-icons) (modes) (options) (saved) (tables) (ui) (views) (web))

(options:define-option units 'metric (lambda (v) (and (memq v '(metric imperial)) #t))
  "metric for kilometres, kilograms and degrees Celsius, imperial for miles, pounds and Fahrenheit."
  (lambda (v) (%changed)))

(define %overview-name "*Health*")

(tables:define-table overview-keymap "Keys in the overview of health.")

(tables:define-table measure-keymap "Keys on the page of a health measurement.")

(hooks:define-hook overview-mode-hook "Called in the overview of health as its mode is set.")

(hooks:define-hook measure-mode-hook "Called in the page of a health measurement as its mode is set.")

(modes:define-major-mode overview-mode (parent modes:special) (lighter "Health") (keymap overview-keymap) (hook overview-mode-hook)
  (plugin-only #t))

(modes:define-major-mode measure-mode (parent modes:special) (lighter "Health measurement") (keymap measure-keymap)
  (hook measure-mode-hook) (plugin-only #t))

(saved:define-saved %overview-span 'year (lambda (v) (and (memq v '(month year five all)) #t)))

(saved:define-saved %measure-span 'year (lambda (v) (and (memq v (map car spans)) #t)))

;; AT is a day the span holds, or #f for the newest, and END the day spans
;; are counted back from, or #f for today. GENERATION counts the drawings
;; asked for, since a later one may be drawn first.
(define-record-type %page
  (sealed #t)
  (fields type (mutable at) (mutable end) (mutable generation)))

(define %pages (make-weak-eq-hashtable))

(define (%page-for b) (and b (eq-hashtable-ref %pages b #f)))

(define (%page-of who b)
  (or (%page-for b) (assertion-violation who "not a page of health" b)))

(define (%imperial?) (eq? (units) 'imperial))

(define (%all) (filter (lambda (b) (%page-for b)) (buffers:all)))

(define (%point-on-strip! b name)
  (let* ([positions (health/overview:strip-positions b)]
         [p (or (find (lambda (p) (equal? (health/overview:strip-name b p) name)) positions) (and (pair? positions) (car positions)))])
    (when p (for-each (lambda (view) (views:set-point! view p)) (views:showing b)))))

(define (%strip-at view)
  (let* ([b (views:buffer view)] [at (views:point view)])
    (and at
         (let loop ([positions (health/overview:strip-positions b)] [last #f])
           (if (and (pair? positions) (<= (car positions) at))
               (loop (cdr positions) (car positions))
               last)))))

(define (%draw! b)
  (let ([page (%page-for b)])
    (when (and page (buffers:live? b))
      (%page-generation-set! page (+ 1 (%page-generation page)))
      (let* ([generation (%page-generation page)]
             [book (health/data:read! (%imperial?))]
             [now (today)]
             [current? (lambda () (and (buffers:live? b) (= generation (%page-generation page))))])
        (when (current?)
          (let ([at (or (%page-at page) now)])
            (if (%page-type page)
                (let ([entry (health/data:entry book (%page-type page))])
                  (when entry
                    (let ([newest (point-day (car (last-pair (health/data:entry-points entry))))])
                      (health/measure:fill! b book (%page-type page) (%measure-span)
                        (if (%page-at page) (min (%page-at page) newest) newest) (%page-end page) now current?))))
                (let ([shown (let ([views (views:showing b)])
                               (and (pair? views)
                                    (let ([p (%strip-at (car views))]) (and p (health/overview:strip-name b p)))))])
                  (health/overview:fill! b book (%overview-span) at now)
                  (%point-on-strip! b shown)))))))))

;; A delivery comes many times a second while a phone sends its history,
;; and a page follows the last one.
(define %follower #f)
(define %again? #f)

(define (%changed)
  (health/data:forget!)
  (set! %again? #t)
  (unless (and %follower (not (eq? (task-state %follower) 'done)))
    (set! %follower
      (spawn-task
        (lambda (restore)
          (let loop ()
            (when %again?
              (set! %again? #f)
              (for-each %draw! (%all))
              (health/pairing:refresh!)
              (loop))))))))

(define (%open-buffer! b)
  (layout:switch-to-buffer b)
  (%draw! b))

(define (%overview-buffer)
  (or (buffers:find %overview-name)
      (let ([b (health/overview:make %overview-name)])
        (eq-hashtable-set! %pages b (make-%page #f #f #f 0))
        (buffers:set-silent! b #t)
        (modes:set-major-mode overview-mode b)
        (buffers:set-read-only! b #t)
        b)))

(define (%measure-buffer name at)
  "Returns the page of the type NAME, to show the time around AT, or its newest where AT is #f."
  (let* ([title (measure-label (measure-of name #f #t (%imperial?)))]
         [buffer-name (string-append "*Health: " title "*")]
         [b (or (buffers:find buffer-name)
                (let ([b (health/measure:make buffer-name name title)])
                  (eq-hashtable-set! %pages b (make-%page name #f #f 0))
                  (buffers:set-silent! b #t)
                  (modes:set-major-mode measure-mode b)
                  (buffers:set-read-only! b #t)
                  b))])
    (%page-at-set! (%page-for b) at)
    (%page-end-set! (%page-for b) #f)
    b))

(commands:define-command (show)
  "Shows every health measurement over one timeline."
  (%open-buffer! (%overview-buffer)))

(commands:define-command (pair-phone)
  "Shows how to pair a phone, making a secret for one if none waits."
  (health/pairing:show!))

(define (%overview?) (let ([page (%page-for (buffers:current))]) (and page (not (%page-type page)))))

(define (%set-span! span)
  (let ([b (buffers:current)])
    (cond
      [(%overview?)
       (when (memq span '(month year five all))
         (saved:set! %overview-span span)
         (%draw! b))]
      [else
       (%page-of 'health b)
       (saved:set! %measure-span span)
       (%draw! b)])))

(commands:define-command (day) "Shows one day of the measurement." (%set-span! 'day))
(commands:define-command (week) "Shows a week of the measurement." (%set-span! 'week))
(commands:define-command (month) "Shows a month of the page." (%set-span! 'month))
(commands:define-command (year) "Shows a year of the page." (%set-span! 'year))
(commands:define-command (five-years) "Shows five years of the page." (%set-span! 'five))
(commands:define-command (all-time) "Shows all there is on the page." (%set-span! 'all))

(define (%step! way)
  (let* ([b (buffers:current)] [page (%page-of 'health b)] [now (today)]
         [book (health/data:read! (%imperial?))]
         [to (if (%page-type page)
                 (let* ([entry (health/data:entry book (%page-type page))]
                        [newest (and entry (point-day (car (last-pair (health/data:entry-points entry)))))])
                   (and entry
                        (health/measure:filled? b)
                        (health/measure:stepped b (min (or (%page-at page) newest) newest) way (%page-end page) now)))
                 (let ([first (fold-left (lambda (first e) (min first (point-day (car (health/data:entry-points e)))))
                                now (health/data:book-entries book))])
                   (span-step (%overview-span) (or (%page-at page) now) way #f first now)))])
    (when to
      (%page-at-set! page (car to))
      (%page-end-set! page (cdr to))
      (%draw! b))))

(commands:define-command (earlier) "Shows the time before." (%step! -1))

(commands:define-command (later) "Shows the time after." (%step! 1))

(define (%move-strip! by)
  (let* ([view (views:current)] [b (views:buffer view)] [positions (health/overview:strip-positions b)] [at (%strip-at view)])
    (when (pair? positions)
      (let* ([all (list->vector positions)]
             [i (or (let loop ([i 0]) (cond [(= i (vector-length all)) #f] [(eqv? (vector-ref all i) at) i] [else (loop (+ i 1))])) 0)])
        (let ([to (max 0 (min (- (vector-length all) 1) (+ i by)))])
          (views:set-point! view (vector-ref all to))
          ;; The least move that shows the first strip leaves the head above
          ;; the view.
          (when (= to 0) (views:place! view 0 (views:edge start))))))))

(commands:define-command (next-strip) "Moves to the next measurement." (%move-strip! 1))

(commands:define-command (previous-strip) "Moves to the measurement before." (%move-strip! -1))

(define (%open-measure! name day span)
  (when span (saved:set! %measure-span span))
  (%open-buffer! (%measure-buffer name day)))

(commands:define-command (open)
  "Shows the measurement at point."
  (let* ([view (views:current)] [b (views:buffer view)] [p (%strip-at view)])
    (when p
      (%open-measure! (health/overview:strip-name b p) (%page-at (%page-of 'health:open b)) (and (memq (%overview-span) '(month year five all)) (%overview-span))))))

(commands:define-command (refresh)
  "Reads the health data again. Pages follow what arrives by themselves."
  (health/data:forget!)
  (if (%page-for (buffers:current))
      (%draw! (buffers:current))
      (health/pairing:refresh!)))

(define (%split part)
  (let loop ([i 0])
    (cond
      [(= i (string-length part)) (values part "")]
      [(char=? (string-ref part i) #\:) (values (substring part 0 i) (substring part (+ i 1) (string-length part)))]
      [else (loop (+ i 1))])))

(commands:define-command (%click [event (keys:command-event)])
  "Does what was clicked."
  ;; The click may be in a view that is not selected, and what it asks for
  ;; is asked of that view.
  (layout:select! (views:posn-view (keys:event-start event)))
  (let-values ([(what rest) (%split (views:posn-part (keys:event-start event)))])
    (cond
      [(string=? what "span") (%set-span! (string->symbol rest))]
      [(string=? what "back") (%step! -1)]
      [(string=? what "forward") (%step! 1)]
      [(string=? what "pair") (health/pairing:show!)]
      [(string=? what "open")
       (let ([page (%page-for (buffers:current))])
         (%open-measure! rest (%page-at page) (%overview-span)))]
      [(string=? what "go")
       (let-values ([(span day) (%split rest)])
         (let ([page (%page-of 'health (buffers:current))] [day (string->number day)])
           (saved:set! %measure-span (string->symbol span))
           (%page-at-set! page day)
           ;; A year is clicked by its number, and is then the calendar's.
           (%page-end-set! page (and (string=? span "year") (- (year-start (+ (day-year day) 1)) 1)))
           (%draw! (buffers:current))))])))

(define (%bind-click! keymap)
  (for-each (lambda (key) (keys:bind! keymap key %click)) '("<mouse-1>" "<double-mouse-1>"))
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>")))

(define (%time-shown view)
  (let* ([b (views:buffer view)] [page (%page-for b)])
    (and page
         (let ([label (if (%page-type page) (health/measure:label b) (health/overview:label b))])
           (and label (not (string=? label "")) label)))))

(define (%set-local-options)
  (options:set-local! buffers:revert-function refresh views:cursor-visible #f views:hand-scroll-moves-point #f
    views:position-description %time-shown layout-tabs:icon 'pulse))

(define (%killed b)
  (when (%page-for b)
    (if (%page-type (%page-for b)) (health/measure:forget! b) (health/overview:forget! b))
    (eq-hashtable-delete! %pages b)))

(hooks:add! health/store:changed %changed)
(hooks:add! overview-mode-hook %set-local-options)
(hooks:add! measure-mode-hook %set-local-options)
(hooks:add! health/pairing:mode-hook (lambda () (options:set-local! buffers:revert-function refresh)))
(hooks:add! buffers:killed %killed)
(tables:set! mode-icons:icons overview-mode '(interface pulse))
(tables:set! mode-icons:icons measure-mode '(interface pulse))
(tables:set! web:stylesheets 'health "health/health.css")
(tables:set! web:scripts 'health "health/page.js")
(keys:bind! overview-keymap "n" next-strip)
(keys:bind! overview-keymap "p" previous-strip)
(keys:bind! overview-keymap "RET" open)
(keys:bind! overview-keymap "P" pair-phone)
(for-each (lambda (keymap)
            (keys:bind! keymap "m" month)
            (keys:bind! keymap "y" year)
            (keys:bind! keymap "5" five-years)
            (keys:bind! keymap "a" all-time)
            (keys:bind! keymap "b" earlier)
            (keys:bind! keymap "f" later))
  (list overview-keymap measure-keymap))
(keys:bind! measure-keymap "d" day)
(keys:bind! measure-keymap "w" week)
(%bind-click! health/overview:click-keymap)
(%bind-click! health/measure:click-keymap)
(for-each (lambda (command) (tables:set! commands:command-modes command (list overview-mode))) (list next-strip previous-strip open))
(for-each (lambda (command) (tables:set! commands:command-modes command (list overview-mode measure-mode)))
  (list month year five-years all-time earlier later))
(for-each (lambda (command) (tables:set! commands:command-modes command (list measure-mode))) (list day week))
(tables:set! commands:command-modes refresh (list overview-mode measure-mode health/pairing:mode))
(for-each (lambda (command) (tables:set! commands:command-modes command #t)) (list show pair-phone))
(tables:set! commands:command-modes %click '())
