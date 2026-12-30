#!tuna
(plugin training)
(import (training model) (training figures) (activities store) (activities text) (activities page) (activities importing)
        (buffers) (views) (document) (layout) (commands) (keys) (modes) (ui) (ask) (hooks) (options) (tables))

(define %name "*Training*")

(define %weeks-shown 8)
(define %workouts-shown 30)

(tables:define-table keymap "Keys in the list of training.")
(hooks:define-hook mode-hook "Called in the list of training when its mode is set.")
(modes:define-major-mode mode (parent ui:section-mode) (lighter "Training") (keymap keymap) (hook mode-hook) (plugin-only #t))

(buffers:define-kind %body (content nodes))
(buffers:define-kind %line)

(define (%get alist key) (cdr (assq key alist)))

(define (%buffer)
  (let ([b (buffers:find %name)]) (and b (eq? mode (modes:major-mode b)) b)))

;; ---- words

(define %month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (%date-word date)
  (let ([year (substring date 0 4)] [month (string->number (substring date 5 7) 10)]
        [day (string->number (substring date 8 10) 10)])
    (string-append (format "~a ~a" day (vector-ref %month-names (- month 1)))
      (if (string=? year (substring (training/model:today) 0 4)) "" (string-append " " year)))))

(define (%weekday-word date)
  (vector-ref '#("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat") (mod (+ (date->day date) 4) 7)))

(define (%round v) (exact (round v)))

(define (%capitalized text)
  (if (= 0 (string-length text))
      text
      (string-append (string (char-upcase (string-ref text 0))) (substring text 1 (string-length text)))))

(define (%group-word group) (%capitalized (symbol->string group)))

;; The sport whose units tell the pace of a group.
(define (%pace-sport group)
  (case group [(running) 'running] [(swimming) 'pool-swimming] [(rowing) 'rowing] [(walking) 'walking] [else group]))

(define (%kind-word group kind)
  (case kind
    [(resting-heart-rate) "Resting heart rate"]
    [(highest-heart-rate) "Highest heart rate"]
    [(heart-rate) (if (eq? group 'any) "Threshold heart rate" (string-append (%group-word group) " threshold heart rate"))]
    [(power) (string-append (%group-word group) " threshold power")]
    [(pace) (string-append (%group-word group) " threshold pace")]))

(define (%value-word group kind value)
  (case kind
    [(power) (format "~a W" (%round value))]
    [(pace) (let ([sport (%pace-sport group)])
              (format "~a ~a" (activities/text:rate-text sport value) (activities/text:rate-unit sport)))]
    [else (format "~a bpm" (%round value))]))

(define (%method-word method)
  (case method [(power) "power"] [(heart-rate) "heart rate"] [(pace) "pace"] [(effort) "effort"]))

(define (%load-word workout)
  (cond
    [(%get workout 'replaced-by) "counted once, with a better recording"]
    [(%get workout 'load) => (lambda (load) (format "load ~a from ~a" (%round load) (%method-word (%get workout 'method))))]
    [(%get workout 'pending) "load not worked out yet"]
    [else "no load: nothing to work it from"]))

(define (%signed n) (if (> n 0) (format "+~a" n) (format "~a" n)))

;; ---- the list

(define (%section type value heading . body)
  (apply ui:section (list (cons 'type type) (cons 'value value)) heading body))

(define (%today-datums)
  (let* ([today (training/model:today)]
         [day (car (training/model:days today today))]
         [fitness (%round (%get day 'fitness))] [fatigue (%round (%get day 'fatigue))]
         [pending (training/model:pending)])
    (append
      (list (%section 'today #f "Today"
              (format "Fitness ~a   Fatigue ~a   Form ~a" fitness fatigue (%signed (%round (%get day 'form))))))
      (if (null? (training/model:latest 1))
          (list (%section 'empty #f "No workouts yet: M-x activities:import-folder"))
          '())
      (if (> pending 0)
          (list (%section 'pending #f (format "Reading ~a ~a; loads and fitness are not complete"
                                        pending (if (= pending 1) "workout" "workouts"))))
          '()))))

(define (%threshold-line threshold)
  (let ([group (%get threshold 'group)] [kind (%get threshold 'kind)])
    (format "~a: ~a, ~a" (%kind-word group kind) (%value-word group kind (%get threshold 'value))
      (cond
        [(%get threshold 'estimated) "estimated"]
        [(%get threshold 'from) => (lambda (from) (format "from ~a" (%date-word from)))]
        [else "set"]))))

(define (%thresholds-datum)
  (let ([thresholds (training/model:thresholds)] [suggestions (training/model:suggestions)])
    (apply %section 'thresholds #f "Thresholds"
      (append
        (map (lambda (t) (%threshold-line t)) thresholds)
        (map (lambda (s)
               (let ([group (%get s 'group)] [kind (%get s 'kind)])
                 (format "Suggested: ~a ~a, ~a than the set ~a" (string-downcase (%kind-word group kind))
                   (%value-word group kind (%get s 'estimate)) (if (eq? kind 'pace) "faster" "higher")
                   (%value-word group kind (%get s 'value)))))
          suggestions)))))

(define (%totals-text totals)
  (let ([load (%get totals 'load)] [without (%get totals 'without-load)] [distance (%get totals 'distance)]
        [climb (%get totals 'climb)])
    (string-append
      (activities/text:clock (%get totals 'time))
      (if (> distance 0) (string-append "  " (activities/text:distance distance)) "")
      (if (> climb 0) (format "  ~a ~a up" (activities/text:height-text climb) (activities/text:height-unit)) "")
      (cond
        [(= without (%get totals 'count)) "  no load"]
        [(> without 0) (format "  load ~a (~a without)" (%round load) without)]
        [else (format "  load ~a" (%round load))]))))

(define (%week-datum week)
  (let ([start (%get week 'start)] [total (%get week 'total)])
    (apply %section 'week start
      (if (= 0 (%get total 'count))
          (format "  ~a: rest" (%date-word start))
          (format "  ~a: ~a" (%date-word start) (%totals-text total)))
      (map (lambda (entry)
             (format "    ~a ×~a  ~a" (activities/text:sport-name (car entry)) (%get (cdr entry) 'count) (%totals-text (cdr entry))))
        (%get week 'sports)))))

(define (%workout-datum workout)
  (let ([date (%get workout 'date)] [distance (%get workout 'distance)] [effort (%get workout 'effort)])
    (%section 'workout (%get workout 'id)
      (format "~a ~a  ~a  ~a~a~a  ~a"
        (%weekday-word date) (%date-word date)
        (activities/text:sport-name (%get workout 'sport))
        (activities/text:clock (%get workout 'time))
        (if (and distance (> distance 0)) (string-append "  " (activities/text:distance distance)) "")
        (if effort (format "  effort ~a" effort) "")
        (%load-word workout)))))

(define (%recent-datum)
  (apply %section 'recent #f "Recent workouts"
    (map %workout-datum (training/model:latest %workouts-shown))))

(define (%datums)
  (append (%today-datums)
    (list (%thresholds-datum)
      (apply %section 'weeks #f "Weeks, by their first day" (map %week-datum (training/model:weeks %weeks-shown)))
      (%recent-datum))))

(define (%write! b)
  (let ([datums (%datums)])
    (when (buffers:live? b)
      (buffers:with-read-only-inhibited b
        (buffers:reconcile! b (document:token (buffers:document b) 0) datums)))))

(define %drawer #f)
(define %stale? #f)

(define (%redraw!)
  (set! %stale? #t)
  (unless (and %drawer (not (eq? (task-state %drawer) 'done)))
    (set! %drawer
      (spawn-task
        (lambda (restore)
          (let loop ()
            (when (and %stale? (%buffer))
              (set! %stale? #f)
              (%write! (%buffer))
              (loop))))))))

(define (%changed . ignored) (when (%buffer) (%redraw!)))

(define (%open-buffer!)
  (or (%buffer)
      (let ([b (buffers:make %name (%body '() (%line '((key . wait)) "Working it out…" "\n")))])
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (buffers:set-read-only! b #t)
        b)))

;; ---- commands

(define (%workout-at-point who)
  (let* ([view (views:current)]
         [b (and view (views:buffer view))])
    (unless (and b (eq? b (%buffer))) (error who "Not in the list of training"))
    (let loop ([section (ui:section-at view)])
      (cond
        [(not section) (error who "No workout here")]
        [(eq? 'workout (ui:section-type section)) (ui:section-value section)]
        [else (loop (ui:section-parent section b))]))))

(commands:define-command (show)
  "Shows fitness, fatigue and form, the thresholds, the last weeks and the latest workouts."
  (let* ([b (%open-buffer!)] [shown (layout:reuse-view b)])
    (if shown (layout:select! shown) (layout:switch-to-buffer b))
    (activities/importing:read-stale!)
    (%redraw!)))

(commands:define-command (refresh)
  "Draws the list again. It follows every change by itself."
  (%redraw!))

(commands:define-command (open-workout)
  "Shows the page of the workout at point."
  (let ([a (activities/store:activity (%workout-at-point 'training:open-workout))])
    (if a
        (layout:switch-to-buffer (activities/page:open! a))
        (ask:message "This activity is no longer here"))))

(define (%parse-effort text)
  (cond
    [(string=? "" text) #f]
    [else
     (let ([n (string->number text 10)])
       (unless (and n (fixnum? n) (<= 1 n 10)) (error 'training:set-effort "An effort is a whole number from 1 to 10"))
       n)]))

(define (%read-effort)
  (let ([id (%workout-at-point 'training:set-effort)])
    (values id (%parse-effort (ask:line "Effort, 1 very easy to 10 all out (empty for none): ")))))

(commands:define-command (set-effort [(id effort) (%read-effort)])
  "Says how hard the workout at point felt, from 1 to 10."
  (training/model:set-effort! id effort))

;; Each a group and a kind, of the groups whose workouts may have it.
(define (%settable)
  (append
    '((any . heart-rate) (any . resting-heart-rate) (any . highest-heart-rate))
    (apply append
      (map (lambda (group)
             (append
               (if (memq group '(cycling running rowing)) (list (cons group 'power)) '())
               (if (tables:ref training/model:pace-rules group) (list (cons group 'pace)) '())
               (list (cons group 'heart-rate))))
        '(running cycling swimming walking rowing)))))

(define (%read-threshold-name)
  (ask:choice "Threshold: " (map (lambda (s) (cons (%kind-word (car s) (cdr s)) s)) (%settable))))

(define (%read-number text who)
  (let ([n (string->number text 10)])
    (unless (and n (real? n) (> n 0)) (error who "Not a number above 0"))
    n))

(define (%read-pace group)
  (let* ([sport (%pace-sport group)]
         [text (ask:line (format "Time for each ~a, as m:ss: "
                           (if (eqv? (activities/text:pace-metres sport) 100.0) "100 m" (activities/text:rate-unit sport))))]
         [at (let loop ([i 0]) (cond [(= i (string-length text)) #f] [(char=? #\: (string-ref text i)) i] [else (loop (+ i 1))]))]
         [minutes (and at (string->number (substring text 0 at) 10))]
         [seconds (and at (string->number (substring text (+ at 1) (string-length text)) 10))])
    (unless (and minutes seconds (>= minutes 0) (< -1 seconds 60) (> (+ (* 60 minutes) seconds) 0))
      (error 'training:set-threshold "Not a time as m:ss"))
    (/ (activities/text:pace-metres sport) (+ (* 60 minutes) seconds))))

(define (%read-threshold)
  (let* ([name (%read-threshold-name)]
         [group (car name)] [kind (cdr name)]
         [value (case kind
                  [(pace) (%read-pace group)]
                  [(power) (%read-number (ask:line "Watts: ") 'training:set-threshold)]
                  [else (%read-number (ask:line "Beats a minute: ") 'training:set-threshold)])]
         [from (ask:line-with-history "From date (YYYY-MM-DD): " (training/model:today) #f)])
    (unless (date->day from) (error 'training:set-threshold "Not a date as YYYY-MM-DD"))
    (values group kind value from)))

(commands:define-command (set-threshold [(group kind value from) (%read-threshold)])
  "Sets a threshold from a date on: loads from that date on are worked out with it, earlier ones are not."
  (training/model:set-threshold! group kind value from))

(define (%read-set)
  (let ([set (training/model:set-thresholds)])
    (when (null? set) (error 'training:remove-threshold "No threshold is set"))
    (let ([t (ask:choice "Remove threshold: "
               (map (lambda (t)
                      (cons (format "~a: ~a from ~a" (%kind-word (%get t 'group) (%get t 'kind))
                              (%value-word (%get t 'group) (%get t 'kind) (%get t 'value)) (%get t 'from))
                            t))
                 set))])
      (values (%get t 'group) (%get t 'kind) (%get t 'from)))))

(commands:define-command (remove-threshold [(group kind from) (%read-set)])
  "Removes a threshold that was set; an earlier one or an estimate then counts."
  (training/model:remove-threshold! group kind from))

(define (%revert-by-refresh) (options:set-local! buffers:revert-function refresh))

(hooks:add! mode-hook %revert-by-refresh)
(hooks:add! training/model:changed %changed)
(hooks:add! activities/text:units-changed %changed)

(keys:bind! keymap "RET" open-workout)
(keys:bind! keymap "e" set-effort)
(keys:bind! keymap "t" set-threshold)
(keys:bind! keymap "T" remove-threshold)

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list refresh open-workout set-effort))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list show set-threshold remove-threshold))
