#!tuna
(plugin (training form))
(import (training model) (training screen) (activities text) (ui form) (dates) (dates words) (buffers) (views) (layout) (commands)
        (modes) (keys) (hooks) (tables) (options) (ask) (web)
        (only (datetime) make-plain-date plain-date-year plain-date-month plain-date-day plain-date-weekday plain-date<? plain-date=?
              plain-date-until plain-date-add plain-date->iso8601 iso8601->plain-date span span-days))

(define %self (current-owner))

(tables:define-table keymap "Keys in the form of a threshold.")
(hooks:define-hook mode-hook "Called in the form of a threshold when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Threshold") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %name "*Set a threshold*")

;; kinds is what each group of sports can have a threshold of. count is
;; the workouts the threshold as typed would change, counted for key.
(define-record-type %about
  (sealed #t)
  (fields kinds (mutable key) (mutable count) (mutable counting?)))

(define %abouts (make-ephemeron-eq-hashtable))

;; Wide enough for the page and the form side by side.
(define %beside-columns 110)

;;; What the fields say

(define (%what-name group) (string->symbol (string-append "what-" (symbol->string group))))

(define %heart-kinds
  '((heart-rate . "Threshold heart rate") (resting-heart-rate . "Resting heart rate") (highest-heart-rate . "Highest heart rate")))

(define (%kind-choices about group)
  (if (eq? group 'any)
      %heart-kinds
      (map (lambda (kind) (cons kind (case kind [(power) "Power"] [(pace) "Pace"] [else "Heart rate"])))
        (cdr (assq group (%about-kinds about))))))

(define (%group form) (ui/form:value form 'for))

(define (%kind form) (ui/form:value form (%what-name (%group form))))

(define (%value-field kind) (case kind [(power) 'watts] [(pace) 'pace] [else 'beats]))

(define (%length-word group)
  (let ([metres (activities/text:pace-metres (training/screen:pace-sport group))])
    (cond [(= metres 100.0) "100 m"] [(= metres 500.0) "500 m"] [(eq? 'imperial (activities/text:units)) "mile"] [else "kilometre"])))

(define (%pace-seconds text)
  (let* ([n (string-length text)]
         [at (let loop ([i 0]) (cond [(= i n) #f] [(char=? #\: (string-ref text i)) i] [else (loop (+ i 1))]))])
    (and at (= (- n at) 3)
         (let ([minutes (string->number (substring text 0 at) 10)] [seconds (string->number (substring text (+ at 1) n) 10)])
           (and (fixnum? minutes) (fixnum? seconds) (>= minutes 0) (< -1 seconds 60)
                (let ([all (+ (* 60 minutes) seconds)]) (and (> all 0) all)))))))

;; Returns the value as training/model:set-threshold! takes it, or #f.
(define (%value form)
  (let* ([kind (%kind form)] [text (ui/form:given form (%value-field kind))])
    (and text
         (if (eq? kind 'pace)
             (let ([seconds (%pace-seconds text)])
               (and seconds (/ (activities/text:pace-metres (training/screen:pace-sport (%group form))) seconds)))
             (let ([n (string->number text 10)])
               (and n (real? n) (> n 0) (< n 10000) n))))))

(define (%year-written? text)
  (let loop ([i 0] [digits 0])
    (cond
      [(= digits 4) #t]
      [(= i (string-length text)) #f]
      [else (loop (+ i 1) (if (char-numeric? (string-ref text i)) (+ digits 1) 0))])))

;; A threshold counts from a day gone by more often than from one ahead, so
;; a day and a month with no year are the last there were.
(define (%read-day text)
  (let* ([today (dates:today)] [day (dates/words:read-date text today)])
    (if (and day (plain-date<? today day) (not (%year-written? text)))
        (let ([in (lambda (year)
                    (let ([day (dates/words:read-date (format "~a ~a" text year) today)])
                      (and day (not (plain-date<? today day)) day)))])
          (or (in (plain-date-year today)) (in (- (plain-date-year today) 1)) day))
        day)))

(define (%day form) (let ([text (ui/form:given form 'from)]) (and text (%read-day text))))

(define (day-text date)
  (format "~a ~a ~a" (plain-date-day date) (substring (dates/words:month date) 0 3) (plain-date-year date)))

(define (%said-day date)
  (let* ([today (dates:today)] [ago (span-days (plain-date-until date today))])
    (format "~a, ~a" (dates/words:weekday (plain-date-weekday date))
      (cond [(= ago 0) "today"] [(= ago 1) "yesterday"] [(> ago 0) (format "~a days ago" (activities/text:count ago))]
            [(= ago -1) "tomorrow"] [else (format "in ~a days" (activities/text:count (- ago)))]))))

;;; The count

(define (%key form)
  (let ([value (%value form)] [day (%day form)])
    (and value day (list (%group form) (%kind form) value (plain-date->iso8601 day)))))

;; Counting reads every workout since the date, so it is not done as the
;; form is described.
(define (%count! form)
  (let ([about (%abouts-ref form)])
    (unless (%about-counting? about)
      (%about-counting?-set! about #t)
      (spawn-task
        (lambda (restore)
          (let loop ()
            (let ([key (%key form)])
              (when (and key (buffers:live? (ui/form:buffer form)) (not (equal? key (%about-key about))))
                (let ([count (apply training/model:threshold-changes key)])
                  (%about-key-set! about key)
                  (%about-count-set! about count)
                  (loop)))))
          (%about-counting?-set! about #f)
          (when (buffers:live? (ui/form:buffer form)) (ui/form:update! form)))))))

(define (%abouts-ref form) (eq-hashtable-ref %abouts form #f))

;;; Its rows

(define (%value-row form)
  (let* ([kind (%kind form)] [name (%value-field kind)] [group (%group form)] [text (ui/form:given form name)] [value (%value form)]
         [label (case kind [(power) "Watts"] [(pace) (string-append "Time for each " (%length-word group))] [else "Beats a minute"])]
         [example (case kind
                    [(power) "250"]
                    [(pace) (case (%length-word group) [("100 m") "1:45"] [("500 m") "2:05"] [("mile") "8:00"] [else "4:30"])]
                    [(resting-heart-rate) "55"] [(highest-heart-rate) "190"] [else "165"])]
         [format-note (if (eq? kind 'pace)
                          (format "minutes and seconds, such as ~a" example)
                          (format "a number, such as ~a" example))])
    (ui/form:row label (ui/form:text name "8rem" example)
      (cond
        [(not text) (ui/form:missing name "Say the threshold")]
        [(not value) (ui/form:mistake name (if (eq? kind 'pace) "Not minutes and seconds" "Not a number"))]
        [(eq? kind 'pace) (ui/form:aside (format "~a a ~a" (activities/text:pace (%pace-seconds text)) (%length-word group)))]
        [else (ui/form:aside (format "~a ~a" text (if (eq? kind 'power) "watts" "beats a minute")))])
      (ui/form:note format-note))))

(define (%from-row form)
  (let ([text (ui/form:given form 'from)] [day (%day form)])
    (ui/form:row "From" (ui/form:text 'from "10rem" (day-text (dates:today)))
      (cond
        [(not text) (ui/form:missing 'from "Say from which day it holds")]
        [(not day) (ui/form:mistake 'from "Not a day")]
        [else (ui/form:aside (%said-day day))])
      (ui/form:note "a day, such as 5 Dec 2025, 5 Dec or today"))))

(define (%rows form)
  (let* ([about (%abouts-ref form)] [group (%group form)] [key (%key form)])
    (unless (equal? key (%about-key about)) (%count! form))
    (list
      (ui/form:title "Set a threshold")
      (ui/form:row "For"
        (ui/form:one-of 'for
          (cons '(any . "All sports") (map (lambda (entry) (cons (car entry) (training/screen:group-name (car entry)))) (%about-kinds about)))))
      (ui/form:row "What" (ui/form:one-of (%what-name group) (%kind-choices about group)))
      (%value-row form)
      (%from-row form)
      (ui/form:row ""
        (ui/form:button from-today "Today" #f)
        (ui/form:button from-new-year "Start of this year" #f)
        (ui/form:button from-first-workout "First workout" #f))
      (ui/form:row ""
        (ui/form:note
          (cond
            [(not key) "Loads from that day on are worked out with it; earlier ones keep theirs."]
            [(not (equal? key (%about-key about))) "Counting the workouts since then …"]
            [else (let ([n (%about-count about)])
                    (format "~a ~a since then ~a a new load. Earlier ones keep theirs." (activities/text:count n)
                      (if (= n 1) "workout" "workouts") (if (= n 1) "gets" "get")))])))
      (ui/form:row "" (ui/form:button save "Save" "C-c C-c" #t) (ui/form:button cancel "Cancel" "C-c C-k")))))

;;; The form

;; A group can offer a kind nothing of which was ever recorded, as power for
;; a runner without a meter, so the one that has a threshold comes first.
(define (%usual-kind entry thresholds)
  (or (find (lambda (kind)
              (exists (lambda (t) (and (eq? (car entry) (cdr (assq 'group t))) (eq? kind (cdr (assq 'kind t))))) thresholds))
        (cdr entry))
      (cadr entry)))

(define (%initial kinds group kind value from)
  (append
    (list (cons 'for group) (cons 'watts "") (cons 'pace "") (cons 'beats "") (cons 'from from))
    (let ([thresholds (training/model:thresholds)])
      (cons '(what-any . heart-rate)
        (map (lambda (entry) (cons (%what-name (car entry)) (%usual-kind entry thresholds))) kinds)))
    (if kind (list (cons (%what-name group) kind)) '())
    (if value (list (cons (%value-field kind) value)) '())))

(define (%values kinds group kind value from)
  (let ([given (%initial kinds group kind value from)])
    (let loop ([given given] [out '()])
      (if (null? given)
          (reverse out)
          (loop (cdr given) (cons (car given) (remp (lambda (p) (eq? (car p) (caar given))) out)))))))

(define (%default-group kinds)
  (cond [(assq 'cycling kinds) 'cycling] [(assq 'running kinds) 'running] [(pair? kinds) (caar kinds)] [else 'any]))

(define (show! kinds group kind value)
  "Shows the form that sets a threshold from a date: beside the selected view where it is wide, else in it. KINDS is what training/model:threshold-kinds gives, GROUP, KIND and VALUE, a number as the model takes it, are what the form starts with, each or all #f."
  (let* ([group (or group (%default-group kinds))]
         [kind (or kind (if (eq? group 'any) 'heart-rate (%usual-kind (assq group kinds) (training/model:thresholds))))]
         [text (and value
                    (if (eq? kind 'pace)
                        (activities/text:pace (/ (activities/text:pace-metres (training/screen:pace-sport group)) value))
                        (number->string (exact (round value)))))]
         [from (day-text (plain-date-add (dates:today) (span [days -30])))]
         [about (make-%about kinds #f 0 #f)]
         [open (buffers:find %name)])
    (when open (buffers:kill! open))
    (let* ([form (call-as-owner %self
                   (lambda ()
                     (ui/form:make %name mode (%values kinds group kind text from)
                       (lambda (form)
                         (unless (%abouts-ref form) (eq-hashtable-set! %abouts form about))
                         (%rows form)))))]
           [view (layout:selected-view)]
           [wide? (and (web:current-client)
                       (let-values ([(columns rows) (views:body-size view (web:current-client))])
                         (and columns (> columns %beside-columns))))])
      (buffers:with-buffer (ui/form:buffer form)
        (options:set-local! layout:view-title "Set a threshold"))
      (layout:select!
        (layout:display-buffer (ui/form:buffer form) (if wide? layout:display-in-other-view layout:display-in-selected-view)))
      (ui/form:go-to! form (%value-field kind)))))

(define (%here who)
  (or (let ([form (ui/form:in (views:current))]) (and form (%abouts-ref form) form))
      (error who "Not in the form of a threshold")))

(define (%close! form)
  (commands:run layout:quit-view)
  (ui/form:close! form))

(commands:define-command (from-today)
  "Sets the day the threshold counts from to today."
  (ui/form:set-values! (%here 'training/form:from-today) (list (cons 'from (day-text (dates:today))))))

(commands:define-command (from-new-year)
  "Sets the day the threshold counts from to the first of January."
  (ui/form:set-values! (%here 'training/form:from-new-year)
    (list (cons 'from (day-text (make-plain-date (plain-date-year (dates:today)) 1 1))))))

(commands:define-command (from-first-workout)
  "Sets the day the threshold counts from to that of the oldest workout."
  (let ([form (%here 'training/form:from-first-workout)] [first (training/model:first-date)])
    (unless first (error 'training/form:from-first-workout "No workouts yet"))
    (ui/form:set-values! form (list (cons 'from (day-text (iso8601->plain-date first)))))))

(commands:define-command (save)
  "Sets the threshold and leaves its form."
  (let ([form (%here 'training/form:save)])
    (ui/form:check! form)
    (let ([group (%group form)] [kind (%kind form)] [value (%value form)] [day (%day form)])
      (%close! form)
      (training/model:set-threshold! group kind value (plain-date->iso8601 day))
      (ask:message (format "Set: ~a from ~a" (string-downcase (training/screen:kind-name kind)) (day-text day))))))

(commands:define-command (cancel)
  "Leaves the form, asking first where that loses what was typed."
  (let ([form (%here 'training/form:cancel)])
    (when (or (not (ui/form:changed? form)) (ask:y-or-n? "Leave the form, and lose what you filled in? "))
      (%close! form))))

(keys:bind! keymap "C-c C-c" save)
(keys:bind! keymap "C-c C-k" cancel)
(keys:remap! keymap ui/form:cancel cancel)
(keys:remap! keymap keys:keyboard-quit cancel)
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list from-today from-new-year from-first-workout save cancel))
