#!tuna
(plugin training)
(import (training model) (training figures) (training screen) (training page) (training form) (activities store) (activities text)
        (activities page) (activities importing) (only (activities) activities:import-file activities:import-folder)
        (buffers) (views) (document) (layout) (editing) (commands) (keys) (modes) (ask) (hooks) (options) (tables) (transient))

(tables:define-table effort-keymap "Keys while a workout offers efforts.")

;; The share of the chart a key moves its cursor by.
(define %cursor-step 0.01)

;; More lines than any page has, since views tells no end of a page to
;; scroll to.
(define %all-lines 1000000)

(define (%get alist key) (cdr (assq key alist)))

(define (%here who)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (unless (and b (training/page:page? b)) (error who "Not on the page of training"))
    (values view b)))

(define (%redraw)
  (when (training/page:buffer) (training/page:redraw!)))

(define (%changed . ignored) (%redraw))

;; ---- rows

(define (%show-cursor! b)
  (buffers:with-buffer b (options:set-local! views:cursor-visible #t)))

(define (%go-to! view b position)
  (%show-cursor! b)
  (views:set-point! view position))

(define (%step! who n)
  (let-values ([(view b) (%here who)])
    (let* ([rows (training/page:selectable-rows b)] [point (views:point view)]
           [ahead (if (> n 0)
                      (filter (lambda (row) (> (car row) point)) rows)
                      (reverse (filter (lambda (row) (< (car row) point)) rows)))])
      (cond
        [(pair? ahead) (%go-to! view b (car (list-ref ahead (min (- (abs n) 1) (- (length ahead) 1)))))]
        [(> n 0) (error who "No row after this one")]
        [else
         (buffers:with-buffer b (options:set-local! views:cursor-visible #f))
         (views:set-point! view 0)
         (views:scroll-down %all-lines)]))))

(commands:define-command (next-row [n (commands:prefix-number)])
  "Moves to the week or workout after."
  (%step! 'training:next-row n))

(commands:define-command (previous-row [n (commands:prefix-number)])
  "Moves to the week or workout before."
  (%step! 'training:previous-row (- n)))

(define (%row who)
  (let-values ([(view b) (%here who)])
    (or (training/page:row-at view) (error who "No week or workout here"))))

(define (%open-activity! id)
  (let ([a (activities/store:activity id)])
    (if a
        (layout:switch-to-buffer (activities/page:open! a))
        (ask:message "This activity is no longer here"))))

(define (%act! b row)
  (case (car (%get row 'key))
    [(week) (training/page:toggle-week! b (%get row 'start))]
    [else (%open-activity! (%get row 'id))]))

(commands:define-command (activate)
  "Opens or closes the week at point, or shows the page of the workout at point."
  (let ([row (%row 'training:activate)])
    (let-values ([(view b) (%here 'training:activate)])
      (%act! b row))))

(commands:define-command (open-row [event (keys:command-event)])
  "Opens or closes the week clicked, or shows the page of the workout clicked."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [node (views:posn-node posn)]
         [row (and node (document:node-attribute node 'row))])
    (when row
      (layout:select! view)
      (%go-to! view (views:buffer view) (document:node-start node))
      (views:with-view view (%act! (views:buffer view) row)))))

;; ---- efforts

(commands:define-command (offer-effort)
  "Offers the ten efforts in the row of the workout at point, or takes them away."
  (let ([row (%row 'training:offer-effort)])
    (when (eq? 'week (car (%get row 'key))) (error 'training:offer-effort "An effort is of a workout: open the week"))
    (let-values ([(view b) (%here 'training:offer-effort)])
      (let ([id (%get row 'id)])
        (training/page:set-effort-row! b (and (not (eqv? id (training/page:effort b))) id))))))

(define (%give! b id effort)
  (training/page:set-effort-row! b #f)
  (training/model:set-effort! id effort)
  (ask:message (if effort (format "Effort ~a" effort) "Effort taken back")))

(commands:define-command (give-effort [char (keys:typed-char)])
  "Gives the workout offering efforts the effort of the digit typed, 0 for 10; another key takes its effort back."
  (let-values ([(view b) (%here 'training:give-effort)])
    (let ([id (training/page:effort b)])
      (unless id (error 'training:give-effort "No workout is offering efforts"))
      (%give! b id (and char (char-numeric? char) (let ([n (- (char->integer char) (char->integer #\0))]) (if (= n 0) 10 n)))))))

(define (%gives-effort?)
  (let ([b (buffers:current)]) (and b (training/page:page? b) (training/page:effort b) #t)))

(modes:define-minor-mode gives-effort? "Whether a workout on the page of training offers efforts."
  (state () (%gives-effort?))
  (depth -10)
  (keymap effort-keymap))

(commands:define-command (clear)
  "Takes away the efforts offered, else the cursor of the chart, else quits as C-g does."
  (let-values ([(view b) (%here 'training:clear)])
    (cond
      [(training/page:effort b) (training/page:set-effort-row! b #f)]
      [else
       (training/page:clear-cursor! b)
       (commands:run keys:keyboard-quit)])))

;; ---- the chart

(commands:define-command (cursor-forward [n (commands:prefix-number)])
  "Moves the cursor of the chart forward."
  (let-values ([(view b) (%here 'training:cursor-forward)])
    (training/page:move-cursor! b (* n %cursor-step))))

(commands:define-command (cursor-backward [n (commands:prefix-number)])
  "Moves the cursor of the chart back."
  (let-values ([(view b) (%here 'training:cursor-backward)])
    (training/page:move-cursor! b (* n (- %cursor-step)))))

(define (%step-range! who by)
  (let-values ([(view b) (%here who)])
    (let* ([keys (map car training/screen:ranges)]
           [at (let loop ([l keys] [i 0]) (if (eq? (car l) (training/page:range)) i (loop (cdr l) (+ i 1))))])
      (training/page:set-range! b (list-ref keys (mod (+ at by) (length keys)))))))

(commands:define-command (next-range)
  "Shows the chart over the next longer range, after the longest the shortest."
  (%step-range! 'training:next-range 1))

(commands:define-command (previous-range)
  "Shows the chart over the next shorter range, before the shortest the longest."
  (%step-range! 'training:previous-range -1))

;; ---- the rest of the page

(commands:define-command (show-more)
  "Lists earlier weeks."
  (let-values ([(view b) (%here 'training:show-more)])
    (training/page:show-more! b)))

(commands:define-command (toggle-asking)
  "Lists the workouts without a load, to give them efforts, or hides them."
  (let-values ([(view b) (%here 'training:toggle-asking)])
    (training/page:toggle-asking! b)))

(commands:define-command (scroll-to-start)
  "Scrolls the page to its start."
  (views:scroll-down %all-lines))

(commands:define-command (scroll-to-end)
  "Scrolls the page to its end."
  (views:scroll-up %all-lines))

;; ---- thresholds

(commands:define-command (set-threshold)
  "Sets a threshold from a date on, in a form: loads from that date on are worked out with it, earlier ones are not."
  (training/form:show! (training/model:threshold-kinds) #f #f #f))

(define (%use-suggestion! b i)
  (let ([suggestion (training/page:suggestion b i)])
    (unless suggestion (error 'training:use-suggestion "Nothing is suggested"))
    (let-values ([(text group kind value) (apply values suggestion)])
      (training/form:show! (training/model:threshold-kinds) group kind value))))

(commands:define-command (use-suggestion)
  "Opens the form of a threshold filled in with the first one suggested."
  (let-values ([(view b) (%here 'training:use-suggestion)])
    (%use-suggestion! b 0)))

(define (%read-set)
  (let ([set (training/model:set-thresholds)])
    (when (null? set) (error 'training:remove-threshold "No threshold is set"))
    (let ([t (ask:choice "Remove threshold: "
               (map (lambda (t)
                      (cons (format "~a, ~a: ~a from ~a" (training/screen:group-name (%get t 'group))
                              (string-downcase (training/screen:kind-name (%get t 'kind)))
                              (training/screen:value-text (%get t 'group) (%get t 'kind) (%get t 'value))
                            (training/screen:date-text (%get t 'from) #t))
                            t))
                 set))])
      (values (%get t 'group) (%get t 'kind) (%get t 'from)))))

(commands:define-command (remove-threshold [(group kind from) (%read-set)])
  "Removes a threshold that was set; an earlier one or an estimate then counts."
  (training/model:remove-threshold! group kind from))

;; ---- the page

(commands:define-command (show)
  "Shows fitness, fatigue and form, the weeks of training, the thresholds and what loads are made from."
  (let* ([b (training/page:make!)] [shown (layout:reuse-view b)])
    (if shown (layout:select! shown) (layout:switch-to-buffer b))
    (activities/importing:read-stale!)
    (training/page:redraw!)))

(commands:define-command (refresh)
  "Works out the page again. It follows every change by itself."
  (%redraw))

(transient:define-menu menu "What the page of training shows, and what is done on it.")

(commands:define-command (show-menu)
  "Shows the menu of everything the page of training can do."
  (let-values ([(view b) (%here 'training:show-menu)])
    (transient:show! menu)))

(define (%after text prefix)
  (let ([n (string-length prefix)])
    (and (>= (string-length text) n) (string=? prefix (substring text 0 n)) (substring text n (string-length text)))))

(define (%split text)
  (let loop ([i 0])
    (cond
      [(= i (string-length text)) (values text "")]
      [(char=? #\: (string-ref text i)) (values (substring text 0 i) (substring text (+ i 1) (string-length text)))]
      [else (loop (+ i 1))])))

(commands:define-command (press [event (keys:command-event)])
  "Does what the button clicked on the page of training is for."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [part (views:posn-part posn)])
    (when (and view part)
      (layout:select! view)
      (views:with-view view
        (let-values ([(view b) (%here 'training:press)])
          (cond
            [(%after part "range:") => (lambda (range) (training/page:set-range! b (string->symbol range)))]
            [(%after part "effort:")
             => (lambda (rest)
                  (let-values ([(id effort) (%split rest)])
                    (let ([effort (string->number effort)])
                      (%give! b (string->number id) (and (> effort 0) effort)))))]
            [(%after part "ask:") => (lambda (id) (training/page:set-effort-row! b (string->number id)))]
            [(%after part "use:") => (lambda (i) (%use-suggestion! b (string->number i)))]
            [(string=? part "import") (commands:run activities:import-folder)]
            [(string=? part "import-file") (commands:run activities:import-file)]
            [(string=? part "threshold") (commands:run set-threshold)]
            [(string=? part "more") (commands:run show-more)]
            [(string=? part "asking") (commands:run toggle-asking)]))))))

(define (%revert-by-refresh) (options:set-local! buffers:revert-function refresh views:cursor-visible #f))

(define (%bind-click! keymap command)
  (for-each (lambda (key) (keys:bind! keymap key command)) '("<mouse-1>" "<double-mouse-1>"))
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>")))

(hooks:add! training/page:mode-hook %revert-by-refresh)
(hooks:add! training/model:changed %changed)
(hooks:add! activities/text:units-changed %changed)

(%bind-click! training/page:click-keymap press)
(for-each (lambda (keymap) (keys:bind! keymap "<mouse-1>" open-row))
  (list training/page:week-keymap training/page:workout-keymap))

(for-each (lambda (key command) (keys:bind! training/page:keymap key command))
  '("RET" "n" "p" "<right>" "<left>" "e" "t" "T" "u" "r" "R" "a" "E" "i" "I" "?")
  (list activate next-row previous-row cursor-forward cursor-backward offer-effort set-threshold remove-threshold use-suggestion
        next-range previous-range show-more toggle-asking activities:import-file activities:import-folder show-menu))
(for-each (lambda (pair) (keys:remap! training/page:keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit clear) (cons editing:next-line next-row) (cons editing:previous-line previous-row)
        (cons editing:beginning-of-buffer scroll-to-start) (cons editing:end-of-buffer scroll-to-end)
        (cons editing:forward-char cursor-forward) (cons editing:backward-char cursor-backward)))
(for-each (lambda (key) (keys:bind! effort-keymap key give-effort)) '("1" "2" "3" "4" "5" "6" "7" "8" "9" "0" "DEL"))

(transient:add! menu "Move"
  (transient:staying-command "n" "Next week or workout" next-row)
  (transient:staying-command "p" "Previous week or workout" previous-row)
  (transient:command "RET" "Open or close the week, or show the workout" activate)
  (transient:command "e" "Give the workout an effort" offer-effort))
(transient:add! menu "Chart"
  (transient:staying-command "r" "Longer range" next-range)
  (transient:staying-command "R" "Shorter range" previous-range)
  (transient:staying-command "<right>" "Cursor forward" cursor-forward)
  (transient:staying-command "<left>" "Cursor back" cursor-backward)
  (transient:staying-command "C-g" "Clear" clear))
(transient:add! menu "Thresholds"
  (transient:command "t" "Set one" set-threshold)
  (transient:command "u" "Set what is suggested" use-suggestion)
  (transient:command "T" "Remove one" remove-threshold))
(transient:add! menu "More"
  (transient:command "a" "Earlier weeks" show-more)
  (transient:command "E" "Workouts without a load" toggle-asking)
  (transient:command "i" "Import a file" activities:import-file)
  (transient:command "I" "Import a folder" activities:import-folder)
  (transient:command "g" "Work the page out again" refresh))

(for-each (lambda (command) (tables:set! commands:command-modes command (list training/page:mode)))
  (list next-row previous-row activate offer-effort give-effort clear cursor-forward cursor-backward next-range previous-range
        show-more toggle-asking scroll-to-start scroll-to-end use-suggestion refresh show-menu))
(tables:set! commands:command-modes open-row '())
(tables:set! commands:command-modes press '())
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list show set-threshold remove-threshold))
