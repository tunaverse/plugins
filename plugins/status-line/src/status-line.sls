#!tuna
(plugin status-line)
(import (buffers) (document) (views) (layout) (keys) (commands) (modes) (mode-icons) (ui) (web) (haml) (editing) (syntax)
        (options) (tables))

(options:define-option visible #t boolean? "Whether a view has a status line.")

(tables:define-table segments
  "Where segments show: each segment's place, from status-line:left or status-line:right.")

(tables:define-table keymap "The keymap of the status line, searched after its segments' keymaps.")

(module %internals
  (check-main-thread check-view make-place place-record? placed-segments segment-html)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  (define (check-view who v)
    (unless (views:view? v)
      (assertion-violation who "not a view" v)))

  (define-record-type (place make-place place-record?)
    (nongenerative)
    (sealed #t)
    (fields side n))

  (define (segment-html name window)
    (ui:segment-element name "status-line-segment" (ui:segment-content name window)))

  ;; Equal numbers keep the order of tables:entries, the order first
  ;; placed, since list-sort is stable.
  (define (placed side entries)
    (map car
      (list-sort (lambda (a b) (< (place-n (cdr a)) (place-n (cdr b))))
                 (filter (lambda (e) (eq? (place-side (cdr e)) side)) entries))))

  (define (placed-segments)
    (let ([entries (ui:placed-segments segments place-record?)])
      (values (placed 'left entries) (placed 'right entries)))))

(import %internals)

(define (left n)
  (unless (real? n)
    (assertion-violation 'status-line:left "not a real number" n))
  (make-place 'left n))

(define (right n)
  (unless (real? n)
    (assertion-violation 'status-line:right "not a real number" n))
  (make-place 'right n))

(define (place? v) (place-record? v))

(define (draw view client)
  (check-view 'status-line:draw view)
  (unless (or (not client) (web:client? client))
    (assertion-violation 'status-line:draw "not a client or #f" client))
  (check-main-thread 'status-line:draw)
  (and (layout:view-node view)
       (let-values ([(left right) (placed-segments)])
         (haml (:footer.status-line ([data-tuna-at (views:keymap-mark keymap)])
                 (map (lambda (name) (segment-html name view)) left)
                 (:div.status-line-right (map (lambda (name) (segment-html name view)) right)))))))

(define (%clicked-window who event)
  (unless (keys:event? event)
    (assertion-violation who "not an event" event))
  (let* ([posn (keys:event-start event)] [v (views:posn-view posn)] [node (views:posn-node posn)])
    (and v node (eq? (views:buffer v) layout:buffer) (layout:part-view node))))

(commands:define-command (mouse-delete-view [event (keys:command-event)])
  "Deletes the view whose status line was clicked, as layout:delete-view deletes the selected one, unless it is locked or layout:deletion-refusal refuses its part."
  (let* ([window (%clicked-window 'status-line:mouse-delete-view event)] [node (and window (layout:view-node window))])
    (when (and node (not (layout:locked? node)) (not (layout:deletion-refusal node)))
      (layout:select! window)
      (layout:delete-view))))

(commands:define-command (mouse-reset-layout [event (keys:command-event)])
  "Selects the view whose status line was clicked and deletes the other views of its region, as layout:reset-layout does, unless it is locked."
  (let* ([window (%clicked-window 'status-line:mouse-reset-layout event)] [node (and window (layout:view-node window))])
    (when (and node (not (layout:locked? node)))
      (layout:select! window)
      (layout:reset-layout))))

(define (show-modified view)
  (check-view 'status-line:show-modified view)
  (let ([b (views:buffer view)])
    (and b (or (buffers:read-only? b) (buffers:modified? b))
         (string-append (if (buffers:read-only? b) "%" "") (if (buffers:modified? b) "*" "")))))

(define (show-buffer-name view)
  (check-view 'status-line:show-buffer-name view)
  (let ([b (views:buffer view)])
    (if b (buffers:name b) "")))

(define (show-position view)
  (check-view 'status-line:show-position view)
  (let ([describe (views:position-description)])
    (and describe (views:buffer view) (describe view))))

;; The start of the first row in view and the end of the last where a scroll
;; by hand leaves point behind, so that the window alone tells what is in
;; view, else #f.
(define (%window view)
  (and (not (views:with-view view (views:hand-scroll-moves-point)))
       (let ([edges (exists (lambda (c) (let ([e (views:edges view c)]) (and (views:edges-last e) e))) (web:clients))])
         (and edges
              (let* ([doc (buffers:document (views:buffer view))] [last (document:line doc (views:edges-last edges))])
                (cons (views:edges-first edges)
                      (if (< last (document:line doc (document:length doc))) (document:line-start doc (+ last 1)) (document:length doc))))))))

(define (show-percent-position view)
  (check-view 'status-line:show-percent-position view)
  (let ([b (views:buffer view)])
    (and b (views:with-view view (views:holds-all?))
         (let-values ([(lo hi) (views:bounds view)])
           (let* ([doc (buffers:document b)] [chars (document:unit characters)] [window (%window view)]
                  [start (document:offset doc lo chars)] [end (document:offset doc hi chars)]
                  [at (document:offset doc (if window (max lo (min hi (car window))) (views:point view)) chars)]
                  [to (if window (document:offset doc (min hi (cdr window)) chars) at)]
                  [line (lambda (p) (document:line doc p))])
             (cond
               [(and (or (<= at start) (and window (= (line (car window)) (line lo)))) (>= to end)) "All"]
               [(>= to end) "Bot"]
               [(or (<= at start) (and window (= (line (car window)) (line lo)))) "Top"]
               ;; Rounded up and capped at 99, as Emacs's %p, so that 0%
               ;; and 100% never show: those places are Top and Bot.
               [else (format "~a%" (min 99 (ceiling (/ (* 100 (- at start)) (- end start)))))]))))))

(define (%counted n one many) (format "~a ~a" n (if (= n 1) one many)))

(define (show-region-size view)
  (check-view 'status-line:show-region-size view)
  (let ([b (views:buffer view)] [describe (views:with-view view (views:region-description))])
    (and b
      (or (and describe (describe view))
         (let ([regions (views:region-bounds view)] [cursors (views:cursors view)])
           (and (pair? regions)
                (let-values ([(lines chars) (editing:text-size b regions)])
                  (let ([parts (append (list (%counted chars "character" "characters"))
                                       (if (> lines 1) (list (%counted lines "line" "lines")) '())
                                       (if (pair? (cdr cursors)) (list (%counted (length cursors) "cursor" "cursors")) '()))])
                    (fold-left (lambda (acc s) (string-append acc ", " s)) (car parts) (cdr parts))))))))))

;; A draw follows every edit, so a buffer's count is kept until its text
;; or the characters its mode reads as words change.
(define %buffer-words (make-weak-eq-hashtable))

(define (%buffer-word-count b)
  (let ([version (buffers:version b)] [characters (syntax:buffer-word-characters b)]
        [kept (eq-hashtable-ref %buffer-words b #f)])
    (if (and kept (eqv? (vector-ref kept 0) version) (string=? (vector-ref kept 1) characters))
        (vector-ref kept 2)
        (let ([words (editing:word-count b (list (cons 1 (fx- (document:length (buffers:document b)) 1))))])
          (eq-hashtable-set! %buffer-words b (vector version characters words))
          words))))

(define (show-word-count view)
  (check-view 'status-line:show-word-count view)
  (let ([b (views:buffer view)])
    (and b
         (let ([regions (views:region-bounds view)])
           (%counted (if (null? regions)
                         (%buffer-word-count b)
                         (editing:word-count b regions))
                     "word" "words")))))

(define (show-major-mode view)
  (check-view 'status-line:show-major-mode view)
  (let ([b (views:buffer view)])
    (and b (or (views:with-view view (modes:mode-name)) (modes:lighter (modes:major-mode b))))))

(define (show-minor-modes view)
  (check-view 'status-line:show-minor-modes view)
  (let ([lighters (filter string? (map modes:lighter (modes:active-minor-modes view)))])
    (and (pair? lighters)
         (fold-left (lambda (acc s) (string-append acc " " s)) (car lighters) (cdr lighters)))))

(ui:define-segment modified (show show-modified))
(ui:define-segment buffer-name (show show-buffer-name))
(ui:define-segment position (show show-position))
(ui:define-segment percent-position (show show-percent-position))
(ui:define-segment region-size (show show-region-size))
(ui:define-segment word-count (show show-word-count))
(ui:define-segment major-mode (show show-major-mode))
(ui:define-segment minor-modes (show show-minor-modes))

(define (%add-status-line draw-view-atom node view client)
  (let ([content (draw-view-atom node view client)])
    (if (and (layout:view-node view) (not (layout:locked? node)) (views:with-view view (visible)))
        (list content (draw view client))
        content)))

(tables:set! segments modified (left 10))
(tables:set! segments buffer-name (left 20))
(tables:set! segments position (left 30))
(tables:set! segments percent-position (left 40))
(tables:set! segments region-size (left 50))
(tables:set! segments mode-icons:icon (right 39))
(tables:set! segments major-mode (right 40))
(tables:set! segments minor-modes (right 50))
(keys:bind! keymap "<mouse-2>" mouse-reset-layout)
(keys:bind! keymap "<mouse-3>" mouse-delete-view)
(keys:bind! keymap "<down-mouse-1>" keys:ignore)
(keys:bind! keymap "<drag-mouse-1>" keys:ignore)
(tables:set! web:stylesheets 'status-line "status-line/status-line.css")
(advice-add! layout:draw-view-atom %add-status-line)
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list mouse-delete-view mouse-reset-layout))
