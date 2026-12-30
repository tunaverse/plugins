#!tuna
(plugin (completion rows))
(import (completion) (minibuffer) (ui) (buffers) (document) (views) (commands) (modes) (web) (haml) (hooks) (options) (tables))

(define %list-kind (buffers:kind-name (buffers:constructor-kind ui:list)))

(tables:define-table mode-keymap
  "Keys in the rows' buffers. Their views are never selected, so keys reach them only as mouse keys, which ui:row-keys and ui:list-click-keys bind.")

(hooks:define-hook mode-hook
  "Called with a rows' buffer current when its mode is set, before the hook of the display's own mode.")

(modes:define-major-mode mode (lighter "Completions") (keymap mode-keymap) (hook mode-hook) (plugin-only #t))

;; Only the session moves a rows' view's point, so a hand scroll must leave
;; it, or the row drawn as selected would not be the one RET chooses.
(define (%rows-settings)
  (options:set-local! views:scroll-margin 2)
  (options:set-local! views:cursor-visible #f)
  (options:set-local! views:hand-scroll-moves-point #f))

;; The widths are of the candidates and of each annotation column over
;; the rows drawn in the session, as Marginalia aligns the candidates
;; Vertico shows, and only grow, so a screen's annotations start at one
;; edge and nothing jitters as the rows scroll. They align text inside a
;; row, which the row's CSS cuts; no list's size depends on them.
(define-record-type %rows
  (sealed #t)
  (fields session buffer most (mutable matches) (mutable count) (mutable widths) (mutable text-width)))

(define %made 0)

(define %all '())

(define (%next-name)
  (set! %made (fx+ %made 1))
  (string-append " *Completions-" (number->string %made) "*"))

(define (%check who r)
  (unless (%rows? r)
    (assertion-violation who "not rows" r)))

(define (%rows-of b) (find (lambda (r) (eq? (%rows-buffer r) b)) %all))

;; The widths are written after the rows are drawn, since drawing them is
;; what measures them.
(define (%draw-rows node view)
  (let* ([r (%rows-of (views:buffer view))] [children (views:draw-children view node)])
    (haml (:div.completion-rows ([style (and r (%widths-style r))]) children))))

(buffers:define-kind %frame (content nodes) (draw %draw-rows))

(define make
  (case-lambda
    [(session most root) (make session most root mode)]
    [(session most root display-mode)
     (unless (completion:session? session)
       (assertion-violation 'completion/rows:make "not a session" session))
     (unless (procedure? most)
       (assertion-violation 'completion/rows:make "not a procedure" most))
     (unless (procedure? root)
       (assertion-violation 'completion/rows:make "not a procedure" root))
     (unless (and (symbol? display-mode) (modes:derived? display-mode mode))
       (assertion-violation 'completion/rows:make "not a mode derived from completion/rows:mode" display-mode))
     (let ([b (buffers:make (%next-name) (root (list (%frame '() (ui:list '())))))])
       (modes:set-major-mode display-mode b)
       (let ([r (make-%rows session b most #f 0 '() 0)])
         (set! %all (cons r %all))
         r))]))

(define (rows? v) (%rows? v))

(define (session r) (%check 'completion/rows:session r) (%rows-session r))

(define (buffer r) (%check 'completion/rows:buffer r) (%rows-buffer r))

(define (%list-node b)
  (let ([doc (buffers:document b)])
    (let loop ([p 0])
      (let ([t (document:token doc p)])
        (if (and (document:node? t) (eq? (document:node-kind t) %list-kind))
            t
            (loop (fx+ p 1)))))))

(define (%match-attributes face)
  (cons (cons "class" "completion-match") (if face (list (cons "data-face" (symbol->string face))) '())))

;; A row's spans are drawn as in the buffer it was read from, whose local
;; options, such as a rainbow mode, decide how some values look.
(define (%origin s)
  (let ([p (completion:session-prompt s)])
    (or (and p (minibuffer:prompt-selected-view p)) (completion:session-view s))))

(define (%draw-prefix c)
  (haml (:span.completion-prefix ([data-face (and (pair? c) (symbol->string (car c)))]) (%column-text c))))

(define (%column-text c) (if (pair? c) (cdr c) c))

(define (%draw-column c k)
  (haml (:span.completion-column ([data-face (and (pair? c) (symbol->string (car c)))]
                                  [style (string-append "--completion-column-size:var(--completion-column-"
                                                        (number->string k) "-size)")])
          (:span.completion-annotation (%column-text c)))))

(define (%grow-widths! r text columns)
  (%rows-text-width-set! r (fxmax (%rows-text-width r) (string-length text)))
  (%rows-widths-set! r
    (let loop ([cs columns] [ws (%rows-widths r)] [acc '()])
      (cond
        [(null? cs) (append (reverse acc) ws)]
        [else (loop (cdr cs) (if (pair? ws) (cdr ws) '())
                    (cons (fxmax (string-length (%column-text (car cs))) (if (pair? ws) (car ws) 0)) acc))]))))

(define (%widths-style r)
  (let loop ([ws (%rows-widths r)] [k 1]
             [acc (list (string-append "--completion-text-size:" (number->string (%rows-text-width r)) "ch;"))])
    (if (null? ws)
        (apply string-append (reverse acc))
        (loop (cdr ws) (fx+ k 1)
              (cons (string-append "--completion-column-" (number->string k) "-size:" (number->string (car ws)) "ch;")
                    acc)))))

(define (%draw-row r matches k)
  (let* ([s (%rows-session r)] [m (completion:matches-ref matches k)] [text (completion:row-text s m)]
         [columns (completion:annotation s m)] [prefix (completion:row-prefix s m)]
         [spans (append (completion:row-faces s m)
                        (map (lambda (sp) (list (car sp) (cadr sp) (list (cons 'completion-match (caddr sp)))))
                             (completion:spans s m)))])
    (%grow-widths! r text columns)
    (haml
      (:div.completion-row
        (when prefix (%draw-prefix prefix))
        (:span.completion-text (views:draw-text (%origin s) text spans))
        (let loop ([cs columns] [k 1] [acc '()])
          (if (null? cs)
              (reverse acc)
              (loop (cdr cs) (fx+ k 1) (cons (%draw-column (car cs) k) acc))))))))

(define (%choose r m)
  (let ([s (%rows-session r)])
    (completion:select! s m)
    (views:call-with-view (completion:session-view s) completion:exit)))

;; Each view of the rows selects its own row, so every view a display
;; places of them follows; with no match selected, none selects a row, as
;; Vertico's prompt is selected.
(define (follow-selection! r)
  (%check 'completion/rows:follow-selection! r)
  (let* ([s (%rows-session r)] [b (%rows-buffer r)] [m (completion:selected s)]
         [k (and m (completion:matches-index (completion:session-matches s) m))])
    (for-each
      (lambda (v)
        (ui:select-row! (%list-node b) v k))
      (views:showing b))))

;; A stream's round, which runs no command, leaves a view scrolled by hand
;; where it is; new matches, and every command that updates the session,
;; show the selection.
(define (update! r)
  (%check 'completion/rows:update! r)
  (let* ([s (%rows-session r)] [b (%rows-buffer r)]
         [matches (completion:session-matches s)] [n (completion:matches-count matches)]
         [afresh? (not (eq? matches (%rows-matches r)))])
    (cond
      [afresh?
       (%rows-matches-set! r matches)
       (%rows-count-set! r n)
       (ui:set-rows! b (%list-node b) n
                     (lambda (k) (%draw-row r matches k))
                     (lambda (k) (%choose r (completion:matches-ref matches k)))
                     (lambda (k) (completion:title s (completion:matches-ref matches k))))]
      [(fx> n (%rows-count r))
       (ui:add-rows! b (%list-node b) (fx- n (%rows-count r)))
       (%rows-count-set! r n)])
    (when (or afresh? (commands:this-command))
      (follow-selection! r))
    afresh?))

;; Each row is one line, as is each group's title above its first row.
;; Rows that cannot all show in most lines take them all, since the line
;; a title needs may be the one left over.
(define (lines r)
  (%check 'completion/rows:lines r)
  (let ([s (%rows-session r)] [matches (%rows-matches r)] [n (%rows-count r)] [most ((%rows-most r))])
    (let loop ([i 0] [lines 0] [before #f])
      (cond
        [(fx> lines most) most]
        [(fx= i n) lines]
        [else
         (let ([title (completion:title s (completion:matches-ref matches i))])
           (loop (fx+ i 1) (fx+ lines 1 (if (and title (not (and before (string=? before title)))) 1 0)) title))]))))

(define (drop! r)
  (%check 'completion/rows:drop! r)
  (set! %all (remq r %all))
  (buffers:kill! (%rows-buffer r)))

;; A page is as many rows as the session's rows show, which only the
;; plugin that shows them knows, so the page moves are here.
(define (%move-page who pages)
  (let* ([s (or (completion:current-session) (assertion-violation who "no completion session in the selected view"))]
         [r (find (lambda (r) (eq? (%rows-session r) s)) %all)] [matches (completion:session-matches s)]
         [n (completion:matches-count matches)] [m (completion:selected s)]
         [k (or (and m (completion:matches-index matches m)) -1)])
    (when (and r (fx> n 0))
      (completion:select! s (completion:matches-ref matches (fxmax 0 (fxmin (fx- n 1) (fx+ k (fx* pages ((%rows-most r)))))))))))

(commands:define-command (scroll-up [n (commands:prefix-number)])
  "Selects the match N pages of rows after the selected one, stopping at the last."
  (%move-page 'completion/rows:scroll-up n))

(commands:define-command (scroll-down [n (commands:prefix-number)])
  "Selects the match N pages of rows before the selected one, stopping at the first."
  (%move-page 'completion/rows:scroll-down (fx- 0 n)))

;; The path is relative to this module's own folder, completion/.
(tables:set! web:stylesheets 'completion-rows "rows.css")
(tables:set! views:span-properties 'completion-match %match-attributes)
(hooks:add! mode-hook %rows-settings)
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list scroll-up scroll-down))
