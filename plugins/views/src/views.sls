#!tuna
(plugin views)
(import (buffers) (document) (web) (haml) (keys) (commands) (faces) (hooks) (options) (tables) (timers) (saved) (plain-data)
        (plugins) (ask) (views rows))

(define %self (current-owner))

(define-condition-type &scroll-limit &error %make-scroll-limit scroll-limit?)

(options:define-option drawn-screens 2 (lambda (v) (and (real? v) (finite? v) (> v 0)))
  "How many view heights a view keeps drawn beyond each edge of what is in view.")
(options:define-option tail #f boolean?
  "Whether a view scrolled to its end stays at its end as its buffer grows there.")
(options:define-option scroll-margin 0 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "How many of a client's line heights a view keeps between the primary cursor and its top and bottom edges, at most a quarter of the view's height.")
(options:define-option sideways-margin 5 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "How many columns a view whose lines do not wrap keeps between the primary cursor and its left and right edges as it follows point sideways, at most a quarter of the view's width.")
(options:define-option range-in-view #f (lambda (v) (or (not v) (procedure? v)))
  "Procedure called with a view whose lines do not wrap that returns the range, a pair of positions in one line, that the view keeps in view sideways as it follows point, as the cell of a table point is in, or #f for the cursor alone; #f for the cursor alone in every case.")
(options:define-option foot-start #f (lambda (v) (or (not v) (procedure? v)))
  "Procedure called with a view, at each draw, that returns the position whose line the view's foot starts at, or #f for no foot; #f for none in every case. A foot is the view's last rows, which stay in sight below the part that scrolls and take at most --views-foot-size of the view's height, 40 % by default. It holds at most 200 rows and 16,384 positions, in whole lines; rows past that scroll with the rest.")
(options:define-option covered-columns 0 (lambda (v) (and (real? v) (finite? v) (>= v 0)))
  "How many columns at the start of a view whose lines do not wrap are covered by what stays there while the text scrolls under it, as a table's first columns may; the cursor and the range kept in view are kept past them.")
(options:define-option page-overlap 2 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "How many rows in view before a scroll by a page are still in view after it.")
(options:define-option page-scroll-keeps-row #f boolean?
  "Whether point that a scroll by a page or by rows takes out of view goes to the place in the view it had, rather than to the nearest row in view.")
(options:define-option page-scroll-to-ends #f boolean?
  "Whether views:scroll-up and views:scroll-down move point to the end or the start, when the view can scroll no further, before they raise.")
(options:define-option wrap-lines #t boolean?
  "Whether a line longer than the view wraps onto several screen lines.")
(options:define-option tab-width 8 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The distance between tab stops, in columns: the width a tab is drawn and counted, read in the buffer, or in a view with a value of its own.")
(options:define-option text-scale 0 fixnum?
  "How many steps of views:text-scale-step a view's text is larger than the code size, smaller when negative; read in the view, so a buffer's local value scales each of its views.")
(options:define-option text-scale-step 1.2 (lambda (v) (and (real? v) (finite? v) (> v 0)))
  "The factor by which each step of views:text-scale multiplies the size of a view's text.")
(options:define-option text-scale-limits '(-8 . 8) (lambda (v) (and (pair? v) (fixnum? (car v)) (fixnum? (cdr v)) (fx<= (car v) 0 (cdr v))))
  "The fewest and the most steps, as a pair, that the text-scale commands take a buffer's scale to.")
(options:define-option hide-markup? #f boolean?
  "Whether a view leaves out the characters marked as markup in views:markup, except in an element that shows them for one of its cursors.")
(options:define-option text-face #f (lambda (v) (or (not v) (symbol? v)))
  "The face of all of a view's text, as Emacs's buffer-face-mode gives a buffer one, such as faces:variable-pitch; #f for none. Read in the view, as views:wrap-lines is.")
(options:define-option text-width #f (lambda (v) (or (not v) (and (fixnum? v) (fx> v 0))))
  "How many columns wide the text of a view whose lines wrap is at most, centred in the view; #f for the view's width. A column is one of the view's own font, whatever views:text-face draws the text in.")
(options:define-option cursor-visible #t boolean?
  "Whether a view draws its cursors.")
(options:define-option hand-scroll-moves-point #t boolean?
  "Whether a scroll made with the pointer that leaves point outside the view moves point into it.")
(options:define-option holds-all? #t boolean?
  "Whether the buffer holds all of what it shows. False says that more is read as it is needed, so that a place in the text is no part of the whole.")
(options:define-option region-description #f (lambda (v) (or (not v) (procedure? v)))
  "A procedure of a view that returns what describes its region, a string, or #f for its characters and lines; #f for those in every case.")
(options:define-option column-number #f boolean?
  "Whether views:describe-line shows the column after the line.")
(options:define-option point-after-insertion? #f boolean?
  "Whether a view's point where text is inserted stays after the text, and the view follows it; read when the view shows the buffer, and set locally by a buffer's mode.")

(options:define-option show-previews? #t boolean?
  "Whether the page shows what keys and clicks do before Tuna confirms them.")

(tables:define-table previews
  "Commands whose effect the page shows before Tuna runs them, as keys; each value names one of the page's preview kinds, which advice of views:preview-kind may replace or withhold, or is #f for one that shows nothing until Tuna has run it. A command a keymap puts in the place of another with keys:remap!, and with no entry here, shows as that other does; Tuna's screen puts right what the page guessed wrong.")

;; A span with the value hidden marks characters of one line as markup,
;; and one with the value ((hidden . DATUM)) as markup drawn as that datum
;; where it is hidden, as a rule for the characters that ask for one; with
;; (below . #t) in the value too, that datum is drawn under the line that
;; the characters are on while they show.
;; A span with another value is an element, and that says which cursors
;; show the markup it holds in no smaller element: touching, those in it
;; or at either end; line, those anywhere on its lines; none, only those
;; that typing or a search left strictly within that markup. An element
;; does not count the characters to hide at its ends, since an edit moves
;; a span but no number in its value.
(buffers:define-layer markup (evaporate))

;; A span with the value ((hidden . DATUM)) over whole lines, from the
;; first one's start to the last one's end, is markup as an element of
;; line is, drawn as that datum in the lines' place, as a table for the
;; lines that write one. (seen . PLACES) in the value says what of the text
;; the datum shows, or a deletion there would take none of it: a list for
;; each place that holds text by itself, as a cell, of the ranges shown in
;; it, counted from the span's start. (elements . RANGES), counted so too,
;; are the stretches of that text that hold markup the datum does not show,
;; as an element of the other layer does.
(buffers:define-layer markup-lines (evaporate))

;; How text looks where its markup is hidden, as a heading's size that its
;; marks no longer tell: spans drawn as any layer's, but only in a view
;; whose views:hide-markup? is on.
(buffers:define-layer unmarked-look (priority -5) (evaporate))

(tables:define-table span-properties
  "Maps a key of a span's value to a procedure that returns attributes for the span's element.")

(tables:define-table floats
  "What floats over the part of a view that scrolls: maps a procedure of a view and a client, which returns HTML or #f for nothing to float on that client's page, to the views:edge it stands at, start or end. It lies over the view's text and cursors and never over its foot, and neither makes room for it. A click finds only what carries a mark, as views:keymap-mark gives.")

(tables:define-table span-sources
  "Maps a procedure of a view, a client and the start and end of the run drawn, which returns spans as buffers:spans does, to the priority of a layer they draw as.")

(tables:define-table gutter-sources
  "Maps a procedure of a view, a client and the start and end of the run drawn, which returns #f when its column is not drawn there or a list of (position datum) entries, each position a line's start, to the views:gutter-column it draws. A column's width is in ch, a number or a procedure of the view and client that returns one; one 0 wide draws in the gap before the text, beside the whole of its line.")

(define-record-type (%gutter-column %make-gutter-column gutter-column?)
  (sealed #t)
  (fields order name width))

(define (%gutter-width? width) (and (real? width) (>= width 0)))

;; A column's name is part of the attribute its cells carry and of a
;; selector a theme writes, so it is kept to what both take unquoted.
(define (gutter-column order name width)
  (unless (real? order)
    (assertion-violation 'views:gutter-column "not a real number" order))
  (unless (and (string? name) (fx> (string-length name) 0)
               (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\0 c #\9) (char=? c #\-))) (string->list name)))
    (assertion-violation 'views:gutter-column "not a name of lower-case letters, digits and hyphens" name))
  (unless (or (%gutter-width? width) (procedure? width))
    (assertion-violation 'views:gutter-column "neither a non-negative real number nor a procedure" width))
  (%make-gutter-column order name width))

(tables:define-table position-describers
  "Maps a kind's constructor to a procedure of a node of the kind and a view that describes where the view's point is in the node.")

(define-enumeration switch-reason (previous next bury kill) switch-reasons)

(options:define-option skipped-buffer-predicate (lambda (view buffer reason) #f) procedure?
  "A procedure of a view, a buffer and a switch reason that returns true for a buffer views:previous-buffer!, views:next-buffer!, views:replace-buffer! or a killed buffer's views must not show in that view.")

(define-enumeration edge (start center end) %edges)

(define-enumeration direction (forward backward left right) %directions)

(hooks:define-hook fold-opened
  "Called with a view and a fold it opened so that a position in it could be seen, with the view's buffer current: a cursor inside the fold when the view was drawn, or views:reveal!. Inner folds come first.")

(tables:define-table fold-keymap "Keys at a fold's … and label.")

;; START and END are anchors in BUFFER, or numbers while its view waits for a buffer.
(define-record-type (%fold %make-fold %fold?)
  (sealed #t)
  (fields buffer start end label maker))

(hooks:define-hook text-scale-adjusted
  "Called with a buffer, current, after views:text-scale-increase, views:text-scale-decrease or views:text-scale-reset changed its scale; not when they changed a view's own scale.")

(tables:define-table text-scale-keymap
  "Keys that go on scaling the buffer's text after C-x C-+, C-x C-=, C-x C-- or C-x C-0.")

(hooks:define-hook drawn-ranges-changed
  "Called with a view and a buffer, current, when the view's drawn ranges of the buffer differ from what they were after the previous screens.")

(module %internals
  (check-main-thread check-view check-cursor check-node check-option check-position check-live-buffer shown-buffer
   current-view make-new-view! find-view views-showing bound-buffer show-buffer! drop-view! with-view-bound
   switch-buffer! previous-buffer-in! next-buffer-in! replace-buffer-in! previous-buffers-of last-point-of set-last-point-of! previewing-in?
   preview-in! end-preview-in!
   view-record? view-record-dropped? view-record-id view-record-cursors view-record-cursors-set! view-record-moved?
   view-record-narrowing-set! view-record-shown-count body-size-in
   cursor-record? cursor-record-view cursor-record-goal cursor-record-goal-set!
   cursor-record-side cursor-record-side-set! cursor-record-goal-x cursor-record-goal-x-set!
   row-landing? row-landing-position row-landing-side row-landing-goal-x
   spot-position point-of mark-of set-cursor-spots! move-point! add-cursor-at! primary-moved! mark-dirty!
   bounds-of make-spot stop-within fold-from fold-to live-folds folds-holding open-folds! change-folds! tell-opened! replace-folds-in! narrow-view! widen-view! stop-after stop-before
   set-view-option! remove-view-option! own-option? replace-own-option! state-entry view-record-states view-record-states-set!
   place-view! draw-view current-context context-view context-client in-line? make-context children-html drawing? own-element
   claim! drop-unclaimed atom-view-of copy-state-in! keymaps-at note-edit note-kill note-withdrawn after-batch view-facts pointer-item posn-of-item listed-preview-kind input-endpoint note-receipt posn-keymaps forget-client!
   posn-record? make-posn-record posn-record-view posn-record-point posn-record-node posn-record-keymaps
   posn-record-column posn-record-row posn-record-part posn-record-window keymap-id marked-keymaps click-state token-mark text-mark view-mark-text
   view-client page-view! raise-scroll-limit page-to-end! recenter! follows-point? leader-of region-ranges-of
   foot-position edges-in view-edges? view-edges-start view-edges-end view-edges-first view-edges-last view-edges-across view-edges-at-end?
   watch-in move-to-row! bare-answer? skip-undrawn-questions! landing-carried move-rows
   face-attributes title-attributes range-attributes text-spans-html
   anchor-record? anchor-record-id anchor-record-view anchor-record-spot anchor-record-gone?
   new-anchor! forget-anchor! anchor-of-id anchor-drawn-for? drawn-ranges-of drawn-gutter-size
   hidden-markup hides-markup? unseen-markup unseen-in-lines ranges-seen breaks-between hidden-range-lines? hidden-unseen? keymap-mark-text hidden-range-start hidden-range-end hidden-range-element hidden-ends drawn-datum-position set-markup-range! select-by-finger!)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  ;; Positions a view keeps are anchors while it shows a live buffer, and
  ;; plain numbers while it waits for one, as views restored from saved
  ;; data do until their buffer is made.
  ;; PLACE-NUMBER names the place to every page, and PLACE-BY is the
  ;; client whose rest made it, whose page is already there. VERSION
  ;; counts what renumbered the view's rows: an edit, a fold, a narrowing,
  ;; another wrapping; LOG holds the newest of those steps first, and ROWS
  ;; and WRAP are the count and the wrapping they left.
  ;; MOVED? says that every page keeps the primary cursor in view, under
  ;; FOLLOW-NUMBER, from a command that moved it until a hand's rest or a
  ;; page step; FAR-CHECKED? is set once the draw after the move has
  ;; looked whether the cursor went too far for a least move. END-NUMBER,
  ;; from when the view is taken to its end until it is taken from it, is
  ;; the number under which every page keeps the end where tail is on, or
  ;; #f. FOOT is where the foot starts, or #f.
  (define-record-type view-record
    (sealed #t)
    (fields id (mutable name) (mutable buffer) (mutable cursors) (mutable place) (mutable moved?) clients
            (mutable folds) (mutable narrowing) (mutable options) (mutable states)
            (mutable saved?) (mutable host) (mutable dropped?) (mutable shown-count)
            (mutable items) (mutable items-key) (mutable drawn) (mutable next-item) (mutable leader)
            (mutable previous) (mutable next) (mutable preview) (mutable unclaimed?)
            (mutable place-number) (mutable place-by) (mutable place-input) (mutable version) (mutable log) (mutable rows) (mutable wrap)
            (mutable drawn-version) (mutable follow-number) (mutable far-checked?) (mutable end-number) (mutable foot)
            (mutable markup-range) (mutable held-markup) (mutable line-blocks))
    (protocol
      (lambda (new)
        (lambda (id name buffer place folds narrowing saved?)
          (new id name buffer '() place #f (make-eq-hashtable)
               folds narrowing '() '() saved? #f #f 0 (make-eqv-hashtable) #f 0 1 #f
               '() '() #f #f
               (next-number!) #f #f 0 '() #f 'unknown #f 0 #t #f #f #f #f '())))))

  ;; A place is what every page shows of a view, as anchors that edits
  ;; move: SPOT, the start of the row at the top edge, and SHARE of that
  ;; row above the edge; X, the offset across in the view's cells; and
  ;; LEFT, for each line cut across, the start of the piece at the left
  ;; edge and the share of it left of the edge. A place at an edge, KIND
  ;; start, center or end, lays SPOT there, ROWS of the view's lines from
  ;; the edge. A following view's place is the last one a rest or a
  ;; command made.
  (define-record-type place
    (sealed #t)
    (fields kind spot share x left rows))

  (define (position-place spot share x left) (make-place 'position spot share x left #f))

  ;; What a page asked to have drawn: the rows from FROM up to TO, as
  ;; anchors at their starts, or to the view's end where TO is #f, which
  ;; held ROWS rows when it asked; the pieces of each line cut across
  ;; that it named, by an anchor at the line's start; and OTHER, the
  ;; pieces of the lines it did not name. GRANT is what of those rows
  ;; its page is let be drawn.
  (define-record-type ask
    (sealed #t)
    (fields from to rows pieces other grant))

  ;; The rows of an ask that its page is let be drawn: those from the
  ;; anchor FIRST up to the anchor PAST, each #f where the ask's own end
  ;; is as far, and of those none that starts more than ABOVE positions
  ;; before the anchor AT or BELOW after it. AT is the row that stood at
  ;; the page's top edge when it asked. The anchors keep what the page
  ;; asked for drawn through edits around it, and the positions keep
  ;; text put among those rows from growing a screen without limit.
  (define-record-type grant
    (sealed #t)
    (fields first past at above below))

  ;; RANGE-BUFFER is the buffer whose drawn ranges the hook was last told
  ;; hold this client's range. A range can go with no draw to notice it,
  ;; when its client leaves, its view shows another buffer or a screen
  ;; leaves its view out, and this tells each such loss once.
  ;; ASKS counts the asks taken from the page, drawn so that an ask that
  ;; changes nothing drawn still brings the page a screen to ask again
  ;; after. SCREEN-VERSION and EDITS are the view's version last drawn
  ;; for the page and the edits prop drawn with it. STEP is a page step
  ;; drawn for this page alone until it answers. CURSOR-ROWS? says a
  ;; command moved the cursor since the page last asked, so it is drawn
  ;; the cursor's rows where its ask misses them. ROUTES are the rows a
  ;; move by rows walks, each a pair of the first and the one past the
  ;; last, drawn beside the view's own rows for this page to read while
  ;; the move waits. WALK is the rows such a move walks that the view's
  ;; own rows are drawn on to hold meanwhile, or #f. LANDED is a pair: the
  ;; number of the page's last input whose landing answered a move, and
  ;; where that put the primary cursor, until the page tells facts again.
  (define-record-type client-view
    (sealed #t)
    (fields (mutable facts) (mutable told) (mutable ask) (mutable asks)
            (mutable from) (mutable to) (mutable drawn-batch) (mutable sized)
            (mutable range-buffer) (mutable gutter-size) (mutable screen-version) (mutable edits)
            (mutable step) (mutable cursor-rows?) (mutable question) (mutable routes)
            (mutable walk) (mutable seen) (mutable landed))
    (protocol
      (lambda (new)
        (lambda ()
          (new #f 0 #f 0 #f #f -1 #f #f 0 #f #f #f #f #f '() #f #f '(#f . #f))))))

  ;; A step moves the view by BY, a pair of across and down, in lengths
  ;; of the view less OFF of its cells, or in its cells where CELLS? is
  ;; set. NUMBER is the placement's, which a page's element carries out
  ;; once. FROM is the place the page told last before the step, or #f:
  ;; an element made anew while the step is drawn has no place of its own
  ;; to step from.
  (define-record-type page-step
    (sealed #t)
    (fields number by cells? off from))

  ;; A question a page's scroller is drawn until the page answers it.
  ;; KIND is settled, with the number of the placement to read the view
  ;; after as ARGS; row, with an edge of the view and the lines inward
  ;; from it; shown, with the ranges asked about and the version of
  ;; the buffer their positions are counted at; or move, with a count of
  ;; rows, that version, and each cursor's position, side and goal.
  ;; SHOWN, COLUMNS and WRAP?
  ;; are what the answer must still fit: the view as it was when the page
  ;; was asked.
  (define-record-type page-question
    (sealed #t)
    (fields number kind args shown columns wrap?))

  ;; One view of a round of questions, from when its command asks until
  ;; the command leaves the wait. TOLD is the number of the last report
  ;; of the view taken from the page when it was asked.
  (define-record-type open-question
    (sealed #t)
    (fields view buffer client-view (mutable asked) (mutable told)))

  ;; What a page last told of a view, as anchors: the row at the top edge
  ;; and the share of it before the edge, the row at the bottom edge and
  ;; its share, the offset across in cells, each cut line's piece at the
  ;; left edge, the cells that fit, and whether the view showed the
  ;; text's end.
  ;; PLACED is the number of the last place the page laid, or passed
  ;; over under a hand. PIN is the text the page saw at its edges, or #f
  ;; where it told none. TOP-ROW and BOTTOM-ROW are the two rows' numbers
  ;; at ROW-VERSION of the view's rows: an edit can take an anchor's
  ;; text, and the rows are then found by their numbers.
  (define-record-type facts
    (sealed #t)
    (fields top top-share bottom bottom-share x left columns rows at-end? placed pin row-version top-row bottom-row))

  ;; The rows of text a page showed whole, as anchors: FIRST where the
  ;; first of them starts, LAST where the last starts and END where that
  ;; one ends. A row of the view may be many rows of text, so these say
  ;; what a reader sees where the rows at the view's edges do not. NUMBER
  ;; is the page's name for the reading, which a screen gives back with
  ;; where FIRST is after an edit, so the page can lay that text where it
  ;; stood. VERSION is the buffer's that the page read the text at.
  (define-record-type pin
    (sealed #t)
    (fields number version first last end))

  (define (facts-place kind f)
    (make-place kind (facts-top f) (facts-top-share f) (facts-x f) (facts-left f) #f))

  ;; An item's id is its anchor's number in its view, kept while the
  ;; anchor stays at an item's start, so the browser's morph keeps the
  ;; item's element through scrolls and edits elsewhere.
  (define-record-type item-anchor
    (sealed #t)
    (fields name spot (mutable batch) (mutable last)))

  ;; SIDE says which of two places a position laid twice is drawn at,
  ;; as where a line wraps: 1 the one after, with what follows the
  ;; position, or -1 the one before. GOAL is the column a run of moves by
  ;; lines keeps, and GOAL-X the distance from the content's left edge,
  ;; in pixels, that a run of moves by rows keeps.
  (define-record-type cursor-record
    (sealed #t)
    (fields view (mutable point) (mutable mark) (mutable side) (mutable goal) (mutable goal-x))
    (protocol
      (lambda (new)
        (lambda (view point mark) (new view point mark 1 #f #f)))))

  (define-record-type markup-showing
    (sealed #t)
    (fields places range))

  ;; Markup that shows or hides under a held button would move the text a
  ;; drag is taking, so what showed at the press shows until the release,
  ;; wherever the cursors go. UNTIL is #f, or for a selection a finger is
  ;; still making, whose end no page tells, the point and mark it gave
  ;; last: it is being made until something else moves either.
  (define-record-type held-markup
    (sealed #t)
    (fields places range until))

  (define (held-places v showing) (map (lambda (p) (make-spot (view-record-buffer v) p #f)) (markup-showing-places showing)))

  (define (hold-markup! v)
    (let ([b (view-record-buffer v)])
      (when (and b (buffers:live? b) (holds-markup? b))
        (let ([showing (markup-showing-now v)])
          (view-record-held-markup-set! v (make-held-markup (held-places v showing) (markup-showing-range showing) #f))))))

  (define (select-by-finger! v thunk)
    (let* ([b (view-record-buffer v)] [showing (and b (holds-markup? b) (markup-showing-now v))] [places (and showing (held-places v showing))])
      (thunk)
      (let ([held (view-record-held-markup v)] [c (car (view-record-cursors v))])
        (when (and showing (eq? b (view-record-buffer v)) (buffers:live? b) (or (not held) (held-markup-until held)))
          (view-record-held-markup-set! v
            (let ([p (point-of c)] [m (mark-of c)])
              (and m (not (fx= m p))
                   (make-held-markup places (markup-showing-range showing) (cons (make-spot b p #f) (make-spot b m #f))))))))))

  ;; A page that goes without a word never tells of its release, and its
  ;; client is kept a while for it to come back.
  (define (button-held?)
    (let ([connected (web:clients)])
      (exists (lambda (c) (memq c connected)) (vector->list (hashtable-keys presses)))))

  (define (still-held? v held)
    (let ([until (held-markup-until held)] [cs (view-record-cursors v)])
      (if until
          (and (null? (cdr cs)) (fx= (point-of (car cs)) (spot-position (car until))) (eqv? (mark-of (car cs)) (spot-position (cdr until))))
          (button-held?))))

  ;; A hold that is over is dropped, or a selection made again at the same
  ;; places would bring it back.
  (define (markup-showing-now v)
    (let ([held (view-record-held-markup v)])
      (when (and held (not (still-held? v held))) (view-record-held-markup-set! v #f)))
    (let ([held (view-record-held-markup v)])
      (if held
          (make-markup-showing (map spot-position (held-markup-places held)) (held-markup-range held))
          (make-markup-showing (map point-of (view-record-cursors v)) (view-record-markup-range v)))))

  ;; Where a move by rows puts one cursor: POSITION on SIDE, with GOAL-X
  ;; the goal the run of moves keeps.
  (define-record-type row-landing
    (sealed #t)
    (fields position side goal-x))

  (define (reset-cursor-row! c)
    (cursor-record-side-set! c 1)
    (cursor-record-goal-set! c #f)
    (cursor-record-goal-x-set! c #f))

  (define-record-type view-option
    (sealed #t)
    (fields option value owner buffer))

  (define-record-type anchor-record
    (sealed #t)
    (fields id view spot (mutable gone?)))

  (define anchors-by-id (make-eqv-hashtable))
  (define anchors-by-view (make-eq-hashtable))

  (define current-view (make-thread-parameter #f))

  (define by-id (make-eqv-hashtable))
  (define views '())
  (define by-buffer (make-eq-hashtable))
  (define next-id 1)
  (define dirty? #f)

  (define (mark-dirty!) (set! dirty? #t))

  (define (check-view who v)
    (unless (view-record? v)
      (assertion-violation who "not a view" v))
    (when (view-record-dropped? v)
      (assertion-violation who "a dropped view" v))
    (check-main-thread who))

  (define (check-cursor who c)
    (unless (cursor-record? c)
      (assertion-violation who "not a cursor" c))
    (when (view-record-dropped? (cursor-record-view c))
      (assertion-violation who "a cursor of a dropped view" c))
    (check-main-thread who))

  (define (check-live-buffer who b)
    (unless (and (buffers:buffer? b) (buffers:live? b))
      (assertion-violation who "not a live buffer" b)))

  (define (check-node who n)
    (unless (document:node? n)
      (assertion-violation who "not a node" n)))

  (define (check-option who o)
    (unless (options:option? o)
      (assertion-violation who "not an option" o)))

  (define (find-view id) (hashtable-ref by-id id #f))

  (define (views-showing b) (hashtable-ref by-buffer b '()))

  ;; This module defines find, so its own code searches lists with this.
  (define (find-first ok? ls)
    (let ([m (memp ok? ls)]) (and m (car m))))

  (define (add-view! v)
    (let ([all (append views (list v))] [b (view-record-buffer v)])
      (call-with-cancellation-masked
        (lambda (restore)
          (hashtable-set! by-id (view-record-id v) v)
          (set! views all)
          (when b (hashtable-update! by-buffer b (lambda (vs) (cons v vs)) '()))
          (when (fx>= (view-record-id v) next-id)
            (set! next-id (fx+ (view-record-id v) 1)))
          (set! dirty? #t))))
    v)

  (define (spot-position s) (if (fixnum? s) s (buffers:anchor-position s)))

  (define (make-spot b p after?)
    (cond
      [(not b) p]
      [after? (buffers:anchor-after b p)]
      [else (buffers:anchor b p)]))

  (define (point-spot b p)
    (make-spot b p (and b (buffers:with-buffer b (point-after-insertion?)))))

  (define (move-spot s b p after?)
    (if (fixnum? s)
        (make-spot b p after?)
        (begin (buffers:set-anchor! s p) s)))

  (define (buffer-length b) (document:length (buffers:document b)))

  (define (view-length v)
    (let ([b (view-record-buffer v)]) (if b (buffer-length b) 0)))

  (define (check-position who v p)
    (unless (and (fixnum? p) (fx<= 0 p (view-length v)))
      (assertion-violation who "not a position in the view's buffer" p)))

  (define (bounds-of v)
    (let ([n (view-record-narrowing v)])
      (if n
          (values (spot-position (car n)) (spot-position (cdr n)))
          (values 0 (view-length v)))))

  (define (stop-within b lo hi p)
    (let* ([p (fxmax lo (fxmin hi p))] [s (buffers:stop b p)])
      (cond
        [(and s (fx<= lo s hi)) s]
        [(let ([q (buffers:next-stop b p)]) (and q (fx<= q hi) q))]
        [(let ([q (buffers:previous-stop b p)]) (and q (fx>= q lo) q))]
        [else p])))

  (define (point-of c) (spot-position (cursor-record-point c)))

  (define (mark-of c)
    (let ([m (cursor-record-mark c)]) (and m (spot-position m))))

  (define (set-cursor-spots! c point mark)
    (let ([b (view-record-buffer (cursor-record-view c))])
      (cursor-record-point-set! c
        (if (fixnum? (cursor-record-point c)) (point-spot b point) (move-spot (cursor-record-point c) b point #f)))
      (cursor-record-mark-set! c
        (and mark (let ([m (cursor-record-mark c)])
                    (if m (move-spot m b mark #f) (make-spot b mark #f)))))
      (mark-dirty!)))

  ;; The device whose input last acted on a view leads it: a command it
  ;; sends acts on its page. When the leading device's page closes, the
  ;; next page drawn leads.
  (define (leader-of v)
    (let ([c (view-record-leader v)])
      (and c (memq c (web:clients)) c)))

  (define (lead! v)
    (let ([c (web:current-client)])
      (when c (view-record-leader-set! v c))))

  ;; Each cursor move is a new number, an order to every page to keep the
  ;; cursor in view again: a hand may have disarmed a page with no rest
  ;; Tuna took. A page under a hand arms no number.
  (define (follow! v)
    (view-record-follow-number-set! v (next-number!))
    (view-record-moved?-set! v #t)
    (view-record-far-checked?-set! v #f)
    (set! dirty? #t))

  ;; None of these heeds the tail option, which only says whether pages
  ;; are told the number: read here, the option of a buffer shown between
  ;; would decide.
  (define (at-end? v) (and (view-record-end-number v) #t))

  (define (leave-end! v) (view-record-end-number-set! v #f))

  ;; A page a hand moved from the end has let go of its number, and takes
  ;; only one it has not seen.
  (define (keep-end! v) (view-record-end-number-set! v (next-number!)))

  ;; Point a command moves leaves the end it was kept at, but in the
  ;; foot, which no page scrolls to.
  (define (primary-moved! v)
    (lead! v)
    (follow! v)
    (if (cursor-in-foot? v) (keep-shown-end! v) (leave-end! v))
    (for-each-client-view (lambda (c cs) (client-view-cursor-rows?-set! cs #t)) v)
    (note-mover! v))

  (define (foot-position v) (let ([spot (view-record-foot v)]) (and spot (spot-position spot))))

  (define (in-foot? v p) (let ([start (foot-position v)]) (and start (fx>= p start))))

  (define (cursor-in-foot? v) (in-foot? v (point-of (car (view-record-cursors v)))))

  ;; A step to the end leaves the view there as a hand does; and nothing
  ;; follows a cursor in the foot, so then the end is kept however the
  ;; view came to it. The view is where its leading page is: a taller page
  ;; may show the end of what that page reads above. Until that page has
  ;; laid the newest place, it tells of the one a command took it from.
  (define (keep-shown-end! v)
    (let* ([c (leader-of v)] [cs (and c (hashtable-ref (view-record-clients v) c #f))] [f (and cs (client-view-facts cs))])
      (when (and f (facts-at-end? f) (not (at-end? v)) (not (client-view-step cs))
                 (or (eq? (view-record-place-by v) c) (eqv? (facts-placed f) (view-record-place-number v))))
        (keep-end! v))))

  (define (note-mover! v)
    (let ([b (view-record-buffer v)])
      (when b
        (eq-hashtable-set! movers b v)
        (set! history-dirty? #t))))

  ;; A page that has not asked for the view while it shows its buffer is
  ;; drawn a guess: first-guess-rows on the side its place shows, its own
  ;; row among them, and one row past it; around a centre, the place's row
  ;; and one fewer than half each side; a view of no more rows whole. The page
  ;; holds the view unseen until what is drawn covers it, asking for more
  ;; by what it measured, so a guess that falls short costs a round trip
  ;; and never shows the view cut. The count trades a round trip for
  ;; drawing.
  (define first-guess-rows 80)

  ;; Pieces drawn of a line cut across that no page has told of.
  (define first-guess-pieces 4)

  (define (first-guess v doc at kind)
    (let* ([total (scrolled-rows v doc)] [n first-guess-rows] [half (fxquotient n 2)]
           [around (lambda (above below) (cons (fxmax 0 (fx- at above)) (fxmin total (fx+ at below))))])
      (cond
        [(fx<= total n) (cons 0 total)]
        [else
         (case kind
           [(end) (around (fx- n 1) 2)]
           [(center) (around (fx- half 1) half)]
           [else (around 1 n)])])))

  ;; Placement numbers start at a random base, so a page that carried out
  ;; a number before Tuna restarted never takes a new place for one it
  ;; has carried out.
  (define last-placement
    (call-with-port (open-file-input-port "/dev/urandom")
      (lambda (p) (bytevector-uint-ref (get-bytevector-n p 6) 0 (endianness little) 6))))

  (define (next-number!)
    (call-with-cancellation-masked
      (lambda (restore)
        (set! last-placement (fx+ last-placement 1))
        last-placement)))

  ;; Anchors are numbered from the placements' random base, so a number
  ;; kept in another plugin's data from before Tuna restarted never names
  ;; an anchor in other text.
  (define (new-anchor! v b p)
    (let ([a (make-anchor-record (next-number!) v (buffers:anchor b p) #f)])
      (hashtable-set! anchors-by-id (anchor-record-id a) a)
      (hashtable-update! anchors-by-view v (lambda (as) (append as (list a))) '())
      (mark-dirty!)
      a))

  (define (forget-anchor! a)
    (unless (anchor-record-gone? a)
      (anchor-record-gone?-set! a #t)
      (hashtable-delete! anchors-by-id (anchor-record-id a))
      (let* ([v (anchor-record-view a)] [as (remq a (hashtable-ref anchors-by-view v '()))])
        (if (null? as) (hashtable-delete! anchors-by-view v) (hashtable-set! anchors-by-view v as)))
      (mark-dirty!)))

  (define (anchor-of-id id) (hashtable-ref anchors-by-id id #f))

  ;; Where an edit brought two item anchors together, the one that was
  ;; further on keeps its number: its text is what stayed there.
  (define (item-ids v b)
    (let ([version (buffers:version b)])
      (if (eqv? version (view-record-items-key v))
          (view-record-items v)
          (let ([t (make-eqv-hashtable)])
            (vector-for-each
              (lambda (e)
                (let* ([p (spot-position (item-anchor-spot e))] [other (hashtable-ref t p #f)])
                  (when (or (not other) (fx> (item-anchor-last e) (item-anchor-last other)))
                    (hashtable-set! t p e))))
              (hashtable-values (view-record-items v)))
            (let-values ([(ps es) (hashtable-entries t)])
              (vector-for-each (lambda (p e) (item-anchor-last-set! e p)) ps es))
            (view-record-items-set! v t)
            (view-record-items-key-set! v version)
            t))))

  ;; A node the foot starts inside is drawn in the part above it as well,
  ;; and an id two elements have would let the morph put one in the
  ;; other's place.
  (define (item-id ctx start)
    (let ([v (context-view ctx)] [t (context-item-ids ctx)])
      (and t (not (and (context-foot? ctx) (fx< start (context-ws ctx))))
           (let ([e (or (hashtable-ref t start #f)
                        (let ([e (make-item-anchor
                                   (string-append "v" (number->string (view-record-id v)) "-"
                                                  (number->string (view-record-next-item v)))
                                   (buffers:anchor (view-record-buffer v) start) batches start)])
                          (view-record-next-item-set! v (fx+ (view-record-next-item v) 1))
                          (hashtable-set! t start e)
                          e))])
             (item-anchor-batch-set! e batches)
             (view-record-drawn-set! v batches)
             (item-anchor-name e)))))

  ;; Anchors the view's last drawing did not draw are dropped. A batch
  ;; may draw no client, as while a reloaded page opens its stream, and
  ;; its items keep their numbers for the next drawing.
  (define (drop-undrawn-items! v)
    (let ([t (view-record-items v)] [drawn (view-record-drawn v)])
      (let-values ([(ps es) (hashtable-entries t)])
        (vector-for-each (lambda (p e) (when (fx< (item-anchor-batch e) drawn) (hashtable-delete! t p))) ps es))))

  ;; Batches are counted so that a view drawn for a client in this one is
  ;; told from one drawn before: a container may leave a view undrawn.
  (define batches 0)

  (define (anchor-drawn-for? a c)
    (let* ([v (anchor-record-view a)] [b (bound-buffer v)] [cs (hashtable-ref (view-record-clients v) c #f)])
      (and b cs (fx= (client-view-drawn-batch cs) batches) (client-view-from cs)
           (let ([p (spot-position (anchor-record-spot a))])
             (or (fx<= (spot-position (client-view-from cs)) p (spot-position (client-view-to cs)))
                 (in-foot? v p))))))

  (define (drawn-ranges-of v)
    (let ([b (view-record-buffer v)])
      (fold-left
        (lambda (acc s)
          (if (and b (eq? (client-view-range-buffer s) b) (fx= (client-view-drawn-batch s) batches)
                   (client-view-from s))
              (let ([foot (foot-position v)] [run (cons (spot-position (client-view-from s)) (spot-position (client-view-to s)))])
                (if foot
                    (let-values ([(lo hi) (item-bounds v (buffers:document b))]) (cons* run (cons foot hi) acc))
                    (cons run acc)))
              acc))
        '() (vector->list (hashtable-values (view-record-clients v))))))

  (define (drawn-gutter-size v c)
    (let ([cs (hashtable-ref (view-record-clients v) c #f)])
      (if cs (client-view-gutter-size cs) 0)))

  (define changed-ranges '())
  (define ranges-task-posted? #f)

  ;; Views' end of batch comes before the batch's screens are drawn, so
  ;; a change found while drawing is told by a task, which runs once every
  ;; screen is. The drawing may be batch-ended's, which acts for no
  ;; module.
  (define (ranges-changed! v b)
    (unless (exists (lambda (p) (and (eq? (car p) v) (eq? (cdr p) b))) changed-ranges)
      (set! changed-ranges (cons (cons v b) changed-ranges)))
    (unless ranges-task-posted?
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (tell-ranges-changed!)))))
      (set! ranges-task-posted? #t)))

  (define (tell-ranges-changed!)
    (let ([pairs (reverse changed-ranges)])
      (set! changed-ranges '())
      (set! ranges-task-posted? #f)
      (for-each
        (lambda (p)
          (let ([b (cdr p)])
            (when (buffers:live? b)
              (buffers:with-buffer b (drawn-ranges-changed (car p) b)))))
        pairs)))

  (define (forget-range! v cs)
    (let ([b (client-view-range-buffer cs)])
      (when b
        (client-view-range-buffer-set! cs #f)
        (ranges-changed! v b))))

  ;; A screen that leaves a view out does not draw it, so the range it no
  ;; longer holds is found at the end of the next batch.
  (define (forget-undrawn-ranges! v)
    (for-each-client-view
      (lambda (c cs) (when (fx< (client-view-drawn-batch cs) batches) (forget-range! v cs)))
      v))

  (define (view-client v c)
    (let ([t (view-record-clients v)])
      (or (hashtable-ref t c #f)
          (let ([cs (make-client-view)]) (hashtable-set! t c cs) cs))))

  (define (for-each-client-view proc v)
    (let-values ([(cs states) (hashtable-entries (view-record-clients v))])
      (vector-for-each proc cs states)))

  ;; Every page carries out a place whose number it has not seen. BY's
  ;; page is already there, so it takes the number as its own.
  ;; While pages keep the cursor in view no rest makes the place, so a
  ;; view is where its leading page last told after it laid the newest
  ;; place: that is where it comes back to, and where a page new to it
  ;; starts.
  (define (current-place v)
    (let ([f (and (view-record-moved? v) (leading-facts v))])
      (if (and f (eqv? (facts-placed f) (view-record-place-number v)))
          (facts-place 'position f)
          (view-record-place v))))

  (define drawn-places (make-weak-eq-hashtable))

  (define (put-place! v place by)
    (call-with-cancellation-masked
      (lambda (restore)
        (eq-hashtable-delete! drawn-places v)
        (view-record-place-set! v place)
        (view-record-place-number-set! v (next-number!))
        (view-record-place-by-set! v by)
        (view-record-place-input-set! v (let ([n (web:input-number)]) (and n (cons (web:current-client) n))))
        (set! dirty? #t))))

  ;; A page runs its inputs before a report it made after them, so a
  ;; hand's rest told after the input that laid the place is taken over
  ;; it: the hand moved last.
  (define (laid-before? v c after)
    (let ([by (view-record-place-input v)])
      (and by after (eq? (car by) c) (fx<= (cdr by) after))))

  (define (place-all! v place) (put-place! v place #f))

  ;; A place at an edge says where the view lies along its rows. Across
  ;; it stays where it was left.
  (define (place-at! v p edge rows)
    (lead! v)
    (place-all! v (make-place edge (make-spot (view-record-buffer v) p #f) 0.0 (place-x (view-record-place v)) '() rows)))

  ;; A command that lays the view at an edge ends keeping the cursor in
  ;; view, and the end, either of which would undo it. A page that finds
  ;; its end there tells so, and is kept there again.
  (define (place-view! v p edge rows)
    (place-at! v p edge rows)
    (view-record-moved?-set! v #f)
    ;; A place in the foot is the end of the part above.
    (if (in-foot? v p) (keep-end! v) (leave-end! v)))

  (define (tells-landing? v f old)
    (and (not (view-record-moved? v))
         (not (eq? (place-kind (view-record-place v)) 'position))
         (eqv? (facts-placed f) (view-record-place-number v))
         (not (and old (eqv? (facts-placed old) (facts-placed f))))))

  (define (same-place? a b)
    (define (same-spot? x y) (if x (and y (eqv? (spot-position x) (spot-position y))) (not y)))
    (and (eq? (place-kind a) (place-kind b)) (same-spot? (place-spot a) (place-spot b))
         (= (place-share a) (place-share b)) (= (place-x a) (place-x b)) (eqv? (place-rows a) (place-rows b))
         (fx= (length (place-left a)) (length (place-left b)))
         (for-all (lambda (x y) (and (same-spot? (car x) (car y)) (= (cdr x) (cdr y)))) (place-left a) (place-left b))))

  ;; What a page told of one buffer says nothing of another. The view's
  ;; element keeps its size, so the cells that fit it are kept for
  ;; body-size until the page tells them again: a display right after a
  ;; preview asks how big the view is. Only the size is kept, since the
  ;; facts hold anchors into the buffer the view leaves, which may die.
  (define (forget-measured! v)
    (forget-items! v)
    (for-each-client-view
      (lambda (c cs)
        (let ([f (client-view-facts cs)])
          (when (and f (facts-columns f)) (client-view-sized-set! cs (cons (facts-columns f) (facts-rows f)))))
        (take-facts! cs #f)
        (client-view-ask-set! cs #f)
        (client-view-from-set! cs #f)
        (client-view-to-set! cs #f))
      v))

  (define (take-facts! cs f)
    (client-view-facts-set! cs f)
    (client-view-landed-set! cs (cons (car (client-view-landed cs)) #f)))

  (define (forget-items! v)
    (view-record-items-set! v (make-eqv-hashtable))
    (view-record-items-key-set! v #f))

  (define (forget-client! c)
    (for-each (lambda (v) (when (eq? (view-record-leader v) c) (view-record-leader-set! v #f))) views)
    (end-press! c)
    (for-each
      (lambda (v)
        (let ([cs (hashtable-ref (view-record-clients v) c #f)])
          (when cs
            (forget-range! v cs)
            (hashtable-delete! (view-record-clients v) c))))
      views))

  (define (reset-view! v b)
    (let* ([n (if b (buffer-length b) 0)]
           [cursors (list (make-cursor-record v (point-spot b (if b (stop-within b 0 n 0) 0)) #f))])
      (call-with-cancellation-masked
        (lambda (restore)
          (view-record-cursors-set! v cursors)
          (view-record-moved?-set! v #f)
          (view-record-folds-set! v '())
          (view-record-narrowing-set! v #f)
          (view-record-states-set! v '())
          (forget-measured! v)
          (place-all! v (position-place (make-spot b 0 #f) 0.0 0 '()))))))

  (define (make-new-view! id b name)
    (let ([v (make-view-record (or id next-id) name b (position-place 0 0.0 0 '()) '() #f #f)])
      (reset-view! v b)
      (add-view! v)))

  (define (set-shown-buffer! v b)
    (let ([old (view-record-buffer v)])
      (unless (eq? old b)
        (stop-runs-on! v)
        (call-with-cancellation-masked
          (lambda (restore)
            (when old
              (let ([vs (remq v (hashtable-ref by-buffer old '()))])
                (if (null? vs) (hashtable-delete! by-buffer old) (hashtable-set! by-buffer old vs))))
            (when b (hashtable-update! by-buffer b (lambda (vs) (cons v vs)) '()))
            (view-record-buffer-set! v b)
            (view-record-foot-set! v #f)
            (view-record-markup-range-set! v #f)
            (view-record-held-markup-set! v #f)
            (view-record-line-blocks-set! v '())
            (view-record-shown-count-set! v (fx+ (view-record-shown-count v) 1))
            (leave-end! v)
            (rows-replaced! v)))
        (for-each-client-view
          (lambda (c cs) (forget-range! v cs) (client-view-screen-version-set! cs #f))
          v)
        (forget-items! v)
        (for-each forget-anchor! (hashtable-ref anchors-by-view v '())))))

  ;; A command may move point or lay the view before the next draw, and
  ;; what is in the foot decides whether that leaves the end.
  (define (find-foot! v b)
    (with-view-bound v b (lambda () (sync-foot! v b (buffers:document b)))))

  (define (show-buffer! v b)
    (view-record-name-set! v (buffers:name b))
    (set-shown-buffer! v b)
    (reset-view! v b)
    (find-foot! v b))

  (define (drop-view! v)
    (let ([b (view-record-buffer v)])
      (when (and b (buffers:live? b)) (note-left! v b)))
    (forget-view! v))

  (define (forget-view! v)
    (set! history-dirty? #t)
    (let ([all (remq v views)])
      (call-with-cancellation-masked
        (lambda (restore)
          (set-shown-buffer! v #f)
          (hashtable-delete! by-id (view-record-id v))
          (set! views all)
          (view-record-dropped?-set! v #t)
          (set! dirty? #t))))
    (let-values ([(keys vs) (hashtable-entries copies)])
      (vector-for-each (lambda (k c) (when (eq? c v) (hashtable-delete! copies k))) keys vs)))

  (define (map-place pl f)
    (make-place (place-kind pl) (and (place-spot pl) (f (place-spot pl))) (place-share pl) (place-x pl)
                (map (lambda (e) (cons (f (car e)) (cdr e))) (place-left pl)) (place-rows pl)))

  ;; Read from saved data, a kept state's positions are numbers until a
  ;; buffer of the name is made, as a restored view's are. FOLLOW? says
  ;; the view kept the cursor in view as it left the buffer, ENDED? that
  ;; it was at the end.
  (define-record-type kept
    (sealed #t)
    (fields (mutable buffer) (mutable name) (mutable cursors) (mutable place)
            (mutable folds) (mutable narrowing) states follow? ended?))

  (define history-dirty? #f)

  (define movers (make-weak-eq-hashtable))
  (define left-points (make-weak-eq-hashtable))
  (define left-places (make-weak-eq-hashtable))
  (define waiting-points (make-hashtable string-hash string=?))

  (define (internal-buffer? b) (buffers:internal-name? (buffers:name b)))

  ;; B is #f for a view waiting for its buffer.
  (define (kept-of v b)
    (make-kept b (if b (buffers:name b) (view-record-name v))
      (map (lambda (c) (cons (cursor-record-point c) (cursor-record-mark c))) (view-record-cursors v))
      (current-place v) (view-record-folds v) (view-record-narrowing v)
      (view-record-states v) (view-record-moved? v) (at-end? v)))

  (define (bind-kept! k b)
    (let* ([n (buffer-length b)] [spot (lambda (s after?) (make-spot b (fxmin n (spot-position s)) after?))])
      (call-with-cancellation-masked
        (lambda (restore)
          (kept-buffer-set! k b)
          (kept-cursors-set! k (map (lambda (pm) (cons (point-spot b (fxmin n (spot-position (car pm))))
                                                       (and (cdr pm) (spot (cdr pm) #f))))
                                    (kept-cursors k)))
          (kept-place-set! k (map-place (kept-place k) (lambda (s) (spot s #f))))
          (kept-folds-set! k (map (lambda (f) (move-fold f b spot)) (kept-folds k)))
          (kept-narrowing-set! k (let ([r (kept-narrowing k)]) (and r (cons (spot (car r) #f) (spot (cdr r) #t)))))))))

  (define (kept-now k)
    (let ([b (kept-buffer k)])
      (cond
        [b (and (buffers:live? b) b)]
        [(buffers:find (kept-name k)) => (lambda (b) (bind-kept! k b) b)]
        [else #f])))

  (define (kept-for v b)
    (find-first (lambda (k) (eq? (kept-now k) b)) (view-record-previous v)))

  (define (next-now v)
    (fold-right (lambda (x acc) (let ([b (if (string? x) (buffers:find x) x)]) (if (and b (buffers:live? b)) (cons b acc) acc)))
                '() (view-record-next v)))

  (define (previous-buffers-of v)
    (fold-right (lambda (k acc) (let ([b (kept-now k)]) (if b (cons b acc) acc))) '() (view-record-previous v)))

  (define (last-point-of b)
    (and (not (internal-buffer? b))
         (let ([v (eq-hashtable-ref movers b #f)])
           (cond
             [(and v (not (view-record-dropped? v)) (eq? (view-record-buffer v) b)) (point-of (car (view-record-cursors v)))]
             [(eq-hashtable-ref left-points b #f) => buffers:anchor-position]
             [(hashtable-ref waiting-points (buffers:name b) #f)
              => (lambda (p)
                   (let ([a (buffers:anchor b (fxmin p (buffer-length b)))])
                     (eq-hashtable-set! left-points b a)
                     (hashtable-delete! waiting-points (buffers:name b))
                     (buffers:anchor-position a)))]
             [else #f]))))

  ;; As Emacs's last_window_start, a buffer keeps the top line of the
  ;; view its last point came from, so a view that never showed it shows
  ;; it there.
  (define (last-place-of b)
    (let* ([v (eq-hashtable-ref movers b #f)]
           [left (if (and v (not (view-record-dropped? v)) (eq? (view-record-buffer v) b))
                     (left-place v)
                     (eq-hashtable-ref left-places b '(#f . #f)))]
           [pl (car left)])
      (values (and pl (eq? (place-kind pl) 'position) pl) (cdr left))))

  (define (left-place v) (cons (current-place v) (at-end? v)))

  (define (set-last-point-of! b p)
    (eq-hashtable-delete! movers b)
    (hashtable-delete! waiting-points (buffers:name b))
    (eq-hashtable-set! left-points b (buffers:anchor b p))
    (eq-hashtable-delete! left-places b)
    (set! history-dirty? #t))

  (define (note-left! v b)
    (when (let ([m (eq-hashtable-ref movers b #f)])
            (or (not m) (eq? m v) (view-record-dropped? m) (not (eq? (view-record-buffer m) b))))
      (eq-hashtable-delete! movers b)
      (eq-hashtable-set! left-points b (buffers:anchor b (point-of (car (view-record-cursors v)))))
      (eq-hashtable-set! left-places b (left-place v))
      (set! history-dirty? #t)))

  ;; A kept state's anchors stay with the history, so the view takes
  ;; fresh ones: a preview that ends puts the state back as it was.
  (define (show-kept! v b k)
    (view-record-name-set! v (buffers:name b))
    (set-shown-buffer! v b)
    (let*-values ([(n) (buffer-length b)]
                  [(lo hi) (let ([r (kept-narrowing k)])
                             (if r (values (spot-position (car r)) (spot-position (cdr r))) (values 0 n)))]
                  [(fresh) (lambda (s after?) (make-spot b (spot-position s) after?))])
      (call-with-cancellation-masked
        (lambda (restore)
          (view-record-cursors-set! v
            (map (lambda (pm)
                   (make-cursor-record v (point-spot b (stop-within b lo hi (spot-position (car pm))))
                     (and (cdr pm) (fresh (cdr pm) #f))))
                 (kept-cursors k)))
          (view-record-folds-set! v (map (lambda (f) (move-fold f b fresh)) (kept-folds k)))
          (view-record-narrowing-set! v (let ([r (kept-narrowing k)]) (and r (cons (fresh (car r) #f) (fresh (cdr r) #t)))))
          (view-record-states-set! v (kept-states k))
          (view-record-moved?-set! v #f)))
      (forget-measured! v)
      (let ([pl (kept-place k)])
        (place-all! v (map-place pl (lambda (s) (fresh s #f)))))
      (when (kept-follow? k) (follow! v))
      (when (kept-ended? k) (keep-end! v))
      (find-foot! v b)))

  (define (show-at-point! v b p pl ended?)
    (show-buffer! v b)
    (let ([n (buffer-length b)])
      (call-with-cancellation-masked
        (lambda (restore)
          (cursor-record-point-set! (car (view-record-cursors v)) (point-spot b (stop-within b 0 n (fxmin p n))))
          (follow! v)))
      (cond
        [pl (place-all! v (map-place pl (lambda (s) (make-spot b (spot-position s) #f))))]
        ;; No page brings a cursor in the foot into view, so the view
        ;; starts at the end the cursor is beside.
        [(in-foot? v p)
         (place-all! v (make-place 'end (make-spot b (fxmin p n) #f) 0.0 0 '() #f))
         (keep-end! v)])
      (when ended? (keep-end! v))))

  (define (leave! v)
    (let ([b (view-record-buffer v)])
      (when (and b (buffers:live? b))
        (note-left! v b)
        (unless (internal-buffer? b)
          (view-record-previous-set! v
            (cons (kept-of v b) (remp (lambda (k) (eq? (kept-now k) b)) (view-record-previous v))))))))

  (define (enter! v b)
    (let ([k (kept-for v b)] [p (last-point-of b)])
      (when k (view-record-previous-set! v (remq k (view-record-previous v))))
      (cond
        [k (show-kept! v b k)]
        [p (let-values ([(pl ended?) (last-place-of b)]) (show-at-point! v b p pl ended?))]
        [else (show-buffer! v b)])
      (eq-hashtable-set! movers b v)
      (set! history-dirty? #t)
      (mark-dirty!)))

  (define (switch-buffer! v b)
    (unless (eq? (view-record-buffer v) b)
      (leave! v)
      (view-record-next-set! v '())
      (enter! v b)))

  (define (skipped? v b reason) ((skipped-buffer-predicate) v b reason))

  (define (previous-buffer-in! v)
    (let* ([old (view-record-buffer v)] [next (next-now v)]
           [ok? (lambda (b) (and b (not (eq? b old)) (not (memq b next)) (not (skipped? v b 'previous))))]
           [b (or (exists (lambda (k) (let ([b (kept-now k)]) (and (ok? b) b))) (view-record-previous v))
                  (find-first (lambda (b) (and (ok? b) (not (internal-buffer? b)))) (reverse (buffers:all)))
                  (find-first (lambda (b) (and (not (eq? b old)) (kept-for v b) (not (skipped? v b 'previous))))
                              (reverse next)))])
      (when b
        (leave! v)
        (enter! v b)
        (view-record-next-set! v (if old (cons old (remq old next)) next)))
      b))

  (define (next-buffer-in! v)
    (let* ([old (view-record-buffer v)] [next (next-now v)]
           [ok? (lambda (b) (and b (not (eq? b old)) (not (skipped? v b 'next))))]
           [b (or (find-first (lambda (b) (and (ok? b) (kept-for v b))) next)
                  (find-first (lambda (b) (and (ok? b) (not (internal-buffer? b)) (not (kept-for v b)))) (buffers:all))
                  (exists (lambda (k) (let ([b (kept-now k)]) (and (ok? b) b))) (reverse (view-record-previous v))))])
      (when b
        (leave! v)
        (enter! v b)
        (view-record-next-set! v (remq b next)))
      b))

  (define (replace-buffer-in! v reason)
    (let* ([old (view-record-buffer v)]
           [ok? (lambda (b) (and b (not (eq? b old)) (not (skipped? v b reason))))]
           [b (or (exists (lambda (k) (let ([b (kept-now k)]) (and (ok? b) b))) (view-record-previous v))
                  (find-first (lambda (b) (and (ok? b) (not (internal-buffer? b)))) (buffers:all)))])
      (when b
        (when (and old (buffers:live? old)) (note-left! v old))
        (forget-in-history! v old)
        (enter! v b))
      b))

  ;; A view that showed no buffer has none to forget, and #f is what the
  ;; entries still waiting hold for theirs.
  (define (forget-in-history! v b)
    (view-record-previous-set! v (remp (lambda (k) (and b (or (eq? (kept-buffer k) b) (and (not (kept-buffer k)) (string=? (kept-name k) (buffers:name b)))))) (view-record-previous v)))
    (view-record-next-set! v (remp (lambda (x) (if (string? x) (and b (string=? x (buffers:name b))) (eq? x b))) (view-record-next v)))
    (set! history-dirty? #t))

  ;; A preview changes no buffer's last point or top line, so it keeps
  ;; the entries it touches and puts them back when it ends.
  (define-record-type last-entries
    (sealed #t)
    (fields buffer mover point place))

  (define (keep-last-point! before b)
    (when (and b (not (find-first (lambda (e) (eq? (last-entries-buffer e) b)) (vector-ref before 4))))
      (vector-set! before 4
        (cons (make-last-entries b (eq-hashtable-ref movers b #f) (eq-hashtable-ref left-points b #f)
                                 (eq-hashtable-ref left-places b #f))
              (vector-ref before 4)))))

  (define (put-back-last-points! before)
    (define (put-back! table b x) (if x (eq-hashtable-set! table b x) (eq-hashtable-delete! table b)))
    (for-each
      (lambda (e)
        (let ([b (last-entries-buffer e)])
          (put-back! movers b (last-entries-mover e))
          (put-back! left-points b (last-entries-point e))
          (put-back! left-places b (last-entries-place e))))
      (vector-ref before 4)))

  (define (preview-in! v b)
    (unless (view-record-preview v)
      (let ([old (view-record-buffer v)])
        (view-record-preview-set! v
          (vector old (and (or (not old) (buffers:live? old)) (kept-of v old)) (view-record-previous v) (view-record-next v) '()))))
    (unless (eq? (view-record-buffer v) b)
      (let ([before (view-record-preview v)])
        (keep-last-point! before (view-record-buffer v))
        (keep-last-point! before b))
      (leave! v)
      (enter! v b)))

  (define (previewing-in? v) (and (view-record-preview v) #t))

  ;; Puts back a view that waited for its buffer, its positions numbers.
  (define (show-waiting! v k)
    (set-shown-buffer! v #f)
    (view-record-name-set! v (kept-name k))
    (view-record-cursors-set! v (map (lambda (pm) (make-cursor-record v (car pm) (cdr pm))) (kept-cursors k)))
    (view-record-folds-set! v (kept-folds k))
    (view-record-narrowing-set! v (kept-narrowing k))
    (view-record-states-set! v (kept-states k))
    (forget-measured! v)
    (place-all! v (kept-place k))
    (when (kept-follow? k) (follow! v))
    (when (kept-ended? k) (keep-end! v)))

  (define (end-preview-in! v)
    (let ([before (view-record-preview v)])
      (when before
        (view-record-preview-set! v #f)
        (let ([old (vector-ref before 0)] [k (vector-ref before 1)] [b (view-record-buffer v)])
          (cond
            [(not old) (show-waiting! v k)]
            [(and k (buffers:live? old) (not (eq? b old))) (show-kept! v old k)]))
        (put-back-last-points! before)
        (view-record-previous-set! v (vector-ref before 2))
        (view-record-next-set! v (vector-ref before 3))
        (set! history-dirty? #t)
        (mark-dirty!))))

  ;; A view whose buffer is gone keeps its positions as numbers, so a
  ;; buffer made again under the name shows them.
  (define (unbind! v)
    (define (number s) (and s (spot-position s)))
    (let* ([cs (view-record-cursors v)]
           [points (map (lambda (c) (number (cursor-record-point c))) cs)]
           [marks (map (lambda (c) (number (cursor-record-mark c))) cs)]
           [pl (map-place (view-record-place v) number)]
           [folds (map (lambda (f) (move-fold f #f (lambda (s after?) (number s)))) (view-record-folds v))]
           [narrowing (let ([r (view-record-narrowing v)]) (and r (cons (number (car r)) (number (cdr r)))))])
      (commit-positions! v #f cs points marks pl folds narrowing)))

  (define (bind! v b)
    (let* ([n (buffer-length b)]
           [spot (lambda (s after?) (make-spot b (fxmin n (spot-position s)) after?))]
           [narrowing (let ([r (view-record-narrowing v)]) (and r (cons (spot (car r) #f) (spot (cdr r) #t))))]
           [lo (if narrowing (spot-position (car narrowing)) 0)]
           [hi (if narrowing (spot-position (cdr narrowing)) n)]
           [cs (view-record-cursors v)]
           [points (map (lambda (c) (point-spot b (stop-within b lo hi (spot-position (cursor-record-point c))))) cs)]
           [marks (map (lambda (c) (let ([m (cursor-record-mark c)]) (and m (spot m #f)))) cs)]
           [pl (map-place (view-record-place v) (lambda (s) (spot s #f)))]
           [folds (map (lambda (f) (move-fold f b spot)) (view-record-folds v))])
      (commit-positions! v b cs points marks pl folds narrowing)))

  ;; A cancel leaves a view showing its old buffer or its new one, never
  ;; positions of both.
  (define (commit-positions! v b cs points marks pl folds narrowing)
    (call-with-cancellation-masked
      (lambda (restore)
        (let ([ended? (at-end? v)])
          (for-each (lambda (c p m) (cursor-record-point-set! c p) (cursor-record-mark-set! c m)) cs points marks)
          (view-record-folds-set! v folds)
          (view-record-narrowing-set! v narrowing)
          (view-record-states-set! v '())
          (set-shown-buffer! v b)
          (forget-measured! v)
          (place-all! v pl)
          (when ended? (keep-end! v))))))

  (define (bound-buffer v)
    (let ([b (view-record-buffer v)])
      (if (and b (buffers:live? b))
          b
          (begin
            (when b (unbind! v))
            (let ([found (buffers:find (view-record-name v))])
              (and found (begin (bind! v found) found)))))))

  (define (fold-from f) (spot-position (%fold-start f)))
  (define (fold-to f) (spot-position (%fold-end f)))

  (define (move-fold f b spot)
    (%make-fold b (spot (%fold-start f) #t) (spot (%fold-end f) #f) (%fold-label f) (%fold-maker f)))

  (define (live-folds v)
    (let* ([folds (view-record-folds v)]
           [live (filter (lambda (f) (fx< (fold-from f) (fold-to f))) folds)])
      (unless (fx= (length live) (length folds))
        (view-record-folds-set! v live)
        (mark-dirty!))
      live))

  ;; Drawing asks where folds lie for every line and node it draws, so a
  ;; scan of every fold each time makes a draw cost the view's folds times
  ;; its lines. Folds are found by position instead: their ranges sorted
  ;; by start, and the spans they cover, merged where folds overlap, whose
  ;; starts and ends both rise. An index lasts while the view's folds and
  ;; its buffer's version do, since folds move only when either changes.
  ;; Lines drawn as something else are rows as a fold's are, so they are
  ;; among the spans, but no fold, so not among the ranges.
  ;; CARRIED is the rows of the index for the version before, which an
  ;; edit leaves standing away from it.
  (define-record-type fold-index
    (sealed #t)
    (fields folds blocks buffer version ranges spans (mutable rows) (mutable carried)))

  (define fold-indexes (make-weak-eq-hashtable))

  (define (merged-spans ranges)
    (let loop ([rs ranges] [acc '()])
      (cond
        [(null? rs) (list->vector (reverse acc))]
        [(and (pair? acc) (fx< (caar rs) (cdar acc)))
         (loop (cdr rs) (if (fx> (cdar rs) (cdar acc)) (cons (cons (caar acc) (cdar rs)) (cdr acc)) acc))]
        [else (loop (cdr rs) (cons (car rs) acc))])))

  (define (fold-index-of v)
    (let* ([b (view-record-buffer v)] [version (and b (buffers:version b))]
           [i (eq-hashtable-ref fold-indexes v #f)])
      (define (same-folds?)
        (and (eq? (fold-index-folds i) (view-record-folds v)) (eq? (fold-index-blocks i) (view-record-line-blocks v)) (eq? (fold-index-buffer i) b)))
      (define (by-start ranges) (list-sort (lambda (x y) (fx< (car x) (car y))) ranges))
      (if (and i (same-folds?) (eqv? (fold-index-version i) version))
          i
          (let* ([ranges (by-start (map (lambda (f) (cons (fold-from f) (fold-to f))) (live-folds v)))]
                 [blocks (fold-left
                           (lambda (acc k) (let ([s (line-block-from k)] [e (line-block-to k)]) (if (fx< s e) (cons (cons s e) acc) acc)))
                           '() (view-record-line-blocks v))]
                 [carried (and i (same-folds?) (or (fold-index-rows i) (fold-index-carried i)))]
                 [i (make-fold-index (view-record-folds v) (view-record-line-blocks v) b version (list->vector ranges)
                                     (merged-spans (if (null? blocks) ranges (by-start (append blocks ranges)))) #f carried)])
            (eq-hashtable-set! fold-indexes v i)
            i))))

  (define (count-below rs p field)
    (let loop ([lo 0] [hi (vector-length rs)])
      (if (fx= lo hi)
          lo
          (let ([mid (fxsrl (fx+ lo hi) 1)])
            (if (fx< (field (vector-ref rs mid)) p) (loop (fx+ mid 1) hi) (loop lo mid))))))

  (define (fold-holding v p)
    (let* ([spans (fold-index-spans (fold-index-of v))] [i (fx- (count-below spans p car) 1)])
      (and (fx>= i 0)
           (let ([s (vector-ref spans i)]) (and (fx< p (cdr s)) s)))))

  ;; A fold lies within its span, so those holding p start between the
  ;; start of the first span holding p and p itself.
  (define (folds-holding v p)
    (let* ([i (fold-index-of v)] [ranges (fold-index-ranges i)] [spans (fold-index-spans i)]
           [k (count-below spans p cdr)])
      (if (or (fx= k (vector-length spans)) (fx> (car (vector-ref spans k)) p))
          '()
          (let ([from (count-below ranges (car (vector-ref spans k)) car)] [to (count-below ranges (fx+ p 1) car)])
            (let loop ([j (fx- to 1)] [acc '()])
              (if (fx< j from)
                  acc
                  (loop (fx- j 1) (let ([r (vector-ref ranges j)]) (if (fx<= p (cdr r)) (cons r acc) acc)))))))))

  ;; Drawing, motion and the commands that delete all ask this, so none
  ;; hides or passes over what another does not. A range an edit broke
  ;; across lines is shown, since leaving it out would join them, but one
  ;; that stands for whole LINES; and one in a fold is left to the fold.
  (define-record-type hidden-range
    (sealed #t)
    (fields start end element value lines?))

  (define (hidden-range-datum r) (let ([value (hidden-range-value r)]) (if (pair? value) (cdar value) "")))

  (define (hidden-unseen? r) (equal? (hidden-range-datum r) ""))

  (define (hidden-ends r) (cons (hidden-range-start r) (hidden-range-end r)))

  ;; Most buffers have no markup to hide, and this is asked several times
  ;; in every motion, so it must cost them next to nothing.
  (define (holds-markup? b) (or (buffers:spans? b markup) (buffers:spans? b markup-lines)))

  (define (hides-markup? v b) (and (holds-markup? b) (with-view-bound v b hide-markup?)))

  (define (hidden-markup v b from to)
    (let ([marked (if (holds-markup? b) (marked-ranges b from to) '())])
      (if (or (null? marked) (not (with-view-bound v b hide-markup?)))
          '()
          (let ([doc (buffers:document b)] [showing (markup-showing-now v)])
            (filter (lambda (r) (and (drawable? v doc r) (not (markup-shown? b doc showing (hidden-range-element r))))) marked)))))

  (define (drawable? v doc r)
    (let ([start (hidden-range-start r)] [end (hidden-range-end r)])
      (and (fx< start end)
           (if (hidden-range-lines? r)
               (not (cut-short? v start end))
               (fx= (document:line doc start) (document:line doc end)))
           (not (folded-whole? v start end)))))

  ;; Lines drawn as one thing cannot be drawn in part, as a view narrowed
  ;; to some of them or a fold over some of them needs.
  (define (cut-short? v start end)
    (let-values ([(lo hi) (bounds-of v)])
      (or (fx< start lo) (fx> end hi)
          (and (pair? (view-record-folds v))
               (or (exists (lambda (f) (fx< (car f) start (cdr f))) (folds-holding v start))
                   (let* ([ranges (fold-index-ranges (fold-index-of v))] [k (count-below ranges start car)])
                     (and (fx< k (vector-length ranges)) (fx< (car (vector-ref ranges k)) end))))))))

  (define (underdrawn-markup v b from to)
    (let ([marked (if (hides-markup? v b)
                      (filter (lambda (r) (let ([value (hidden-range-value r)]) (and (pair? value) (assq 'below value)))) (marked-ranges b from to))
                      '())])
      (if (null? marked)
          '()
          (let ([doc (buffers:document b)] [showing (markup-showing-now v)])
            (filter (lambda (r) (and (drawable? v doc r) (markup-shown? b doc showing (hidden-range-element r)))) marked)))))

  (define (marked-ranges b from to)
    (let-values ([(hidden elements) (partition (lambda (s) (let ([v (caddr s)]) (or (eq? v 'hidden) (pair? v)))) (buffers:spans (buffers:layer b markup) from to))]
                 [(lines) (marked-lines b from to)])
      (let loop ([hidden hidden] [elements elements] [open '()] [acc '()])
        (cond
          [(null? hidden)
           (if (null? lines)
               (reverse acc)
               (list-sort (lambda (x y) (fx< (hidden-range-start x) (hidden-range-start y))) (append lines (reverse acc))))]
          [(and (pair? elements) (fx<= (caar elements) (caar hidden)))
           (loop hidden (cdr elements) (cons (car elements) open) acc)]
          [else
           (let* ([start (caar hidden)] [end (cadar hidden)] [value (caddar hidden)] [open (filter (lambda (e) (fx> (cadr e) start)) open)])
             (loop (cdr hidden) elements open
                   (cons (make-hidden-range start end (or (innermost open end) (list start end 'touching))
                                            value #f)
                         acc)))]))))

  (define (marked-lines b from to)
    (map (lambda (s) (make-hidden-range (car s) (cadr s) (list (car s) (cadr s) 'touching) (caddr s) #t))
         (buffers:spans (buffers:layer b markup-lines) from to)))

  (define (seen-places r)
    (let ([start (hidden-range-start r)] [end (hidden-range-end r)] [seen (assq 'seen (hidden-range-value r))])
      (define (at offset) (fxmin end (fx+ start offset)))
      (if seen (map (lambda (place) (map (lambda (x) (cons (at (car x)) (at (cdr x)))) place)) (cdr seen)) '())))

  ;; From START to END less RANGES, which are in order of their starts.
  (define (without ranges start end)
    (let loop ([rs ranges] [from start] [acc '()])
      (define (with to) (if (fx< from to) (cons (cons from to) acc) acc))
      (if (null? rs)
          (reverse (with end))
          (loop (cdr rs) (fxmax from (cdar rs)) (with (fxmin end (caar rs)))))))

  (define (in-order ranges) (list-sort (lambda (x y) (fx< (car x) (car y))) ranges))

  (define (seen-in r) (apply append (seen-places r)))

  (define (unseen-in r) (without (seen-in r) (hidden-range-start r) (hidden-range-end r)))

  (define (elements-in r)
    (let ([start (hidden-range-start r)] [end (hidden-range-end r)] [elements (assq 'elements (hidden-range-value r))])
      (if elements (map (lambda (e) (cons (fxmin end (fx+ start (car e))) (fxmin end (fx+ start (cdr e))))) (cdr elements)) '())))

  ;; What the user sees of START to END, in order. Markup of an element the
  ;; user cannot see goes only with all of the element: one that lies
  ;; between the two, or for a deletion, which is TAKEN?, one whose every
  ;; character the user sees does, though its markup lies outside them.
  (define (ranges-seen v b start end taken?)
    (define (inside? e) (and (fx<= start (car e)) (fx<= (cdr e) end)))
    (define (overlapping from to) (lambda (x) (and (fx< (car x) to) (fx< from (cdr x)))))
    (define (emptied? seen) (and taken? (pair? seen) (for-all inside? seen)))
    ;; What a narrowing leaves out is not the command's to delete.
    (define (in-bounds? e) (let-values ([(lo hi) (bounds-of v)]) (and (fx<= lo (car e)) (fx<= (cdr e) hi))))
    (define (outer-elements)
      (filter (lambda (e) (and (not (inside? e)) (in-bounds? e) (emptied? (without (in-order (map hidden-ends (unseen-markup v b (car e) (cdr e)))) (car e) (cdr e)))))
              (fold-left (lambda (acc s) (if (or (eq? (caddr s) 'hidden) (pair? (caddr s))) acc (cons (cons (car s) (cadr s)) acc)))
                         '() (if taken? (buffers:spans (buffers:layer b markup) start end) '()))))
    (define (block-elements r)
      (let ([seen (seen-in r)])
        (filter (lambda (e) (or (inside? e) (emptied? (filter (overlapping (car e) (cdr e)) seen)))) (elements-in r))))
    (define (seen-through-markup)
      (let-values ([(blocks others) (partition hidden-range-lines? (hidden-markup v b start end))])
        (let* ([blocks (map (lambda (r) (cons r (block-elements r))) (remp (lambda (r) (inside? (hidden-ends r))) blocks))]
               [outer (outer-elements)]
               [taken (append outer (apply append (map cdr blocks)))]
               [lo (fold-left (lambda (m e) (fxmin m (car e))) start taken)] [hi (fold-left (lambda (m e) (fxmax m (cdr e))) end taken)]
               [others (if (and (fx= lo start) (fx= hi end)) others (remp hidden-range-lines? (hidden-markup v b lo hi)))])
          (without
            (in-order
              (append
                (filter (lambda (x) (not (exists (lambda (e) (and (fx<= (car e) (car x)) (fx<= (cdr x) (cdr e)))) outer)))
                        (map hidden-ends
                             (filter (lambda (r) (and (hidden-unseen? r) (let ([e (hidden-range-element r)]) (not (inside? (cons (car e) (cadr e))))))) others)))
                (apply append
                  (map (lambda (block)
                         (let ([r (car block)])
                           (filter (overlapping lo hi)
                                   (without (in-order (append (seen-in r) (cdr block))) (hidden-range-start r) (hidden-range-end r)))))
                       blocks))))
            lo hi))))
    (cond
      [(hides-markup? v b) (seen-through-markup)]
      [(fx= start end) '()]
      [else (list (cons start end))]))

  ;; What a page of text has between each of RANGES and the next where both
  ;; are in places of one datum: a tab for each place on, or a line break
  ;; where the next is on another line; or else nothing.
  (define (breaks-between v b ranges)
    (if (or (null? ranges) (null? (cdr ranges)))
        '()
        (let* ([doc (buffers:document b)]
               [blocks (map (lambda (r) (cons r (list->vector (map caar (filter pair? (seen-places r))))))
                            (filter hidden-range-lines? (hidden-markup v b (caar ranges) (cdar (last-pair ranges)))))])
          (define (between p q)
            (let ([block (find-first (lambda (x) (and (fx<= (hidden-range-start (car x)) p) (fx< q (hidden-range-end (car x))))) blocks)])
              (if (not block)
                  ""
                  (let* ([starts (cdr block)] [to (fx- (count-below starts (fx+ q 1) values) 1)])
                    (let loop ([k (fxmax 0 (fx- (count-below starts (fx+ p 1) values) 1))] [acc '()])
                      (if (fx>= k to)
                          (list->string (reverse acc))
                          (loop (fx+ k 1)
                                (cons (if (fx= (document:line doc (vector-ref starts k)) (document:line doc (vector-ref starts (fx+ k 1)))) #\tab #\newline)
                                      acc))))))))
          (let loop ([rs ranges])
            (if (null? (cdr rs)) '() (cons (between (cdar rs) (caadr rs)) (loop (cdr rs))))))))

  (define (unseen-in-lines v b from to)
    (apply append
      (map (lambda (r) (filter (lambda (x) (and (fx< (car x) to) (fx< from (cdr x)))) (unseen-in r)))
           (filter hidden-range-lines? (hidden-markup v b from to)))))

  ;; What is drawn as nothing: what is drawn as something is seen, and
  ;; its two ends are two places.
  (define (unseen-markup v b from to)
    (filter hidden-unseen? (hidden-markup v b from to)))

  (define (innermost elements end)
    (fold-left
      (lambda (best e)
        (if (and (fx>= (cadr e) end) (or (not best) (fx< (fx- (cadr e) (car e)) (fx- (cadr best) (car best))))) e best))
      #f elements))

  (define (markup-shown? b doc showing element)
    (let ([start (car element)] [end (cadr element)] [range (markup-showing-range showing)])
      (or (and range (fx< (spot-position (car range)) end) (fx< start (spot-position (cdr range))))
          (exists
            (lambda (p)
              (case (caddr element)
                [(line) (fx<= (document:line doc start) (document:line doc p) (document:line doc end))]
                [(none)
                 (and (fx< start p end)
                      (exists (lambda (r) (and (fx< (hidden-range-start r) p (hidden-range-end r)) (equal? (hidden-range-element r) element)))
                              (marked-ranges b (fx- p 1) p)))]
                [else (fx<= start p end)]))
            (markup-showing-places showing)))))

  (define (folded-whole? v start end)
    (and (pair? (view-record-folds v)) (exists (lambda (f) (and (fx<= (car f) start) (fx<= end (cdr f)))) (folds-holding v start))))

  (define (set-markup-range! v start end)
    (let ([b (view-record-buffer v)])
      (view-record-markup-range-set! v (and start (cons (make-spot b start #f) (make-spot b end #t))))
      (mark-dirty!)))

  ;; The markup hidden without a break on each side of P, whose two ends
  ;; are one place on the page: P twice where there is none.
  (define (hidden-run v b p)
    (define size (buffer-length b))
    (values
      (let back ([s p])
        (let ([r (and (fx> s 0) (find-first (lambda (r) (and (fx< (hidden-range-start r) s) (fx<= s (hidden-range-end r)))) (unseen-markup v b (fx- s 1) s)))])
          (if r (back (hidden-range-start r)) s)))
      (let on ([e p])
        (let ([r (and (fx< e size) (find-first (lambda (r) (and (fx<= (hidden-range-start r) e) (fx< e (hidden-range-end r)))) (unseen-markup v b e (fx+ e 1))))])
          (if r (on (hidden-range-end r)) e)))))

  (define (hidden-around v b p)
    (and (fx> p 0) (find-first (lambda (r) (fx< (hidden-range-start r) p (hidden-range-end r))) (hidden-markup v b (fx- p 1) p))))

  (define (passed-over v b p)
    (or (find-first (lambda (f) (fx< (car f) p (cdr f))) (folds-holding v p))
        (and (holds-markup? b)
             (or (let-values ([(s e) (hidden-run v b p)]) (and (fx< s p e) (cons s e)))
                 (let ([r (hidden-around v b p)]) (and r (hidden-ends r)))))))

  ;; A cursor taken from OLD into hidden markup goes to the end of it that
  ;; it meets, or past it from there, as Emacs moves point out of invisible
  ;; text after a command. Between two hidden ranges it stays, where the
  ;; last character of an element was deleted and its next text is to go. Typing
  ;; leaves a cursor in markup it has just made, which then shows, so that
  ;; a link's address can be typed. An element that a cursor in it shows
  ;; takes one anywhere.
  (define (out-of-markup v b old p)
    (let ([r (and (not (fx= old p)) (hidden-around v b p))])
      (if (and r (eq? (caddr (hidden-range-element r)) 'none))
          (let-values ([(s e) (if (hidden-unseen? r) (hidden-run v b p) (values (hidden-range-start r) (hidden-range-end r)))])
            (if (if (fx< old p) (fx= old s) (not (fx= old e))) e s))
          p)))

  ;; Inner folds are told first, so the maker of an outer one finds the
  ;; inner ones already open.
  (define (open-folds! v hides?)
    (let ([opened (filter hides? (live-folds v))])
      (unless (null? opened)
        (change-folds! v opened (filter (lambda (f) (not (memq f opened))) (view-record-folds v)))
        (mark-dirty!))
      (list-sort (lambda (x y) (fx> (fold-from x) (fold-from y))) opened)))

  ;; CHANGED, the folds made or opened, renumber the rows they touch: for
  ;; a fold opened, those it touched while it was there. Numbering a
  ;; view's rows anew walks the rows of every fold, so only the first
  ;; change since a draw is told as a step, as a key that folds or
  ;; unfolds makes one; more of them before the next draw, as a command
  ;; that folds every heading makes, replace every row.
  (define (change-folds! v changed folds)
    (renumber-around! v (map (lambda (f) (cons (fold-from f) (fold-to f))) changed)
                      (lambda () (view-record-folds-set! v folds))))

  (define (renumber-around! v ranges change!)
    (let ([b (view-record-buffer v)])
      (cond
        [(not (and b (view-record-rows v))) (change!)]
        [(eqv? (view-record-version v) (view-record-drawn-version v))
         (with-view-bound v b
           (lambda ()
             (let ([doc (buffers:document b)])
               (let-values ([(a z) (whole-stretches v doc
                                     (apply fxmin (map car ranges))
                                     (apply fxmax (map cdr ranges)))])
                 (change!)
                 (step-change! v doc a z a 'as-now)))))]
        [else
         (change!)
         (renumbered! v)])))

  (define-record-type line-block
    (sealed #t)
    (fields start end datum places?))

  (define (line-block-from k) (spot-position (line-block-start k)))
  (define (line-block-to k) (spot-position (line-block-end k)))

  ;; Which lines are drawn so follows the cursors, so it is settled as a
  ;; view is drawn; between draws its rows are those of the last one.
  (define (sync-line-blocks! v b doc)
    (define (same? k r)
      (and (fx= (line-block-from k) (hidden-range-start r)) (fx= (line-block-to k) (hidden-range-end r))
           (equal? (line-block-datum k) (hidden-range-datum r))))
    (let* ([was (view-record-line-blocks v)]
           [now (if (and (holds-markup? b) (hide-markup?)) (filter hidden-range-lines? (hidden-lines v b doc)) '())])
      (unless (and (fx= (length was) (length now)) (for-all same? was now))
        (let ([changed (append (map (lambda (k) (cons (line-block-from k) (line-block-to k)))
                                    (remp (lambda (k) (exists (lambda (r) (same? k r)) now)) was))
                               (map hidden-ends (remp (lambda (r) (exists (lambda (k) (same? k r)) was)) now)))])
          (renumber-around! v changed
            (lambda ()
              (view-record-line-blocks-set! v
                (map (lambda (r)
                       (make-line-block (make-spot b (hidden-range-start r) #t) (make-spot b (hidden-range-end r) #f) (hidden-range-datum r)
                                        (and (assq 'seen (hidden-range-value r)) #t)))
                     now))))))))

  (define (hidden-lines v b doc)
    (let ([lines (marked-lines b 0 (document:length doc))])
      (if (null? lines)
          '()
          (let ([showing (markup-showing-now v)])
            (filter (lambda (r) (and (drawable? v doc r) (not (markup-shown? b doc showing (hidden-range-element r))))) lines)))))

  (define (tell-opened! v b opened)
    (for-each (lambda (f) (buffers:with-buffer b (fold-opened v f))) opened))

  ;; The view is drawn when this runs, which may be in batch-ended's
  ;; drawing, acting for no module, so the makers are told by a task.
  (define (open-folds-at-cursors! v)
    (unless (or (null? (view-record-folds v))
                (not (exists (lambda (c) (fold-holding v (point-of c))) (view-record-cursors v))))
      (let* ([points (map point-of (view-record-cursors v))]
             [opened (open-folds! v (lambda (f)
                                      (let ([s (fold-from f)] [e (fold-to f)])
                                        (exists (lambda (p) (fx< s p e)) points))))]
             [b (view-record-buffer v)])
        (unless (null? opened)
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (when (and (not (view-record-dropped? v)) (eq? (view-record-buffer v) b) (buffers:live? b))
                    (tell-opened! v b opened))))))))))

  (define (merge-cursors! v)
    (let loop ([cs (view-record-cursors v)] [seen '()] [kept '()])
      (cond
        [(null? cs)
         (unless (fx= (length kept) (length (view-record-cursors v)))
           (view-record-cursors-set! v (reverse kept)))]
        [(memv (point-of (car cs)) seen) (loop (cdr cs) seen kept)]
        [else (loop (cdr cs) (cons (point-of (car cs)) seen) (cons (car cs) kept))])))

  (define (set-view-option! who v option value owner buffer)
    (guard (c [(and (message-condition? c) (not (cancelled? c)))
               (apply assertion-violation who (condition-message c)
                      (if (irritants-condition? c) (condition-irritants c) '()))])
      (options:with ([option value]) #f))
    (view-record-options-set! v
      (append (remp (lambda (e) (and (eq? (view-option-option e) option) (eq? (view-option-buffer e) buffer))) (view-record-options v))
              (list (make-view-option option value owner buffer))))
    (mark-dirty!))

  (define (option-holds? v e) (let ([b (view-option-buffer e)]) (or (not b) (eq? b (view-record-buffer v)))))

  (define (own-option? v option)
    (exists (lambda (e) (and (eq? (view-option-option e) option) (option-holds? v e))) (view-record-options v)))

  (define (replace-own-option! who v option value)
    (let ([e (car (memp (lambda (e) (and (eq? (view-option-option e) option) (option-holds? v e))) (view-record-options v)))])
      (set-view-option! who v option value (view-option-owner e) (view-option-buffer e))))

  (define (remove-view-option! v option)
    (view-record-options-set! v
      (remp (lambda (e) (and (eq? (view-option-option e) option) (option-holds? v e))) (view-record-options v)))
    (mark-dirty!))

  (define (call-with-view-options v thunk)
    (let loop ([options (view-record-options v)])
      (cond
        [(null? options) (thunk)]
        [(not (option-holds? v (car options))) (loop (cdr options))]
        [else
         (options:with ([(view-option-option (car options)) (view-option-value (car options))])
           (loop (cdr options)))])))

  ;; Node state is kept against an anchor right after the node's opening,
  ;; which reports itself deleted once the node is.
  (define (state-entry v node)
    (let ([b (bound-buffer v)] [at (fx+ (document:node-start node) 1)])
      (unless (and b (fx<= at (buffer-length b)))
        (assertion-violation 'views:node-state "not a node of the view's buffer" node))
      (let ([live (filter (lambda (e) (not (buffers:anchor-deleted? (car e)))) (view-record-states v))])
        (view-record-states-set! v live)
        (values b at (find-first (lambda (e) (fx= (buffers:anchor-position (car e)) at)) live)))))

  (define (whole-node? n)
    (or (document:atom? n)
        (let ([k (buffers:kind (document:node-kind n))]) (and k (buffers:kind-whole? k)))))

  (define (child-of doc n m)
    (let ([ns (document:node-start n)])
      (let loop ([m m])
        (let ([parent (document:enclosing doc (document:node-start m))])
          (if (fx= (document:node-start parent) ns) m (loop parent))))))

  ;; A line longer than this many positions is drawn in segments cut at
  ;; fixed offsets from its start, so that a draw costs what is near the
  ;; view whatever a line's length. Where lines do not wrap, a longer
  ;; segment draws more of a line beyond the window, and a shorter one
  ;; more elements for the same text: 512 drew a binary's screen with the
  ;; least HTML and time, and a one-line file's within a sixth of 256's.
  (define segment-length
    (let ([n 512])
      ;; The index reads a line as long by this length alone, so a line
      ;; cut where lines wrap must be longer than it.
      (assert (fx<= n wrap-whole-length))
      n))

  (define (child-within doc n x)
    (and (fx< (document:node-start n) (document:node-start x) (document:node-end n))
         (child-of doc n x)))

  (define row-indexes (make-weak-eq-hashtable))

  (define (kind-whole? name)
    (let ([k (buffers:kind name)]) (and k (buffers:kind-whole? k) #t)))

  ;; A datum a kind draws inside the buffer's own content is a document of
  ;; its own, small and drawn whole, so its rows are counted afresh and
  ;; never kept for the buffer.
  (define (buffer-index b doc)
    (if (not (eq? doc (buffers:document b)))
        (make-row-index doc 0 whole-node? segment-length)
        (let ([idx (hashtable-ref row-indexes b #f)])
          (if (and idx (fx= (row-index-version idx) (buffers:version b)))
              idx
              (let ([idx (make-row-index doc (buffers:version b) whole-node? segment-length)])
                (hashtable-set! row-indexes b idx)
                idx)))))

  ;; Where lines wrap, a long line is counted as its pieces, which only an
  ;; index whose text is read for long lines counts. Its buffer's index is
  ;; read once, the first time a view that wraps counts on it, and kept
  ;; read through edits, so a view that does not wrap never pays for it.
  (define (index-of v doc)
    (let* ([b (view-record-buffer v)] [idx (buffer-index b doc)])
      (if (and (wrap-lines) (not (row-index-read? idx)))
          (let ([read (row-index-read idx doc)])
            (when (eq? doc (buffers:document b))
              (hashtable-set! row-indexes b read))
            read)
          idx)))

  (define (check-row-index! b)
    (let ([idx (hashtable-ref row-indexes b #f)])
      (when (and idx (row-index-kinds-changed? idx kind-whole?))
        (hashtable-delete! row-indexes b))))

  (define (list-head-at-most xs n)
    (let loop ([xs xs] [n n] [acc '()])
      (if (or (null? xs) (fx= n 0)) (reverse acc) (loop (cdr xs) (fx- n 1) (cons (car xs) acc)))))

  ;; The stretch of the buffer whose rows the edit made anew, as the
  ;; index kept through it says, and how long the line the edit starts
  ;; in was before it, where the index kept that line apart; all of the
  ;; buffer where no index was kept.
  (define (note-row-edit! b edit)
    (let ([idx (hashtable-ref row-indexes b #f)] [version (buffers:edit-version edit)] [doc (buffers:document b)])
      (cond
        [(and idx (fx= (row-index-version idx) (fx- version 1)))
         (let-values ([(was) (row-index-line-length idx (buffers:edit-start edit))]
                      [(next a z)
                       (row-index-update idx doc version (buffers:edit-start edit)
                                         (buffers:piece-length (buffers:edit-removed edit))
                                         (buffers:piece-length (buffers:edit-inserted edit))
                                         (buffers:piece-document (buffers:edit-removed edit))
                                         (buffers:piece-document (buffers:edit-inserted edit)) whole-node?)])
           (hashtable-set! row-indexes b next)
           (eq-hashtable-set! last-edits b
             (make-edit-step version (buffers:edit-start edit) (buffers:piece-length (buffers:edit-removed edit))
                             (buffers:piece-length (buffers:edit-inserted edit)) a z))
           (values a z was))]
        [else
         (hashtable-delete! row-indexes b)
         (eq-hashtable-delete! last-edits b)
         (values 0 (document:length doc) #f)])))

  (define (row-counting) (if (wrap-lines) (row-count pieces) (row-count lines)))

  (define (item-bounds v doc)
    (let-values ([(lo hi) (bounds-of v)])
      (values (fxmax lo 1) (fxmin hi (fx- (document:length doc) 1)))))

  ;; A line longer than a piece is cut where the row index starts it,
  ;; into the pieces the index counts of it, whatever the view shows of
  ;; it, so every draw and every count cut it alike. The row the view
  ;; shows of it ends at END, and holds its pieces from FIRST up to UPTO:
  ;; all of them, but where the view starts or the row ends inside it.
  ;; What a fold joins to the line lengthens its last piece and adds none.
  (define-record-type cut-line
    (sealed #t)
    (fields node start end piece pieces first upto))

  (define (cut-of len wrap?)
    (if wrap?
        (values wrap-piece-length (wrapped-pieces len))
        (values segment-length (fxquotient (fx+ len (fx- segment-length 1)) segment-length))))

  ;; RS to END is a row of a view that starts at LO.
  (define (cut-line-at v doc lo rs end) (cut-line-under v doc lo rs end (and (wrap-lines) #t)))

  ;; The cut under one wrapping or the other, whichever the view has: a
  ;; change of wrapping maps a place from the old cut to the new.
  (define (cut-line-under v doc lo rs end wrap?)
    (let-values ([(kind s e) (row-index-block-at (index-of v doc) doc rs)])
      (and (eq? kind 'line)
           (let-values ([(piece pieces) (cut-of (fx- e s) wrap?)])
             (and (fx> pieces 1)
                  (let ([whole (make-cut-line (document:enclosing doc s) s end piece pieces 0 pieces)])
                    (if (and (fx<= lo s) (fx>= end e))
                        whole
                        (make-cut-line (cut-line-node whole) s end piece pieces
                          (if (fx<= lo s) 0 (let-values ([(a z i) (cut-piece-at v doc whole (fxmin lo (fx- end 1)))]) i))
                          (if (fx>= end e) pieces (least 0 pieces (lambda (i) (fx>= (cut-edge v doc whole i) end))))))))))))

  (define (shown-pieces cut) (fx- (cut-line-upto cut) (cut-line-first cut)))

  (define (least lo hi holds?)
    (if (fx>= lo hi)
        hi
        (let ([m (fxquotient (fx+ lo hi) 2)])
          (if (holds? m) (least lo m holds?) (least (fx+ m 1) hi holds?)))))

  ;; A piece's edge is a fixed offset from its line's start, moved on past
  ;; a fold, an inline node or a grapheme cluster that holds it, so that
  ;; what is drawn whole is never split. Edges moved on may meet, and the
  ;; piece between them is empty.
  (define (cut-edge v doc cut i)
    (let ([n (cut-line-node cut)] [s (cut-line-start cut)] [end (cut-line-end cut)])
      (if (fx>= i (cut-line-pieces cut))
          end
          (let loop ([c (fx+ s (fx* i (cut-line-piece cut)))])
            (cond
              [(fx<= c s) s]
              [(fx>= c end) end]
              [(fold-holding v c) => (lambda (f) (loop (cdr f)))]
              [(let ([x (document:enclosing doc c)])
                 (and x (not (fx= (document:node-start x) (document:node-start n))) (child-within doc n x)))
               => (lambda (child) (loop (document:node-end child)))]
              [(document:grapheme-boundary? doc c) c]
              [else (loop (fx+ c 1))])))))

  ;; The piece holding P, as its start, its end and its index: the least
  ;; of those that start where it does. A node in the line moves every
  ;; edge inside it to its end, so the edges are searched by halves, which
  ;; costs no step per piece's length of the node.
  (define (cut-piece-at v doc cut p)
    (define (edge i) (cut-edge v doc cut i))
    (let* ([pieces (cut-line-pieces cut)]
           [top (fxmin pieces (fx+ (fxquotient (fx- p (cut-line-start cut)) (cut-line-piece cut)) 1))]
           [i0 (fx- (least 0 top (lambda (i) (fx> (edge i) p))) 1)]
           [a (edge i0)])
      (values a
              (edge (least (fx+ i0 1) pieces (lambda (j) (fx> (edge j) a))))
              (least 0 i0 (lambda (i) (fx= (edge i) a))))))

  ;; A page names a line's pieces from 0 at the first the view shows.
  (define (shown-piece v doc cut p)
    (let-values ([(a z i) (cut-piece-at v doc cut (fxmax (cut-line-start cut) (fxmin p (fx- (cut-line-end cut) 1))))])
      (fxmax 0 (fx- i (cut-line-first cut)))))

  ;; A fold's mark stands where the first thing it hides in the view was:
  ;; a character, or a node it hides whole. A fold that hides only the
  ;; openings and closings of nodes hides nothing drawn, and has none.
  (define (fold-mark-position doc f lo)
    (define (hidden? n) (and (fx>= (document:node-start n) (car f)) (fx<= (document:node-end n) (cdr f))))
    (let scan ([p (fxmax (car f) lo)])
      (and (fx< p (cdr f))
           (let ([t (document:token doc p)])
             (if (or (char? t) (and (document:node? t) (hidden? t)))
                 (let up ([p p])
                   (let ([n (document:enclosing doc p)])
                     (if (and n (hidden? n)) (up (document:node-start n)) p)))
                 (scan (fx+ p 1)))))))

  ;; A view's rows are the row index's, but where a fold or an edge of the
  ;; narrowing joins, hides or cuts them, which only the walk that draws
  ;; them says. Each such stretch of the buffer, FROM to TO, holds the
  ;; rows that walk gave there, COUNT in all, the first numbered FIRST. A
  ;; row after it is numbered SHIFT past its number among the index's
  ;; rows from the view's first.
  (define-record-type stretch
    (sealed #t)
    (fields from to first rows count shift))

  ;; A row of a stretch: where it starts and ends, how many rows it is,
  ;; more than one where it is a cut line whose pieces are rows, and the
  ;; number of its first.
  (define-record-type shown-row
    (sealed #t)
    (fields start end count number))

  ;; BASE is the index's rows before the view's first, and MARKS each
  ;; fold's mark, by the folds' spans. The rows last while the view's
  ;; folds, its bounds, its wrapping and its buffer's index do, so they
  ;; are kept with the folds' index, which goes when the folds or the
  ;; buffer change.
  (define-record-type row-map
    (sealed #t)
    (fields index lo hi wrap? marks base total stretches))

  (define (view-rows v doc)
    (let-values ([(lo hi) (item-bounds v doc)])
      (let* ([idx (index-of v doc)] [folds (fold-index-of v)] [wrap? (wrap-lines)] [m (fold-index-rows folds)])
        (if (and m (eq? (row-map-index m) idx) (fx= (row-map-lo m) lo) (fx= (row-map-hi m) hi) (eq? (row-map-wrap? m) wrap?))
            m
            (let ([m (build-row-map v doc idx (fold-index-spans folds) lo hi wrap?
                                    (carried-stretches folds (view-record-buffer v) doc idx lo hi wrap?))])
              (fold-index-rows-set! folds m)
              (fold-index-carried-set! folds #f)
              m)))))

  ;; The last edit of each buffer, as its index was kept through it: where
  ;; it took REMOVED positions from START and put INSERTED, and the
  ;; stretch from A to Z whose rows it made anew.
  (define-record-type edit-step
    (sealed #t)
    (fields version start removed inserted a z))

  (define last-edits (make-weak-eq-hashtable))

  ;; The stretches of the rows of the version before an edit that lie
  ;; wholly away from it and from the rows it made anew, by where they
  ;; start now. Only a view that shows its whole buffer is carried, since
  ;; an edge of a narrowing may move with the edit.
  (define (carried-stretches folds b doc idx lo hi wrap?)
    (let ([old (fold-index-carried folds)] [step (eq-hashtable-ref last-edits b #f)])
      (and old step
           (fx= (edit-step-version step) (fold-index-version folds) (fx+ (row-index-version (row-map-index old)) 1))
           (eq? (row-map-wrap? old) wrap?)
           (let ([delta (fx- (edit-step-inserted step) (edit-step-removed step))]
                 [start (edit-step-start step)] [a (edit-step-a step)] [z (edit-step-z step)])
             (and (fx= lo 1) (fx= (row-map-lo old) 1)
                  (fx= hi (fx- (document:length doc) 1)) (fx= (row-map-hi old) (fx- hi delta))
                  (let ([by-from (make-eqv-hashtable)])
                    (vector-for-each
                      (lambda (s)
                        (cond
                          [(and (fx<= (stretch-to s) start) (fx<= (stretch-to s) a))
                           (hashtable-set! by-from (stretch-from s) (cons s 0))]
                          [(and (fx>= (stretch-from s) (fx+ start (edit-step-removed step))) (fx>= (fx+ (stretch-from s) delta) z))
                           (hashtable-set! by-from (fx+ (stretch-from s) delta) (cons s delta))]))
                      (row-map-stretches old))
                    (lambda (from) (hashtable-ref by-from from #f))))))))

  ;; A fold, cut to the view, touches the rows from where the index starts
  ;; the row holding its start up to its end; an edge of the view inside a
  ;; row, that row; a view that holds nothing, all of it. A stretch starts
  ;; where the first of these does and ends at the first row the walk
  ;; gives past what they touch; one that starts before that row is of
  ;; the same stretch.
  (define (build-row-map v doc idx spans lo hi wrap? carried)
    (let* ([marks (vector-map (lambda (f) (fold-mark-position doc f lo)) spans)]
           [counting (row-counting)]
           [size (document:length doc)]
           [ends (make-eqv-hashtable)])
      (define (before p) (row-index-starts-before idx doc p counting))
      (define (row-holding p)
        (let-values ([(kind s e) (row-index-block-at idx doc p)])
          (if (eq? kind 'none) (values p p) (values s e))))
      (let*-values ([(ls le) (row-holding lo)] [(hs he) (row-holding hi)])
        (let ([base (before ls)]
              [end (cond [(fx= hi (fx- size 1)) size] [(fx< hs hi) he] [else hi])])
          ;; The rows from FROM, the first numbered FIRST, up to the one
          ;; that ends the stretch, with where that one starts, or #f
          ;; where none starts before WE, and what is left of TOUCHED.
          (define (walk from upto touched first we)
            (let* ([rows '()] [n first]
                   [to (call/cc
                         (lambda (done)
                           (for-each-row (new-context v #f doc lo hi (fxmax from lo) we 0 0 0 0 (document:token doc 0) '() '()
                                                      '#() '#() 0 spans marks #f #f #f ends #f '() 0 #f #f #f '() '())
                             (document:token doc 0)
                             (lambda (s e k)
                               (let absorb ()
                                 (when (and (pair? touched) (fx< (caar touched) (fxmax upto s)))
                                   (set! upto (fxmax upto (cdar touched)))
                                   (set! touched (cdr touched))
                                   (absorb)))
                               (when (fx>= s upto) (done s))
                               (set! rows (cons (make-shown-row s e k n) rows))
                               (set! n (fx+ n k))))
                           (and (fx> we hi)
                                (begin
                                  (set! touched '())
                                  end))))])
              (values to (list->vector (reverse rows)) (fx- n first) touched)))
          ;; A stretch seldom ends far past what its folds touch, so the
          ;; walk is given that far and a little, and more only when no
          ;; row ended it there: what a frame holds is read to where the
          ;; walk may reach, and a walk to the view's end for each fold
          ;; would read every frame once a fold.
          (define (stretch-from from upto touched first)
            (let try ([reach 64])
              (let-values ([(to rows count left) (walk from upto touched first
                                                       (if (fx< upto (fx- hi reach)) (fx+ upto reach) (fx+ hi 1)))])
                (if to (values to rows count left) (try (fx* reach 8))))))
          (let next ([touched (append
                                (cond
                                  [(fx>= lo hi) (list (cons ls (greatest-fixnum)))]
                                  [(fx< ls lo) (list (cons ls le))]
                                  [else '()])
                                (let fold ([i (fx- (vector-length spans) 1)] [acc '()])
                                  (if (fx< i 0)
                                      acc
                                      (let* ([f (vector-ref spans i)] [a (fxmax (car f) lo)] [z (fxmin (cdr f) hi)])
                                        (fold (fx- i 1)
                                              (if (fx< a z) (cons (cons (let-values ([(s e) (row-holding a)]) s) z) acc) acc)))))
                                (if (and (fx< hi (fx- size 1)) (fx< hs hi)) (list (cons hs he)) '()))]
                     [shift 0] [stretches '()])
            ;; A carried stretch stands for what its walk would give: it
            ;; took in the touched ranges that start before its end, all
            ;; of which ended by then.
            (define (carry from first touched)
              (let ([found (and carried (carried from))])
                (and found
                     (let* ([s (car found)] [d (cdr found)] [to (fx+ (stretch-to s) d)])
                       (let loop ([left touched])
                         (cond
                           [(and (pair? left) (fx< (caar left) to))
                            (and (fx<= (cdar left) to) (loop (cdr left)))]
                           [else
                            (let ([renumber (fx- first (stretch-first s))])
                              (list to
                                    (vector-map (lambda (r) (make-shown-row (fx+ (shown-row-start r) d) (fx+ (shown-row-end r) d)
                                                                            (shown-row-count r) (fx+ (shown-row-number r) renumber)))
                                                (stretch-rows s))
                                    (stretch-count s) left))]))))))
            (if (null? touched)
                (make-row-map idx lo hi wrap? marks base (fx+ (fx- (before end) base) shift) (list->vector (reverse stretches)))
                (let* ([from (caar touched)] [first (fx+ (fx- (before from) base) shift)])
                  (let-values ([(to rows count touched)
                                (let ([kept (carry from first touched)])
                                  (if kept (apply values kept) (stretch-from from (cdar touched) (cdr touched) first)))])
                    (let ([shift (fx- (fx+ first count) (fx- (before to) base))])
                      (next touched shift (cons (make-stretch from to first rows count shift) stretches)))))))))))

  (define (stretch-before m key field)
    (let* ([ss (row-map-stretches m)] [i (fx- (count-below ss (fx+ key 1) field) 1)])
      (and (fx>= i 0) (vector-ref ss i))))

  (define (view-total v doc) (row-map-total (view-rows v doc)))

  ;; The rows of the part that scrolls: all but the foot's.
  (define (scrolled-rows v doc)
    (let ([start (foot-position v)]) (if start (rows-before v doc start) (view-total v doc))))

  ;; A foot is drawn whole in every screen, so it holds at most this much:
  ;; more rows than two fifths of a tall display lay out, and four of the
  ;; longest lines drawn whole.
  (define most-foot-rows 200)
  (define most-foot-positions (fx* 4 wrap-whole-length))

  ;; Where the foot starts, or #f. A row that ends before the position is
  ;; the foot's only at the buffer's end, past which there is no other: at
  ;; the end of a narrowing the position is the text's outside it. The
  ;; openings of the nodes its first row
  ;; is in go with it where no row comes before the row in them: drawn in
  ;; the part above they would end it with an empty box.
  (define (foot-now v doc)
    (let ([p (told-foot-start v)])
      (and p
           (let-values ([(lo hi) (bounds-of v)] [(total) (view-total v doc)])
             (and (fx<= lo p hi) (fx> total 0)
                  (let*-values ([(first s e) (row-at v doc p)]
                                [(least-row) (fx- total most-foot-rows)] [(least-start) (fx- hi most-foot-positions)]
                                [(start) (if (and (fx>= first least-row) (fx>= s least-start))
                                             s
                                             (line-from v doc (fxmax least-row (row-from v doc (fxmax lo least-start)))))])
                    (and start (or (fx< p e) (fx>= s p) (fx>= hi (fx- (document:length doc) 1)))
                         (let ([lo (fxmax lo 1)])
                           (let back ([q start])
                             (if (and (fx> q lo) (opens? doc (fx- q 1))) (back (fx- q 1)) q))))))))))

  (define (opens? doc p)
    (let ([t (document:token doc p)])
      (and (document:node? t) (not (document:atom? t)) (fx= (document:node-start t) p))))

  ;; The start of the first line at or after row N, or #f past the last.
  (define (line-from v doc n)
    (and (fx< n (view-total v doc))
         (let-values ([(first s e) (row-numbered v doc n)])
           (cond
             [(fx= first n) s]
             [else (let ([next (rows-before v doc e)]) (and (fx< next (view-total v doc)) (row-position v doc next)))]))))

  (define (told-foot-start v)
    (let ([proc (foot-start)])
      (and proc
           (guard (c [(not (cancelled? c)) (report c) #f])
             (let ([p (proc v)])
               (unless (or (not p) (and (fixnum? p) (fx<= 0 p (view-length v))))
                 (assertion-violation 'views:foot-start "the procedure returned what is not a position in the view's buffer or #f" p))
               p)))))

  ;; Between draws edits move where the foot starts, which text put in
  ;; there leaves alone: typed at the start of the foot, it is the foot's.
  (define (sync-foot! v b doc)
    (let ([now (foot-now v doc)])
      (unless (eqv? now (foot-position v))
        (view-record-foot-set! v (and now (buffers:anchor b now)))
        (for-each-client-view (lambda (c cs) (when (client-view-range-buffer cs) (ranges-changed! v (client-view-range-buffer cs)))) v))
      ;; The foot is in sight wherever the part above is, so a place in
      ;; it stands for the end of that part.
      (when now
        (let ([spot (place-spot (view-record-place v))] [rows (scrolled-rows v doc)])
          (when (and spot (fx> rows 0) (fx>= (spot-position spot) now))
            (view-record-place-set! v
              (make-place 'end (make-spot b (row-position v doc (fx- rows 1)) #f) 0.0 (place-x (view-record-place v)) '() #f)))))))

  (define (rows-before v doc p)
    (let* ([m (view-rows v doc)] [s (stretch-before m (fx- p 1) stretch-from)])
      (if (and s (fx< p (stretch-to s)))
          (let* ([rows (stretch-rows s)] [k (count-below rows p shown-row-start)])
            (if (fx= k (vector-length rows))
                (fx+ (stretch-first s) (stretch-count s))
                (shown-row-number (vector-ref rows k))))
          (fxmax 0 (fxmin (row-map-total m)
                          (fx+ (fx- (row-index-starts-before (row-map-index m) doc p (row-counting)) (row-map-base m))
                               (if s (stretch-shift s) 0)))))))

  ;; The line row N is of, a view numbering its rows from 0 at the first
  ;; it shows, without holes: the number of the line's first row, its
  ;; start and its end.
  (define (row-numbered v doc n)
    (let* ([m (view-rows v doc)] [s (stretch-before m n stretch-first)])
      (if (and s (fx< n (fx+ (stretch-first s) (stretch-count s))))
          (let* ([rows (stretch-rows s)] [r (vector-ref rows (fx- (count-below rows (fx+ n 1) shown-row-number) 1))])
            (values (shown-row-number r) (shown-row-start r) (shown-row-end r)))
          (let ([idx (row-map-index m)])
            (let*-values ([(p piece) (row-index-row-start idx doc (fx+ (fx- n (if s (stretch-shift s) 0)) (row-map-base m))
                                                           (row-counting))]
                          [(kind a z) (row-index-block-at idx doc p)])
              (values (fx- n piece) a z))))))

  ;; The line holding P. A frame's opening or closing lies in no row, and
  ;; a fold may hide whole rows, so P there names the row after it, or
  ;; the last one before it.
  (define (row-at v doc p)
    (let ([total (view-total v doc)] [k (rows-before v doc (fx+ p 1))])
      (cond
        [(fx= total 0) (let-values ([(lo hi) (item-bounds v doc)]) (values 0 lo lo))]
        [(fx= k 0) (row-numbered v doc 0)]
        [else
         (let-values ([(n s e) (row-numbered v doc (fx- k 1))])
           (if (or (fx< p e) (fx= k total)) (values n s e) (row-numbered v doc k)))])))

  ;; A row is looked up in the index only where it may be of a cut line:
  ;; where it is longer than a piece, or an edge of the view may have cut
  ;; it short.
  (define (row-cut-line v doc s e) (row-cut-line-under v doc s e (and (wrap-lines) #t)))

  (define (row-cut-line-under v doc s e wrap?)
    (let-values ([(lo hi) (item-bounds v doc)])
      (and (or (fx> (fx- e s) segment-length) (fx<= s lo) (fx>= e hi))
           (cut-line-under v doc lo s e wrap?))))

  ;; Where a view wraps, each piece of a cut line is a row.
  (define (row-of v doc p)
    (let-values ([(n s e) (row-at v doc p)])
      (let ([cut (and (wrap-lines) (row-cut-line v doc s e))])
        (if cut (fx+ n (shown-piece v doc cut p)) n))))

  ;; The first row that starts at or after P. An edit can leave the end
  ;; of an ask inside a row, of a joined line or of a cut line whose
  ;; pieces start at fixed offsets, and that row holds text the page
  ;; asked for.
  (define (row-from v doc p)
    (let ([n (row-of v doc p)])
      (if (fx< (row-position v doc n) p) (fx+ n 1) n)))

  (define (row-after v doc p)
    (let-values ([(n s e) (row-at v doc p)])
      (let ([cut (and (wrap-lines) (row-cut-line v doc s e))])
        (cond
          [cut (fx+ n (fx- (least (cut-line-first cut) (cut-line-upto cut) (lambda (i) (fx> (cut-edge v doc cut i) p)))
                           (cut-line-first cut)))]
          [(fx<= s p) (fx+ n 1)]
          [else n]))))

  ;; Where row N starts: a piece's own start where it is a piece of a cut
  ;; line, and the view's end past its last row.
  (define (row-position v doc n)
    (if (fx>= n (view-total v doc))
        (let-values ([(lo hi) (item-bounds v doc)]) hi)
        (let-values ([(first s e) (row-numbered v doc (fxmax n 0))])
          (if (fx<= n first)
              s
              (let ([cut (row-cut-line v doc s e)])
                (fxmax s (cut-edge v doc cut (fx+ (cut-line-first cut) (fx- n first)))))))))

  ;; A step of the view's rows: BEFORE rows before it kept, OUT taken out,
  ;; PUT put in, of WAS rows there were; BEFORE is #f where every row was
  ;; replaced, as by another buffer or another wrapping.
  (define-record-type row-step
    (sealed #t)
    (fields version before out put was))

  ;; A page names rows by number at the version it had, and keeps its
  ;; sizes back to its previous screen, which a busy buffer may leave far
  ;; behind. Trimmed once every steps-kept steps, at least that many are
  ;; kept and at most twice; a page whose version is older forgets its
  ;; sizes, and what it told of rows is dropped.
  (define steps-kept 256)

  (define (push-step! v before out put was)
    (let* ([version (fx+ (view-record-version v) 1)]
           [log (cons (make-row-step version before out put was) (view-record-log v))]
           [log (if (fx= (fxmod version steps-kept) 0) (list-head-at-most log steps-kept) log)])
      (call-with-cancellation-masked
        (lambda (restore)
          (view-record-version-set! v version)
          (view-record-log-set! v log)))))

  (define (rows-replaced! v)
    (push-step! v #f #f #f #f)
    (view-record-rows-set! v #f))

  ;; Rows numbered anew name the place anew, so every page lays it again:
  ;; a page holds its top row by number.
  (define (renumbered! v)
    (rows-replaced! v)
    (put-place! v (view-record-place v) #f))

  ;; What is kept of the view for the page that shows where the view
  ;; is: the page whose rest or step made the place, or else the leading
  ;; page once it has told after laying the place. What a page told
  ;; before a place a command made tells where the view was.
  (define (telling-page v)
    (let ([telling (lambda (c newest?)
                     (let ([cs (and c (memq c (web:clients)) (hashtable-ref (view-record-clients v) c #f))])
                       (and cs (client-view-facts cs) (or (not newest?) (placed-now? v cs)) cs)))])
      (or (telling (view-record-place-by v) #f) (telling (leader-of v) #t))))

  ;; Whether the page CS is kept for showed the primary cursor: the page
  ;; is not asked, since no command waits where an option changes. Where
  ;; lines wrapped and the page told the rows of text it showed whole,
  ;; those say. Else whole rows and whole columns do: the page named rows
  ;; by their starts as rows were counted when it told, WRAPPED? or not,
  ;; and rows are counted otherwise now: the bottom row then ended where
  ;; its piece does, which is far short of where its line does.
  (define (told-cursor? v doc cs wrapped?)
    (let* ([f (client-view-facts cs)]
           [p (point-of (car (view-record-cursors v)))]
           [top (spot-position (facts-top f))] [bottom (spot-position (facts-bottom f))]
           [pin (and wrapped? (facts-pin f))])
      (if pin
          (fx<= (spot-position (pin-first pin)) p (spot-position (pin-end pin)))
          (and (fx>= p top)
               (let-values ([(n s e) (row-at v doc bottom)] [(lo hi) (item-bounds v doc)])
                 (let* ([cut (and wrapped? (row-cut-line-under v doc s e #t))]
                        [end (cond
                               [(not (> (facts-bottom-share f) 0)) bottom]
                               [cut (let-values ([(a z i) (cut-piece-at v doc cut bottom)]) z)]
                               [else e])])
                   (or (fx< p end) (fx>= end hi))))
               (or wrapped?
                   (let-values ([(n s e) (row-at v doc p)])
                     (let* ([columns (or (facts-columns f) (let ([sized (client-view-sized cs)]) (and sized (car sized))))]
                            [piece (find-first (lambda (l) (fx<= s (spot-position (car l)) (fx- e 1))) (facts-left f))]
                            [left (if piece
                                      (+ (fx- (spot-position (car piece)) s) (* (cdr piece) segment-length))
                                      (facts-x f))])
                       (and columns (<= left (fx- p s) (+ left columns))))))))))

  ;; The place PL as the other wrapping lays it. What stood at the
  ;; view's corner was so far into a row that was the top one, or into a
  ;; piece at the left edge: a share of a row's length is a share of its
  ;; characters, as near as its text fills its rows evenly, so the
  ;; position that far into it is found, and the row or piece that holds
  ;; that position under the new wrapping is laid at the corner with as
  ;; much of it past the edge. A line too short to be cut where lines
  ;; do not wrap is laid from its start. A view scrolled further across
  ;; than any line that is not cut is long showed text only in its cut
  ;; lines, so there the first of those in view is what stood at its
  ;; corner.
  (define (rewrapped-place v doc pl wrap?)
    (let ([spot (place-spot pl)] [rows (place-rows pl)] [b (view-record-buffer v)])
      ;; The row or piece P is in as WRAPPED? lines are cut, of the line
      ;; S to E.
      (define (extent s e p wrapped?)
        (let ([cut (row-cut-line-under v doc s e wrapped?)])
          (if cut
              (let-values ([(a z i) (cut-piece-at v doc cut (fxmax s (fxmin p (fx- e 1))))]) (values a z #t))
              (values s e #f))))
      (define (share-of q a z) (if (fx> z a) (max 0.0 (min 1.0 (inexact (/ (- q a) (fx- z a))))) 0.0))
      ;; FROM is the start of the row or piece that was at the corner,
      ;; SHARE of it past the edge. LAID gets where the one that holds
      ;; the same position now starts, the share of that before the
      ;; position, whether it is a piece, and how far into its line the
      ;; position lies.
      (define (carried from share laid)
        (let*-values ([(p) (spot-position from)]
                      [(n s e) (row-at v doc p)]
                      [(a z piece?) (extent s e p (not wrap?))]
                      [(q) (+ a (* share (fx- z a)))]
                      [(a2 z2 piece?) (extent s e (exact (floor q)) wrap?)])
          (if (and (fx= a a2) (fx= z z2))
              (laid from share piece? (- q s))
              (laid (make-spot b a2 #f) (share-of q a2 z2) piece? (- q s)))))
      (if (and (eq? (place-kind pl) 'position) spot)
          (let-values ([(n s e) (row-at v doc (spot-position spot))])
            (cond
              [(and wrap?
                    (or (find-first (lambda (l) (fx<= s (spot-position (car l)) (fx- e 1))) (place-left pl))
                        (and (>= (place-x pl) segment-length) (pair? (place-left pl)) (car (place-left pl)))))
               => (lambda (piece)
                    (carried (car piece) (cdr piece)
                      (lambda (at share piece? x) (make-place 'position at share 0 '() rows))))]
              [wrap? (make-place 'position spot 0.0 0 '() rows)]
              [else
               (carried spot (place-share pl)
                 (lambda (at share piece? x)
                   (if piece?
                       (make-place 'position at 0.0 x (list (cons at share)) rows)
                       (make-place 'position spot 0.0 0 '() rows))))]))
          (make-place (place-kind pl) spot (place-share pl) (if wrap? 0 (place-x pl)) '() rows))))

  ;; What a page asked for was counted under the other wrapping, so
  ;; every page is drawn the rows around the place until it asks again.
  ;; A cursor that was in view is kept in view, as after a command that
  ;; moves it: the rows and the piece that hold it are drawn, and where
  ;; the rows around the place miss it, it is laid at the centre, since
  ;; a page drawn the cursor's rows holds no row of the place. A cursor
  ;; that was out of view brings no view to it.
  (define (rewrapped! v doc wrap?)
    (let* ([cs (telling-page v)]
           [follow? (or (view-record-moved? v) (and cs (told-cursor? v doc cs (not wrap?))))]
           [pl (rewrapped-place v doc (current-place v) wrap?)]
           [guess (first-guess v doc (place-row v doc pl) (place-kind pl))])
      (rows-replaced! v)
      (view-record-wrap-set! v wrap?)
      (put-place! v (if (and follow? (not (cursor-in-foot? v)) (not (fx<= (car guess) (cursor-row v doc) (fx- (cdr guess) 1))))
                        (make-place 'center (make-spot (view-record-buffer v) (point-of (car (view-record-cursors v))) #f)
                                    0.0 0 '() #f)
                        pl)
                  #f)
      (for-each-client-view (lambda (c cs) (client-view-ask-set! cs #f)) v)
      (when follow?
        (follow! v)
        (for-each-client-view (lambda (c cs) (client-view-cursor-rows?-set! cs #t)) v)
        ;; The check for a cursor far from what its page shows would
        ;; read what the page told by the rows as they are counted now.
        (view-record-far-checked?-set! v #t))))

  ;; The steps after VERSION, oldest first; #f when they are not all kept
  ;; or one of them replaced every row.
  (define (steps-since v version)
    (and (fx<= version (view-record-version v))
         (let loop ([log (view-record-log v)] [want (view-record-version v)] [acc '()])
           (cond
             [(fx= want version) acc]
             [(or (null? log) (not (fx= (row-step-version (car log)) want)) (not (row-step-before (car log)))) #f]
             [else (loop (cdr log) (fx- want 1) (cons (car log) acc))]))))

  ;; A to Z widened to every stretch it touches: a fold or an edge of the
  ;; narrowing may join the rows there to rows outside it.
  (define (whole-stretches v doc a z)
    (let ([ss (row-map-stretches (view-rows v doc))])
      (let loop ([i (count-below ss a stretch-to)] [a a] [z z])
        (if (and (fx< i (vector-length ss)) (fx<= (stretch-from (vector-ref ss i)) z))
            (loop (fx+ i 1) (fxmin a (stretch-from (vector-ref ss i))) (fxmax z (stretch-to (vector-ref ss i))))
            (values a z)))))

  ;; The rows from A to Z were made anew, AT the first position changed:
  ;; the rows that end at or before A are kept, with the pieces of a cut
  ;; line before the one holding AT, which are cut from the line's start;
  ;; and so are the rows that start at or after Z.
  ;; WAS-LENGTH is how long the line holding AT was before the change,
  ;; as-now where the change left its text alone, or #f where that is
  ;; not known: a line cut only since had no pieces to keep.
  (define (step-change! v doc a z at was-length)
    (let ([was (view-record-rows v)])
      (cond
        ;; No page was drawn rows since every row was last replaced, so
        ;; none holds a number to move.
        [(not was)]
        [(not (eq? (wrap-lines) (view-record-wrap v))) (rewrapped! v doc (wrap-lines))]
        [else
         (let*-values ([(a z) (whole-stretches v doc a z)] [(n s e) (row-at v doc a)])
           (let* ([total (view-total v doc)]
                  [before (cond
                            [(fx>= a e) (rows-before v doc a)]
                            [(and (fx<= s at (fx- e 1))
                                  (or (eq? was-length 'as-now)
                                      (not (wrap-lines))
                                      (and was-length (fx> (wrapped-pieces was-length) 1))))
                             (row-of v doc at)]
                            [else n])]
                  [after (fx- total (fxmax before (rows-before v doc z)))]
                  [out (fx- (fx- was before) after)] [put (fx- (fx- total before) after)])
             (if (fx>= out 0)
                 (push-step! v before out put was)
                 (renumbered! v))
             (view-record-rows-set! v total)))])))

  ;; Whatever renumbered the rows without a step, as a kind redefined to
  ;; be whole or another wrapping, is found when the view is drawn. A
  ;; view never drawn has no page to tell.
  (define (sync-rows! v doc)
    (let ([total (view-total v doc)] [wrap? (wrap-lines)])
      (cond
        [(eq? (view-record-wrap v) 'unknown) (rows-replaced! v)]
        [(not (eq? wrap? (view-record-wrap v))) (rewrapped! v doc wrap?)]
        [(and (view-record-rows v) (not (eqv? total (view-record-rows v)))) (renumbered! v)])
      (view-record-rows-set! v total)
      (view-record-wrap-set! v wrap?)
      (view-record-drawn-version-set! v (view-record-version v))
      (note-place-row! v doc)))

  ;; An edit that takes the text a place, or an edge of what a page
  ;; told, is anchored in leaves the anchor where the edit began. A
  ;; rewrite of the whole text leaves them all at the text's start,
  ;; which says nothing of where the view is, and a page that starts
  ;; then would be drawn there. The view still shows the rows it showed,
  ;; by their numbers as the steps since move them, so an anchor an edit
  ;; took is made anew: where it stands if that is still its row, else
  ;; at its row's start. The place's row is noted at each draw, as a
  ;; version of the view's rows and a number, since a place is made
  ;; where no rows are counted. Steps no longer all kept say nothing of
  ;; a row, and what the edit took stays where it left it.
  (define (note-place-row! v doc)
    (let ([pl (view-record-place v)] [noted (eq-hashtable-ref drawn-places v #f)])
      (unless (or (not (place-spot pl)) (fixnum? (place-spot pl)) (buffers:anchor-deleted? (place-spot pl))
                  (and noted (fx= (car noted) (view-record-version v))))
        (eq-hashtable-set! drawn-places v (cons (view-record-version v) (place-row v doc pl))))))

  (define (kept-row v doc steps n)
    (fxmin (moved-row steps n) (fxmax 0 (fx- (view-total v doc) 1))))

  (define (kept-spot v doc spot row)
    (let ([p (spot-position spot)])
      (make-spot (view-record-buffer v) (if (fx= (row-of v doc p) row) p (row-position v doc row)) #f)))

  (define (keep-place! v doc)
    (let ([pl (view-record-place v)] [noted (eq-hashtable-ref drawn-places v #f)])
      (when (and noted (buffers:anchor-deleted? (place-spot pl)))
        (let ([steps (steps-since v (car noted))])
          (when steps
            (let ([row (kept-row v doc steps (cdr noted))])
              (view-record-place-set! v
                (make-place (place-kind pl) (kept-spot v doc (place-spot pl) row)
                            (place-share pl) (place-x pl) (place-left pl) (place-rows pl)))
              (eq-hashtable-set! drawn-places v (cons (view-record-version v) row))))))))

  (define (keep-facts! v doc)
    (for-each-client-view
      (lambda (c cs)
        (let* ([f (client-view-facts cs)] [steps (and f (facts-taken? f) (steps-since v (facts-row-version f)))])
          (when steps
            (let ([top (kept-row v doc steps (facts-top-row f))] [bottom (kept-row v doc steps (facts-bottom-row f))])
              (client-view-facts-set! cs
                (make-facts (kept-spot v doc (facts-top f) top) (facts-top-share f)
                            (kept-spot v doc (facts-bottom f) bottom) (facts-bottom-share f) (facts-x f) (facts-left f)
                            (facts-columns f) (facts-rows f) (facts-at-end? f) (facts-placed f) (facts-pin f)
                            (view-record-version v) top bottom))))))
      v))

  ;; The number row N has after STEPS: a row among those a step replaced
  ;; is as far into the rows put in, and one it took out the first after.
  (define (moved-row steps n)
    (fold-left
      (lambda (n st)
        (let ([before (row-step-before st)] [out (row-step-out st)] [put (row-step-put st)])
          (cond
            [(fx>= n (fx+ before out)) (fx+ n (fx- put out))]
            [(fx>= n before) (fx+ before (fxmin (fx- n before) (fxmax (fx- put 1) 0)))]
            [else n])))
      n steps))

  ;; The end of an asked range moved through STEPS: an end inside a
  ;; replaced stretch stays at its own row, so a key in a long line asks
  ;; for no more rows than before it; one at the end stays at the end.
  (define (moved-end steps hi)
    (fold-left
      (lambda (hi st)
        (let ([before (row-step-before st)] [out (row-step-out st)] [put (row-step-put st)] [was (row-step-was st)])
          (cond
            [(fx>= hi was) (fx+ (fx- was out) put)]
            [(fx<= hi before) hi]
            [else (fx+ (moved-row (list st) (fx- hi 1)) 1)])))
      hi steps))

  ;; The fewest rows each step since SINCE kept before it and after it.
  (define (kept-since v since)
    (let ([steps (and since (steps-since v since))])
      (and steps (pair? steps)
           (cons (apply fxmin (map row-step-before steps))
                 (apply fxmin (map (lambda (st) (fx- (fx- (row-step-was st) (row-step-before st)) (row-step-out st))) steps))))))

  (define (place-row v doc pl)
    (let ([spot (place-spot pl)])
      (cond
        [(not spot) 0]
        [(in-foot? v (spot-position spot)) (fxmax 0 (fx- (scrolled-rows v doc) 1))]
        [else (row-of v doc (spot-position spot))])))

  (define (placed-now? v cs)
    (let ([f (client-view-facts cs)] [step (client-view-step cs)])
      (and f (eqv? (facts-placed f) (if step (page-step-number step) (view-record-place-number v))))))

  ;; No display lays out more rows than this in one view's height, so no
  ;; page needs more of them than the view heights it is kept drawn
  ;; beyond its edges; one that asks for more is drawn these, from where
  ;; its ask starts.
  (define most-rows-in-view 1024)

  (define (most-rows)
    (let ([n (* most-rows-in-view (+ 1 (* 2 (drawn-screens))))])
      (if (< n (greatest-fixnum)) (exact (ceiling n)) (greatest-fixnum))))

  ;; A piece is wider than a view, so this many of a line cut across are
  ;; many times what a page is kept drawn beyond its edges.
  (define most-pieces 64)

  ;; Text put between the rows a page asked for, or at the view's end
  ;; where it asked to the end, grows what its ask holds. A page asks
  ;; again only when it has a frame to draw, which one out of sight has
  ;; not, so what it is drawn grows no further than this many times the
  ;; rows it asked for.
  (define kept-past-ask 2)

  ;; The rows an ask names as the text stands: those from the anchor
  ;; FROM up to the anchor TO, which held COUNT rows when the page asked.
  ;; #f where they hold none.
  (define (asked-rows v doc from to count)
    (let* ([total (scrolled-rows v doc)]
           [from (spot-position from)] [to (and to (spot-position to))]
           [lo (fxmin total (row-of v doc from))]
           ;; Anchors at one position, as at the empty pieces that end a
           ;; cut line, hold no text, and the place says what to draw.
           [hi (cond [(not to) total] [(fx> to from) (fxmin total (row-from v doc to))] [else lo])]
           [hi (fxmin hi (fx+ lo (fxmin (most-rows) (fx* kept-past-ask count))))])
      (and (fx< lo hi) (cons lo hi))))

  ;; The rows a page is drawn: its standing rows, and on from them the
  ;; rows a move that waits walks there. A walk the standing rows have
  ;; left since the move asked is not joined to them: the rows between
  ;; are none the page asked for, and it answers that it holds no row of
  ;; the cursor.
  (define (client-rows v doc cs)
    (let ([rows (standing-rows v doc cs)] [walk (client-view-walk cs)])
      (if (and walk (fx<= (car walk) (cdr rows)) (fx<= (car rows) (cdr walk)))
          (cons (fxmin (car rows) (car walk)) (fxmax (cdr rows) (fxmin (cdr walk) (scrolled-rows v doc))))
          rows)))

  ;; The rows a page is drawn while no move waits: those it asked for,
  ;; while they hold the place or it has laid the newest place; else a
  ;; guess around the place. A page that has laid a place and whose ask
  ;; misses the row a command moved the cursor to is drawn the rows
  ;; around it, until it asks again: a hand may have taken it elsewhere
  ;; since.
  (define (standing-rows v doc cs)
    (let* ([ask (client-view-ask cs)]
           [asked (and ask (granted-rows v doc ask))]
           [holds? (lambda (n) (fx<= (car asked) n (fx- (cdr asked) 1)))]
           [pl (current-place v)] [at (place-row v doc pl)]
           [cursor (and (client-view-cursor-rows? cs) (keeps-cursor? v cs) (client-view-facts cs) (cursor-row v doc))])
      (cond
        [(and asked (or (placed-now? v cs) (holds? at)) (or (not cursor) (holds? cursor))) asked]
        [else
         ;; A page that has asked for nothing since the view showed its
         ;; buffer holds the place's guess. While that holds the cursor
         ;; it stays what is drawn: a guess around the cursor would be
         ;; other rows, and fewer near the text's start, for the page to
         ;; ask beyond.
         (let ([guess (first-guess v doc at (place-kind pl))])
           (if (and cursor (or ask (not (fx<= (car guess) cursor (fx- (cdr guess) 1)))))
               (guessed-rows v doc cs (first-guess v doc cursor 'center) cursor)
               (guessed-rows v doc cs guess at)))])))

  ;; A line drawn whole where lines wrap is one row however long, and a
  ;; page asks for rows by the mean height of those it has measured, and
  ;; is drawn a guess of so many rows before it has measured any: so
  ;; rows of long lines could be many times the text a page shows, and a
  ;; screen past the size the stream takes is not sent at all. Each ask
  ;; therefore lets its page be drawn such lines only so far as holds
  ;; this many positions of them, each side of the rows it holds. A page
  ;; that still lacks rows asks again and is let as many more, so it
  ;; gets all it needs however its text is laid out, an ask at a time.
  ;; A view's length holds at most a position for each of its cells, and
  ;; is kept drawn drawn-screens lengths past each edge, so that many
  ;; lengths serve most pages in one ask; the least is for a page that
  ;; has not told its cells yet. Text put among the rows an ask let
  ;; grows what is drawn by as many positions at most, each side of the
  ;; row the page was at, until the page asks again.
  (define (most-long-positions cs)
    (let* ([f (client-view-facts cs)]
           [cells (cond
                    [(and f (facts-columns f)) (fx* (facts-columns f) (facts-rows f))]
                    [(client-view-sized cs) => (lambda (sized) (fx* (car sized) (cdr sized)))]
                    [else 0])]
           [n (* (+ 1 (drawn-screens)) cells)])
      (fxmax (fx* 2 wrap-whole-length) (if (< n (greatest-fixnum)) (exact (ceiling n)) (greatest-fixnum)))))

  ;; ROWS short of the first long line drawn whole that would make more
  ;; than MOST positions of such lines before the position FROM, and of
  ;; the first that would make more from the position TO on. Rows that
  ;; are no such line are bounded by their number alone, as where no
  ;; line is drawn whole: a line cut into pieces is a row a piece, and
  ;; one whose start a fold hides is drawn in the row of the line the
  ;; fold joins it to.
  (define (short-of-long-rows v doc rows from to most)
    (let ([idx (index-of v doc)])
      (define (size start)
        (let-values ([(kind s e) (row-index-block-at idx doc start)])
          (if (or (fx> (wrapped-pieces (fx- e s)) 1) (fold-holding v start)) 0 (fx- e s))))
      (define (edge starts past all)
        (let loop ([starts starts] [sum 0])
          (cond
            [(null? starts) all]
            [(fx> (fx+ sum (size (car starts))) most) (past (row-of v doc (car starts)))]
            [else (loop (cdr starts) (fx+ sum (size (car starts))))])))
      (let-values ([(starts read) (row-index-long-lines idx doc (row-position v doc (car rows)) (row-position v doc (cdr rows)))])
        (cons (edge (reverse (filter (lambda (s) (fx< s from)) starts)) (lambda (row) (fxmax (car rows) (fx+ row 1))) (car rows))
              (edge (filter (lambda (s) (fx>= s to)) starts) (lambda (row) (fxmin (cdr rows) row)) (cdr rows))))))

  ;; The rows around AT that a guess draws: the guess, short of the long
  ;; lines past the row at AT.
  (define (guessed-rows v doc cs guess at)
    (if (or (not (wrap-lines)) (fx>= (car guess) (cdr guess)))
        guess
        (let* ([at (fxmax (car guess) (fxmin at (fx- (cdr guess) 1)))] [here (row-position v doc at)])
          (short-of-long-rows v doc guess here (fx+ here 1) (most-long-positions cs)))))

  ;; The rows ASK names that its page is let be drawn, as the text
  ;; stands; #f where they hold no row.
  (define (granted-rows v doc ask)
    (let ([rows (asked-rows v doc (ask-from ask) (ask-to ask) (ask-rows ask))] [g (ask-grant ask)])
      (if (and rows (wrap-lines))
          (let-values ([(start end) (item-bounds v doc)])
            (let* ([here (spot-position (grant-at g))]
                   [first (grant-first g)] [past (grant-past g)]
                   [low (- here (grant-above g))] [high (+ here (grant-below g))]
                   [lo (fxmax (car rows)
                              (if first (row-of v doc (spot-position first)) 0)
                              (if (> low start) (row-from v doc low) 0))]
                   [hi (fxmin (cdr rows)
                              (if past (row-from v doc (spot-position past)) (cdr rows))
                              (if (<= high end) (row-from v doc high) (cdr rows)))])
              (and (fx< lo hi) (cons lo hi))))
          rows)))

  ;; What an ask for ROWS, made after the ask WAS with the row AT at
  ;; the page's top edge, lets its page be drawn. A page at a row the
  ;; ask before let it be drawn holds what that ask lets it of the rows
  ;; it asks for now, and is let long lines past those; a page that
  ;; asks from any other row has moved to rows no ask of its let it be
  ;; drawn, and is let long lines past that row.
  (define (grant-rows v doc cs was rows at)
    (let* ([b (view-record-buffer v)] [most (most-long-positions cs)]
           [rows (or rows (cons at (fx+ at 1)))]
           [at (fxmax (car rows) (fxmin at (fx- (cdr rows) 1)))] [here (row-position v doc at)]
           [had (and was (wrap-lines) (granted-rows v doc was))]
           [held (if (and had (fx<= (car had) at) (fx< at (cdr had)))
                     (cons (fxmax (car rows) (car had)) (fxmin (cdr rows) (cdr had)))
                     (cons at (fx+ at 1)))]
           [granted (if (wrap-lines)
                        (short-of-long-rows v doc rows (row-position v doc (car held)) (row-position v doc (cdr held)) most)
                        rows)]
           [first (row-position v doc (car granted))] [past (row-position v doc (cdr granted))])
      (make-grant (and (fx> (car granted) (car rows)) (make-spot b first #f))
                  (and (fx< (cdr granted) (cdr rows)) (make-spot b past #f))
                  (make-spot b here #f)
                  (+ (fx- here first) most)
                  (+ (fx- past here) most))))

  (define (keeps-cursor? v cs) (and (view-record-moved? v) (not (client-view-step cs)) (not (cursor-in-foot? v))))

  (define (cursor-placed? v)
    (let ([pl (view-record-place v)])
      (and (not (eq? (place-kind pl) 'position))
           (fx= (spot-position (place-spot pl)) (point-of (car (view-record-cursors v)))))))

  (define (cursor-row v doc) (row-of v doc (point-of (car (view-record-cursors v)))))

  ;; A cancel between the two edges would leave a run with one, so both
  ;; are made before either is set. A run that reaches HI, the last
  ;; position drawn, ends at an anchor that stays after text inserted
  ;; there, so typing at the buffer's end keeps the run whole rather than
  ;; leaving it short; an anchor keeps its kind, so the end is made anew.
  (define (set-edges! v cs ws we hi)
    (let ([b (view-record-buffer v)])
      (let ([moved? (not (and (client-view-from cs) (fx= (spot-position (client-view-from cs)) ws)
                              (fx= (spot-position (client-view-to cs)) we)))])
        (let ([from (let ([s (client-view-from cs)]) (if s (move-spot s b ws #f) (make-spot b ws #f)))]
              [to (make-spot b we (fx= we hi))])
          (call-with-cancellation-masked
            (lambda (restore)
              (client-view-from-set! cs from)
              (client-view-to-set! cs to))))
        (when (and moved? (client-view-range-buffer cs))
          (ranges-changed! v (client-view-range-buffer cs))))))

  ;; What is drawn runs from where its first row starts to where the row
  ;; after its last does. The empty pieces of a cut line start where the
  ;; piece after them does, so rows that start where the first does are
  ;; drawn with it, or the run would hold no position.
  (define (client-run! v doc cs)
    (let-values ([(lo hi) (item-bounds v doc)])
      (let* ([rows (client-rows v doc cs)] [first (car rows)])
        (if (fx< first (cdr rows))
            (let* ([ws (row-position v doc first)]
                   [end (fxmax (cdr rows) (row-after v doc ws))]
                   [foot (foot-position v)]
                   [we (if (and foot (fx= end (scrolled-rows v doc))) foot (row-position v doc end))])
              (set-edges! v cs ws we (or foot hi))
              (values ws we first end))
            (begin
              (set-edges! v cs lo lo hi)
              (values lo lo first first))))))

  ;; The pieces drawn of a cut line that does not wrap, from S, of COUNT
  ;; pieces: those the page asked for, or those the lines it did not name
  ;; take; else around the piece the place has at the left edge, or the
  ;; first. While the page is to show the cursor, or has yet to lay a
  ;; place on it, the pieces around it where those miss it.
  (define (wanted-pieces v doc cs)
    (let ([asked (make-eqv-hashtable)] [ask (client-view-ask cs)] [placed (make-eqv-hashtable)]
          [cursor (and (or (and (client-view-cursor-rows? cs) (keeps-cursor? v cs))
                           (and (cursor-placed? v) (not (placed-now? v cs))))
                       (let ([p (point-of (car (view-record-cursors v)))])
                         (let-values ([(n s z) (row-at v doc p)])
                           (let ([cut (row-cut-line v doc s z)])
                             (and cut (cons s (shown-piece v doc cut p)))))))])
      (when ask
        (for-each (lambda (e) (hashtable-set! asked (spot-position (car e)) (cdr e))) (ask-pieces ask)))
      (for-each
        (lambda (e)
          (let ([p (spot-position (car e))])
            (let-values ([(n s z) (row-at v doc p)])
              (let ([cut (row-cut-line v doc s z)])
                (when cut (hashtable-set! placed s (shown-piece v doc cut p)))))))
        (place-left (view-record-place v)))
      (lambda (s count)
        (let* ([around (lambda (i) (cons (fx- i first-guess-pieces) (fx+ i first-guess-pieces 1)))]
               [range (or (hashtable-ref asked s #f)
                          (and ask (ask-other ask))
                          (let ([i (hashtable-ref placed s #f)]) (and i (around i)))
                          (cons 0 first-guess-pieces))]
               [range (if (and cursor (fx= s (car cursor)) (not (fx<= (car range) (cdr cursor) (fx- (cdr range) 1))))
                          (around (cdr cursor))
                          range)])
          (let ([a (fxmax 0 (fxmin (car range) (fx- count 1)))])
            (cons a (fxmax (fx+ a 1) (fxmin (cdr range) count (fx+ a most-pieces)))))))))

  ;; Lines are read by their numbers, so only long lines cost more: the
  ;; rows that hold any of one drawn are looked for a cut line among them.
  (define (sideways-pieces v doc ws we wanted)
    (let ([pieces (make-eqv-hashtable)] [last-line (document:line doc (document:length doc))] [total (view-total v doc)])
      (let loop ([line (document:line doc ws)] [gaps '()])
        (let ([ls (and (fx<= line last-line) (document:line-start doc line))])
          (if (or (not ls) (fx>= ls we))
              (values pieces (reverse gaps))
              (let ([next (if (fx= line last-line) (document:length doc) (document:line-start doc (fx+ line 1)))])
                (if (fx<= (fx- next ls) segment-length)
                    (loop (fx+ line 1) gaps)
                    (let row ([n (fxmax 0 (fx- (rows-before v doc (fx+ (fxmax ls ws) 1)) 1))] [gaps gaps] [end next])
                      (let-values ([(first s e) (if (fx< n total) (row-numbered v doc n) (values n we we))])
                        (if (fx>= s (fxmin next we))
                            (loop (fxmax (fx+ line 1) (document:line doc end)) gaps)
                            (let ([cut (and (not (hashtable-contains? pieces s)) (row-cut-line v doc s e))])
                              (if cut
                                  (let* ([range (wanted s (shown-pieces cut))]
                                         [marks (cut-line-marks v doc cut s (car range) (cdr range))])
                                    (hashtable-set! pieces s marks)
                                    (row (fx+ n 1)
                                         (fold-left (lambda (acc m)
                                                      (if (and (cut-mark? m) (fx< (cut-mark-at m) (cut-mark-to m)))
                                                          (cons (make-line-gap (cut-mark-at m) (cut-mark-to m)
                                                                               (document:node-start (cut-line-node cut)))
                                                                acc)
                                                          acc))
                                                    gaps marks)
                                         (fxmax end (fxmin e (document:length doc)))))
                                  (row (fx+ n 1) gaps end)))))))))))))

  ;; A cut line holds its own two stand-ins, first and last, with the
  ;; pieces from A to Z of those the view shows from S between them; the
  ;; last stops before the line's newline, which ends the line as drawn.
  (define (cut-line-marks v doc cut s a z)
    (let* ([e (cut-line-end cut)]
           [end (if (eqv? (document:token doc (fx- e 1)) #\newline) (fx- e 1) e)]
           [edge (lambda (i) (fxmax s (fxmin end (cut-edge v doc cut (fx+ (cut-line-first cut) i)))))])
      (append (list (make-cut-mark s (edge a) a))
              (map (lambda (i) (make-segment-mark i (edge i) (edge (fx+ i 1)))) (indices a (fx- z 1)))
              (list (make-cut-mark (edge z) end (fx- (shown-pieces cut) z))))))

  (define (indices from to)
    (if (fx> from to) '() (cons from (indices (fx+ from 1) to))))

  (define (set-point-quietly! v b p)
    (let ([c (car (view-record-cursors v))])
      (let-values ([(lo hi) (bounds-of v)])
        (set-cursor-spots! c (stop-within b lo hi p) (mark-of c))
        (reset-cursor-row! c))))

  ;; As Emacs's scrolling does, point that the view left goes to the start
  ;; of the first row wholly in view past the scroll margin, or of the
  ;; last, whichever it passed. Where lines wrap, a row of the view may
  ;; be many rows of text and taller than the view, so the rows are the
  ;; rows of text the page told it showed whole, inside its scroll
  ;; margin. A page that told none, and a view that does not wrap, go by
  ;; the view's rows: where an edge falls between two rows, it names the
  ;; row that starts there with a share of 0, so the last row wholly in
  ;; view is the one before the bottom edge's, unless all of that row
  ;; shows. BY-HAND? says that a hand scrolls, and not a key.
  (define (move-point-into-view! v b doc f by-hand?)
    (define (go! near far)
      (set-point-quietly! v b (if by-hand? (still-row v b doc near far) near)))
    (let ([p (point-of (car (view-record-cursors v)))] [pin (and (wrap-lines) (facts-pin f))])
      (cond
        [(in-foot? v p)]
        [pin
         (cond
           [(fx< p (spot-position (pin-first pin))) (go! (spot-position (pin-first pin)) (spot-position (pin-last pin)))]
           [(fx> p (spot-position (pin-end pin))) (go! (spot-position (pin-last pin)) (spot-position (pin-first pin)))])]
        [else
          (let* ([top (row-of v doc (spot-position (facts-top f)))]
                 [bottom (row-of v doc (spot-position (facts-bottom f)))]
                 [whole (if (> (facts-top-share f) 0) (fx+ top 1) top)]
                 [end (fxmax whole (if (>= (facts-bottom-share f) 1) bottom (fx- bottom 1)))]
                 [margin (fxmin (scroll-margin) (fxquotient (fx+ (fx- end whole) 1) 4))]
                 [first (fx+ whole margin)]
                 [last (fxmax first (fx- end margin))]
                 [row (row-of v doc p)])
            (cond
              [(fx< row first) (go! (row-position v doc first) (row-position v doc last))]
              [(fx> row last) (go! (row-position v doc last) (row-position v doc first))]))])))

  ;; Markup that showed or hid as point came into view would move the text
  ;; the hand has just put there. So point takes the row nearest NEAR, on
  ;; the way to FAR, where what shows of the rows in view stays as it is,
  ;; or NEAR where there is none. FAR may lie in the middle of its row,
  ;; whose start is then out of view.
  (define (still-row v b doc near far)
    (let* ([lo (fxmin near far)] [last (document:line doc (fxmax near far))]
           [hi (if (fx< last (document:line doc (document:length doc))) (fx- (document:line-start doc (fx+ last 1)) 1) (document:length doc))]
           [marked (if (hides-markup? v b) (filter (lambda (r) (drawable? v doc r)) (marked-ranges b lo hi)) '())]
           [others (map point-of (cdr (view-record-cursors v)))])
      (define (shown p)
        (let ([showing (make-markup-showing (cons p others) (view-record-markup-range v))])
          (map (lambda (r) (markup-shown? b doc showing (hidden-range-element r))) marked)))
      (if (null? marked)
          near
          (let ([now (shown (point-of (car (view-record-cursors v))))] [way (if (fx< near far) 1 -1)] [end (row-of v doc far)])
            (let loop ([p near] [row (row-of v doc near)])
              (cond
                [(equal? (shown p) now) p]
                [(fx= row end) near]
                [else (loop (fxmax lo (row-position v doc (fx+ row way))) (fx+ row way))]))))))

  (define (follows-point? v) (view-record-moved? v))


  ;; A read is asked again this many times while its page answers that
  ;; it has not drawn enough. Each such answer asks for the rows it
  ;; lacks, so one more screen brings them unless rows turn out far
  ;; shorter than the page measured. Each ask waits web:answer-seconds at
  ;; most, so the page's input is held for at most this many of them.
  (define most-asks 4)

  (define open-questions '())

  (define unfollowed "its buffer changed in a way its page's answer cannot be followed through")

  (define unreadable "its page's answer is not one its question allows")

  ;; The error names the command that waited, which a user knows, rather
  ;; than the procedure it called.
  (define (asker-name who)
    (let ([command (commands:this-command)]) (if command (commands:command-name command) who)))

  ;; ASKS lists a view, a kind and the kind's arguments each. All are
  ;; drawn in the page's next screen, each for its view's scroller, and
  ;; the command waits once for every answer. The value has for each a
  ;; pair of a state and a value: ok or end with what the kind reads;
  ;; short, the page has not drawn enough to tell; unsupported, the page
  ;; cannot tell this; absent, the page's screen left the view out; and
  ;; stale, the view has moved since the page read it.
  ;; An answer is used only if it still fits the view: one made for
  ;; another buffer, width or wrapping would be taken for the view as it
  ;; is now. The width is known in whole columns, so a change of less
  ;; than one is not seen.
  (define (ask-views who c asks)
    (let* ([who (asker-name who)] [t (current-task)]
           [open (map (lambda (a) (make-open-question (car a) (bound-buffer (car a)) (view-client (car a) c) #f 0)) asks)])
      (for-each (lambda (o) (assert (not (client-view-question (open-question-client-view o))))) open)
      (let ([items
             (dynamic-wind
               void
               (lambda ()
                 (web:await-all c who (length asks)
                   (lambda (numbers)
                     (call-with-cancellation-masked
                       (lambda (restore)
                         (for-each
                           (lambda (o a n)
                             (let* ([v (open-question-view o)] [cs (open-question-client-view o)] [f (client-view-facts cs)]
                                    [q (make-page-question n (cadr a) (cddr a) (view-record-shown-count v)
                                         (and f (facts-columns f)) (and (with-view-bound v (open-question-buffer o) wrap-lines) #t))])
                               (open-question-asked-set! o q)
                               (open-question-told-set! o (client-view-told cs))
                               (client-view-question-set! cs q)))
                           open asks numbers)
                         (set! open-questions (append (map (lambda (o) (cons c o)) open) open-questions)))))))
               (lambda ()
                 (unless (and t (memq (task-state t) '(paused woken)))
                   (for-each
                     (lambda (o)
                       (let ([q (open-question-asked o)] [cs (open-question-client-view o)])
                         (when (and q (eq? (client-view-question cs) q))
                           (client-view-question-set! cs #f))))
                     open)
                   (set! open-questions (remp (lambda (e) (memq (cdr e) open)) open-questions)))))])
        ;; Every answer's facts are taken before any answer is checked,
        ;; so refusing one loses nothing the page told with the others.
        (let ([taken (let loop ([os open] [is items])
                       (if (null? os)
                           '()
                           (let ([facts (take-answer-facts c (car os) (car is))])
                             (cons facts (loop (cdr os) (cdr is))))))])
          (let loop ([os open] [is items] [fs taken])
            (if (null? os)
                '()
                (let ([answer (read-answer who c (car os) (car is) (car fs))])
                  (cons answer (loop (cdr os) (cdr is) (cdr fs))))))))))

  (define (answer-state item)
    (let ([e (assoc (field-or-false item "state") '(("ok" . ok) ("short" . short) ("end" . end) ("unsupported" . unsupported)))])
      (and e (cdr e))))

  ;; A page with no scroller for the view answers with none of the
  ;; view's facts.
  (define (bare-answer? item) (not (assoc "top" item)))

  ;; The facts, or why there are none. An answer goes to its command
  ;; ahead of its turn, and a round holds it until the round's last, so
  ;; the page may have told of the view again since: the view has then
  ;; moved from what the answer read. A settled view is read from the
  ;; answer's own facts, which are left once the page has told newer.
  (define (take-answer-facts c o item)
    (let ([told (client-view-told (open-question-client-view o))] [r (and item (field-or-false item "r"))])
      (cond
        [(not item) 'absent]
        [(not (eqv? (field-or-false item "id") (view-record-id (open-question-view o)))) 'other]
        [(not (count? r)) 'unreadable]
        [(and (fx<= r told) (or (fx> told (open-question-told o)) (eq? (page-question-kind (open-question-asked o)) 'settled)))
         'stale]
        [(or (fx<= r told) (bare-answer? item)) 'bare]
        [(not (facts-item? item)) 'unreadable]
        [else (or (view-facts c item) 'unfollowed)])))

  (define (read-answer who c o item facts)
    (let* ([v (open-question-view o)] [b (open-question-buffer o)] [cs (open-question-client-view o)] [q (open-question-asked o)]
           [refuse (lambda (why) (web:refuse-answer c who why))])
      (if (not item)
          (cons 'absent #f)
          (let ([state (answer-state item)])
            (unless (and state (not (eq? facts 'unreadable))
                         (or (memq state '(short unsupported))
                             (memq state (if (eq? (page-question-kind q) 'shown) '(ok) '(ok end)))))
              (refuse unreadable))
            (when (eq? facts 'other)
              (refuse "its page answered for another view"))
            (unless (and (eq? (bound-buffer v) b) (fx= (view-record-shown-count v) (page-question-shown q)))
              (refuse "its view shows another buffer than when its page was asked"))
            (let ([f (client-view-facts cs)])
              (unless (and (eq? (and (with-view-bound v b wrap-lines) #t) (page-question-wrap? q))
                           (or (not (page-question-columns q))
                               (eqv? (and f (facts-columns f)) (page-question-columns q))))
                (refuse "its view's width or wrapping changed before its page answered")))
            (cond
              ;; An answer with none of the view's facts comes from a
              ;; page that has no scroller for the view; a scroller that
              ;; cannot tell sends them, though they say nothing new.
              [(eq? state 'unsupported)
               (cond
                 [(bare-answer? item) (cons 'unsupported 'bare)]
                 [(and (eq? (page-question-kind q) 'move) (field-or-false item "result"))
                  => (lambda (result) (unplaced-cursors v b q result refuse))]
                 [else (cons 'unsupported #f)])]
              [(eq? facts 'stale)
               (if (eq? (page-question-kind q) 'settled)
                   (refuse "its page's answer is older than what the page has told since")
                   (cons 'stale #f))]
              [(eq? (page-question-kind q) 'move) (moved-cursors v b q state (field-or-false item "result") refuse)]
              [(eq? state 'short) (cons 'short #f)]
              [else
               (cons state
                     (case (page-question-kind q)
                       ;; Only this kind reads the view's facts; the
                       ;; others name what they found themselves.
                       [(settled)
                        (when (eq? facts 'bare)
                          (refuse unreadable))
                        (unless (and (facts? facts) (eqv? (facts-placed facts) (page-question-args q)))
                          (refuse unfollowed))
                        facts]
                       [(row) (named-place v b (field-or-false item "result") refuse)]
                       [else (shown-ranges b q (field-or-false item "result") refuse)]))])))))

  (define (caret? x)
    (and (vector? x) (fx= (vector-length x) 2) (string? (vector-ref x 0)) (count? (vector-ref x 1))))

  ;; A move's answer read at the mark SM says nothing of the text as it
  ;; is once the buffer has changed, or of cursors that have moved since
  ;; they were asked about: the stale answer it is then, or #f.
  (define (outdated-move v b q sm)
    (cond
      [(not (and (fx= (spot-marks-version sm) (buffers:version b)) (fx= (cadr (page-question-args q)) (buffers:version b))))
       (cons 'stale 'edited)]
      [(not (equal? (map (lambda (c) (cons (point-of c) (cursor-record-side c))) (view-record-cursors v))
                    (map (lambda (c) (cons (vector-ref c 0) (vector-ref c 1))) (cddr (page-question-args q)))))
       (cons 'stale #f)]
      [else #f]))

  ;; What a move's answer names: for ok and end, each cursor's landing,
  ;; and for end the cursors whose way met the content's end; for short,
  ;; the cursors whose way left what the page holds, each with the rows
  ;; it found. The page read the text
  ;; and the cursors of one version, named by the view's mark, so an
  ;; answer for another, or for cursors that have moved since, is stale:
  ;; it says nothing of the text as it is.
  (define (moved-cursors v b q state result refuse)
    (let* ([fields? (and (list? result) (for-all pair? result))]
           [at (and fields? (field-or-false result "at"))]
           [sm (and (string? at) (read-marks (vector at)))]
           [cursors (view-record-cursors v)] [count (length cursors)]
           [listed (lambda (name ok?)
                     (let ([x (and fields? (field-or-false result name))])
                       (and (vector? x) (let ([items (vector->list x)]) (and (for-all ok? items) items)))))]
           [index? (lambda (i) (and (fixnum? i) (fx<= 0 i (fx- count 1))))])
      (unless sm
        (refuse unreadable))
      (unless (and (eqv? (spot-marks-view sm) (view-record-id v)) (fx= (spot-marks-showing sm) (view-record-shown-count v)))
        (refuse "its page answered for another view"))
      (cond
        [(outdated-move v b q sm) => values]
        [(eq? state 'short)
         (let ([short (listed "short" (lambda (x) (and (vector? x) (fx= (vector-length x) 2) (index? (vector-ref x 0))
                                                        (count? (vector-ref x 1)))))])
           (unless (pair? short)
             (refuse unreadable))
           (cons 'short (map (lambda (x) (cons (vector-ref x 0) (vector-ref x 1))) short)))]
        [else
         (let-values ([(lo hi) (bounds-of v)])
           (let* ([within? (lambda (p) (and (fixnum? p) (fx<= lo p hi)))]
                  [to (listed "to" (lambda (x)
                                     (and (vector? x) (fx= (vector-length x) 3)
                                          (within? (vector-ref x 0))
                                          (memv (vector-ref x 1) '(1 -1))
                                          (let ([x (vector-ref x 2)]) (and (real? x) (finite? x))))))]
                  [landings (and to (map (lambda (x) (landing-at b x)) to))]
                  [ended (if (eq? state 'end) (listed "ended" index?) '())])
             (unless (and landings (for-all values landings) (fx= (length landings) count) ended (eq? (pair? ended) (eq? state 'end)))
               (refuse unreadable))
             (cons state (cons ended landings))))])))

  ;; The cursors a page holds no row of, by their places among the
  ;; view's cursors: read for the text and the cursors its mark names, as
  ;; a landing is, so one for others is stale.
  (define (unplaced-cursors v b q result refuse)
    (let* ([fields? (and (list? result) (for-all pair? result))]
           [at (and fields? (field-or-false result "at"))]
           [sm (and (string? at) (read-marks (vector at)))]
           [count (length (view-record-cursors v))]
           [absent (and fields? (field-or-false result "absent"))]
           [indices (and (vector? absent) (vector->list absent))])
      (unless (and sm indices (pair? indices) (for-all (lambda (i) (and (fixnum? i) (fx<= 0 i (fx- count 1)))) indices))
        (refuse unreadable))
      (unless (and (eqv? (spot-marks-view sm) (view-record-id v)) (fx= (spot-marks-showing sm) (view-record-shown-count v)))
        (refuse "its page answered for another view"))
      (or (outdated-move v b q sm) (cons 'unsupported indices))))

  ;; The page names the stop of the place where it can tell it, but of a
  ;; node drawn without its text it knows only the node. #f where no
  ;; cursor stands.
  (define (landing-at b x)
    (let ([s (buffers:stop b (vector-ref x 0))])
      (and s (make-row-landing s (vector-ref x 1) (inexact (vector-ref x 2))))))

  ;; The position a row's answer names, by the marks of the row's text
  ;; and the caret in it, as a pointer's spot does.
  (define (named-place v b result refuse)
    (let* ([fields? (and (list? result) (for-all pair? result))]
           [at (and fields? (field-or-false result "at"))] [caret (and fields? (field-or-false result "caret"))]
           [sm (and (vector? at) (or (not caret) (caret? caret)) (read-marks at))]
           [sm (if (and sm caret) (at-caret sm caret) sm)])
      (unless sm
        (refuse unreadable))
      (unless (and (eqv? (spot-marks-view sm) (view-record-id v)) (fx= (spot-marks-showing sm) (view-record-shown-count v)))
        (refuse "its page answered for another view"))
      (let-values ([(p node) (spot-place b sm (spot-marks-position sm) (spot-marks-token? sm))])
        (when (eq? p 'stale)
          (refuse unfollowed))
        (unless (fixnum? p)
          (refuse unreadable))
        p)))

  ;; For each range asked about, in order: the range as edits made while
  ;; the page answered have left it where the page says it shows, else #f.
  (define (shown-ranges b q result refuse)
    (let* ([ranges (car (page-question-args q))] [version (cdr (page-question-args q))] [n (vector-length ranges)])
      (unless (and (vector? result)
                   (let loop ([i 0] [last -1])
                     (or (fx= i (vector-length result))
                         (let ([x (vector-ref result i)])
                           (and (fixnum? x) (fx< last x n) (loop (fx+ i 1) x))))))
        (refuse unreadable))
      (unless (buffers:edits-since b version)
        (refuse unfollowed))
      (let ([shown (make-vector n #f)])
        (vector-for-each (lambda (i) (vector-set! shown i #t)) result)
        (let loop ([i (fx- n 1)] [acc '()])
          (if (fx< i 0)
              acc
              (loop (fx- i 1) (cons (and (vector-ref shown i) (range-now b (vector-ref ranges i) version)) acc)))))))

  ;; A question's view may be left out of the screen its page is given,
  ;; by a container or because the view went while the command waited.
  ;; Nothing there answers it, so it is ended as that screen goes, or its
  ;; command would wait out its limit.
  (define (skip-undrawn-questions! c)
    (for-each
      (lambda (e)
        (let ([o (cdr e)])
          (when (and (eq? (car e) c) (open-question-asked o)
                     (not (fx= (client-view-drawn-batch (open-question-client-view o)) batches)))
            (web:skip-question! c (page-question-number (open-question-asked o))))))
      open-questions))

  ;; A move by rows draws at most this many rows for its page to read,
  ;; over all its cursors: no display shows more in several views' heights.
  (define most-route-rows 4096)

  ;; A move is asked again while its page answers that a cursor's way
  ;; left what it was drawn, or reads text that has changed since. Its
  ;; first ask draws each way a row of the view for each row of the move,
  ;; so another is needed only where rows of the view hold no row of
  ;; text, or under edits; each waits web:answer-seconds at most.
  (define most-move-asks 6)

  ;; The rows drawn for one move past those its page holds, beside the
  ;; view's own and on from them, hold at most this many positions over
  ;; all its cursors: a line drawn whole may be many times a row of
  ;; text, and a screen has a size it must stay under. Densely coloured
  ;; text drew as some six bytes a position, so this many is under a
  ;; megabyte of the four a screen may be.
  (define most-route-positions 131072)

  ;; The rows among ROUTES that are pieces of a cut line, in order.
  ;; ROUTES are merged and hold most-route-rows rows at most.
  (define (piece-rows v doc routes)
    (if (wrap-lines)
        (list->vector
          (fold-right
            (lambda (route acc)
              (let loop ([n (fx- (cdr route) 1)] [acc acc])
                (if (fx< n (car route))
                    acc
                    (loop (fx- n 1)
                          (let-values ([(first s e) (row-numbered v doc n)])
                            (if (row-cut-line v doc s e) (cons n acc) acc))))))
            '() routes))
        '#()))

  ;; The row among PIECES that a way over ROUTE meets first, or #f.
  (define (first-piece pieces route down?)
    (let* ([n (vector-length pieces)]
           [i (least 0 n (lambda (i) (fx>= (vector-ref pieces i) (if down? (car route) (cdr route)))))]
           [i (if down? i (fx- i 1))])
      (and (fx< -1 i n) (fx<= (car route) (vector-ref pieces i) (fx- (cdr route) 1)) (vector-ref pieces i))))

  (define (positions-in v doc rows) (fx- (row-position v doc (cdr rows)) (row-position v doc (car rows))))

  (define refused-in-pieces "a cursor out of view cannot move by rows through a line too long to draw whole")

  (define (merge-routes routes)
    (let loop ([rs (list-sort (lambda (a b) (fx< (car a) (car b))) routes)] [acc '()])
      (cond
        [(null? rs) (reverse acc)]
        [(and (pair? acc) (fx<= (caar rs) (cdar acc)))
         (loop (cdr rs) (cons (cons (caar acc) (fxmax (cdar acc) (cdar rs))) (cdr acc)))]
        [else (loop (cdr rs) (cons (car rs) acc))])))

  (define (move-start cursor keep-goals?)
    (vector (point-of cursor) (cursor-record-side cursor) (and keep-goals? (cursor-record-goal-x cursor))))

  (define (landing-carried v b c count keep-goals?)
    (let* ([n (web:input-number)] [x (and n (web:input-field c "landing"))] [cs (view-client v c)]
           [starts (map (lambda (cursor) (move-start cursor keep-goals?)) (view-record-cursors v))]
           [from (and (list? x) (for-all pair? x) (field-or-false x "from"))])
      (define (same? x y) (if y (and (number? x) (= x y)) (eq? x 'null)))
      (and (vector? from) (fx= (vector-length from) 3) (null? (cdr starts))
           (for-all same? (vector->list from) (vector->list (car starts)))
           (not (eqv? n (car (client-view-landed cs))))
           (eqv? (field-or-false x "count") count) (eqv? (field-or-false x "rows") (view-record-version v))
           (let* ([q (make-page-question #f 'move (cons* count (buffers:version b) starts) #f #f #f)]
                  [told (list (cons "at" (field-or-false x "view")) (cons "to" (vector (field-or-false x "to"))))]
                  [a (call/cc (lambda (miss) (moved-cursors v b q 'ok told (lambda (why) (miss '(refused))))))])
             (and (eq? (car a) 'ok)
                  (begin (client-view-landed-set! cs (cons n (make-spot b (row-landing-position (caddr a)) #f))) (cddr a)))))))

  ;; Where each of the view's cursors lands COUNT rows on, as the page of
  ;; the commanding client lays the view out: a landing for each cursor,
  ;; which is where its way met the content's end if it did. #f where
  ;; that page has no scroller that shows the view. Nothing has moved
  ;; when this returns: its caller moves every cursor or none.
  ;; A cursor's way is its own row and EXTENT more, which holds the move
  ;; unless a row of the view lays out as no row of text; the page says
  ;; how many rows it found, and the way grows by that share.
  ;; The pieces of a cut line wrap from where the first one drawn starts,
  ;; so rows drawn apart from the view's own to be read would break
  ;; otherwise than the rows the view shows, and a cursor would land
  ;; where the same move read in view does not. A way that meets a piece
  ;; is therefore read in the view's own rows alone: from a row the page
  ;; is drawn, those rows are drawn on to hold the way. From any other
  ;; row the way is drawn apart only as far as the piece, so a move that
  ;; ends before it lands, and one that goes on is refused for every
  ;; cursor: the page answers that the way is short, or that it holds no
  ;; row of a cursor that stands in a piece.
  (define (move-rows who v b c count keep-goals?)
    (let* ([cs (view-client v c)] [n (fxabs count)] [down? (fx> count 0)] [t (current-task)]
           [refuse (lambda (why) (web:refuse-answer c (asker-name who) why))]
           [fresh (lambda (cursors) (map (lambda (cursor) (fx+ n 1)) cursors))])
      (dynamic-wind
        void
        (lambda ()
          (let loop ([asks 1] [extents (fresh (view-record-cursors v))] [asked? #f])
            (let* ([cursors (view-record-cursors v)]
                   [extents (if (fx= (length extents) (length cursors)) extents (fresh cursors))]
                   [doc (buffers:document b)]
                   [bound (lambda (thunk) (with-view-bound v b thunk))]
                   [total (bound (lambda () (view-total v doc)))]
                   [rows (bound (lambda () (map (lambda (cursor) (row-of v doc (point-of cursor))) cursors)))]
                   [standing (bound (lambda () (standing-rows v doc cs)))]
                   [scrolled (bound (lambda () (scrolled-rows v doc)))]
                   ;; The foot's rows are all drawn, and follow on from the
                   ;; standing rows where those are drawn to their end.
                   [held? (lambda (row route)
                            (cond
                              [(fx< row scrolled) (and (fx<= (car standing) row) (fx< row (cdr standing)))]
                              [else (or (fx>= (car route) scrolled) (fx= (cdr standing) scrolled))]))]
                   [too-much (lambda (what) (if asked? (refuse what) (error (asker-name who) what)))])
              (let fit ([extents extents])
                (let* ([routes (map (lambda (row extent)
                                      (if down?
                                          (cons row (fxmin total (fx+ row extent 1)))
                                          (cons (fxmax 0 (fx- row extent)) (fx+ row 1))))
                                    rows extents)]
                       [reaches? (lambda (i) (let ([r (list-ref routes i)]) (if down? (fx= (cdr r) total) (fx= (car r) 0))))]
                       [walked (merge-routes routes)]
                       [pieces (let ([count (fold-left (lambda (sum r) (fx+ sum (fx- (cdr r) (car r)))) 0 walked)])
                                 (when (fx> count most-route-rows)
                                   (too-much (format "cannot lay out ~a rows for one move" count)))
                                 (bound (lambda () (piece-rows v doc walked))))]
                       [met (map (lambda (route) (first-piece pieces route down?)) routes)]
                       [own (fold-right
                              (lambda (row route piece acc)
                                (if (and piece (held? row route)) (cons route acc) acc))
                              '() rows routes met)]
                       [cut? (lambda (i) (and (list-ref met i) (not (memq (list-ref routes i) own))))]
                       [apart (merge-routes
                                (fold-right
                                  (lambda (route piece acc)
                                    (cond
                                      [(memq route own) acc]
                                      [(not piece) (cons route acc)]
                                      [down? (if (fx< (car route) piece) (cons (cons (car route) piece) acc) acc)]
                                      [else (if (fx< (fx+ piece 1) (cdr route)) (cons (cons (fx+ piece 1) (cdr route)) acc) acc)]))
                                  '() routes met))]
                       ;; Each way read in the view's own rows starts among
                       ;; the standing rows, or enters them from the foot,
                       ;; so those and the ways are one run of rows.
                       [above (filter (lambda (route) (fx< (car route) scrolled)) own)]
                       [walk (and (pair? above)
                                  (cons (apply fxmin (map car above)) (fxmin scrolled (apply fxmax (map cdr above)))))]
                       [positions (bound
                                    (lambda ()
                                      (fold-left (lambda (sum r) (fx+ sum (positions-in v doc r)))
                                                 (if walk
                                                     (fx+ (positions-in v doc (cons (fxmin (car walk) (car standing)) (car standing)))
                                                          (positions-in v doc (cons (cdr standing) (fxmax (cdr walk) (cdr standing)))))
                                                     0)
                                                 apart)))])
                  (cond
                    ;; A first ask's ways are a guess, a row of the view
                    ;; for each row of the move, and a row of the view
                    ;; may be many rows of text: ways that hold too much
                    ;; are halved until they fit, and the page says
                    ;; whether they hold the move. Later ways are what
                    ;; the page's count says the move needs.
                    [(and (fx> positions most-route-positions) (not asked?) (exists (lambda (e) (fx> e 1)) extents))
                     (fit (map (lambda (e) (fxmax 1 (fxquotient e 2))) extents))]
                    [(fx> positions most-route-positions)
                     (too-much (format "cannot lay out ~a characters for one move" positions))]
                    [else
                     (call-with-cancellation-masked
                       (lambda (restore)
                         (client-view-routes-set! cs apart)
                         (client-view-walk-set! cs walk)
                         (set! dirty? #t)))
                     (let* ([starts (map (lambda (cursor) (move-start cursor keep-goals?)) cursors)]
                            [a (car (ask-views who c (list (cons* v 'move count (buffers:version b) starts))))]
                            [again (lambda (extents why)
                                     (if (fx< asks most-move-asks)
                                         (loop (fx+ asks 1) extents #t)
                                         (refuse (format why most-move-asks))))])
                       (case (car a)
                         [(ok end)
                          (unless (for-all reaches? (cadr a))
                            (refuse unreadable))
                          (cddr a)]
                         [(short)
                          (when (exists (lambda (s) (cut? (car s))) (cdr a))
                            (refuse refused-in-pieces))
                          (when (exists (lambda (s) (reaches? (car s))) (cdr a))
                            (refuse unreadable))
                          (again (let grow ([i 0] [es extents])
                                   (if (null? es)
                                       '()
                                       (cons (let ([s (assv i (cdr a))])
                                               (if s
                                                   (fxmax (fx+ (car es) 1) (fxquotient (fx+ (fx* (car es) (fx+ n 1)) (fxmax 1 (cdr s)) -1) (fxmax 1 (cdr s))))
                                                   (car es)))
                                             (grow (fx+ i 1) (cdr es)))))
                                 "its page had not laid out the move's rows after ~a answers")]
                         [(stale)
                          (again extents (if (eq? (cdr a) 'edited)
                                             "its buffer changed while its page read each of ~a answers"
                                             "its page had not laid out the move's rows after ~a answers"))]
                         ;; A page that holds no row of a cursor was drawn
                         ;; none for it where the cursor stands in a piece
                         ;; out of the view's own rows.
                         [(unsupported)
                          (cond
                            [(eq? (cdr a) 'bare) #f]
                            [(and (pair? (cdr a)) (exists cut? (cdr a))) (refuse refused-in-pieces)]
                            [else (refuse "its page cannot tell this view's layout")])]
                         [(absent) #f]
                         [else (assertion-violation 'views:row-motion "not a state of a move's answer" (car a))]))]))))))
        (lambda ()
          (unless (and t (memq (task-state t) '(paused woken)))
            (unless (and (null? (client-view-routes cs)) (not (client-view-walk cs)))
              (client-view-routes-set! cs '())
              (client-view-walk-set! cs #f)
              (set! dirty? #t)))))))

  ;; One view's read, asked again while its page answers that it has not
  ;; drawn enough. The value is the pair of ok or end and what was read.
  (define (ask-until-read who c v kind args)
    (let ([refuse (lambda (why) (web:refuse-answer c (asker-name who) why))])
      (let loop ([asks 1])
        (let ([a (car (ask-views who c (list (cons* v kind args))))])
          (case (car a)
            [(ok end) a]
            [(short stale)
             (if (fx< asks most-asks)
                 (loop (fx+ asks 1))
                 (refuse (format "its page had not drawn what the view shows after ~a answers" most-asks)))]
            [else (refuse "its page cannot tell this view's layout")])))))

  ;; A step of the commanding page's view, by its own length less the
  ;; overlap as Emacs's C-v scrolls, or by COUNT of its lines or columns,
  ;; drawn for that page alone. #f where the view moved none of it, at the
  ;; end it stepped toward.
  (define (page-view! who v b c direction count)
    (let ([sideways? (memq direction '(left right))])
      (or (and sideways? (with-view-bound v b wrap-lines))
          (eqv? count 0)
          (let* ([cs (view-client v c)]
                 [sign (if (memq direction '(forward right)) 1 -1)]
                 [by (lambda (n) (if sideways? (cons (fx* sign n) 0) (cons 0 (fx* sign n))))]
                 [before (client-view-facts cs)]
                 [from (and before (facts-place 'position before))]
                 [step (if count
                           (make-page-step (next-number!) (by count) #t 0 from)
                           (make-page-step (next-number!) (by 1) #f (if sideways? 2 (with-view-bound v b page-overlap)) from))]
                 [f (await-step who v b c cs step)])
            (and f
                 (begin
                   (with-view-bound v b (lambda () (stepped! v b before f)))
                   #t))))))

  ;; The page's later input waits for the step's answer: the facts of the
  ;; view once the page has taken the step and what is drawn covers the
  ;; view, or #f where the page says the step met the text's end. However
  ;; the wait ends, the view's place is where the page said the step left
  ;; it, also when the command could not use the answer: the page is
  ;; there. A step the page told nothing of leaves the last place the
  ;; page laid, so the next place drawn for it is the page's own.
  (define (await-step who v b c cs step)
    (let ([t (current-task)])
      (dynamic-wind
        void
        (lambda ()
          (call-with-cancellation-masked
            (lambda (restore)
              (view-record-leader-set! v c)
              (client-view-step-set! cs step)
              ;; A page keeps the end it is told to through its step, and
              ;; would go straight back to it.
              (leave-end! v)
              (view-record-moved?-set! v #f)
              (set! dirty? #t)))
          (let ([a (ask-until-read who c v 'settled (page-step-number step))])
            (and (eq? (car a) 'ok) (cdr a))))
        (lambda ()
          (unless (and t (memq (task-state t) '(paused woken)))
            (when (eq? (client-view-step cs) step)
              (client-view-step-set! cs #f)
              (let* ([f (client-view-facts cs)] [laid? (and f (eqv? (facts-placed f) (page-step-number step)))])
                (put-place! v (if laid? (facts-place 'position f) (view-record-place v)) c)
                (keep-shown-end! v))))))))

  ;; Point the step left goes into view, or under page-scroll-keeps-row
  ;; as many rows on as the top row went, at its place in its row.
  (define (stepped! v b before f)
    (let ([doc (buffers:document b)])
      (if (and before (page-scroll-keeps-row) (not (cursor-in-foot? v)))
          (keep-row! v b doc before f)
          (move-point-into-view! v b doc f #f))))

  ;; The top row and the share of it above the edge say how far the step
  ;; went in rows, which keeps point on its line of the view where rows
  ;; are one line each.
  (define (keep-row! v b doc before f)
    (let* ([total (view-total v doc)]
           [top (lambda (f) (+ (row-of v doc (spot-position (facts-top f))) (facts-top-share f)))]
           [p (point-of (car (view-record-cursors v)))] [row (row-of v doc p)]
           [to (fxmax 0 (fxmin (fx- total 1) (fx+ row (exact (round (- (top f) (top before)))))))]
           [s (row-position v doc to)]
           [e (if (fx< (fx+ to 1) total) (fx- (row-position v doc (fx+ to 1)) 1) (let-values ([(lo hi) (bounds-of v)]) hi))])
      (set-point-quietly! v b (fxmax s (fxmin e (fx+ s (fx- p (row-position v doc row))))))
      ;; Inside a row of many rows of text the step is a share of one
      ;; row, and point's place in it would be left out of view.
      (when (and (wrap-lines) (facts-pin f))
        (move-point-into-view! v b doc f #f))))

  (define (raise-scroll-limit who forward?)
    (raise (condition (%make-scroll-limit) (make-who-condition who)
                      (make-message-condition (if forward? "end of buffer" "beginning of buffer")))))

  ;; As Emacs's scroll-up-command under scroll-error-top-bottom.
  (define (page-to-end! v b forward? by)
    (let ([c (car (view-record-cursors v))] [doc (buffers:document b)])
      (let-values ([(lo hi) (bounds-of v)])
        (let ([p (point-of c)] [edge (stop-within b lo hi (if forward? hi lo))])
          (and (not (fx= p edge)) (not (in-foot? v p))
               (begin
                 (move-point! v c
                   (if by
                       (let ([line ((if forward? fx+ fx-) (document:line doc p) by)])
                         (cond
                           [(fx> line (document:line doc hi)) hi]
                           [(fx< line (document:line doc lo)) lo]
                           [else (document:line-start doc line)]))
                       edge))
                 (primary-moved! v)
                 #t))))))

  (define (field item key) (let ([e (assoc key item)]) (if e (cdr e) 'null)))

  (define (field-or-false item key) (let ([e (assoc key item)]) (and e (cdr e))))

  ;; Recentering and moving to a row take turns through one cycle, as
  ;; Emacs's recenter-top-bottom and move-to-window-line-top-bottom share
  ;; recenter-last-op.
  (define last-alignment 'end)

  (define (next-position again?)
    (if again? (case last-alignment [(center) 'start] [(start) 'end] [else 'center]) 'center))

  ;; As in Emacs's recenter-top-bottom, a prefix takes no turn in the
  ;; cycle, and the cycle's top and bottom are rows 0, kept outside the
  ;; scroll margin as a number's rows are.
  (define (recenter! v b again? prefix)
    (let ([p (point-of (car (view-record-cursors v)))]
          [row (cond [(or (not prefix) (pair? prefix)) #f] [(eq? prefix '-) -1] [else prefix])])
      (cond
        [(not prefix)
         (let ([edge (next-position again?)])
           (place-view! v p edge #f)
           (set! last-alignment edge))]
        [(not row) (place-view! v p 'center #f)]
        [(< row 0) (place-view! v p 'end (- -1 row))]
        [else (place-view! v p 'start row)])))

  (define current-context (make-thread-parameter #f))
  (define in-line? (make-thread-parameter #f))
  ;; Inside a whole node no row is a block of the view's, so none has a
  ;; number.
  (define in-whole? (make-thread-parameter #f))
  (define in-element (make-thread-parameter #f))
  (define drawing (make-thread-parameter '()))

  (define (drawing? v) (memq v (drawing)))

  (define-record-type (context new-context context?)
    (sealed #t)
    (fields view client doc lo hi ws we first-row first-start first-piece end-row root cursors anchors regions spans longest
            folds fold-marks item-ids foot? marks? ends pieces gaps (mutable row) (mutable gutter) (mutable point) (mutable point-row)
            (mutable outlined) line-spans))

  (define-record-type gutter
    (sealed #t)
    (fields drawn-by columns cells placed))

  ;; CLASSES and ATTRIBUTES are kept apart from OPEN, since an atom
  ;; standing alone that the span covers takes them on its own element.
  (define-record-type span-entry
    (sealed #t)
    (fields start end rank open open-text marked close before after replace classes attributes))

  (define-record-type span-style
    (sealed #t)
    (fields open open-text marked close before after replace classes attributes line-face wrap-indent below))

  (define-record-type line-span
    (sealed #t)
    (fields start end rank face wrap-indent below))

  (define-record-type insertion
    (sealed #t)
    (fields at order html span marked?))

  ;; KIND is text for a stretch of text drawn bare, empty for an element
  ;; with no text and no mark, and marked for anything else.
  (define-record-type content-piece
    (sealed #t)
    (fields stack from to html kind))


  (define (by-position marks) (list-sort (lambda (a b) (fx< (car a) (car b))) marks))

  (define (cursor-points v)
    (if (cursor-visible)
        (by-position
          (let loop ([cs (view-record-cursors v)] [primary? #t])
            (if (null? cs)
                '()
                (cons (cons (point-of (car cs)) primary?) (loop (cdr cs) #f)))))
        '()))

  (define (anchor-points v)
    (by-position
      (map (lambda (a) (cons (spot-position (anchor-record-spot a)) (anchor-html a)))
           (hashtable-ref anchors-by-view v '()))))

  (define (escape-attribute s p)
    (string-for-each
      (lambda (c)
        (case c
          [(#\&) (put-string p "&amp;")]
          [(#\<) (put-string p "&lt;")]
          [(#\>) (put-string p "&gt;")]
          [(#\") (put-string p "&quot;")]
          [else (put-char p c)]))
      s))

  (define (attribute-name? s)
    (and (string? s) (fx> (string-length s) 0)
         (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_ #\: #\.))))
                  (string->list s))))

  (define (attribute-text v)
    (cond
      [(string? v) v]
      [(symbol? v) (symbol->string v)]
      [(number? v) (number->string v)]
      [else #f]))

  (define (report-as module c)
    (if module
        (call-as-owner module (lambda () (report c)))
        (report c)))

  ;; Attribute names come from users' tables, so the element is written
  ;; here rather than by haml, which takes names only as written in code.
  (define (value-attributes value malformed!)
    (let loop ([value (if (list? value) value '())] [classes '()] [others '()])
      (cond
        [(null? value) (values (reverse classes) (reverse others))]
        [(and (pair? (car value)) (symbol? (caar value)) (tables:ref span-properties (caar value) #f))
         => (lambda (proc)
              (let add ([as (let ([as (guard (c [(not (cancelled? c)) (report c) '()])
                                        (proc (cdar value)))])
                              (if (and (list? as) (for-all (lambda (a) (and (pair? a) (attribute-name? (car a)))) as))
                                  as
                                  (begin (malformed! (caar value) as) (if (list? as) as '()))))]
                        [classes classes] [others others])
                (cond
                  [(null? as) (loop (cdr value) classes others)]
                  [(not (and (pair? (car as)) (attribute-name? (caar as)))) (add (cdr as) classes others)]
                  [(string=? (caar as) "class")
                   (let ([t (attribute-text (cdar as))])
                     (add (cdr as) (if t (cons t classes) classes) others))]
                  [else
                   (let ([t (if (eq? (cdar as) #t) #t (attribute-text (cdar as)))]
                         [others (remp (lambda (o) (string=? (car o) (caar as))) others)])
                     (add (cdr as) classes (if t (cons (cons (caar as) t) others) others)))])))]
        [else (loop (cdr value) classes others)])))

  (define (put-element p tag classes others value-classes value-others)
    (let ([classes (append classes value-classes)]
          [others (append (remp (lambda (o) (assoc (car o) value-others)) others) value-others)])
      (put-char p #\<)
      (put-string p tag)
      (unless (null? classes)
        (put-string p " class=\"")
        (escape-attribute (car classes) p)
        (for-each (lambda (c) (put-char p #\space) (escape-attribute c p)) (cdr classes))
        (put-char p #\"))
      (for-each
        (lambda (a)
          (put-char p #\space)
          (put-string p (car a))
          (when (string? (cdr a))
            (put-string p "=\"")
            (escape-attribute (cdr a) p)
            (put-char p #\")))
        others)
      (put-char p #\>)))

  (define-record-type element
    (sealed #t)
    (fields tag classes attributes content))

  (define void-tags '("area" "br" "col" "hr" "img" "source" "track" "wbr"))

  ;; HTML's parser reads what these hold as text or drops it, takes them
  ;; for a part of the document or another element, or a browser runs,
  ;; frames or sends what they name or gives them the keys pressed.
  (define refused-tags
    '("applet" "base" "basefont" "bgsound" "body" "embed" "form" "frame" "frameset" "head" "html" "iframe" "image" "input" "link"
      "math" "meta" "noembed" "noframes" "noscript" "object" "optgroup" "option" "param" "plaintext" "script" "select" "style" "svg"
      "template" "textarea" "title" "xmp"))

  ;; The classes this plugin's scripts and stylesheet know its own
  ;; elements by.
  (define refused-classes
    '("at-cursor" "datum" "fold" "line" "node" "piece" "primary" "undefined-kind" "view" "view-anchor" "view-gutter" "view-gutter-cell"
      "view-gutter-cells" "view-gutter-gap" "view-lines" "view-spacer" "whole"))

  (define (lower? c) (char<=? #\a c #\z))

  (define (digit? c) (char<=? #\0 c #\9))

  ;; No hyphen: Datastar searches all that an element with a hyphenated
  ;; name no script defined holds, again for each element added to it, and
  ;; one a script did define, as a view's, is that script's.
  (define (own-tag? s)
    (and (string? s) (fx> (string-length s) 0) (lower? (string-ref s 0))
         (for-all (lambda (c) (or (lower? c) (digit? c))) (string->list s))
         (not (member s refused-tags))))

  (define (string-starts? s prefix)
    (let ([n (string-length prefix)])
      (and (fx>= (string-length s) n) (string=? (substring s 0 n) prefix))))

  ;; An id, or a name, is also a property of the page's document, where a
  ;; picture named body hides the body from every script. Of the data
  ;; attributes some are marks, and Datastar runs others as code.
  (define (own-attribute-name? s)
    (and (string? s) (fx> (string-length s) 0) (lower? (string-ref s 0))
         (for-all (lambda (c) (or (lower? c) (digit? c) (char=? c #\-))) (string->list s))
         (not (member s '("contenteditable" "id" "name")))
         (not (string-starts? s "on"))
         (not (string-starts? s "data-"))))

  ;; A browser passes over blanks and controls before an address's scheme,
  ;; and line breaks and tabs in it.
  (define (runs-code? address)
    (string-starts? (string-downcase (list->string (filter (lambda (c) (char<? #\space c)) (string->list address)))) "javascript:"))

  (define (words s)
    (let loop ([cs (string->list s)] [word '()] [found '()])
      (define (ended) (if (null? word) found (cons (list->string (reverse word)) found)))
      (cond
        [(null? cs) (reverse (ended))]
        [(char<=? (car cs) #\space) (loop (cdr cs) '() (ended))]
        [else (loop (cdr cs) (cons (car cs) word) found)])))

  (define (own-attributes attributes)
    (define (refuse message . irritants) (apply assertion-violation 'views:draw-element message irritants))
    (unless (list? attributes) (refuse "not a list of attributes" attributes))
    (let loop ([as attributes] [classes '()] [others '()])
      (if (null? as)
          (values classes (reverse others))
          (let ([a (car as)])
            (unless (and (pair? a) (own-attribute-name? (car a))) (refuse "not an attribute a kind may give" a))
            (let* ([name (car a)] [class? (string=? name "class")]
                   [value (or (attribute-text (cdr a)) (and (eq? (cdr a) #t) (not class?)))])
              (when (assoc name others) (refuse "an attribute given twice" name))
              (cond
                [(not (cdr a)) (loop (cdr as) classes others)]
                [(not value) (refuse "not an attribute's value" a)]
                [class?
                 (let ([names (words value)])
                   (for-each (lambda (c) (when (member c refused-classes) (refuse "a class only views gives" c))) names)
                   (loop (cdr as) (append classes names) others))]
                [(and (string=? name "href") (string? value) (runs-code? value)) (refuse "an address that runs code" value)]
                [else (loop (cdr as) classes (cons (cons name value) others))]))))))

  (define (own-element node tag attributes draw-content)
    (unless (own-tag? tag) (assertion-violation 'views:draw-element "not a tag a kind may draw" tag))
    (when (and (member tag void-tags) (not (document:atom? node)))
      (assertion-violation 'views:draw-element "an element that holds nothing, for a node that is no atom" tag node))
    (let-values ([(classes others) (own-attributes attributes)])
      (make-element tag classes others
        (if (member tag void-tags) '() (checked-markup (parameterize ([in-element (cons node tag)]) (draw-content)))))))

  ;; Only the element a draw returns gets the node's marks, and as part of
  ;; other markup it is no HTML: found once the screen is put together, it
  ;; would fail the whole screen.
  (define (checked-markup html)
    (when (let holds? ([h html]) (or (element? h) (and (pair? h) (or (holds? (car h)) (holds? (cdr h))))))
      (assertion-violation 'views:draw-element "an element of a kind's own inside other markup"))
    html)

  ;; COVERING are the spans whose classes and attributes the element
  ;; carries, the innermost last: of two attributes of one name its own
  ;; stands, but for a style, which adds to the kind's.
  (define (element-html e classes marks covering)
    (let* ([tag (element-tag e)] [style (assoc "style" (element-attributes e))]
           [others (covering-attributes covering)] [over (assoc "style" others)]
           [others (if (and style over (string? (cdr style)) (string? (cdr over)))
                       (cons (cons "style" (string-append (cdr style) "; " (cdr over))) (remq over others))
                       others)])
      (list (raw-html
              (call-with-string-output-port
                (lambda (p)
                  (put-element p tag (append classes (element-classes e)) (append marks (element-attributes e))
                    (covering-classes covering) others))))
            (element-content e)
            (if (member tag void-tags) '() (raw-html (string-append "</" tag ">"))))))

  ;; A list of faces is drawn as nested elements, the first innermost, so
  ;; its rules win, as Emacs gives a list's earlier faces priority.
  ;; What the value gives a node standing alone comes with the first
  ;; face, whose rules win.
  (define (span-open value marks malformed! click)
    (let* ([value (if (list? value) value '())]
           [face? (lambda (e) (and (pair? e) (eq? (car e) 'face)))]
           [faces (let ([f (value-ref value 'face)]) (if (and (pair? f) (list? f)) f (list f)))]
           [of-face (lambda (face)
                      (if (exists face? value)
                          (let-values ([(c o) (value-attributes (list (cons 'face face)) malformed!)]) (cons c o))
                          (cons '() '())))]
           [face-parts (map of-face faces)]
           [rest (let-values ([(c o) (value-attributes (remp face? value) malformed!)]) (cons c o))]
           [joined (lambda (a b)
                     (cons (append (car a) (car b))
                           (append (remp (lambda (o) (assoc (car o) (cdr b))) (cdr a)) (cdr b))))]
           [element-start (lambda (parts click)
                            (call-with-string-output-port
                              (lambda (p)
                                (put-element p "span" '() (if click (cons (cons "data-click" click) marks) marks) (car parts) (cdr parts)))))]
           [bare (element-start (cons '() '()) #f)]
           [outer-first (reverse face-parts)]
           [elements (filter (lambda (open) (not (string=? open bare)))
                       (cons (element-start (joined (car outer-first) rest) click)
                             (map (lambda (parts) (element-start parts #f)) (cdr outer-first))))]
           [node (joined (car face-parts) rest)])
      (values (and (pair? elements) (apply string-append elements)) (length elements) (car node) (cdr node))))

  (define (span-closing n)
    (if (fx= n 1)
        span-close
        (raw-html (apply string-append (make-list n "</span>")))))

  (define (value-ref value key)
    (and (list? value)
         (let ([e (find-first (lambda (e) (and (pair? e) (eq? (car e) key))) value)]) (and e (cdr e)))))

  ;; One styler serves a whole draw, so each value's attributes are made
  ;; once and a malformed entry of views:span-properties is reported once.
  (define (span-styler)
    (let ([styles (make-hashtable equal-hash equal?)] [reported '()])
      (define (malformed! key as)
        (unless (memq key reported)
          (set! reported (cons key reported))
          (report (condition (make-who-condition 'views:span-properties)
                             (make-message-condition "not a list of attribute names and values")
                             (make-irritants-condition (list key as))))))
      (lambda (value marks click)
        (let ([key (cons (cons click marks) value)])
          (or (hashtable-ref styles key #f)
              (let ([style (let-values ([(open n node-classes node-others) (span-open value marks malformed! click)])
                             (make-span-style (and open (raw-html open)) open (and open (own-mark open)) (span-closing n)
                                              (value-ref value 'before) (value-ref value 'after) (value-ref value 'replace)
                                              node-classes node-others
                                              (let ([face (value-ref value 'line-face)]) (and (symbol? face) (symbol->string face)))
                                              (let ([n (value-ref value 'wrap-indent)]) (and (fixnum? n) (fx> n 0) n))
                                              (value-ref value 'below)))])
                (hashtable-set! styles key style)
                style))))))

  (define (styled-entry style start end rank)
    (make-span-entry start end rank (span-style-open style) (span-style-open-text style) (span-style-marked style) (span-style-close style)
                     (span-style-before style) (span-style-after style) (span-style-replace style)
                     (span-style-classes style) (span-style-attributes style)))

  (define-record-type span-group
    (sealed #t)
    (fields priority keymap spans))

  ;; Of a source and a layer of one priority, the source is drawn inside,
  ;; so it comes after the layers in the stable sort.
  (define (span-groups b v client ws we)
    (define (source-spans source)
      (lambda ()
        (guard (c [(not (cancelled? c)) (report c) '()])
          (let ([spans (source v client ws we)])
            (unless (and (list? spans)
                         (for-all (lambda (s) (and (list? s) (fx= (length s) 3) (fixnum? (car s)) (fixnum? (cadr s)))) spans))
              (assertion-violation 'views:span-sources "a source returned what is not a list of spans" spans))
            spans))))
    (list-sort (lambda (x y) (< (span-group-priority x) (span-group-priority y)))
               (append (map (lambda (l) (make-span-group (buffers:layer-priority l) (buffers:layer-keymap l) (lambda () (buffers:spans l ws we))))
                            (let* ([layers (buffers:layers b v)]
                                   [layers (if (holds-markup? b) (remq (buffers:layer b markup) layers) layers)])
                              (if (and (buffers:spans? b unmarked-look) (not (hide-markup?))) (remq (buffers:layer b unmarked-look) layers) layers)))
                       (if (holds-markup? b)
                           (list (make-span-group (most-negative-fixnum) #f
                                   (lambda () (map (lambda (r) (list (hidden-range-start r) (hidden-range-end r) (list (cons 'replace (hidden-range-datum r)))))
                                                   (remp hidden-range-lines? (hidden-markup v b ws we)))))
                                 (make-span-group (most-negative-fixnum) #f
                                   (lambda () (map (lambda (r) (list (hidden-range-start r) (hidden-range-end r) (list (cons 'below (hidden-range-datum r)))))
                                                   (underdrawn-markup v b ws we)))))
                           '())
                       (if client
                           (map (lambda (e) (make-span-group (cdr e) #f (source-spans (car e)))) (tables:entries span-sources))
                           '())
                       (let* ([cs (and client (hashtable-ref (view-record-clients v) client #f))]
                              [q (and cs (client-view-question cs))])
                         (if (and q (eq? (page-question-kind q) 'shown))
                             (list (make-span-group (most-negative-fixnum) #f (lambda () (asked-spans b q ws we))))
                             '())))))

  ;; Each range a page is asked about is an element of its own, named by
  ;; its place among the ranges, and drawn where edits made since the
  ;; page was asked have left its text.
  (define (asked-spans b q ws we)
    (let ([ranges (car (page-question-args q))] [version (cdr (page-question-args q))])
      (let loop ([i (fx- (vector-length ranges) 1)] [acc '()])
        (if (fx< i 0)
            acc
            (loop (fx- i 1)
                  (let ([r (range-now b (vector-ref ranges i) version)])
                    (if (and r (fx< (car r) we) (fx< ws (cdr r)))
                        (cons (list (car r) (cdr r) (list (cons 'tuna-range (number->string i)))) acc)
                        acc)))))))

  ;; A range of the buffer at VERSION as edits since have left it: #f
  ;; once nothing of it is left, or the edits are kept no longer.
  (define (range-now b r version)
    (let ([start (buffers:map-position b (car r) version)] [end (buffers:map-position b (cdr r) version)])
      (and start end (fx< start end) (cons start end))))

  (define (range-attributes index)
    (if (string? index) (list (cons "data-tuna-range" index)) '()))

  ;; A span of a layer above priority 0 that the region reaches is
  ;; marked as above it and keeps its own background, as Emacs's region
  ;; overlay, with no primary priority, sits above text properties and
  ;; below an overlay with one, such as a search match.
  (define above-region '(("data-tuna-above" . #t)))

  ;; A span that only decorates lines is no element in them, so that it
  ;; costs their content nothing however long it is.
  (define (window-spans b v client regions ws we)
    (let ([groups (span-groups b v client ws we)] [style (span-styler)] [wrap? (wrap-lines)] [lines '()])
      (define (span-click keymap s)
        (and keymap
             (let ([state (click-state keymap (make-posn-record (view-record-id v) (car s) #f '() #f #f #f))])
               (and state (symbol->string state)))))
      (let loop ([groups groups] [rank 0] [acc '()])
        (if (null? groups)
            (values (list->vector (list-sort (lambda (a b) (fx< (span-entry-start a) (span-entry-start b))) acc))
                    ;; The longer first where two start together, so that of
                    ;; one layer's spans the one inside comes after.
                    (list-sort (lambda (a b)
                                 (or (fx< (line-span-start a) (line-span-start b))
                                     (and (fx= (line-span-start a) (line-span-start b)) (fx> (line-span-end a) (line-span-end b)))))
                               lines))
            (let ([g (car groups)])
              (loop (cdr groups) (fx+ rank 1)
                    (fold-left
                      (lambda (acc s)
                        (let ([style (style (caddr s)
                                            (if (and (> (span-group-priority g) 0)
                                                     (region-reaches? regions (car s) (cadr s)))
                                                above-region
                                                '())
                                            (span-click (span-group-keymap g) s))])
                          (let ([face (span-style-line-face style)] [indent (and wrap? (span-style-wrap-indent style))] [below (span-style-below style)])
                            (if (and (or face indent below) (fx< (car s) (cadr s)))
                                (begin
                                  (set! lines (cons (make-line-span (car s) (cadr s) rank face indent below) lines))
                                  (if (or (span-style-open style) (span-style-before style) (span-style-after style) (span-style-replace style))
                                      (cons (styled-entry style (car s) (cadr s) rank) acc)
                                      acc))
                                (cons (styled-entry style (car s) (cadr s) rank) acc)))))
                      acc ((span-group-spans g)))))))))

  ;; What a page is told of the region in the text drawn: the stretches
  ;; of text it colours, and every line end it goes on past, where the
  ;; newline shows, an empty line's too. The page colours the text with
  ;; no element in it: an element between two characters changes how the
  ;; text around it is shaped and where its rows break.
  (define (region-marks ctx)
    (let ([doc (context-doc ctx)] [ws (context-ws ctx)] [we (context-we ctx)] [regions (context-regions ctx)])
      (define last-line (document:line doc (document:length doc)))
      (define (newlines from to ends)
        (let loop ([line (document:line doc (fx- to 1))] [ends ends])
          (let ([newline (and (fx< line last-line) (fx- (document:line-start doc (fx+ line 1)) 1))])
            (cond
              [(or (not newline) (fx>= newline to)) (if (fx> line 0) (loop (fx- line 1) ends) ends)]
              [(fx< newline from) ends]
              ;; One in a fold, or in lines drawn as something else, is
              ;; laid nowhere.
              [else (loop (fx- line 1) (if (fold-holding (context-view ctx) newline) ends (cons newline ends)))]))))
      (let loop ([i (fx- (vector-length regions) 1)] [text '()] [ends '()])
        (if (fx< i 0)
            (and (or (pair? text) (pair? ends))
                 (list (cons "text" (list->vector text)) (cons "ends" (list->vector ends))))
            (let* ([r (vector-ref regions i)] [from (fxmax (car r) ws)] [to (fxmin (cdr r) we)])
              (loop (fx- i 1)
                    (if (fx< from to) (cons (vector from to) text) text)
                    (if (fx< from to) (newlines from to ends) ends)))))))

  (define (joined-marks a b)
    (if (and a b)
        (map (lambda (x y) (cons (car x) (list->vector (append (vector->list (cdr x)) (vector->list (cdr y)))))) a b)
        (or a b)))

  ;; Ranges of several cursors that overlap or meet are joined, so a line
  ;; two of them hold between them is held, and they draw one span.
  (define (region-ranges-of v doc cursors)
    (let ([n (document:length doc)])
      (define (range? r)
        (and (pair? r) (fixnum? (car r)) (fixnum? (cdr r)) (fx<= 0 (car r) (cdr r) n)))
      (let ([ranges (fold-left
                      (lambda (acc c)
                        (let ([rs (guard (e [(not (cancelled? e)) (report e) '()])
                                    (region-ranges v c))])
                          (if (and (list? rs) (for-all range? rs))
                              (append (filter (lambda (r) (fx< (car r) (cdr r))) rs) acc)
                              (begin
                                (report (condition (make-who-condition 'views:region-ranges)
                                                   (make-message-condition "not a list of ranges in the buffer")
                                                   (make-irritants-condition (list rs))))
                                acc))))
                      '() cursors)])
        (let join ([rs (list-sort (lambda (a b) (fx< (car a) (car b))) ranges)])
          (cond
            [(or (null? rs) (null? (cdr rs))) rs]
            [(fx>= (cdar rs) (caadr rs))
             (join (cons (cons (caar rs) (fxmax (cdar rs) (cdadr rs))) (cddr rs)))]
            [else (cons (car rs) (join (cdr rs)))])))))

  (define (range-after regions position)
    (let search ([a 0] [z (vector-length regions)])
      (if (fx< a z)
          (let ([m (fxquotient (fx+ a z) 2)])
            (if (fx<= (cdr (vector-ref regions m)) position)
                (search (fx+ m 1) z)
                (search a m)))
          a)))

  (define (region-holds? regions start end)
    (let ([i (range-after regions start)])
      (and (fx< i (vector-length regions))
           (let ([r (vector-ref regions i)]) (and (fx<= (car r) start) (fx<= end (cdr r)))))))

  ;; An empty span reaches the region when the region holds its place.
  (define (region-reaches? regions start end)
    (let ([i (range-after regions start)])
      (and (fx< i (vector-length regions))
           (fx< (car (vector-ref regions i)) (fxmax end (fx+ start 1))))))

  (define (own-mark open)
    (let* ([name " data-tuna-at=\""] [k (string-length name)])
      (let loop ([i 0])
        (cond
          [(char=? (string-ref open i) #\>) #f]
          [(and (char=? (string-ref open i) #\space) (fx<= (fx+ i k) (string-length open)) (string=? (substring open i (fx+ i k)) name)) (fx+ i k)]
          [else (loop (fx+ i 1))]))))

  ;; A span that holds a stretch of text and no other mark carries the
  ;; stretch's mark itself, on its outermost element, in one attribute
  ;; with the mark it was given: HTML's parser drops a second of one name.
  (define (marked-open s at)
    (let* ([text (span-entry-open-text s)] [own (span-entry-marked s)]
           [i (or own (let loop ([i 0]) (if (char=? (string-ref text i) #\>) i (loop (fx+ i 1)))))])
      (raw-html (string-append (substring text 0 i)
                               (if own (string-append (text-mark at) " ") (string-append " data-tuna-at=\"" (text-mark at) "\""))
                               (substring text i (string-length text))))))

  (define (longest-span spans)
    (let loop ([i 0] [longest 0])
      (if (fx= i (vector-length spans))
          longest
          (let ([s (vector-ref spans i)])
            (loop (fx+ i 1) (fxmax longest (fx- (span-entry-end s) (span-entry-start s))))))))

  (define (make-context v b doc client)
    (let-values ([(ws we first-row end-row) (client-run! v doc (view-client v client))])
      (run-context v b doc client ws we first-row end-row 'scrolled)))

  (define (foot-context v b doc client)
    (let ([start (foot-position v)])
      (and start
           (let-values ([(lo hi) (item-bounds v doc)])
             (run-context v b doc client start hi (scrolled-rows v doc) (view-total v doc) 'foot)))))

  ;; The rows from FIRST-ROW to END-ROW, which hold WS to WE, as PART of
  ;; the view: scrolled, foot or measured. Rows drawn only to be measured
  ;; are drawn a second time in one page, so they carry nothing that names
  ;; an element, and nothing that takes no room in a row: no id, anchor or
  ;; gutter. A line of the foot that does not wrap is drawn with all its
  ;; pieces.
  (define (run-context v b doc client ws we first-row end-row part)
    (let-values ([(lo hi) (bounds-of v)])
      (let* ([cs (view-client v client)] [rows (view-rows v doc)] [measured? (eq? part 'measured)]
             [regions (list->vector (region-ranges-of v doc (view-record-cursors v)))]
             [end (fxmin hi (fx- (document:length doc) 1))])
        (define (shown marks) (filter (lambda (m) (or (fx< (fx- ws 1) (car m) we) (fx= (car m) we end))) marks))
        (let-values ([(spans line-spans) (window-spans b v client regions ws we)]
                     [(pieces gaps) (if (wrap-lines)
                                        (values #f '())
                                        (sideways-pieces v doc ws we (if (eq? part 'foot) (lambda (s count) (cons 0 count)) (wanted-pieces v doc cs))))]
                     [(first-number first-start first-end) (if (fx< first-row end-row)
                                                               (row-numbered v doc first-row)
                                                               (values first-row ws ws))])
          (new-context v client doc lo hi ws (if (fx< end-row (row-map-total rows)) we (fx+ we 1)) first-row first-start
                       (fx- first-row first-number) end-row (document:token doc 0)
                       (if measured? '() (shown (cursor-points v))) (if measured? '() (shown (anchor-points v)))
                       regions spans (longest-span spans) (fold-index-spans (fold-index-of v)) (row-map-marks rows)
                       (and (not measured?) (item-ids v b)) (eq? part 'foot) #t (make-eqv-hashtable) pieces gaps first-row
                       (and client (not measured?) (gutter-of v doc client ws we))
                       #f #f '() line-spans)))))

  ;; A view drawn inside a row drawn to be measured would stand in its
  ;; page twice, so the row cannot be drawn so: the box says one was met.
  (define measuring (make-thread-parameter #f))

  (define (text-face-name)
    (let ([face (text-face)]) (and face (symbol->string face))))

  (define (wrapped-text-width) (and (wrap-lines) (text-width)))

  (define (text-width-style width) (and width (format "--views-text-width: ~a" width)))

  ;; Lines that do not wrap run past the view's width, and a line's face
  ;; must reach as far as they do.
  (define (unwrapped-line-faces? ctx) (and (not (wrap-lines)) (pair? (context-line-spans ctx))))

  ;; A route the rows drawn for the page hold is read there. Any other is
  ;; drawn whole beside them, for the page's scroller to lay out where it
  ;; neither shows nor takes room, and without its rows' numbers where it
  ;; could not be drawn as it stands among the view's rows.
  (define (routes-html v b doc client ctx cs)
    (let ([first (context-first-row ctx)] [end (context-end-row ctx)] [scrolled (scrolled-rows v doc)] [total (view-total v doc)])
      (map (lambda (route)
             (let ([lo (fxmin (car route) total)] [hi (fxmin (cdr route) total)])
               (if (or (fx>= lo hi) (fx>= lo scrolled) (and (fx<= first lo) (fx<= hi (if (fx= end scrolled) total end))))
                   '()
                   (let* ([ws (row-position v doc lo)] [to (fxmax hi (row-after v doc ws))] [we (row-position v doc to)]
                          [measured (run-context v b doc client ws we lo to 'measured)] [met (box #f)]
                          [html (parameterize ([current-context measured] [in-line? #f] [in-whole? #f] [measuring met])
                                  (root-html measured))])
                     (if (unbox met)
                         (haml (:div.view-lines ([slot "measure"])))
                         (let ([width (wrapped-text-width)])
                           (haml (:div.view-lines ([slot "measure"] [data-tuna-from lo] [data-tuna-to to]
                                                   [data-face (text-face-name)] [data-text-width width] [style (text-width-style width)]
                                                   [data-line-faces (unwrapped-line-faces? measured)])
                                   html))))))))
           (client-view-routes cs))))

  ;; The row's start, by which its element is given an id.
  (define (note-point-row! ctx s e)
    (when (and (context-marks? ctx) (not (context-point-row ctx)))
      (let ([p (point-of (car (view-record-cursors (context-view ctx))))])
        (when (fx<= s p e) (context-point-row-set! ctx s)))))

  ;; The page's morph pairs a row by its id, since the rows drawn change,
  ;; or move, as a terminal's do. The elements of a node drawn whole are
  ;; all in every screen, and the morph climbs from each id to the top of
  ;; the page, so in a large table the ids cost more than all else: only
  ;; the row the page keeps in view, which it looks up by its id, has one
  ;; there.
  (define (without-ids?) (and (in-whole?) (in-element)))

  (define (row-id ctx s)
    (and (or (not (without-ids?)) (eqv? s (context-point-row ctx))) (item-id ctx s)))

  (define (gutter-entries? entries)
    (and (list? entries)
         (for-all (lambda (e) (and (list? e) (fx= (length e) 2) (fixnum? (car e)))) entries)))

  (define (sized-column column v client)
    (let ([width (%gutter-column-width column)])
      (if (procedure? width)
          (let ([n (width v client)])
            (unless (%gutter-width? n)
              (assertion-violation 'views:gutter-column "a width procedure returned what is not a non-negative real number" n))
            (%make-gutter-column (%gutter-column-order column) (%gutter-column-name column) n))
          column)))

  ;; A source that fails, or its column's width, is reported and the
  ;; column left out, as a span source's spans are.
  (define (gutter-of v doc client ws we)
    (let ([drawn (fold-left
                   (lambda (acc e)
                     (or (guard (c [(not (cancelled? c)) (report c) #f])
                           (let ([entries ((car e) v client ws we)])
                             (unless (or (not entries) (gutter-entries? entries))
                               (assertion-violation 'views:gutter-sources "a source returned what is not a list of entries" entries))
                             (and entries (cons (cons* (sized-column (cdr e) v client) (car e) entries) acc))))
                         acc))
                   '() (tables:entries gutter-sources))])
      (and (pair? drawn)
           (let* ([drawn (list-sort (lambda (a b) (< (%gutter-column-order (car a)) (%gutter-column-order (car b)))) drawn)]
                  [n (length drawn)]
                  [cells (make-eqv-hashtable)])
             (let loop ([drawn drawn] [i 0])
               (unless (null? drawn)
                 (for-each
                   (lambda (entry)
                     (let* ([line (document:line doc (car entry))]
                            [row (or (hashtable-ref cells line #f)
                                     (let ([row (make-vector n #f)]) (hashtable-set! cells line row) row))])
                       (vector-set! row i (cadr entry))))
                   (cddar drawn))
                 (loop (cdr drawn) (fx+ i 1))))
             (make-gutter (map cadr drawn) (map car drawn) cells (make-eqv-hashtable))))))

  ;; The parts of a view share one place for their text to start at, so
  ;; each has every column either draws, as wide as the wider.
  (define (join-gutters! a b)
    (let ([gutters (filter values (map context-gutter (list a b)))])
      (define (column-in g source)
        (let loop ([ss (gutter-drawn-by g)] [cs (gutter-columns g)] [i 0])
          (cond [(null? ss) (values #f #f)] [(eq? (car ss) source) (values (car cs) i)] [else (loop (cdr ss) (cdr cs) (fx+ i 1))])))
      (define (widest source)
        (fold-left (lambda (widest g)
                     (let-values ([(c i) (column-in g source)])
                       (if (and c (or (not widest) (> (%gutter-column-width c) (%gutter-column-width widest)))) c widest)))
                   #f gutters))
      (unless (null? gutters)
        (let* ([sources (fold-left (lambda (acc g) (append acc (remp (lambda (s) (memq s acc)) (gutter-drawn-by g)))) '() gutters)]
               [drawn (list-sort (lambda (x y) (< (%gutter-column-order (cdr x)) (%gutter-column-order (cdr y))))
                                 (map (lambda (s) (cons s (widest s))) sources))])
          (for-each
            (lambda (ctx)
              (let ([g (context-gutter ctx)] [cells (make-eqv-hashtable)])
                (when g
                  (let-values ([(lines rows) (hashtable-entries (gutter-cells g))])
                    (vector-for-each
                      (lambda (line row)
                        (hashtable-set! cells line
                          (list->vector (map (lambda (d) (let-values ([(c i) (column-in g (car d))]) (and i (vector-ref row i)))) drawn))))
                      lines rows)))
                (context-gutter-set! ctx (make-gutter (map car drawn) (map cdr drawn) cells (make-eqv-hashtable)))))
            (list a b))))))

  ;; Text cut at the gutter's edge never touches a column.
  (define gutter-gap 2)

  (define (columns-size gutter)
    (fold-left (lambda (sum c) (+ sum (%gutter-column-width c))) 0 (gutter-columns gutter)))

  ;; Columns with no width draw in the space the view keeps before its
  ;; text anyway, so the text stays where it is.
  (define (gutter-size gutter)
    (let ([size (columns-size gutter)]) (if (> size 0) (+ size gutter-gap) 0)))

  (define (ch-text x) (string-append (if (integer? x) (number->string (exact x)) (number-text (inexact x))) "ch"))

  (define (in-gap? column) (= (%gutter-column-width column) 0))

  ;; The columns' widths are lengths of the view's own, since a cell may
  ;; have a font of its own.
  (define (gutter-style gutter)
    (string-append "; --views-gutter-size: " (ch-text (gutter-size gutter)) "; --views-gutter-gap: " (ch-text gutter-gap)
                   "; --views-gutter-columns:"
                   (apply string-append
                     (map (lambda (c) (string-append " " (ch-text (%gutter-column-width c)))) (remp in-gap? (gutter-columns gutter))))))

  ;; The cells stand for where the line's first item starts, so a click
  ;; on one, or on text in it, names that place, and the line's text is
  ;; counted past them. A cell in the gap stands beside the whole line
  ;; and the others beside its FIRST? row, so they are placed apart.
  (define (gutter-html ctx line start first?)
    (let* ([g (context-gutter ctx)] [row (hashtable-ref (gutter-cells g) line #f)] [marks? (context-marks? ctx)])
      (define (cell column datum)
        (haml (:span.view-gutter-cell ([data-gutter (%gutter-column-name column)]
                                       [data-tuna-at (and marks? (token-mark start))])
                (when datum (datum-html ctx datum)))))
      (let loop ([columns (gutter-columns g)] [i 0] [cells '()] [gap '()])
        (if (pair? columns)
            (let ([c (car columns)] [d (and row (vector-ref row i))])
              (cond
                [(not (in-gap? c)) (loop (cdr columns) (fx+ i 1) (if first? (cons (cell c d) cells) cells) gap)]
                [d (loop (cdr columns) (fx+ i 1) cells (cons (cell c d) gap))]
                [else (loop (cdr columns) (fx+ i 1) cells gap)]))
            (and (or (pair? cells) (pair? gap))
                 (haml (when (pair? cells) (:span.view-gutter ([contenteditable "false"]) (:span.view-gutter-cells (reverse cells))))
                       (when (pair? gap) (:span.view-gutter.view-gutter-gap ([contenteditable "false"]) (reverse gap)))))))))

  ;; Items are drawn in order, so a line's first item drawn takes its
  ;; cells; a segment past a long line's first, drawn where the run
  ;; starts inside the line, stands below its first row.
  (define (line-gutter-html ctx line rs segment)
    (let ([g (context-gutter ctx)])
      (and g
           (not (hashtable-contains? (gutter-placed g) line))
           (begin
             (hashtable-set! (gutter-placed g) line #t)
             (gutter-html ctx line rs (or (not segment) (fx= (cdr segment) 0)))))))

  (define (number-text x) (number->string (fl/ (flround (fl* x 10000.0)) 10000.0)))

  (define (share-number x) (fl/ (flround (fl* (inexact x) 100000.0)) 100000.0))

  ;; Where the place's row lies, laid at the top edge, or at the edge the
  ;; place names; each cut line's piece at the left edge. MINE tells the
  ;; page whose rest made the place that it is already there. A step
  ;; drawn for the page stands for the place until the page answers it.
  ;; A page that laid the newest place lays no place under its number, so
  ;; it is drawn the stored one: where the leading page last told would
  ;; change its screen at every report and tell it nothing.
  (define (place-prop v doc c cs point)
    (let* ([pl (if (placed-now? v cs) (view-record-place v) (current-place v))]
           [kind (place-kind pl)] [step (client-view-step cs)]
           [own (if (eq? (view-record-place-by v) c) '(("mine" . #t)) '())]
           [n (cons "n" (view-record-place-number v))])
      (cond
        [step
         (let ([n (cons "n" (page-step-number step))] [from (page-step-from step)]
               [by (vector (car (page-step-by step)) (cdr (page-step-by step)))])
           (append (if (page-step-cells? step)
                       (list n (cons "cells" by))
                       (list n (cons "by" by) (cons "off" (page-step-off step))))
                   (if from (list (cons "from" (position-fields v doc from))) '())))]
        [(eq? kind 'position)
         (cons n (append (position-fields v doc pl) (if (eq? pl (view-record-place v)) '() (home-field v)) own))]
        ;; In a wrapped paragraph the row is the whole paragraph, and only
        ;; the cursor's element says which of its lines to lay at the edge.
        ;; The element is kept inside the scroll margin, which is where its
        ;; lines from the edge start counting.
        [(and point (fx= (spot-position (place-spot pl)) (point-of (car (view-record-cursors v)))))
         (cons* n (cons "to" point) (cons "at" (symbol->string kind))
                (cons "off" (fxmax 0 (fx- (or (place-rows pl) 0) (kept-margin v c))))
                (append (home-field v) own))]
        [else
         (cons* n (cons "to" (vector (place-row v doc pl) (case kind [(start) 0] [(center) 0.5] [else 1])))
                (cons "at" (symbol->string kind)) (cons "off" (or (place-rows pl) 0))
                (append (home-field v) own))])))

  ;; The offset across at which the view was left, told beside a place
  ;; that does not say it: a view that keeps its cursor in view is drawn
  ;; where its leading page is, which following may have taken across
  ;; since, and a place at an edge lays an offset along the rows alone.
  ;; A page goes back to it once it shows the cursor, so a page that
  ;; starts must be told it.
  (define (home-field v)
    (if (wrap-lines) '() (list (cons "home" (share-number (place-x (view-record-place v)))))))

  (define (position-fields v doc pl)
    (list (cons "to" (vector (place-row v doc pl) (share-number (place-share pl))))
          (cons "x" (if (wrap-lines) 0.0 (share-number (place-x pl))))
          (cons "left"
                (list->vector
                  (fold-right
                    (lambda (e acc)
                      (let ([p (spot-position (car e))])
                        (let-values ([(n s z) (row-at v doc p)])
                          (let ([cut (and (not (wrap-lines)) (row-cut-line v doc s z))])
                            (if cut
                                (cons (vector n (shown-piece v doc cut p) (share-number (cdr e))) acc)
                                acc)))))
                    '() (place-left pl))))))

  (define (question-prop q)
    (let ([args (page-question-args q)])
      (cons* (cons "q" (page-question-number q))
             (cons "kind" (symbol->string (page-question-kind q)))
             (case (page-question-kind q)
               [(settled) (list (cons "n" args))]
               [(row) (list (cons "at" (symbol->string (car args))) (cons "off" (cdr args)))]
               [(move)
                (list (cons "rows" (car args))
                      (cons "cursors"
                            (list->vector
                              (map (lambda (c) (vector (vector-ref c 0) (vector-ref c 1) (or (vector-ref c 2) 'null))) (cddr args)))))]
               [else '()]))))

  (define (kept-margin v c)
    (let-values ([(columns lines) (body-size-in v c)])
      (if lines (fxmin (scroll-margin) (fxquotient lines 4)) (scroll-margin))))

  ;; Every page keeps the cursor in view under the view's number, but not
  ;; through a step of its own, which keeping the cursor would undo.
  (define (keep-prop v cs point)
    (cond
      [(and (tail) (view-record-end-number v)) => (lambda (n) (list (cons "n" n) (cons "to" "end")))]
      [(and point (keeps-cursor? v cs))
       (cons* (cons "n" (view-record-follow-number v)) (cons "to" point)
              (let ([range (range-kept v)]) (if range (list (cons "range" (vector (car range) (cdr range) (point-of (car (view-record-cursors v)))))) '())))]
      [else #f]))

  (define (range-kept v)
    (let ([proc (range-in-view)])
      (and proc (not (wrap-lines))
           (guard (c [(not (cancelled? c)) (report c) #f])
             (let ([range (proc v)])
               (unless (or (not range)
                           (and (pair? range) (fixnum? (car range)) (fixnum? (cdr range)) (fx<= 0 (car range) (cdr range))))
                 (assertion-violation 'views:range-in-view "the procedure returned what is not a range or #f" range))
               range)))))

  ;; The rows no step has touched since the version of the page's
  ;; previous screen, so the page keeps what it measured of them. Web
  ;; sends only a page's newest screen, so the page may never have seen
  ;; that version, and it applies the counts only from it. A draw at the
  ;; version of the previous one gives what that gave, so a screen nothing
  ;; changed is the same screen, which web does not send again.
  (define (edits-prop v cs)
    (let ([then (client-view-screen-version cs)] [now (view-record-version v)])
      (unless (and then (fx= then now) (client-view-edits cs))
        (client-view-screen-version-set! cs now)
        (client-view-edits-set! cs
          (cons (cons "version" now)
                (if then
                    (cons (cons "since" then)
                          (let ([kept (kept-since v then)])
                            (if kept (list (cons "kept" (vector (car kept) (cdr kept)))) '())))
                    '()))))
      (client-view-edits cs)))

  ;; A mark names what an element stands for by its value alone, so the
  ;; page sends the marks under a point and Tuna finds the place. A view
  ;; is named with the buffer it shows and that buffer's version, which
  ;; positions in it are counted at.
  (define (view-mark-text v)
    (string-append "v" (number->string (view-record-id v)) "." (number->string (view-record-shown-count v))
                   "." (number->string (buffers:version (view-record-buffer v)))))

  (define (text-mark at) (string-append "t" (number->string at)))

  (define (token-mark at) (string-append "n" (number->string at)))

  (define (stand-in count)
    (haml (:div.view-spacer ([contenteditable "false"] [data-tuna-count count] [data-preserve-attr "style"] [aria-hidden "true"]))))

  ;; The page sizes the stand-ins, and the morph keeps what it wrote on
  ;; them; it writes nothing else of what is drawn here. What sizes the
  ;; view's text and where it keeps the cursor are custom properties in
  ;; the view's own lines and cells, so the stylesheet applies them and no
  ;; page code copies them. The scroller takes its first three children as
  ;; the stand-in above, the lines and the stand-in below, and the foot's
  ;; lines, where there is a foot, as the fourth. Its listener
  ;; cancels the facts it posts, so the page knows facts nothing posted.
  ;; The page edits the rows of a view whose input is not off natively,
  ;; and while an input method composes in them it marks the view's
  ;; element to be left out of every morph, which skips an element only
  ;; when the screen's has the mark too: the screen always has it, and
  ;; the morph keeps the page's choice.
  (define (view-html v doc ctx cs root-html foot foot-html routes-html first end)
    (let* ([id (view-record-id v)] [total (scrolled-rows v doc)] [c (context-client ctx)]
           [state (if c (drawn-input-state v c) 'off)]
           [native? (not (eq? state 'off))]
           [primary (car (view-record-cursors v))]
           [scrolled-carets (carets-of v ctx)]
           [point (or (context-point ctx) (and (pair? scrolled-carets) (vector-ref (car scrolled-carets) 2))
                      (let ([s (context-point-row ctx)]) (and s (item-id ctx s))))]
           [carets (if foot (append scrolled-carets (carets-of v foot)) scrolled-carets)]
           [point-in-foot? (and foot (cursor-in-foot? v))]
           [keep (keep-prop v cs point)]
           [scale (and (not (fx= (text-scale) 0)) (number-text (inexact (expt (text-scale-step) (text-scale)))))]
           [gutter (context-gutter ctx)]
           [prop (lambda (value) (web:attribute-json value))]
           [question (client-view-question cs)])
      ;; A browser gives one element of a page its caret, so of the two
      ;; parts the one that holds point is edited. The root has no element
      ;; of its own, so the lines' element carries its state.
      (define face (text-face-name))
      (define width (wrapped-text-width))
      (define (lines-html slot ctx native? html)
        (haml
          (:div.view-lines ([slot slot]
                            [data-face face] [data-text-width width] [style (text-width-style width)]
                            [data-line-faces (unwrapped-line-faces? ctx)]
                            [contenteditable (and native? "true")] [spellcheck (and native? "false")]
                            [autocorrect (and native? (eq? state 'keys) "off")] [autocapitalize (and native? (eq? state 'keys) "off")]
                            [data-input (and native? (symbol->string state))]
                            [data-click (let ([root (context-root ctx)]) (and root (node-click ctx root)))])
            html)))
      (haml
        (:tuna-scroller.view ([id "view-" id]
                              [data-view id]
                              [data-version (buffers:version (view-record-buffer v))]
                              [data-showing (view-record-shown-count v)]
                              [data-tuna-at (view-mark-text v)]
                              [data-text-scale (and scale #t)]
                              [data-ignore-morph (and native? #t)]
                              [data-preserve-attr (and native? "data-ignore-morph")]
                              [class (and (not (wrap-lines)) "nowrap")]
                              [style (format "tab-size: ~a; --views-margin-block: ~a~a~a~a" (tab-width) (scroll-margin)
                                             (if (wrap-lines)
                                                 ""
                                                 (string-append "; --views-margin-inline: " (number->string (sideways-margin))
                                                                (if (> (covered-columns) 0)
                                                                    (string-append "; --views-covered-size: " (ch-text (covered-columns)))
                                                                    "")))
                                             (if (and gutter (> (columns-size gutter) 0)) (gutter-style gutter) "")
                                             (if scale (string-append "; --tuna-text-scale: " scale) ""))]
                              ["showing" (view-record-shown-count v)]
                              ["edits" (prop (edits-prop v cs))]
                              ["place" (prop (place-prop v doc c cs point))]
                              ["keep" (and keep (prop keep))]
                              ["carets" (and (pair? carets) (prop (list->vector carets)))]
                              ["regions" (let ([marks (joined-marks (region-marks ctx) (and foot (region-marks foot)))]) (and marks (prop marks)))]
                              ["foot" (and foot (prop (list (cons "rows" (fx- (view-total v doc) total)) (cons "from" (foot-position v)) (cons "point" point-in-foot?))))]
                              ["pin" (let ([pin (pin-prop v ctx cs)]) (and pin (prop pin)))]
                              ["selection" (and native? (prop (vector (or (mark-of primary) (point-of primary)) (point-of primary))))]
                              ["moved" (let ([moved (and native? (moved-prop v c cs))]) (and moved (prop moved)))]
                              ["preview" (let ([preview (and native? (preview-prop v c))]) (and preview (prop preview)))]
                              ["asks" (client-view-asks cs)]
                              ["question" (and question (prop (question-prop question)))]
                              ["reach" (number->string (inexact (drawn-screens)))]
                              ["data-on:tuna-facts__prevent" "@tunaReport({type: 'view', id: " id ", ...evt.detail})"])
          (stand-in first)
          (lines-html #f ctx (and native? (not point-in-foot?)) root-html)
          (stand-in (fxmax 0 (fx- total end)))
          (when foot (lines-html "foot" foot (and native? point-in-foot?) foot-html))
          (floats-html v c (edge start) "float-start")
          (floats-html v c (edge end) "float-end")
          routes-html))))

  (define (floats-html v client at slot)
    (let ([drawn (filter values
                   (map (lambda (e)
                          (and (eq? (cdr e) at)
                               (guard (c [(not (cancelled? c)) (report c) #f])
                                 (let ([html ((car e) v client)])
                                   (unless (or (not html) (html? html))
                                     (assertion-violation 'views:floats "a procedure returned neither HTML nor #f" html))
                                   html))))
                        (tables:entries floats)))])
      (if (null? drawn)
          '()
          (haml (:div.view-floats ([slot slot] [contenteditable "false"]) drawn)))))

  ;; The page may not have applied the edits after the newest version it
  ;; named. An idle page names none, so how many are told is bounded.
  (define most-moved 64)

  (define (note-seen! c seen)
    (let* ([sm (and (string? seen) (read-marks (vector seen)))] [v (and sm (find-view (spot-marks-view sm)))])
      (when (and v (fx= (spot-marks-showing sm) (view-record-shown-count v)))
        (let* ([cs (view-client v c)] [was (client-view-seen cs)])
          (unless (and was (fx= (car was) (spot-marks-showing sm)) (fx>= (cdr was) (spot-marks-version sm)))
            (client-view-seen-set! cs (cons (spot-marks-showing sm) (spot-marks-version sm))))))))

  (define (moved-prop v c cs)
    (note-seen! c (web:input-field c "seen"))
    (let* ([b (bound-buffer v)] [seen (client-view-seen cs)]
           [version (and b seen (fx= (car seen) (view-record-shown-count v)) (fx< (cdr seen) (buffers:version b)) (cdr seen))]
           [edits (and version (buffers:edits-since b version))])
      (cond
        [(not version) #f]
        [(not edits) 'null]
        [else
         (list->vector
           (map (lambda (e)
                  (let ([r (receipt-of-edit v b c e)])
                    (vector (buffers:edit-version e) (buffers:edit-start e) (buffers:piece-length (buffers:edit-removed e))
                            (buffers:piece-length (buffers:edit-inserted e)) (if r (receipt-number r) 'null) (if r (receipt-text r) 'null))))
                (list-tail edits (fxmax 0 (fx- (length edits) most-moved)))))])))

  ;; A character key that runs other than what an unnamed character
  ;; runs is drawn with no kind, as is a key bound with Shift, or the
  ;; page would take it for the key without them. Nothing is drawn while
  ;; a key's meaning waits on what came before it, or for a secret
  ;; buffer, whose typing no page shows. The keys are drawn with
  ;; previews off too: what the page shows is a display setting, and
  ;; must not change what it measures and tells.
  (define (preview-prop v c)
    (let ([b (bound-buffer v)])
      (and b (null? (cdr (view-record-cursors v))) (not (keys:pending c)) (not (keys:reading c)) (not (keys:prefix-description c))
           (with-view-bound v b
             (lambda ()
               (and (not (keys:secret?))
                    (list (cons "keys" (append (preview-keys v (remp mouse-key? (keys:one-key-bindings c))) (press-keys v c)))
                          (cons "cursor" (preview-cursor-prop v (car (view-record-cursors v))))
                          (cons "data" (drawn-entries 'views:preview-data (lambda () (preview-data v))))
                          (cons "show" (show-previews?)))))))))

  (define (preview-keys v bindings)
    (let ([typing (cadr (or (assoc "<printing-char>" bindings) '(#f #f)))])
      (fold-right
        (lambda (binding acc)
          (let* ([key (car binding)] [command (cadr binding)]
                 [kind (drawn-preview-kind v key command (cadddr binding))]
                 [name (and (or kind (and (fx= (string-length key) 1) (not (eq? command typing))) (shifted-key? key))
                            (caddr binding))])
            (if name (cons (cons name (or kind 'null)) acc) acc)))
        '() bindings)))

  ;; What the keys at the cursor run for these is no press's: a press runs
  ;; what is bound where it lands.
  (define press-key-names '("<down-mouse-1>" "S-<down-mouse-1>"))

  (define (mouse-key? binding) (member (car binding) press-key-names))

  ;; A keymap that claims a place in a view's text draws its mark there,
  ;; or a click mark, as views:keymap-mark gives: so where the page sees
  ;; neither, a press runs what it runs at a place in the view that no
  ;; keymap claims. Shift goes with the press unless a binding takes it.
  (define (press-keys v c)
    (let* ([keymaps (keys:active-keymaps c (make-posn-record (view-record-id v) #f #f '() #f #f #f))]
           [press (keys:lookup-in keymaps (car press-key-names))]
           [shifted (keys:lookup-in keymaps (cadr press-key-names))])
      (define (entry key command)
        (cons key (or (drawn-preview-kind v key command #f) 'null)))
      (append (if press (list (entry (car press-key-names) press)) '())
              (if (and shifted (not (eq? shifted press))) (list (entry (cadr press-key-names) shifted)) '()))))

  (define (shifted-key? key)
    (let loop ([i 0])
      (and (fx< (fx+ i 1) (string-length key)) (char=? (string-ref key (fx+ i 1)) #\-)
           (or (char=? (string-ref key i) #\S) (loop (fx+ i 2))))))

  (define (preview-cursor-prop v cur)
    (append (list (cons "point" (point-of cur)) (cons "side" (cursor-record-side cur)) (cons "mark" (or (mark-of cur) 'null)))
            (drawn-entries 'views:preview-cursor (lambda () (preview-cursor v cur)))))

  ;; An advice's mistake is reported and the screen still drawn, so
  ;; what it tells the page is checked to be names with values the page
  ;; can be sent.
  (define (drawn-entries who thunk)
    (let ([entries (guard (e [(not (cancelled? e)) (report e) '()]) (thunk))])
      (if (and (list? entries) (for-all (lambda (e) (and (pair? e) (string? (car e)))) entries)
               (guard (e [(assertion-violation? e) #f]) (web:attribute-json entries) #t))
          entries
          (begin
            (report (condition (make-who-condition who) (make-message-condition "not a list of names and values the page can be sent")
                               (make-irritants-condition (list entries))))
            '()))))

  (define (preview-kind-name? v)
    (and (string? v) (fx<= 1 (string-length v) 64)
         (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\0 c #\9) (char=? c #\-))) (string->list v))))

  ;; Every key bound is looked at in each draw and few have a kind, so
  ;; only of the commands in the table are the plugins' advices asked.
  (define (listed-preview-kind command replaced)
    (tables:ref previews command (and replaced (tables:ref previews replaced #f))))

  (define (drawn-preview-kind v key command replaced)
    (let ([kind (and (listed-preview-kind command replaced)
                     (guard (e [(not (cancelled? e)) (report e) #f]) (preview-kind v key command replaced)))])
      (if (or (not kind) (preview-kind-name? kind))
          kind
          (begin
            (report (condition (make-who-condition 'views:preview-kind) (make-message-condition "not #f or a kind's name")
                               (make-irritants-condition (list kind))))
            #f))))

  (define (drawn-input-state v c)
    (let ([state (guard (e [(not (cancelled? e)) (report e) 'off]) (input-state v c))])
      (if (memq state '(off keys text))
          state
          (begin
            (report (condition (make-who-condition 'views:input-state) (make-message-condition "not off, keys or text")
                               (make-irritants-condition (list state))))
            'off))))

  ;; Once the text has changed since a page read what it showed, the
  ;; page is told where the first of that text is, by the page's own
  ;; name for the reading, so it can lay the text where it stood: the
  ;; rows it held by their numbers may be other text since. A position
  ;; the page is not drawn has no place for it to lay. Nor has a reading
  ;; all of whose text one edit took: both its ends stand where that
  ;; edit began, which a rewrite of the whole text makes the text's
  ;; start.
  (define (pin-prop v ctx cs)
    (let* ([f (client-view-facts cs)] [pin (and f (facts-pin f))])
      (and pin (fx< (pin-version pin) (buffers:version (view-record-buffer v)))
           (not (and (buffers:anchor-deleted? (pin-first pin)) (buffers:anchor-deleted? (pin-end pin))
                     (fx= (spot-position (pin-first pin)) (spot-position (pin-end pin)))))
           (let ([p (spot-position (pin-first pin))])
             (and (fx<= (context-ws ctx) p) (fx< p (context-we ctx))
                  (list (cons "n" (pin-number pin)) (cons "to" (vector p 1))))))))

  ;; The cursors the page paints a caret for: each one in the rows drawn
  ;; that is not drawn on a node, as its position, its side and whether
  ;; it is the primary. A caret in the text would be an element between
  ;; two characters, which changes how browsers shape and break the text
  ;; around it.
  (define (carets-of v ctx)
    (let ([drawn (context-cursors ctx)] [outlined (context-outlined ctx)])
      (let loop ([cs (view-record-cursors v)] [primary? #t])
        (if (null? cs)
            '()
            (let ([p (point-of (car cs))])
              (if (and (assv p drawn) (not (memv p outlined)) (not (left-out? ctx p)))
                  (cons (vector p (cursor-record-side (car cs)) primary?) (loop (cdr cs) #f))
                  (loop (cdr cs) #f)))))))

  ;; Whether P is in a row drawn but in none of its text: the row is a
  ;; line cut across, and the pieces drawn of it start after P or end
  ;; before it. The page holds a stand-in there, and no place for P.
  (define (left-out? ctx p)
    (let ([pieces (context-pieces ctx)])
      (and pieces
           (let-values ([(n s e) (row-at (context-view ctx) (context-doc ctx) p)])
             (let ([drawn (filter segment-mark? (hashtable-ref pieces s '()))])
               (and (pair? drawn)
                    (not (fx<= (segment-mark-at (car drawn)) p (segment-mark-to (car (last-pair drawn)))))))))))

  (define (empty-view-html v)
    (haml (:div.view ([data-view (view-record-id v)]))))

  (define failed (string->uninterned-symbol "failed"))

  (define (undefined-html ctx node inline?)
    (let ([content (if (document:atom? node) '() (children-html ctx node inline? #f))])
      (if inline?
          (haml (:span.undefined-kind content))
          (haml (:div.undefined-kind content)))))

  ;; A node's end is a search of the document's tree, and a drawn node's
  ;; is wanted by its mark, its content and the cursors after it.
  (define (node-end ctx node)
    (if (document:atom? node)
        (fx+ (document:node-start node) 1)
        (let ([ends (context-ends ctx)] [start (document:node-start node)])
          (or (hashtable-ref ends start #f)
              (let ([end (document:node-end node)])
                (hashtable-set! ends start end)
                end)))))

  ;; Each drawn node's element carries its range, so a click on it, or
  ;; past it in a line, names a position; a datum's nodes are not the
  ;; buffer's, so they carry none. A node standing alone carries an id
  ;; from an anchor at its start, as an item does: the morph matches
  ;; elements without one by their place among their siblings, and would
  ;; give a container's markup another node's content as the run changes,
  ;; carrying the browser's scroll anchor with it.
  (define (draw-node ctx node inline?)
    (mark-node ctx node inline? (node-html ctx node inline?) #f))

  ;; A page lays a row's text out and finds the place in it nearest a
  ;; point, so it is told which text holds no place for a cursor: all a
  ;; node holds, or the node's own text and not its children's. An atom
  ;; holds nothing.
  (define (node-mark node start)
    (let* ([kind (and (not (document:atom? node)) (buffers:kind (document:node-kind node)))]
           [stops (if kind (buffers:kind-stops kind) 'all)])
      (%mark (token-mark start)
             (case stops
               [(none) "stops-none"]
               [(children) "stops-children"]
               [else #f]))))

  ;; A cursor right before a node standing alone is drawn on the node's
  ;; elements: as a mark before it, it would take a line of its own. Such
  ;; a node's element is written as a span's is, since the attributes of
  ;; a span that covers it come from views:span-properties, by names no
  ;; form knows.
  (define (mark-node ctx node inline? html cursor)
    (let ([start (document:node-start node)])
      (cond
        [(not (context-marks? ctx)) (if (element? html) (element-html html '() '() '()) html)]
        [(and inline? (element? html)) (element-html html '() (inline-marks ctx node start) '())]
        [inline? (haml (:span.node ([contenteditable (and (document:atom? node) "false")] [data-to (node-end ctx node)] [data-tuna-at (node-mark node start)]
                                    [data-region (atom-in-region? ctx node)]
                                    [data-click (node-click ctx node)])
                         html))]
        [else
         (let* ([end (node-end ctx node)] [whole? (whole-node? node)]
                [covering (if (document:atom? node) (covering-spans ctx start end) '())]
                [own (filter cdr
                       (list (cons "contenteditable" (and (document:atom? node) "false"))
                             (cons "id" (and (or (not (without-ids?)) (eq? cursor 'primary)) (item-id ctx start)))
                             (cons "data-to" (number->string end)) (cons "data-tuna-at" (node-mark node start))
                             (cons "data-tuna-row" (let ([row (and whole? (take-rows! ctx 1))]) (and row (number->string row))))
                             (cons "data-region" (atom-in-region? ctx node)) (cons "data-click" (node-click ctx node))))])
           (when cursor (context-outlined-set! ctx (cons start (context-outlined ctx))))
           (when (eq? cursor 'primary) (context-point-set! ctx (item-id ctx start)))
           (when whole? (note-point-row! ctx start (fx- end 1)))
           (let ([classes (append (if whole? '("whole") '())
                                  (case cursor [(primary) '("at-cursor" "primary")] [(other) '("at-cursor")] [else '()]))])
             (if (element? html)
                 (element-html html classes own covering)
                 (list (raw-html
                         (call-with-string-output-port
                           (lambda (p)
                             (put-element p "div" (cons "node" classes) own (covering-classes covering) (covering-attributes covering)))))
                       html
                       node-close))))])))

  (define node-close (raw-html "</div>"))

  (define (inline-marks ctx node start)
    (filter cdr
      (list (cons "contenteditable" (and (document:atom? node) "false"))
            (cons "data-to" (number->string (node-end ctx node))) (cons "data-tuna-at" (node-mark node start))
            (cons "data-region" (atom-in-region? ctx node)) (cons "data-click" (node-click ctx node)))))

  ;; The place a click on the node's own element names, as item-place
  ;; maps it, so the look and the click agree.
  (define (node-click ctx node)
    (let* ([kind (buffers:kind (document:node-kind node))] [keymap (and kind (buffers:kind-keymap kind))])
      (and keymap
           (let* ([start (document:node-start node)]
                  [state (click-state keymap
                           (make-posn-record (view-record-id (context-view ctx)) (if (document:atom? node) start (fx+ start 1))
                                             node '() #f #f #f))])
             (and state (symbol->string state))))))

  ;; An atom standing alone has no characters for spans to mark, so the
  ;; spans covering it mark its element, which its kind's elements are
  ;; styled under: each adds its classes, and of two attributes of one
  ;; name, the inner span's stands, as it would be drawn inside. A node
  ;; with content is not marked: the spans mark its characters, and a
  ;; face on both would apply twice.
  (define (covering-spans ctx start end)
    (list-sort (lambda (a b) (fx< (span-entry-rank a) (span-entry-rank b)))
               (filter (lambda (s)
                         (and (or (pair? (span-entry-classes s)) (pair? (span-entry-attributes s)))
                              (fx<= (span-entry-start s) start) (fx<= end (span-entry-end s))))
                       (spans-near ctx start end))))

  (define (covering-classes covering) (apply append (map span-entry-classes covering)))

  (define (covering-attributes covering)
    (fold-left (lambda (others s)
                 (append (remp (lambda (o) (assoc (car o) (span-entry-attributes s))) others)
                         (span-entry-attributes s)))
               '() covering))

  (define (no-element? html)
    (cond
      [(or (html? html) (element? html)) #f]
      [(pair? html) (for-all no-element? html)]
      [else #t]))

  ;; An atom has no characters to colour, so one the region holds whole
  ;; says so itself.
  (define (atom-in-region? ctx node)
    (and (document:atom? node) (region-holds? (context-regions ctx) (document:node-start node) (node-end ctx node))))

  (define (node-html ctx node inline?)
    (let* ([kind (buffers:kind (document:node-kind node))] [draw (and kind (buffers:kind-draw kind))])
      (cond
        [draw
         (let* ([row (context-row ctx)]
                [html (guard (c [(not (cancelled? c))
                                 (report-as (buffers:kind-owner kind) c)
                                 failed])
                        (let ([html (if (eq? (in-line?) inline?)
                                        (draw node (context-view ctx))
                                        (parameterize ([in-line? inline?])
                                          (draw node (context-view ctx))))])
                          (if (pair? html) (checked-markup html) html)))])
           ;; A draw that failed after drawing rows took their numbers,
           ;; which the rows drawn in its place take again.
           (cond
             [(eq? html failed) (context-row-set! ctx row) (undefined-html ctx node inline?)]
             [else html]))]
        [(eq? (document:node-kind node) 'document:raw-byte) (raw-byte-html node)]
        [kind (if (document:atom? node) '() (children-html ctx node inline? #f))]
        [else (undefined-html ctx node inline?)])))

  ;; The root has no marks, so an element its kind draws carries none.
  (define (root-html ctx)
    (let ([html (node-html ctx (context-root ctx) #f)])
      (if (element? html) (element-html html '() '() '()) html)))

  ;; Buffers defines this kind, but a draw procedure there would make
  ;; buffers, a model, import faces and so the web plugin.
  (define (raw-byte-html node)
    (haml (:span ([data-face (symbol->string faces:escape-glyph)]) (raw-byte-text node))))

  (define (raw-byte-text node)
    (let ([digits (number->string (document:node-attribute node 'byte) 8)])
      (string-append "\\" (make-string (fx- 3 (string-length digits)) #\0) digits)))

  (define (raw-byte? item)
    (and (document:node? item) (eq? (document:node-kind item) 'document:raw-byte)))

  ;; A run of raw bytes is one element, each byte four of its characters,
  ;; so a binary costs a few bytes of a screen for each of its own rather
  ;; than an element and its marks.
  (define (raw-bytes-html ctx bytes)
    (let ([text (apply string-append (map raw-byte-text bytes))] [face (symbol->string faces:escape-glyph)]
          [a (document:node-start (car bytes))])
      (if (context-marks? ctx)
          (haml (:span ([contenteditable "false"] [data-to (fx+ a (length bytes))] [data-tuna-at "t" a "x4"] [data-face face]) text))
          (haml (:span ([data-face face]) text)))))

  (define (control-char? c)
    (let ([n (char->integer c)])
      (or (and (fx< n 32) (not (fx= n 9)) (not (fx= n 10))) (fx= n 127))))

  ;; The page would show a control character as nothing, drop a NUL, and
  ;; break the line at a CR, which the event stream ends a line at. A run
  ;; of them is one element, each two of its characters, so a click names
  ;; the one it falls in.
  (define (control-html ctx at str)
    (let ([glyphs (list->string
                    (fold-right (lambda (c acc) (cons* #\^ (integer->char (fxlogxor (char->integer c) 64)) acc))
                                '() (string->list str)))]
          [face (symbol->string faces:escape-glyph)])
      (if (context-marks? ctx)
          (haml (:span ([contenteditable "false"] [data-to (fx+ at (string-length str))] [data-tuna-at "t" at "x2"] [data-face face]) glyphs))
          (haml (:span ([data-face face]) glyphs)))))

  (define (plain-text? str)
    (let loop ([i 0])
      (or (fx= i (string-length str))
          (and (not (control-char? (string-ref str i))) (loop (fx+ i 1))))))

  ;; A point in text is named by the mark of the element around it and a
  ;; count from that mark's start, and a mark that holds other marks has
  ;; no text of its own to count. So a stretch is an element of its own
  ;; where its element holds other marks as well, as WRAP? says, and
  ;; beside a run of escapes.
  (define (text-html ctx at str wrap?)
    (let ([n (string-length str)])
      (define (stretch from to wrap?)
        (let ([text (if (and (fx= from 0) (fx= to n)) str (substring str from to))])
          (if (and wrap? (context-marks? ctx))
              (haml (:span ([data-tuna-at "t" (fx+ at from)]) text))
              text)))
      (let loop ([i 0] [from 0] [acc '()])
        (cond
          [(fx= i n)
           (if (fx= from 0) (stretch 0 n wrap?) (reverse (if (fx< from n) (cons (stretch from n #t) acc) acc)))]
          [(control-char? (string-ref str i))
           (let ([j (let run ([j (fx+ i 1)]) (if (and (fx< j n) (control-char? (string-ref str j))) (run (fx+ j 1)) j))])
             (loop j j
                   (cons (control-html ctx (fx+ at i) (substring str i j))
                         (if (fx< from i) (cons (stretch from i #t) acc) acc))))]
          [else (loop (fx+ i 1) from acc)]))))

  ;; Items that are text running on from AT with nothing among it, which
  ;; the mark of the element around them names whole.
  (define (plain-items? items at)
    (let loop ([items items] [at at])
      (or (null? items)
          (let ([item (car items)])
            (and (text-piece? item) (fx= (text-piece-at item) at) (plain-text? (text-piece-string item))
                 (loop (cdr items) (fx+ at (string-length (text-piece-string item)))))))))

  (define-record-type text-piece (sealed #t) (fields at string))
  (define-record-type fold-mark (sealed #t) (fields at to))
  (define-record-type gap-mark (sealed #t) (fields at to))
  (define-record-type cut-mark (sealed #t) (fields at to count))
  (define-record-type line-gap (sealed #t) (fields at to line-start))
  (define-record-type segment-mark (sealed #t) (fields index at to))

  ;; A gap is never read, so a line's length costs nothing where it is
  ;; not drawn.
  (define (items-of ctx node s e)
    (let ([ns (document:node-start node)])
      (let loop ([gaps (context-gaps ctx)] [from s] [acc '()])
        (cond
          [(or (null? gaps) (fx>= (line-gap-at (car gaps)) e)) (append acc (drawn-items-of ctx node from e))]
          [(or (not (fx= (line-gap-line-start (car gaps)) ns)) (fx<= (line-gap-to (car gaps)) from))
           (loop (cdr gaps) from acc)]
          [else
           (let ([a (fxmax from (line-gap-at (car gaps)))] [z (fxmin e (line-gap-to (car gaps)))])
             (loop (cdr gaps) z (append acc (drawn-items-of ctx node from a) (list (make-gap-mark a z)))))]))))

  (define (drawn-items-of ctx node s e)
    (let* ([spans (context-folds ctx)] [n (vector-length spans)] [items '()])
      (define (fold-mark! i at)
        (when (eqv? (vector-ref (context-fold-marks ctx) i) at)
          (set! items (cons (make-fold-mark at (cdr (vector-ref spans i))) items))))
      (define (add-text! at str from)
        (let loop ([from from] [i (count-below spans (fx+ at from 1) cdr)])
          (let ([a (fx+ at from)] [z (fx+ at (string-length str))])
            (cond
              [(fx= a z)]
              [(or (fx= i n) (fx>= (car (vector-ref spans i)) z))
               (set! items (cons (make-text-piece a (if (fx= from 0) str (substring str from (string-length str)))) items))]
              [(fx< a (car (vector-ref spans i)))
               (set! items (cons (make-text-piece a (substring str from (fx- (car (vector-ref spans i)) at))) items))
               (loop (fx- (car (vector-ref spans i)) at) i)]
              [else
               (fold-mark! i a)
               (when (fx< (cdr (vector-ref spans i)) z)
                 (loop (fx- (cdr (vector-ref spans i)) at) (fx+ i 1)))]))))
      (document:for-each-child node s e
        (lambda (child at)
          (cond
            [(string? child) (add-text! at child 0)]
            [(fx= n 0) (set! items (cons child items))]
            [else
             (let* ([ns (document:node-start child)] [ne (node-end ctx child)]
                    [i (fx- (count-below spans (fx+ ns 1) car) 1)])
               (if (and (fx>= i 0) (fx<= ne (cdr (vector-ref spans i))))
                   (fold-mark! i ns)
                   (set! items (cons child items))))])))
      (reverse items)))

  ;; What is drawn of NODE's content: what the view's bounds hold of it
  ;; and, of a node that holds rows, what lies in the rows drawn.
  (define (drawn-content ctx node inline?)
    (let ([cs (fx+ (document:node-start node) 1)] [ce (fx- (node-end ctx node) 1)])
      (values (fxmax cs (context-lo ctx) (if inline? 0 (context-ws ctx)))
              (fxmin ce (context-hi ctx) (if inline? ce (context-we ctx)))
              ce)))

  (define (children-html ctx node inline? wrap)
    (let-values ([(s e ce) (drawn-content ctx node inline?)])
      (cond
        [(fx> s e) '()]
        [(and inline? (context-marks? ctx))
         (haml (:span ([data-tuna-at "t" s]) (line-content ctx (items-of ctx node s e) s e #f)))]
        [inline? (line-content ctx (items-of ctx node s e) s e #f)]
        [else (block-html ctx node s e ce wrap)])))

  ;; NODE's own content [S, E) is cut into rows run by run as the row
  ;; splitter cuts it, the same rule the row index counts by: a run is a
  ;; line, or the blocks of its children. A fold hides the newlines it
  ;; holds, so the runs it joins are one line, and a run it hides whole,
  ;; its mark elsewhere, is none. The empty run after a node's last
  ;; newline is no line, or each block would draw a blank line after its
  ;; text; at the buffer's end it is one, the empty last line, which
  ;; starts where the content ends and so is drawn only by a context that
  ;; ends past there.
  ;; LINE! gets each line: its items, its start and end, the document's
  ;; line it starts in, whether it is known to start that line, which
  ;; spares finding where the line does, and whether a newline ends it.
  ;; BLOCKS! gets the items of each run of blocks with its start and end:
  ;; a fold's mark and a node drawn whole are each a row, and any other
  ;; node holds rows of its own. REST! gets where the content ends in an
  ;; empty run that is no row.
  (define (for-each-frame-row ctx node s e ce line! blocks! rest!)
    (let ([doc (context-doc ctx)] [root? (and (context-root ctx) (fx= (document:node-start node) 0))])
      (define (own-newline-end? end)
        (let ([p (fx- end 1)])
          (and (eqv? (document:token doc p) #\newline)
               (fx= (document:node-start (document:enclosing doc p)) (document:node-start node)))))
      (define (folded? p)
        (let* ([spans (context-folds ctx)] [i (fx- (count-below spans (fx+ p 1) car) 1)])
          (and (fx>= i 0) (fx< p (cdr (vector-ref spans i))))))
      (define (fold-within? from to)
        (let* ([spans (context-folds ctx)] [i (count-below spans (fx+ from 1) cdr)])
          (and (fx< i (vector-length spans)) (fx< (car (vector-ref spans i)) to))))
      (define (empty-run at)
        (cond
          [(not (and root? (fx= at ce))) (rest! at)]
          [(fx< at (context-we ctx)) (line! '() at at (document:line doc at) #f #f)]))
      (define (inside-first-row? rs)
        (and (fx= rs (context-ws ctx)) (fx> (context-first-piece ctx) 0)))
      ;; A run is a line where it holds text of NODE's own, which the
      ;; part drawn of one that starts or ends outside S to E may not;
      ;; the row index, which holds NODE's runs whole, says, read where
      ;; the run's row starts.
      (define (line-cut-short? rs end)
        (and (or (and (fx= rs s) (fx> s (fx+ (document:node-start node) 1))) (and (fx= end e) (fx< e ce)))
             (let-values ([(kind a z) (row-index-block-at (index-of (context-view ctx) doc) doc
                                                           (if (inside-first-row? rs) (context-first-start ctx) rs))])
               (and (eq? kind 'line) (fx= (document:node-start (document:enclosing doc a)) (document:node-start node))))))
      (define (run rs end line? children newline? known rest off)
        (let*-values ([(re) (if newline? (fx- end 1) end)]
                      [(items rest off) (take-items rest off re)]
                      [(rest off) (drop-items rest off end)])
          (let ([line (and (or line? (line-cut-short? rs end)) (or known (document:line doc rs)))])
            (cond
              ;; The rows drawn start or end inside a row only at a piece
              ;; of a cut line, which is drawn though all of it is hidden.
              [(and (null? items) (folded? rs)
                    (not (inside-first-row? rs))
                    (not (and (fx= end (context-we ctx)) (fx< end ce) (not newline?))))]
              [line (line! items rs re line (and known #t) newline?)]
              [else (blocks! items rs re)])
            ;; A fold may hide a newline of the run, and the line after it
            ;; is then not the next.
            (values (and line newline? (null? children) (for-all text-piece? items) (not (fold-within? rs end)) (fx+ line 1))
                    rest off))))
      ;; Most frames hold one line of their own text, as a paragraph or a
      ;; list's item does, which their drawn items show without a lookup
      ;; in the document, and without the state the walk of many runs
      ;; keeps.
      (let ([items (items-of ctx node s e)])
        (if (one-text-line? items s e)
            (let ([newline? (ends-in-newline? items)])
              (run s e #t '() newline? #f items 0)
              (when newline? (empty-run e)))
            (let ([known #f] [rest items] [off 0] [last-end #f])
              (for-each-frame-run doc node s e
                (lambda (end) (and (folded? (fx- end 1)) (own-newline-end? end)))
                (lambda (rs end line? children more?)
                  (let-values ([(k r o) (run rs end line? children (or more? (own-newline-end? end)) known rest off)])
                    (set! known k)
                    (set! rest r)
                    (set! off o)
                    (set! last-end end))))
              (cond
                [(not last-end) (empty-run s)]
                [(and (fx= last-end e) (own-newline-end? last-end)) (empty-run e)]))))))

  ;; The view's rows from where the context starts to where it ends, in
  ;; order. ROW! gets each row's start, its end, and how many rows it is:
  ;; its pieces, where it is a cut line that wraps.
  (define (for-each-row ctx node row!)
    (let-values ([(s e ce) (drawn-content ctx node #f)])
      (unless (fx> s e)
        (for-each-frame-row ctx node s e ce
          (lambda (items rs re line at-start? newline?)
            (let* ([end (if newline? (fx+ re 1) re)] [cut (and (wrap-lines) (cut-line-of ctx rs end))])
              (row! rs end (if cut (shown-pieces cut) 1))))
          (lambda (items rs re)
            (for-each
              (lambda (item)
                (cond
                  [(fold-mark? item) (row! (fold-mark-at item) (fold-mark-to item) 1)]
                  [(whole-node? item) (row! (document:node-start item) (node-end ctx item) 1)]
                  [else (for-each-row ctx item row!)]))
              items))
          (lambda (at) (void))))))

  ;; A row is looked up in the index only where it may be of a cut line:
  ;; where it is longer than a piece, or the view or the rows drawn may
  ;; start or end inside it.
  (define (cut-line-of ctx rs end)
    (and (or (fx> (fx- end rs) segment-length)
             (fx<= rs (fxmax (context-lo ctx) (context-ws ctx)))
             (fx>= end (fxmin (context-hi ctx) (context-we ctx))))
         (cut-line-at (context-view ctx) (context-doc ctx) (context-lo ctx) rs end)))

  ;; The first row drawn may be a piece inside a cut line whose pieces are
  ;; rows, and the last one too. Which line and which pieces goes by the
  ;; rows' numbers: pieces that are empty start at one position, and one
  ;; that a fold joined more text to runs on past where the index ends
  ;; its line.
  (define (first-row? ctx)
    (and (not (in-whole?)) (context-marks? ctx) (fx= (context-row ctx) (context-first-row ctx))))

  (define (drawn-pieces ctx cut)
    (let ([first (cut-line-first cut)] [upto (cut-line-upto cut)] [n (context-row ctx)])
      (if (and (not (in-whole?)) (context-marks? ctx))
          (let ([from (if (first-row? ctx) (fx+ first (context-first-piece ctx)) first)])
            (values from (fxmin upto (fx+ from (fx- (context-end-row ctx) n)))))
          (values first upto))))

  ;; Rows are drawn in order from the first the page is drawn, so each
  ;; takes the number after the last one's: COUNT of them are taken, and
  ;; the first's number is returned. A row inside a node drawn whole, or
  ;; of a datum, is no row of the view's and takes none.
  (define (take-rows! ctx count)
    (and (not (in-whole?)) (context-marks? ctx)
         (let ([n (context-row ctx)])
           (context-row-set! ctx (fx+ n count))
           n)))

  ;; HTML's parser moves out, before the table, what is in a table, a
  ;; section or a row and is no part of one, as a fold's line, a cursor's
  ;; line, an anchor or a node of another kind may be, so it gets a row
  ;; and a cell of its own. Where NODE's element is none of the three, #f;
  ;; else a procedure of what is drawn in it and that one's tag, #f for
  ;; what no kind drew as its own element.
  (define (table-fit node)
    (let* ([own (in-element)] [tag (and own (eq? (car own) node) (cdr own))])
      (cond
        [(not tag) #f]
        [(string=? tag "table")
         (lambda (html own) (if (member own '("caption" "col" "colgroup" "tbody" "tfoot" "thead" "tr")) html (haml (:tr (:td html)))))]
        [(member tag '("tbody" "tfoot" "thead")) (lambda (html own) (if (equal? own "tr") html (haml (:tr (:td html)))))]
        [(string=? tag "tr") (lambda (html own) (if (member own '("td" "th")) html (haml (:td html))))]
        [else #f])))

  (define (block-html ctx node s e ce wrap)
    (let ([acc '()] [fit (table-fit node)])
      (define (wrapped child html tag)
        (cond [wrap (wrap child html)] [fit (fit html tag)] [else html]))
      (for-each-frame-row ctx node s e ce
        (lambda (items rs re line at-start? newline?)
          (set! acc (cons (wrapped rs (row-html ctx items rs re line newline?) #f) acc)))
        (lambda (items rs re)
          (set! acc (append (reverse (block-items ctx items rs re wrapped fit)) acc)))
        ;; A cursor or an anchor resting where no row is gets one to show
        ;; in, which is no row of the view's and has no number.
        (lambda (at)
          (when (and (fx= at ce) (or (pair? (cursors-in ctx at at)) (pair? (anchors-in ctx at at))))
            (let ([line (document:line (context-doc ctx) at)])
              (set! acc (cons (wrapped at (line-html ctx at at (line-content ctx '() at at (line-gutter-html ctx line at #f)) #f #f) #f)
                              acc))))))
      (reverse acc)))

  ;; A line is one row, but a cut line where lines wrap: that is one
  ;; element whose pieces flow in it, so it wraps as one paragraph, and
  ;; each piece is a row, the line's element carrying the number its
  ;; first piece has. Each piece but the last ends before the next
  ;; starts, so that what stands at an edge is drawn once, in the piece
  ;; after it.
  (define (row-html ctx items rs re line newline?)
    (let* ([v (context-view ctx)] [doc (context-doc ctx)]
           ;; A line the rows drawn end inside runs on to its own end.
           [cut (cut-line-of ctx (if (first-row? ctx) (context-first-start ctx) rs)
                             (cond [newline? (fx+ re 1)] [(fx= re (context-we ctx)) (context-hi ctx)] [else re]))]
           ;; A break after a block, as a table drawn in lines' place is,
           ;; would be a row more.
           [text? (or (exists fold-mark? items)
                      (and (exists text-piece? items) (not (all-unseen? ctx rs re)))
                      (and (in-element) (exists (lambda (item) (fills-line? doc item)) items)))])
      (define (whole)
        (let ([start (if (pair? items) (item-start (car items)) rs)] [row (take-rows! ctx 1)])
          (note-point-row! ctx start re)
          (line-html ctx start re
                     (line-content ctx items rs re (line-gutter-html ctx line rs #f)) text? row)))
      (cond
        [(not cut) (whole)]
        [(wrap-lines)
         (let*-values ([(s) (cut-line-start cut)] [(first) (cut-line-first cut)]
                       [(from upto) (drawn-pieces ctx cut)]
                       [(row) (take-rows! ctx (fx- upto from))])
           (note-point-row! ctx s re)
           (let loop ([i from] [run items] [at rs] [gutter (line-gutter-html ctx line rs (cons s from))] [pieces '()])
             (cond
               [(fx>= i upto) (line-html ctx s re (reverse pieces) text? (and row (fx- row (fx- from first))))]
               [(fx= (fx+ i 1) upto)
                (loop upto '() re #f (cons (piece-html ctx s i (fx- i first) at re (line-content ctx run at re gutter)) pieces))]
               [else
                (let ([edge (fxmax at (fxmin re (cut-edge v doc cut (fx+ i 1))))])
                  (let-values ([(before after) (split-run run edge)])
                    (loop (fx+ i 1) after edge #f
                          (cons (piece-html ctx s i (fx- i first) at edge
                                            (if (fx= edge at) (if gutter (list gutter) '()) (line-content ctx before at (fx- edge 1) gutter)))
                                pieces))))])))]
        ;; Pieces are cut before the text is read, by the text's lines, so
        ;; a line the run finds by a node's newlines may have none: it is
        ;; drawn whole.
        [(and (context-pieces ctx) (hashtable-ref (context-pieces ctx) rs #f))
         => (lambda (pieces)
              (let ([row (take-rows! ctx 1)])
                (note-point-row! ctx rs re)
                (line-html ctx rs re
                           (sideways-content ctx items re cut pieces (line-gutter-html ctx line rs #f)) text? row)))]
        [else (whole)])))

  ;; A line whose text is all hidden is drawn as an empty one, or it would
  ;; have no height and every line below it would move as it showed again.
  (define (all-unseen? ctx rs re)
    (and (fx< rs re) (holds-markup? (view-record-buffer (context-view ctx))) (hide-markup?)
         (let loop ([at rs] [spans (spans-near ctx rs re)])
           (cond
             [(fx>= at re) #t]
             [(find-first (lambda (s) (and (equal? (span-entry-replace s) "") (fx<= (span-entry-start s) at) (fx> (span-entry-end s) at))) spans)
              => (lambda (s) (loop (span-entry-end s) spans))]
             [else #f]))))

  ;; An element of a kind's own may be a block, as a picture is in many
  ;; pages, and a break after a block is a row of its own.
  (define (fills-line? doc item)
    (or (not (document:node? item))
        (let ([end (document:node-end item)])
          (let loop ([p (document:node-start item)])
            (and (fx< p end)
                 (let ([t (document:token doc p)])
                   (or (char? t) (and (document:node? t) (document:atom? t)) (loop (fx+ p 1)))))))))

  ;; ITEMS, drawn from S to E, hold text only, all of it, with no newline
  ;; but at E, and so are one row as the row splitter cuts them: a node
  ;; among them is no text, and a fold hides text that may hold newlines.
  (define (one-text-line? items s e)
    (let loop ([items items] [at s])
      (and (pair? items)
           (text-piece? (car items))
           (fx= (text-piece-at (car items)) at)
           (let* ([str (text-piece-string (car items))] [n (string-length str)] [end (fx+ at n)] [last? (fx= end e)])
             (and (let scan ([i 0]) (or (fx>= i (if last? (fx- n 1) n)) (and (not (char=? (string-ref str i) #\newline)) (scan (fx+ i 1)))))
                  (if last? (null? (cdr items)) (loop (cdr items) end)))))))

  (define (ends-in-newline? items)
    (let* ([str (text-piece-string (car (last-pair items)))] [n (string-length str)])
      (and (fx> n 0) (char=? (string-ref str (fx- n 1)) #\newline))))

  ;; The items of RUN before AT, and those from AT on, RUN's first item a
  ;; text piece whose first OFF characters are taken already: a text piece
  ;; is copied only as far as it is taken, so a frame's lines taken one by
  ;; one from its drawn text copy it once.
  (define (take-items run off at)
    (let loop ([run run] [off off] [acc '()])
      (if (null? run)
          (values (reverse acc) '() 0)
          (let ([item (car run)])
            (if (text-piece? item)
                (let* ([a (text-piece-at item)] [str (text-piece-string item)] [n (string-length str)])
                  (cond
                    [(fx>= (fx+ a off) at) (values (reverse acc) run off)]
                    [(fx<= (fx+ a n) at)
                     (loop (cdr run) 0 (cons (if (fx= off 0) item (make-text-piece (fx+ a off) (substring str off n))) acc))]
                    [else
                     (let ([k (fx- at a)])
                       (values (reverse (cons (make-text-piece (fx+ a off) (substring str off k)) acc)) run k))]))
                (if (fx>= (item-start item) at)
                    (values (reverse acc) run 0)
                    (loop (cdr run) 0 (cons item acc))))))))

  ;; What take-items leaves of RUN from AT on, without copying what it
  ;; passes: a line's newline is taken from the text but never drawn.
  (define (drop-items run off at)
    (let loop ([run run] [off off])
      (if (null? run)
          (values '() 0)
          (let ([item (car run)])
            (if (text-piece? item)
                (let ([a (text-piece-at item)] [n (string-length (text-piece-string item))])
                  (cond
                    [(fx>= (fx+ a off) at) (values run off)]
                    [(fx<= (fx+ a n) at) (loop (cdr run) 0)]
                    [else (values run (fx- at a))]))
                (if (fx>= (item-start item) at)
                    (values run 0)
                    (loop (cdr run) 0)))))))

  (define (split-run run at)
    (let loop ([run run] [acc '()])
      (cond
        [(or (null? run) (fx>= (item-start (car run)) at)) (values (reverse acc) run)]
        [(and (text-piece? (car run))
              (fx> (fx+ (text-piece-at (car run)) (string-length (text-piece-string (car run)))) at))
         (let* ([t (car run)] [str (text-piece-string t)] [k (fx- at (text-piece-at t))])
           (values (reverse (cons (make-text-piece (text-piece-at t) (substring str 0 k)) acc))
                   (cons (make-text-piece at (substring str k (string-length str))) (cdr run))))]
        [else (loop (cdr run) (cons (car run) acc))])))

  (define (item-start item)
    (cond
      [(text-piece? item) (text-piece-at item)]
      [(fold-mark? item) (fold-mark-at item)]
      [(gap-mark? item) (gap-mark-at item)]
      [else (document:node-start item)]))

  ;; A piece's id is its line's and its index, so an edit inside the line
  ;; before it, which moves its text, keeps the element.
  (define (piece-id ctx s i) (in-line-id ctx s (number->string i)))

  (define (in-line-id ctx s name)
    (let ([id (row-id ctx s)]) (and id (string-append id "-" name))))

  (define (piece-html ctx s i number a z content)
    (if (context-marks? ctx)
        (haml (:span.piece ([id (piece-id ctx s i)] [data-tuna-piece number] [data-to z] [data-tuna-at "t" a]) content))
        (haml (:span.piece ([data-tuna-piece number] [data-to z]) content))))

  ;; With an id, a stand-in is never given to a piece by the page's
  ;; morph, which would take contenteditable off it: see marked-datum.
  (define (cut-stand-in id count)
    (haml (:span.view-spacer ([id id] [contenteditable "false"] [data-tuna-count count] [data-preserve-attr "style"] [aria-hidden "true"]))))

  ;; A cut line that does not wrap holds its own stand-ins, first and last,
  ;; around the pieces drawn. The cells go in the first piece drawn: placed
  ;; against the view, they take the line's top from any of its pieces.
  (define (sideways-content ctx run re cut pieces gutter)
    (let loop ([pieces pieces] [run run] [gutter gutter] [acc '()])
      (if (null? pieces)
          (reverse acc)
          (let ([piece (car pieces)])
            (if (cut-mark? piece)
                (let-values ([(before after) (split-run run (cut-mark-to piece))])
                  (loop (cdr pieces) after gutter
                        (cons (cut-stand-in (in-line-id ctx (cut-line-start cut) (if (null? acc) "before" "after")) (cut-mark-count piece)) acc)))
                (let* ([i (segment-mark-index piece)] [a (segment-mark-at piece)] [z (segment-mark-to piece)]
                       [next (cadr pieces)]
                       [end (if (and (cut-mark? next) (fx= (cut-mark-count next) 0)) re (fx- z 1))])
                  (let-values ([(before after) (split-run run z)])
                    (loop (cdr pieces) after #f
                          (cons (piece-html ctx (cut-line-start cut) (fx+ (cut-line-first cut) i) i a z
                                            (line-content ctx before a end gutter))
                                acc)))))))))

  (define (line-decoration ctx rs re)
    (let loop ([spans (context-line-spans ctx)] [covering '()])
      (cond
        [(and (pair? spans) (fx<= (line-span-start (car spans)) re))
         (loop (cdr spans) (if (fx> (line-span-end (car spans)) rs) (cons (car spans) covering) covering))]
        [(null? covering) (values #f #f #f '())]
        [else
         (let next ([spans (list-sort (lambda (a b) (fx< (line-span-rank a) (line-span-rank b))) (reverse covering))]
                    [face #f] [faces '()] [indent #f])
           (if (null? spans)
               (values face
                       (and face (fold-left (lambda (text f) (string-append f " " text)) (car faces) (cdr faces)))
                       indent
                       (filter values (map line-span-below (reverse covering))))
               (let ([f (line-span-face (car spans))])
                 (next (cdr spans) (or f face) (if f (cons f faces) faces) (or (line-span-wrap-indent (car spans)) indent)))))])))

  ;; HTML's parser ends a p, and what else holds only text, at a div.
  (define (line-html ctx rs re content text? row)
    (let-values ([(face faces indent below) (line-decoration ctx rs re)])
      (let ([style (and indent (format "--views-wrap-indent: ~a" indent))]
            ;; The text is a box of its own then: a page finds the row past
            ;; one from the box its text is in, which would hold both.
            [content (if (null? below)
                         content
                         (haml (:span.line-text content) (:span.line-below (map (lambda (datum) (marked-datum ctx datum re re #f)) below))))])
        (cond
          [(in-element)
           (let ([marks? (context-marks? ctx)])
             (haml (:span.line ([id (and marks? (row-id ctx rs))] [data-tuna-row row] [data-tuna-at (and marks? (text-mark rs))]
                                [data-face face] [data-line-face faces] [data-wrap-indent indent] [style style])
                     content
                     (unless text? (:br)))))]
          [(context-marks? ctx)
           (haml (:div.line ([id (row-id ctx rs)] [data-tuna-row row] [data-tuna-at "t" rs]
                             [data-face face] [data-line-face faces] [data-wrap-indent indent] [style style])
                   content
                   (unless text? (:br))))]
          [else
           (haml (:div.line ([data-tuna-row row] [data-face face] [data-line-face faces] [data-wrap-indent indent] [style style])
                   content
                   (unless text? (:br))))]))))

  (define (anchor-html a)
    (haml (:span.view-anchor ([style "--views-anchor-name:--view-anchor-" (anchor-record-id a)]))))

  ;; A span's … stands for its outermost fold, so it takes that fold's
  ;; label. The table is made at an index's first …, so a view with no
  ;; fold pays nothing.
  (define fold-labels (make-weak-eq-hashtable))

  (define (labels-by-start v)
    (let ([t (make-eqv-hashtable)])
      (for-each (lambda (f)
                  (let* ([s (fold-from f)] [e (fold-to f)] [outer (hashtable-ref t s #f)])
                    (when (or (not outer) (fx> e (car outer)))
                      (hashtable-set! t s (cons e (%fold-label f))))))
                (live-folds v))
      t))

  (define (fold-label-at v p)
    (let* ([index (fold-index-of v)]
           [labels (or (eq-hashtable-ref fold-labels index #f)
                       (let ([t (labels-by-start v)]) (eq-hashtable-set! fold-labels index t) t))]
           [spans (fold-index-spans index)]
           [span (vector-ref spans (fx- (count-below spans (fx+ p 1) car) 1))]
           [entry (hashtable-ref labels (car span) #f)])
      (and entry (cdr entry))))

  ;; Looking up what a click runs costs more than the rest of a …, so a
  ;; draw does it once.
  (define fold-click-marks (make-weak-eq-hashtable))

  (define (fold-click-mark ctx)
    (or (eq-hashtable-ref fold-click-marks ctx #f)
        (let ([mark (%keymap-mark 'views:draw fold-keymap #f)])
          (eq-hashtable-set! fold-click-marks ctx mark)
          mark)))

  (define (fold-mark-html ctx f)
    (let* ([label (fold-label-at (context-view ctx) (fold-mark-at f))]
           [content (if label (list " " (haml (:span.view-fold-label label)) " … ") "…")])
      (if (context-marks? ctx)
          (haml (:span.fold ([contenteditable "false"] [data-to (fold-mark-to f)]
                             [data-tuna-at (%mark (token-mark (fold-mark-at f)) (fold-click-mark ctx))])
                  content))
          (haml (:span.fold content)))))

  ;; A fold that takes in lines drawn as something else hides them. A page
  ;; takes a datum that ends past the position after its start for a node
  ;; in its line's text, whose line must have places of its own beside it.
  (define (fold-html ctx f)
    (let ([block (find-first (lambda (k) (and (fx= (line-block-from k) (fold-mark-at f)) (fx= (line-block-to k) (fold-mark-to f))))
                             (view-record-line-blocks (context-view ctx)))])
      (if block
          (marked-datum ctx (line-block-datum block) (fold-mark-at f) (fold-mark-to f) (line-block-places? block))
          (fold-mark-html ctx f))))

  (define (block-items ctx run rs re wrapped fit)
    (let loop ([items run] [cursors (cursors-in ctx rs re)] [anchors (anchors-in ctx rs re)] [acc '()])
      (define (before q acc anchors)
        (if (and (pair? anchors) (fx<= (caar anchors) q))
            (before q (cons (if fit (fit (cdar anchors) #f) (cdar anchors)) acc) (cdr anchors))
            (values acc anchors)))
      (define (cursor-at p cursors cursor)
        (if (and (pair? cursors) (fx= (caar cursors) p))
            (cursor-at p (cdr cursors) (if (or (eq? cursor 'primary) (cdar cursors)) 'primary 'other))
            (values cursors cursor)))
      (define (past p marks)
        (if (and (pair? marks) (fx< (caar marks) p)) (past p (cdr marks)) marks))
      (if (null? items)
          (let-values ([(acc anchors) (before re acc anchors)]) (reverse acc))
          (let ([item (car items)])
            (if (fold-mark? item)
                (let-values ([(acc anchors) (before (fold-mark-at item) acc anchors)]
                             [(row) (take-rows! ctx 1)])
                  (loop (cdr items) cursors anchors
                        (cons (wrapped (fold-mark-at item)
                                       (line-html ctx (fold-mark-at item) (fold-mark-at item) (fold-html ctx item) #t row)
                                       #f)
                              acc)))
                (let*-values ([(start) (document:node-start item)]
                              [(acc anchors) (before start acc anchors)]
                              [(cursors cursor) (cursor-at start (past start cursors) #f)])
                  (let* ([html (if (and (not (in-whole?)) (whole-node? item))
                                   (parameterize ([in-whole? #t]) (node-html ctx item #f))
                                   (node-html ctx item #f))]
                         [on-item? (and cursor (not (no-element? html)))] [end (node-end ctx item)])
                    (loop (cdr items) (past end cursors) (past end anchors)
                          (cons (wrapped item (mark-node ctx item #f html (and on-item? cursor)) (and (element? html) (element-tag html))) acc)))))))))

  (define (cursors-in ctx lo hi)
    (filter (lambda (m) (fx<= lo (car m) hi)) (context-cursors ctx)))

  (define (anchors-in ctx lo hi)
    (filter (lambda (m) (fx<= lo (car m) hi)) (context-anchors ctx)))

  (define (spans-near ctx lo hi)
    (let* ([spans (context-spans ctx)] [n (vector-length spans)] [from (fx- lo (context-longest ctx))])
      (let search ([a 0] [z n])
        (if (fx< a z)
            (let ([m (fxquotient (fx+ a z) 2)])
              (if (fx< (span-entry-start (vector-ref spans m)) from) (search (fx+ m 1) z) (search a m)))
            (let collect ([i a] [acc '()])
              (if (or (fx= i n) (fx> (span-entry-start (vector-ref spans i)) hi))
                  (reverse acc)
                  (let ([s (vector-ref spans i)])
                    (collect (fx+ i 1) (if (fx>= (span-entry-end s) lo) (cons s acc) acc)))))))))

  (define (by-rank spans)
    (list-sort (lambda (a b)
                 (or (fx< (span-entry-rank a) (span-entry-rank b))
                     (and (fx= (span-entry-rank a) (span-entry-rank b)) (fx< (span-entry-start a) (span-entry-start b)))))
               spans))

  (define (datum-html ctx datum)
    (if (string? datum)
        datum
        (guard (c [(not (cancelled? c)) (report c) '()])
          (let* ([doc (document:from-datum datum)] [n (document:length doc)]
                 [sub (new-context (context-view ctx) (context-client ctx) doc 0 n 0 n 0 0 0 0 #f '() '() '#() '#() 0 '#() '#() #f #f #f
                                   (make-eqv-hashtable) #f '() 0 #f #f #f '() '())])
            (parameterize ([current-context sub])
              (let loop ([p 0] [acc '()])
                (if (fx>= p n)
                    (reverse acc)
                    (let ([t (document:token doc p)])
                      (if (document:node? t)
                          (loop (document:node-end t) (cons (draw-node sub t #t) acc))
                          (loop (fx+ p 1) acc))))))))))

  (define drawn-datum-position (make-thread-parameter #f))

  ;; Hidden text is drawn as an element with nothing in it, which tells
  ;; the page the positions left out. It is not closed to editing: the
  ;; page's morph gives such an element to other text when what is hidden
  ;; changes, and taking contenteditable off one costs Chromium far more
  ;; than the rest of the change. A datum's nodes are not the buffer's, so
  ;; what its kind does at a click is named by the element around it.
  (define (marked-datum ctx datum at to places?)
    (let ([html (parameterize ([drawn-datum-position at]) (datum-html ctx datum))])
      (if (context-marks? ctx)
          (let* ([seen? (not (equal? datum ""))] [kind (and (pair? datum) (symbol? (car datum)) (buffers:kind (car datum)))]
                 [keymap (and kind (buffers:kind-keymap kind))])
            (haml (:span.datum ([contenteditable (and seen? "false")] [data-to (if places? (fx+ at 1) to)]
                                [data-tuna-at (if keymap (string-append (token-mark at) " " (keymap-mark-text keymap #f)) (token-mark at))]
                                [data-region (and seen? (fx< at to) (region-holds? (context-regions ctx) at to))])
                    html)))
          html)))

  ;; A cursor or span datum inside an inline node is the node's own to
  ;; draw, so the line passes over it.
  ;; The gutter comes after any datum drawn before the line's text and
  ;; outside every span, so a span covering the line's start never
  ;; paints it.
  (define gutter-order 1)
  (define anchor-order 4)

  ;; The element around a line's content is marked with RS, so where the
  ;; content is text from RS alone, no other element needs a mark.
  (define (line-content ctx items rs re gutter)
    (define (with-gutter html) (if gutter (cons gutter html) html))
    (define plain? (or (not (context-marks? ctx)) (and (not gutter) (plain-items? items rs))))
    (let ([spans (spans-near ctx rs re)]
          [anchors (anchors-in ctx rs re)])
      (cond
        [(and (null? spans) (null? anchors))
         (let loop ([items items] [acc (with-gutter '())])
           (cond
             [(null? items) (reverse acc)]
             [(raw-byte? (car items))
              (let run ([rest (cdr items)] [bytes (list (car items))])
                (if (and (pair? rest) (raw-byte? (car rest))
                         (fx= (document:node-start (car rest)) (fx+ (document:node-start (car bytes)) 1)))
                    (run (cdr rest) (cons (car rest) bytes))
                    (loop rest (cons (raw-bytes-html ctx (reverse bytes)) acc))))]
             [else
              (let ([item (car items)])
                (loop (cdr items)
                      (cons (cond
                              [(document:node? item) (draw-node ctx item #t)]
                              [(text-piece? item) (text-html ctx (text-piece-at item) (text-piece-string item) (not plain?))]
                              [(gap-mark? item) '()]
                              [else (fold-html ctx item)])
                            acc)))]))]
        [(and (null? anchors) (for-all text-piece? items) (flat? spans))
         (with-gutter (flat-content ctx items spans (and plain? (or (not (context-marks? ctx)) (not (exists span-entry-marked spans))))))]
        [else
          (let ([insertions (list-sort
                               (lambda (a b) (or (fx< (insertion-at a) (insertion-at b))
                                                 (and (fx= (insertion-at a) (insertion-at b)) (fx< (insertion-order a) (insertion-order b)))))
                               (filter (lambda (i) (fx<= rs (insertion-at i) re))
                                       (append
                                         (fold-left
                                           (lambda (acc s)
                                             (define (datum d at to) (lambda () (marked-datum ctx d at to #f)))
                                             ;; A datum beside hidden text, as a hint there, is hidden with it.
                                             (define (folded? p)
                                               (let* ([folds (context-folds ctx)] [i (fx- (count-below folds (fx+ p 1) car) 1)])
                                                 (and (fx>= i 0) (fx< p (cdr (vector-ref folds i))))))
                                             (let* ([start (span-entry-start s)] [end (span-entry-end s)]
                                                    [acc (if (and (span-entry-before s) (not (folded? start)))
                                                             (cons (make-insertion start 0 (datum (span-entry-before s) start start) #f #t) acc)
                                                             acc)]
                                                    [acc (if (and (span-entry-replace s) (not (folded? start)))
                                                             (cons (make-insertion start 2 (datum (span-entry-replace s) start end) s #t) acc)
                                                             acc)])
                                               (if (and (span-entry-after s) (not (folded? (fxmax start (fx- end 1)))))
                                                   (cons (make-insertion end 3 (datum (span-entry-after s) end end) #f #t) acc)
                                                   acc)))
                                           (if gutter (list (make-insertion rs gutter-order (lambda () gutter) #f #t)) '())
                                           spans)
                                         (map (lambda (m) (make-insertion (car m) anchor-order (lambda () (cdr m)) #f #f)) anchors))))]
                [solid (filter (lambda (s) (fx< (span-entry-start s) (span-entry-end s))) spans)]
                [pieces '()])
            (define shown (by-rank (filter span-entry-open solid)))
            (define (add! stack from to html kind) (set! pieces (cons (make-content-piece stack from to html kind) pieces)))
            ;; A line can hold thousands of spans, as a search's matches in
            ;; a long line do, so the spans that can hold a place are kept
            ;; as the places go forward, rather than all searched each time.
            (define pending (list-sort (lambda (a b) (fx< (span-entry-start a) (span-entry-start b))) shown))
            (define active '())
            (define last-place -1)
            (define (candidates p)
              (if (fx< p last-place)
                  shown
                  (begin
                    (set! last-place p)
                    (let take ()
                      (when (and (pair? pending) (fx<= (span-entry-start (car pending)) p))
                        (set! active (cons (car pending) active))
                        (set! pending (cdr pending))
                        (take)))
                    (set! active (filter (lambda (s) (fx>= (span-entry-end s) p)) active))
                    (by-rank active))))
            (define (covering p q)
              (filter (lambda (s) (and (fx<= (span-entry-start s) p) (fx>= (span-entry-end s) q))) (candidates p)))
            (define (inside p)
              (filter (lambda (s) (fx< (span-entry-start s) p (span-entry-end s))) (candidates p)))
            (define replacing (filter span-entry-replace solid))
            (define (replacement p q)
              (find-first (lambda (s) (and (fx<= (span-entry-start s) p) (fx>= (span-entry-end s) q))) replacing))
            ;; An anchor stands where the text after it does, so it goes in
            ;; the element that text is in: beside one that a stylesheet
            ;; lays out, as a table's cell, it would be laid elsewhere.
            ;; AROUND gives the spans of the text drawn at UPTO; before
            ;; anything else a span starting there would be drawn empty
            ;; around the anchor, so AROUND is #f.
            (define (emit-insertions! upto around)
              (when (and (pair? insertions) (fx<= (insertion-at (car insertions)) upto))
                (let ([i (car insertions)])
                  (set! insertions (cdr insertions))
                  (let ([s (insertion-span i)] [at (insertion-at i)] [kind (if (insertion-marked? i) 'marked 'empty)])
                    (cond
                      [s (add! (covering (span-entry-start s) (span-entry-end s)) (span-entry-start s) (span-entry-end s) ((insertion-html i)) kind)]
                      [(fx= (insertion-order i) gutter-order) (add! '() at at ((insertion-html i)) kind)]
                      [(and around (fx= (insertion-order i) anchor-order) (fx= at upto)) (add! (around) at at ((insertion-html i)) kind)]
                      [else (add! (inside at) at at ((insertion-html i)) kind)]))
                  (emit-insertions! upto around))))
            (let ([cuts (list-sort fx< (append (map insertion-at insertions)
                                               (fold-left (lambda (acc s) (cons* (span-entry-start s) (span-entry-end s) acc))
                                                          '() solid)))])
              (for-each
                (lambda (item)
                  (cond
                    [(document:node? item)
                     (let ([ns (document:node-start item)] [ne (node-end ctx item)])
                       (emit-insertions! ns #f)
                       (set! insertions (remp (lambda (i) (fx< ns (insertion-at i) ne)) insertions))
                       ;; A node with characters draws the spans that cover it on them.
                       ;; Around it too, a face would apply twice, and the node would no
                       ;; longer be the item its line lays out.
                       (add! (if (or (document:atom? item) (fx= (document:node-end item) (fx+ ns 2))) (covering ns ne) '())
                             ns ne (draw-node ctx item #t) 'marked))]
                    [(text-piece? item)
                     (let* ([at (text-piece-at item)] [str (text-piece-string item)] [z (fx+ at (string-length str))])
                       (let loop ([a at] [cuts (filter (lambda (c) (fx< at c z)) cuts)])
                         (let* ([b (if (null? cuts) z (car cuts))] [r (replacement a b)])
                           (emit-insertions! a
                             (lambda () (if r (covering (span-entry-start r) (span-entry-end r)) (covering a b))))
                           (unless r
                             (let ([text (substring str (fx- a at) (fx- b at))])
                               (if (plain-text? text)
                                   (add! (covering a b) a b text 'text)
                                   (add! (covering a b) a b (text-html ctx a text #t) 'marked))))
                           (unless (null? cuts)
                             (loop b (let drop ([cs (cdr cuts)]) (if (and (pair? cs) (fx= (car cs) b)) (drop (cdr cs)) cs)))))))]
                    [else
                     (emit-insertions! (fold-mark-at item) #f)
                     (add! '() (fold-mark-at item) (fold-mark-to item) (fold-html ctx item) 'marked)]))
                items))
            (emit-insertions! re #f)
            (let ([pieces (reverse pieces)])
              (nest ctx pieces 0
                    (or (not (context-marks? ctx))
                        (let-values ([(plain? start) (plain-pieces pieces 0)])
                          (and plain? (or (not start) (fx= start rs))))))))])))

  ;; Text that is no buffer's is drawn as a line of its own, with no
  ;; cursors, anchors or marks, so its spans follow the rule a buffer's do.
  (define (text-spans-html v client text spans)
    (let* ([n (string-length text)] [style (span-styler)]
           [entries (let loop ([spans spans] [rank 0] [acc '()])
                      (if (null? spans)
                          acc
                          (let ([s (car spans)])
                            (loop (cdr spans) (fx+ rank 1)
                                  (cons (styled-entry (style (caddr s) '() #f) (car s) (cadr s) rank) acc)))))]
           [sorted (list->vector (list-sort (lambda (a b) (fx< (span-entry-start a) (span-entry-start b))) entries))]
           [ctx (new-context v client #f 0 n 0 n 0 0 0 0 #f '() '() '#() sorted (longest-span sorted) '#() '#() #f #f #f
                             (make-eqv-hashtable) #f '() 0 #f #f #f '() '())])
      (parameterize ([current-context ctx])
        (line-content ctx (list (make-text-piece 0 text)) 0 n #f))))

  ;; Highlighting's spans seldom overlap: a line whose spans are apart,
  ;; with no cursor or datum in it, draws each span as one element.
  (define (flat? spans)
    (let loop ([spans spans] [end -1])
      (or (null? spans)
          (let ([s (car spans)])
            (cond
              [(or (span-entry-before s) (span-entry-after s) (span-entry-replace s)) #f]
              [(or (not (span-entry-open s)) (fx= (span-entry-start s) (span-entry-end s))) (loop (cdr spans) end)]
              [(fx< (span-entry-start s) end) #f]
              [else (loop (cdr spans) (span-entry-end s))])))))

  ;; PLAIN? says the element around the items names their text whole.
  (define (flat-content ctx items spans plain?)
    (let ([spans (filter (lambda (s) (and (span-entry-open s) (fx< (span-entry-start s) (span-entry-end s)))) spans)])
      (define (spanned s from text)
        (if (or plain? (not (plain-text? text)))
            (list (span-entry-open s) (text-html ctx from text (not plain?)) (span-entry-close s))
            (list (marked-open s from) text (span-entry-close s))))
      (let next ([items items] [spans spans] [acc '()])
        (if (null? items)
            (reverse acc)
            (let* ([at (text-piece-at (car items))] [str (text-piece-string (car items))] [z (fx+ at (string-length str))])
              (let loop ([a at] [spans spans] [acc acc])
                (cond
                  [(or (null? spans) (fx>= (span-entry-start (car spans)) z))
                   (next (cdr items) spans (if (fx< a z) (cons (text-html ctx a (substring str (fx- a at) (fx- z at)) (not plain?)) acc) acc))]
                  [(fx<= (span-entry-end (car spans)) a) (loop a (cdr spans) acc)]
                  [else
                   (let* ([s (car spans)] [from (fxmax a (span-entry-start s))] [to (fxmin z (span-entry-end s))]
                          [acc (if (fx< a from) (cons (text-html ctx a (substring str (fx- a at) (fx- from at)) (not plain?)) acc) acc)]
                          [acc (cons (spanned s from (substring str (fx- from at) (fx- to at))) acc)])
                     (if (fx<= (span-entry-end s) z)
                         (loop to (cdr spans) acc)
                         (next (cdr items) spans acc)))])))))))

  (define span-close (raw-html "</span>"))

  ;; Whether PIECES hold nothing marked and their text runs on unbroken,
  ;; and where that text starts, #f when they hold none. Text in a span
  ;; past the first DEPTH around it that has a mark of its own is counted
  ;; from that mark, so there no element further out can name it.
  (define (plain-pieces pieces depth)
    (let loop ([pieces pieces] [start #f] [at #f])
      (if (null? pieces)
          (values #t start)
          (let ([p (car pieces)])
            (case (content-piece-kind p)
              [(empty) (loop (cdr pieces) start at)]
              [(text) (if (and (or (not at) (fx= at (content-piece-from p)))
                               (not (exists span-entry-marked (list-tail (content-piece-stack p) depth))))
                          (loop (cdr pieces) (or start (content-piece-from p)) (content-piece-to p))
                          (values #f #f))]
              [else (values #f #f)])))))

  ;; BARE? says the element around PIECES names their text whole, so
  ;; nothing inside is marked.
  (define (nest ctx pieces depth bare?)
    (let loop ([pieces pieces] [acc '()])
      (if (null? pieces)
          (reverse acc)
          (let ([stack (list-tail (content-piece-stack (car pieces)) depth)])
            (if (null? stack)
                (let ([p (car pieces)])
                  (loop (cdr pieces)
                        (cons (if (or bare? (not (eq? (content-piece-kind p) 'text)))
                                  (content-piece-html p)
                                  (haml (:span ([data-tuna-at "t" (content-piece-from p)]) (content-piece-html p))))
                              acc)))
                (let ([s (car stack)])
                  (let take ([rest pieces] [run '()])
                    (if (and (pair? rest)
                             (let ([t (list-tail (content-piece-stack (car rest)) depth)]) (and (pair? t) (eq? (car t) s))))
                        (take (cdr rest) (cons (car rest) run))
                        (let ([from (content-piece-from (car pieces))] [to (content-piece-to (car run))] [run (reverse run)])
                          (let-values ([(plain? start) (if bare? (values #t #f) (plain-pieces run (fx+ depth 1)))])
                            (loop rest (cons (list (if start (marked-open s start) (span-entry-open s))
                                                   (nest ctx run (fx+ depth 1) plain?)
                                                   (span-entry-close s))
                                             acc))))))))))))

  (define (shown-buffer who v)
    (or (bound-buffer v)
        (assertion-violation who "the view shows no buffer" v)))

  (define (move-point! v c p)
    (let ([b (view-record-buffer v)])
      (let-values ([(lo hi) (bounds-of v)])
        (set-cursor-spots! c (stop-within b lo hi (out-of-markup v b (point-of c) p)) (mark-of c))
        (reset-cursor-row! c))))

  (define (add-cursor-at! v p)
    (let ([b (view-record-buffer v)])
      (let-values ([(lo hi) (bounds-of v)])
        (let ([c (make-cursor-record v (point-spot b (stop-within b lo hi p)) #f)])
          (view-record-cursors-set! v (append (view-record-cursors v) (list c)))
          (mark-dirty!)
          c))))

  ;; One redraw however many folds leave and come.
  (define (replace-folds-in! v removed added)
    (let ([leaving (make-eq-hashtable)])
      (for-each (lambda (f) (eq-hashtable-set! leaving f #t)) removed)
      (for-each (lambda (f) (eq-hashtable-set! leaving f #t)) added)
      (let*-values ([(taken kept) (partition (lambda (f) (eq-hashtable-ref leaving f #f)) (view-record-folds v))]
                    [(changed) (append added taken)])
        (unless (null? changed)
          (change-folds! v changed (append added kept))
          (mark-dirty!)))))

  ;; Narrowing keeps text inserted at either edge inside, as Emacs's
  ;; restriction does.
  (define (narrow-view! v start end)
    (let ([b (view-record-buffer v)])
      (view-record-narrowing-set! v (cons (make-spot b start #f) (make-spot b end #t)))
      ;; Point taken to the narrowing's start is shown by laying the start
      ;; at the top, as a place outside the narrowing is.
      (let ([moved? (exists (lambda (c) (not (fx<= start (point-of c) end))) (view-record-cursors v))]
            [pl (view-record-place v)])
        (for-each
          (lambda (c)
            (let ([p (point-of c)])
              (unless (fx<= start p end) (move-point! v c p))))
          (view-record-cursors v))
        (when (or moved? (not (and (place-spot pl) (fx<= start (spot-position (place-spot pl)) end))))
          (place-view! v start 'start #f))
        (renumbered! v)
        (lead! v)
        (note-mover! v))
      (mark-dirty!)))

  (define (widen-view! v)
    (when (view-record-narrowing v)
      (view-record-narrowing-set! v #f)
      (renumbered! v))
    (mark-dirty!))

  ;; The two ends of hidden markup look the same, so a cursor stops at the
  ;; end it meets and its next step the same way goes past the other end to
  ;; the stop after that, as Emacs adjusts point beside invisible text.
  ;; Where the text ends with the markup there is no such stop, and the
  ;; cursor goes past the markup at once. Emacs then takes point to the end
  ;; where typed text would show; here it shows at both.
  (define (stop-beyond v b p step at-or-past far-of)
    (define (stop-from p)
      (let loop ([q (step p)])
        (cond
          [(not q) #f]
          [(passed-over v b q) => (lambda (r) (loop (at-or-past (far-of (car r) (cdr r)))))]
          [else q])))
    (define marked? (holds-markup? b))
    (define (far p)
      (let ([e (let-values ([(s e) (hidden-run v b p)]) (far-of s e))]) (and (not (fx= e p)) (at-or-past e))))
    (define (met q)
      (let ([z (far q)]) (if (and z (not (stop-from z))) z q)))
    (cond
      [(not marked?) (stop-from p)]
      [(far p) => (lambda (z) (let ([q (stop-from z)]) (if q (met q) z)))]
      [(stop-from p) => met]
      [else #f]))

  (define (stop-after v b p)
    (let-values ([(lo hi) (bounds-of v)])
      (define (within q) (and q (fx<= q hi) q))
      (stop-beyond v b p
        (lambda (q) (let loop ([q (buffers:next-stop b q)]) (if (and q (fx< q lo)) (loop (buffers:next-stop b q)) (within q))))
        (lambda (e) (within (let ([s (buffers:stop b e)]) (if (and s (fx>= s e)) s (buffers:next-stop b e)))))
        fxmax)))

  (define (stop-before v b p)
    (let-values ([(lo hi) (bounds-of v)])
      (define (within q) (and q (fx>= q lo) q))
      (stop-beyond v b p
        (lambda (q) (let loop ([q (buffers:previous-stop b q)]) (if (and q (fx> q hi)) (loop (buffers:previous-stop b q)) (within q))))
        (lambda (s) (within (let ([q (buffers:stop b s)]) (if (and q (fx<= q s)) q (buffers:previous-stop b s)))))
        fxmin)))

  (define (with-view-bound v b thunk)
    (parameterize ([current-view v])
      (if b
          (buffers:call-with-buffer b (lambda () (call-with-view-options v thunk)))
          (call-with-view-options v thunk))))

  ;; A page follows the caret it shows ahead of Tuna and posts no facts
  ;; for it, so until it tells them again it shows where the last landing
  ;; taken from it put the cursor.
  (define (by-landing? v doc)
    (let* ([c (leader-of v)] [f (client-facts v c)] [landed (and f (show-previews?) (cdr (client-view-landed (view-client v c))))]
           [row (lambda (spot) (row-of v doc (spot-position spot)))])
      (and landed (fx<= (abs (fx- (cursor-row v doc) (row landed))) (fxmax 1 (fx- (row (facts-bottom f)) (row (facts-top f))))))))

  ;; A command that took the cursor further from what its page shows
  ;; than that page shows lays it at the centre for every page, where a
  ;; least move would scroll through everything between. Of a page that
  ;; has told nothing, what it shows is the guess around the place.
  ;; Facts an edit took an edge of, and no step could find the row of,
  ;; no longer say what the page shows: judged by them, a list rewritten
  ;; whole with point put back would be laid at the centre.
  (define (place-far-cursor! v doc)
    (unless (view-record-far-checked? v)
      (view-record-far-checked?-set! v #t)
      (when (and (view-record-moved? v) (not (cursor-in-foot? v)) (not (facts-taken? (leading-facts v))))
        (let-values ([(lo hi)
                      (let ([f (leading-facts v)] [pl (view-record-place v)])
                        (if f
                            (let* ([top (row-of v doc (spot-position (facts-top f)))]
                                   [bottom (row-of v doc (spot-position (facts-bottom f)))]
                                   [span (fxmax 1 (fx- bottom top))])
                              (values (fx- top span) (fx+ bottom span)))
                            (let ([guess (first-guess v doc (place-row v doc pl) (place-kind pl))])
                              (values (car guess) (fx- (cdr guess) 1)))))])
          (unless (or (fx<= lo (cursor-row v doc) hi) (by-landing? v doc))
            (place-at! v (point-of (car (view-record-cursors v))) 'center #f))))))

  (define (draw-view v client)
    (let ([b (bound-buffer v)])
      (when (measuring) (set-box! (measuring) #t))
      (if (or (not b) (measuring))
          (empty-view-html v)
          (with-view-bound v b
            (lambda ()
              (open-folds-at-cursors! v)
              (unless (leader-of v) (view-record-leader-set! v client))
              (check-row-index! b)
              (let ([doc (buffers:document b)])
                (sync-line-blocks! v b doc)
                (sync-foot! v b doc)
                (sync-rows! v doc)
                (place-far-cursor! v doc)
                (let* ([ctx (make-context v b doc client)] [foot (foot-context v b doc client)])
                  (when foot (join-gutters! ctx foot))
                  ;; A view drawn inside another's whole node numbers its
                  ;; own rows.
                  (parameterize ([current-context ctx] [in-line? #f] [in-whole? #f] [in-element #f] [drawing (cons v (drawing))])
                    (let ([cs (view-client v client)])
                      (client-view-drawn-batch-set! cs batches)
                      (client-view-gutter-size-set! cs (let ([g (context-gutter ctx)]) (if g (gutter-size g) 0)))
                      (when (and client (not (client-view-range-buffer cs)))
                        (client-view-range-buffer-set! cs b)
                        (ranges-changed! v b))
                      (view-html v doc ctx cs (root-html ctx)
                                 foot (and foot (parameterize ([current-context foot]) (root-html foot)))
                                 (routes-html v b doc client ctx cs)
                                 (context-first-row ctx) (context-end-row ctx)))))))))))

  ;; What a page last told of a view: the starts of the rows at its two
  ;; edges and of the first and last rows wholly in it, and its offset
  ;; across in cells. Where an edge falls between two rows, it names the
  ;; row that starts there with a share of 0. With no page, the place's
  ;; row and offset.
  (define-record-type view-edges
    (sealed #t)
    (fields start end first last across at-end?))

  (define (edges-in v c)
    (let ([f (client-facts v c)] [b (view-record-buffer v)] [pl (current-place v)])
      (with-view-bound v b
        (lambda ()
          (let ([doc (buffers:document b)])
            (if f
                (let* ([top (row-of v doc (spot-position (facts-top f)))]
                       [bottom (row-of v doc (spot-position (facts-bottom f)))]
                       [first (if (> (facts-top-share f) 0) (fx+ top 1) top)]
                       [last (fxmax first (if (>= (facts-bottom-share f) 1) bottom (fx- bottom 1)))])
                  (make-view-edges (row-position v doc top) (row-position v doc bottom)
                                   (row-position v doc first) (row-position v doc last) (exact (round (facts-x f)))
                                   (facts-at-end? f)))
                (make-view-edges (row-position v doc (place-row v doc pl)) #f #f #f
                                 (if (wrap-lines) 0 (exact (round (place-x pl))))
                                 #t)))))))

  ;; The leading page's last facts are where the view is; the shared
  ;; place is what the others are drawn.
  (define (leading-facts v) (client-facts v (leader-of v)))

  (define (client-facts v c)
    (let ([cs (and c (hashtable-ref (view-record-clients v) c #f))])
      (and cs (client-view-facts cs))))

  (define (facts-taken? f)
    (and f (or (buffers:anchor-deleted? (facts-top f)) (buffers:anchor-deleted? (facts-bottom f)))))

  ;; Only the page knows what of a view shows, every box around it
  ;; counted. ASKS lists a view with its ranges each; the ranges are
  ;; marked for the page, which is asked about every view at once. The
  ;; value has for each view a pair: ok and its ranges in order, each as
  ;; the edits made while the page answered have left it where it shows,
  ;; else #f; short and no ranges where the page had still not drawn the
  ;; view's rows after most-asks answers; or unsupported and none where
  ;; it cannot tell.
  ;; A view the page's screen leaves out shows none of its ranges, and a
  ;; view with no ranges needs no question.
  (define (watch-in who c asks)
    (let* ([results (list->vector (map (lambda (a) (if (null? (cdr a)) '(ok) #f)) asks))]
           [entries (list->vector
                      (map (lambda (a)
                             (cons* (car a) 'shown (list->vector (cdr a)) (buffers:version (bound-buffer (car a)))))
                           asks))])
      (let loop ([pending (filter (lambda (i) (not (vector-ref results i))) (iota (vector-length results)))] [made 1])
        (unless (null? pending)
          (let ([answers (ask-views who c (map (lambda (i) (vector-ref entries i)) pending))])
            (loop (fold-right
                    (lambda (i a again)
                      (case (car a)
                        [(ok) (vector-set! results i (cons 'ok (cdr a))) again]
                        [(absent) (vector-set! results i (cons 'ok (map (lambda (r) #f) (cdr (list-ref asks i))))) again]
                        [(unsupported) (vector-set! results i '(unsupported)) again]
                        [else
                         (if (fx< made most-asks)
                             (cons i again)
                             (begin (vector-set! results i '(short)) again))]))
                    '() pending answers)
                  (fx+ made 1)))))
      (vector->list results)))

  ;; Only the page knows where lines wrap, so it finds the row. ROW
  ;; counts lines from 0 at the top, or from -1 at the bottom, as
  ;; move-to-window-line counts them, and one inside the scroll margin is
  ;; taken to its edge, where the page's scroll padding ends; #f is the
  ;; middle line. Where the text ends before that line the page names the
  ;; text's last row, as move-to-window-line goes to it.
  (define (row-position-in who v b c row)
    (let ([margin (with-view-bound v b scroll-margin)])
      (cdr (ask-until-read who c v 'row
             (cond
               [(not row) (cons 'center 0)]
               [(fx< row 0) (cons 'end (fxmax 0 (fx- (fx- -1 row) margin)))]
               [else (cons 'start (fxmax 0 (fx- row margin)))])))))

  ;; Without a row, the middle line, then, repeated, the top and bottom
  ;; lines at the scroll margin, as Emacs's recenter-positions cycles.
  (define (move-to-row! who v b c row again?)
    (let ([row (or row
                   (let ([where (next-position again?)])
                     (set! last-alignment where)
                     (case where [(start) 0] [(end) -1] [else #f])))])
      (move-point! v (car (view-record-cursors v)) (row-position-in who v b c row))
      (primary-moved! v)))

  (define (body-size-in v c)
    (let* ([cs (hashtable-ref (view-record-clients v) c #f)]
           [f (and cs (client-view-facts cs))]
           [size (if (and f (facts-columns f)) (cons (facts-columns f) (facts-rows f)) (and cs (client-view-sized cs)))])
      (if (and size (fx> (car size) 0) (fx> (cdr size) 0))
          (values (car size) (cdr size))
          (values #f #f))))

  ;; View atoms: the first atom drawn in a batch that names a view draws
  ;; it; a later one names a copy, kept by its order among them, so each
  ;; draw of the same layout finds the same views. An atom is known by its
  ;; position and the buffer whose view draws it, or no buffer when drawn
  ;; through atom-view, since a node does not tell its document.
  (define claims (make-hashtable equal-hash equal?))
  (define copies (make-hashtable equal-hash equal?))

  (define (atom-view-of node host)
    (unless (and (document:atom? node) (eq? (document:node-kind node) 'views:view))
      (assertion-violation 'views:atom-view "not a view atom" node))
    (let* ([id (document:node-attribute node 'view)]
           [id (and (fixnum? id) (fx> id 0) id)]
           [name (let ([n (document:node-attribute node 'buffer "")]) (if (string? n) n ""))]
           [key (or id name)]
           [start (document:node-start node)]
           [claimed (hashtable-ref claims key '())]
           [k (let loop ([cs claimed] [k 0])
                (cond
                  [(null? cs) #f]
                  [(and (eq? (caar cs) host) (fx= (cdar cs) start)) k]
                  [else (loop (cdr cs) (fx+ k 1))]))]
           [k (or k (begin (hashtable-set! claims key (append claimed (list (cons host start)))) (length claimed)))])
      (define (new-view id) (make-new-view! id (buffers:find name) name))
      (let ([v (cond
                 [(fx> k 0)
                  (or (hashtable-ref copies (cons key k) #f)
                      (let ([v (new-view #f)] [original (and id (find-view id))])
                        (when original (copy-place! original v))
                        (hashtable-set! copies (cons key k) v)
                        v))]
                 [id (or (claim! (find-view id)) (new-view id))]
                 [else
                  (or (hashtable-ref copies (cons key 0) #f)
                      (let ([v (new-view #f)]) (hashtable-set! copies (cons key 0) v) v))])])
        ;; Only a view an atom names by number is found again after a
        ;; restart; saving the others would add one to saved data at each.
        (when (and id (fx= k 0)) (view-record-saved?-set! v #t))
        (when host (view-record-host-set! v host))
        v)))

  ;; The copy's height maps are its own, made by its first report: a view
  ;; with other folds has other items, and an edit updates each view's
  ;; maps, so a shared one twice.
  ;; A copy shows where the leading page showed the original, and each
  ;; page is drawn there what it asked of the original.
  (define (copy-place! from to)
    (let ([b (bound-buffer from)])
      (when (and b (eq? b (bound-buffer to)))
        (let ([fresh (lambda (s) (make-spot b (spot-position s) #f))] [f (leading-facts from)])
          (view-record-cursors-set! to
            (map (lambda (c)
                   (let ([copy (make-cursor-record to (point-spot b (point-of c)) (let ([m (mark-of c)]) (and m (make-spot b m #f))))])
                     (cursor-record-side-set! copy (cursor-record-side c))
                     (cursor-record-goal-set! copy (cursor-record-goal c))
                     (cursor-record-goal-x-set! copy (cursor-record-goal-x c))
                     copy))
                 (view-record-cursors from)))
          (place-all! to (map-place (if f (facts-place 'position f) (view-record-place from)) fresh))
          (for-each-client-view
            (lambda (c old)
              (let ([ask (client-view-ask old)])
                (when ask
                  (client-view-ask-set! (view-client to c)
                    (make-ask (fresh (ask-from ask)) (and (ask-to ask) (fresh (ask-to ask))) (ask-rows ask)
                              (map (lambda (e) (cons (fresh (car e)) (cdr e))) (ask-pieces ask)) (ask-other ask)
                              (let ([g (ask-grant ask)])
                                (make-grant (and (grant-first g) (fresh (grant-first g))) (and (grant-past g) (fresh (grant-past g)))
                                            (fresh (grant-at g)) (grant-above g) (grant-below g))))))))
            from)))))

  (define (copy-state-in! from to)
    (let* ([b (view-record-buffer from)] [fresh (lambda (s after?) (make-spot b (spot-position s) after?))])
      (call-with-cancellation-masked
        (lambda (restore)
          (view-record-narrowing-set! to (let ([r (view-record-narrowing from)]) (and r (cons (fresh (car r) #f) (fresh (cdr r) #t)))))
          (view-record-folds-set! to (map (lambda (f) (move-fold f b fresh)) (live-folds from)))
          (view-record-options-set! to (view-record-options from))
          (view-record-states-set! to
            (map (lambda (e) (cons (buffers:anchor b (buffers:anchor-position (car e))) (cdr e)))
                 (filter (lambda (e) (not (buffers:anchor-deleted? (car e)))) (view-record-states from))))
          (view-record-moved?-set! to (view-record-moved? from))
          (view-record-follow-number-set! to (view-record-follow-number from))))
      (forget-items! to)
      (copy-place! from to)
      (when (at-end? from) (keep-end! to))
      (mark-dirty!)))

  (define (span-keymap value)
    (let ([entry (and (list? value) (assq 'keymap value))])
      (and entry (tables:table? (cdr entry)) (cdr entry))))

  (define (node-at doc p)
    (let ([t (document:token doc p)])
      (if (and (document:node? t) (document:atom? t)) t (document:enclosing doc p))))

  (define (keymaps-at v b p beside)
    (let ([doc (buffers:document b)])
      (append
        (fold-left
          (lambda (acc l)
            (let* ([spans (append (buffers:spans-at l p)
                                  (filter (lambda (s) (and (fx<= (car s) p) (fx< p (cadr s))))
                                          (buffers:spans l p (fxmin (fx+ p 1) (document:length doc)))))]
                   [own (fold-left (lambda (ks s) (let ([k (span-keymap (caddr s))]) (if (and k (not (memq k ks))) (append ks (list k)) ks)))
                                   '() spans)]
                   [keymap (buffers:layer-keymap l)])
              (append own (if (and keymap (pair? spans)) (list keymap) '()) acc)))
          '() (buffers:layers b v))
        (let loop ([n (node-at doc p)] [beside beside] [acc '()])
          (if n
              (loop (document:enclosing doc (document:node-start n)) (fx- beside 1)
                    (let* ([kind (buffers:kind (document:node-kind n))] [keymap (and kind (buffers:kind-keymap kind))])
                      (if (and keymap (fx<= beside 0)) (cons keymap acc) acc)))
              (reverse acc))))))

  (define own-options
    (list (cons 'drawn-screens drawn-screens) (cons 'scroll-margin scroll-margin) (cons 'wrap-lines wrap-lines)
          (cons 'cursor-visible cursor-visible) (cons 'hand-scroll-moves-point hand-scroll-moves-point)))

  (define (position? p) (and (fixnum? p) (fx>= p 0)))

  (define (range? r) (and (pair? r) (position? (car r)) (position? (cdr r))))

  (define (fold-datum f)
    (if (or (%fold-label f) (%fold-maker f))
        (list (fold-from f) (fold-to f) (%fold-label f) (%fold-maker f))
        (cons (fold-from f) (fold-to f))))

  (define (datum-fold d)
    (if (range? d)
        (%make-fold #f (car d) (cdr d) #f #f)
        (let-values ([(start end label maker) (apply values d)])
          (%make-fold #f start end label maker))))

  (define (fold-datum? d)
    (or (range? d)
        (and (list? d) (fx= (length d) 4)
             (let-values ([(start end label maker) (apply values d)])
               (and (position? start) (position? end) (or (not label) (string? label)))))))

  (define (saved-place? p)
    (and (list? p) (or (fx= (length p) 4) (and (fx= (length p) 5) (eq? (list-ref p 4) 'end)))
         (position? (car p)) (flonum? (cadr p)) (real? (caddr p)) (>= (caddr p) 0)
         (list? (cadddr p)) (for-all (lambda (e) (and (pair? e) (position? (car e)) (flonum? (cdr e)))) (cadddr p))))

  (define (entry? e)
    (and (list? e) (fx= (length e) 7)
         (let-values ([(id name place cursors folds narrowing options) (apply values e)])
           (and (fixnum? id) (fx> id 0) (string? name) (saved-place? place)
                (pair? cursors) (list? cursors)
                (for-all (lambda (c) (and (pair? c) (position? (car c)) (or (not (cdr c)) (position? (cdr c))))) cursors)
                (list? folds) (for-all fold-datum? folds)
                (or (not narrowing) (range? narrowing))
                (list? options) (for-all (lambda (o) (and (pair? o) (assq (car o) own-options))) options)))))

  (define (saved-state? x)
    (or (null? x) (and (pair? x) (fixnum? (car x)) (list? (cdr x)) (for-all entry? (cdr x)))))

  (saved:define-saved state '() saved-state?)

  ;; A fraction finer than 1/10,000 moves no item under 10,000 px by a
  ;; pixel, and a flonum's every digit would only lengthen the saved file.
  ;; A place is saved as the position of the row at the top, the share of
  ;; it above the edge, the offset across in cells and each cut line's
  ;; piece at the left edge; a place at an edge is saved as its row at
  ;; the top; and where the view was kept at its end, that it was, as
  ;; the row at the top does not say that it follows what comes after.
  (define (place-datum pl ended?)
    (let ([round (lambda (x) (fl/ (flround (fl* (inexact x) 10000.0)) 10000.0))])
      (cons* (spot-position (place-spot pl)) (if (eq? (place-kind pl) 'position) (round (place-share pl)) 0.0) (place-x pl)
             (map (lambda (e) (cons (spot-position (car e)) (round (cdr e)))) (place-left pl))
             (if ended? '(end) '()))))

  (define (datum-place d) (apply position-place (list-head d 4)))

  (define (datum-ended? d) (fx= (length d) 5))

  (define (entry-of v)
    (list (view-record-id v) (view-record-name v)
          (place-datum (current-place v) (at-end? v))
          (map (lambda (c) (cons (point-of c) (mark-of c))) (view-record-cursors v))
          (map fold-datum (live-folds v))
          (let ([n (view-record-narrowing v)]) (and n (cons (spot-position (car n)) (spot-position (cdr n)))))
          (fold-right (lambda (e acc)
                        (let ([own (find-first (lambda (o) (eq? (cdr o) (view-option-option e))) own-options)])
                          (if (and own (not (view-option-buffer e)) (plain-data:plain-data? (view-option-value e)))
                              (cons (cons (car own) (view-option-value e)) acc)
                              acc)))
                      '() (view-record-options v))))

  (define (save!)
    (for-each bound-buffer views)
    (let ([now (cons next-id (map entry-of (filter view-record-saved? views)))])
      (unless (equal? now (state))
        (saved:set! state now))
      (set! dirty? #f)))

  ;; Every plugin that restores a view finds it by number while the start
  ;; loads its configuration, so a restored view that none has found by
  ;; then is no one's, and kept, it would be saved again at every restart.
  ;; It showed nothing in this start, so it leaves its buffer no last point.
  (define (claim! v)
    (when v (view-record-unclaimed?-set! v #f))
    v)

  (define (drop-unclaimed loaded)
    (loaded)
    (for-each forget-view! (filter view-record-unclaimed? views)))

  (define (restore!)
    (let ([saved (state)])
      (unless (null? saved)
        (set! next-id (fxmax next-id (car saved)))
        (for-each
          (lambda (e)
            (let-values ([(id name place cursors folds narrowing options) (apply values e)])
              (unless (find-view id)
                (let ([v (make-view-record id name #f (datum-place place) (map datum-fold folds) narrowing #t)])
                  (view-record-cursors-set! v (map (lambda (c) (make-cursor-record v (car c) (cdr c))) cursors))
                  (view-record-unclaimed?-set! v #t)
                  ;; Emacs's redisplay shows point after a restart.
                  (follow! v)
                  (when (datum-ended? place) (keep-end! v))
                  (add-view! v)
                  (for-each
                    (lambda (o)
                      (guard (c [(not (cancelled? c)) (report c)])
                        (set-view-option! 'views:set-option! v (cdr (assq (car o) own-options)) (cdr o) #f #f)))
                    options)))))
          (cdr saved))
        (set! dirty? #f))))

  ;; Histories and last points change with every edit of a buffer they
  ;; hold, and building them costs far more than a view's own entry, so
  ;; they are saved apart, at idle and at exit, not after
  ;; every batch with the views.
  (define (saved-entry? e)
    (and (list? e) (fx= (length e) 5)
         (let-values ([(name place cursors folds narrowing) (apply values e)])
           (and (string? name) (saved-place? place)
                (pair? cursors) (list? cursors)
                (for-all (lambda (c) (and (pair? c) (position? (car c)) (or (not (cdr c)) (position? (cdr c))))) cursors)
                (list? folds) (for-all fold-datum? folds)
                (or (not narrowing) (range? narrowing))))))

  (define (saved-histories? x)
    (and (pair? x) (list? (car x)) (list? (cdr x))
         (for-all (lambda (h) (and (list? h) (fx= (length h) 3) (fixnum? (car h))
                                   (list? (cadr h)) (for-all saved-entry? (cadr h))
                                   (list? (caddr h)) (for-all string? (caddr h))))
                  (car x))
         (for-all (lambda (p) (and (pair? p) (string? (car p)) (position? (cdr p)))) (cdr x))))

  (saved:define-saved histories '(()) saved-histories?)


  (define (kept-datum k)
    (list (let ([b (kept-buffer k)]) (if b (buffers:name b) (kept-name k)))
          (place-datum (kept-place k) (kept-ended? k))
          (map (lambda (pm) (cons (spot-position (car pm)) (and (cdr pm) (spot-position (cdr pm))))) (kept-cursors k))
          (map fold-datum (filter (lambda (f) (fx< (fold-from f) (fold-to f))) (kept-folds k)))
          (let ([n (kept-narrowing k)]) (and n (cons (spot-position (car n)) (spot-position (cdr n)))))))

  (define (write-histories!)
    (set! history-dirty? #f)
    (let* ([kept (fold-right
                   (lambda (v acc)
                     (if (view-record-saved? v)
                         (cons (list (view-record-id v)
                                     (map kept-datum (filter (lambda (k) (or (kept-now k) (not (kept-buffer k))))
                                                             (view-record-previous v)))
                                     (map (lambda (x) (if (string? x) x (buffers:name x)))
                                          (filter (lambda (x) (or (string? x) (buffers:live? x))) (view-record-next v))))
                               acc)
                         acc))
                   '() views)]
           [points (fold-right
                     (lambda (b acc) (let ([p (last-point-of b)]) (if p (cons (cons (buffers:name b) p) acc) acc)))
                     '() (buffers:all))]
           [waiting (let-values ([(names ps) (hashtable-entries waiting-points)])
                      (filter (lambda (np) (not (buffers:find (car np))))
                              (map cons (vector->list names) (vector->list ps))))]
           [now (cons kept (append points (list-sort (lambda (a b) (string<? (car a) (car b))) waiting)))])
      (unless (equal? now (histories))
        (saved:set! histories now))))

  ;; A start makes its buffers again before it first idles, or promises
  ;; them, so an entry or a last point still waiting then for a name not
  ;; promised names a buffer that is gone. Kept, it would grow the saved
  ;; histories at every restart, and a buffer made much later under the
  ;; name would take it.
  (define waiting? #t)

  (define (forget-waiting!)
    (set! waiting? #f)
    (for-each
      (lambda (v)
        (view-record-previous-set! v
          (filter (lambda (k) (or (kept-now k) (and (not (kept-buffer k)) (buffers:promised? (kept-name k)))))
                  (view-record-previous v)))
        (view-record-next-set! v
          (fold-right (lambda (x acc)
                        (let ([b (if (string? x) (buffers:find x) x)])
                          (cond
                            [(and b (buffers:live? b)) (cons b acc)]
                            [(and (string? x) (buffers:promised? x)) (cons x acc)]
                            [else acc])))
                      '() (view-record-next v))))
      views)
    (vector-for-each
      (lambda (name) (unless (or (buffers:find name) (buffers:promised? name)) (hashtable-delete! waiting-points name)))
      (hashtable-keys waiting-points))
    (set! history-dirty? #t))

  ;; A view waiting for a name that will not come shows what one whose
  ;; buffer was killed does.
  (define (note-withdrawn name)
    (for-each
      (lambda (v)
        (when (and (not (view-record-buffer v)) (string=? (view-record-name v) name))
          (unless (replace-buffer-in! v 'kill)
            (set-shown-buffer! v #f)
            (reset-view! v #f))))
      views)
    (unless waiting? (forget-waiting!)))

  (define (restore-histories!)
    (let ([saved (histories)])
      (for-each
        (lambda (h)
          (let ([v (find-view (car h))])
            (when v
              (view-record-previous-set! v
                (map (lambda (e)
                       (let-values ([(name place cursors folds narrowing) (apply values e)])
                         (make-kept #f name cursors (datum-place place) (map datum-fold folds) narrowing '() #f (datum-ended? place))))
                     (cadr h)))
              (view-record-next-set! v (caddr h)))))
        (car saved))
      (for-each (lambda (np) (hashtable-set! waiting-points (car np) (cdr np))) (cdr saved))))

  ;; An edit that deletes the node holding a cursor leaves its anchor
  ;; where no cursor may rest. Whether a position is a stop depends on the
  ;; nodes around it, so the cursors move once a batch, after its edits.
  (define edited '())

  (define (cursors-to-stops! v b)
    (let-values ([(lo hi) (bounds-of v)])
      (for-each
        (lambda (c)
          (let ([p (point-of c)])
            (unless (eqv? (buffers:stop b p) p)
              (cursor-record-point-set! c (move-spot (cursor-record-point c) b (stop-within b lo hi p) #f)))))
        (view-record-cursors v))))

  (define (note-edit buffer edit)
    (set! history-dirty? #t)
    (let-values ([(vs) (hashtable-ref by-buffer buffer '())] [(a z was-length) (note-row-edit! buffer edit)])
      (unless (null? vs)
        (set! dirty? #t)
        (unless (memq buffer edited) (set! edited (cons buffer edited)))
        (for-each
          (lambda (v)
            ;; The text a cursor stood after is no longer what is before
            ;; it, so the side it was on names nothing.
            (for-each
              (lambda (c)
                (when (and (fx= (cursor-record-side c) -1) (fx>= (point-of c) (buffers:edit-start edit)))
                  (cursor-record-side-set! c 1)))
              (view-record-cursors v))
            (unless (null? (cdr (view-record-cursors v)))
              (merge-cursors! v)))
          vs)
        (let ([doc (buffers:document buffer)])
          (for-each
            (lambda (v)
              (with-view-bound v buffer
                (lambda ()
                  (step-change! v doc a z (buffers:edit-start edit) was-length)
                  (keep-place! v doc)
                  (keep-facts! v doc))))
            vs))
        (let ([inserted (buffers:piece-length (buffers:edit-inserted edit))])
          (when (and (fx> inserted 0) (point-after-insertion?))
            (let ([end (fx+ (buffers:edit-start edit) inserted)])
              (for-each
                (lambda (v)
                  (when (fx= (point-of (car (view-record-cursors v))) end)
                    (primary-moved! v)))
                vs)))))))

  (define (note-kill buffer)
    (for-each (lambda (v) (when (eq? (view-record-host v) buffer) (drop-view! v))) views)
    (for-each
      (lambda (v)
        (unless (replace-buffer-in! v 'kill)
          (set-shown-buffer! v #f)
          (reset-view! v #f)))
      (hashtable-ref by-buffer buffer '()))
    (for-each
      (lambda (v)
        (forget-in-history! v buffer)
        (view-record-options-set! v (remp (lambda (e) (eq? (view-option-buffer e) buffer)) (view-record-options v))))
      views)
    ;; A view left showing no buffer draws nothing, so its index would
    ;; keep the dead buffer until it shows another.
    (let-values ([(vs indexes) (hashtable-entries fold-indexes)])
      (vector-for-each (lambda (v i) (when (eq? (fold-index-buffer i) buffer) (eq-hashtable-delete! fold-indexes v)))
                       vs indexes))
    (eq-hashtable-delete! movers buffer)
    (eq-hashtable-delete! left-points buffer)
    (eq-hashtable-delete! left-places buffer)
    (hashtable-delete! waiting-points (buffers:name buffer)))

  (define (after-batch ended)
    (ended)
    (for-each drop-undrawn-items! views)
    (for-each forget-undrawn-ranges! views)
    (set! batches (fx+ batches 1))
    (hashtable-clear! claims)
    (let ([bs edited])
      (set! edited '())
      (for-each
        (lambda (b)
          (when (buffers:live? b)
            (for-each
              (lambda (v)
                (cursors-to-stops! v b)
                (unless (null? (cdr (view-record-cursors v)))
                  (merge-cursors! v)))
              (hashtable-ref by-buffer b '()))))
        bs))
    (for-each
      (lambda (v)
        (let ([b (view-record-buffer v)])
          (when b
            (open-folds-at-cursors! v)
            (unless (string=? (view-record-name v) (buffers:name b))
              (view-record-name-set! v (buffers:name b))
              (mark-dirty!)))))
      views)
    (when dirty? (save!)))

  (define (share? x) (and (real? x) (<= 0 x 1)))

  (define (count? x) (and (fixnum? x) (fx>= x 0)))

  (define (counts? x n pred)
    (and (vector? x) (fx= (vector-length x) n) (for-all pred (vector->list x))))

  ;; A view with no rows tells its edges as row -1.
  (define (row-share? x)
    (and (counts? x 2 real?) (fixnum? (vector-ref x 0)) (fx>= (vector-ref x 0) -1) (share? (vector-ref x 1))))

  (define (piece-share? x) (and (counts? x 3 real?) (count? (vector-ref x 0)) (count? (vector-ref x 1)) (share? (vector-ref x 2))))

  (define (row-range? x) (and (counts? x 2 count?) (fx<= (vector-ref x 0) (vector-ref x 1))))

  (define (piece-range? x) (and (counts? x 3 count?) (fx<= (vector-ref x 1) (vector-ref x 2))))

  (define (asked? x)
    (and (list? x) (for-all pair? x)
         (row-range? (field x "rows"))
         (let ([pieces (field-or-false x "pieces")]) (or (not pieces) (and (vector? pieces) (for-all piece-range? (vector->list pieces)))))
         (let ([other (field-or-false x "other")]) (or (not other) (row-range? other)))))

  (define (malformed-facts item)
    (assertion-violation 'views "not a view's facts" item))

  (define (told-pin? x)
    (and (list? x) (for-all pair? x)
         (count? (field-or-false x "n")) (string? (field-or-false x "at"))
         (let ([rows (field-or-false x "rows")])
           (and (counts? rows 3 count?) (fx<= (vector-ref rows 0) (vector-ref rows 1) (vector-ref rows 2))))))

  ;; The pin a page told, or #f where it read another view or another
  ;; showing of this one, or text whose edits since are kept no longer.
  ;; Its positions are counted at the version its mark names, and are
  ;; kept as anchors from where the edits since have left them.
  (define (pin-told v b item)
    (let* ([x (field-or-false item "pin")] [sm (and x (read-marks (vector (field x "at"))))])
      (and sm (eqv? (spot-marks-view sm) (view-record-id v)) (fx= (spot-marks-showing sm) (view-record-shown-count v))
           (let ([version (spot-marks-version sm)] [rows (field x "rows")])
             (unless (fx<= version (buffers:version b))
               (malformed-facts item))
             (let ([edits (buffers:edits-since b version)])
               (and edits
                    (let ([size (fold-left (lambda (n e) (fx- n (edit-delta e))) (buffer-length b) edits)])
                      (unless (fx< (vector-ref rows 2) size)
                        (malformed-facts item))
                      (let ([now (lambda (i) (make-spot b (buffers:map-position b (vector-ref rows i) version) #f))])
                        (make-pin (field x "n") version (now 0) (now 1) (now 2))))))))))

  (define (facts-item? item)
    (let ([top (field-or-false item "top")] [bottom (field-or-false item "bottom")]
          [x (field-or-false item "x")] [left (field-or-false item "left")] [cells (field-or-false item "cells")]
          [placed (field-or-false item "placed")] [ask (field-or-false item "ask")] [pin (field-or-false item "pin")])
      (and (count? (field-or-false item "id")) (count? (field-or-false item "version")) (count? (field-or-false item "r"))
           (row-share? top) (row-share? bottom) (real? x) (finite? x) (>= x 0)
           (vector? left) (for-all piece-share? (vector->list left))
           (or (not cells) (counts? cells 2 count?)) (or (not placed) (fixnum? placed))
           (or (not (field-or-false item "after")) (fixnum? (field-or-false item "after")))
           (or (not (field-or-false item "foot")) (count? (field-or-false item "foot")))
           (or (not ask) (asked? ask)) (or (not pin) (told-pin? pin)) (boolean? (field-or-false item "rest")))))

  ;; A page names rows by their numbers at the version it had, so they are
  ;; moved through the steps since, and kept as anchors, which edits move
  ;; from then on. Facts of a version older than the steps kept say
  ;; nothing of the rows now. Only a rest whose page laid the newest place
  ;; makes the view's place, since a page under a hand tells its facts
  ;; too, and an ask made before the page laid the newest place was for
  ;; rows around the place before it. Every ask makes the page's next
  ;; screen differ, since the page asks again only after one.
  ;; A page numbers its reports, and one that reaches a waiting command
  ;; goes ahead of its turn, so facts older than those already taken are
  ;; left: they would put the view back where it was. The value is the
  ;; facts taken, or #f.
  (define (view-facts c item)
    (let ([id (field-or-false item "id")] [version (field-or-false item "version")] [r (field-or-false item "r")]
          [taken #f]
          [top (field-or-false item "top")] [bottom (field-or-false item "bottom")]
          [x (field-or-false item "x")] [left (field-or-false item "left")] [cells (field-or-false item "cells")]
          [placed (field-or-false item "placed")] [ask (field-or-false item "ask")] [rest (field-or-false item "rest")])
      (unless (facts-item? item)
        (malformed-facts item))
      (note-seen! c (field-or-false item "seen"))
      (let ([v (find-view id)])
        (when v
          ;; A pin that names no text of the buffer is refused before the
          ;; report changes anything.
          (let* ([b (bound-buffer v)] [cs (view-client v c)] [newer? (fx> r (client-view-told cs))]
                 [pin (and b (pin-told v b item))])
            (when (and ask newer?) (client-view-asks-set! cs (fx+ (client-view-asks cs) 1)))
            (when (and b newer?)
              (client-view-told-set! cs r)
              (with-view-bound v b
                (lambda ()
                  (let ([steps (steps-since v version)] [doc (buffers:document b)] [old (client-view-facts cs)])
                    (when steps
                      (let* ([total (view-total v doc)]
                             [then (fold-left (lambda (n st) (fx- n (fx- (row-step-put st) (row-step-out st)))) total steps)]
                             ;; The rows of the part that scrolls, as the
                             ;; page had them.
                             [scrolled-then (fx- then (or (field-or-false item "foot") 0))]
                             [row (lambda (n) (fxmax 0 (fxmin (moved-row steps (fxmin n then)) total)))]
                             [spot (lambda (n) (make-spot b (row-position v doc n) #f))]
                             ;; A page at its very top stays there whatever
                             ;; comes in above, and tells nothing of it. So
                             ;; the top is the start of the text and not of
                             ;; the first row, which moves down with its
                             ;; node, and which the steps since moved.
                             [at-top? (and (fx<= (vector-ref top 0) 0) (= (vector-ref top 1) 0))]
                             [top-row (if at-top? 0 (row (vector-ref top 0)))]
                             [top-spot (if at-top? (let-values ([(lo hi) (item-bounds v doc)]) (make-spot b lo #f)) (spot top-row))]
                             [f (make-facts top-spot (inexact (vector-ref top 1))
                                            (spot (row (vector-ref bottom 0))) (inexact (vector-ref bottom 1))
                                            x
                                            (map (lambda (e)
                                                   (let-values ([(n a z) (row-at v doc (row-position v doc (row (vector-ref e 0))))])
                                                     (let ([cut (row-cut-line v doc a z)])
                                                       (cons (make-spot b
                                                               (if cut
                                                                   (fxmax a (cut-edge v doc cut (fx+ (cut-line-first cut)
                                                                                                    (fxmin (vector-ref e 1) (cut-line-pieces cut)))))
                                                                   a)
                                                               #f)
                                                             (inexact (vector-ref e 2))))))
                                                 (vector->list left))
                                            (if cells (vector-ref cells 0) (and old (facts-columns old)))
                                            (if cells (vector-ref cells 1) (and old (facts-rows old)))
                                            (and (fx>= (vector-ref bottom 0) (fx- scrolled-then 1)) (>= (vector-ref bottom 1) 1))
                                            placed pin (view-record-version v) top-row (row (vector-ref bottom 0)))]
                             [step (client-view-step cs)]
                             [now? (eqv? placed (if step (page-step-number step) (view-record-place-number v)))])
                        (take-facts! cs f)
                        (set! taken f)
                        (when (and (eq? c (leader-of v)) (or (cursor-in-foot? v) (tells-landing? v f old))) (keep-shown-end! v))
                        ;; The leading page's facts are where a following view
                        ;; is, which is saved.
                        (when (and (view-record-moved? v) (eq? c (leader-of v)))
                          (set! dirty? #t))
                        (when (and ask now?)
                          (client-view-cursor-rows?-set! cs #f)
                          (let ([rows (field ask "rows")] [pieces (field-or-false ask "pieces")] [other (field-or-false ask "other")])
                            (let* ([lo (row (vector-ref rows 0))] [scrolled (scrolled-rows v doc)]
                                   ;; Rows come in at the end of the part that
                                   ;; scrolls before the foot's, so an ask up to
                                   ;; that end is known by the count the page had.
                                   [hi (if (fx>= (vector-ref rows 1) scrolled-then)
                                           scrolled
                                           (fxmin scrolled (moved-end steps (fxmin (vector-ref rows 1) then))))]
                                   [from (spot lo)] [to (and (fx< hi scrolled) (spot hi))]
                                   ;; The anchor names the first of the rows that start where it is.
                                   [count (fxmax 1 (fx- hi (row-of v doc (spot-position from))))]
                                   [grant (grant-rows v doc cs (client-view-ask cs) (asked-rows v doc from to count)
                                                      (row (vector-ref top 0)))])
                              (client-view-ask-set! cs
                                (make-ask from to count
                                          (if pieces
                                              (map (lambda (p) (cons (spot (row (vector-ref p 0))) (cons (vector-ref p 1) (vector-ref p 2))))
                                                   (vector->list pieces))
                                              '())
                                          (and other (cons (vector-ref other 0) (vector-ref other 1)))
                                          grant)))))
                        ;; A hand moved the view, so no page keeps the cursor
                        ;; in view until a command moves it.
                        (when (and rest (or now? (and (not step) (laid-before? v c (field-or-false item "after")))))
                          (let ([pl (facts-place 'position f)] [ended? (facts-at-end? f)])
                            (view-record-leader-set! v c)
                            (unless (same-place? pl (view-record-place v))
                              (put-place! v pl c))
                            (view-record-moved?-set! v #f)
                            (cond [(not ended?) (leave-end! v)] [(not (at-end? v)) (keep-end! v)])
                            (when (and (hand-scroll-moves-point) (not (and (tail) ended?)))
                              (move-point-into-view! v b doc f #t))))))
                    (when (and cells (not steps) old)
                      (client-view-facts-set! cs
                        (make-facts (facts-top old) (facts-top-share old) (facts-bottom old) (facts-bottom-share old)
                                    (facts-x old) (facts-left old) (vector-ref cells 0) (vector-ref cells 1)
                                    (facts-at-end? old) (facts-placed old) (facts-pin old)
                                    (facts-row-version old) (facts-top-row old) (facts-bottom-row old)))))))))))
      taken))

  ;; A stale press is kept too, so the release after it reports nothing
  ;; more.
  (define presses (make-weak-eq-hashtable))

  ;; A press holds the view's showing count because its anchor is in the
  ;; buffer shown then; a release on a screen showing another buffer must
  ;; not pair with it. Its posn gives a drag's start all but the position,
  ;; which the anchor keeps.
  ;; Its version is the buffer's once the press's command has run, so a
  ;; release can tell the press's own edits from any other.
  ;; LANDED is the buffer's version at the press. The release of a first
  ;; press may show markup, which moves the text under the pointer, so a
  ;; second or third acts where FIRST, the press that began the series,
  ;; did; or FIRST is #f.
  ;; AT is where the view's mark stands among the press's marks, which is
  ;; where a move tells whether the pointer is past the view's edges.
  ;; RUN is the ticks of a drag held past such an edge, which end with
  ;; the press at the latest.
  (define-record-type mouse-press
    (sealed #t)
    (fields view showing at anchor posn landed first (mutable version) (mutable run))
    (protocol (lambda (new) (lambda (view showing at anchor posn landed first) (new view showing at anchor posn landed first #f #f)))))

  (define series (make-weak-eq-hashtable))

  (define (series-start c v b showing item)
    (let ([first (eq-hashtable-ref series c #f)] [clicks (field-or-false item "clicks")])
      (and first b (fixnum? clicks) (fx> (fxmod (fx- clicks 1) 3) 0)
           (eq? (mouse-press-view first) v) (fx= (mouse-press-showing first) showing) (eqv? (mouse-press-landed first) (buffers:version b))
           (hides-markup? v b)
           first)))

  (define (hold-press! c press)
    (let ([held (eq-hashtable-ref presses c #f)])
      (assert (not (and held (mouse-press-run held)))))
    (unless (mouse-press-first press) (eq-hashtable-set! series c press))
    (for-each (lambda (v) (hold-markup! v)) views)
    (eq-hashtable-set! presses c press))

  (define (end-press! c)
    (let ([press (eq-hashtable-ref presses c #f)])
      (when press
        (stop-run! press)
        (eq-hashtable-delete! presses c))))

  (define-record-type posn-record
    (nongenerative)
    (sealed #t)
    (fields view point node keymaps column row part beside window)
    (protocol
      (lambda (new)
        (case-lambda
          [(view point node keymaps column row part) (new view point node keymaps column row part 0 #f)]
          [(view point node keymaps column row part beside window) (new view point node keymaps column row part beside window)]))))

  ;; The page holds no Scheme value, so it names a marked keymap by a
  ;; number. Both tables hold the keymap weakly, so a keymap made for a
  ;; while, as a temporary one, goes when nothing else holds it. A weak
  ;; pair frees the keymap but not its entry, so a guardian gives back
  ;; the number of each keymap the collector drops.
  (define keymap-ids (make-weak-eq-hashtable))
  (define id-keymaps (make-eqv-hashtable))
  (define dropped-keymap-ids (make-guardian))
  (define last-keymap-id 0)

  (define (forget-dropped-keymaps!)
    (let ([id (dropped-keymap-ids)])
      (when id
        (hashtable-delete! id-keymaps id)
        (forget-dropped-keymaps!))))

  (define (keymap-id keymap)
    (forget-dropped-keymaps!)
    (or (eq-hashtable-ref keymap-ids keymap #f)
        (let ([id (fx+ last-keymap-id 1)])
          (set! last-keymap-id id)
          (eq-hashtable-set! keymap-ids keymap id)
          (hashtable-set! id-keymaps id (weak-cons keymap #f))
          (dropped-keymap-ids keymap id)
          id)))

  ;; An element's look comes from the lookup a left click on it runs, so
  ;; a keymap that answers first, as a disabled button's, decides it.
  ;; Only a keymap that binds the left button itself is asked: the global
  ;; keymap answers a click anywhere in text.
  (define left-click-keys '("<mouse-1>" "<down-mouse-1>"))

  (define (runs-something? found)
    (and found (not (eq? found keys:ignore)) (not (eq? found keys:undefined))))

  ;; A posn with no place leaves out the keymaps a click finds by place,
  ;; so only the keymap's own bindings, which a click searches first,
  ;; can make it inert.
  (define (click-state keymap posn)
    (and (exists (lambda (key) (tables:ref keymap key #f)) left-click-keys)
         (let* ([keymaps (keys:active-keymaps #f posn)]
                [found (map (lambda (key) (keys:lookup-in keymaps key)) left-click-keys)]
                [placed? (posn-record-view posn)])
           (cond
             [(exists (lambda (key f)
                        (let ([own (keys:lookup-in (list keymap) key)])
                          (and (commands:command? own) (runs-something? own) (commands:command? f) (runs-something? f))))
                      left-click-keys found)
              'clickable]
             [(for-all (lambda (key f)
                         (if placed?
                             (not (runs-something? f))
                             (let ([own (keys:lookup-in (list keymap) key)]) (and own (not (runs-something? own))))))
                       left-click-keys found)
              'inert]
             [else #f]))))

  (define (keymap-mark-text keymap part)
    (let ([state (click-state keymap (make-posn-record #f #f #f (list keymap) #f #f #f))])
      (string-append "k" (number->string (keymap-id keymap)) (if state (string-append " " (symbol->string state)) "")
                     (if part (string-append " part:" part) ""))))

  (define (marked-keymap id)
    (let ([entry (and (fixnum? id) (hashtable-ref id-keymaps id #f))])
      (and entry (tables:table? (car entry)) (car entry))))

  (define (marked-keymaps ids)
    (if (vector? ids)
        (fold-right (lambda (id acc) (let ([keymap (marked-keymap id)]) (if keymap (cons keymap acc) acc)))
                    '() (vector->list ids))
        '()))

  (define (stale-click)
    (raise-continuable
      (condition (make-warning) (make-message-condition "Stale click: what was clicked is gone"))))

  (define (edit-delta e)
    (fx- (buffers:piece-length (buffers:edit-inserted e)) (buffers:piece-length (buffers:edit-removed e))))

  ;; A position names the gap before a token, so it follows that token,
  ;; and is gone with it.
  (define (follow p edits)
    (let loop ([p p] [es edits])
      (if (null? es)
          p
          (let* ([e (car es)] [s (buffers:edit-start e)] [removed (buffers:piece-length (buffers:edit-removed e))])
            (cond
              [(fx< p s) (loop p (cdr es))]
              [(fx< p (fx+ s removed)) #f]
              [else (loop (fx+ p (edit-delta e)) (cdr es))])))))

  ;; The marks of a spot, as the page lists them from the innermost
  ;; element out, up to the first view's: the view, the position the
  ;; innermost mark that names one gives, whether that mark stands for a
  ;; token, the keymaps marked around it innermost first, the first part
  ;; named, a grid: its cells, the modifier that gives the mouse back
  ;; from it, whether it is the innermost mark, and where the node it is
  ;; drawn in starts; and where the view's mark stands among the marks.
  (define-record-type spot-marks
    (sealed #t)
    (fields view showing version position token? keymaps part grid at))

  (define-record-type grid
    (sealed #t)
    (fields columns rows release innermost? (mutable start)))

  (define (mark-tokens m)
    (let loop ([i 0] [from 0] [acc '()])
      (cond
        [(fx= i (string-length m))
         (reverse (if (fx< from i) (cons (substring m from i) acc) acc))]
        [(char=? (string-ref m i) #\space)
         (loop (fx+ i 1) (fx+ i 1) (if (fx< from i) (cons (substring m from i) acc) acc))]
        [else (loop (fx+ i 1) from acc)])))

  (define (tokens-of at i) (let ([m (vector-ref at i)]) (if (string? m) (mark-tokens m) '())))

  (define (natural s) (let ([n (and (fx> (string-length s) 0) (string->number s 10))]) (and (fixnum? n) (fx>= n 0) n)))

  (define (after-prefix prefix s)
    (let ([n (string-length prefix)])
      (and (fx>= (string-length s) n) (string=? prefix (substring s 0 n)) (substring s n (string-length s)))))

  (define (split-at-char s c)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length s)) (list s)]
        [(char=? (string-ref s i) c) (cons (substring s 0 i) (split-at-char (substring s (fx+ i 1) (string-length s)) c))]
        [else (loop (fx+ i 1))])))

  (define (grid-of tokens innermost?)
    (let ([named (member "grid" tokens)]
          [cells (exists (lambda (t)
                           (let ([size (after-prefix "cells-" t)])
                             (and size (let ([n (map natural (split-at-char size #\x))])
                                         (and (fx= (length n) 2) (for-all values n) (fx> (car n) 0) (fx> (cadr n) 0) n)))))
                         tokens)])
      (and named cells (make-grid (car cells) (cadr cells) (exists (lambda (t) (after-prefix "release-" t)) tokens) innermost? #f))))

  ;; A position word: "t", where a stretch of text starts and, for a run
  ;; of escapes, how many characters each token is drawn as, COUNT code
  ;; points on; or "n" and a token's position. The position and whether it
  ;; is a token's, or #f.
  (define (word-place w count)
    (and (fx> (string-length w) 1)
         (let ([rest (substring w 1 (string-length w))])
           (case (string-ref w 0)
             [(#\t) (let* ([fields (split-at-char rest #\x)] [p (natural (car fields))]
                           [width (if (null? (cdr fields)) 1 (natural (cadr fields)))])
                      (and p width (fx> width 0) (cons (fx+ p (fxquotient (or count 0) width)) #f)))]
             [(#\n) (let ([p (natural rest)]) (and p (cons p #t)))]
             [else #f]))))

  ;; A mark is one or more words.
  (define (read-marks at)
    (let loop ([i 0] [position #f] [token? #f] [keymaps '()] [part #f] [grid #f])
      (if (fx= i (vector-length at))
          #f
          (let ([tokens (tokens-of at i)])
            (let words ([ws tokens] [position position] [token? token?] [keymaps keymaps])
              (if (null? ws)
                  (loop (fx+ i 1) position token? keymaps
                        (or part (exists (lambda (t) (after-prefix "part:" t)) tokens))
                        (or grid (grid-of tokens (fx= i 0))))
                  (let* ([w (car ws)] [kind (and (fx> (string-length w) 1) (string-ref w 0))] [rest (substring w 1 (string-length w))])
                    (case kind
                      [(#\v)
                       (let ([numbers (map natural (split-at-char rest #\.))])
                         (if (and (fx= (length numbers) 3) (for-all values numbers))
                             (make-spot-marks (car numbers) (cadr numbers) (caddr numbers) position token? (reverse keymaps) part grid i)
                             (words (cdr ws) position token? keymaps)))]
                      [(#\t)
                       (let ([place (word-place w #f)])
                         (if (and (not position) place)
                             (words (cdr ws) (car place) #f keymaps)
                             (words (cdr ws) position token? keymaps)))]
                      [(#\n)
                       (let ([p (natural rest)])
                         (when (and p grid (not (grid-start grid))) (grid-start-set! grid p))
                         (if (and (not position) p)
                             (words (cdr ws) p #t keymaps)
                             (words (cdr ws) position token? keymaps)))]
                      [(#\k)
                       (let ([keymap (let ([n (natural rest)]) (and n (marked-keymap n)))])
                         (words (cdr ws) position token? (if keymap (cons keymap keymaps) keymaps)))]
                      [else (words (cdr ws) position token? keymaps)]))))))))

  (define (malformed item)
    (assertion-violation 'views:pointer-item "not a pointer event" item))

  ;; What the pointer is over gives the view, the keymaps, the part and a
  ;; grid; where the caret would go, a mark and a count from its start,
  ;; gives the position, when the page has one.
  (define (at-caret sm caret)
    (let loop ([ws (mark-tokens (vector-ref caret 0))])
      (cond
        [(null? ws) sm]
        [(word-place (car ws) (vector-ref caret 1))
         => (lambda (place)
              (make-spot-marks (spot-marks-view sm) (spot-marks-showing sm) (spot-marks-version sm) (car place) (cdr place)
                               (spot-marks-keymaps sm) (spot-marks-part sm) (spot-marks-grid sm) (spot-marks-at sm)))]
        [else (loop (cdr ws))])))

  (define (spot-place b sm p token?)
    (let ([version (spot-marks-version sm)])
      (cond
        [(not p) (values #f #f)]
        [(not (fx<= version (buffers:version b))) (values 'stale #f)]
        [else
         (let ([edits (buffers:edits-since b version)])
           (if (not edits)
               (values 'stale #f)
               (let* ([doc (buffers:document b)]
                      [size (fold-left (lambda (n e) (fx- n (edit-delta e))) (document:length doc) edits)])
                 (if (not (if token? (fx< p size) (fx<= p size)))
                     (values 'stale #f)
                     (let ([now (if (fx= p size) (and (null? edits) p) (follow p edits))])
                       (if (not now)
                           (values 'stale #f)
                           (let ([t (and token? (fx< now (document:length doc)) (document:token doc now))])
                             (cond
                               [(not (document:node? t)) (values now #f)]
                               [(document:atom? t) (values now t)]
                               [else (values (fx+ now 1) t)]))))))))])))

  (define (released? g mods)
    (let ([release (grid-release g)])
      (and release (vector? mods) (exists (lambda (m) (equal? m release)) (vector->list mods)))))

  ;; A grid's cell is the point's share of the grid times its cells; a
  ;; point on text in the grid is in its line's cell, counted from the
  ;; first line of the node the grid is drawn in.
  (define (spot-cell b sm p item)
    (let ([g (spot-marks-grid sm)] [in (field-or-false item "in")])
      (and g (not (released? g (field-or-false item "mods")))
           (cond
             [(and (grid-innermost? g) (vector? in) (fx= (vector-length in) 2) (real? (vector-ref in 0)) (real? (vector-ref in 1)))
              (cons (fxmax 0 (fxmin (fx- (grid-columns g) 1) (exact (floor (* (vector-ref in 0) (grid-columns g))))))
                    (fxmax 0 (fxmin (fx- (grid-rows g) 1) (exact (floor (* (vector-ref in 1) (grid-rows g)))))))]
             [(and (fixnum? p) (grid-start g))
              (let* ([doc (buffers:document b)] [line (document:line doc p)])
                (cons (fx- p (document:line-start doc line))
                      (fxmax 0 (fx- line (document:line doc (fxmin (fx+ (grid-start g) 1) (document:length doc)))))))]
             [else #f]))))

  ;; A page puts a press's caret in the text nearest the pointer, so on
  ;; the blank past a line's text it is in a node the pointer is not over,
  ;; whose element is not among the marks. An inline node that is all of
  ;; its line is drawn around the line, so it is told by its kind. A node
  ;; of lines, as the echo area's, takes a click on the room around its
  ;; text too, but not inside a node drawn whole, whose parts may stand
  ;; side by side.
  (define (nodes-beside b sm p item)
    (let ([doc (buffers:document b)] [at (field-or-false item "at")])
      (define (over? n)
        (let loop ([i 0])
          (and (fx<= i (spot-marks-at sm))
               (or (exists (lambda (w)
                             (let ([place (word-place w #f)])
                               (and place (cdr place)
                                    (let-values ([(position marked) (spot-place b sm (car place) #t)])
                                      (and marked (fx= (document:node-start marked) (document:node-start n)))))))
                           (tokens-of at i))
                   (loop (fx+ i 1))))))
      (let-values ([(kind s e) (row-index-block-at (buffer-index b doc) doc p)])
        (let ([from (case kind [(line) s] [(whole) (fx+ s 1)] [else e])])
          (define (inline? n) (let ([k (buffers:kind (document:node-kind n))]) (and k (buffers:kind-inline? k))))
          (let loop ([n (node-at doc p)] [beside 0])
            (if (and n (or (fx>= (document:node-start n) from) (inline? n)) (not (over? n)))
                (loop (document:enclosing doc (document:node-start n)) (fx+ beside 1))
                beside))))))

  ;; A press on the strip is beside all of its line: what the line's text
  ;; or its nodes do at a click may be hidden there, so it names none.
  (define (spot-posn v b sm p node item)
    (let ([strip? (field-or-false item "strip")]
          [cell (and b (spot-cell b sm (let-values ([(p node) (spot-place b sm (spot-marks-position sm) (spot-marks-token? sm))]) p) item))])
      (make-posn-record (view-record-id v) (and (fixnum? p) p) (and (not strip?) node) (spot-marks-keymaps sm)
                        (and cell (car cell)) (and cell (cdr cell)) (spot-marks-part sm)
                        (cond [strip? #f] [(and b (fixnum? p)) (nodes-beside b sm p item)] [else 0])
                        (window-place item))))

  (define (window-place item)
    (let ([at (field-or-false item "window")])
      (and (vector? at) (fx= (vector-length at) 2) (fixnum? (vector-ref at 0)) (fixnum? (vector-ref at 1))
           (cons (vector-ref at 0) (vector-ref at 1)))))

  ;; A drag held past a view's edge moves point a row each tick, and the
  ;; view keeps it in view. A still pointer sends nothing, so a run goes
  ;; on with no word from its page: LEFT is how many ticks it may still
  ;; make on the page's last word, which bounds a page that has stopped
  ;; telling, as one whose button was let go outside its window.
  (define-record-type edge-run
    (sealed #t)
    (fields key way timer (mutable left)))

  (define edge-tick-seconds 0.1)
  (define edge-tick-limit 3000)

  (define (end-run! press run)
    (when (eq? (mouse-press-run press) run) (mouse-press-run-set! press #f))
    (timers:cancel! (edge-run-timer run)))

  (define (stop-run! press)
    (let ([run (mouse-press-run press)])
      (when run (end-run! press run))))

  (define (stop-runs-on! v)
    (vector-for-each (lambda (press) (when (eq? (mouse-press-view press) v) (stop-run! press)))
                     (hashtable-values presses)))

  (define (start-run! c press key way)
    (let ([running (mouse-press-run press)])
      (cond
        [(and running (fx= (edge-run-way running) way)) (edge-run-left-set! running edge-tick-limit)]
        [else
         (stop-run! press)
         (letrec ([run (make-edge-run key way
                         (timers:run-after edge-tick-seconds (lambda () (edge-tick! c press run)) edge-tick-seconds)
                         edge-tick-limit)])
           (mouse-press-run-set! press run))])))

  ;; A timer whose procedure raises runs again at its next time, so a
  ;; tick that fails ends its run before the condition goes on to be
  ;; reported, and takes from what is left before anything can fail.
  ;; A page whose stream closed is removed only much later, and a view's
  ;; buffer that was killed is found gone only when it is looked for, so
  ;; both are looked at here.
  ;; A stop passes the handler and would leave the press a run with no
  ;; timer, but a timer's task is stopped only as this plugin is unloaded,
  ;; and the presses go with it.
  (define (edge-tick! c press run)
    (guard (e [#t (end-run! press run) (raise e)])
      (edge-run-left-set! run (fx- (edge-run-left run) 1))
      (assert (fx>= (edge-run-left run) 0))
      (assert (eq? (eq-hashtable-ref presses c #f) press))
      (assert (eq? (mouse-press-run press) run))
      (let* ([v (mouse-press-view press)] [b (bound-buffer v)])
        (if (not (and (eq? (mouse-press-run press) run) (memq c (web:clients))))
            (end-run! press run)
            (let* ([doc (buffers:document b)] [from (point-of (car (view-record-cursors v)))]
                   [row (fx+ (row-of v doc from) (edge-run-way run))])
              (cond
                [(not (fx<= 0 row (fx- (view-total v doc) 1))) (end-run! press run)]
                [else
                 (with-view-bound v b
                   (lambda ()
                     (keys:press! c (list (edge-run-key run)
                                          (make-posn-record (view-record-id v) (row-position v doc row) #f '() #f #f #f)))))
                 (cond
                   [(not (eq? (mouse-press-run press) run)) (void)]
                   [(fx= (point-of (car (view-record-cursors v))) from) (end-run! press run)]
                   [(fx= (edge-run-left run) 0)
                    (end-run! press run)
                    (report (condition (make-warning)
                                       (make-message-condition
                                         (format "A drag past the edge stopped after ~a rows; move the pointer to go on" edge-tick-limit))))])]))))))

  (define (edges? out)
    (and (vector? out)
         (let loop ([i 0])
           (or (fx= i (vector-length out))
               (let ([pair (vector-ref out i)])
                 (and (vector? pair) (fx= (vector-length pair) 2)
                      (memv (vector-ref pair 0) '(-1 0 1)) (memv (vector-ref pair 1) '(-1 0 1))
                      (loop (fx+ i 1))))))))

  (define (posn-of-item item)
    (let* ([fields? (and (list? item) (for-all pair? item))]
           [at (and fields? (field-or-false item "at"))] [caret (and fields? (field-or-false item "caret"))])
      (unless (and (vector? at) (or (not caret) (caret? caret)))
        (assertion-violation 'views:item-posn "not an item naming a place" item))
      (let ([sm (let ([sm (read-marks at)]) (if (and sm caret) (at-caret sm caret) sm))])
        (and sm
             (let* ([v (find-view (spot-marks-view sm))]
                    [b (and v (fx= (spot-marks-showing sm) (view-record-shown-count v)) (bound-buffer v))])
               (let-values ([(p node) (if b (spot-place b sm (spot-marks-position sm) (spot-marks-token? sm)) (values 'stale #f))])
                 (when (eq? p 'stale)
                   (error 'views:item-posn "Stale place: what the page pointed at is gone"))
                 (spot-posn v b sm p node item)))))))

  (define (pointer-item c item)
    (let ([action (field-or-false item "action")] [at (field-or-false item "at")] [caret (field-or-false item "caret")]
          [out (field-or-false item "out")])
      ;; A press or a release ends the drag before it whatever else the
      ;; event says: refused first, it would leave that drag's ticks with
      ;; no event to come that ends them.
      (when (member action '("up" "down"))
        (let ([held (eq-hashtable-ref presses c #f)])
          (when held (stop-run! held))))
      (unless (and (member action '("down" "up" "move" "wheel")) (or (not at) (vector? at))
                   (or (not caret) (caret-endpoint? caret) (inserted-endpoint? caret))
                   (or (not out) (edges? out)))
        (malformed item))
      (let* ([sm (let ([sm (and at (read-marks at))]) (if (and sm (caret-endpoint? caret)) (at-caret sm caret) sm))]
             [v (and sm (find-view (spot-marks-view sm)))]
             [b (and v (fx= (spot-marks-showing sm) (view-record-shown-count v)) (bound-buffer v))]
             [held (eq-hashtable-ref presses c #f)]
             [press (and held (or (not v) (and (eq? (mouse-press-view held) v) (fx= (mouse-press-showing held) (spot-marks-showing sm))))
                         held)])
        ;; While a grid takes the mouse, an event names the grid's node,
        ;; never a character that a redraw makes stale.
        (let-values ([(p node) (cond
                                 [(not b) (values 'stale #f)]
                                 [(let ([g (spot-marks-grid sm)])
                                    (and g (grid-start g) (not (released? g (field-or-false item "mods"))) g))
                                  => (lambda (g) (spot-place b sm (grid-start g) #t))]
                                 [(inserted-endpoint? caret)
                                  (let ([p (inserted-position v b c caret #f)]) (values (if (string? p) 'stale p) #f))]
                                 [else (spot-place b sm (spot-marks-position sm) (spot-marks-token? sm))])])
          (define (press! event) (keys:press! c event))
          (define (posn) (spot-posn v b sm p node item))
          (define (run! event)
            (with-view-bound v b (lambda () (press! event))))
          (cond
            [(equal? action "move")
             ;; Past the pressed view's edge the pointer is over whatever
             ;; lies there, so the press held is the one the edge is of.
             ;; The page tells an edge for each mark of its press; a view
             ;; that has shown another buffer since the press has no edge
             ;; of that press's to be past.
             (when (and held out (not (fx< (mouse-press-at held) (vector-length out))))
               (malformed item))
             (let* ([key (keys:item-key item)]
                    [past (and held out (not (eq? (mouse-press-anchor held) 'stale))
                               (fx= (mouse-press-showing held) (view-record-shown-count (mouse-press-view held)))
                               (let ([way (vector-ref (vector-ref out (mouse-press-at held)) 1)])
                                 (and (not (fx= way 0)) way)))])
               (cond
                 [past (start-run! c held key past)]
                 [else
                  (when held (stop-run! held))
                  (when (and v b (fixnum? p)) (run! (list key (posn))))]))]
            [(equal? action "wheel")
             (let ([turn (field-or-false item "turn")])
               (unless (and (vector? turn) (fx= (vector-length turn) 2) (fixnum? (vector-ref turn 0)) (fixnum? (vector-ref turn 1)))
                 (malformed item))
               (cond
                 [(not v) (void)]
                 [(eq? p 'stale) (stale-click)]
                 [else
                  (for-each
                    (lambda (steps across?)
                      (let ([key (keys:item-key (cons (cons "turn" (if across? (vector (if (fx< steps 0) -1 1) 0) (vector 0 (if (fx< steps 0) -1 1)))) item))])
                        (do ([k 0 (fx+ k 1)]) ((fx= k (fxabs steps)))
                          (run! (list key (posn))))))
                    (list (vector-ref turn 1) (vector-ref turn 0)) '(#f #t))]))]
            [(equal? action "down")
             (cond
               [(not v) (end-press! c)]
               [(series-start c v b (spot-marks-showing sm) item)
                => (lambda (first)
                     (let* ([here (press-start first v)]
                            [pressed (make-mouse-press v (spot-marks-showing sm) (spot-marks-at sm) (mouse-press-anchor first) here (buffers:version b) first)])
                       (hold-press! c pressed)
                       (run! (list (keys:item-key item) here))
                       (mouse-press-version-set! pressed (buffers:version b))))]
               [(eq? p 'stale)
                (hold-press! c (make-mouse-press v (spot-marks-showing sm) (spot-marks-at sm) 'stale #f #f #f))
                (stale-click)]
               [else
                (let* ([key (keys:item-key item)] [here (posn)]
                       [pressed (make-mouse-press v (spot-marks-showing sm) (spot-marks-at sm) (and (fixnum? p) b (buffers:anchor b p)) here
                                                 (and b (buffers:version b)) #f)])
                  (hold-press! c pressed)
                  (run! (list key here))
                  (mouse-press-version-set! pressed (buffers:version b)))])]
            [else
             (end-press! c)
             (let ([key (keys:item-key item)])
               (cond
                 [(and held (eq? (mouse-press-anchor held) 'stale)) (void)]
                 ;; A release off the pressed view ends its press there, at
                 ;; no position.
                 [(and held (not (eq? v (mouse-press-view held))))
                  (let* ([pv (mouse-press-view held)]
                         [pb (and (fx= (mouse-press-showing held) (view-record-shown-count pv)) (bound-buffer pv))]
                         [nowhere (make-posn-record (view-record-id pv) #f #f '() #f #f #f)])
                    (if pb
                        (with-view-bound pv pb
                          (lambda ()
                            (press! (if (equal? (field-or-false item "drag") #t)
                                        (list key (press-start held pv) nowhere)
                                        (list key nowhere)))))
                        (stale-click)))]
                 ;; The press's own command may have changed what it
                 ;; pressed, as a tab's press collapses its container.
                 [(not (equal? (field-or-false item "drag") #t))
                  (cond
                    [(and press b (mouse-press-first press) (eqv? (mouse-press-version press) (buffers:version b))) (run! (list key (press-start press v)))]
                    [(and v (not (eq? p 'stale))) (run! (list key (posn)))]
                    [(not (and press b (eqv? (mouse-press-version press) (buffers:version b)))) (stale-click)])]
                 [(and press b)
                  (run! (list key (press-start press v) (if (eq? p 'stale) (spot-posn v b sm #f #f item) (posn))))]
                 [else (stale-click)]))])))))

  ;; A page names a place in text it showed before any screen held it. An
  ;; input that edits one buffer twice names no place in it. The buffer is
  ;; held weakly, and the view by its number, so a receipt keeps neither
  ;; from being collected.
  (define-record-type receipt
    (sealed #t)
    (fields number view showing held start text version (mutable spoiled?)))

  (define (receipt-buffer r) (car (receipt-held r)))

  (define receipts (make-weak-eq-hashtable))

  (define most-receipts 64)

  ;; A page's edit carries at most this much text, so a longer insertion
  ;; is never named and its text is not kept.
  (define most-receipt-text 16384)

  (define (receipt-of kept n buffer)
    (cond
      [(null? kept) #f]
      [(and (fx= (receipt-number (car kept)) n) (eq? (receipt-buffer (car kept)) buffer)) (car kept)]
      [else (receipt-of (cdr kept) n buffer)]))

  (define (note-receipt buffer edit)
    (let ([n (web:input-number)] [c (web:current-client)])
      (when (and n c)
        (let* ([kept (hashtable-ref receipts c '())]
               [same (receipt-of kept n buffer)])
          (if same
              (receipt-spoiled?-set! same #t)
              (let ([v (current-view)] [inserted (buffers:edit-inserted edit)])
                (hashtable-set! receipts c
                  (cons (make-receipt n (and v (view-record-id v)) (and v (view-record-shown-count v)) (weak-cons buffer #f)
                                      (buffers:edit-start edit)
                                      (and (fx<= (buffers:piece-length inserted) most-receipt-text) (buffers:piece-text inserted))
                                      (buffers:edit-version edit) #f)
                        (if (fx< (length kept) most-receipts) kept (list-head kept (fx- most-receipts 1)))))))))))

  (define (receipt-of-edit v b c edit)
    (exists (lambda (r)
              (and (eq? (receipt-buffer r) b) (fx= (receipt-version r) (buffers:edit-version edit)) (not (receipt-spoiled? r))
                   (receipt-text r) (eqv? (receipt-view r) (view-record-id v)) (eqv? (receipt-showing r) (view-record-shown-count v))
                   r))
            (hashtable-ref receipts c '())))

  (define (caret-endpoint? v)
    (and (vector? v) (fx= (vector-length v) 2) (string? (vector-ref v 0))
         (fixnum? (vector-ref v 1)) (fx>= (vector-ref v 1) 0)))

  (define (inserted-endpoint? v)
    (and (vector? v) (fx= (vector-length v) 3) (fixnum? (vector-ref v 0)) (fx> (vector-ref v 0) 0)
         (fixnum? (vector-ref v 1)) (fx>= (vector-ref v 1) 0) (string? (vector-ref v 2))))

  ;; What is put in or taken out after a range's end is not taken into the
  ;; range.
  (define (follow-end p edits)
    (let loop ([p p] [es edits])
      (if (null? es)
          p
          (let* ([e (car es)] [s (buffers:edit-start e)] [removed (buffers:piece-length (buffers:edit-removed e))])
            (cond
              [(fx<= p s) (loop p (cdr es))]
              [(fx<= p (fx+ s removed)) #f]
              [else (loop (fx+ p (edit-delta e)) (cdr es))])))))

  (define (followed b version p end?)
    (and (fx<= version (buffers:version b))
         (let ([edits (buffers:edits-since b version)])
           (and edits (if end? (follow-end p edits) (follow p edits))))))

  (define (inserted-position v b c endpoint end?)
    (let* ([n (vector-ref endpoint 0)] [offset (vector-ref endpoint 1)] [text (vector-ref endpoint 2)]
           [r (receipt-of (hashtable-ref receipts c '()) n b)])
      (if (not (and r (not (receipt-spoiled? r)) (eqv? (receipt-view r) (view-record-id v)) (eqv? (receipt-showing r) (view-record-shown-count v))
                    (receipt-text r) (string=? (receipt-text r) text) (fx<= offset (string-length text))))
          "it names text that was not typed as the page showed it"
          (or (followed b (receipt-version r) (fx+ (receipt-start r) offset) end?)
              "the text it names has changed"))))

  (define (input-endpoint v c at endpoint end? gone stopless)
    (let ([sm (and (string? at) (read-marks (vector at)))] [b (bound-buffer v)])
      (define (placed p)
        (let-values ([(lo hi) (bounds-of v)])
          (cond
            [(not (fx<= lo p hi)) (gone "it names no place a cursor stands")]
            [(eqv? p (buffers:stop b p)) p]
            [else (stopless b lo hi p)])))
      (cond
        [(not (or (caret-endpoint? endpoint) (inserted-endpoint? endpoint)))
         "the page could not name the place in the text it showed"]
        [(not (and sm b (fx= (spot-marks-view sm) (view-record-id v)) (fx= (spot-marks-showing sm) (view-record-shown-count v))))
         "it names a view that no longer shows that text"]
        [(inserted-endpoint? endpoint)
         (let ([p (if c (inserted-position v b c endpoint end?) "it names text that was not typed as the page showed it")])
           (if (string? p) (gone p) (placed p)))]
        [else
         (let ([sm (at-caret sm endpoint)])
           (if (or (not (spot-marks-position sm)) (spot-marks-token? sm))
               "the page could not name the place in the text it showed"
               (let ([p (followed b (spot-marks-version sm) (spot-marks-position sm) end?)])
                 (if p (placed p) (gone "the text it names has changed")))))])))

  ;; A drag starts where its press was, followed through the edits since.
  (define (press-start press v)
    (let ([start (mouse-press-anchor press)] [from (mouse-press-posn press)])
      (make-posn-record (view-record-id v) (and start (buffers:anchor-position start)) (posn-record-node from)
                        (posn-record-keymaps from) (posn-record-column from) (posn-record-row from) (posn-record-part from)
                        (posn-record-beside from) (posn-record-window from))))

  (define (posn-keymaps posn)
    (let* ([ok? (posn-record? posn)]
           [v (and ok? (find-view (posn-record-view posn)))]
           [b (and v (bound-buffer v))]
           [p (and ok? (posn-record-point posn))])
      (if (and b (fixnum? p) (fx<= 0 p (buffer-length b)) (posn-record-beside posn))
          (keymaps-at v b p (posn-record-beside posn))
          '())))

  (define (face-attributes face)
    (cond
      [(symbol? face) (list (cons "data-face" (symbol->string face)))]
      [(string? face) (list (cons "data-face" face))]
      [else '()]))

  (define (title-attributes title)
    (if (string? title) (list (cons "title" title)) '()))

  (record-writer (record-type-descriptor posn-record)
    (lambda (r p wr) (fprintf p "#<posn ~a ~a>" (posn-record-view r) (posn-record-point r))))

  (record-writer (record-type-descriptor view-record)
    (lambda (v p wr) (fprintf p "#<view ~a>" (view-record-id v))))

  (record-writer (record-type-descriptor cursor-record)
    (lambda (c p wr) (fprintf p "#<cursor>")))

  (restore!)
  (restore-histories!)
  (timers:run-when-idle 1
    (lambda ()
      (when waiting? (forget-waiting!))
      (when history-dirty? (write-histories!))))
  (on-exit write-histories!))

(import %internals)

(define (make buffer)
  (check-main-thread 'views:make)
  (check-live-buffer 'views:make buffer)
  (make-new-view! #f buffer (buffers:name buffer)))

(define (buffer view)
  (check-view 'views:buffer view)
  (bound-buffer view))

(define (set-buffer! view buffer)
  (check-view 'views:set-buffer! view)
  (check-live-buffer 'views:set-buffer! buffer)
  (bound-buffer view)
  (switch-buffer! view buffer))

(define (previous-buffers view)
  (check-view 'views:previous-buffers view)
  (previous-buffers-of view))

(define (previous-buffer! view)
  (check-view 'views:previous-buffer! view)
  (bound-buffer view)
  (previous-buffer-in! view))

(define (next-buffer! view)
  (check-view 'views:next-buffer! view)
  (bound-buffer view)
  (next-buffer-in! view))

(define (replace-buffer! view)
  (check-view 'views:replace-buffer! view)
  (bound-buffer view)
  (replace-buffer-in! view 'bury))

(define (last-point buffer)
  (check-main-thread 'views:last-point)
  (check-live-buffer 'views:last-point buffer)
  (last-point-of buffer))

(define (set-last-point! buffer position)
  (check-main-thread 'views:set-last-point!)
  (check-live-buffer 'views:set-last-point! buffer)
  (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document buffer))))
    (assertion-violation 'views:set-last-point! "not a position in the buffer" position))
  (set-last-point-of! buffer position))

(define (preview-buffer! view buffer)
  (check-view 'views:preview-buffer! view)
  (check-live-buffer 'views:preview-buffer! buffer)
  (bound-buffer view)
  (preview-in! view buffer))

(define (end-preview! view)
  (check-view 'views:end-preview! view)
  (end-preview-in! view))

(define (previewing? view)
  (check-view 'views:previewing? view)
  (previewing-in? view))

(define (drop! view)
  (check-view 'views:drop! view)
  (drop-view! view))

(define (id view)
  (unless (view-record? view)
    (assertion-violation 'views:id "not a view" view))
  (when (view-record-dropped? view)
    (assertion-violation 'views:id "a dropped view" view))
  (view-record-id view))

(define (find id)
  (unless (and (fixnum? id) (fx> id 0))
    (assertion-violation 'views:find "not a view number" id))
  (claim! (find-view id)))

(define (showing buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'views:showing "not a buffer" buffer))
  (check-main-thread 'views:showing)
  (views-showing buffer))

(define (view? v) (view-record? v))

(define-syntax with-view
  (syntax-rules ()
    [(_ view-expr body1 body2 ...) (call-with-view view-expr (lambda () body1 body2 ...))]))

(define (call-with-view view thunk)
  (check-view 'views:call-with-view view)
  (unless (procedure? thunk)
    (assertion-violation 'views:call-with-view "not a procedure" thunk))
  (with-view-bound view (bound-buffer view) thunk))

;; A command that waits outlives the batch it began in, and with it a
;; view that its own click closed.
(define (current)
  (let ([v (current-view)])
    (and v (not (view-record-dropped? v)) v)))

(define (command-view who)
  (unless (symbol? who)
    (assertion-violation 'views:command-view "not a symbol" who))
  (let ([v (current)])
    (unless v
      (assertion-violation who "no view is current"))
    (shown-buffer who v)
    v))

(define (point view)
  (check-view 'views:point view)
  (bound-buffer view)
  (point-of (car (view-record-cursors view))))

(define (set-point! view position)
  (check-view 'views:set-point! view)
  (shown-buffer 'views:set-point! view)
  (check-position 'views:set-point! view position)
  (move-point! view (car (view-record-cursors view)) position)
  (primary-moved! view))

(define (mark view)
  (check-view 'views:mark view)
  (bound-buffer view)
  (mark-of (car (view-record-cursors view))))

(define (set-mark! view position)
  (check-view 'views:set-mark! view)
  (shown-buffer 'views:set-mark! view)
  (when position (check-position 'views:set-mark! view position))
  (let ([c (car (view-record-cursors view))])
    (set-cursor-spots! c (point-of c) position)))

(define (cursors view)
  (check-view 'views:cursors view)
  (bound-buffer view)
  (view-record-cursors view))

(define (add-cursor! view position)
  (check-view 'views:add-cursor! view)
  (shown-buffer 'views:add-cursor! view)
  (check-position 'views:add-cursor! view position)
  (add-cursor-at! view position))

(define (remove-cursor! view cursor)
  (check-view 'views:remove-cursor! view)
  (check-cursor 'views:remove-cursor! cursor)
  (let ([cs (view-record-cursors view)])
    (unless (memq cursor cs)
      (assertion-violation 'views:remove-cursor! "not a cursor of the view" cursor))
    (when (null? (cdr cs))
      (assertion-violation 'views:remove-cursor! "the view's last cursor" cursor))
    (when (eq? cursor (car cs)) (primary-moved! view))
    (view-record-cursors-set! view (remq cursor cs))
    (mark-dirty!)))

(define (cursor-point cursor)
  (check-cursor 'views:cursor-point cursor)
  (bound-buffer (cursor-record-view cursor))
  (point-of cursor))

(define (cursor-mark cursor)
  (check-cursor 'views:cursor-mark cursor)
  (bound-buffer (cursor-record-view cursor))
  (mark-of cursor))

(define (region-ranges view cursor)
  (check-view 'views:region-ranges view)
  (check-cursor 'views:region-ranges cursor)
  (bound-buffer view)
  (let ([p (point-of cursor)] [m (mark-of cursor)])
    (if (and m (not (fx= p m)))
        (list (cons (fxmin p m) (fxmax p m)))
        '())))

(define region-bounds
  (case-lambda
    [(view)
     (check-view 'views:region-bounds view)
     (%region-bounds view (view-record-cursors view))]
    [(view cursor)
     (check-view 'views:region-bounds view)
     (check-cursor 'views:region-bounds cursor)
     (unless (eq? (cursor-record-view cursor) view)
       (assertion-violation 'views:region-bounds "not a cursor of the view" cursor))
     (%region-bounds view (list cursor))]))

(define (%region-bounds view cs)
  (let ([b (bound-buffer view)])
    (if b
        (with-view-bound view b (lambda () (region-ranges-of view (buffers:document b) cs)))
        '())))

(define (set-cursor! cursor point mark)
  (check-cursor 'views:set-cursor! cursor)
  (let ([view (cursor-record-view cursor)])
    (unless (memq cursor (view-record-cursors view))
      (assertion-violation 'views:set-cursor! "not a cursor of the view" cursor))
    (shown-buffer 'views:set-cursor! view)
    (check-position 'views:set-cursor! view point)
    (when mark (check-position 'views:set-cursor! view mark))
    (move-point! view cursor point)
    (set-cursor-spots! cursor (point-of cursor) mark)
    (when (eq? cursor (car (view-record-cursors view))) (primary-moved! view))))

(define (cursor-goal cursor)
  (check-cursor 'views:cursor-goal cursor)
  (cursor-record-goal cursor))

(define (set-cursor-goal! cursor column)
  (check-cursor 'views:set-cursor-goal! cursor)
  (unless (or (not column) (and (fixnum? column) (fx>= column 0)))
    (assertion-violation 'views:set-cursor-goal! "not a column or #f" column))
  (cursor-record-goal-set! cursor column)
  (when column (cursor-record-goal-x-set! cursor #f)))

(define (cursor-goal-x cursor)
  (check-cursor 'views:cursor-goal-x cursor)
  (cursor-record-goal-x cursor))

(define (set-cursor-goal-x! cursor x)
  (check-cursor 'views:set-cursor-goal-x! cursor)
  (unless (or (not x) (and (real? x) (finite? x)))
    (assertion-violation 'views:set-cursor-goal-x! "not a length in pixels or #f" x))
  (cursor-record-goal-x-set! cursor (and x (inexact x)))
  (when x (cursor-record-goal-set! cursor #f)))

(define (cursor-side cursor)
  (check-cursor 'views:cursor-side cursor)
  (cursor-record-side cursor))

(define (row-motion who view count goals)
  (unless (symbol? who)
    (assertion-violation 'views:row-motion "not a name" who))
  (check-view 'views:row-motion view)
  (unless (and (fixnum? count) (not (fx= count 0)))
    (assertion-violation 'views:row-motion "not a count of rows, a fixnum other than 0" count))
  (unless (memq goals '(kept-goals fresh-goals))
    (assertion-violation 'views:row-motion "not kept-goals or fresh-goals" goals))
  (let ([b (shown-buffer 'views:row-motion view)] [c (web:current-client)])
    (and c
         (with-view-bound view b wrap-lines)
         (let ([keep? (eq? goals 'kept-goals)])
           (or (landing-carried view b c count keep?) (move-rows who view b c count keep?))))))

(define (%check-landing who landing)
  (unless (row-landing? landing)
    (assertion-violation who "not a landing" landing)))

(define (landing-position landing)
  (%check-landing 'views:landing-position landing)
  (row-landing-position landing))

(define (landing-side landing)
  (%check-landing 'views:landing-side landing)
  (row-landing-side landing))

(define (landing-goal-x landing)
  (%check-landing 'views:landing-goal-x landing)
  (row-landing-goal-x landing))

(define (set-cursor-side! cursor side)
  (check-cursor 'views:set-cursor-side! cursor)
  (unless (memv side '(1 -1))
    (assertion-violation 'views:set-cursor-side! "not a side, 1 or -1" side))
  (unless (eqv? side (cursor-record-side cursor))
    (cursor-record-side-set! cursor side)
    (mark-dirty!)))

(define (cursor? v) (cursor-record? v))

(define (next-stop view position)
  (check-view 'views:next-stop view)
  (let ([b (shown-buffer 'views:next-stop view)])
    (check-position 'views:next-stop view position)
    (stop-after view b position)))

(define (previous-stop view position)
  (check-view 'views:previous-stop view)
  (let ([b (shown-buffer 'views:previous-stop view)])
    (check-position 'views:previous-stop view position)
    (stop-before view b position)))

(define (edges view client)
  (check-view 'views:edges view)
  (unless (or (not client) (web:client? client))
    (assertion-violation 'views:edges "not a client or #f" client))
  (shown-buffer 'views:edges view)
  (edges-in view client))

(define (edges? v) (view-edges? v))

(define (%check-edges who e)
  (unless (view-edges? e)
    (assertion-violation who "not a view's edges" e)))

(define (edges-start edges)
  (%check-edges 'views:edges-start edges)
  (view-edges-start edges))

(define (edges-end edges)
  (%check-edges 'views:edges-end edges)
  (view-edges-end edges))

(define (edges-first edges)
  (%check-edges 'views:edges-first edges)
  (view-edges-first edges))

(define (edges-last edges)
  (%check-edges 'views:edges-last edges)
  (view-edges-last edges))

(define (edges-across edges)
  (%check-edges 'views:edges-across edges)
  (view-edges-across edges))

;; The page tells nothing while it keeps a view at its end as text comes,
;; so the rows of its edges cannot say this.
(define (edges-at-end? edges)
  (%check-edges 'views:edges-at-end? edges)
  (view-edges-at-end? edges))

(define (foot view)
  (check-view 'views:foot view)
  (foot-position view))

(define (drawn-ranges view)
  (check-view 'views:drawn-ranges view)
  (drawn-ranges-of view))

(define (drawn? buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'views:drawn? "not a buffer" buffer))
  (check-main-thread 'views:drawn?)
  (exists (lambda (v) (pair? (drawn-ranges-of v))) (views-showing buffer)))

(define (gutter-size view client)
  (check-view 'views:gutter-size view)
  (unless (web:client? client)
    (assertion-violation 'views:gutter-size "not a client" client))
  (drawn-gutter-size view client))

(define (watch client asks)
  (unless (web:client? client)
    (assertion-violation 'views:watch "not a client" client))
  (unless (and (list? asks) (for-all pair? asks))
    (assertion-violation 'views:watch "not a list of views, each with its ranges" asks))
  (let loop ([rest asks])
    (unless (null? rest)
      (check-view 'views:watch (caar rest))
      (when (assq (caar rest) (cdr rest))
        (assertion-violation 'views:watch "a view is asked about twice" (caar rest)))
      (let ([ranges (cdar rest)])
        (unless (and (list? ranges)
                     (for-all (lambda (r) (and (pair? r) (fixnum? (car r)) (fixnum? (cdr r)) (fx<= 0 (car r)) (fx< (car r) (cdr r))))
                              ranges))
          (assertion-violation 'views:watch "not a list of ranges, each a start before its end" ranges)))
      (shown-buffer 'views:watch (caar rest))
      (loop (cdr rest))))
  (check-main-thread 'views:watch)
  (watch-in 'views:watch client asks))

(define (body-size view client)
  (check-view 'views:body-size view)
  (unless (web:client? client)
    (assertion-violation 'views:body-size "not a client" client))
  (body-size-in view client))

(define (%place! view position edge count)
  (check-view 'views:place! view)
  (shown-buffer 'views:place! view)
  (check-position 'views:place! view position)
  (unless (memq edge '(start center end))
    (assertion-violation 'views:place! "not an edge" edge))
  (unless (or (not count) (and (fixnum? count) (fx>= count 0)))
    (assertion-violation 'views:place! "not a count of lines or #f" count))
  (place-view! view position edge count))

(define place!
  (case-lambda
    [(view position edge) (%place! view position edge #f)]
    [(view position edge count) (%place! view position edge count)]))

(define (%commanding-client who v)
  (or (web:current-client) (leader-of v) (error who "no page shows the view")))

(define (%commanded who scroll)
  (let ([v (current)])
    (unless v
      (assertion-violation who "no current view"))
    (let ([b (shown-buffer who v)] [c (%commanding-client who v)])
      (scroll v b c (view-client v c)))))

(define (%opposite direction)
  (case direction [(forward) 'backward] [(backward) 'forward] [(left) 'right] [else 'left]))

(define (%way direction amount)
  (cond
    [(not amount) (values direction #f)]
    [(eq? amount '-) (values (%opposite direction) #f)]
    [else (values (if (fx< amount 0) (%opposite direction) direction) (fxabs amount))]))

(define (%paged? who v b direction count)
  (page-view! who v b (%commanding-client who v) direction count))

(define (%scroll who amount direction)
  (let ([v (current)])
    (unless v
      (assertion-violation who "no current view"))
    (let-values ([(direction count) (%way direction amount)])
      (let ([b (shown-buffer who v)] [forward? (memq direction '(forward right))])
        (unless (or (%paged? who v b direction count)
                    (and (memq direction '(forward backward)) (with-view-bound v b page-scroll-to-ends)
                         (page-to-end! v b forward? count)))
          (raise-scroll-limit who forward?))))))

(define (%page! view direction count)
  (check-view 'views:page! view)
  (unless (memq direction '(forward backward left right))
    (assertion-violation 'views:page! "not a direction" direction))
  (unless (or (not count) (fixnum? count))
    (assertion-violation 'views:page! "not a count or #f" count))
  (let-values ([(direction count) (%way direction count)])
    (unless (%paged? 'views:page! view (shown-buffer 'views:page! view) direction count)
      (raise-scroll-limit 'views:page! (memq direction '(forward right))))))

(define page!
  (case-lambda
    [(view direction) (%page! view direction #f)]
    [(view direction count) (%page! view direction count)]))

(define (%amount)
  (let ([p (commands:prefix-argument)])
    (if (eq? p '-) p (and p (commands:prefix-number)))))

(commands:define-command (scroll-up [lines (%amount)])
  "Scrolls the current view forward by its height less views:page-overlap rows, as the browser of the client whose key ran it shows it; by LINES lines, the prefix argument, back when negative; with -, back by a page."
  (%scroll 'views:scroll-up lines 'forward))

(commands:define-command (scroll-down [lines (%amount)])
  "Scrolls the current view back by its height less views:page-overlap rows, as the browser of the client whose key ran it shows it; by LINES lines, the prefix argument, forward when negative; with -, forward by a page."
  (%scroll 'views:scroll-down lines 'backward))

(define (set-text-scale! buffer steps)
  (check-live-buffer 'views:set-text-scale! buffer)
  (unless (or (not steps) (fixnum? steps))
    (assertion-violation 'views:set-text-scale! "not a number of steps or #f" steps))
  ;; Local values rank by owner, so the value is always views' own: one
  ;; set as another plugin, as a restored scale is, could rank above what
  ;; the commands set and hide it.
  (call-as-owner %self
    (lambda ()
      (buffers:with-buffer buffer
        (if steps (options:set-local! text-scale steps) (options:unset-local! text-scale))))))

(define (%check-steps who steps)
  (unless (and (integer? steps) (exact? steps))
    (assertion-violation who "not a whole number of steps" steps)))

(define (%stepped-text-scale who steps)
  (let ([n (+ (text-scale) steps)] [limits (text-scale-limits)])
    (unless (<= (car limits) n (cdr limits))
      (error who (if (> steps 0) "cannot increase the font size any further" "cannot decrease the font size any further")))
    n))

;; A view's own value hides the buffer's in that view, so a step there
;; changes the view's own value, the one the user sees.
(define (%adjust-text-scale! who steps)
  (let* ([v (command-view who)] [b (buffer v)])
    (cond
      [(own-option? v text-scale)
       (if (= steps 0)
           (remove-view-option! v text-scale)
           (replace-own-option! who v text-scale (%stepped-text-scale who steps)))]
      [else
       (set-text-scale! b (and (not (= steps 0)) (%stepped-text-scale who steps)))
       (buffers:with-buffer b (text-scale-adjusted b))])))

(commands:define-command (text-scale-increase [steps (commands:prefix-number)])
  "Makes the current buffer's text STEPS steps of views:text-scale-step larger, the prefix argument, or smaller when STEPS is negative; with 0, takes the buffer's own scale back. In a view with a scale of its own, changes that view's instead. With the repeat plugin, +, = and - then go on, and 0 takes it back."
  (%check-steps 'views:text-scale-increase steps)
  (%adjust-text-scale! 'views:text-scale-increase steps))

(commands:define-command (text-scale-decrease [steps (commands:prefix-number)])
  "Makes the current buffer's text STEPS steps of views:text-scale-step smaller, the prefix argument, or larger when STEPS is negative; with 0, takes the buffer's own scale back. In a view with a scale of its own, changes that view's instead. With the repeat plugin, +, = and - then go on, and 0 takes it back."
  (%check-steps 'views:text-scale-decrease steps)
  (%adjust-text-scale! 'views:text-scale-decrease (- steps)))

(commands:define-command (text-scale-reset)
  "Takes the current buffer's own text scale back, so its text is drawn at the scale views:text-scale has outside it; in a view with a scale of its own, takes that view's back instead."
  (%adjust-text-scale! 'views:text-scale-reset 0))

(define (%wrap-lines-in-current-view buffer)
  (let ([v (current)])
    (if (and v (eq? (bound-buffer v) buffer))
        (call-with-view v wrap-lines)
        (buffers:with-buffer buffer (wrap-lines)))))

(commands:define-command (toggle-wrap-lines [buffer (buffers:current)]
                                            [on? (if (commands:prefix-argument)
                                                     (>= (commands:prefix-number) 1)
                                                     (not (%wrap-lines-in-current-view (buffers:current))))])
  "Sets views:wrap-lines's local value in BUFFER to ON?. Run by a key, ON? is the opposite of the state in the current view; with a prefix argument, it is true when the argument's number is 1 or more."
  (check-live-buffer 'views:toggle-wrap-lines buffer)
  (unless (boolean? on?)
    (assertion-violation 'views:toggle-wrap-lines "not a boolean" on?))
  (buffers:with-buffer buffer (options:set-local! wrap-lines on?))
  (when (eq? (commands:this-command) toggle-wrap-lines)
    (ask:message
      (format "views:wrap-lines ~a in current buffer~a" (if on? "enabled" "disabled")
        (if (eq? (%wrap-lines-in-current-view buffer) on?) "" "; this view keeps its own value")))))

(define (following? view)
  (check-view 'views:following? view)
  (or (view-record-moved? view) (follows-point? view)))

(define (%current who)
  (let ([v (current)])
    (unless v
      (assertion-violation who "no current view"))
    v))

(commands:define-command (recenter-top-bottom [prefix (commands:prefix-argument)])
  "Puts point at the centre of the current view; repeated, at the top, then the bottom. With a number, the prefix argument, puts point on that row, counted from 0 at the top, or from -1 at the bottom when negative, outside the scroll margin; with C-u alone, at the centre."
  (unless (commands:prefix-argument? prefix)
    (assertion-violation 'views:recenter-top-bottom "not a prefix argument" prefix))
  (let ([v (%current 'views:recenter-top-bottom)])
    (recenter! v (shown-buffer 'views:recenter-top-bottom v) (eq? (commands:last-command) recenter-top-bottom) prefix)))

(commands:define-command (move-to-window-line-top-bottom [row (and (commands:prefix-argument) (commands:prefix-number))])
  "Moves point to the start of row ROW of the current view, counted from 0 at the top or from -1 at the bottom; without ROW, of the row at the centre, and repeated, at the top, then the bottom."
  (%commanded 'views:move-to-window-line-top-bottom
    (lambda (v b c cs)
      (move-to-row! 'views:move-to-window-line-top-bottom v b c row (eq? (commands:last-command) move-to-window-line-top-bottom)))))

(commands:define-command (scroll-left [columns (and (commands:prefix-argument) (commands:prefix-number))])
  "Scrolls the current view's lines left by its width less two columns, as the browser of the client whose key ran it shows them, where lines do not wrap; by COLUMNS columns, the prefix argument, right when negative."
  (%scroll 'views:scroll-left columns 'right))

(commands:define-command (scroll-right [columns (and (commands:prefix-argument) (commands:prefix-number))])
  "Scrolls the current view's lines right by its width less two columns, as the browser of the client whose key ran it shows them, where lines do not wrap; by COLUMNS columns, the prefix argument, left when negative."
  (%scroll 'views:scroll-right columns 'left))

(define (%new-fold who view start end label maker)
  (check-view who view)
  (let ([b (shown-buffer who view)])
    (check-position who view start)
    (check-position who view end)
    (unless (fx<= start end)
      (assertion-violation who "the start is after the end" start end))
    (unless (or (not label) (string? label))
      (assertion-violation who "neither a label nor #f" label))
    (unless (plain-data:plain-data? maker)
      (assertion-violation who "a maker is not plain data" maker))
    (%make-fold b (make-spot b start #t) (make-spot b end #f) label maker)))

(define make-fold
  (case-lambda
    [(view start end) (%new-fold 'views:make-fold view start end #f #f)]
    [(view start end label) (%new-fold 'views:make-fold view start end label #f)]
    [(view start end label maker) (%new-fold 'views:make-fold view start end label maker)]))

(define fold!
  (case-lambda
    [(view start end) (fold! view start end #f #f)]
    [(view start end label) (fold! view start end label #f)]
    [(view start end label maker)
     (replace-folds-in! view '() (list (%new-fold 'views:fold! view start end label maker)))]))

(define (%check-fold who f) (unless (%fold? f) (assertion-violation who "not a fold" f)))

(define (fold? x) (%fold? x))

(define (fold-start f) (%check-fold 'views:fold-start f) (fold-from f))

(define (fold-end f) (%check-fold 'views:fold-end f) (fold-to f))

(define (fold-label f) (%check-fold 'views:fold-label f) (%fold-label f))

(define (fold-maker f) (%check-fold 'views:fold-maker f) (%fold-maker f))

(define (folds view)
  (check-view 'views:folds view)
  (shown-buffer 'views:folds view)
  (live-folds view))

;; A fold made for another buffer is left out, since a caller such as a
;; search keeps the folds it opened while its view may turn to another.
(define (replace-folds! view removed added)
  (check-view 'views:replace-folds! view)
  (let ([b (shown-buffer 'views:replace-folds! view)])
    (unless (and (list? removed) (for-all %fold? removed))
      (assertion-violation 'views:replace-folds! "not a list of folds" removed))
    (unless (and (list? added) (for-all %fold? added))
      (assertion-violation 'views:replace-folds! "not a list of folds" added))
    (replace-folds-in! view removed (filter (lambda (f) (eq? (%fold-buffer f) b)) added))))

(define (unfold! view position)
  (check-view 'views:unfold! view)
  (shown-buffer 'views:unfold! view)
  (check-position 'views:unfold! view position)
  (let ([opened (filter (lambda (f) (fx<= (fold-from f) position (fold-to f))) (live-folds view))])
    (replace-folds-in! view opened '())
    opened))

(define (folds-at view position)
  (check-view 'views:folds-at view)
  (shown-buffer 'views:folds-at view)
  (check-position 'views:folds-at view position)
  (map (lambda (r) (cons (car r) (cdr r))) (folds-holding view position)))

(define (folded? view position)
  (check-view 'views:folded? view)
  (shown-buffer 'views:folded? view)
  (check-position 'views:folded? view position)
  (pair? (folds-holding view position)))

(define (reveal! view start end)
  (check-view 'views:reveal! view)
  (let ([b (shown-buffer 'views:reveal! view)])
    (check-position 'views:reveal! view start)
    (check-position 'views:reveal! view end)
    (unless (fx<= start end)
      (assertion-violation 'views:reveal! "the start is after the end" start end))
    (tell-opened! view b
      (open-folds! view (lambda (f)
                          (let ([a (fold-from f)] [z (fold-to f)])
                            (if (fx= start end) (fx< a start z) (and (fx< a end) (fx< start z)))))))))

(commands:define-command (open-fold [event (keys:command-event)])
  "Opens the folds that hide the place clicked, a click on a fold's … or label, and tells views:fold-opened of each."
  (let* ([posn (keys:event-start event)] [view (posn-view posn)] [p (posn-point posn)])
    (when (and view p (folded? view p))
      (reveal! view p (fx+ p 1)))))

;; For a change to the text from START to END that leaves what it is in, as
;; one to its case or what is typed over it: these hold no markup the user
;; cannot see but that of an element that lies between the two.
(define (shown-ranges view start end)
  (check-view 'views:shown-ranges view)
  (let ([b (shown-buffer 'views:shown-ranges view)])
    (%check-range 'views:shown-ranges view start end)
    (ranges-seen view b start end #f)))

;; For a deletion or a copy of the text from START to END. An element all
;; of whose text goes would leave symbols around nothing, so it goes whole,
;; and the first or the last of these may reach past START or END.
(define (taken-ranges view start end)
  (check-view 'views:taken-ranges view)
  (let ([b (shown-buffer 'views:taken-ranges view)])
    (%check-range 'views:taken-ranges view start end)
    (ranges-seen view b start end #t)))

;; What separates the text of each of RANGES, as taken-ranges gives them,
;; from the next one's once it is text by itself: strings, one fewer than
;; the ranges.
(define (range-breaks view ranges)
  (check-view 'views:range-breaks view)
  (let ([b (shown-buffer 'views:range-breaks view)])
    (for-each (lambda (r) (%check-range 'views:range-breaks view (car r) (cdr r))) ranges)
    (breaks-between view b ranges)))

;; A page tells each step of a selection a finger makes and not that the
;; finger is gone, so markup keeps from showing or hiding under it as under
;; a held button, until the region THUNK leaves in VIEW is changed.
(define (call-selecting-by-finger view thunk)
  (check-view 'views:call-selecting-by-finger view)
  (unless (procedure? thunk)
    (assertion-violation 'views:call-selecting-by-finger "not a procedure" thunk))
  (select-by-finger! view thunk))

;; Whether VIEW may leave out any markup of its buffer.
(define (hides-any-markup? view)
  (check-view 'views:hides-any-markup? view)
  (hides-markup? view (shown-buffer 'views:hides-any-markup? view)))

(define (hidden-ranges view start end)
  (check-view 'views:hidden-ranges view)
  (let ([b (shown-buffer 'views:hidden-ranges view)])
    (%check-range 'views:hidden-ranges view start end)
    (append (map hidden-ends (remp hidden-range-lines? (hidden-markup view b start end))) (unseen-in-lines view b start end))))

(define (unseen-ranges view start end)
  (check-view 'views:unseen-ranges view)
  (let ([b (shown-buffer 'views:unseen-ranges view)])
    (%check-range 'views:unseen-ranges view start end)
    (append (map hidden-ends (unseen-markup view b start end)) (unseen-in-lines view b start end))))

;; A match a search or a replacement is at is what the user looks at, and
;; the cursor may lie at an end of it where its element hides its markup.
(define set-shown-markup!
  (case-lambda
    [(view)
     (check-view 'views:set-shown-markup! view)
     (set-markup-range! view #f #f)]
    [(view start end)
     (check-view 'views:set-shown-markup! view)
     (shown-buffer 'views:set-shown-markup! view)
     (%check-range 'views:set-shown-markup! view start end)
     (set-markup-range! view start end)]))

(define (%check-range who view start end)
  (check-position who view start)
  (check-position who view end)
  (unless (fx<= start end)
    (assertion-violation who "the start is after the end" start end)))

(define (narrow! view start end)
  (check-view 'views:narrow! view)
  (shown-buffer 'views:narrow! view)
  (check-position 'views:narrow! view start)
  (check-position 'views:narrow! view end)
  (unless (fx<= start end)
    (assertion-violation 'views:narrow! "the start is after the end" start end))
  (narrow-view! view start end))

(define (widen! view)
  (check-view 'views:widen! view)
  (widen-view! view))

(define (bounds view)
  (check-view 'views:bounds view)
  (bound-buffer view)
  (bounds-of view))

(define (set-option! view option v)
  (check-view 'views:set-option! view)
  (check-option 'views:set-option! option)
  (set-view-option! 'views:set-option! view option v (current-owner) #f))

(define (set-option-in-buffer! view option v)
  (check-view 'views:set-option-in-buffer! view)
  (check-option 'views:set-option-in-buffer! option)
  (set-view-option! 'views:set-option-in-buffer! view option v (current-owner) (shown-buffer 'views:set-option-in-buffer! view)))

(define (remove-option! view option)
  (check-view 'views:remove-option! view)
  (check-option 'views:remove-option! option)
  (remove-view-option! view option))

(define (copy-state! from to)
  (check-view 'views:copy-state! from)
  (check-view 'views:copy-state! to)
  (let ([b (bound-buffer from)])
    (unless (and b (eq? b (bound-buffer to)))
      (assertion-violation 'views:copy-state! "the views show different buffers" from to))
    (copy-state-in! from to)))

(define (node-state view node default)
  (check-view 'views:node-state view)
  (check-node 'views:node-state node)
  (let-values ([(b at entry) (state-entry view node)])
    (if entry (cdr entry) default)))

(define (set-node-state! view node v)
  (check-view 'views:set-node-state! view)
  (check-node 'views:set-node-state! node)
  (let-values ([(b at entry) (state-entry view node)])
    (if entry
        (set-cdr! entry v)
        (view-record-states-set! view (cons (cons (buffers:anchor b at) v) (view-record-states view))))))

(define (%drawn-for)
  (let ([ctx (current-context)]) (and ctx (context-client ctx))))

(define (%draw-view-atom node view)
  (let ([inner (atom-view-of node (bound-buffer view))])
    (if (drawing? inner) '() (draw inner (%drawn-for)))))

(buffers:define-kind view (content atom) (draw %draw-view-atom))

(define (atom-view node)
  (check-main-thread 'views:atom-view)
  (check-node 'views:atom-view node)
  (atom-view-of node #f))

(define (draw-text view text spans)
  (check-view 'views:draw-text view)
  (unless (string? text)
    (assertion-violation 'views:draw-text "not a string" text))
  (unless (and (list? spans)
               (for-all (lambda (s) (and (list? s) (fx= (length s) 3) (fixnum? (car s)) (fixnum? (cadr s))
                                         (fx<= 0 (car s) (cadr s) (string-length text))))
                        spans))
    (assertion-violation 'views:draw-text "not a list of spans in the text" spans))
  (let ([client (%drawn-for)])
    (with-view-bound view (bound-buffer view) (lambda () (text-spans-html view client text spans)))))

(define (draw view client)
  (check-view 'views:draw view)
  (unless (or (not client) (web:client? client))
    (assertion-violation 'views:draw "not a client or #f" client))
  (draw-view view client))

(define draw-children
  (case-lambda
    [(view node) (draw-children view node #f)]
    [(view node wrap)
     (check-view 'views:draw-children view)
     (check-node 'views:draw-children node)
     (unless (or (not wrap) (procedure? wrap))
       (assertion-violation 'views:draw-children "not a procedure" wrap))
     (let ([ctx (current-context)])
       (if (and ctx (eq? (context-view ctx) view))
           (children-html ctx node (in-line?) wrap)
           (let ([b (bound-buffer view)])
             (if b
                 (children-html (make-context view b (buffers:document b) (%drawn-for)) node #f wrap)
                 '()))))]))

(define draw-element
  (case-lambda
    [(view node tag attributes) (draw-element view node tag attributes (lambda () (draw-children view node)))]
    [(view node tag attributes draw-content)
     (check-view 'views:draw-element view)
     (check-node 'views:draw-element node)
     (unless (procedure? draw-content)
       (assertion-violation 'views:draw-element "not a procedure" draw-content))
     (own-element node tag attributes draw-content)]))

(define (keymaps view)
  (check-view 'views:keymaps view)
  (let ([b (bound-buffer view)])
    (if b (keymaps-at view b (point-of (car (view-record-cursors view))) 0) '())))

(define (describe-line node view)
  (check-view 'views:describe-line view)
  (check-node 'views:describe-line node)
  (let* ([doc (buffers:document (shown-buffer 'views:describe-line view))] [p (point-of (car (view-record-cursors view)))]
         [start (document:node-start node)] [line (document:line doc p)]
         [lines (fx+ (fx- line (document:line doc start)) 1)])
    (if (column-number)
        (let ([chars (document:unit characters)])
          (format "~a:~a" lines
            (fx- (document:offset doc p chars)
                 (document:offset doc (if (fx= lines 1) start (document:line-start doc line)) chars))))
        (format "L~a" lines))))

(define (%describer kind)
  (let loop ([es (tables:entries position-describers)])
    (cond
      [(null? es) #f]
      [(eq? (buffers:constructor-kind (caar es)) kind) (cdar es)]
      [else (loop (cdr es))])))

(define (describe-at-point view)
  (check-view 'views:describe-at-point view)
  (let ([b (bound-buffer view)])
    (and b
         (let* ([doc (buffers:document b)] [p (point-of (car (view-record-cursors view)))]
                [t (document:token doc p)]
                [atom (and (document:node? t) (document:atom? t) t)])
           (let loop ([n (or atom (document:enclosing doc p))])
             (cond
               [(not n) (call-with-view view (lambda () (describe-line (document:token doc 0) view)))]
               [(let ([kind (buffers:kind (document:node-kind n))]) (and kind (%describer kind)))
                => (lambda (describe) (call-with-view view (lambda () (describe n view))))]
               [else (loop (document:enclosing doc (document:node-start n)))]))))))

(options:define-option position-description describe-at-point (lambda (v) (or (not v) (procedure? v)))
  "A procedure of a view that returns what describes where its primary point is, or #f to show none.")

(define (%view-facts client item) (view-facts client item) (void))

(define (%unclaimed-answer client item)
  (unless (bare-answer? item)
    (view-facts client item)))

(define (%send-screen send client screen title)
  (send client screen title)
  (skip-undrawn-questions! client))

(define (%pointer-item client item) (pointer-item client item))

(define (%posn-keymaps client posn) (if posn (posn-keymaps posn) '()))

(define (%marked-keymaps client posn)
  (if (posn-record? posn) (posn-record-keymaps posn) '()))

(define (%check-mark-name who name)
  (unless (and (string? name) (fx> (string-length name) 0)
               (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_ #\. #\: #\/)))) (string->list name)))
    (assertion-violation who "not a name of letters, digits, hyphens, underscores, dots, colons and slashes" name)))

;; read-marks splits a mark at each space, so this is the one place that
;; puts its words together.
(define (%mark . words)
  (let ([words (filter values words)])
    (fold-left (lambda (mark word) (string-append mark " " word)) (car words) (cdr words))))

;; A keymap's mark leads with a letter and its number, so no position's
;; mark, which is a letter and digits alone, holds a word a stylesheet
;; selects on.
(define (%keymap-mark who keymap part)
  (unless (tables:table? keymap)
    (assertion-violation who "not a keymap" keymap))
  (when part (%check-mark-name who part))
  (check-main-thread who)
  (keymap-mark-text keymap part))

(define keymap-mark
  (case-lambda
    [(keymap) (%keymap-mark 'views:keymap-mark keymap #f)]
    [(keymap part) (%keymap-mark 'views:keymap-mark keymap part)]))

;; A grid's mark is its keymap's with the modifier that gives the mouse
;; back from the grid and its size in cells: a press inside it tells the
;; cell it is in.
(define (grid-mark keymap release columns rows)
  (unless (memq release '(#f control meta shift super))
    (assertion-violation 'views:grid-mark "not a modifier or #f" release))
  (unless (and (fixnum? columns) (fx> columns 0) (fixnum? rows) (fx> rows 0))
    (assertion-violation 'views:grid-mark "not a positive count of columns and of rows" columns rows))
  (%mark (%keymap-mark 'views:grid-mark keymap #f)
         "grid"
         (case release
           [(control) "release-control"]
           [(meta) "release-alt"]
           [(shift) "release-shift"]
           [(super) "release-super"]
           [else #f])
         (string-append "cells-" (number->string columns) "x" (number->string rows))))

(define (view-mark view)
  (check-view 'views:view-mark view)
  (view-mark-text view))

(define (%input-position who view item endpoint end? gone stopless)
  (check-view who view)
  (unless (and (list? item) (for-all pair? item))
    (assertion-violation who "not an item" item))
  (let ([p (input-endpoint view (web:current-client) (cdr (or (assoc "view" item) '(#f . #f))) endpoint end? gone
             (or stopless (lambda (b lo hi p) (gone "it names no place a cursor stands"))))])
    (if (string? p)
        (web:refuse-input who p)
        p)))

;; The end of a range keeps to the text before it, so a range never takes
;; in text taken out after it was named.
(define (input-position view item endpoint end?)
  (unless (boolean? end?)
    (assertion-violation 'views:input-position "not a boolean" end?))
  (%input-position 'views:input-position view item endpoint end? values #f))

;; A key typed behind a command runs where that command left point, so
;; text typed at a caret whose place went meanwhile goes there too, but
;; not into another buffer, which the user has not seen.
(define (typed-position view item endpoint)
  (%input-position 'views:typed-position view item endpoint #f (lambda (why) (point view)) #f))

;; A finger puts the browser's caret in any text it taps, and a refusal
;; would drop what is typed next.
(define (selected-position view item endpoint)
  "Returns the position a page's moved selection names, as views:input-position does, except that a place where no cursor stands gives the nearest where one does, as a press there."
  (%input-position 'views:selected-position view item endpoint #f values stop-within))

;; Asked only of a command in the previews table, or in the place of
;; REPLACED, one in it, where keys:remap! put it there.
(define (preview-kind view key command replaced)
  (check-view 'views:preview-kind view)
  (unless (string? key)
    (assertion-violation 'views:preview-kind "not a key" key))
  (unless (commands:command? command)
    (assertion-violation 'views:preview-kind "not a command" command))
  (unless (or (not replaced) (commands:command? replaced))
    (assertion-violation 'views:preview-kind "neither a command nor #f" replaced))
  (listed-preview-kind command replaced))

;; Nothing here: what a kind needs beyond the rows, as a mode's word
;; characters, is known to the plugin whose commands the kind shows,
;; which advises this.
(define (preview-data view)
  (check-view 'views:preview-data view)
  '())

;; Nothing here: what a cursor's motion keeps, as its goal, is known to
;; the plugin whose commands move it, which advises this.
(define (preview-cursor view cursor)
  (check-view 'views:preview-cursor view)
  (check-cursor 'views:preview-cursor cursor)
  '())

;; Off here: what a key runs is known to the plugins that bind keys,
;; which advise it.
(define (input-state view client)
  (check-view 'views:input-state view)
  (unless (web:client? client)
    (assertion-violation 'views:input-state "not a client" client))
  'off)

(define (%check-mark-position who position)
  (unless (and (fixnum? position) (fx>= position 0))
    (assertion-violation who "not a position" position)))

(define position-mark
  (case-lambda
    [(position)
     (%check-mark-position 'views:position-mark position)
     (token-mark position)]
    [(position keymap) (position-mark position keymap #f)]
    [(position keymap part)
     (%check-mark-position 'views:position-mark position)
     (%mark (%keymap-mark 'views:position-mark keymap part) (token-mark position))]))

;; So that what a datum draws may be marked with places in the text it
;; stands for.
(define (datum-position) (drawn-datum-position))

;; For text drawn as it is written: a press on it names the character it
;; is on, where one on position-mark's element names the element's start.
(define (text-position-mark position)
  (%check-mark-position 'views:text-position-mark position)
  (text-mark position))

(define (shown-count view)
  (check-view 'views:shown-count view)
  (view-record-shown-count view))

(define (%check-posn who posn)
  (unless (posn-record? posn)
    (assertion-violation who "not a position of a mouse key" posn)))

(define %make-posn
  (case-lambda
    [(view position) (%make-posn view position #f '() #f #f #f)]
    [(view position node keymaps column row) (%make-posn view position node keymaps column row #f)]
    [(view position node keymaps column row part)
     (check-view 'views:%make-posn view)
     (make-posn-record (view-record-id view) position node keymaps column row part)]))

(define (posn-view posn)
  (%check-posn 'views:posn-view posn)
  (find-view (posn-record-view posn)))

(define (posn-point posn)
  (%check-posn 'views:posn-point posn)
  (posn-record-point posn))

(define (posn-node posn)
  (%check-posn 'views:posn-node posn)
  (posn-record-node posn))

(define (posn-cell posn)
  (%check-posn 'views:posn-cell posn)
  (values (posn-record-column posn) (posn-record-row posn)))

(define (posn-part posn)
  (%check-posn 'views:posn-part posn)
  (posn-record-part posn))

(define (posn-window posn)
  "Returns the pointer's place in the window as (x . y) in CSS pixels, or #f when no page told one."
  (%check-posn 'views:posn-window posn)
  (posn-record-window posn))

(define (item-posn item)
  (check-main-thread 'views:item-posn)
  (posn-of-item item))

(define (%check-anchor who a)
  (unless (anchor-record? a)
    (assertion-violation who "not an anchor" a))
  (when (anchor-record-gone? a)
    (assertion-violation who "a removed anchor" a))
  (check-main-thread who))

(define (add-anchor! view position)
  (check-view 'views:add-anchor! view)
  (let ([b (shown-buffer 'views:add-anchor! view)])
    (check-position 'views:add-anchor! view position)
    (new-anchor! view b position)))

(define (anchor? v) (anchor-record? v))

(define (anchor-id anchor)
  (%check-anchor 'views:anchor-id anchor)
  (anchor-record-id anchor))

(define (anchor-view anchor)
  (%check-anchor 'views:anchor-view anchor)
  (anchor-record-view anchor))

(define (anchor-position anchor)
  (%check-anchor 'views:anchor-position anchor)
  (spot-position (anchor-record-spot anchor)))

(define (move-anchor! anchor position)
  (%check-anchor 'views:move-anchor! anchor)
  (check-position 'views:move-anchor! (anchor-record-view anchor) position)
  (buffers:set-anchor! (anchor-record-spot anchor) position)
  (mark-dirty!))

(define (remove-anchor! anchor)
  (unless (anchor-record? anchor)
    (assertion-violation 'views:remove-anchor! "not an anchor" anchor))
  (check-main-thread 'views:remove-anchor!)
  (forget-anchor! anchor))

(define (find-anchor id)
  (unless (fixnum? id)
    (assertion-violation 'views:find-anchor "not an anchor number" id))
  (check-main-thread 'views:find-anchor)
  (anchor-of-id id))

(define (anchor-drawn? anchor client)
  (%check-anchor 'views:anchor-drawn? anchor)
  (unless (web:client? client)
    (assertion-violation 'views:anchor-drawn? "not a client" client))
  (anchor-drawn-for? anchor client))

(tables:set! span-properties 'face face-attributes)
(tables:set! span-properties 'title title-attributes)
(tables:set! span-properties 'tuna-range range-attributes)
(tables:set! web:scripts 'views "views/scroller.js")
(tables:set! web:scripts 'views-spot "views/spot.js")
(tables:set! web:scripts 'views-marks "views/marks.js")
(tables:set! web:scripts 'views-rows "views/rows.js")
(tables:set! web:scripts 'views-layer "views/layer.js")
(tables:set! web:scripts 'views-input "views/input.js")
(tables:set! web:scripts 'views-previews "views/previews.js")
;; It takes the place of what types, where nothing is typed.
(tables:set! previews keys:undefined #f)
(for-each (lambda (event) (tables:set! web:page-attributes (string-append "data-on:" event) "@tunaPointer(evt)"))
          '("mousedown__window" "mouseup__window" "mousemove__window__throttle.32ms.trailing"
            "pointerdown__window" "pointerup__window" "pointercancel__window" "contextmenu__window"))
;; Captured are a key, which keys posts at the window, and an item, which
;; the body posts: each has to be seen before that. Datastar documents
;; __capture for built-in events alone, and passes it on for an item too.
(for-each (lambda (event) (tables:set! web:page-attributes (string-append "data-on:" event) "@tunaInput(evt)"))
          '("selectionchange__document" "keydown__document__capture" "keyup__document__capture" "beforeinput" "input"
            "compositionstart" "compositionend" "tuna-post__document__capture"))
(tables:set! web:stylesheets 'views "views/views.css")
(tables:set! web:input-handlers "view" %view-facts)
(tables:set! web:unclaimed-answers "view" %unclaimed-answer)
(advice-add! web:send-screen! %send-screen)
(tables:set! web:input-handlers "pointer" %pointer-item)
(hooks:add! keys:find-keymaps %posn-keymaps)
;; The keymaps marked around the element clicked come before every other
;; keymap at the position.
(hooks:add! keys:find-keymaps %marked-keymaps -100)
(hooks:add! web:client-removed forget-client!)
(keys:bind! fold-keymap "<mouse-1>" open-fold)
(keys:bind! keys:global "C-v" scroll-up)
(keys:bind! keys:global "<next>" scroll-up)
(keys:bind! keys:global "M-v" scroll-down)
(keys:bind! keys:global "<prior>" scroll-down)
(keys:bind! keys:global "C-l" recenter-top-bottom)
(keys:bind! keys:global "M-r" move-to-window-line-top-bottom)
(keys:bind! keys:global "C-x <" scroll-left)
(keys:bind! keys:global "C-x >" scroll-right)
(keys:bind! keys:global "C-x C-+" text-scale-increase)
(keys:bind! keys:global "C-x C-=" text-scale-increase)
(keys:bind! keys:global "C-x C--" text-scale-decrease)
(keys:bind! keys:global "C-x C-0" text-scale-reset)
(keys:bind! keys:global "C-x x t" toggle-wrap-lines)
(for-each (lambda (key) (keys:bind! text-scale-keymap key text-scale-increase)) '("+" "=" "C-+" "C-="))
(for-each (lambda (key) (keys:bind! text-scale-keymap key text-scale-decrease)) '("-" "C--"))
(for-each (lambda (key) (keys:bind! text-scale-keymap key text-scale-reset)) '("0" "C-0"))
(tables:set! keys:repeat-keymaps text-scale-keymap)
(hooks:add! buffers:after-edit note-edit)
(hooks:add! buffers:after-edit note-receipt)
(hooks:add! buffers:killed note-kill)
(hooks:add! buffers:promise-withdrawn note-withdrawn)
(advice-add! batch-ended after-batch)
(advice-add! plugins:configuration-loaded drop-unclaimed)

(tables:set! commands:command-modes open-fold '())
