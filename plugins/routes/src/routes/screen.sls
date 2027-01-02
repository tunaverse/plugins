#!tuna
(plugin (routes screen))
(import (brouter) (activities text) (only (routes figures) slope-band))

(define (%get alist key) (cdr (assq key alist)))

;;; Texts

(define (length-text metres)
  "Returns METRES as a length the user reads: where it is short, in tens of the small unit."
  (if (< metres (* 0.1 (activities/text:length-metres)))
      (let ([n (/ metres (activities/text:height-metres))])
        ;; No map or route is true to a foot, and a short length is not none.
        (format "~a ~a" (activities/text:count (if (> n 0) (max 10 (* 10 (round (/ n 10)))) 0)) (activities/text:height-unit)))
      (format "~a ~a" (distance-number metres) (activities/text:length-unit))))

(define (distance-number metres)
  (let ([n (/ metres (activities/text:length-metres))])
    (if (>= n 100) (activities/text:count n) (format "~,1f" (inexact n)))))

(define (height-number metres) (activities/text:height-text metres))

(define (clock seconds)
  (let ([minutes (div (exact (floor seconds)) 60)])
    (format "~d:~2,'0d" (div minutes 60) (mod minutes 60))))

(define (speed-text kmh)
  (format "~,1f ~a" (inexact (/ (* kmh 1000) (activities/text:length-metres)))
    (if (= (activities/text:length-metres) 1000.0) "km/h" "mph")))

(define sport-labels
  '((hiking . "Hiking") (running . "Running") (cycling . "Cycling") (road . "Road") (gravel . "Gravel")
    (mtb . "Mountain bike") (hand . "Drawn by hand")))

(define (sport-label sport) (%get sport-labels sport))

(define avoid-labels '((main-roads . "Main roads") (hills . "Hills") (steps . "Steps") (ferries . "Ferries")))

(define (preference-summary sport preferences)
  "Returns in words how ways are chosen."
  (if (eq? sport 'hand)
      "Straight lines"
      (string-append
        (if (eq? (%get preferences 'way) 'shortest) "Shortest way" "Best way")
        (case sport
          [(hiking) (format ", trails up to T~a" (%get preferences 'trail))]
          [else (case (%get preferences 'surface) [(paved) ", paved"] [(unpaved) ", unpaved"] [else ", any surface"])])
        (if (%get preferences 'signed) ", signed routes first" "")
        (let ([avoid (%get preferences 'avoid)])
          (if (null? avoid)
              ""
              (let ([words (map (lambda (a) (string-downcase (%get avoid-labels a))) avoid)])
                (string-append ", avoiding "
                  (let join ([words words])
                    (cond [(null? (cdr words)) (car words)]
                          [(null? (cddr words)) (string-append (car words) " and " (cadr words))]
                          [else (string-append (car words) ", " (join (cdr words)))])))))))))

;;; Kinds, and the hue of each

(define colours '((slope . "Slope") (surface . "Surface") (way . "Way type") (grade . "Trail grade")))

(define (colours-of sport)
  "Returns the ways the line of SPORT can be coloured."
  (if (memq sport '(hiking running mtb)) colours (list-head colours 3)))

(define %hues
  '((slope ("Under 3%" . green) ("3 to 6%" . lime) ("6 to 10%" . amber) ("10 to 15%" . orange) ("15 to 25%" . red)
      ("Over 25%" . purple) ("Unknown" . none))
    (surface ("Paved" . gray) ("Paving stones" . cyan) ("Compacted" . teal) ("Gravel" . amber) ("Unpaved" . orange)
      ("Earth or sand" . brown) ("Rock" . purple) ("Boards" . pink) ("Unknown" . none))
    (way ("Path" . green) ("Track" . brown) ("Cycleway" . blue) ("Footway" . cyan) ("Steps" . purple) ("Quiet road" . gray)
      ("Road" . amber) ("Main road" . red) ("Ferry" . indigo) ("Unknown" . none))
    (grade ("T1" . yellow) ("T2" . amber) ("T3" . red) ("T4" . purple) ("T5" . purple) ("T6" . purple)
      ("S0" . yellow) ("S1" . amber) ("S2" . red) ("S3" . purple) ("S4" . purple) ("S5" . purple) ("S6" . purple)
      ("Not graded" . none))))

(define (hues colour)
  "Returns the kinds of COLOUR and the hue of each, as map:set-kinds! takes them."
  (%get %hues colour))

(define (hue-of colour kind) (cdr (assoc kind (hues colour))))

(define %grade-words
  '(("T1" . "easy") ("T2" . "mountain path") ("T3" . "steep, hands at times") ("T4" . "alpine") ("T5" . "alpine")
    ("T6" . "alpine")))

(define (length-rows colour figures)
  "Returns for each kind of COLOUR that the route has, its name, the words that explain it, its hue, its length in metres, the length's text and its share of the whole as a text."
  (let* ([lengths (%get figures colour)]
         [whole (fold-left (lambda (sum e) (+ sum (cdr e))) 0.0 lengths)])
    (map (lambda (entry)
           (let ([name (car entry)] [m (cdr entry)])
             (list name (cond [(assoc name %grade-words) => cdr] [else #f]) (hue-of colour name) m (length-text m)
               (let ([share (if (> whole 0) (exact (round (* 100 (/ m whole)))) 0)])
                 (if (= share 0) "<1%" (format "~a%" share))))))
      lengths)))

;;; The line, sample by sample

(define-record-type line
  (sealed #t)
  (fields colour total samples kept kinds xs runs stretches starts))

(define (make-route-line colour profile points stretches)
  "Works out where each sample of PROFILE stands along the route, and where each point does, and what each sample is by COLOUR. A stretch with no way takes no length; one being worked out takes that of its straight line, so that the profile does not close up and open again."
  (let* ([column (lambda (name) (%get profile name))]
         [distance (column 'distance)] [stretch (column 'stretch)] [run (column 'run)]
         [n (vector-length distance)]
         [kinds (if (eq? colour 'slope) (vector-map slope-band (column 'slope)) (column colour))]
         [lengths (map (lambda (s i)
                         (case (%get s 'state)
                           [(done) (%get s 'length)]
                           [(working) (brouter:distance (%get (list-ref points i) 'position) (%get (list-ref points (+ i 1)) 'position))]
                           [else 0.0]))
                    stretches (iota (length stretches)))]
         [starts (fold-left (lambda (starts metres) (cons (+ (car starts) metres) starts)) '(0.0) lengths)]
         ;; What the stretches being worked out add before each stretch to
         ;; what the samples count.
         [waited (let loop ([stretches stretches] [lengths lengths] [sum 0.0] [out '()])
                   (if (null? stretches)
                       (list->vector (reverse (cons sum out)))
                       (loop (cdr stretches) (cdr lengths)
                         (if (eq? (%get (car stretches) 'state) 'working) (+ sum (car lengths)) sum)
                         (cons sum out))))]
         [total (max 1.0 (car starts))]
         [xs (let ([v (make-vector n 0.0)])
               (do ([k 0 (+ k 1)]) ((= k n) v)
                 (vector-set! v k (+ (vector-ref distance k) (vector-ref waited (vector-ref stretch k))))))]
         ;; Thinned to what a picture a thousand units wide shows.
         [kept (let loop ([k 0] [last #f] [out '()])
                 (if (= k n)
                     (list->vector (reverse out))
                     (let ([keep? (or (not last)
                                      (= k (- n 1))
                                      (not (= (vector-ref run k) (vector-ref run last)))
                                      (not (= (vector-ref run k) (vector-ref run (min (- n 1) (+ k 1)))))
                                      (not (equal? (vector-ref kinds k) (vector-ref kinds last)))
                                      (not (= (vector-ref stretch k) (vector-ref stretch (min (- n 1) (+ k 1)))))
                                      (> (- (vector-ref xs k) (vector-ref xs last)) (/ total 1000)))])
                       (loop (+ k 1) (if keep? k last) (if keep? (cons k out) out)))))])
    (make-line colour total profile kept kinds xs run stretches (reverse starts))))

(define (%sample line k name) (vector-ref (%get (line-samples line) name) k))

(define (%x line k) (/ (* 1000 (vector-ref (line-xs line) k)) (line-total line)))

(define (map-lines line points)
  "Returns the lines of the map: for each stretch, or run of one kind in a stretch, a list of the indices of the points it joins, its kind, waiting or failed, its places, and the samples they are, or #f."
  (let* ([kept (line-kept line)] [count (vector-length kept)]
         [place (lambda (k) (cons (%sample line k 'longitude) (%sample line k 'latitude)))]
         [runs (let loop ([i 1] [out '()])
                 (if (>= i count)
                     (reverse out)
                     (let ([a (vector-ref kept (- i 1))] [b (vector-ref kept i)])
                       (if (not (= (%sample line a 'run) (%sample line b 'run)))
                           (loop (+ i 1) out)
                           (let* ([s (%sample line b 'stretch)] [kind (vector-ref (line-kinds line) b)])
                             (if (and (pair? out) (= (car (car out)) s) (equal? (cadr (car out)) kind))
                                 (loop (+ i 1)
                                   (cons (list s kind (cons (- i 1) (caddr (car out)))) (cdr out)))
                                 (loop (+ i 1) (cons (list s kind (list (- i 1))) out))))))))]
         ;; Each run holds the indices into kept of the first end of its
         ;; segments, last first; its places add the end of the last.
         [done (map (lambda (r)
                      (let* ([firsts (reverse (caddr r))]
                             [samples (append (map (lambda (i) (vector-ref kept i)) firsts)
                                        (list (vector-ref kept (+ 1 (car (caddr r))))))])
                        (list (car r) (+ (car r) 1) (cadr r) (map place samples)
                          samples)))
                 runs)]
         [missing (filter values
                    (map (lambda (s i)
                           (and (not (eq? (%get s 'state) 'done))
                                (list i (+ i 1)
                                  (if (or (eq? (%get s 'state) 'working) (eq? (%get s 'reason) 'missing)) 'waiting 'failed)
                                  (list (%get (list-ref points i) 'position) (%get (list-ref points (+ i 1)) 'position))
                                  (list #f #f))))
                      (line-stretches line) (iota (length (line-stretches line)))))])
    (append done missing)))

;;; The profile

(define (%path points)
  (let ([out (open-output-string)])
    (let loop ([points points] [first #t])
      (unless (null? points)
        (unless first (write-char #\L out))
        (fprintf out "~,1f ~,1f" (inexact (car (car points))) (inexact (cdr (car points))))
        (loop (cdr points) #f)))
    (get-output-string out)))

(define-record-type picture
  (sealed #t)
  (fields colour areas ridge levels ticks gaps stops))

(define (profile-picture line points)
  "Returns the profile as paths in a box 1000 wide and 100 high, its height levels and distance ticks, the places and widths of the stretches that are missing and where the points stand, or #f when no height is known."
  (let* ([kept (line-kept line)] [count (vector-length kept)]
         [heights (let loop ([i 0] [last #f] [out '()])
                    (if (= i count)
                        (list->vector (reverse out))
                        (let ([h (or (%sample line (vector-ref kept i) 'height) last)])
                          (loop (+ i 1) h (cons h out)))))]
         [known (filter values (vector->list heights))])
    (and (pair? known)
         (let* ([low (apply min known)] [top (apply max known)]
                [least (max (- top low) 60)]
                [lo (- low (* least 0.08))] [hi (+ lo (* least 1.3))]
                [y (lambda (h) (- 100 (* 100 (/ (- (or h lo) lo) (- hi lo)))))]
                [x (lambda (i) (%x line (vector-ref kept i)))]
                [point (lambda (i) (cons (x i) (y (vector-ref heights i))))]
                [run-of (lambda (i) (%sample line (vector-ref kept i) 'run))]
                [runs (let loop ([i 0] [out '()])
                        (if (= i count)
                            (reverse out)
                            (let ([end (let find ([j i])
                                         (if (and (< (+ j 1) count) (= (run-of (+ j 1)) (run-of i))) (find (+ j 1)) j))])
                              (loop (+ end 1) (cons (cons i end) out)))))]
                [from-to (lambda (from to) (map point (map (lambda (k) (+ from k)) (iota (- (+ to 1) from)))))]
                [area (lambda (segment)
                        (let-values ([(kind from to) (apply values segment)])
                          (let ([part (from-to from to)])
                            (cons kind
                              (format "M~,1f 100L~aL~,1f 100Z" (inexact (car (car part))) (%path part)
                                (inexact (car (car (last-pair part)))))))))]
                [segments (lambda (run)
                            ;; A segment's kind is that of the sample ending it.
                            (let loop ([i (car run)] [out '()])
                              (if (>= i (cdr run))
                                  (if (null? out)
                                      (list (list (vector-ref (line-kinds line) (vector-ref kept i)) i i))
                                      (reverse out))
                                  (let ([kind (vector-ref (line-kinds line) (vector-ref kept (+ i 1)))])
                                    (loop (+ i 1)
                                      (if (and (pair? out) (equal? kind (car (car out))))
                                          (cons (list kind (cadr (car out)) (+ i 1)) (cdr out))
                                          (cons (list kind i (+ i 1)) out)))))))])
           (make-picture (line-colour line)
             (apply append (map (lambda (run)
                                  (map area (%calm (segments run) (lambda (s) (- (x (caddr s)) (x (cadr s)))))))
                             runs))
             (apply string-append (map (lambda (run) (string-append "M" (%path (from-to (car run) (cdr run))))) runs))
             (%levels lo hi y)
             (%ticks (line-total line))
             (%gaps line)
             (%stops line points
               (lambda (at)
                 (let find ([k 0])
                   (if (and (< (+ k 1) count) (< (x k) (* 10 at)))
                       (find (+ k 1))
                       (y (vector-ref heights k)))))))))))

;; A run of one kind thinner than this, in the thousandth parts of the
;; profile's width, reads as noise among its colours.
(define %speck 6)

(define (%calm segments width)
  "Returns SEGMENTS, each a list of a kind and where it starts and ends, the narrowest joined to its wider neighbour until none is a speck; the lengths by kind still count them all."
  (let loop ([segments segments])
    (let ([narrowest (fold-left (lambda (a b) (if (< (width b) (width a)) b a)) (car segments) (cdr segments))])
      (if (or (null? (cdr segments)) (>= (width narrowest) %speck))
          segments
          (loop
            (let join ([rest segments] [done '()])
              (if (not (eq? (car rest) narrowest))
                  (join (cdr rest) (cons (car rest) done))
                  (let* ([after (cdr rest)]
                         [left? (and (pair? done) (or (null? after) (>= (width (car done)) (width (car after)))))]
                         [merged (if left?
                                     (cons (list (car (car done)) (cadr (car done)) (caddr narrowest)) (cdr done))
                                     done)]
                         [after (if left?
                                    after
                                    (cons (list (car (car after)) (cadr narrowest) (caddr (car after))) (cdr after)))])
                    ;; What stood on both sides may be one kind.
                    (if (and (pair? merged) (pair? after) (equal? (car (car merged)) (car (car after))))
                        (append (reverse (cdr merged))
                          (cons (list (car (car merged)) (cadr (car merged)) (caddr (car after))) (cdr after)))
                        (append (reverse merged) after))))))))))

(define (%levels lo hi y)
  (let* ([f (activities/text:height-metres)]
         [step (or (find (lambda (s) (<= (/ (- hi lo) f s) 4)) '(10 20 50 100 200 250 500 1000 2000)) 5000)])
    (let loop ([v (* step (exact (ceiling (/ lo f step))))] [out '()])
      (if (>= v (/ hi f))
          (reverse out)
          (let ([at (y (* v f))])
            (loop (+ v step) (if (< 12 at 92) (cons (cons (activities/text:count v) at) out) out)))))))

(define (%ticks total)
  (let* ([span (/ total (activities/text:length-metres))]
         [every (or (find (lambda (s) (<= (/ span s) 11)) '(1 2 5 10 20 50 100 200 500)) 1000)])
    (let loop ([v every] [odd #t] [out '()])
      (if (>= v (* span 0.97))
          (reverse out)
          (loop (+ v every) (not odd) (cons (list (number->string v) (* 100 (/ v span)) odd) out))))))

(define (%gaps line)
  (let ([share (lambda (metres) (* 100 (/ metres (line-total line))))])
    (fold-right
      (lambda (s from to out)
        (if (eq? (%get s 'state) 'done)
            out
            (let ([gap (list (if (or (eq? (%get s 'state) 'working) (eq? (%get s 'reason) 'missing)) "waiting" "failed")
                         (share from) (share (- to from)))])
              ;; Stretches with no way one after another break the profile at
              ;; one place.
              (if (and (pair? out) (equal? gap (car out))) out (cons gap out)))))
      '()
      (line-stretches line)
      (list-head (line-starts line) (length (line-stretches line)))
      (if (null? (line-stretches line)) '() (cdr (line-starts line))))))

(define (loop? points)
  "Returns whether the route of POINTS ends where it starts."
  (and (> (length points) 2) (equal? (%get (car points) 'position) (%get (car (last-pair points)) 'position))))

(define (%stops line points height-at)
  (let ([stretches (line-stretches line)] [count (length points)])
    ;; A point with no way on either side has no place on the profile.
    (define (placed? i)
      (or (null? stretches)
          (exists (lambda (k) (and (< -1 k (length stretches)) (memq (%get (list-ref stretches k) 'state) '(done working))))
            (list (- i 1) i))))
    (fold-right
      (lambda (i out)
        (if (placed? i)
            (let ([x (* 100 (/ (list-ref (line-starts line) i) (line-total line)))])
              (cons (list i (point-look points i) x (height-at x)) out))
            out))
      '() (iota count))))

(define (cursor-data line lines)
  "Returns what the page follows the pointer with: for each sample kept, its place along the profile as a share and as a longitude and latitude, and what the tip says of it; for each place of the map's LINES, its sample."
  (let* ([kept (line-kept line)] [count (vector-length kept)]
         [index (make-eqv-hashtable)])
    (do ([i 0 (+ i 1)]) ((= i count)) (hashtable-set! index (vector-ref kept i) i))
    (list
      (cons "x" (vector-map (lambda (k) (/ (exact (round (* 10 (%x line k)))) 10000.0)) kept))
      (cons "at" (vector-map (lambda (k) (vector (%sample line k 'longitude) (%sample line k 'latitude))) kept))
      (cons "where" (vector-map (lambda (k) (length-text (vector-ref (line-xs line) k))) kept))
      (cons "rest" (vector-map
                     (lambda (k)
                       (let ([height (%sample line k 'height)] [slope (%sample line k 'slope)]
                             [way (%sample line k 'way)] [surface (%sample line k 'surface)])
                         (format "~a~a~a"
                           (if height (format "~a ~a  " (height-number height) (activities/text:height-unit)) "")
                           (if slope (format "~a~a%  " (cond [(> slope 0.005) "+"] [(< slope -0.005) "−"] [else ""]) (abs (exact (round (* 100 slope))))) "")
                           (if (equal? surface "Unknown") way (format "~a, ~a" way (string-downcase surface))))))
                     kept))
      (cons "places" (list->vector
                       (apply append
                         (map (lambda (l)
                                (map (lambda (k) (or (and k (hashtable-ref index k #f)) 'null)) (list-ref l 4)))
                           lines)))))))

;;; Rows

;; How near its way a point's mark moves onto it, in metres.
(define %on-way 100)

(define (point-mark points stretches i)
  "Returns two values: where the mark of the point I of POINTS stands, its own place or where the route meets its way when that is near, and for a mark left off the way, the position on it a tail goes to, else #f."
  (let* ([p (list-ref points i)] [at (%get p 'position)] [last (- (length points) 1)]
         [after (and (< i last) (list-ref stretches i))]
         [before (cond [(> i 0) (list-ref stretches (- i 1))]
                       [(loop? points) (list-ref stretches (- last 1))]
                       [else #f])]
         [straight? (lambda (s) (and s (eq? (%get s 'kind) 'straight)))]
         [on-way? (lambda (s) (and s (not (straight? s)) (eq? (%get s 'state) 'done)))]
         [met (cond [(on-way? after) (car (%get after 'line))]
                    [(on-way? before) (car (last-pair (%get before 'line)))]
                    [else #f])])
    (cond
      [(or (not met) (%get p 'far)) (values at #f)]
      ;; A straight stretch starts at the point itself.
      [(or (straight? after) (straight? before) (> (brouter:distance at met) %on-way)) (values at met)]
      [else (values met #f)])))

(define (point-look points i)
  "Returns the look of the mark of the point I of POINTS where each has its own: first, last, way or failed."
  (cond [(%get (list-ref points i) 'far) 'failed]
        [(= i 0) (if (%get (list-ref points i) 'end) 'last 'first)]
        [(= i (- (length points) 1)) 'last]
        [else 'way]))

(define (point-rows points stretches)
  "Returns for each point of POINTS its number as a text, its name or #f, what its row says after it, and its look."
  (let ([count (length points)])
    (map (lambda (p i)
           (let* ([before (list-head stretches i)]
                  [back? (and (loop? points) (= i (- count 1)))]
                  [name (let ([name (%get p 'name)])
                          (cond [(and back? (%get (car points) 'name)) => (lambda (first) (string-append "Back to " first))]
                                [back? "Back to the start"]
                                [else name]))]
                  [lost (%get p 'far)])
             (list (number->string (+ i 1)) name
               (cond
                 [lost "no way near"]
                 [(= i 0) (if (%get p 'end) "Destination" "Start")]
                 [(for-all (lambda (s) (eq? (%get s 'state) 'done)) before) (length-text (%get p 'at))]
                 [(exists (lambda (s) (eq? (%get s 'state) 'working)) before) "…"]
                 [else ""])
               (point-look points i))))
      points (iota count))))

(define (%megabytes bytes) (max 1 (exact (round (/ bytes 1000000)))))

;; Where the area NAME lies, such as W110_N35 for the five degrees north and
;; east of that corner.
(define (%extent name)
  (define (side part positive negative)
    (let* ([from (* (string->number (substring part 1 (string-length part))) (if (char=? (string-ref part 0) negative) -1 1))]
           [to (+ from 5)])
      (if (< from 0) (format "~a–~a° ~a" (- to) (- from) negative) (format "~a–~a° ~a" from to positive))))
  (let ([at (let find ([i 0]) (if (char=? (string-ref name i) #\_) i (find (+ i 1))))])
    (format "~a, ~a" (side (substring name (+ at 1) (string-length name)) #\N #\S) (side (substring name 0 at) #\E #\W))))

;; APART? has an area say where it lies, as two of one region read alike.
(define (%need-row need region apart?)
  (let ([kind (%get need 'kind)] [server (%get need 'server)])
    (list (case kind
            [(area)
             (string-append
               (if region (format "Paths and roads, ~a and around" region) "Paths and roads around the route")
               (if apart? (format ", ~a" (%extent (%get need 'name))) ""))]
            [else (%get need 'title)])
      (cond [(eq? kind 'java) (string-append server ", since this computer has none")]
            [(and (eq? kind 'area) (equal? server "brouter.de")) "brouter.de, run by volunteers"]
            [else server])
      (cond [(%get need 'size) => (lambda (bytes) (format "~a MB" (%megabytes bytes)))] [else "size unknown"]))))

(define (download-progress need bytes)
  "Returns how far the download of NEED is, BYTES of a map area having arrived."
  (if (and (eq? (%get need 'kind) 'area) (%get need 'size) (> bytes 0))
      (format "~a of ~a MB" (%megabytes bytes) (%megabytes (%get need 'size)))
      "Downloading…"))

(define (download-question needs region)
  "Returns the question that asks for NEEDS as three values: its title, a row for each need of what, from where and how large, and the button's text. REGION names where the map areas are, or is #f."
  (let ([count (length needs)]
        [total (fold-left (lambda (sum n) (+ sum (or (%get n 'size) 0))) 0 needs)])
    (values
      (format "Working out ways needs ~a"
        (case count [(1) "a download"] [(2) "two downloads"] [(3) "three downloads"] [else (format "~a downloads" count)]))
      (let ([apart? (> (length (filter (lambda (n) (eq? (%get n 'kind) 'area)) needs)) 1)])
        (map (lambda (need) (%need-row need region apart?)) needs))
      (if (for-all (lambda (n) (%get n 'size)) needs) (format "Download ~a MB" (%megabytes total)) "Download"))))

(define (point-height profile i)
  "Returns the height of PROFILE, as routes/model:profile has it, where the point I stands, or #f, so that what a point says agrees with the highest and lowest of its route."
  (let ([stretch (%get profile 'stretch)] [height (%get profile 'height)])
    (let loop ([k 0] [before #f])
      (cond
        [(= k (vector-length stretch)) before]
        [(= (vector-ref stretch k) i) (or (vector-ref height k) before)]
        [(= (vector-ref stretch k) (- i 1)) (loop (+ k 1) (or (vector-ref height k) before))]
        [else (loop (+ k 1) before)]))))

(define %kind-names
  '(("path" . "Trail") ("bridleway" . "Trail") ("footway" . "Footway") ("residential" . "Street")
    ("unclassified" . "Street") ("service" . "Street") ("tertiary" . "Street") ("secondary" . "Street")
    ("primary" . "Street") ("saved" . "Saved place") ("yes" . "")))

(define (kind-text kind)
  "Returns the words for the kind of a found place, as the search service tags it."
  (cond
    [(assoc kind %kind-names) => cdr]
    [(string=? kind "") ""]
    [else
     (string-append (string (char-upcase (string-ref kind 0)))
       (list->string (map (lambda (c) (if (char=? c #\_) #\space c)) (cdr (string->list kind)))))]))

;; What a hiker has most to lose by not knowing comes first.
(define %warning-order '(grade construction no-bicycles ferry detour surface sand steps))

(define (at-text metres)
  "Returns where a place METRES along the route is."
  (if (< metres 30) "at the start" (format "at ~a" (length-text metres))))

(define (%sum places name)
  (fold-left (lambda (sum place) (+ sum (%get place name))) 0.0 places))

(define (warning-text kind places)
  "Returns the one line for the PLACES of the warning KIND, which says what, in how many places and how far."
  (let ([what (%get (car places) 'text)]
        [in (if (null? (cdr places)) "" (format " in ~a places" (length places)))])
    (cond
      [(eq? kind 'detour)
       (format "~a~a, ~a more: ~a" what in (length-text (%sum places 'more)) (%get (car places) 'because))]
      [(null? (cdr places)) (format "~a for ~a" what (length-text (%sum places 'length)))]
      [else (format "~a~a, ~a in all" what in (length-text (%sum places 'length)))])))

(define (place-size kind place)
  "Returns how far the PLACE of a warning of KIND goes, or for a long way round how much more."
  (if (eq? kind 'detour)
      (format "~a more" (length-text (%get place 'more)))
      (length-text (%get place 'length))))

(define (notes summary stretches)
  "Returns what to look out for: the points far from any way, counted in one, stretches with no way, and the warnings of each kind, each a list that starts with far, failed or warning; far then has their count and whether any has a way near it, and warning has the kind and its places along the route, as routes/model:summary has them."
  (let* ([lost (filter (lambda (p) (%get p 'far)) (%get summary 'points))]
         [far (if (null? lost)
                  '()
                  (list (list 'far (length lost) (exists (lambda (p) (< (%get p 'far) +inf.0)) lost))))]
         [failed (filter values
                   (map (lambda (s i)
                          (and (eq? (%get s 'state) 'failed) (not (memq (%get s 'reason) '(missing far)))
                               (list 'failed i (%get s 'message))))
                     stretches (iota (length stretches))))]
         [warnings (filter values
                     (map (lambda (kind)
                            (let ([places (filter (lambda (w) (eq? (%get w 'kind) kind)) (%get summary 'warnings))])
                              (and (pair? places) (list 'warning kind places))))
                       %warning-order))])
    (append far failed warnings)))
