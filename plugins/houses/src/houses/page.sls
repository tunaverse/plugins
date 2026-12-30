#!tuna
(plugin (houses page))
(import (houses county) (houses fields) (houses list) (houses store) (houses text)
        (buffers) (document) (views) (modes) (map) (hooks) (options) (tables) (ui) (icons) (web) (haml))

(define %name "*House*")

(tables:define-table keymap "Keys on the page of a home.")

(tables:define-table back-keymap "Clicks on the button of the page of a home that goes back to the list.")

(tables:define-table keep-keymap "Clicks on the Keep button of the page of a home.")

(tables:define-table reject-keymap "Clicks on the Reject button of the page of a home.")

(tables:define-table note-keymap "Clicks on the Note button of the page of a home.")

(hooks:define-hook mode-hook "Called in the page of a home as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "House") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; The home shown, as last read, and the one the list shows after it, whose
;; pictures are fetched ahead.
(define %home #f)
(define %next #f)
(define %map #f)

(define (buffer) "Returns the buffer of the page of a home, or #f." (buffers:find %name))

(define (home) "Returns the home the page shows, or #f." (and (buffer) %home))

(define (%refuse node edit) #f)

(define (%attribute node key) (document:node-attribute node key #f))

(define (%draw-root node view) (haml (:div.houses-page (views:draw-children view node))))

;; Not ui:key, which presses the key wherever point is: with the list
;; selected, that is the home at point there.
(define (%button clicks label key title)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"] [title (string-append title "  " key)]
                            [data-tuna-at (views:keymap-mark clicks)])
          label (:kbd key))))

(define (%draw-header node view)
  (let ([url (%attribute node 'url)])
    (haml (:header.houses-header
            (:div.houses-name (views:draw-children view node))
            (:div.houses-actions
              ;; A page shown in place of the list has no other way back to it
              ;; for a finger.
              (unless (%attribute node 'beside) (%button back-keymap "List" "q" "Back to the list"))
              (%button keep-keymap "Keep" "k" "Keep, and go to the next home")
              (%button reject-keymap "Reject" "x" "Reject until its price or status changes")
              (%button note-keymap "Note" "e" "Add a note")
              (when url
                (:a.ui-button.houses-zillow ([href url] [target "_blank"] [rel "noopener noreferrer"]
                                             [title "Opens the listing on Zillow, with all its photos  b"])
                  "Zillow" (:kbd "b"))))))))

(define (%aerial longitude latitude)
  (let* ([zoom 20] [size 128] [wide 512] [high 384]
         [pi (acos -1)]
         [k (expt 2 zoom)]
         [x (* (/ (+ longitude 180) 360) k)]
         [y (* (/ (- 1 (/ (asinh (tan (/ (* latitude pi) 180))) pi)) 2) k)])
    (define (span middle extent)
      (let ([from (exact (floor (- middle (/ extent 2 size))))]
            [to (exact (floor (+ middle (/ extent 2 size))))])
        (map (lambda (i) (+ from i)) (iota (+ 1 (- to from))))))
    (apply append
      (map (lambda (i)
             (map (lambda (j)
                    (haml (:img ([src (format "https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/~a/~a/~a" zoom j i)]
                                 [alt ""]
                                 [style (format "left: calc(50% + ~apx); top: calc(50% + ~apx)"
                                          (exact (round (* (- i x) size))) (exact (round (* (- j y) size))))]))))
              (span y high)))
        (span x wide)))))

(define (%draw-photos node view)
  (let ([photo (%attribute node 'photo)]
        [url (%attribute node 'url)]
        [place (%attribute node 'place)])
    (haml (:div.houses-photos
            (:figure.houses-listing
              (when photo
                (let ([image (haml (:img.houses-photo ([src photo] [alt ""] [referrerpolicy "no-referrer"])))])
                  (if url (haml (:a ([href url] [target "_blank"] [rel "noopener noreferrer"] [title "Opens the listing on Zillow"]) image)) image))))
            (:figure.houses-aerial
              (when place (%aerial (car place) (cadr place)))
              (when place (:figcaption "Esri")))
            (views:draw-children view node)))))

;; Fetched and not shown, so the next home's pictures are there when it is.
(define (%draw-ahead node view)
  (let ([photo (%attribute node 'photo)] [place (%attribute node 'place)])
    (haml (:div.houses-ahead ([aria-hidden "true"])
            (when photo (:img ([src photo] [alt ""] [referrerpolicy "no-referrer"])))
            (when place (%aerial (car place) (cadr place)))
            (views:draw-children view node)))))

(define (%draw-line node view)
  (haml (:div ([class (string-append "houses-" (symbol->string (%attribute node 'role)))]
               [data-trend (let ([trend (%attribute node 'trend)]) (and trend (symbol->string trend)))])
          (views:draw-children view node))))

(define (%draw-section node view)
  (haml (:section.houses-section ([data-part (symbol->string (%attribute node 'part))])
          (:h2 (%attribute node 'title))
          (:ul (views:draw-children view node)))))

(define (%draw-entry node view) (haml (:li.houses-entry (views:draw-children view node))))

(define (%draw-part node view)
  (haml (:span ([class (string-append "houses-" (symbol->string (%attribute node 'role)))])
          (views:draw-children view node))))

(define (%draw-facts node view) (haml (:dl.houses-facts (views:draw-children view node))))

(define (%draw-fact node view)
  (haml (:div.houses-fact ([data-key (and (%attribute node 'key-fact) "true")] [title (%attribute node 'source)])
          (:dt (%attribute node 'label))
          (:dd (views:draw-children view node)))))

(define (%draw-text node view)
  (haml (:section.houses-section (:h2 (%attribute node 'title)) (:p.houses-report (views:draw-children view node)))))

(define (%draw-map-place node view) (haml (:div.houses-page-map (views:draw-children view node))))

(buffers:define-kind %root (content nodes) (consent %refuse) (draw %draw-root))
(buffers:define-kind %header (content nodes) (whole) (consent %refuse) (draw %draw-header))
(buffers:define-kind %photos (whole) (consent %refuse) (draw %draw-photos))
(buffers:define-kind %ahead (whole) (consent %refuse) (draw %draw-ahead))
(buffers:define-kind %line (whole) (consent %refuse) (draw %draw-line))
(buffers:define-kind %section (content nodes) (consent %refuse) (draw %draw-section))
(buffers:define-kind %entry (whole) (consent %refuse) (draw %draw-entry))
(buffers:define-kind %part (inline) (draw %draw-part))
(buffers:define-kind %facts (content nodes) (consent %refuse) (draw %draw-facts))
(buffers:define-kind %fact (whole) (consent %refuse) (draw %draw-fact))
(buffers:define-kind %text (whole) (consent %refuse) (draw %draw-text))
(buffers:define-kind %map-place (whole) (consent %refuse) (draw %draw-map-place))

(define (%section-datum name title entries)
  (apply %section (list (cons 'key name) (cons 'part name) (cons 'title title)) entries))

(define (%entry-datum . parts)
  (apply %entry '()
    (append
      (let loop ([parts parts])
        (if (null? parts)
            '()
            (cons* (%part (list (cons 'role (car parts))) (houses/text:one-line (cadr parts)))
              (if (null? (cddr parts)) "" "  ")
              (loop (cddr parts)))))
      (list "\n"))))

(define (%line-datum role trend . parts)
  (apply %line (list (cons 'key role) (cons 'role role) (cons 'trend trend)) (append parts (list "\n"))))

(define (%span role text) (%part (list (cons 'role role)) (houses/text:one-line text)))

;; A copy of each photo is served from the plugin's own store, so a home
;; sold since still shows one; the newest few stay published.
(define %published '())

(define (%photo-address h)
  (let* ([zpid (houses/store:home-zpid h)] [file (houses/store:photo-file zpid)])
    (cond
      [(assv zpid %published) => cdr]
      [(file-exists? file)
       (let ([path (web:publish! (call-with-port (open-file-input-port file) get-bytevector-all) "image/jpeg" #f)])
         (set! %published (cons (cons zpid path) %published))
         (when (> (length %published) 4)
           (web:withdraw! (cdr (list-ref %published 4)))
           (set! %published (list-head %published 4)))
         path)]
      [else (houses/store:home-photo h)])))

(define (%place-of h)
  (let ([place (houses/store:home-place h)])
    (and place (list (car place) (cdr place)))))

(define (%value name h)
  (let ([f (find (lambda (f) (eq? (houses/fields:field-name f) name)) (houses/fields:all-fields))])
    (and f (let ([text (houses/text:value f h)]) (and (not (string=? text "?")) text)))))

(define (%list-beside?)
  (let ([b (houses/list:buffer)])
    (and b (pair? (views:showing b)))))

(define (%header-datum h)
  (%header (list (cons 'key 'header) (cons 'url (houses/store:home-url h)) (cons 'beside (%list-beside?)))
    (%line-datum 'address #f (houses/store:home-address h))
    (%line-datum 'place #f (format "~a ~a" (houses/store:home-city h) (or (houses/store:home-zip h) "")))))

(define (%photos-datum h)
  (%photos (list (cons 'key 'photos) (cons 'photo (%photo-address h)) (cons 'url (houses/store:home-url h))
                 (cons 'place (%place-of h)))
    "\n"))

(define (%figures-datum h)
  (let ([price (houses/store:home-price h)] [trend (houses/text:trend h)])
    (apply %line-datum 'figures trend
      (%span 'price (if price (houses/text:money price) "Price ?"))
      (append
        (if trend (list "  " (%span 'was (format "~a was ~a" (if (eq? trend 'down) "↓" "↑") (houses/text:money (houses/store:home-was-price h))))) '())
        (apply append
          (map (lambda (name suffix)
                 (let ([v (%value name h)])
                   (if v (list "  " (%span 'figure (if (eq? name 'built) (string-append "built " v) (string-append v suffix)))) '())))
            '(beds baths sqft built) '(" bd" " ba" " sqft" "")))
        (let ([per (%value 'per-sqft h)])
          (if per (list "  " (%span 'per (string-append per " a sqft"))) '()))))))

(define (%decision-text h)
  (let ([at (houses/store:home-decided-at h)]
        [was-status (houses/store:home-was-status h)])
    (case (houses/store:home-decision h)
      [(new) #f]
      [else
       (string-append
         (if (eq? (houses/store:home-decision h) 'kept) "Kept " "Rejected ")
         (houses/text:moment at)
         (if (houses/store:home-changed? h)
             (format ", when it was ~a, ~a"
               (let ([was (houses/store:home-was-price h)]) (if was (houses/text:money was) "at no known price"))
               (houses/text:status-words was-status))
             ""))])))

(define (%status-datum h)
  (let* ([status (houses/store:home-status h)]
         [gone? (string=? status "not listed")]
         [words (filter values
                  (list (cond [gone? "Not in the search"] [(string=? status "active") #f] [else (houses/text:status-words status)])
                        (%decision-text h)))])
    (if (null? words)
        '()
        (list (%line-datum (if gone? 'gone 'decision) #f
                (fold-left (lambda (text word) (string-append text "  ·  " word)) (car words) (cdr words)))))))

(define (%county-garage h)
  (let ([facts (houses/store:home-facts h)])
    (and (houses/county:facts? facts) (houses/county:facts-garage facts))))

(define (%garage-differs h)
  (let ([own (houses/store:home-garage h)] [county (%county-garage h)])
    (and own county (not (eq? own county)) county)))

(define (%yours h fields)
  (append
    (filter values
      (map (lambda (f)
             (let ([text (houses/text:value f h)])
               (and (not (string=? text "?")) (%entry-datum 'label (houses/fields:field-label f) 'value text))))
        (filter (lambda (f) (eq? (houses/fields:field-source f) 'user)) fields)))
    (map (lambda (note)
           (%entry-datum 'when (houses/text:moment (car note)) 'note (cadr note)))
      (houses/store:home-notes h))))

(define (%county-reason h)
  (case (houses/store:home-facts h)
    [(none) "The county gave no facts: no record of its matches this address."]
    [(ambiguous) "The county gave no facts: more than one of its records matches this address."]
    [(no-file) "The county gave no facts: its file is not downloaded yet."]
    [else #f]))

(define (%source-name source)
  (case source
    [(zillow) "Zillow"]
    [(county) "County"]
    [(city) "City of Spokane"]
    [(computed) "Worked out"]
    [else "You"]))

(define %facts-shown
  '(garage other basement basement-finished heating cooling roof condition quality lot stories style zestimate assessed
    tax sold sold-price remodeled payment vs-zestimate vs-assessed rent zestimate-year days reduced flip view words drive
    flood zoning permits broker))

(define %features
  '(single-storey air-conditioning laundry parking tour open-house fireplace patio deck porch))

(define %feature-words
  '((single-storey . "single storey") (air-conditioning . "air conditioning") (laundry . "laundry inside")
    (parking . "2+ parking spots") (tour . "virtual tour") (open-house . "open house") (fireplace . "fireplace")
    (patio . "patio") (deck . "deck") (porch . "porch")))

(define (%fact-datum name label value source key?)
  (%fact (list (cons 'key name) (cons 'label label) (cons 'source source) (cons 'key-fact key?))
    (houses/text:one-line value) "\n"))

(define (%garage-text h f)
  (let ([garage (houses/text:value f h)]
        [area (%value 'garage-area h)])
    (if (and area (not (houses/store:home-garage h)) (not (string=? area "-")))
        (string-append garage ", " area " sqft")
        garage)))

(define (%sold-text h)
  (let ([date (%value 'sold h)] [price (%value 'sold-price h)])
    (and date (not (string=? date "-")) (string-append date (if price (string-append ", " price) "")))))

(define (%fact-text name h f)
  (case name
    [(garage) (let ([text (%garage-text h f)]) (and (not (string=? text "?")) (if (string=? text "-") "none" text)))]
    [(lot basement basement-finished)
     (let ([v (%value name h)]) (and v (if (string=? v "-") "none" (string-append v " sqft"))))]
    [(tax) (let ([v (%value name h)]) (and v (not (string=? v "-")) (string-append v " a year")))]
    [(sold) (%sold-text h)]
    [(sold-price) #f]
    [(flood) (let ([v (%value name h)]) (and v (not (string=? v "-")) v))]
    [(reduced flip) (let ([v (%value name h)]) (and v (string=? v "yes") v))]
    [else (let ([v (%value name h)]) (and v (if (string=? v "-") "none" v)))]))

(define (%fact-label name f)
  (case name
    [(sold) "Last sold"]
    [(permits) "Permits since Nov 2023"]
    [(days) "Days listed"]
    [(flip) "Bought lately"]
    [(basement) "Basement"]
    [(basement-finished) "Finished"]
    [(stories) "Stories"]
    [else (houses/fields:field-label f)]))

(define (%fact-list h fields)
  (let ([named (lambda (name) (find (lambda (f) (eq? (houses/fields:field-name f) name)) fields))])
    (append
      (filter values
        (map (lambda (name)
               (let* ([f (named name)] [text (and f (%fact-text name h f))])
                 (and text
                      (%fact-datum name (%fact-label name f) text
                        (let ([county (and (eq? name 'garage) (%garage-differs h))])
                          (if county
                              (format "Your answer; the county says ~a" county)
                              (%source-name (houses/fields:source f h))))
                        (eq? name 'garage)))))
          %facts-shown))
      (let ([has (filter values
                   (map (lambda (name)
                          (and (equal? (%value name h) "yes") (cdr (assq name %feature-words))))
                     %features))])
        (if (null? has)
            '()
            (list (%fact-datum 'features "Has"
                    (fold-left (lambda (text word) (string-append text ", " word)) (car has) (cdr has))
                    "Zillow and the county" #f)))))))

(define (%history h)
  (map (lambda (seen)
         (%entry-datum 'when (houses/text:moment (car seen))
           'value (if (cadr seen) (houses/text:money (cadr seen)) "?")
           'source (houses/text:status-words (caddr seen))))
    (reverse (houses/store:home-history h))))

(define (%sales h)
  (let ([facts (houses/store:home-facts h)])
    (if (houses/county:facts? facts)
        (map (lambda (sale)
               (%entry-datum 'when (car sale)
                 'value (let ([price (cadr sale)])
                          (cond [(not price) "?"] [(> price 0) (houses/text:money price)] [else "no money"]))
                 'source (or (caddr sale) "")))
          (houses/county:facts-sales facts))
        '())))

;; Zillow asks that its account of a Zestimate be shown as it is written.
(define (%report h)
  (let ([report (cond [(assq 'zestimate-report (houses/store:home-learned h)) => cdr] [else #f])])
    (if report
        (list (apply %text (list (cons 'key 'report) (cons 'title "Zillow on its estimate"))
                (let ([lines (%lines report)])
                  (map (lambda (line) (string-append line "\n")) lines))))
        '())))

(define (%lines text)
  (let ([in (open-string-input-port text)])
    (let loop ([lines '()])
      (let ([line (get-line in)])
        (if (eof-object? line)
            (reverse lines)
            (loop (if (string=? line "") lines (cons (houses/text:one-line line) lines))))))))

(define (%map-beside?)
  (let ([b (buffers:find houses/list:map-name)])
    (and b (pair? (views:showing b)))))

(define (%datums)
  (let* ([h %home] [fields (houses/fields:all-fields)] [reason (%county-reason h)] [yours (%yours h fields)]
         [sales (%sales h)])
    (append
      (list (%header-datum h) (%photos-datum h) (%figures-datum h))
      (%status-datum h)
      (if reason (list (%line-datum 'reason #f reason)) '())
      (if (null? yours) '() (list (%section-datum 'yours "Yours" yours)))
      (list (apply %facts '((key . facts)) (%fact-list h fields)))
      (%report h)
      (list (%section-datum 'history "Price and status" (%history h)))
      (if (null? sales) '() (list (%section-datum 'sales "County sales" sales)))
      (if (and (houses/store:home-place h) (not (%map-beside?)))
          (list (%map-place '((key . map)) (map:atom %map) "\n"))
          '())
      (if %next
          (list (%ahead (list (cons 'key 'ahead) (cons 'photo (%photo-address %next)) (cons 'place (%place-of %next))) "\n"))
          '()))))

(define (%update-map!)
  (let ([place (houses/store:home-place %home)]
        [price (houses/store:home-price %home)])
    (map:set-points! %map
      (if place
          (list (list (car place) (cdr place) (if price (houses/text:money price) "?")))
          '()))
    (map:set-marker! %map place)))

(define (%write! b)
  (let ([root (document:token (buffers:document b) 0)])
    (%update-map!)
    (buffers:with-read-only-inhibited b (buffers:reconcile! b root (%datums)))))

(define (%top! b)
  (for-each (lambda (view) (views:set-point! view 1) (views:place! view 1 'start)) (views:showing b)))

(define (%next-of h)
  (houses/list:after (houses/store:home-zpid h)))

(define (open! h)
  "Shows the home H on the page, making its buffer if there is none, and returns the buffer."
  (let* ([b (or (buffer)
                (let ([b (buffers:make %name (%root '()))])
                  (buffers:set-silent! b #t)
                  (modes:set-major-mode mode b)
                  (buffers:set-read-only! b #t)
                  (set! %map (map:make b))
                  b))]
         [other? (not (and %home (= (houses/store:home-zpid %home) (houses/store:home-zpid h))))])
    (set! %home h)
    (set! %next (%next-of h))
    ;; Setting the tracks fits the map again, which a hand may have moved.
    (when other? (map:set-tracks! %map '()))
    (%write! b)
    (when other? (%top! b))
    b))

(define (refresh!)
  "Reads the home the page shows again."
  (let ([b (buffer)])
    (when b
      (let ([h (houses/store:find-home (houses/store:home-zpid %home))])
        (when h
          (set! %home h)
          (set! %next (%next-of h))
          (%write! b))))))

(define (%moved h)
  (when (buffer) (open! h)))

(define (%set-local-options)
  (options:set-local! views:wrap-lines #t views:cursor-visible #f views:position-description #f))

(define (%changed) (refresh!))

(define (%killed b)
  (when (string=? %name (buffers:name b))
    (set! %home #f)
    (set! %map #f)))

(hooks:add! mode-hook %set-local-options)
(hooks:add! houses/list:moved %moved)
(hooks:add! houses/store:changed %changed)
(hooks:add! buffers:killed %killed)
(tables:set! web:stylesheets 'houses-page "page.css")
