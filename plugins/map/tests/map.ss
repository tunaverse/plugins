#!tuna
(import (tuna) (test) (test-runner) (test-user) (web) (buffers) (document) (views) (layout) (keys) (editing) (json)
        (ask) (options) (hooks) (tables) (map) (map-test))

(define client (test-user:client))

(define (hosts)
  (let walk ([x (test-user:screen)])
    (cond
      [(not (pair? x)) '()]
      [(eq? (car x) 'tuna-map) (list x)]
      [else (apply append (map walk x))])))

(define (attribute host name)
  (test-user:element-attribute host name))

(define (json-of host name)
  (string->json (attribute host name)))

(define (field alist name)
  (cond [(assoc name alist) => cdr] [else #f]))

(define (camera) (json-of (car (hosts)) "camera"))

(define (number-of host)
  (let* ([id (attribute host "id")]
         [dash (let loop ([i (- (string-length id) 1)])
                 (if (char=? (string-ref id i) #\-) i (loop (- i 1))))])
    (string->number (substring id (+ dash 1) (string-length id)))))

(define (report! host center zoom hand)
  (web:post-report! client
    (list '("type" . "map-camera") (cons "map" (number-of host)) (cons "center" center) (cons "zoom" zoom)
          '("by" . "a page") (cons "hand" hand)))
  (test-user:settle))

(define (post! type . fields)
  (web:post-report! client (cons* (cons "type" type) (cons "map" (number-of (car (hosts)))) fields))
  (test-user:settle))

(define heard '())

(define said '())

(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define (hear . what) (set! heard (append heard (list what))))

(define (hearing thunk)
  (set! heard '())
  (thunk)
  heard)

(hooks:add! map:ground-pressed (lambda (m place mods posn name) (hear 'ground place mods posn)))

(hooks:add! map:line-pressed (lambda (m from to place mods posn) (hear 'line from to place mods posn)))

(hooks:add! map:point-dragged (lambda (m key place) (hear 'point key place)))

(hooks:add! map:line-dragged (lambda (m from to place) (hear 'pulled from to place)))

(hooks:add! map:located (lambda (m place accuracy) (hear 'located place accuracy)))

(define (reported thunk)
  (map (lambda (c) (list (condition-who c) (condition-message c))) (test-runner:reports-during thunk)))

;; Keys of the test's own for the commands a buffer's text gives none.
(keys:bind! keys:global "<f5>" map:zoom-in)

(keys:bind! keys:global "<f6>" map:fit)

(define-values (b m) (map-test:show!))

(define view (layout:selected-view))

(define (at-map!)
  (views:set-point! view (map-test:atom-position b))
  (test-user:settle))

(test "a map draws a host named after its view, with its track's address, bounds, points and a fitted camera"
  (test-user:settle)
  (let ([host (car (hosts))])
    (check-equal? (map:element-id m view) (attribute host "id"))
    (check-equal? 1 (vector-length (json-of host "tracks")))
    (check (web:published? (vector-ref (json-of host "tracks") 0)))
    (check-equal? '#(9.97 49.988 10.03 50.012) (json-of host "bounds"))
    (check-equal? '#(#(9.97 50.0 "w") #(10.03 50.0 "e")) (json-of host "points"))
    (check-equal? '#() (json-of host "marker"))
    (check-equal? #t (field (camera) "fit"))
    (check-equal? "streets" (attribute host "ground"))))

(test "the marker and the ground are drawn as they are set, and taken away"
  (map:set-marker! m '(10 . 50))
  (map:set-ground! m #f)
  (test-user:settle)
  (check-equal? '#(10.0 50.0) (json-of (car (hosts)) "marker"))
  (check-equal? "" (attribute (car (hosts)) "ground"))
  (map:set-marker! m #f)
  (map:set-ground! m 'aerial)
  (test-user:settle)
  (check-equal? '#() (json-of (car (hosts)) "marker"))
  (check-equal? "aerial" (attribute (car (hosts)) "ground"))
  (map:set-ground! m 'streets)
  (test-user:settle))

(test "a keyed point, the selected one and the layers are drawn as they are set"
  (map:set-points! m '((9.97 50.0 "w" 7) (10.03 50.0 "e" "east")))
  (map:select-point! m 7)
  (map:set-layers! m
    (list (map:layer 'water "Water" "/published/water" "Made up" "kind"
            (list (map:paint 'blue 0.5 "rivers" '("river")) (map:paint 'green 0.25 #f #f))))
    '((water . "Water  w") (aerial . "Aerial  a")))
  (map:show-layers! m '(water))
  (test-user:settle)
  (let ([host (car (hosts))])
    (check-equal? '#(#(9.97 50.0 "w" 7) #(10.03 50.0 "e" "east")) (json-of host "points"))
    (check-equal? '#(7) (json-of host "selected"))
    (check-equal? '#("water") (json-of host "shown"))
    (let ([paint (vector-ref (field (vector-ref (json-of host "layers") 0) "paints") 0)])
      (check-equal? '#("river") (field paint "values")))
    (check-equal? '("Water  w  l 1" "Aerial  a  v" "Streets  v")
      (map (lambda (name) (field (json-of host "titles") name)) '("water" "aerial" "streets"))))
  (map:select-point! m #f)
  (map:set-layers! m '())
  (map:show-layers! m '())
  (map:set-points! m '((9.97 50.0 "w") (10.03 50.0 "e")))
  (test-user:settle))

(test "v switches the ground of a map given layers, and l shows the layer chosen by number"
  (map:set-layers! m
    (list (map:layer 'water "Water" "/published/water" "Made up" "kind" (list (map:paint 'blue 0.5 #f #f)))))
  (at-map!)
  (test-user:press! "v")
  (check-equal? "aerial" (attribute (car (hosts)) "ground"))
  (test-user:press! "v")
  (check-equal? "streets" (attribute (car (hosts)) "ground"))
  (options:set! ask:multiple-choice-reader
    (lambda (question options . default) (ask:option-value (car options))))
  (test-user:press! "l")
  (check-equal? '(water) (map:shown-layers m))
  (test-user:press! "l")
  (check-equal? '() (map:shown-layers m))
  (map:set-layers! m '())
  (check-equal? '((map:choose-layer! "this map has no layers")) (reported (lambda () (test-user:press! "l")))))

(test "setting tracks withdraws the addresses of the ones before"
  (let ([old (vector-ref (json-of (car (hosts)) "tracks") 0)])
    (map:set-tracks! m (list (map:track '(((10 . 50) (10.01 . 50.01)))) (map:track '())))
    (test-user:settle)
    (let ([new (json-of (car (hosts)) "tracks")])
      (check-equal? 2 (vector-length new))
      (check (not (web:published? old)))
      (check (web:published? (vector-ref new 0))))))

(test "a zoom before any page has drawn a fitted map says so"
  (at-map!)
  (check-equal? '((map:zoom-in "no page has drawn the map yet")) (reported (lambda () (test-user:press! "+"))))
  (check-equal? #t (field (camera) "fit")))

(test "a fitted map zooms from what the page that asks last reported, and fits again"
  (report! (car (hosts)) '#(10.0 50.0) 12.5 #f)
  (check-equal? #t (field (camera) "fit"))
  (at-map!)
  (test-user:press! "+")
  (check-equal? '#(10.0 50.0) (field (camera) "center"))
  (check-equal? 13.5 (field (camera) "zoom"))
  (test-user:press! "- -")
  (check-equal? 11.5 (field (camera) "zoom"))
  (let ([changes (field (camera) "n")])
    (test-user:press! "0")
    (check-equal? #t (field (camera) "fit"))
    (check-equal? (+ changes 1) (field (camera) "n"))))

(test "a hand's camera is every page's, and one a page made is not"
  (report! (car (hosts)) '#(11.0 51.0) 8 #t)
  (check-equal? '#(11.0 51.0) (field (camera) "center"))
  (check-equal? "a page" (field (camera) "by"))
  (report! (car (hosts)) '#(12.0 52.0) 9 #f)
  (check-equal? '#(11.0 51.0) (field (camera) "center")))

(test "a zoom stays within the map's levels"
  (report! (car (hosts)) '#(10.0 50.0) 22 #t)
  (at-map!)
  (test-user:press! "+")
  (check-equal? 22 (field (camera) "zoom")))

(test "a report that is no camera is reported and changes nothing"
  (let ([before (camera)])
    (check-equal? 1
      (length (test-runner:reports-during
                (lambda () (report! (car (hosts)) '#(400.0 50.0) 8 #t)))))
    (check-equal? before (camera))))

(test "stretches are published with their ends, kinds and states, and the ones before are withdrawn"
  (map:set-kinds! m '(("Gravel" . amber)))
  (map:bring-out! m "Gravel")
  (map:set-stretches! m
    (list (map:stretch 1 2 "Gravel" '((10 . 50) (10.01 . 50.01)))
          (map:stretch 2 3 'failed '((10.01 . 50.01) (10.02 . 50.2)))))
  (test-user:settle)
  (let* ([host (car (hosts))]
         [address (attribute host "stretches")])
    (check (web:published? address))
    (check-equal? "Gravel" (attribute host "out"))
    (check-equal? '(("Gravel" . "amber")) (json-of host "kinds"))
    (check-equal? 50.2 (vector-ref (json-of host "bounds") 3))
    (map:set-stretches! m '())
    (map:bring-out! m #f)
    (test-user:settle)
    (check-equal? "" (attribute (car (hosts)) "stretches"))
    (check (not (web:published? address)))))

(test "a pin is drawn with its name and look"
  (map:set-points! m (list (map:pin 10 50 "1" 1 "Start" 'first) (map:pin 10.01 50 "2" 2)))
  (test-user:settle)
  (check-equal? '#(#(10.0 50.0 "1" 1 "Start" "first") #(10.01 50.0 "2" 2 null "way")) (json-of (car (hosts)) "points")))

(test "new lines and points leave the camera, which fits them or some places when asked"
  (report! (car (hosts)) '#(10.0 50.0) 9 #t)
  (let ([before (camera)])
    (map:set-tracks! m (list (map-test:loop-track)))
    (map:set-stretches! m (list (map:stretch 1 2 #f '((11 . 51) (11.1 . 51.1)))))
    (map:set-points! m '((11 51 "w" 1)))
    (test-user:settle)
    (check-equal? before (camera))
    (map:fit-places! m '((11 . 51.1) (11.1 . 51)))
    (test-user:settle)
    (check-equal? '#(11.0 51.0 11.1 51.1) (field (camera) "box"))
    (map:refit! m)
    (test-user:settle)
    (check-equal? #t (field (camera) "fit"))
    (map:set-stretches! m '())))

(test "a press and a drag a page tells of reach their hooks, with the modifiers in one order"
  (check-equal? '((ground (10.0 . 50.0) (control shift) #f) (line 1 2 (10.0 . 50.0) () #f))
    (hearing (lambda ()
               (post! "map-press" '("place" . #(10.0 50.0)) '("mods" . #("shift" "control")))
               (post! "map-press" '("line" . #t) '("from" . 1) '("to" . 2) '("place" . #(10.0 50.0)) '("mods" . #())))))
  (let ([drags (string->number (attribute (car (hosts)) "drags"))])
    (check-equal? '((point 1 (10.0 . 50.0)) (pulled 1 2 (10.0 . 50.0)))
      (hearing (lambda ()
                 (post! "map-drag" '("key" . 1) '("place" . #(10.0 50.0)))
                 (post! "map-drag" '("line" . #t) '("from" . 1) '("to" . 2) '("place" . #(10.0 50.0))))))
    (check-equal? (+ drags 2) (string->number (attribute (car (hosts)) "drags"))))
  (check-equal? '()
    (hearing (lambda ()
               (test-runner:reports-during (lambda () (post! "map-press" '("place" . #(400.0 50.0)))))
               (test-runner:reports-during (lambda () (post! "map-drag" '("place" . #(10.0 50.0)))))))))

(test "a device's position is marked, centred and told, and a refusal is said"
  (check-equal? '((located (10.5 . 50.5) 20))
    (hearing (lambda () (post! "map-located" '("place" . #(10.5 50.5)) '("accuracy" . 20)))))
  (check-equal? '#(10.5 50.5) (json-of (car (hosts)) "here"))
  (check-equal? '#(10.5 50.5) (field (camera) "center"))
  (check-equal? '((located #f #f)) (hearing (lambda () (post! "map-located" '("error" . "denied")))))
  (check-equal? "No position of this device: the browser refused it" (car said))
  (check-raises error? (map:locate! m)))

(test "a device asked for without being shown is marked and told, and the camera stays"
  (let ([before (camera)])
    (check-equal? '((located (11.5 . 51.5) 20))
      (hearing (lambda () (post! "map-located" '("stays" . #t) '("place" . #(11.5 51.5)) '("accuracy" . 20)))))
    (check-equal? '#(11.5 51.5) (json-of (car (hosts)) "here"))
    (check-equal? before (camera)))
  (check-raises error? (map:ask-location! m)))

(test "a pan is sent to pages apart from the camera, and counted"
  (let ([before (camera)])
    (map:pan-to! m '(11 . 51))
    (test-user:settle)
    (map:pan-to! m '(11 . 51))
    (test-user:settle)
    (check-equal? '#(2 11.0 51.0) (json-of (car (hosts)) "pan"))
    (check-equal? before (camera)))
  (check-raises assertion-violation? (map:pan-to! m '(11 . 91))))

(test "a background of the table is a ground that v reaches and a page may switch to"
  (tables:set! map:backgrounds 'topo (map:background "Topo" "https://example.org/{z}/{x}/{y}.png" "Made up"))
  (map:set-buttons! m '(ground))
  (at-map!)
  (test-user:press! "v v")
  (check-equal? "topo" (attribute (car (hosts)) "ground"))
  (check-equal? '#("Topo") (vector-map (lambda (b) (field b "label")) (json-of (car (hosts)) "backgrounds")))
  (test-user:press! "v")
  (check-equal? "streets" (attribute (car (hosts)) "ground"))
  (post! "map-switch" '("ground" . "topo"))
  (check-equal? 'topo (map:ground m))
  (map:set-buttons! m '())
  (map:set-ground! m 'streets)
  (tables:remove! map:backgrounds 'topo))

(test "shading and contours are switched by their keys and buttons"
  (at-map!)
  (test-user:press! "h c")
  (check-equal? '(contours shading) (map:terrain m))
  (post! "map-switch" '("terrain" . "shading"))
  (check-equal? '(contours) (map:terrain m))
  (map:set-terrain! m '()))

(test "with point off the map, the commands act on the buffer's only map, and with two, on neither"
  (map:set-tracks! m (list (map-test:loop-track)))
  (report! (car (hosts)) '#(10.0 50.0) 5 #t)
  (views:set-point! view 1)
  (test-user:settle)
  (test-user:press! "<f5>")
  (check-equal? 6 (field (camera) "zoom"))
  (map-test:add! b)
  (test-user:settle)
  (views:set-point! view 1)
  (check-equal? '((map:fit "no map at point")) (reported (lambda () (test-user:press! "<f6>"))))
  (check-equal? 6 (field (camera) "zoom")))

(test "what is no track, point, place or buffer is refused by name"
  (check-raises assertion-violation? (map:track 5))
  (check-raises assertion-violation? (map:track '((10 . 50))))
  (check-raises assertion-violation? (map:track '(((10 . 91)))))
  (check-raises assertion-violation? (map:track '(((181 . 0)))))
  (check-raises assertion-violation? (map:track (list (list (cons +nan.0 0)))))
  (check-raises assertion-violation? (map:set-tracks! m '(((10 . 50)))))
  (check-raises assertion-violation? (map:set-points! m '((10 50))))
  (check-raises assertion-violation? (map:set-points! m '((10 50 7))))
  (check-raises assertion-violation? (map:set-marker! m '(10 50)))
  (check-raises assertion-violation? (map:set-ground! m "no"))
  (check-raises assertion-violation? (map:set-ground! m #t))
  (check-raises assertion-violation? (map:pin 200 50 "1" 1))
  (check-raises assertion-violation? (map:pin 10 50 "1" 1 #f 'other))
  (check-raises assertion-violation? (map:stretch 1 2 'done '((10 . 50) (11 . 51))))
  (check-raises assertion-violation? (map:stretch 1 2 #f '((10 . 50))))
  (check-raises assertion-violation? (map:set-stretches! m '(x)))
  (check-raises assertion-violation? (map:set-gestures! m '(click)))
  (check-raises assertion-violation? (map:set-buttons! m '(pan)))
  (check-raises assertion-violation? (map:set-terrain! m '(relief)))
  (check-raises assertion-violation? (map:fit-places! m '()))
  (check-raises assertion-violation? (map:set-points! m '((10 50 "w" 1.5))))
  (check-raises assertion-violation? (map:select-point! m '()))
  (check-raises assertion-violation? (map:paint 'blue 2 #f #f))
  (check-raises assertion-violation? (map:set-layers! m '(water)))
  (check-raises assertion-violation? (map:make "buffer"))
  (check-raises assertion-violation? (map:atom "map")))

(test "a track is made on any thread, and a map is changed on the main thread alone"
  (let ([made (test-runner:join (fork-task (lambda (restore) (map:track '(((10 . 50) (10.1 . 50.1)))))))])
    (map:set-tracks! m (list made (map-test:loop-track)))
    (check-equal? #t (test-runner:join
                       (fork-task (lambda (restore)
                                    (guard (c [(assertion-violation? c) #t])
                                      (map:set-tracks! m (list made))
                                      #f)))))))

(test "killing the buffer withdraws the tracks and ends the map"
  (let ([paths (apply append (map (lambda (host) (vector->list (json-of host "tracks"))) (hosts)))])
    (check-equal? 3 (length paths))
    (buffers:kill! b)
    (test-user:settle)
    (check (not (exists web:published? paths)))
    (check-raises assertion-violation? (map:set-marker! m #f))
    (check-raises assertion-violation? (map:set-tracks! m '()))
    (check-raises assertion-violation? (map:make b))))

(test "an atom left of a killed buffer's map says the map is gone"
  (let ([other (buffers:make "other" "x\n")]
        [kept (buffers:make "kept" "y\n")])
    (let ([gone (map:make other)])
      (buffers:insert! kept 1 (map:atom gone))
      (layout:switch-to-buffer kept)
      (buffers:kill! other)
      (test-user:settle)
      (check-equal? '() (hosts))
      (check-equal? '("Map gone") (map test-user:element-text (test-user:elements (test-user:screen) "map-gone"))))))
