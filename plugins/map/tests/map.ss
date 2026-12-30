#!tuna
(import (tuna) (test) (test-runner) (test-user) (web) (buffers) (document) (views) (layout) (keys) (editing) (json)
        (ask) (options) (map) (map-test))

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
