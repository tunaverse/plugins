(library (brouter profiles)
  (export sports default-preferences normalize-preferences base-profile profile-name profile-text)
  (import (chezscheme))

  (define sports '(hiking running cycling road gravel mtb))
  (define ways '(best shortest))
  (define surfaces '(any paved unpaved))
  (define avoidable '(main-roads hills steps ferries))

  (define default-preferences '((way . best) (surface . any) (signed . #f) (avoid) (trail . 3)))

  (define (%wrong message . irritants)
    (apply assertion-violation 'brouter:check-preferences message irritants))

  (define (normalize-preferences preferences)
    "Returns PREFERENCES, an association list of some of way, surface, signed, avoid and trail, with every key in order."
    (unless (and (list? preferences) (for-all pair? preferences))
      (%wrong "not an association list" preferences))
    (for-each
      (lambda (entry)
        (unless (assq (car entry) default-preferences) (%wrong "not a preference" (car entry))))
      preferences)
    (let ([value (lambda (key)
                   (cond [(assq key preferences) => cdr] [else (cdr (assq key default-preferences))]))])
      (let ([way (value 'way)] [surface (value 'surface)] [signed (value 'signed)]
            [avoid (value 'avoid)] [trail (value 'trail)])
        (unless (memq way ways) (%wrong "not a way, best or shortest" way))
        (unless (memq surface surfaces) (%wrong "not a surface: any, paved or unpaved" surface))
        (unless (boolean? signed) (%wrong "signed is not a boolean" signed))
        (unless (and (list? avoid) (for-all (lambda (a) (memq a avoidable)) avoid))
          (%wrong "not a list of main-roads, hills, steps and ferries" avoid))
        (unless (and (fixnum? trail) (fx<= 1 trail 6)) (%wrong "not a trail grade from 1 to 6" trail))
        (list (cons 'way way) (cons 'surface surface) (cons 'signed signed)
              (cons 'avoid (filter (lambda (a) (memq a avoid)) avoidable))
              (cons 'trail trail)))))

  (define (base-profile sport)
    (case sport
      [(hiking) "hiking-mountain"]
      [(running) "running"]
      [(cycling) "trekking"]
      [(road) "fastbike"]
      [(gravel) "gravel"]
      [(mtb) "mtb"]
      [else (assertion-violation 'brouter:route "not a sport of brouter:sports" sport)]))

  (define (%on-foot? sport) (memq sport '(hiking running)))

  ;; BRouter keys its cache of profiles on the sum of the parameters' hashes,
  ;; so two sets of preferences given as parameters of a request can answer
  ;; with each other's ways. Each set is a profile of its own instead.
  (define (profile-name sport preferences)
    (define (value key) (cdr (assq key preferences)))
    (apply string-append "tuna-" (symbol->string sport)
      (map (lambda (part) (format "-~a" part))
        (append
          (list (value 'way) (value 'surface))
          (if (value 'signed) '(signed) '())
          (value 'avoid)
          (if (%on-foot? sport) (list (format "t~a" (value 'trail))) '())))))

  (define (%settings sport preferences)
    (define (value key) (cdr (assq key preferences)))
    (define (avoid? what) (memq what (value 'avoid)))
    (define (flag v) (if v 1 0))
    (define shortest? (eq? (value 'way) 'shortest))
    (append
      `(("use_dynamic_range" . 0) ("waypointCatchingRange" . 250) ("processUnusedTags" . 1)
        ("tuna_avoid_main" . ,(flag (avoid? 'main-roads)))
        ("tuna_paved" . ,(flag (eq? (value 'surface) 'paved)))
        ("tuna_unpaved" . ,(flag (eq? (value 'surface) 'unpaved)))
        ("tuna_avoid_steps" . ,(flag (avoid? 'steps)))
        ("tuna_avoid_ferries" . ,(flag (avoid? 'ferries)))
        ("tuna_shortest" . ,(flag shortest?))
        ("tuna_signed_cost" . ,(if (and (value 'signed) (not (%on-foot? sport))) 0.7 0))
        ;; Without it a way cuts through somebody's driveway where that is
        ;; a few metres shorter.
        ("tuna_driveway_cost" . ,(if (eq? sport 'hiking) 0 2)))
      (if (%on-foot? sport)
          `(("SAC_scale_limit" . ,(value 'trail))
            ,@(if (value 'signed) '(("hiking_routes_preference" . 1.0)) '()))
          '())
      (if (and (eq? sport 'gravel) (eq? (value 'surface) 'unpaved)) '(("prefer_unpaved_paths" . "true")) '())
      (cond
        [(avoid? 'hills)
         (case sport
           [(cycling road) '(("uphillcost" . 80))]
           [(gravel) '(("avoid_steep_inclines" . "true") ("consider_elevation" . "true"))]
           [(mtb) '(("hills" . 1))]
           [else '(("consider_elevation" . "true"))])]
        [(and shortest? (memq sport '(cycling road))) '(("consider_elevation" . "false"))]
        [else '()])))

  (define (%lines text)
    (let ([port (open-string-input-port text)])
      (let loop ([out '()])
        (let ([line (get-line port)])
          (if (eof-object? line) (reverse out) (loop (cons line out)))))))

  (define (%words line)
    (let loop ([i 0] [start #f] [words '()])
      (define (ended) (if start (cons (substring line start i) words) words))
      (cond
        [(fx= i (string-length line)) (reverse (ended))]
        [(memv (string-ref line i) '(#\space #\tab #\=)) (loop (fx+ i 1) #f (ended))]
        [(char=? (string-ref line i) #\#) (reverse (ended))]
        [else (loop (fx+ i 1) (or start i) words)])))

  (define (%assigned line)
    (let ([words (%words line)])
      (and (pair? words) (string=? (car words) "assign") (pair? (cdr words)) (cadr words))))

  ;; mtb indents its context lines.
  (define (%starts? prefix line)
    (let ([words (%words line)])
      (and (pair? words) (string=? prefix (car words)))))

  (define (%split lines prefix)
    (let loop ([rest lines] [before '()])
      (cond
        [(null? rest) (values (reverse before) '())]
        [(%starts? prefix (car rest)) (values (reverse before) rest)]
        [else (loop (cdr rest) (cons (car rest) before))])))

  (define (%assign name value) (format "assign ~a = ~a" name value))

  ;; A global assignment is changed where it stands, since later ones are
  ;; computed from it.
  (define (%set global settings)
    (let loop ([lines global] [left settings] [out '()])
      (if (null? lines)
          (append (reverse out) (map (lambda (s) (%assign (car s) (cdr s))) left))
          (let* ([name (%assigned (car lines))]
                 [found (and name (assoc name settings))])
            (if found
                (loop (cdr lines) (remp (lambda (s) (string=? (car s) name)) left)
                  (cons (%assign name (cdr found)) out))
                (loop (cdr lines) left (cons (car lines) out)))))))

  (define (profile-text base block slopes sport preferences)
    "Returns BASE, a BRouter profile's text, as the profile of SPORT and PREFERENCES, with BLOCK, and SLOPES where BASE prices slopes, ending its way context."
    (let*-values ([(global rest) (%split (%lines base) "---context:way")]
                  [(way node) (%split rest "---context:node")])
      (let ([own-slopes? (exists (lambda (line) (equal? (%assigned line) "uphillcostfactor")) way)])
        (apply string-append
          (map (lambda (line) (string-append line "\n"))
            (append (%set global (%settings sport preferences))
                    way
                    (%lines block)
                    (if own-slopes? (%lines slopes) '())
                    node)))))))
