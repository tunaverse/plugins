#!tuna
(plugin brouter)
(import (downloads) (processes) (options) (plugins) (libcurl) (json) (prefix (brouter tiles) tiles:) (prefix (brouter profiles) profiles:)
        (only (digest) digest-port md5) (only (net tcp) tcp-listen tcp-socket-address) (only (net) socket-close!)
        (only (plugins installs) call-off-main) (only (plugins files) make-folders!))

;; The procedures here are called in a task on the main thread, where
;; downloads and processes work; each pauses its task while it waits.

(define (%string-or-false v) (or (not v) (string? v)))

(options:define-option tiles-address "https://brouter.de/brouter/segments4/" string?
  "Where the map areas and their differences are downloaded from. The default server is run by volunteers.")

(options:define-option server-address #f %string-or-false
  "The address of a BRouter server that is running already, such as \"http://127.0.0.1:17777\"; #f to run one.")

(define %agent '(("User-Agent" . "Tuna (https://github.com/tunaverse/tuna)")))

(downloads:define-artifact engine "BRouter, which finds the way" "1.7.11"
  [any (downloads:file "https://github.com/abrensch/brouter/releases/download/v1.7.11/brouter-1.7.11.zip"
         "d90c0849020d93bec4e0c194f5904b65b768db7a1af72cac3390d9cde7b2693e" 6950159 "brouter.zip")])

(define (%temurin name sha256 size)
  (downloads:file
    (string-append "https://github.com/adoptium/temurin21-binaries/releases/download/jdk-21.0.13.1%2B2/OpenJDK21U-jre_"
      name "_hotspot_21.0.13.1_2.tar.gz")
    sha256 size "jre.tar.gz"))

(downloads:define-artifact java "Java, which runs BRouter" "21.0.13.1+2"
  [linux-x86_64 (%temurin "x64_linux" "18f44fab9065217f3ba61d0eef8a7b5f3c3713aa7293001b0d4ac10ede3850f0" 52190567)]
  [linux-aarch64 (%temurin "aarch64_linux" "52bc58323d9266538a6361a3cf8365fc1186dd9510d7f33f623681c4aabb7e72" 51283573)]
  [macos-x86_64 (%temurin "x64_mac" "10cee6ba4cd83fd4613a3f0bb3ef9dddd68c68d5f3ccfcc7e456707c9e1eafe0" 41907486)]
  [macos-aarch64 (%temurin "aarch64_mac" "848feb1906c7de79de4f8391636042193fbd46eff86e26299506c4656f62c260" 47946379)])

(define (%java-size)
  (case (downloads:platform)
    [(linux-aarch64) 51283573]
    [(macos-x86_64) 41907486]
    [(macos-aarch64) 47946379]
    [else 52190567]))

(define-record-type (%need %make-need need?)
  (sealed #t)
  (fields (immutable kind need-kind) (immutable name need-name) (immutable title need-title)
          (immutable size need-size) (immutable server need-server)))

(define-condition-type &failed &error %make-failed failed?
  (reason failed-reason)
  (detail failed-detail))

(define (%fail reason detail message)
  (raise (condition (%make-failed reason detail) (make-who-condition 'brouter) (make-message-condition message))))

(define-record-type (%way %make-way way?)
  (sealed #t)
  (fields (immutable longitude way-longitude) (immutable latitude way-latitude) (immutable height way-height)
          (immutable tags way-tags) (immutable length way-length) (immutable climb way-climb)
          (immutable off-from way-off-from) (immutable off-to way-off-to) (immutable neighbours way-neighbours)))

(define (%folder . parts)
  (apply string-append (plugins:data-folder) "/brouter" (map (lambda (part) (string-append "/" part)) parts)))

(define (%areas-folder) (%folder "areas"))
(define (%area-file name) (%folder "areas" (string-append name ".rd5")))
(define (%modified-file name) (%folder "areas" (string-append name ".modified")))
(define (%engine-folder) (%folder "engine-1.7.11"))
(define (%jar) (%folder "engine-1.7.11" "brouter-1.7.11" "brouter-1.7.11-all.jar"))
(define (%java-folder) (%folder "java-21.0.13.1+2"))
(define (%unpacked-java)
  (%folder "java-21.0.13.1+2" "jdk-21.0.13.1+2-jre"
    (if (memq (downloads:platform) '(macos-x86_64 macos-aarch64)) "Contents/Home/bin/java" "bin/java")))
(define (%lookups) (%folder "engine-1.7.11" "brouter-1.7.11" "profiles2" "lookups.dat"))

(define (%check-area who name)
  (unless (and (string? name) (not (string=? name ""))
               (for-all (lambda (c) (or (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\_))) (string->list name)))
    (assertion-violation who "not an area's name, such as W110_N40" name)))

(define (%read-file path)
  (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))

(define (%write-file! path bytes)
  (let ([temporary (string-append path ".new")])
    (call-with-port (open-file-output-port temporary (file-options no-fail)) (lambda (p) (put-bytevector p bytes)))
    (rename-file temporary path)))

;; A transfer waits in libcurl, where no stop lands; closing its client
;; ends it. A pause of a task on the main thread runs its winders, so the
;; client belongs to a thread, which waits for one of its own.
(define (%call-with-client proc)
  (call-off-main
    (lambda ()
      (let ([client #f])
        (dynamic-wind
          (lambda () (unless client (set! client (make-http-client))))
          (lambda () (call-off-main (lambda () (proc client))))
          (lambda () (http-client-close! client)))))))

(define (%http client method url timeout)
  (let ([response (http-request client method url %agent #f
                    (http-options [connect-timeout 10000] [timeout timeout]))])
    (values (http-response-status response)
            (let ([length (http-response-header response "content-length")]) (and length (string->number length 10)))
            (http-response-header response "last-modified")
            (http-response-body response))))

;;; Sports, preferences and positions

(define sports profiles:sports)

(define default-preferences profiles:default-preferences)

(define (normalize-preferences preferences)
  "Returns PREFERENCES, an association list of some of way, surface, signed, avoid and trail, with every key."
  (profiles:normalize-preferences preferences))

(define (distance a b)
  "Returns the metres between A and B, each a (longitude . latitude)."
  (tiles:distance a b))

;;; Areas

(define (areas)
  "Returns the map areas on disk, each a pair of its name and its size in bytes."
  (if (file-directory? (%areas-folder))
      (map (lambda (entry)
             (cons (path-root entry)
                   (call-with-port (open-file-input-port (string-append (%areas-folder) "/" entry)) port-length)))
        (sort string<? (filter (lambda (entry) (equal? (path-extension entry) "rd5")) (directory-list (%areas-folder)))))
      '()))

(define (%area-here? name) (file-exists? (%area-file name)))

;; What the server said of an area: its size, or absent for one of open sea.
(define %server-areas (make-hashtable string-hash string=?))

;; The pages ask at every redraw, which must neither wait on a server that is
;; away nor hammer it, so a failure is remembered for a while.
(define %size-failures (make-hashtable string-hash string=?))

(define (%now) (time-second (current-time 'time-monotonic)))

(define (%area-size name)
  (or (hashtable-ref %server-areas name #f)
      (let ([failed (hashtable-ref %size-failures name #f)])
        (and failed (< (- (%now) failed) 180) 'unknown))
      (let ([url (string-append (tiles-address) name ".rd5")])
        (let ([found (guard (c [(http-error? c) #f])
                       (%call-with-client
                         (lambda (client)
                           (let-values ([(status size modified body) (%http client "HEAD" url 10000)])
                             (cond [(= status 200) (or size 'unknown)] [(= status 404) 'absent] [else #f])))))])
          (if found
              (hashtable-set! %server-areas name found)
              (hashtable-set! %size-failures name (%now)))
          (or found 'unknown)))))

(define (%host address)
  (let* ([n (string-length address)]
         [start (let loop ([i 0]) (cond [(>= (+ i 3) n) 0] [(string=? "://" (substring address i (+ i 3))) (+ i 3)] [else (loop (+ i 1))]))]
         [end (let loop ([i start]) (if (or (= i n) (char=? (string-ref address i) #\/)) i (loop (+ i 1))))])
    (substring address start end)))

(define (area-needs names)
  "Returns a need for each of the areas NAMES that is not on disk and that the server has."
  (for-each (lambda (name) (%check-area 'brouter:area-needs name)) names)
  (fold-right
    (lambda (name needs)
      (if (%area-here? name)
          needs
          (let ([size (%area-size name)])
            (if (eq? size 'absent)
                needs
                (cons (%make-need 'area name (format "Paths and roads of ~a" name)
                        (and (number? size) size) (%host (tiles-address)))
                  needs)))))
    '() names))

(define %fetched 0)

(define (area-bytes-fetched)
  "Returns how many bytes of the map area brouter:fetch! is downloading have arrived."
  %fetched)

(define (%download-area! name)
  (let ([url (string-append (tiles-address) name ".rd5")]
        [part (string-append (%area-file name) ".part")])
    (make-folders! (%areas-folder))
    ;; Else the last area's count shows until the server answers.
    (set! %fetched 0)
    (set! %stop? #f)
    (let ([modified
           (%call-with-client
             (lambda (client)
               (call-with-http-response client "GET" url %agent #f
                 ;; Without it a transfer the network dropped never ends.
                 (http-options [connect-timeout 10000] [idle-timeout 60000] [decompress #f])
                 (lambda (response body)
                   (unless (= 200 (http-response-status response))
                     (%fail 'engine name (format "~a answered ~a for ~a" (%host url) (http-response-status response) name)))
                   (let ([length (http-response-header response "content-length")])
                     (call-with-port (open-file-output-port part (file-options no-fail))
                       (lambda (out)
                         (let ([buffer (make-bytevector 65536)])
                           (let loop ()
                             (let ([n (get-bytevector-n! body buffer 0 65536)])
                               (unless (or %stop? (eof-object? n))
                                 (put-bytevector out buffer 0 n)
                                 (set! %fetched (+ %fetched n))
                                 (loop)))))))
                     (when %stop?
                       (delete-file part)
                       (%fail 'engine name (format "The download of ~a was stopped" name)))
                     (unless (or (not length) (= (string->number length 10) (call-with-port (open-file-input-port part) port-length)))
                       (delete-file part)
                       (%fail 'engine name (format "The download of ~a was cut short" name))))
                   (http-response-header response "last-modified")))))])
      (rename-file part (%area-file name))
      (when modified (%write-file! (%modified-file name) (string->utf8 modified))))))

(define (remove-area! name)
  "Deletes the map area NAME from disk."
  (%check-area 'brouter:remove-area! name)
  (delete-file (%area-file name))
  (delete-file (%modified-file name)))

;;; Java and the engine

(define %java-found #f)

(define (%java-version program)
  (let-values ([(status output errors) (processes:run program '("-version"))])
    (let* ([text (utf8->string output)] [n (string-length text)] [mark "version \""])
      (let loop ([i 0])
        (cond
          [(> (+ i (string-length mark)) n) #f]
          [(string=? mark (substring text i (+ i (string-length mark))))
           (let digits ([j (+ i (string-length mark))] [v 0])
             (if (and (< j n) (char<=? #\0 (string-ref text j) #\9))
                 (digits (+ j 1) (+ (* v 10) (- (char->integer (string-ref text j)) 48)))
                 v))]
          [else (loop (+ i 1))])))))

;; A Java of 11 or newer on the PATH wins over the download.
(define (%java)
  (or %java-found
      (let* ([found (processes:program-path "java")]
             [version (and found (%java-version found))]
             [program (cond
                        [(and version (>= version 11)) found]
                        [(file-exists? (%unpacked-java)) (%unpacked-java)]
                        [else #f])])
        (set! %java-found program)
        program)))

(define (%unpack! folder program arguments what)
  (let ([temporary (string-append folder ".new")])
    (unless (processes:program-path program)
      (%fail 'engine #f (format "Unpacking ~a needs ~a, which is not on the PATH" what program)))
    (make-folders! temporary)
    (let-values ([(status output errors) (processes:run program (arguments temporary))])
      (unless (eqv? status 0)
        (%fail 'engine #f (format "~a could not be unpacked: ~a" what (utf8->string output)))))
    (rename-file temporary folder)))

(define (%extract!)
  (unless (file-exists? (%jar))
    (%unpack! (%engine-folder) "unzip"
      (lambda (into)
        (list "-q" "-o" (downloads:path 'brouter:engine) "brouter-1.7.11/brouter-1.7.11-all.jar"
              "brouter-1.7.11/profiles2/lookups.dat" "-d" into))
      "BRouter"))
  ;; Java splits its own folder's name at each colon, which an artifact's
  ;; folder has, so it is unpacked into one of ours.
  (unless (%java)
    (%unpack! (%java-folder) "tar"
      (lambda (into) (list "-xzf" (downloads:path 'brouter:java) "-C" into))
      "Java")))

;;; The server

(define %process #f)
(define %port #f)
(define %starting #f)

(define (%plugin-folder)
  (let-values ([(source object found?)
                (default-library-search-handler 'brouter '(brouter) (library-directories) (library-extensions))])
    (string-append (path-parent source) "/brouter/profiles/")))

(define %profiles-written (make-hashtable string-hash string=?))

(define (%profile! name text)
  (unless (hashtable-contains? %profiles-written name)
    (make-folders! (%folder "profiles"))
    (%write-file! (%folder "profiles" (string-append name ".brf")) (string->utf8 (text)))
    (hashtable-set! %profiles-written name #t))
  name)

(define (%own-file name) (utf8->string (%read-file (string-append (%plugin-folder) name))))

(define (%route-profile! sport preferences)
  (%profile! (profiles:profile-name sport preferences)
    (lambda ()
      (profiles:profile-text (%own-file (string-append (profiles:base-profile sport) ".brf"))
        (%own-file "preferences.brf") (%own-file "preferences-slopes.brf") sport preferences))))

(define (%free-port)
  (let ([socket (tcp-listen "127.0.0.1" 0)])
    (let-values ([(host port) (tcp-socket-address socket)])
      (socket-close! socket)
      port)))

(define (%answers? url)
  (guard (c [(http-error? c) #f])
    (let ([client (make-http-client)])
      (dynamic-wind
        void
        (lambda () (http-request client "GET" url) #t)
        (lambda () (http-client-close! client))))))

(define (%running?) (and %process (not (processes:status %process))))

(define (%start-on! port)
  (make-folders! (%areas-folder))
  (make-folders! (%folder "profiles"))
  (make-folders! (%folder "custom"))
  (%write-file! (%folder "profiles" "lookups.dat") (%read-file (%lookups)))
  (processes:start (%java)
    (list "-Xmx256M" "-Xms64M" "-Xmn8M" "-DmaxRunningTime=120" "-cp" (%jar) "btools.server.RouteServer"
          (%areas-folder) (%folder "profiles") "../custom" (number->string port) "4" "127.0.0.1")
    (lambda (bytes end) (void))
    (lambda (status) (void))
    (processes:options [query-on-exit #f])))

;; The server says nothing once it listens, so it is asked until it
;; answers. Another program may take the free port first.
(define (%start!)
  (%extract!)
  (let try ([tries 3])
    (let* ([port (%free-port)] [url (format "http://127.0.0.1:~a/" port)])
      (set! %port #f)
      (set! %process (%start-on! port))
      (let wait ([left 200])
        (cond
          [(and (%running?) (call-off-main (lambda () (sleep (make-time 'time-duration 50000000 0)) (%answers? url))))
           (set! %port port)]
          [(and (%running?) (> left 0)) (wait (- left 1))]
          [(> tries 1) (processes:stop! %process) (try (- tries 1))]
          [else (processes:stop! %process) (%fail 'engine #f "BRouter did not start")])))))

(define (%server-url)
  (or (server-address)
      (begin
        (unless (and (%running?) %port)
          (unless (and %starting (not (eq? (task-state %starting) 'done)))
            (set! %starting
              (spawn-task (lambda (restore)
                            (guard (c [(not (cancelled? c)) c])
                              (%start!)
                              #f)))))
          (let-values ([(how detail) (join-task %starting)])
            (unless (eq? how 'returned) (%fail 'engine #f "BRouter did not start"))
            (when (car detail) (raise (car detail)))))
        (format "http://127.0.0.1:~a" %port))))

;;; Needs

(define (%needs who positions areas)
  (unless (and (list? positions) (for-all tiles:position? positions))
    (assertion-violation who "not a list of (longitude . latitude)" positions))
  (if (server-address)
      '()
      (append
        (if (or (file-exists? (%jar)) (downloads:path 'brouter:engine))
            '()
            (list (%make-need 'engine "engine" (downloads:artifact-title 'brouter:engine) 6950159 "github.com")))
        (if (or (%java) (downloads:path 'brouter:java))
            '()
            (list (%make-need 'java "java" (downloads:artifact-title 'brouter:java) (%java-size) "github.com")))
        (area-needs (areas positions)))))

;; A way near an area's edge may run into the next one, which the engine
;; passes over without a word when it is not there.
(define (%areas-beside positions)
  (list-sort string<? (tiles:tiles-near (tiles:line-samples positions) 0.05)))

(define (needs positions)
  "Returns what there is to download for ways through POSITIONS, each a (longitude . latitude): what brouter:route cannot do without, and the map areas within 0.05 degrees of the lines through them."
  (%needs 'brouter:needs positions %areas-beside))

(define (%required positions)
  (%needs 'brouter:route positions tiles:tiles-of-line))

(define %stop? #f)

(define (stop-fetch!)
  "Stops the download of a map area brouter:fetch! is making, at the next piece of it to arrive, and drops what has arrived."
  (set! %stop? #t))

(define (fetch! needs)
  "Downloads NEEDS, as brouter:needs returns them; call it once the user has agreed."
  (unless (and (list? needs) (for-all need? needs))
    (assertion-violation 'brouter:fetch! "not a list of needs" needs))
  (for-each
    (lambda (need)
      (case (need-kind need)
        [(engine) (options:with ([downloads:when-missing (downloads:missing always)]) (downloads:fetch! 'brouter:engine))]
        [(java)
         (options:with ([downloads:when-missing (downloads:missing always)]) (downloads:fetch! 'brouter:java))]
        [(area) (%download-area! (need-name need))]))
    needs))

;;; Ways

;; The server's threads are four, and a request that finds them all busy
;; ends the oldest one running.
(define %asked 0)
(define %waiting '())

(define (%release!)
  (set! %asked (- %asked 1))
  (let ([woken %waiting])
    (set! %waiting '())
    (for-each (lambda (resume) (resume void)) (reverse woken))))

;; Not by dynamic-wind, whose exit a task's every pause would run.
(define (%in-turn thunk)
  (let wait ()
    (when (>= %asked 3)
      (suspend (lambda (resume) (set! %waiting (cons resume %waiting))))
      (wait)))
  (set! %asked (+ %asked 1))
  (let ([answer (guard (c [(not (warning-only? c)) (%release!) (raise c)])
                  (thunk))])
    (%release!)
    answer))

(define (%member key object) (cdr (assoc key object)))

(define (%feature body)
  (vector-ref (%member "features" (bytevector->json body)) 0))

(define (%tags text table)
  (or (hashtable-ref table text #f)
      (let ([tags (let loop ([i 0] [start 0] [out '()])
                    (if (or (= i (string-length text)) (char=? (string-ref text i) #\space))
                        (let* ([word (substring text start i)]
                               [eq (let find ([k 0]) (cond [(= k (string-length word)) #f] [(char=? (string-ref word k) #\=) k] [else (find (+ k 1))]))]
                               [out (if eq (cons (cons (substring word 0 eq) (substring word (+ eq 1) (string-length word))) out) out)])
                          (if (= i (string-length text)) (reverse out) (loop (+ i 1) (+ i 1) out)))
                        (loop (+ i 1) start out)))])
        (hashtable-set! table text tags)
        tags)))

;; A row of the answer's messages holds the tags of the points up to the one
;; it names.
(define (%point-tags points rows)
  (let ([n (vector-length points)]
        [table (make-hashtable string-hash string=?)])
    (let ([tags (make-vector n #f)]
          [micro (lambda (v) (exact (round (* v 1000000))))])
      (let loop ([r 1] [i 0])
        (when (and (< r (vector-length rows)) (< i n))
          (let* ([row (vector-ref rows r)]
                 [lon (string->number (vector-ref row 0))]
                 [lat (string->number (vector-ref row 1))]
                 [end (let find ([j i])
                        (let ([p (vector-ref points j)])
                          (if (or (= j (- n 1)) (and (= (micro (vector-ref p 0)) lon) (= (micro (vector-ref p 1)) lat)))
                              j
                              (find (+ j 1)))))]
                 [these (%tags (vector-ref row 9) table)])
            (do ([k i (+ k 1)]) ((> k end)) (vector-set! tags k these))
            (loop (+ r 1) (+ end 1)))))
      (do ([k 0 (+ k 1)]) ((= k n) tags)
        (unless (vector-ref tags k)
          (vector-set! tags k (if (= k 0) '() (vector-ref tags (- k 1)))))))))

(define (%read-way body from to)
  (let* ([feature (%feature body)]
         [properties (%member "properties" feature)]
         [points (%member "coordinates" (%member "geometry" feature))]
         [n (vector-length points)]
         [longitude (make-flvector n)]
         [latitude (make-flvector n)]
         [height (make-flvector n +nan.0)])
    (do ([i 0 (+ i 1)]) ((= i n))
      (let ([p (vector-ref points i)])
        (flvector-set! longitude i (inexact (vector-ref p 0)))
        (flvector-set! latitude i (inexact (vector-ref p 1)))
        (when (> (vector-length p) 2) (flvector-set! height i (inexact (vector-ref p 2))))))
    (let ([place (lambda (i) (cons (flvector-ref longitude i) (flvector-ref latitude i)))])
      (%make-way longitude latitude height
        (%point-tags points (%member "messages" properties))
        (string->number (%member "track-length" properties))
        (string->number (%member "filtered ascend" properties))
        (tiles:distance from (place 0))
        (tiles:distance to (place (- n 1)))
        (if (server-address)
            '()
            (filter (lambda (name) (not (or (%area-here? name) (eq? (hashtable-ref %server-areas name #f) 'absent))))
              (%areas-beside (map place (iota n)))))))))

(define (%holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? (substring text i (+ i n)) part) (loop (+ i 1)))))))

(define (%refusal text)
  (cond
    [(%holds? text "from-position not mapped") (%fail 'far-from #f "No way is near the start")]
    [(%holds? text "to-position not mapped") (%fail 'far-to #f "No way is near the end")]
    [(or (%holds? text "target island") (%holds? text "no track found")) (%fail 'apart #f "No way joins the two points")]
    [(%holds? text "datafile")
     (let* ([name (let loop ([i 0]) (if (%holds? (substring text i (+ i 9)) "datafile ") (+ i 9) (loop (+ i 1))))]
            [name (substring text name (let loop ([i name]) (if (char=? (string-ref text i) #\.) i (loop (+ i 1)))))])
       ;; A way near an area's edge can take the engine into the next one,
       ;; which the straight line between its ends did not cross.
       (let ([needed (if (server-address) '() (area-needs (list name)))])
         (if (pair? needed)
             (%fail 'missing needed "The way needs downloads")
             (%fail 'no-data name (format "There is no map data of ~a" name)))))]
    [(%holds? text "timeout") (%fail 'timeout #f "Finding the way took too long")]
    [else (%fail 'engine #f (if (string=? text "") "BRouter failed" text))]))

(define (%ask query)
  (let ([url (string-append (%server-url) "/brouter?" query)])
    (guard (c [(http-error? c) (%fail 'engine #f "BRouter did not answer")])
      (%call-with-client
        (lambda (client)
          (let-values ([(status size modified body) (%http client "GET" url 150000)])
            (values status body)))))))

(define (%lonlat position) (format "~,6f,~,6f" (inexact (car position)) (inexact (cdr position))))

(define (route from to sport preferences)
  "Returns the way from FROM to TO, each a (longitude . latitude), for SPORT, one of brouter:sports, and PREFERENCES, an association list that brouter:normalize-preferences accepts. Raises a brouter:failed condition when there is none."
  (unless (and (tiles:position? from) (tiles:position? to))
    (assertion-violation 'brouter:route "not two (longitude . latitude)" from to))
  (unless (memq sport profiles:sports) (assertion-violation 'brouter:route "not a sport of brouter:sports" sport))
  (let ([preferences (profiles:normalize-preferences preferences)])
    (let ([missing (%required (list from to))])
      (unless (null? missing) (%fail 'missing missing "The way needs downloads")))
    (%in-turn
      (lambda ()
        (let*-values ([(server) (%server-url)]
                      [(profile) (%route-profile! sport preferences)]
                      [(status body) (%ask (format "lonlats=~a%7C~a&profile=~a&format=geojson" (%lonlat from) (%lonlat to) profile))])
          (cond
            [(= status 200) (call-off-main (lambda () (%read-way body from to)))]
            [else (%refusal (utf8->string body))]))))))

(define (nearest position)
  "Returns the position on the way nearest to POSITION, or #f when the areas on disk hold none near it."
  (unless (tiles:position? position) (assertion-violation 'brouter:nearest "not a (longitude . latitude)" position))
  (and (null? (%required (list position)))
       (%in-turn
         (lambda ()
           (let*-values ([(server) (%server-url)]
                         [(profile) (%profile! "tuna-nearest" (lambda () (%own-file "trekking.brf")))]
                         [(status body) (%ask (format "lonlats=~a&profile=~a&format=geojson&engineMode=2" (%lonlat position) profile))])
             (and (= status 200)
                  (let ([p (%member "coordinates" (%member "geometry" (%feature body)))])
                    (cons (vector-ref p 0) (vector-ref p 1)))))))))

;;; Updates

(define (%md5 path)
  (call-with-port (open-file-input-port path)
    (lambda (p)
      (apply string-append
        (map (lambda (b) (format "~2,'0x" b)) (bytevector->u8-list (digest-port md5 p)))))))

;; The server keeps a difference from each recent version of an area to its
;; newest, an empty one from the newest itself.
(define (%update-area! name)
  (let ([file (%area-file name)])
    (let*-values ([(hash) (call-off-main (lambda () (string-downcase (%md5 file))))]
                  [(status body)
                   (%call-with-client
                     (lambda (client)
                       (let-values ([(status size modified body)
                                     (%http client "GET" (format "~adiff/~a/~a.df5" (tiles-address) name hash) 150000)])
                         (values status body))))])
      (cond
        [(and (= status 200) (= (bytevector-length body) 0)) 'current]
        [(= status 200)
         (let ([difference (string-append file ".df5")] [updated (string-append file ".part")])
           (%write-file! difference body)
           (let-values ([(status output errors)
                         (processes:run (%java) (list "-cp" (%jar) "btools.mapaccess.Rd5DiffTool" file difference updated))])
             (delete-file difference)
             (cond
               [(and (eqv? status 0) (file-exists? updated)) (rename-file updated file) 'updated]
               [else (%download-area! name) 'downloaded])))]
        [(= status 404) (%download-area! name) 'downloaded]
        [else 'failed]))))

(define (update-areas!)
  "Brings each map area on disk up to date, by its difference where the server has one, and returns pairs of each area's name and current, updated, downloaded or failed."
  (let ([missing (filter (lambda (need) (not (eq? (need-kind need) 'area))) (needs '()))])
    (unless (null? missing) (%fail 'missing missing "Updating needs BRouter")))
  (%extract!)
  (let ([results (map (lambda (area)
                        (let ([name (car area)])
                          (cons name (guard (c [(or (http-error? c) (failed? c)) 'failed]) (%update-area! name)))))
                   (areas))])
    (when (%running?) (processes:stop! %process))
    results))
