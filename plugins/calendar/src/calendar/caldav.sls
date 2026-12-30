#!tuna
(plugin (calendar caldav))
(import (calendar secrets) (libcurl) (xml read) (url))

;; Every other method changes something on the server. These two go to an
;; event's address in a calendar allow-writes! named, and nowhere else.
(define %reading-methods '("GET" "PROPFIND" "REPORT" "OPTIONS"))
(define %writing-methods '("PUT" "DELETE"))

(define-condition-type &caldav &error %make-failure failure?
  (kind failure-kind)
  (detail failure-detail))

(define %messages
  '((method . "this would change something on the server that is not an event of yours, which is not done")
    (address . "that is no address of a server")
    (insecure . "the password goes over HTTPS only")
    (host . "the password does not go to that host")
    (unauthorized . "the server refused the password")
    (wait . "the server asks to wait")
    (offline . "the server cannot be reached")
    (slow . "the server did not finish its answer in time")
    (too-large . "the server sent more than is read")
    (certificate . "the server's certificate is not trusted")
    (redirects . "the server redirects on and on")
    (status . "the server answered with an error")
    (damaged . "the server's answer cannot be read")
    (not-caldav . "no calendar service was found there")))

(define (%fail kind detail)
  (raise (condition (%make-failure kind detail) (make-who-condition 'calendar)
           (make-message-condition (cdr (assq kind %messages))))))

(define (failure-text c)
  "Returns the words for the failure C, naming its host or status where it has one; none of them are the server's."
  (let ([text (condition-message c)] [detail (failure-detail c)])
    (cond
      [(not detail) text]
      [(eq? 'wait (failure-kind c)) (format "~a (~a seconds)" text detail)]
      [else (format "~a (~a)" text detail)])))

(define-record-type (%session %make-session session?)
  (sealed #t)
  (fields client canceller authorize most-bytes hosts
          (mutable challenged %session-challenged %session-challenged-set!)
          (mutable writable %session-writable %session-writable-set!)))

(define (%starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix))
       (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%ends-with? s suffix)
  (let ([n (string-length s)] [m (string-length suffix)])
    (and (fx>= n m) (string=? (substring s (fx- n m) n) suffix))))

(define (%index-of s part from)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i from])
      (cond
        [(fx> (fx+ i m) n) #f]
        [(let same ([j 0]) (or (fx= j m) (and (char=? (string-ref s (fx+ i j)) (string-ref part j)) (same (fx+ j 1))))) i]
        [else (loop (fx+ i 1))]))))

(define (%without-cr bytes)
  "Returns BYTES with each CR before an LF gone, and every other byte as it is."
  (let-values ([(port take) (open-bytevector-output-port)])
    (let ([n (bytevector-length bytes)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) (take))
        (unless (and (fx= (bytevector-u8-ref bytes i) 13) (fx< (fx+ i 1) n) (fx= (bytevector-u8-ref bytes (fx+ i 1)) 10))
          (put-u8 port (bytevector-u8-ref bytes i)))))))

(define (%with-cr bytes)
  (let-values ([(port take) (open-bytevector-output-port)])
    (let ([n (bytevector-length bytes)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) (take))
        (when (and (fx= (bytevector-u8-ref bytes i) 10) (or (fx= i 0) (not (fx= (bytevector-u8-ref bytes (fx- i 1)) 13))))
          (put-u8 port 13))
        (put-u8 port (bytevector-u8-ref bytes i))))))

(define (%loopback? host)
  (and (member host '("127.0.0.1" "localhost" "[::1]")) #t))

(define (%host-text u) (host->string (url-host u)))

(define (%authority u)
  (if (url-port u)
      (format "~a:~a" (%host-text u) (url-port u))
      (%host-text u)))

(define (%web-url text base)
  (let ([u (string->url text (and base (string->url base)))])
    (and u
         (member (url-scheme u) '("http" "https"))
         (url-host u)
         (not (string=? "" (%host-text u)))
         (string=? "" (url-username u))
         (string=? "" (url-password u))
         u)))

;; A proxy would be handed the password of a plain request.
(define (%plain-allowed? u)
  (and (%loopback? (%host-text u))
       (not (getenv "http_proxy"))
       (not (getenv "ALL_PROXY"))
       (not (getenv "all_proxy"))))

(define (server-url text)
  "Returns the address TEXT in the form requests take, adding https:// to a bare host, or #f when it is none, names a user, or is plain HTTP beyond this computer."
  (let* ([text (if (%index-of text "://" 0) text (string-append "https://" text))]
         [u (%web-url text #f)])
    (and u
         (or (string=? "https" (url-scheme u)) (%plain-allowed? u))
         (url->string u))))

(define (url-authority url)
  "Returns the host of URL, with its port where the address names one."
  (%authority (string->url url)))

(define (allows? hosts url)
  "Returns whether the password may go to URL: HOSTS holds hosts as url-authority names them, and *.DOMAIN for every host below DOMAIN."
  (let* ([u (%web-url url #f)] [authority (and u (%authority u))])
    (and u
         (or (string=? "https" (url-scheme u)) (%plain-allowed? u))
         (exists (lambda (entry)
                   (if (%starts-with? entry "*.")
                       (and (not (url-port u)) (%ends-with? (%host-text u) (substring entry 1 (string-length entry))))
                       (string=? entry authority)))
           hosts)
         #t)))

(define make-session
  (case-lambda
    [(hosts authorize)
     (make-session hosts authorize #f 120 (* 64 1024 1024))]
    [(hosts authorize ca-file seconds most-bytes)
     (unless (and (list? hosts) (for-all string? hosts))
       (assertion-violation 'calendar/caldav:make-session "not a list of hosts" hosts))
     (unless (procedure? authorize)
       (assertion-violation 'calendar/caldav:make-session "not a procedure" authorize))
     (let ([canceller (make-http-canceller)])
       (%make-session
         (make-http-client
           (http-options [connect-timeout 30000] [idle-timeout 60000] [timeout (* 1000 seconds)]
                         [max-redirects 0] [ca-file ca-file] [canceller canceller]))
         canceller authorize most-bytes hosts '() '()))]))

(define (cancel! s)
  "Ends the requests of the session S, from any thread."
  (http-cancel! (%session-canceller s)))

(define (session-close! s)
  (http-client-close! (%session-client s)))

(define (allow-writes! s calendars)
  "Lets the session S send PUT and DELETE to the events of the calendars at the URLs CALENDARS, those the server says are writable, and of no other."
  (%session-writable-set! s calendars))

(define (%event-of-writable? s url)
  (let ([u (%web-url url #f)])
    (and u
         (not (url-query u))
         (not (url-fragment u))
         (exists (lambda (calendar)
                   (and (%member-name calendar url)
                        (string=? (url-scheme u) (url-scheme (string->url calendar)))))
           (%session-writable s))
         #t)))

;; The only way out of this module, so that no request can change anything on
;; a server but an event of a writable calendar, take the password to another
;; host, or carry it in a condition.
(define (send-request s method url headers body)
  "Sends one request of the session S and returns its status, response and body, following no redirect. METHOD is one that reads, or one that writes an event allow-writes! lets it."
  (define (receive response port)
    (let-values ([(out take) (open-bytevector-output-port)])
      (let loop ([size 0])
        (let ([piece (get-bytevector-some port)])
          (if (eof-object? piece)
              (values (http-response-status response) response (take))
              (let ([size (fx+ size (bytevector-length piece))])
                (when (fx> size (%session-most-bytes s)) (%fail 'too-large #f))
                (put-bytevector out piece)
                (loop size)))))))
  (unless (or (member method %reading-methods)
              (and (member method %writing-methods) (%event-of-writable? s url)))
    (%fail 'method #f))
  (unless (allows? (%session-hosts s) url)
    (let ([u (%web-url url #f)])
      (cond
        [(not u) (%fail 'address #f)]
        [(not (or (string=? "https" (url-scheme u)) (%plain-allowed? u))) (%fail 'insecure #f)]
        ;; A host that holds the password is neither named nor asked about.
        [else (%fail 'host (let ([host (%authority u)]) (and (equal? host (calendar/secrets:shown host)) host)))])))
  (let ([host (url-authority url)])
    (guard (c [(failure? c) (raise c)]
              [(http-timeout? c) (%fail 'slow host)]
              [(http-cancelled? c) (%fail 'offline host)]
              [(http-error? c)
               (%fail (if (memq (http-error-code c)
                                '(peer-failed-verification ssl-connect-error ssl-cacert-badfile ssl-issuer-error))
                          'certificate
                          'offline)
                 host)]
              ;; What the library raises of a request holds its headers.
              [(serious-condition? c) (%fail 'offline host)])
      (call-with-http-response (%session-client s) method url headers body receive))))

(define (%redirect? status) (memv status '(301 302 303 307 308)))

(define (%seconds text)
  (and text
       (for-all char-numeric? (string->list text))
       (fx< 0 (string-length text) 7)
       (string->number text)))

(define (%request s method url headers body)
  (let follow ([url url] [hops 0])
    (define (attempt authorization)
      (send-request s method url
        (append (if authorization (list (cons "Authorization" authorization)) '())
          (cons '("User-Agent" . "Tuna") headers))
        body))
    (define origin (and (allows? (%session-hosts s) url) (url-authority url)))
    (define (answered status response bytes)
      (cond
        ;; A write goes where it was sent or nowhere.
        [(and (%redirect? status) (not (member method %writing-methods)))
         (let* ([location (http-response-header response "location")]
                [next (and location (%web-url location url))])
           (unless next (%fail 'status status))
           (when (= hops 5) (%fail 'redirects #f))
           ;; Plain HTTP is allowed to this computer, but not as a way down from HTTPS.
           (when (and (string=? "https" (url-scheme (string->url url))) (string=? "http" (url-scheme next)))
             (%fail 'insecure #f))
           (follow (url->string next) (+ hops 1)))]
        [(memv status '(429 503))
         (%fail 'wait (%seconds (http-response-header response "retry-after")))]
        [else (values status response bytes url)]))
    ;; The password is sent only to a host that asked for it, so that a
    ;; website looked at for a calendar service never gets it.
    (let ([known? (and origin (member origin (%session-challenged s)))])
      (let-values ([(status response bytes)
                    (attempt (and known? ((%session-authorize s) #f)))])
        (if (= status 401)
            (let ([authorization ((%session-authorize s) (and known? #t))])
              (unless authorization (%fail 'unauthorized (url-authority url)))
              (unless known? (%session-challenged-set! s (cons origin (%session-challenged s))))
              (let-values ([(status response bytes) (attempt authorization)])
                (if (= status 401)
                    (%fail 'unauthorized (url-authority url))
                    (answered status response bytes))))
            (answered status response bytes))))))

(define %dav "DAV:")
(define %cal "urn:ietf:params:xml:ns:caldav")
(define %apple "http://apple.com/ns/ical/")
(define %server "http://calendarserver.org/ns/")

(define (%children element namespace name)
  (filter (lambda (c)
            (and (xml-element? c)
                 (equal? (xml-tag-namespace c) namespace)
                 (string=? (xml-tag-name c) name)))
    (xml-element-children element)))

(define (%child element namespace name)
  (let ([found (%children element namespace name)])
    (and (pair? found) (car found))))

(define (%text element)
  (apply string-append (filter string? (xml-element-children element))))

(define (%multistatus status bytes)
  (unless (= status 207) (%fail 'status status))
  (let ([document (guard (c [(xml-error? c) (%fail 'damaged #f)])
                    (read-xml bytes))])
    (when (exists xml-doctype? (xml-document-children document)) (%fail 'damaged #f))
    (let ([root (xml-document-root document)])
      (unless (and (equal? (xml-tag-namespace root) %dav) (string=? (xml-tag-name root) "multistatus"))
        (%fail 'damaged #f))
      root)))

(define (%status-code line)
  (let* ([space (%index-of line " " 0)]
         [end (and space (fx+ space 4))])
    (and end (fx<= end (string-length line)) (string->number (substring line (fx+ space 1) end) 10))))

(define (%response-status element)
  (let ([status (%child element %dav "status")])
    (and status (%status-code (%text status)))))

(define (%href element)
  (let ([href (%child element %dav "href")])
    (unless href (%fail 'damaged #f))
    (%text href)))

(define (%properties element)
  (apply append
    (map (lambda (propstat)
           (let ([status (%child propstat %dav "status")] [prop (%child propstat %dav "prop")])
             (if (and prop status (eqv? (%status-code (%text status)) 200))
                 (filter xml-element? (xml-element-children prop))
                 '())))
      (%children element %dav "propstat"))))

(define (%property properties namespace name)
  (find (lambda (p)
          (and (equal? (xml-tag-namespace p) namespace) (string=? (xml-tag-name p) name)))
    properties))

(define (%hrefs-of properties namespace name)
  (let ([p (%property properties namespace name)])
    (if p (map %text (%children p %dav "href")) '())))

(define (%escape s)
  (let-values ([(out take) (open-string-output-port)])
    (string-for-each
      (lambda (c)
        (case c
          [(#\&) (put-string out "&amp;")]
          [(#\<) (put-string out "&lt;")]
          [(#\>) (put-string out "&gt;")]
          [else (put-char out c)]))
      s)
    (take)))

(define (%xml root . content)
  (string->utf8
    (apply string-append
      "<?xml version=\"1.0\" encoding=\"utf-8\"?><" root
      " xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\" xmlns:a=\"http://apple.com/ns/ical/\">"
      (append content (list "</" root ">")))))

(define %xml-headers '(("Content-Type" . "application/xml; charset=utf-8")))

(define (%propfind s url depth . names)
  (%request s "PROPFIND" url (cons (cons "Depth" depth) %xml-headers)
    (%xml "d:propfind" "<d:prop>" (apply string-append (map (lambda (n) (string-append "<" n "/>")) names))
      "</d:prop>")))

;; A server can name any host; send-request refuses one the password may not
;; go to.
(define (%resolve base href)
  (let ([u (%web-url href base)])
    (and u (url->string u))))

(define (%find-property-href s url name namespace local)
  (let-values ([(status response bytes at) (%propfind s url "0" name)])
    (let ([href (exists (lambda (r)
                          (let ([hrefs (%hrefs-of (%properties r) namespace local)])
                            (and (pair? hrefs) (car hrefs))))
                  (%children (%multistatus status bytes) %dav "response"))])
      (and href (%resolve at href)))))

(define (%find-principal s url)
  (let* ([u (string->url url)]
         [well-known (%resolve url "/.well-known/caldav")]
         [candidates (if (member (url-path u) '("" "/")) (list well-known url) (list url well-known))])
    (let loop ([candidates candidates])
      (if (null? candidates)
          (%fail 'not-caldav (url-authority url))
          (or (guard (c [(and (failure? c) (memq (failure-kind c) '(status damaged redirects))) #f])
                (%find-property-href s (car candidates) "d:current-user-principal" %dav "current-user-principal"))
              (loop (cdr candidates)))))))

(define-record-type (calendar %make-calendar calendar?)
  (sealed #t)
  (fields (immutable url calendar-url) (immutable name calendar-name) (immutable color calendar-color)
          (immutable writable? calendar-writable?) (immutable shared? calendar-shared?) (immutable sync? calendar-sync?)))

(define (%slashed url)
  (if (%ends-with? url "/") url (string-append url "/")))

(define (%calendar-of s home response)
  (let* ([properties (%properties response)]
         [type (%property properties %dav "resourcetype")]
         [url (%resolve home (%href response))]
         [components (%property properties %cal "supported-calendar-component-set")])
    (and type url (%child type %cal "calendar")
         (or (not components)
             (exists (lambda (comp) (equal? (xml-attribute-ref comp "name") "VEVENT"))
               (%children components %cal "comp")))
         (let ([name (%property properties %dav "displayname")]
               [color (%property properties %apple "calendar-color")]
               [privileges (%property properties %dav "current-user-privilege-set")]
               [reports (%property properties %dav "supported-report-set")])
           (%make-calendar (%slashed url)
             (if name (%text name) "")
             (and color (%text color))
             (and (or (not privileges)
                      (exists (lambda (p)
                                (or (%child p %dav "write") (%child p %dav "write-content") (%child p %dav "all")))
                        (%children privileges %dav "privilege")))
                  #t)
             (and (or (%child type %server "shared") (%child type %server "shared-owner")) #t)
             (and reports
                  (exists (lambda (supported)
                            (let ([report (%child supported %dav "report")])
                              (and report (%child report %dav "sync-collection") #t)))
                    (%children reports %dav "supported-report"))
                  #t))))))

(define (%address href)
  (let ([text (string-downcase href)])
    (and (%starts-with? text "mailto:") (substring text 7 (string-length text)))))

(define (discover s url)
  "Returns, for the service at URL, the calendar home's URL, your addresses and the calendars that hold events."
  (let* ([principal (%find-principal s url)])
    (let-values ([(status response bytes at)
                  (%propfind s principal "0" "c:calendar-home-set" "c:calendar-user-address-set")])
      (let* ([properties (apply append (map %properties (%children (%multistatus status bytes) %dav "response")))]
             [homes (%hrefs-of properties %cal "calendar-home-set")]
             [home (and (pair? homes) (%resolve at (car homes)))])
        (unless home (%fail 'not-caldav (url-authority principal)))
        (let-values ([(status response bytes at)
                      (%propfind s (%slashed home) "1" "d:resourcetype" "d:displayname" "a:calendar-color"
                        "c:supported-calendar-component-set" "d:current-user-privilege-set" "d:supported-report-set")])
          (values (%slashed home)
            (filter values (map %address (%hrefs-of properties %cal "calendar-user-address-set")))
            (filter values
              (map (lambda (r) (%calendar-of s at r))
                (%children (%multistatus status bytes) %dav "response")))))))))

(define (%segments url)
  (map percent-decode (url-path-segments (string->url url))))

(define (%folder-segments url)
  (let ([segments (%segments url)])
    (if (and (pair? segments) (string=? "" (car (reverse segments))))
        (reverse (cdr (reverse segments)))
        segments)))

(define (%member-name calendar href)
  (let* ([url (%resolve calendar href)]
         [folder (and url (string=? (url-authority url) (url-authority calendar)) (%folder-segments calendar))])
    (and folder
         (let ([segments (%segments url)])
           (and (fx= (length segments) (fx+ 1 (length folder)))
                (for-all string=? folder (list-head segments (length folder)))
                (let ([name (car (last-pair segments))])
                  (and (not (member name '("" "." "..")))
                       (not (%index-of name "/" 0))
                       name)))))))

(define (%etag properties)
  (let ([etag (%property properties %dav "getetag")])
    (and etag (%text etag))))

;; Some servers answer 207 for a calendar that is not there, and say 404 of it
;; inside; read as an empty listing, that would delete its events here.
(define (%missing? calendar response)
  (and (memv (%response-status response) '(404 410))
       (let ([url (%resolve calendar (%href response))])
         (and url (equal? (%folder-segments url) (%folder-segments calendar))))))

(define (%check-there calendar responses)
  (when (exists (lambda (r) (%missing? calendar r)) responses) (%fail 'status 404)))

;; CALENDAR is the folder the server answered from, which a redirect may
;; have moved.
(define (%members calendar responses)
  (%check-there calendar responses)
  (let loop ([rest responses] [found '()])
    (if (null? rest)
        (reverse found)
        (let* ([href (%href (car rest))]
               [name (%member-name calendar href)]
               [gone? (eqv? (%response-status (car rest)) 404)]
               [etag (and (not gone?) (%etag (%properties (car rest))))])
          (loop (cdr rest)
            ;; One listed without an ETag is there all the same.
            (if name
                (cons (list name href etag gone?) found)
                found))))))

(define (collection-token s calendar)
  "Returns the token sync-changes goes on from for CALENDAR as it now is, or \"\"."
  (let-values ([(status response bytes at) (%propfind s calendar "0" "d:sync-token")])
    (let* ([responses (%children (%multistatus status bytes) %dav "response")]
           [token (begin (%check-there at responses)
                         (exists (lambda (r) (%property (%properties r) %dav "sync-token")) responses))])
      (if token (%text token) ""))))

(define (list-members s calendar)
  "Returns the members of the calendar at the URL CALENDAR, each a list of its name, href, ETag, #f where the server gives none, and whether it is gone, and the URL the server answered from."
  (let-values ([(status response bytes at) (%propfind s calendar "1" "d:getetag")])
    (values (%members at (%children (%multistatus status bytes) %dav "response"))
      (%slashed at))))

(define (count-events s calendar)
  "Returns how many members of the calendar at the URL CALENDAR hold an event, or #f when the server does not say."
  (let-values ([(status response bytes at)
                (%request s "REPORT" calendar (cons '("Depth" . "1") %xml-headers)
                  (%xml "c:calendar-query" "<d:prop><d:getetag/></d:prop>"
                    "<c:filter><c:comp-filter name=\"VCALENDAR\"><c:comp-filter name=\"VEVENT\"/></c:comp-filter></c:filter>"))])
    (and (= status 207)
         (length (%members at (%children (%multistatus status bytes) %dav "response"))))))

(define (sync-changes s calendar token)
  "Returns the members of CALENDAR changed since TOKEN, as list-members gives them, the new token, whether more are to follow, and the URL the server answered from; or four #f when the server no longer knows TOKEN."
  (let-values ([(status response bytes at)
                (%request s "REPORT" calendar (cons '("Depth" . "0") %xml-headers)
                  (%xml "d:sync-collection" "<d:sync-token>" (%escape token) "</d:sync-token>"
                    "<d:sync-level>1</d:sync-level><d:prop><d:getetag/></d:prop>"))])
    ;; A server refuses a token it no longer knows with one of several codes.
    (if (and (not (string=? token "")) (memv status '(400 403 409 410 412)))
        (values #f #f #f #f)
        (let* ([root (%multistatus status bytes)]
               [responses (%children root %dav "response")]
               [new (%child root %dav "sync-token")]
               [own (%folder-segments at)]
               [truncated (exists (lambda (r)
                                    (and (eqv? (%response-status r) 507)
                                         (let ([url (%resolve at (%href r))])
                                           (and url (equal? own (%folder-segments url))))))
                            responses)])
          (unless new (%fail 'damaged #f))
          (values (%members at responses) (%text new) (and truncated #t) (%slashed at))))))

(define (multiget s calendar hrefs)
  "Returns, for the members of CALENDAR at HREFS, lists of the name, ETag and iCalendar data, with LF line ends, of each the server gives."
  (if (null? hrefs)
      '()
      (let-values ([(status response bytes at)
                    (%request s "REPORT" calendar (cons '("Depth" . "1") %xml-headers)
                      (%xml "c:calendar-multiget" "<d:prop><d:getetag/><c:calendar-data/></d:prop>"
                        (apply string-append
                          (map (lambda (href) (string-append "<d:href>" (%escape href) "</d:href>")) hrefs))))])
        (fold-right
          (lambda (r found)
            (let* ([properties (%properties r)]
                   [data (%property properties %cal "calendar-data")]
                   [etag (%etag properties)]
                   [name (%member-name at (%href r))])
              (if (and data etag name)
                  (cons (list name etag (%without-cr (string->utf8 (%text data)))) found)
                  found)))
          '()
          (%children (%multistatus status bytes) %dav "response")))))

(define (fetch s calendar href)
  "Returns the ETag and iCalendar data, with LF line ends, of the member of CALENDAR at HREF, or two #f when it is gone."
  (let ([url (%resolve calendar href)])
    (unless (and url (%member-name calendar href)) (%fail 'address #f))
    (let-values ([(status response bytes at) (%request s "GET" url '() #f)])
      (case status
        [(200)
         (values (or (http-response-header response "etag") "")
           (%without-cr bytes))]
        [(404 410) (values #f #f)]
        [else (%fail 'status status)]))))

(define (member-url calendar name)
  "Returns the address of the member NAME of the calendar at the URL CALENDAR."
  (let ([url (%resolve calendar (percent-encode name component-percent-encode-set))])
    (unless (and url (equal? name (%member-name calendar url))) (%fail 'address #f))
    url))

(define (%plain-words text)
  (let loop ([chars (string->list text)] [out '()] [space? #t] [tag? #f] [n 0])
    (cond
      [(or (null? chars) (= n 200)) (list->string (reverse out))]
      [tag? (loop (cdr chars) out space? (not (char=? (car chars) #\>)) n)]
      [(char=? (car chars) #\<) (loop (cdr chars) out space? #t n)]
      [(or (char-whitespace? (car chars)) (< (char->integer (car chars)) 32))
       (if space?
           (loop (cdr chars) out #t #f n)
           (loop (cdr chars) (cons #\space out) #t #f (+ n 1)))]
      [else (loop (cdr chars) (cons (car chars) out) #f #f (+ n 1))])))

;; A DAV error names what it refused by its elements, such as
;; need-privileges, and others say it in text.
(define (%server-words bytes)
  (let ([named (guard (c [(not (warning-only? c)) #f])
                 (let ([root (xml-document-root (read-xml bytes))])
                   (and (string=? (xml-tag-name root) "error")
                        (let ([names (map xml-tag-name (filter xml-element? (xml-element-children root)))])
                          (and (pair? names)
                               (fold-left (lambda (words name) (string-append words ", " name)) (car names) (cdr names)))))))])
    (or named
        (guard (c [(not (warning-only? c)) ""])
          (%plain-words (utf8->string bytes))))))

(define (%refusal status bytes)
  (let ([words (%server-words bytes)])
    (values status
      (cond
        [(string=? words "") (format "HTTP ~a" status)]
        [(calendar/secrets:shown words) => (lambda (words) (format "~a (HTTP ~a)" words status))]
        [else (format "HTTP ~a" status)]))))

(define (%written s method calendar name headers body)
  (let-values ([(status response bytes at) (%request s method (member-url calendar name) headers body)])
    (if (memv status '(200 201 204))
        (values status #f)
        (%refusal status bytes))))

(define (%condition etag)
  "Returns the header that makes a write only of the version ETAG names, or of no version for #f."
  (cond
    [(not etag) '("If-None-Match" . "*")]
    [(exists (lambda (c) (< (char->integer c) 32)) (string->list etag)) (%fail 'damaged #f)]
    [else (cons "If-Match" etag)]))

(define (put! s calendar name data etag)
  "Puts the iCalendar DATA at the member NAME of the calendar at the URL CALENDAR, in place of the version ETAG, or as a new one for #f. Returns the status, and what the server said when it did not take it, else #f."
  (%written s "PUT" calendar name
    (list '("Content-Type" . "text/calendar; charset=utf-8") (%condition etag))
    (%with-cr data)))

(define (delete! s calendar name etag)
  "Deletes the version ETAG of the member NAME of the calendar at the URL CALENDAR. Returns the status, and what the server said when it did not, else #f."
  (%written s "DELETE" calendar name (list (%condition etag)) #f))

(define (mails-guests? s url)
  "Returns whether the server at URL mails the guests of an event itself."
  (let-values ([(status response bytes at) (%request s "OPTIONS" url '() #f)])
    (and (exists (lambda (header)
                   (and (string-ci=? "dav" (car header))
                        (%index-of (string-downcase (cdr header)) "calendar-auto-schedule" 0)
                        #t))
           (http-response-headers response))
         #t)))

(define (calendar-gone s url)
  "Asks the address URL of a calendar the server no longer lists. Returns gone when it refuses it too, the address it has moved to when it answers from another, else #f: an error that says nothing of the calendar leaves it."
  (guard (c [(failure? c) #f])
    (let-values ([(status response bytes at) (%propfind s url "0" "d:resourcetype")])
      (cond
        [(memv status '(401 403)) #f]
        [(<= 400 status 499) 'gone]
        [(not (= status 207)) #f]
        [(exists (lambda (r) (%missing? at r)) (%children (%multistatus status bytes) %dav "response")) 'gone]
        [(not (string=? (%slashed at) (%slashed url))) (%slashed at)]
        [else #f]))))
