#!tuna
(plugin (health pairing))
(import (health store) (health receiver) (health text) (health days) (health series) (health qr)
        (ask) (buffers) (commands) (document) (haml) (hooks) (keys) (kill-ring) (layout) (modes) (tables) (ui) (views))

(define %name "*Health pairing*")

(tables:define-table keymap "Keys on the pairing page.")

(tables:define-table %pair-keymap "Clicks on a button that pairs a phone.")

(tables:define-table %copy-keymap "Clicks on a button that copies the address or the secret.")

(tables:define-table %withdraw-keymap "Clicks on a button that withdraws a phone.")

(hooks:define-hook mode-hook "Called in the pairing page as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Pairing") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define (%refuse node edit) #f)

(define (%attribute node key) (document:node-attribute node key #f))

(define (%draw-page node view) (haml (:div.health-pairing (views:draw-children view node))))

;; No paragraph holds a buffer's lines: each is a div, which would end it.
(define (%draw-heading node view) (haml (:h2 (views:draw-children view node))))

(define (%draw-text node view) (haml (:div.health-pairing-text (views:draw-children view node))))

(define (%draw-card node view) (haml (:div.health-pairing-card (views:draw-children view node))))

(define (%draw-steps node view) (haml (:div.health-pairing-steps (views:draw-children view node))))

;; A code is dark on light in both themes: scanners read it so.
(define (%draw-code node view)
  (let* ([matrix (qr-encode (string->utf8 (%attribute node 'href)))]
         [size (vector-length matrix)])
    (haml (:div.health-pairing-code
            (:svg ([viewBox (format "-4 -4 ~a ~a" (+ size 8) (+ size 8))] [role "img"] [aria-label "QR code of the pairing link"]
                   [shape-rendering "crispEdges"])
              (:rect ([x "-4"] [y "-4"] [width (+ size 8)] [height (+ size 8)] [fill "#fff"]))
              (:path ([fill "#000"] [d (qr-path matrix)])))
            (:span "Scan this with the app")))))

;; A link the browser follows itself: the phone does not open an app from
;; an address that comes back from a round trip.
(define (%draw-link node view)
  (haml (:div.ui-row (:a.ui-button.health-pairing-link ([href (%attribute node 'href)]) (views:draw-children view node)))))

(define (%draw-value node view)
  (haml (:div.health-pairing-value
          (:strong (%attribute node 'name))
          ;; A secret is one word wider than a phone.
          (:code (views:draw-children view node))
          ;; Safari writes its clipboard only for a tap on what carries this.
          (:span ([data-copies]) (ui:marked-button %copy-keymap "Copy" (%attribute node 'part))))))

(define (%draw-action node view)
  (haml (:div.health-pairing-action
          (:span (views:draw-children view node))
          (ui:marked-button (if (eq? (%attribute node 'does) 'pair) %pair-keymap %withdraw-keymap) (%attribute node 'button)
            (%attribute node 'part)))))

(buffers:define-kind %page (content nodes) (consent %refuse) (draw %draw-page))
(buffers:define-kind %card (content nodes) (consent %refuse) (draw %draw-card))
(buffers:define-kind %steps (content nodes) (consent %refuse) (draw %draw-steps))
(buffers:define-kind %code (content atom) (consent %refuse) (draw %draw-code))
(buffers:define-kind %heading (whole) (consent %refuse) (draw %draw-heading))
(buffers:define-kind %text (whole) (consent %refuse) (draw %draw-text))
(buffers:define-kind %link (whole) (consent %refuse) (draw %draw-link))
(buffers:define-kind %value (whole) (consent %refuse) (draw %draw-value))
(buffers:define-kind %action (whole) (consent %refuse) (draw %draw-action))

(define (%line kind key text . attributes)
  (kind (cons (cons 'key key) attributes) text "\n"))

(define (%phone-part phone)
  (number->string (health/store:phone-id phone)))

(define (%value-line name phone text)
  (let ([part (string-append name ":" (%phone-part phone))])
    (%line %value part text (cons 'name (if (string=? name "url") "Webhook URL" "Signing secret")) (cons 'part part))))

(define (%withdraw-line key phone text button)
  (%line %action key text (cons 'does 'withdraw) (cons 'button button) (cons 'part (%phone-part phone))))

(define (%source-link path source phone)
  ((call-as-owner (tables:owner health/receiver:sources path) (lambda () (health/receiver:source-link source)))
    (health/receiver:url path) (health/store:phone-secret phone)))

(define (%pending path phones)
  (let loop ([phones (reverse phones)])
    (cond
      [(null? phones) #f]
      [(and (string=? (health/store:phone-source (car phones)) path) (not (health/store:phone-seen (car phones))))
       (car phones)]
      [else (loop (cdr phones))])))

(define (%when-text ms)
  (let ([day (day-at ms)] [now (today)])
    (cond
      [(= day now) (string-append "today " (clock-at ms))]
      [(= day (- now 1)) (string-append "yesterday " (clock-at ms))]
      [else (date-text day (if (= (day-year day) (day-year now)) 'day 'year))])))

(define (%refusal-text refusal)
  (format "A delivery was refused, ~a: ~a" (%when-text (* 1000 (car refusal)))
    (if (eq? (cdr refusal) 'unsigned)
        "it was not signed. The app has no signing secret saved for this address."
        "its signature is wrong. The secret in the app is not the one below.")))

(define (%source-section entry phones)
  (let* ([path (car entry)] [source (cdr entry)] [name (health/receiver:source-name source)] [phone (%pending path phones)]
         [key (lambda (part) (string-append path " " part))])
    (append
      (list (%line %heading (key "heading") (string-append "Pair a phone with " name)))
      (let ([refusal (health/receiver:last-refusal path)])
        (if refusal (list (%line %text (key "refused") (%refusal-text refusal))) '()))
      (if (not phone)
          (list (%line %action (key "pair") "Each phone has a secret of its own." (cons 'does 'pair) (cons 'button "Pair another phone")
                  (cons 'part "another")))
          (let ([link (%source-link path source phone)])
            (list
              (%card (list (cons 'key (key "card")))
                (%steps (list (cons 'key (key "steps")))
                  (%line %text (key "install") (format "1. Install “~a” from the App Store on the phone (the Android app is called ~a)." (health/receiver:source-app source) name))
                  (%line %text (key "tap") "2. Scan the code with the app. On the phone itself, tap:")
                  (%line %link (key "link") "Pair this phone" (cons 'href link))
                  (%line %text (key "send") "3. In the app, send your history, and it keeps sending by itself."))
                (%code (list (cons 'key (key "code")) (cons 'href link))))
              (%line %text (key "or") "Or type these into the app. The secret goes under Signing, in HMAC Signing Secret, and then tap Save:")
              (%value-line "url" phone (health/receiver:url path))
              (%value-line "secret" phone (health/store:phone-secret phone))
              (%withdraw-line (key "cancel") phone "The code, the link and the secret work until withdrawn." "Withdraw")))))))

(define (%phones-section phones)
  (let ([used (filter health/store:phone-seen phones)])
    (if (null? used)
        '()
        (cons (%line %heading "phones" "Paired phones")
          (map (lambda (phone)
                 (%withdraw-line (string-append "phone " (%phone-part phone)) phone
                   (format "~a, last sent ~a" (device-name (health/store:phone-device phone))
                     (%when-text (health/store:phone-seen phone)))
                   "Withdraw"))
            used)))))

(define (%loopback? address)
  (or (member address '("::1" "localhost"))
      (and (> (string-length address) 4) (string=? (substring address 0 4) "127."))))

(define (%receiver-section)
  (let ([on (health/receiver:listening)])
    (append
      (list (%line %heading "receiver" "Receiver")
            (%line %text "listening"
              (if on
                  (format "Listening on ~a." on)
                  "Not listening. See the messages for why, and set health/receiver:port if it is in use.")))
      (if (and (not (health/receiver:public-address)) (%loopback? (health/receiver:address)))
          (list (%line %text "unreachable"
                  "A phone cannot reach this address. Set health/receiver:public-address to the address the phone reaches it by."))
          '()))))

(define (%datums phones)
  (let ([sources (tables:entries health/receiver:sources)])
    (append
      (%phones-section phones)
      (if (null? sources)
          (list (%line %text "no-source" "No source plugin is loaded. Load health-life-dashboard to pair a phone."))
          (apply append (map (lambda (entry) (%source-section entry phones)) sources)))
      (%receiver-section))))

(define %reads 0)

(define (refresh!)
  "Reads the pairing page's buffer again, where there is one. Pauses."
  (set! %reads (+ %reads 1))
  (let* ([read %reads] [phones (health/store:phones)] [b (buffers:find %name)])
    (when (and b (= read %reads))
      (let ([root (document:token (buffers:document b) 0)])
        (buffers:with-read-only-inhibited b (buffers:reconcile! b root (%datums phones)))))))

(define (show!)
  "Shows how to pair a phone, making a secret for one if none waits. Pauses."
  (let ([sources (tables:entries health/receiver:sources)])
    (unless (null? sources)
      (let ([phones (health/store:phones)])
        (for-each (lambda (entry) (unless (%pending (car entry) phones) (health/store:pair! (car entry)))) sources))
      (unless (health/receiver:listening)
        (health/receiver:listen!)))
    (let ([b (or (buffers:find %name)
                 (let ([b (buffers:make %name (%page '()))])
                   (buffers:set-silent! b #t)
                   (modes:set-major-mode mode b)
                   (buffers:set-read-only! b #t)
                   b))])
      (refresh!)
      (layout:switch-to-buffer b)
      (for-each (lambda (view) (views:set-point! view 1)) (views:showing b)))))

(define (%part event)
  (unless (keys:event? event) (assertion-violation 'health "not a mouse event" event))
  (views:posn-part (keys:event-start event)))

(define (%phone id)
  (or (find (lambda (p) (eqv? (health/store:phone-id p) id)) (health/store:phones))
      (error 'health "This phone is withdrawn")))

(commands:define-command (%pair-another [event (keys:command-event)])
  "Makes a secret for one more phone."
  (unless (keys:event? event) (assertion-violation 'health "not a mouse event" event))
  (layout:select! (views:posn-view (keys:event-start event)))
  (show!))

(commands:define-command (%copy [event (keys:command-event)])
  "Copies the address or the secret whose button was clicked."
  (let* ([part (%part event)]
         [colon (let loop ([i 0]) (if (char=? (string-ref part i) #\:) i (loop (+ i 1))))]
         [url? (string=? (substring part 0 colon) "url")]
         [phone (%phone (string->number (substring part (+ colon 1) (string-length part))))])
    (kill-ring:push! (list (if url? (health/receiver:url (health/store:phone-source phone)) (health/store:phone-secret phone))))
    (ask:message (if url? "Copied the webhook URL" "Copied the signing secret"))))

(commands:define-command (%withdraw [event (keys:command-event)])
  "Takes away the secret of the phone whose button was clicked, once the user agrees. What it sent stays."
  (let ([phone (%phone (string->number (%part event)))])
    (when (ask:y-or-n? "Withdraw this phone? What it sent stays ")
      (health/store:withdraw! (health/store:phone-id phone))
      (ask:message "Withdrawn"))))

(define (%bind-click! keymap command)
  (for-each (lambda (key) (keys:bind! keymap key command)) '("<mouse-1>" "<double-mouse-1>"))
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>")))

(hooks:add! health/receiver:refused refresh!)

(%bind-click! %pair-keymap %pair-another)
(%bind-click! %copy-keymap %copy)
(%bind-click! %withdraw-keymap %withdraw)
(for-each (lambda (command) (tables:set! commands:command-modes command '())) (list %pair-another %copy %withdraw))
