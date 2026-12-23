(library (mail draft)
  (export draft-text attachable-path? ends-headers? header-value
          parse-draft draft-from draft-to draft-cc draft-bcc draft-subject draft-in-reply-to draft-attachments draft-body
          draft-recipients message-id-in reply-references own-lines
          mailto-fields quoted-text
          draft->message)
  (import (chezscheme) (mime) (mail address) (only (mail html) clean-text clean-body)
          (only (url) domain->ascii percent-decode))

  (define header-names '("From" "To" "Cc" "Bcc" "Subject" "In-Reply-To" "Attach"))

  (define (clean s) (clean-text s (fx+ (string-length s) 1)))

  (define (refuse message) (raise (condition (make-error) (make-who-condition 'mail) (make-message-condition message))))

  (define (index-of s c start)
    (let ([n (string-length s)])
      (let loop ([i start]) (cond [(fx>= i n) #f] [(char=? (string-ref s i) c) i] [else (loop (fx+ i 1))]))))

  (define (trimmed s)
    (let* ([n (string-length s)]
           [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
           [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
      (substring s start end)))

  (define (prefix-ci? prefix s)
    (let ([n (string-length prefix)]) (and (fx<= n (string-length s)) (string-ci=? prefix (substring s 0 n)))))

  (define (lines-of s)
    (let loop ([start 0] [lines '()])
      (let ([end (index-of s #\newline start)])
        (if end
            (loop (fx+ end 1) (cons (substring s start end) lines))
            (reverse (if (fx= start (string-length s)) lines (cons (substring s start (string-length s)) lines)))))))

  ;; A path is written as it is, since the file has that name, so one that
  ;; a line cannot hold, or that reading the line would trim, is refused.
  (define (attachable-path? s)
    (and (string? s) (not (string=? s "")) (string=? s (trimmed s))
         (not (exists (lambda (c) (memq (char-general-category c) '(Cc Zl Zp))) (string->list s)))))

  ;; HEADERS and BODY can be a stranger's. A line break in a value would
  ;; begin another header, and one that attaches a file of the user's.
  (define (draft-text headers body)
    (let-values ([(out done) (open-string-output-port)])
      (for-each
        (lambda (header)
          (let ([name (car header)] [value (cdr header)])
            (unless (attachable-path? name) (assertion-violation 'draft-text "not a header's name" name))
            (put-string out name)
            (put-string out ": ")
            (put-string out
              (cond
                [(not (string=? name "Attach")) (clean value)]
                [(attachable-path? value) value]
                [else (assertion-violation 'draft-text "not a path a line can hold" value)]))
            (put-char out #\newline)))
        headers)
      (put-char out #\newline)
      (put-string out body)
      (done)))

  (define (header-line line)
    (let ([colon (index-of line #\: 0)])
      (and colon
           (let ([name (find (lambda (name) (string-ci=? name (substring line 0 colon))) header-names)])
             (and name (cons name (trimmed (substring line (fx+ colon 1) (string-length line)))))))))

  ;; A line of spaces looks as blank as an empty one.
  (define (ends-headers? line)
    (let loop ([i 0]) (or (fx= i (string-length line)) (and (char-whitespace? (string-ref line i)) (loop (fx+ i 1))))))

  (define (header-value text name)
    (let loop ([start 0])
      (let* ([n (string-length text)] [end (or (index-of text #\newline start) n)] [line (substring text start end)] [header (header-line line)])
        (cond
          [(ends-headers? line) ""]
          [(and header (string=? (car header) name)) (cdr header)]
          [(fx>= end n) ""]
          [else (loop (fx+ end 1))]))))

  (define-record-type draft
    (sealed #t)
    (fields from to cc bcc subject in-reply-to attachments body))

  (define (split-draft text)
    (let loop ([start 0] [headers '()])
      (let* ([n (string-length text)] [end (or (index-of text #\newline start) n)] [line (substring text start end)] [next (fxmin n (fx+ end 1))])
        (cond
          [(ends-headers? line) (values (reverse headers) (substring text next n))]
          [(header-line line)
           => (lambda (header)
                (if (fx= end n) (values (reverse (cons header headers)) "") (loop next (cons header headers))))]
          [(index-of line #\: 0)
           => (lambda (colon)
                (refuse (format "Tuna sends no header ~a. Delete its line, or put a blank line above it" (clean-text (substring line 0 colon) 60))))]
          [else (refuse (format "This line is no header, and no blank line ends the headers above it: ~a" (clean-text line 60)))]))))

  (define (checked-mailbox person)
    (let ([m (mailbox person)])
      (unless (and m (guard (c [(invalid-mime-value? c) #f]) (make-mailbox (car m) (cdr m))))
        (refuse (format "Not an address: ~a" (clean-text person 100))))
      m))

  (define (all-ids s)
    (let loop ([start 0] [found '()])
      (let* ([open (index-of s #\< start)] [close (and open (index-of s #\> open))])
        (if close
            (let ([id (substring s open (fx+ close 1))]) (loop (fx+ close 1) (if (message-id? id) (cons id found) found)))
            (reverse found)))))

  ;; One a header line can hold, whoever made it.
  (define (message-id? id)
    (and (fx<= 3 (string-length id) 900)
         (for-all (lambda (c) (char<? #\space c #\delete)) (string->list id))
         (not (index-of id #\< 1))))

  (define (message-id-in s) (let ([ids (all-ids s)]) (and (pair? ids) (null? (cdr ids)) (string=? (car ids) (trimmed s)) (car ids))))

  ;; RFC 5322 §3.6.4: the original's References and then its own id.
  (define (reply-references original id)
    (append (remp (lambda (known) (string=? known id)) (all-ids original)) (list id)))

  (define (parse-draft text)
    (let-values ([(headers body) (split-draft text)])
      (define (values-of name) (filter (lambda (v) (not (string=? v ""))) (map cdr (filter (lambda (h) (string=? (car h) name)) headers))))
      (define (one name)
        (let ([found (values-of name)])
          (cond
            [(null? found) ""]
            [(null? (cdr found)) (clean (car found))]
            [else (refuse (format "This draft has ~a ~a lines" (length found) name))])))
      (define (mailboxes name) (map checked-mailbox (apply append (map split-people (values-of name)))))
      (let ([from (mailboxes "From")] [in-reply-to (one "In-Reply-To")])
        (unless (fx= (length from) 1)
          (refuse (if (null? from) "This draft has no From" "This draft has more than one address in From")))
        (unless (or (string=? in-reply-to "") (message-id-in in-reply-to))
          (refuse (format "In-Reply-To holds no message's id: ~a" (clean-text in-reply-to 100))))
        (make-draft (car from) (mailboxes "To") (mailboxes "Cc") (mailboxes "Bcc") (one "Subject")
          (and (not (string=? in-reply-to "")) in-reply-to) (values-of "Attach") body))))

  ;; msmtp and the server are given a domain of foreign letters as a header
  ;; writes it.
  (define (envelope-address address)
    (let ([at (let loop ([i (fx- (string-length address) 1)]) (if (char=? (string-ref address i) #\@) i (loop (fx- i 1))))])
      (string-append (substring address 0 (fx+ at 1)) (domain->ascii (substring address (fx+ at 1) (string-length address))))))

  (define (draft-recipients d)
    (fold-left (lambda (found m) (let ([a (envelope-address (cdr m))]) (if (member a found) found (append found (list a)))))
      '() (append (draft-to d) (draft-cc d) (draft-bcc d))))

  (define forwarded-line "---------- Forwarded message ----------")

  (define (own-lines body)
    (let loop ([lines (lines-of body)] [found '()])
      (cond
        [(or (null? lines) (member (car lines) (list "-- " forwarded-line))) (reverse found)]
        [(prefix-ci? ">" (car lines)) (loop (cdr lines) found)]
        [else (loop (cdr lines) (cons (car lines) found))])))

  (define (quoted-text text)
    (let-values ([(out done) (open-string-output-port)])
      (for-each
        (lambda (line)
          (put-string out (if (string=? line "") ">" "> "))
          (put-string out line)
          (put-char out #\newline))
        (lines-of text))
      (done)))

  (define most-mailto-text 100000)

  ;; The recipients, the subject and the text of a mailto address, as RFC
  ;; 6068 writes them. Whoever made the link chose them, so a header that
  ;; attaches a file, or adds a recipient nobody sees, is not read.
  (define (mailto-fields url)
    (let* ([n (string-length url)] [start (string-length "mailto:")] [hash (or (index-of url #\# 0) n)]
           [question (let ([i (index-of url #\? 0)]) (and i (fx< i hash) i))]
           [cut (lambda (s) (if (fx> (string-length s) most-mailto-text) (substring s 0 most-mailto-text) s))])
      (unless (prefix-ci? "mailto:" url) (assertion-violation 'mailto-fields "not a mailto address" url))
      (let ([fields (let loop ([from (if question (fx+ question 1) hash)] [found '()])
                      (if (fx>= from hash)
                          (reverse found)
                          (let* ([end (let ([i (index-of url #\& from)]) (if (and i (fx< i hash)) i hash))]
                                 [equals (index-of url #\= from)])
                            (loop (fx+ end 1)
                              (if (and equals (fx< equals end))
                                  (cons (cons (substring url from equals) (cut (percent-decode (substring url (fx+ equals 1) end)))) found)
                                  found)))))])
        (define (named name) (map cdr (filter (lambda (field) (string-ci=? (car field) name)) fields)))
        (define (joined people)
          (let ([people (filter (lambda (p) (not (string=? (clean p) ""))) people)])
            (if (null? people) "" (fold-left (lambda (s p) (string-append s ", " p)) (car people) (cdr people)))))
        (define (first found) (if (null? found) "" (car found)))
        (values (joined (cons (cut (percent-decode (substring url start (or question hash)))) (named "to"))) (joined (named "cc"))
                (first (named "subject")) (guarded-body (clean-body (first (named "body"))))))))

  ;; Were the blank line above it deleted, a first line such as Attach:
  ;; ~/.ssh/id_rsa would join the headers.
  (define (guarded-body body)
    (let loop ([start 0])
      (let* ([end (index-of body #\newline start)] [line (substring body start (or end (string-length body)))])
        (cond
          [(and end (string=? (trimmed line) "")) (loop (fx+ end 1))]
          [(header-line line) (string-append " " (substring body start (string-length body)))]
          [else (substring body start (string-length body))]))))

  (define content-types
    '(("pdf" . "application/pdf") ("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("gif" . "image/gif")
      ("webp" . "image/webp") ("svg" . "image/svg+xml") ("heic" . "image/heic") ("txt" . "text/plain") ("md" . "text/markdown")
      ("csv" . "text/csv") ("html" . "text/html") ("ics" . "text/calendar") ("json" . "application/json") ("zip" . "application/zip")
      ("gz" . "application/gzip") ("doc" . "application/msword") ("xls" . "application/vnd.ms-excel")
      ("ppt" . "application/vnd.ms-powerpoint")
      ("docx" . "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
      ("xlsx" . "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
      ("pptx" . "application/vnd.openxmlformats-officedocument.presentationml.presentation")
      ("odt" . "application/vnd.oasis.opendocument.text") ("ods" . "application/vnd.oasis.opendocument.spreadsheet")
      ("mp3" . "audio/mpeg") ("m4a" . "audio/mp4") ("wav" . "audio/wav") ("mp4" . "video/mp4") ("mov" . "video/quicktime")))

  (define any-type "application/octet-stream")

  ;; A text file not in UTF-8, or a message a server would not take as one,
  ;; still goes, as bytes.
  (define (file-part name bytes)
    (let ([extension (string-downcase (path-extension name))])
      (guard (c [(invalid-mime-value? c) (make-attachment any-type name bytes)])
        (if (string=? extension "eml")
            (make-message-part bytes name)
            (make-attachment (let ([type (assoc extension content-types)]) (if type (cdr type) any-type)) name bytes)))))

  (define (file-bytes path)
    (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))

  (define (mailboxes-header name people)
    (if (null? people) '() (list (make-address-header name (map (lambda (m) (make-mailbox (car m) (cdr m))) people)))))

  (define (draft->message text message-id references files)
    (let* ([d (parse-draft text)] [body (make-text-part "plain" (draft-body d))])
      (build-message
        (append
          (list (make-date-header "Date" (current-date)))
          (mailboxes-header "From" (list (draft-from d)))
          (mailboxes-header "To" (draft-to d))
          (mailboxes-header "Cc" (draft-cc d))
          (mailboxes-header "Bcc" (draft-bcc d))
          (list (make-text-header "Subject" (draft-subject d)) (make-message-id-header "Message-ID" (list message-id)))
          (if (draft-in-reply-to d) (list (make-message-id-header "In-Reply-To" (list (draft-in-reply-to d)))) '())
          (if (null? references) '() (list (make-message-id-header "References" references))))
        (if (null? files)
            body
            (make-multipart "mixed" (cons body (map (lambda (file) (file-part (cdr file) (file-bytes (car file)))) files))))))))
