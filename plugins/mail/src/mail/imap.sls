(library (mail imap)
  (export read-folders server-folder? server-folder-name server-folder-marks server-folder-path
          read-namespace read-capabilities read-status quoted-name folder-roles marked-folder utf7->string)
  (import (chezscheme) (only (base64) base64->bytevector invalid-base64?))

  ;; name is as the server writes it, path where mbsync puts it under the
  ;; account's, or #f for one it does not copy.
  (define-record-type server-folder
    (nongenerative) (sealed #t)
    (fields name marks path))

  (define (starts-with-ci? s start)
    (let ([n (string-length start)]) (and (fx>= (string-length s) n) (string-ci=? start (substring s 0 n)))))

  ;; What cannot be read ends the list, as a name sent apart from its line
  ;; does.
  (define (words line)
    (define end (string-length line))
    (define (atom-end i)
      (if (or (fx= i end) (memv (string-ref line i) '(#\space #\( #\) #\"))) i (atom-end (fx+ i 1))))
    (define (read-quoted i chars)
      (cond
        [(fx= i end) (values #f end)]
        [(char=? (string-ref line i) #\") (values (list->string (reverse chars)) (fx+ i 1))]
        [(and (char=? (string-ref line i) #\\) (fx< (fx+ i 1) end)) (read-quoted (fx+ i 2) (cons (string-ref line (fx+ i 1)) chars))]
        [else (read-quoted (fx+ i 1) (cons (string-ref line i) chars))]))
    (define (read-words i found)
      (cond
        [(fx= i end) (values (reverse found) end)]
        [else
         (case (string-ref line i)
           [(#\space) (read-words (fx+ i 1) found)]
           [(#\)) (values (reverse found) (fx+ i 1))]
           [(#\() (let-values ([(inner i) (read-words (fx+ i 1) '())]) (read-words i (cons inner found)))]
           [(#\") (let-values ([(text i) (read-quoted (fx+ i 1) '())]) (if text (read-words i (cons text found)) (values (reverse found) end)))]
           [else (let ([stop (atom-end i)]) (read-words stop (cons (substring line i stop) found)))])]))
    (let-values ([(found i) (read-words 0 '())]) found))

  (define (answers lines name)
    (filter values
      (map (lambda (line)
             (let ([start (string-append "* " name " ")])
               (and (starts-with-ci? line start) (words (substring line (string-length start) (string-length line))))))
           lines)))

  ;; The start of the user's own mailboxes' names, which mbsync takes off,
  ;; and what parts their folders.
  (define (read-namespace lines)
    (let ([found (answers lines "NAMESPACE")])
      (let ([own (and (pair? found) (pair? (car found)) (pair? (caar found)) (caaar found))])
        (if (and (list? own) (fx>= (length own) 2) (string? (car own)) (string? (cadr own)))
            (values (car own) (cadr own))
            (values "" #f)))))

  (define (read-capabilities lines) (apply append (map (lambda (found) (filter string? found)) (answers lines "CAPABILITY"))))

  (define (read-status lines)
    (let* ([found (answers lines "STATUS")] [items (and (pair? found) (pair? (cdar found)) (list? (cadar found)) (cadar found))])
      (define (number-after name)
        (let ([rest (and items (memp (lambda (w) (and (string? w) (string-ci=? w name))) items))])
          (and rest (pair? (cdr rest)) (string? (cadr rest))
               (for-all char-numeric? (string->list (cadr rest))) (fx< 0 (string-length (cadr rest)) 20)
               (string->number (cadr rest)))))
      (values (number-after "MESSAGES") (number-after "SIZE"))))

  ;; IMAP names a mailbox in UTF-7 of its own: & starts a run of base64 of
  ;; UTF-16, whose / is a comma, and - ends it. A name that is no such text
  ;; stays as it is.
  (define (utf7->string name)
    (define end (string-length name))
    (define (run-end i) (cond [(fx= i end) #f] [(char=? (string-ref name i) #\-) i] [else (run-end (fx+ i 1))]))
    (define (decoded run)
      (let ([padding (make-string (fxmod (fx- 4 (fxmod (string-length run) 4)) 4) #\=)])
        (utf16->string
          (base64->bytevector (string-append (list->string (map (lambda (c) (if (char=? c #\,) #\/ c)) (string->list run))) padding))
          (endianness big) #t)))
    (guard (c [(invalid-base64? c) name])
      (let loop ([i 0] [parts '()])
        (cond
          [(fx= i end) (apply string-append (reverse parts))]
          [(not (char=? (string-ref name i) #\&)) (loop (fx+ i 1) (cons (string (string-ref name i)) parts))]
          [(run-end (fx+ i 1))
           => (lambda (stop) (loop (fx+ stop 1) (cons (if (fx= stop (fx+ i 1)) "&" (decoded (substring name (fx+ i 1) stop))) parts)))]
          [else name]))))

  (define (split s separator)
    (let loop ([i 0] [start 0] [parts '()])
      (cond
        [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
        [(string=? (string (string-ref s i)) separator) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
        [else (loop (fx+ i 1) start parts)])))

  ;; The server names where mail is moved to on this computer, and stands
  ;; in a file of mbsync's: a name may not lead out of the account's
  ;; folder, nor pass for a maildir's own, a pattern or a second line. isync
  ;; 1.5 decodes it first.
  (define (safe-part? part)
    (and (not (member part '("" "." ".." "cur" "new" "tmp")))
         (for-all (lambda (c) (and (not (char<? c #\space)) (not (memv c '(#\delete #\/ #\\ #\" #\* #\%))))) (string->list part))))

  (define (folder-of name prefix separator)
    (let* ([own? (starts-with-ci? name prefix)]
           [parts (and own?
                       (let ([rest (substring name (string-length prefix) (string-length name))])
                         (if (and separator (not (string=? separator ""))) (split rest separator) (list rest))))])
      (cond
        [(string-ci=? name "INBOX") "INBOX"]
        [(and parts (for-all safe-part? parts) (for-all safe-part? (map utf7->string parts)) (not (char=? (string-ref (car parts) 0) #\!)))
         (fold-left (lambda (joined part) (string-append joined "/" part)) (car parts) (cdr parts))]
        [else #f])))

  (define (marked? marks name) (exists (lambda (mark) (and (string? mark) (string-ci=? mark name))) marks))

  ;; A name sent apart from its line leaves its length there.
  (define (sent-apart? name) (char=? (string-ref name 0) #\{))

  (define (read-folders lines prefix)
    (filter values
      (map (lambda (found)
             (and (fx= (length found) 3) (list? (car found)) (string? (caddr found)) (not (string=? (caddr found) "")) (not (sent-apart? (caddr found)))
                  (not (marked? (car found) "\\Noselect")) (not (marked? (car found) "\\NonExistent"))
                  (make-server-folder (caddr found) (car found)
                    (folder-of (caddr found) prefix (and (string? (cadr found)) (not (string-ci=? (cadr found) "NIL")) (cadr found))))))
           (answers lines "LIST"))))

  (define (quoted-name f)
    (let-values ([(out done) (open-string-output-port)])
      (put-char out #\")
      (string-for-each (lambda (c) (when (memv c '(#\" #\\)) (put-char out #\\)) (put-char out c)) (server-folder-name f))
      (put-char out #\")
      (done)))

  (define (marked-folder folders mark)
    (let ([found (find (lambda (f) (and (server-folder-path f) (marked? (server-folder-marks f) mark))) folders)]) (and found (server-folder-path found))))

  (define usual-names
    '((sent "\\Sent" "sent" "sent items" "sent mail" "sent messages")
      (drafts "\\Drafts" "drafts" "draft")
      (trash "\\Trash" "trash" "deleted items" "deleted messages" "deleted" "bin")
      (spam "\\Junk" "junk" "spam" "junk e-mail" "junk email" "bulk mail")
      (archive "\\Archive" "archive" "archives")))

  (define (folder-roles folders)
    (define (named? f name) (string-ci=? (server-folder-path f) name))
    (let ([folders (filter server-folder-path folders)])
      (filter values
        (map (lambda (role)
               (let* ([usual (exists (lambda (name) (find (lambda (f) (named? f name)) folders)) (cddr role))]
                      [folder (or (marked-folder folders (cadr role)) (and usual (server-folder-path usual)))])
                 (and folder (cons (car role) folder))))
             usual-names)))))
