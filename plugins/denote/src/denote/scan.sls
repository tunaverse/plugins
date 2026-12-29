(library (denote scan)
  (export scan-folders scanned-file file-stamp read-note-text excluded?

          scanned-path scanned-true-path scanned-stamp scanned-title scanned-keywords scanned-signature scanned-identifier
          scanned-head scanned-links scanned-type scanned-date scanned-front-titled? scanned-front-keywords)
  (import (chezscheme) (denote names) (denote front-matter) (denote links) (files attributes) (files paths))

  (define batch-size 500)
  (define largest-text-read (* 4 1024 1024))
  (define head-length 300)

  (define (join folder name)
    (if (and (fx> (string-length folder) 0)
             (char=? (string-ref folder (fx- (string-length folder) 1)) #\/))
        (string-append folder name)
        (string-append folder "/" name)))

  (define (holds-slash? s)
    (let loop ([i 0])
      (and (fx< i (string-length s))
           (or (char=? (string-ref s i) #\/) (loop (fx+ i 1))))))

  (define (without-final-slash s)
    (let ([n (string-length s)])
      (if (and (fx> n 1) (char=? (string-ref s (fx- n 1)) #\/)) (substring s 0 (fx- n 1)) s)))

  (define (excluded? relative exclusions)
    (let ([name (path-last relative)])
      (and (exists (lambda (exclusion)
                     (let ([exclusion (without-final-slash exclusion)])
                       (string=? exclusion (if (holds-slash? exclusion) relative name))))
                   exclusions)
           #t)))

  (define (without-returns s)
    (list->string (remv #\return (string->list s))))

  (define (read-note-text text extension default-type)
    (let* ([type (front-matter-type extension text default-type)]
           [fields (read-front-matter text type)]
           [field (lambda (key) (and fields (cdr (assq key fields))))]
           [date (field 'date)]
           [start (let loop ([i (or (field 'end) 0)])
                    (if (and (fx< i (string-length text)) (char-whitespace? (string-ref text i)))
                        (loop (fx+ i 1))
                        i))])
      (list type
            (field 'title)
            (and date (vector (date-year date) (date-month date) (date-day date)
                              (date-hour date) (date-minute date) (date-second date) (date-zone-offset date)))
            (without-returns (substring text start (fxmin (string-length text) (fx+ start head-length))))
            (link-contexts text type (find-links text))
            (or (field 'keywords) '()))))

  (define (read-text path)
    (let ([text (call-with-port
                  (open-file-input-port path (file-options) (buffer-mode block)
                    (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace)))
                  get-string-all)])
      (if (eof-object? text) "" text)))

  ;; Vectors, since a job sends plain data only.
  (define (scanned-path scanned) (vector-ref scanned 0))
  (define (scanned-true-path scanned) (vector-ref scanned 1))
  (define (scanned-stamp scanned) (vector-ref scanned 2))
  (define (scanned-title scanned) (vector-ref scanned 3))
  (define (scanned-keywords scanned) (vector-ref scanned 4))
  (define (scanned-signature scanned) (vector-ref scanned 5))
  (define (scanned-identifier scanned) (vector-ref scanned 6))
  (define (scanned-head scanned) (vector-ref scanned 7))
  (define (scanned-links scanned) (vector-ref scanned 8))
  (define (scanned-type scanned) (vector-ref scanned 9))
  (define (scanned-date scanned) (vector-ref scanned 10))
  (define (scanned-front-titled? scanned) (vector-ref scanned 11))
  (define (scanned-front-keywords scanned) (vector-ref scanned 12))

  (define (scanned-file path true stamp name text default-type)
    (let* ([parts (parse-name name)]
           [part (lambda (key) (cdr (assq key parts)))]
           [read (and text (read-note-text text (part 'extension) default-type))])
      (let-values ([(type title date head links front-keywords)
                    (if read (apply values read) (values #f #f #f "" '() '()))])
        (vector path true stamp
                (or title (cond [(part 'title) => title-from-slug] [else ""]))
                (part 'keywords)
                (part 'signature)
                (part 'identifier)
                head
                links
                (or type (and (text-name? name) (front-matter-type (part 'extension) "" default-type)))
                date
                (and title #t)
                front-keywords))))

  (define (attributes-of path names)
    (guard (c [(i/o-error? c) #f]) (read-file-attributes path names)))

  ;; A size of 0 stands for a file that cannot be opened.
  (define (stamp-of path attributes)
    (cond
      [(not (eq? (file-attributes-type attributes) (file-type link)))
       (vector (file-attributes-modified attributes)
               (file-attributes-modified-nanoseconds attributes)
               (file-attributes-size attributes))]
      [(file-exists? path)
       (let ([time (file-modification-time path)])
         (vector (time-second time) (time-nanosecond time)
                 (guard (c [(i/o-error? c) 0])
                   (call-with-port (open-file-input-port path) file-length))))]
      [else #f]))

  (define (file-stamp path)
    (let ([attributes (attributes-of path (make-owner-names))])
      (and attributes (stamp-of path attributes))))

  (define (scan-folders roots known excluded-folders excluded-files default-type emit)
    (define stamps (make-hashtable string-hash string=?))
    ;; Without them, each file's attributes would look up its owner again.
    (define names (make-owner-names))
    ;; A symbolic link to a folder that holds it would have no end.
    (define seen (make-hashtable equal-hash equal?))
    (define batch '())
    (define batched 0)
    (define folders '())
    (define failures '())
    (define (flush!)
      (unless (null? batch)
        (emit (list->vector (reverse batch)))
        (set! batch '())
        (set! batched 0)))
    (define (put! entry)
      (set! batch (cons entry batch))
      (set! batched (fx+ batched 1))
      (when (fx= batched batch-size) (flush!)))
    (define (fail! path reason)
      (set! failures (cons (cons path reason) failures)))
    (define (file! path true name attributes)
      (guard (c [(i/o-error? c) (fail! path 'unreadable)])
        (let ([now (stamp-of path attributes)])
          (cond
            [(not now) (values)]
            [(equal? now (hashtable-ref stamps path #f)) (put! path)]
            [(and (text-name? name) (not (encrypted-name? name)) (<= (vector-ref now 2) largest-text-read))
             (guard (c [(i/o-error? c)
                        (fail! path 'unreadable)
                        (put! (scanned-file path true #f name #f default-type))])
               (put! (scanned-file path true now name (read-text path) default-type)))]
            [else (put! (scanned-file path true now name #f default-type))]))))
    (define (walk folder true relative)
      (guard (c [(error? c) (fail! folder 'unreadable)])
        (let* ([attributes (read-file-attributes (join folder ".") names)]
               [identity (cons (file-attributes-device attributes) (file-attributes-inode attributes))])
          (unless (hashtable-ref seen identity #f)
            (hashtable-set! seen identity #t)
            (let ([names (list-sort string<? (directory-list folder))])
              (set! folders (cons (cons folder true) folders))
              (for-each (lambda (name) (entry! folder true relative name)) names))))))
    (define (entry! folder true-folder relative name)
      (unless (char=? (string-ref name 0) #\.)
        (let* ([path (join folder name)]
               [relative (if (string=? relative "") name (join relative name))]
               ;; A file may go while the folder is read.
               [attributes (attributes-of path names)])
          (when attributes
            (let* ([link? (eq? (file-attributes-type attributes) (file-type link))]
                   [true (if link? (true-path path) (join true-folder name))])
              (cond
                [(file-directory? path)
                 (unless (excluded? relative excluded-folders) (walk path true relative))]
                [(and (file-regular? path) (parse-name name) (not (excluded? relative excluded-files)))
                 (file! path true name attributes)]))))))
    (vector-for-each (lambda (file) (hashtable-set! stamps (car file) (cdr file))) known)
    (for-each
      (lambda (root)
        (if (file-directory? root)
            (walk root (true-path root) "")
            (fail! root 'missing)))
      roots)
    (flush!)
    (emit (list 'done (reverse folders) (reverse failures)))))
