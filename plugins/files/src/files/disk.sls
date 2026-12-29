(library (files disk)
  (export true-folders-path writable? readable? make-folders fnv-basis
          failure failure? failure-violation? failure-message failure-irritants failure-format?
          failure-base-condition same-file? inside-itself?
          check-rename rename-path copy-path delete-path trash-path move-to-home-trash make-new-folder make-new-file make-link
          write-new-file permission-mode name-limit file-name-extension-start utf8-prefix
          contents-document contents-length contents-hash contents-format contents-missing?
          contents-folder-missing? contents-write-protected?
          bytes-fingerprint disk-fingerprint read-file
          open-raw raw-true-name raw-folder? raw-missing? raw-size raw-binary? raw-bytes raw-start raw-unread? raw->contents raw-changes save-raw
          kind-on-disk kind-of-path
          decode-bytes encode-document line-hunks new-line plain-text-format text-format? text-format-bom? text-format-crlf?
          text-format-literal?)
  (import (chezscheme) (document) (sequence-diff) (files attributes) (files system) (files paths) (files mac-trash)
          (only (host) host-sync-file! host-set-modified-time! host-open-regular-file host-open-new-file
                host-file-device-and-inode host-path-owner-and-mode host-path-missing? enotdir eisdir exdev enotempty))

  ;; Each call that can wait on a slow or network file system lets other
  ;; threads collect meanwhile, so it takes no Scheme string: memory it
  ;; gets is foreign.
  (define c-access
    (begin
      (load-shared-object #f)
      (foreign-procedure __collect_safe "access" (uptr int) int)))
  (define c-open (foreign-procedure __collect_safe "open" (uptr int) int))
  (define c-close (foreign-procedure "close" (int) int))
  (define c-geteuid (foreign-procedure "geteuid" () unsigned-32))
  (define c-rename (foreign-procedure __collect_safe __errno "rename" (uptr uptr) int))
  (define c-chmod (foreign-procedure __collect_safe __errno "chmod" (uptr unsigned) int))
  (define c-unlink (foreign-procedure __collect_safe "unlink" (uptr) int))
  (define c-mkdir (foreign-procedure __collect_safe __errno "mkdir" (uptr unsigned) int))
  (define c-symlink (foreign-procedure __collect_safe __errno "symlink" (uptr uptr) int))

  (define (join folder name)
    (if (and (fx> (string-length folder) 0)
             (char=? (string-ref folder (fx- (string-length folder) 1)) #\/))
        (string-append folder name)
        (string-append folder "/" name)))

  ;; A symbolic link is renamed, copied or deleted itself, so only the
  ;; folders above it are resolved.
  (define (true-folders-path path)
    (let ([name (path-last path)])
      (if (member name '("" "." ".."))
          (true-path path)
          (join (true-path (let ([folder (path-parent path)]) (if (string=? folder "") "." folder))) name))))

  ;; Chez's own file-exists? and its like hold up every thread's collection
  ;; while a disk does not answer, so a visit and a save use these.
  (define (there? path)
    (fx= (call-with-c-string path (lambda (p) (c-access p 0))) 0))

  ;; A name ending in / names only a folder, or a link to one.
  (define (folder? path) (and (host-path-owner-and-mode (join path "")) #t))

  (define (change-mode! path mode)
    (let-values ([(result errno) (call-with-c-string path (lambda (p) (c-chmod p mode)))])
      (unless (fx= result 0) (raise-system-failure 'change-mode! path errno))))

  (define read-access 4)
  (define write-access 2)

  (define (readable? path)
    (fx= (call-with-c-string path (lambda (p) (c-access p read-access))) 0))

  (define (writable? path)
    (fx= (call-with-c-string path (lambda (p) (c-access p write-access))) 0))

  (define fnv-basis 2166136261)

  (define (fnv bv start end h)
    (let loop ([i start] [h h])
      (if (fx= i end)
          h
          (loop (fx+ i 1) (fxand (fx* (fxxor h (bytevector-u8-ref bv i)) 16777619) #xFFFFFFFF)))))

  (define-condition-type &same-file &i/o-filename make-same-file same-file?)

  (define-condition-type &inside-itself &i/o-filename make-inside-itself inside-itself?)

  ;; Irritants cross to the main thread as text, since a job sends only
  ;; plain data. A violation stays one, so a defect here does not pass for
  ;; a disk error. The main thread formats the message, so that it names
  ;; paths as the user's questions do; it is marked a format only when it
  ;; formats with the irritants as sent, so formatting there cannot fail.
  (define (failure c)
    (define (plain x) (if (or (string? x) (symbol? x) (number? x)) x (format "~s" x)))
    (cond
      [(not (condition? c)) (list 'failed #f (format "non-condition value ~s" c) '() #f #f #f)]
      [else
       (let ([message (if (message-condition? c) (condition-message c) "failed")]
             [irritants (if (and (irritants-condition? c) (list? (condition-irritants c)))
                            (map plain (condition-irritants c))
                            '())])
         (list 'failed (violation? c) message irritants
               (and (format-condition? c) (guard (e [#t #f]) (apply format message irritants) #t))
               (and (i/o-filename-error? c) (plain (i/o-error-filename c)))
               (cond
                 [(i/o-file-already-exists-error? c) 'already-exists]
                 [(i/o-file-does-not-exist-error? c) 'does-not-exist]
                 [(i/o-file-protection-error? c) 'protection]
                 [(same-file? c) 'same-file]
                 [(inside-itself? c) 'inside-itself]
                 [(document:not-text-condition? c) 'not-text]
                 [else #f])))]))

  (define (failure? v) (and (pair? v) (eq? (car v) 'failed)))
  (define (failure-violation? f) (cadr f))
  (define (failure-message f) (caddr f))
  (define (failure-irritants f) (cadddr f))
  (define (failure-format? f) (list-ref f 4))
  (define (failure-filename f) (list-ref f 5))
  (define (failure-kind f) (list-ref f 6))

  (define (failure-base-condition f as-path)
    (let ([filename (as-path (failure-filename f))])
      (cond
        [(failure-violation? f) (make-assertion-violation)]
        [(eq? (failure-kind f) 'not-text) (document:make-not-text-condition)]
        [(not filename) (make-i/o-error)]
        [else
         (case (failure-kind f)
           [(already-exists) (make-i/o-file-already-exists-error filename)]
           [(does-not-exist) (make-i/o-file-does-not-exist-error filename)]
           [(protection) (make-i/o-file-protection-error filename)]
           [(same-file) (make-same-file filename)]
           [(inside-itself) (make-inside-itself filename)]
           [else (make-i/o-filename-error filename)])])))

  ;; Opening a pipe with no writer waits for one, and a device such as
  ;; /dev/zero never ends, so only a regular file is opened.
  (define (call-with-regular-file path proc)
    (let ([port (host-open-regular-file path)])
      (unless port
        (raise (condition (make-i/o-filename-error path) (make-format-condition)
                          (make-message-condition "~a is not a regular file")
                          (make-irritants-condition (list path)))))
      (call-with-port port proc)))

  (define (read-bytes path) (call-with-regular-file path (lambda (port) (bytes-to-end port #vu8()))))

  ;; get-bytevector-all asks for the file's length, which holds up every
  ;; thread's collection as Chez's file-exists? does.
  (define (bytes-to-end port start)
    (let-values ([(out extract) (open-bytevector-output-port)])
      (put-bytevector out start)
      (let ([chunk (make-bytevector copy-chunk)])
        (let loop ()
          (let ([n (get-bytevector-n! port chunk 0 copy-chunk)])
            (unless (eof-object? n)
              (put-bytevector out chunk 0 n)
              (loop)))))
      (extract)))

  (define (check-not-folder path)
    (when (folder? path)
      (raise (condition (make-i/o-filename-error path) (make-message-condition "is a folder")
                        (make-irritants-condition (list path))))))

  (define (bom? bytes)
    (and (fx>= (bytevector-length bytes) 3)
         (fx= (bytevector-u8-ref bytes 0) #xEF)
         (fx= (bytevector-u8-ref bytes 1) #xBB)
         (fx= (bytevector-u8-ref bytes 2) #xBF)))

  (define (crlf? bytes start)
    (let ([n (bytevector-length bytes)])
      (let loop ([i start] [seen #f])
        (cond
          [(fx= i n) seen]
          [(fx= (bytevector-u8-ref bytes i) 10)
           (and (fx> i start) (fx= (bytevector-u8-ref bytes (fx- i 1)) 13) (loop (fx+ i 1) #t))]
          [else (loop (fx+ i 1) seen)]))))

  (define (text-bytes bytes start crlf)
    (let ([n (bytevector-length bytes)])
      (cond
        [crlf
         (let* ([lines (let loop ([i start] [k 0])
                         (cond
                           [(fx= i n) k]
                           [(fx= (bytevector-u8-ref bytes i) 10) (loop (fx+ i 1) (fx+ k 1))]
                           [else (loop (fx+ i 1) k)]))]
                [out (make-bytevector (fx- (fx- n start) lines))])
           (let loop ([i start] [j 0])
             (unless (fx= i n)
               (let ([b (bytevector-u8-ref bytes i)])
                 (if (and (fx= b 13) (fx< (fx+ i 1) n) (fx= (bytevector-u8-ref bytes (fx+ i 1)) 10))
                     (loop (fx+ i 1) j)
                     (begin (bytevector-u8-set! out j b) (loop (fx+ i 1) (fx+ j 1)))))))
           out)]
        [(fx= start 0) bytes]
        [else
         (let ([out (make-bytevector (fx- n start))])
           (bytevector-copy! bytes start out 0 (fx- n start))
           out)])))

  (define (text-document bytes)
    (document:replace (document:from-datum '(buffers:text ())) 1 1 (document:from-utf8 bytes)))

  ;; A file's contents as read, a vector since a job sends plain data only.
  (define (make-contents doc length hash format missing folder-missing write-protected)
    (vector doc length hash format missing folder-missing write-protected))
  (define (contents-document c) (vector-ref c 0))
  (define (contents-length c) (vector-ref c 1))
  (define (contents-hash c) (vector-ref c 2))
  (define (contents-format c) (vector-ref c 3))
  (define (contents-missing? c) (vector-ref c 4))
  (define (contents-folder-missing? c) (vector-ref c 5))
  (define (contents-write-protected? c) (vector-ref c 6))

  ;; A text format is plain data, so a job can take and return one.
  (define (make-text-format bom crlf literal) (vector 'text-format bom crlf literal))
  (define (text-format? v)
    (and (vector? v) (fx= (vector-length v) 4) (eq? (vector-ref v 0) 'text-format)
         (boolean? (vector-ref v 1)) (boolean? (vector-ref v 2)) (boolean? (vector-ref v 3))))
  (define (text-format-bom? f) (vector-ref f 1))
  (define (text-format-crlf? f) (vector-ref f 2))
  (define (text-format-literal? f) (vector-ref f 3))
  (define plain-text-format (make-text-format #f #f #f))
  (define literal-text-format (make-text-format #f #f #t))

  ;; A text version's mark and line ends are read from its own bytes, not
  ;; taken from FORMAT, since a version of a file may differ from the
  ;; buffer's in them, and only bytes decoded as they were found encode
  ;; back to the same bytes.
  (define decode-bytes
    (case-lambda
      [(bytes) (decode-bytes bytes plain-text-format)]
      [(bytes format)
       (unless (bytevector? bytes)
         (assertion-violation 'decode-bytes "not a bytevector" bytes))
       (unless (text-format? format)
         (assertion-violation 'decode-bytes "not a text format" format))
       (if (text-format-literal? format)
           (values (text-document (latin-1->utf8 bytes)) literal-text-format)
           (let* ([bom (bom? bytes)]
                  [start (if bom 3 0)]
                  [crlf (crlf? bytes start)])
             (values (text-document (text-bytes bytes start crlf)) (make-text-format bom crlf #f))))]))

  (define (decode bytes format write-protected)
    (let-values ([(doc format) (decode-bytes bytes format)])
      (make-contents doc
                     (bytevector-length bytes)
                     (fnv bytes 0 (bytevector-length bytes) fnv-basis)
                     format
                     #f
                     #f
                     write-protected)))

  ;; Latin-1 gives every byte a character of its own, so any bytes read
  ;; as one character each, and none becomes a node.
  (define (latin-1->utf8 bytes)
    (let* ([n (bytevector-length bytes)]
           [high (let loop ([i 0] [k 0])
                   (if (fx= i n) k (loop (fx+ i 1) (if (fx< (bytevector-u8-ref bytes i) #x80) k (fx+ k 1)))))]
           [out (make-bytevector (fx+ n high))])
      (let loop ([i 0] [j 0])
        (if (fx= i n)
            out
            (let ([b (bytevector-u8-ref bytes i)])
              (if (fx< b #x80)
                  (begin (bytevector-u8-set! out j b) (loop (fx+ i 1) (fx+ j 1)))
                  (begin
                    (bytevector-u8-set! out j (fxior #xC0 (fxsrl b 6)))
                    (bytevector-u8-set! out (fx+ j 1) (fxior #x80 (fxand b #x3F)))
                    (loop (fx+ i 1) (fx+ j 2)))))))))

  ;; Git's rule, buffer_is_binary in xdiff-interface.c.
  (define prefix-length 8000)

  (define (binary-prefix? prefix)
    (let ([n (bytevector-length prefix)])
      (let loop ([i 0]) (and (fx< i n) (or (fx= (bytevector-u8-ref prefix i) 0) (loop (fx+ i 1)))))))

  (define (char-token doc i)
    (let loop ([p (document:position doc i (document:unit characters))])
      (let ([t (document:token doc p)])
        (if (or (char? t) (document:atom? t))
            (values t p)
            (loop (fx+ p 1))))))

  ;; Atoms read as U+FFFC, so two of them, or an atom and the character,
  ;; are the same only if their tokens are.
  (define (same-object? old i new j)
    (let-values ([(a pa) (char-token old i)] [(b pb) (char-token new j)])
      (or (and (char? a) (char? b))
          (and (document:node? a) (document:node? b)
               (equal? (document:datums (document:slice old pa (fx+ pa 1)))
                       (document:datums (document:slice new pb (fx+ pb 1))))))))

  (define (line-bounds s)
    (let ([n (string-length s)])
      (let loop ([i 0] [starts '(0)])
        (cond
          [(fx= i n) (list->vector (reverse (if (fx= (car starts) n) starts (cons n starts))))]
          [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (cons (fx+ i 1) starts))]
          [else (loop (fx+ i 1) starts)]))))

  ;; Chez's string-hash reads a long string's ends and a sample of its
  ;; middle, so lines that differ only in their middle, as generated data
  ;; often do, would all collide.
  (define (line-hash line)
    (let ([n (string-length line)])
      (let loop ([i 0] [h fnv-basis])
        (if (fx= i n)
            h
            (loop (fx+ i 1) (fxand (fx* (fxxor h (char->integer (string-ref line i))) 16777619) #xFFFFFFFF))))))

  (define (make-line-numbers) (make-hashtable line-hash string=?))

  ;; An atom reads as U+FFFC, so a line holding one is keyed by the atom's
  ;; datum too: two lines are the same only if their atoms are.
  (define (line-key doc s start end)
    (if (let loop ([i start]) (and (fx< i end) (or (char=? (string-ref s i) #\xFFFC) (loop (fx+ i 1)))))
        (let-values ([(out extract) (open-string-output-port)])
          (do ([i start (fx+ i 1)]) ((fx= i end) (extract))
            (let ([c (string-ref s i)])
              (write-char c out)
              (when (char=? c #\xFFFC)
                (let-values ([(t p) (char-token doc i)])
                  (when (document:node? t)
                    (write (document:datums (document:slice doc p (fx+ p 1))) out)))))))
        (substring s start end)))

  ;; Each distinct line is numbered, so lines compare as fixnums.
  (define (line-ids doc s bounds numbers)
    (let* ([count (fx- (vector-length bounds) 1)] [ids (make-vector count)])
      (do ([k 0 (fx+ k 1)]) ((fx= k count) ids)
        (let ([line (line-key doc s (vector-ref bounds k) (vector-ref bounds (fx+ k 1)))])
          (vector-set! ids k
            (or (hashtable-ref numbers line #f)
                (let ([id (hashtable-size numbers)])
                  (hashtable-set! numbers line id)
                  id)))))))

  (define (line-hunks old new)
    (unless (document? old)
      (assertion-violation 'line-hunks "not a document" old))
    (unless (document? new)
      (assertion-violation 'line-hunks "not a document" new))
    (let* ([a (document:text old)]
           [b (document:text new)]
           [numbers (make-line-numbers)])
      (map (lambda (h) (list (hunk-old-start h) (hunk-old-end h) (hunk-new-start h) (hunk-new-end h)))
           (vector-diff (line-ids old a (line-bounds a) numbers) (line-ids new b (line-bounds b) numbers) fx=))))

  ;; A line inside a change keeps its place in it, as far as the change
  ;; reaches on the new side, and says it was changed.
  (define (new-line hunks line)
    (let loop ([hunks hunks] [shift 0])
      (if (null? hunks)
          (values (fx+ line shift) #f)
          (let* ([h (car hunks)] [os (car h)] [oe (cadr h)] [ns (caddr h)] [ne (cadddr h)])
            (cond
              [(fx< line os) (values (fx+ line shift) #f)]
              [(fx< line oe) (values (fx+ ns (fxmin (fx- line os) (fxmax 0 (fx- ne ns 1)))) #t)]
              [else (loop (cdr hunks) (fx+ shift (fx- (fx- ne ns) (fx- oe os))))])))))

  (define (changed-hunks old new)
    (let* ([a (document:text old)]
           [b (document:text new)]
           [a-bounds (line-bounds a)]
           [b-bounds (line-bounds b)]
           [numbers (make-line-numbers)]
           [a-ids (line-ids old a a-bounds numbers)]
           [b-ids (line-ids new b b-bounds numbers)])
      (define (same? i j)
        (let ([c (string-ref a i)])
          (and (char=? c (string-ref b j))
               (or (not (char=? c #\xFFFC)) (same-object? old i new j)))))
      (define (position doc k)
        (fxmax 1 (document:position doc k (document:unit characters))))
      (define (narrowed start end new-start new-end)
        (let* ([m (fxmin (fx- end start) (fx- new-end new-start))]
               [prefix (let loop ([i 0]) (if (and (fx< i m) (same? (fx+ start i) (fx+ new-start i))) (loop (fx+ i 1)) i))]
               [suffix (let loop ([k 0])
                         (if (and (fx< k (fx- m prefix)) (same? (fx- end (fx+ k 1)) (fx- new-end (fx+ k 1))))
                             (loop (fx+ k 1))
                             k))])
          (list (position old (fx+ start prefix)) (position old (fx- end suffix))
                (position new (fx+ new-start prefix)) (position new (fx- new-end suffix)))))
      (filter (lambda (h) (not (and (fx= (car h) (cadr h)) (fx= (caddr h) (cadddr h)))))
        (map (lambda (h)
               (narrowed (vector-ref a-bounds (hunk-old-start h)) (vector-ref a-bounds (hunk-old-end h))
                         (vector-ref b-bounds (hunk-new-start h)) (vector-ref b-bounds (hunk-new-end h))))
             (vector-diff a-ids b-ids fx=)))))

  (define (encode-document doc format)
    (unless (document? doc)
      (assertion-violation 'encode-document "not a document" doc))
    (unless (text-format? format)
      (assertion-violation 'encode-document "not a text format" format))
    (encode doc format))

  (define (encode doc format)
    (if (text-format-literal? format) (encode-literally doc) (encode-text doc format)))

  ;; A raw byte comes as a chunk of its own, the one way a lone byte from
  ;; #x80 up arrives; a character past U+00FF has no byte to be written as.
  (define (encode-literally doc)
    (let-values ([(out extract) (open-bytevector-output-port)])
      (define (no-byte! bv i)
        (let* ([b (bytevector-u8-ref bv i)]
               [c (string-ref (utf8->string (bytevector-slice bv i (fx+ i (cond [(fx< b #xE0) 2] [(fx< b #xF0) 3] [else 4])))) 0)])
          (raise (condition (make-i/o-encoding-error out c) (make-format-condition)
                            (make-message-condition "~a is no byte, and a file read literally holds bytes only")
                            (make-irritants-condition (list (string c)))))))
      (document:for-each-utf8-chunk doc 0 (document:length doc)
        (lambda (bv start end)
          (if (and (fx= (fx- end start) 1) (fx>= (bytevector-u8-ref bv start) #x80))
              (put-u8 out (bytevector-u8-ref bv start))
              (let loop ([i start])
                (when (fx< i end)
                  (let ([b (bytevector-u8-ref bv i)])
                    (cond
                      [(fx< b #x80) (put-u8 out b) (loop (fx+ i 1))]
                      [(fx<= b #xC3)
                       (put-u8 out (fxior (fxsll (fxand b #x03) 6) (fxand (bytevector-u8-ref bv (fx+ i 1)) #x3F)))
                       (loop (fx+ i 2))]
                      [else (no-byte! bv i)])))))))
      (extract)))

  (define (bytevector-slice bv start end)
    (let ([out (make-bytevector (fx- end start))])
      (bytevector-copy! bv start out 0 (fx- end start))
      out))

  (define (encode-text doc format)
    (let-values ([(out extract) (open-bytevector-output-port)] [(crlf) (text-format-crlf? format)])
      (when (text-format-bom? format) (put-bytevector out #vu8(#xEF #xBB #xBF)))
      (document:for-each-utf8-chunk doc 0 (document:length doc)
        (lambda (bv start end)
          (if crlf
              (let loop ([i start] [from start])
                (cond
                  [(fx= i end) (put-bytevector out bv from (fx- end from))]
                  [(fx= (bytevector-u8-ref bv i) 10)
                   (put-bytevector out bv from (fx- i from))
                   (put-bytevector out #vu8(13 10))
                   (loop (fx+ i 1) (fx+ i 1))]
                  [else (loop (fx+ i 1) from)]))
              (put-bytevector out bv start (fx- end start)))))
      (extract)))

  (define (bytes-fingerprint bytes)
    (list (bytevector-length bytes) (fnv bytes 0 (bytevector-length bytes) fnv-basis)))

  (define (disk-fingerprint path)
    (and (there? path)
         (bytes-fingerprint (read-bytes path))))

  (define (flush! port path)
    (flush-output-port port)
    (unless (fx= (host-sync-file! (port-file-descriptor port)) 0)
      (raise (condition (make-i/o-write-error) (make-message-condition "cannot write to disk")
                        (make-irritants-condition (list path))))))

  (define (write-bytes! port path bytes)
    (dynamic-wind
      void
      (lambda () (put-bytevector port bytes) (flush! port path))
      (lambda () (close-port port))))

  (define (write-in-place! path bytes)
    (write-bytes! (open-file-output-port path (file-options no-fail)) path bytes))

  ;; Some file systems cannot flush a folder; the file itself is flushed.
  (define (flush-folder! folder)
    (let ([fd (call-with-c-string folder (lambda (p) (c-open p 0)))])
      (when (fx>= fd 0)
        (host-sync-file! fd)
        (c-close fd))))

  ;; The temporary name carries the process and thread, since two Tunas,
  ;; or two jobs, may save one file at once.
  (define (write-by-rename! path bytes)
    (let* ([folder (path-parent path)]
           [temporary (join folder (format ".~a.tuna-~a-~a" (path-last path) (get-process-id) (get-thread-id)))]
           [port (guard (c [(i/o-file-protection-error? c) #f])
                   (open-file-output-port temporary (file-options no-fail)))])
      (and port
           (begin
             ;; The mode is set before any byte is written, so a private
             ;; file's text is never readable under the default mode.
             (guard (c [#t (close-port port) (call-with-c-string temporary c-unlink) (raise c)])
               (cond [(host-path-owner-and-mode path) => (lambda (found) (change-mode! temporary (fxand (cdr found) #o7777)))])
               (write-bytes! port temporary bytes)
               (let ([errno (rename-errno temporary path)])
                 (unless (fx= errno 0) (raise-system-failure 'write-by-rename! path errno))))
             (flush-folder! folder)
             #t))))

  ;; Renaming over a file with other hard links would split them, and the
  ;; new file would belong to the user rather than the file's owner.
  (define (in-place? path)
    (let ([attributes (guard (c [(i/o-error? c) #f]) (read-file-attributes (true-path path)))])
      (and attributes
           (or (> (file-attributes-links attributes) 1)
               (not (= (file-attributes-uid attributes) (c-geteuid)))))))

  (define (make-folders folder)
    (unless (there? folder)
      (make-folders (path-parent folder))
      (let-values ([(result errno) (call-with-c-string folder (lambda (p) (c-mkdir p #o777)))])
        (unless (fx= result 0) (raise-system-failure 'make-folders folder errno))))
    #t)

  ;; Reading a few KiB of binary as text costs little.
  (define binary-floor 4096)

  (define (open-raw path limit any?)
    (let ([path (true-path path)])
      (cond
        [(folder? path) (vector path 'folder #f #f #f #f #f #f)]
        [(not (there? path))
         (let ([folder (path-parent path)])
           (vector path 'missing 0 #f #f (and (folder? folder) (not (writable? folder))) (not (folder? folder)) #f))]
        [else
         (call-with-regular-file path
           (lambda (port)
             (let* ([size (file-attributes-size (read-file-attributes path))] [n (get-bytevector-n port prefix-length)]
                    [prefix (if (eof-object? n) #vu8() n)] [binary? (binary-prefix? prefix)]
                    [ask? (or (and binary? (> size binary-floor)) (and limit (> size limit)))])
               (vector path 'file size binary? (and (or any? (not ask?)) (bytes-to-end port prefix)) (not (writable? path)) #f prefix))))])))

  (define (raw-true-name raw) (vector-ref raw 0))
  (define (raw-folder? raw) (eq? (vector-ref raw 1) 'folder))
  (define (raw-missing? raw) (eq? (vector-ref raw 1) 'missing))
  (define (raw-size raw) (vector-ref raw 2))
  (define (raw-binary? raw) (vector-ref raw 3))
  (define (raw-bytes raw) (vector-ref raw 4))
  (define (raw-unread? raw) (and (eq? (vector-ref raw 1) 'file) (not (raw-bytes raw))))
  (define (raw-write-protected? raw) (vector-ref raw 5))
  (define (raw-folder-missing? raw) (vector-ref raw 6))
  (define (raw-start raw) (vector-ref raw 7))

  (define (raw->contents raw literally?)
    (let ([format (if literally? literal-text-format plain-text-format)])
      (if (raw-missing? raw)
          (make-contents (text-document (make-bytevector 0)) 0 fnv-basis format #t (raw-folder-missing? raw) (raw-write-protected? raw))
          (decode (raw-bytes raw) format (raw-write-protected? raw)))))

  (define (raw-changes raw old literally?)
    (when (raw-missing? raw)
      (raise (condition (make-i/o-file-does-not-exist-error (raw-true-name raw)) (make-message-condition "no such file")
                        (make-irritants-condition (list (raw-true-name raw))))))
    (let ([contents (raw->contents raw literally?)])
      (cons contents (changed-hunks old (contents-document contents)))))

  (define (read-file path)
    (check-not-folder path)
    (raw->contents (open-raw path #f #t) #f))

  ;; The checks and the write of a save, in one answer: the new
  ;; fingerprint, or what the user must be asked about first. EXPECTED is
  ;; the fingerprint the file may have, or any; a file that holds BYTES
  ;; already is no other program's change, since a save whose answer was
  ;; lost is made again; one that cannot be read may be anything. The path may have become a link since the file was
  ;; visited, and a rename onto a link would replace the link itself.
  (define (save-raw path bytes expected allowed)
    (let* ([path (true-path path)] [folder (path-parent path)] [exists? (there? path)])
      (cond
        [(and (not (memq 'no-folder allowed)) (not (folder? folder))) 'no-folder]
        [(and exists? (not (memq 'write-protected allowed)) (not (writable? path))) 'write-protected]
        [(and exists? (not (eq? expected 'any))
              (let* ([on-disk (guard (c [#t #f]) (read-bytes path))]
                     [fingerprint (if on-disk (bytes-fingerprint on-disk) 'unreadable)])
                (and (not (equal? fingerprint expected)) (not (equal? on-disk bytes)) fingerprint)))
         => (lambda (fingerprint) (cons 'changed fingerprint))]
        [else
         (make-folders folder)
         (check-not-folder path)
         (unless (and (not (and exists? (in-place? path))) (write-by-rename! path bytes))
           (write-in-place! path bytes))
         (bytes-fingerprint bytes)])))

  ;; A symbolic link to nothing is something.
  (define (kind-on-disk path)
    (cond
      [(folder? path) 'folder]
      [(host-path-owner-and-mode path) 'file]
      [else #f]))

  (define (kind-of-path path)
    (let* ([path (true-path path)] [found (host-path-owner-and-mode path)])
      (cond
        [(folder? path) 'folder]
        [found (if (fx= (fxand (cdr found) #o170000) #o100000) 'file 'other)]
        [(host-path-missing? path) #f]
        [else 'unknown])))

  (define (inside? path folder)
    (let ([n (string-length folder)])
      (or (string=? path folder)
          (and (fx> (string-length path) n) (string=? (substring path 0 n) folder)
               (char=? (string-ref path n) #\/)))))

  (define (check-not-inside who from to)
    (cond
      [(string=? to from)
       (raise (condition (make-same-file to) (make-who-condition who)
                         (make-message-condition "the same file") (make-irritants-condition (list from))))]
      [(inside? to from)
       (raise (condition (make-inside-itself to) (make-who-condition who)
                         (make-message-condition "cannot put a folder inside itself")
                         (make-irritants-condition (list from to))))]))

  (define (raise-existing who path)
    (raise (condition (make-i/o-file-already-exists-error path) (make-who-condition who)
                      (make-message-condition "file exists") (make-irritants-condition (list path)))))

  (define (check-absent who path replace?)
    (when (and (not replace?) (file-exists? path #f))
      (raise-existing who path)))

  ;; rename(2) replaces only a file by a file and an empty folder by a
  ;; folder, so every rename refuses the rest before it moves anything.
  (define (check-replaceable from to)
    (when (file-exists? to #f)
      (let ([folder? (file-directory? from #f)] [target-folder? (file-directory? to #f)])
        (cond
          [(and folder? (not target-folder?)) (raise-system-failure 'rename-path from enotdir)]
          [(and target-folder? (not folder?)) (raise-system-failure 'rename-path from eisdir)]
          [(and target-folder? (pair? (directory-list to))) (raise-system-failure 'rename-path from enotempty)]))))

  (define (check-rename from to replace?)
    (check-not-inside 'rename-path from to)
    (check-absent 'rename-path to replace?)
    (check-replaceable from to))

  ;; Copying onto a folder would merge into it, so the target goes first.
  (define (clear-target! to)
    (when (file-exists? to #f)
      (delete-path to)))

  (define (rename-errno from to)
    (let-values ([(result errno)
                  (call-with-c-string from
                    (lambda (f) (call-with-c-string to (lambda (t) (c-rename f t)))))])
      (if (fx= result 0) 0 errno)))

  ;; Across file systems rename(2) fails, and the file is copied, then
  ;; deleted, as mv does. moved is called once to holds the whole file,
  ;; before the deletion, which a cancel can stop part way.
  (define (rename-path from to replace? moved)
    (check-rename from to replace?)
    (let ([errno (rename-errno from to)])
      (cond
        [(fx= errno 0) (moved) #t]
        [(fx= errno exdev)
         (clear-target! to)
         (copy-path from to #f)
         (moved)
         (delete-path from)]
        [else (raise-system-failure 'rename-path from errno)])))

  (define copy-chunk 65536)

  (define (special-file-refusal from)
    (condition (make-i/o-filename-error from) (make-who-condition 'copy-path)
               (make-message-condition "cannot copy a special file")
               (make-irritants-condition (list from))))

  ;; A file put in place of the one examined would be copied with the
  ;; examined one's mode and time, so it is refused, as cp refuses it.
  (define (copy-bytes! from to replace? examined)
    (let ([in (host-open-regular-file from)])
      (unless in (raise (special-file-refusal from)))
      (unless (equal? (host-file-device-and-inode (port-file-descriptor in)) examined)
        (close-port in)
        (raise (condition (make-i/o-filename-error from) (make-who-condition 'copy-path)
                          (make-message-condition "replaced while being copied")
                          (make-irritants-condition (list from)))))
      (call-with-port in
        (lambda (in)
          (call-with-port (open-file-output-port to (if replace? (file-options no-fail) (file-options)))
            (lambda (out)
              (let ([chunk (make-bytevector copy-chunk)])
                (let loop ()
                  (let ([n (get-bytevector-n! in chunk 0 copy-chunk)])
                    (unless (eof-object? n)
                      (put-bytevector out chunk 0 n)
                      (loop)))))))))))

  (define (put-link who target path replace?)
    (check-absent who path replace?)
    (when (file-exists? path #f)
      (if (file-directory? path #f)
          (raise-system-failure who path eisdir)
          (delete-file path #t)))
    (let-values ([(result errno)
                  (call-with-c-string target
                    (lambda (t) (call-with-c-string path (lambda (p) (c-symlink t p)))))])
      (unless (fx= result 0)
        (raise-system-failure who path errno))))

  (define (copy-path from to replace?)
    (check-not-inside 'copy-path from to)
    (let copy ([from from] [to to])
      (let ([attributes (read-file-attributes from)])
        (let ([type (file-attributes-type attributes)])
          (cond
            [(eq? type (file-type folder))
             (if (file-exists? to #f)
                 (unless (and replace? (file-directory? to #f))
                   (check-absent 'copy-path to #f))
                 (mkdir to))
             (for-each (lambda (name) (copy (join from name) (join to name)))
                       (list-sort string<? (directory-list from)))
             (chmod to (file-attributes-mode attributes))]
            [(eq? type (file-type link))
             (put-link 'copy-path (file-attributes-target attributes) to replace?)]
            [(eq? type (file-type other)) (raise (special-file-refusal from))]
            [else
             (copy-bytes! from to replace?
               (cons (file-attributes-device attributes) (file-attributes-inode attributes)))
             (chmod to (file-attributes-mode attributes))])
          (host-set-modified-time! to (file-attributes-modified attributes)))))
    #t)

  (define (delete-path path)
    (let delete ([path path])
      (if (file-directory? path #f)
          (begin
            (for-each (lambda (name) (delete (join path name))) (directory-list path))
            (delete-directory path #t))
          (delete-file path #t)))
    #t)

  (define (two-digits n) (if (< n 10) (format "0~a" n) (number->string n)))

  (define (trash-date)
    (let ([d (current-date)])
      (format "~a-~a-~aT~a:~a:~a" (date-year d) (two-digits (date-month d)) (two-digits (date-day d))
              (two-digits (date-hour d)) (two-digits (date-minute d)) (two-digits (date-second d)))))

  (define (percent-encoded path)
    (let-values ([(out extract) (open-string-output-port)])
      (bytevector-for-each
        (lambda (b)
          (let ([c (integer->char b)])
            (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\/ #\- #\_ #\. #\~)))
                (put-char out c)
                (put-string out (string-append "%" (string-upcase (if (< b 16) (format "0~x" b) (format "~x" b))))))))
        (string->utf8 path))
      (extract)))

  (define (bytevector-for-each proc bv)
    (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv)))
      (proc (bytevector-u8-ref bv i))))

  (define (trash-folder)
    (let ([data (let ([xdg (getenv "XDG_DATA_HOME")])
                  (if (and xdg (fx> (string-length xdg) 0)) xdg (join (or (getenv "HOME") "/") ".local/share")))])
      (join data "Trash")))

  ;; A copy's folders have their originals' modes, which may refuse the
  ;; deletion.
  (define (delete-copy path)
    (when (file-directory? path #f)
      (chmod path #o700)
      (for-each (lambda (name) (delete-copy (join path name))) (directory-list path)))
    (if (file-directory? path #f) (delete-directory path #f) (delete-file path #f)))

  ;; The info file is made first and exclusively, so two trashings of
  ;; files with one name never take the same name, as the freedesktop.org
  ;; trash specification asks. A quit stops the job, which no guard sees,
  ;; so a winder takes back a copy cut short, whose original is whole, and
  ;; an info file that names nothing in the trash. No stop may come
  ;; between that file's making and its noting, or it would stay.
  (define (move-to-home-trash path)
    (let* ([trash (trash-folder)] [files (join trash "files")] [info (join trash "info")] [ending ".trashinfo"]
           [target #f] [info-file #f] [port #f] [copying? #f])
      (define (claim! n)
        (let* ([number (if (fx= n 1) "" (format ".~a" n))]
               [name (string-append (utf8-prefix (path-last path) (fx- name-limit (string-length number) (string-length ending))) number)]
               [its-info (join info (string-append name ending))])
          (set! target (join files name))
          (unless (and (not (file-exists? target #f))
                       (with-interrupts-disabled
                         (set! port (host-open-new-file its-info #o666 (buffer-mode none)))
                         (when port (set! info-file its-info))
                         port))
            (claim! (fx+ n 1)))))
      (for-each (lambda (folder)
                  (unless (file-exists? folder)
                    (make-folders folder)
                    (chmod folder #o700)))
                (list trash files info))
      (dynamic-wind
        void
        (lambda ()
          (claim! 1)
          (put-bytevector port (string->utf8 (format "[Trash Info]\nPath=~a\nDeletionDate=~a\n" (percent-encoded path) (trash-date))))
          (close-port port)
          (check-rename path target #f)
          (let ([errno (rename-errno path target)])
            (cond
              [(fx= errno 0) (void)]
              [(fx= errno exdev)
               (set! copying? #t)
               (copy-path path target #f)
               (set! copying? #f)
               (delete-path path)]
              [else (raise-system-failure 'move-to-home-trash path errno)])))
        (lambda ()
          (when info-file
            (close-port port)
            (guard (c [(i/o-error? c) (void)])
              (when copying? (delete-copy target)))
            (unless (file-exists? target #f)
              (delete-file info-file #f))
            (set! info-file #f))))))

  ;; The Finder shows nothing of the freedesktop.org trash.
  (define (trash-path path)
    (if (memq (machine-type) '(ta6osx tarm64osx))
        (move-to-mac-trash path)
        (move-to-home-trash path))
    #t)

  (define (make-new-folder path)
    (check-absent 'make-new-folder path #f)
    (make-folders path))

  (define (make-new-file path)
    (make-folders (path-parent path))
    (let ([port (host-open-new-file path #o666 (buffer-mode none))])
      (unless port (raise-existing 'make-new-file path))
      (close-port port)
      #t))

  (define (device-and-inode path)
    (guard (c [(i/o-error? c) #f])
      (let ([attributes (read-file-attributes path)])
        (cons (file-attributes-device attributes) (file-attributes-inode attributes)))))

  ;; A link in place of what it leads to would destroy it. The disk tells
  ;; when another name is the same file, as through a link, or in another
  ;; case where the file system ignores case.
  (define (leads-to-itself? target path)
    (let* ([target (if (path-absolute? target) target (join (path-parent path) target))]
           [named (true-folders-path target)])
      (or (string=? path named)
          (let ([replaced (device-and-inode path)])
            (and replaced
                 (or (equal? replaced (device-and-inode named)) (equal? replaced (device-and-inode (true-path target)))))))))

  (define (make-link target path replace?)
    (when (leads-to-itself? target path)
      (raise (condition (make-same-file path) (make-who-condition 'make-link)
                        (make-message-condition "the same file") (make-irritants-condition (list path)))))
    (put-link 'make-link target path replace?)
    #t)

  ;; NAME_MAX on ext4, btrfs, xfs, tmpfs and APFS.
  (define name-limit 255)

  (define (utf8-prefix s limit)
    (let ([n (string-length s)])
      (let loop ([i 0] [bytes 0])
        (if (fx= i n)
            s
            (let* ([c (char->integer (string-ref s i))]
                   [next (fx+ bytes (cond [(fx< c #x80) 1] [(fx< c #x800) 2] [(fx< c #x10000) 3] [else 4]))])
              (if (fx> next limit) (substring s 0 i) (loop (fx+ i 1) next)))))))

  (define (utf8-length s) (bytevector-length (string->utf8 s)))

  (define (last-dot name end)
    (let loop ([i (fx- end 1)])
      (cond
        [(fx<= i 0) #f]
        [(char=? (string-ref name i) #\.) i]
        [else (loop (fx- i 1))])))

  (define (ascii-alphanumeric? c)
    (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)))

  ;; As Firefox splits a name: a compressed archive's two extensions stay
  ;; together, and a leading dot marks a hidden file, not an extension.
  (define (file-name-extension-start name)
    (let* ([n (string-length name)] [dot (last-dot name n)])
      (if dot
          (let ([inner (and (member (string-downcase (substring name (fx+ dot 1) n)) '("gz" "bz2" "xz" "zst" "lzma" "z"))
                            (last-dot name dot))])
            (if (and inner
                     (fx<= 1 (fx- dot inner 1) 3)
                     (let loop ([i (fx+ inner 1)]) (or (fx= i dot) (and (ascii-alphanumeric? (string-ref name i)) (loop (fx+ i 1))))))
                inner
                dot))
          n)))

  ;; A name too long for its number is shortened before its extension; a
  ;; base with no room left stays whole, so the system refuses the name.
  (define (numbered-name name n)
    (if (fx= n 1)
        name
        (let* ([start (file-name-extension-start name)]
               [base (substring name 0 start)]
               [ending (string-append (format " (~a)" n) (substring name start (string-length name)))]
               [room (fx- name-limit (utf8-length ending))]
               [cut (if (fx> room 0) (utf8-prefix base room) "")])
          (string-append (if (string=? cut "") base cut) ending))))

  ;; The in and out of a critical wind run whole, so neither may raise:
  ;; an escape from one would leave interrupts disabled. A stop can land
  ;; anywhere in the body, and the out deletes the file it leaves part
  ;; written, which would look whole under its name. An unbuffered port
  ;; holds no bytes for the out's close to write. Chez's own open, made
  ;; with interrupts disabled, keeps every other thread from collecting
  ;; while a slow file system answers; host-open-new-file does not.
  (define (write-new-path! path bytes mode)
    (let ([port #f] [refusal #f] [written #f])
      (dynamic-wind #t
        (lambda ()
          (guard (c [#t (set! refusal c)])
            (set! port (host-open-new-file path mode (buffer-mode none)))))
        (lambda ()
          (when refusal (raise refusal))
          (and port
               (begin
                 (put-bytevector port bytes)
                 (flush! port path)
                 (close-port port)
                 (set! written #t)
                 #t)))
        (lambda ()
          (when (and port (not written))
            (guard (c [#t #f]) (close-port port))
            (delete-file path #f))))))

  ;; write-new! takes Chez's file options, so a mode is what Chez's own
  ;; open would give for them.
  (define (permission-mode options)
    (define (when-given option bits) (if (enum-set-subset? option options) bits 0))
    (define (unless-given option bits) (if (enum-set-subset? option options) 0 bits))
    (fold-left fxior 0
      (list (when-given (file-options perm-set-user-id) #o4000) (when-given (file-options perm-set-group-id) #o2000)
            (when-given (file-options perm-sticky) #o1000) (unless-given (file-options perm-no-user-read) #o400)
            (unless-given (file-options perm-no-user-write) #o200) (when-given (file-options perm-user-execute) #o100)
            (unless-given (file-options perm-no-group-read) #o40) (unless-given (file-options perm-no-group-write) #o20)
            (when-given (file-options perm-group-execute) #o10) (unless-given (file-options perm-no-other-read) #o4)
            (unless-given (file-options perm-no-other-write) #o2) (when-given (file-options perm-other-execute) #o1))))

  ;; Each name is claimed by an exclusive create rather than looked up
  ;; first, so another writer, a link planted at the name, and a folder
  ;; that ignores case or normalization all make it take the next number.
  (define (write-new-file folder name bytes mode)
    (unless (file-directory? folder)
      (raise (condition (make-i/o-file-does-not-exist-error folder) (make-message-condition "no such folder")
                        (make-irritants-condition (list folder)))))
    (let loop ([n 1])
      (let ([path (join folder (numbered-name name n))])
        (if (write-new-path! path bytes mode)
            (begin (flush-folder! folder) path)
            (loop (fx+ n 1)))))))
