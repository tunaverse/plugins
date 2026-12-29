(library (database sqlite)
  (export sqlite-driver)
  (import (chezscheme) (sqlite) (only (host) host-path-missing? host-real-path lstat-entry stat)
          (database rows) (database statement) (database driver) (database sqlite-catalogue))

  (define-record-type handle
    (nongenerative)
    (sealed #t)
    (fields path read-only? lock (mutable connection) (mutable abandoned?) (mutable utf-8?) (mutable about)
            (mutable identity) (mutable version)))

  (define (prepare opening)
    (make-handle (cdr (assoc "path" (opening-settings opening))) (opening-read-only? opening) (make-mutex) #f #f #t '() #f #f))

  ;; A run of rows ends at so many or once they have so many bytes: some
  ;; rows are as large as a thousand others.
  (define rows-per-run 200)
  (define bytes-per-run 4000000)

  (define (refuse kind message . arguments)
    (raise (failure-of kind #f (apply format message arguments) #f #f #f)))

  (define c-lstat (foreign-procedure __collect_safe lstat-entry (uptr uptr) int))

  ;; Which file the path leads to, missing, or #f where that cannot be
  ;; told. The file is not opened for it: closing a descriptor of a file
  ;; lets go of every lock the process has on it, SQLite's own among them.
  (define (identity path)
    (let ([real (host-real-path path)])
      (if real
          (let* ([bytes (string->utf8 real)] [n (bytevector-length bytes)]
                 [name (make-immobile-bytevector (fx+ n 1) 0)] [status (make-immobile-bytevector (ftype-sizeof stat) 0)])
            (bytevector-copy! bytes 0 name 0 n)
            (let ([result (c-lstat (object->reference-address name) (object->reference-address status))]
                  [s (make-ftype-pointer stat (object->reference-address status))])
              (let ([found (and (fx= result 0) (cons (ftype-ref stat (device) s) (ftype-ref stat (inode) s)))])
                (keep-live name)
                (keep-live status)
                found)))
          (and (host-path-missing? path) 'missing))))

  (define (check-file h)
    (let ([opened (handle-identity h)] [now (identity (handle-path h))])
      (cond
        [(eq? now 'missing) (refuse 'lost "the file ~a is not there any more" (handle-path h))]
        [(and opened now (not (equal? opened now))) (refuse 'lost "the file ~a was replaced by another" (handle-path h))])))

  (define (data-version c) (sqlite-value c "pragma data_version"))

  ;; The version changes with what any other connection commits. Where one
  ;; is writing it cannot be read, and is at the next time.
  (define (check h)
    (check-file h)
    (let ([version (guard (x [(sqlite-busy-error? x) (handle-version h)]) (data-version (open-connection h)))])
      (and (not (eqv? version (handle-version h)))
           (begin (handle-version-set! h version) #t))))

  ;; SQLite's own default makes a file where there is none.
  (define (connect! h)
    (let ([path (handle-path h)])
      (cond
        [(host-path-missing? path) (refuse 'missing "there is no file ~a" path)]
        [(file-directory? path) (refuse 'other "~a is a folder" path)])
      (handle-identity-set! h (identity path))
      (let ([c (sqlite-open path (if (handle-read-only? h) (sqlite-open-options read-only) (sqlite-open-options read-write)))])
        (unless (with-mutex (handle-lock h)
                  (and (not (handle-abandoned? h)) (begin (handle-connection-set! h c) #t)))
          (sqlite-close c)
          (refuse 'lost "the connection was given up"))
        (check-file h)
        ;; The first query finds out whether the file is a database, and
        ;; fails for one whose key is not known.
        (handle-utf-8?-set! h (string=? "UTF-8" (sqlite-value c "pragma encoding")))
        (let ([journal (sqlite-value c "pragma journal_mode")])
          (sqlite-execute c "pragma trusted_schema = off")
          (sqlite-execute c "pragma foreign_keys = on")
          (sqlite-create-function! c "tuna_fingerprint" 1 fingerprint (sqlite-function-options direct-only))
          (handle-about-set! h
            (list (cons 'version (sqlite-version)) (cons 'path path) (cons 'journal journal) (cons 'encoding (sqlite-value c "pragma encoding")))))
        (handle-version-set! h (data-version c))
        ;; A file opened read-only stays so, but a file attached to it
        ;; need not.
        (when (handle-read-only? h)
          (sqlite-set-authorizer! c (lambda (action first second database source) (not (memq action '(attach detach)))))))))

  (define multiplier #x5851F42D4C957F2D)

  ;; Tells a long value from the same one after a change. Each step can be
  ;; undone, so a change within one eight bytes is always seen, and any
  ;; other but one time in 2^60.
  (define (fingerprint bytes)
    (define odd (fxior (bitwise-and multiplier (greatest-fixnum)) 1))
    (define (mix h word)
      (let ([h (fx*/wraparound (fxxor h word) odd)]) (fxxor h (fxsrl h 29))))
    (and bytes
         (let* ([n (bytevector-length bytes)] [whole (fx- n (fxmod n 7))])
           (let loop ([i 0] [h n])
             (if (fx< i whole)
                 (loop (fx+ i 7)
                   (mix h (fxior (bytevector-u32-ref bytes i (endianness little)) (fxsll (bytevector-u16-ref bytes (fx+ i 4) (endianness little)) 32)
                                 (fxsll (bytevector-u8-ref bytes (fx+ i 6)) 48))))
                 (let rest ([i i] [h h])
                   (if (fx< i n) (rest (fx+ i 1) (mix h (bytevector-u8-ref bytes i))) h)))))))

  (define (open-connection h)
    (or (and (not (handle-abandoned? h)) (handle-connection h)) (refuse 'lost "the connection was closed")))

  (define (close h)
    (let ([c (with-mutex (handle-lock h)
               (let ([c (handle-connection h)])
                 (handle-abandoned?-set! h #t)
                 (handle-connection-set! h #f)
                 c))])
      (when c (sqlite-close c))))

  (define (interrupt h) (let ([c (handle-connection h)]) (when c (sqlite-interrupt c))))

  ;; Closing waits for what runs, so whoever gives up only ends that, and
  ;; the thread it ran on closes.
  (define (abandon h)
    (with-mutex (handle-lock h) (handle-abandoned?-set! h #t))
    (interrupt h))

  (define (failure-from c)
    (cond
      [(sqlite-error? c)
       (let ([code (sqlite-error-code c)])
         (failure-of
           (case (fxand code 255) [(9) 'interrupted] [(5 6) 'locked] [(8) 'read-only] [(23) 'denied] [else 'other])
           code (condition-message c) #f #f (sqlite-error-offset c)))]
      [(and (assertion-violation? c) (who-condition? c) (memq (condition-who c) '(sqlite-prepare sqlite-bind!)))
       (failure-of 'other #f (condition-text c) #f #f #f)]
      [else #f]))

  ;; Text comes in the file's own encoding when its bytes are asked for
  ;; first, and is known to be damaged only where it cannot be decoded.
  (define (add-text! h b s i)
    (if (handle-utf-8? h)
        (builder-add-text! b (sqlite-column-blob s i))
        (let ([text (guard (c [(sqlite-decoding-error? c) #f]) (sqlite-column-text s i))])
          (builder-add-text! b (if text (string->utf8 text) (sqlite-column-blob s i))))))

  (define (add-row! h b s width)
    (do ([i 0 (fx+ i 1)]) ((fx= i width))
      (case (sqlite-column-type s i)
        [(null) (builder-add-null! b)]
        [(integer) (builder-add-integer! b (sqlite-column-integer s i))]
        [(real) (builder-add-real! b (sqlite-column-real s i))]
        [(text) (add-text! h b s i)]
        [else (builder-add-blob! b (sqlite-column-blob s i))])))

  (define (row-size s width)
    (let loop ([i 0] [size 0])
      (if (fx= i width)
          size
          (loop (fx+ i 1) (fx+ size (case (sqlite-column-type s i) [(null) 0] [(integer real) 8] [else (bytevector-length (sqlite-column-blob s i))]))))))

  ;; Finished before it returns, since a statement half read keeps others
  ;; from writing.
  (define (run h sql arguments receive notice)
    (define c (open-connection h))
    (define before (sqlite-total-changes c))
    (define s (sqlite-prepare c sql))
    (define (read-rows width)
      (define columns
        (list->vector (map (lambda (i) (make-column (sqlite-column-name s i) #f)) (iota width))))
      (define (go-on wanted) (cond [(procedure? wanted) (skip-rows wanted)] [wanted (next-run #f)] [else #t]))
      (define (next-run first?)
        (let ([b (make-rows-builder columns)])
          (let next-row ([n 0])
            (cond
              [(or (fx= n rows-per-run) (fx>= (builder-size b) bytes-per-run)) (go-on (receive (builder-rows b)))]
              [(sqlite-step s) (add-row! h b s width) (next-row (fx+ n 1))]
              [(or first? (fx> n 0)) (receive (builder-rows b)) #f]
              [else #f]))))
      (define (skip-rows count)
        (let next-row ([n 0] [size 0])
          (cond
            [(or (fx= n rows-per-run) (fx>= size bytes-per-run)) (if (count n size) (next-row 0 0) #t)]
            [(sqlite-step s) (next-row (fx+ n 1) (fx+ size (row-size s width)))]
            [else (when (fx> n 0) (count n size)) #f])))
      (next-run #t))
    (dynamic-wind
      void
      (lambda ()
        (apply sqlite-bind! s arguments)
        (let* ([width (sqlite-column-count s)] [stopped? (if (fx= width 0) (begin (sqlite-step s) #f) (read-rows width))])
          (make-outcome #f
            (cond
              ;; The total counts what triggers and cascades changed too,
              ;; and the statement's own count is the last writing one's.
              [(not (= before (sqlite-total-changes c))) (sqlite-changes c)]
              [(member (first-word sqlite-dialect sql) '("insert" "replace" "update" "delete")) 0]
              [else #f])
            stopped? #f)))
      (lambda () (sqlite-finalize s))))

  (define reading-pragmas
    '("table_info" "table_xinfo" "table_list" "index_list" "index_info" "index_xinfo" "foreign_key_list" "foreign_key_check"
      "integrity_check" "quick_check"))

  (define acting-pragmas '("wal_checkpoint" "optimize" "incremental_vacuum" "shrink_memory"))

  ;; A pragma with a value sets something, but for those that take a name.
  ;; EXPLAIN runs nothing, but a pragma acts as it is prepared.
  (define (only-reads? explaining? action first second)
    (case action
      [(select read function recursive transaction savepoint) #t]
      [(pragma) (and (not (member (string-downcase first) acting-pragmas)) (or (not second) (member (string-downcase first) reading-pragmas)) #t)]
      [else explaining?]))

  ;; A file opened read-only refuses by itself. For another, SQLite says
  ;; what the statement would do before it does any of it.
  (define (read-only h sql run keep?)
    (define c (open-connection h))
    (define explaining? (equal? "explain" (first-word sqlite-dialect sql)))
    (define refused? #f)
    (if (handle-read-only? h)
        (run)
        (dynamic-wind
          (lambda ()
            (sqlite-set-authorizer! c
              (lambda (action first second database source)
                (or (only-reads? explaining? action first second) (begin (set! refused? #t) #f)))))
          (lambda ()
            (guard (x [(and refused? (failure? x) (eq? (failure-kind x) 'denied))
                       (raise (failure-of 'read-only (failure-code x) "the statement would change the file" #f #f #f))])
              (run)))
          (lambda () (sqlite-set-authorizer! c #f)))))

  (define table-actions
    '(insert delete update create-table drop-table create-temp-table drop-temp-table create-index drop-index create-view drop-view create-trigger drop-trigger
      alter-table create-vtable drop-vtable))

  ;; SQLite asks as it prepares the statement about all it will do, in
  ;; triggers and cascades too. A pragma acts by being prepared.
  (define (touched h sql arguments)
    (define c (open-connection h))
    (define found '())
    (define (note! action first second database source)
      (when (memq action table-actions)
        ;; ALTER TABLE names its database first.
        (let ([t (list action (if (eq? action 'alter-table) first database) (if (eq? action 'alter-table) second first))])
          (unless (or (member t found) (not (caddr t)) (starts-with-sqlite? (caddr t))) (set! found (cons t found)))))
      #t)
    (if (or (handle-read-only? h) (equal? "pragma" (first-word sqlite-dialect sql)))
        '()
        (dynamic-wind
          (lambda () (sqlite-set-authorizer! c note!))
          (lambda ()
            (guard (x [(sqlite-error? x) (void)]) (sqlite-finalize (sqlite-prepare c sql)))
            (map (lambda (t) (make-touched (car t) (cadr t) (caddr t) #f)) (reverse found)))
          (lambda () (sqlite-set-authorizer! c #f)))))

  (define (starts-with-sqlite? name) (and (fx>= (string-length name) 7) (string-ci=? "sqlite_" (substring name 0 7))))

  (define (parameter-types h sql count) (make-list count #f))

  (define (transaction h) (if (sqlite-autocommit? (open-connection h)) 'idle 'open))

  (define sqlite-driver
    (make-driver 'sqlite sqlite-dialect prepare connect! close abandon interrupt failure-from
      run read-only check check-file transaction
      (lambda (h) (sqlite-total-changes (open-connection h)))
      ;; Kept open, a file takes nothing from anyone.
      (lambda (h) #t)
      handle-about sqlite-catalogue parameter-types touched
      (lambda (h proc)
        (sqlite-set-preupdate-hook! (open-connection h)
          proc)))))
