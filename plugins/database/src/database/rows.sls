;; Rows kept as they came, the cells' bytes end to end: a hundred thousand
;; rows of strings take several times the memory.
(library (database rows)
  (export make-rows-builder builder-add-null! builder-add-integer! builder-add-real! builder-add-text!
          builder-add-blob! builder-add-cell! builder-add-whole-letters! builder-rows builder-size
          rows? rows-columns rows-count rows-size rows-ref rows-kind rows-row
          rows-select rows-within empty-rows
          make-column column? column-name column-type column-modifier column-origin
          damaged? damaged-bytes make-damaged)
  (import (chezscheme))

  ;; type and modifier are the server's numbers for the type, or #f. origin
  ;; is a pair of the server's numbers for the table and the column of it
  ;; that the values are taken from as they are, or #f.
  (define-record-type column
    (nongenerative)
    (sealed #t)
    (fields name type modifier origin)
    (protocol
      (lambda (new)
        (case-lambda
          [(name type) (new name type #f #f)]
          [(name type modifier origin) (new name type modifier origin)]))))

  ;; Text that is not UTF-8, which SQLite files and SQL_ASCII databases may
  ;; hold, as its bytes.
  (define-record-type damaged (nongenerative) (sealed #t) (fields bytes))

  (define-record-type (rows make-rows rows?)
    (nongenerative)
    (sealed #t)
    (fields columns count bytes ends kinds))

  (define kind-null 0)
  (define kind-integer 1)
  (define kind-real 2)
  (define kind-ascii 3)
  (define kind-text 4)
  (define kind-blob 5)
  (define kind-damaged 6)

  (define-record-type (builder new-builder builder?)
    (nongenerative)
    (sealed #t)
    (fields columns (mutable cells) (mutable bytes) (mutable size) (mutable ends) (mutable kinds)))

  (define (make-rows-builder columns)
    (unless (and (vector? columns) (for-all column? (vector->list columns)))
      (assertion-violation 'make-rows-builder "not a vector of columns" columns))
    (new-builder columns 0 (make-bytevector 4096) 0 (make-bytevector 1024) (make-bytevector 256)))

  (define (grown bytes used needed)
    (if (fx<= needed (bytevector-length bytes))
        bytes
        (let ([new (make-bytevector (fxmax needed (fx* 2 (bytevector-length bytes))))])
          (bytevector-copy! bytes 0 new 0 used)
          new)))

  (define (add! b kind source start count)
    (let* ([cell (builder-cells b)] [size (builder-size b)] [end (fx+ size count)])
      (when (fx> end #xFFFFFFFF) (error 'builder-add-cell! "rows take more than four gigabytes"))
      (builder-bytes-set! b (grown (builder-bytes b) size end))
      (builder-ends-set! b (grown (builder-ends b) (fx* 4 cell) (fx* 4 (fx+ cell 1))))
      (builder-kinds-set! b (grown (builder-kinds b) cell (fx+ cell 1)))
      (bytevector-copy! source start (builder-bytes b) size count)
      (bytevector-u32-native-set! (builder-ends b) (fx* 4 cell) end)
      (bytevector-u8-set! (builder-kinds b) cell kind)
      (builder-size-set! b end)
      (builder-cells-set! b (fx+ cell 1))))

  (define (builder-add-null! b) (add! b kind-null #vu8() 0 0))

  (define (add-all! b kind bytes) (add! b kind bytes 0 (bytevector-length bytes)))

  (define (builder-add-integer! b n) (add-all! b kind-integer (string->utf8 (number->string n))))

  (define (builder-add-real! b x)
    (let ([bytes (make-bytevector 8)])
      (bytevector-ieee-double-native-set! bytes 0 x)
      (add-all! b kind-real bytes)))

  (define (builder-add-text! b bytes)
    (add-all! b (cond [(ascii? bytes) kind-ascii] [(utf8->text bytes) kind-text] [else kind-damaged]) bytes))

  (define (builder-add-blob! b bytes) (add-all! b kind-blob bytes))

  (define (builder-add-cell! b rows row column)
    (let ([cell (cell-index rows row column)])
      (add! b (bytevector-u8-ref (rows-kinds rows) cell) (rows-bytes rows) (cell-start rows cell)
        (fx- (cell-end rows cell) (cell-start rows cell)))))

  (define (builder-add-whole-letters! b bytes)
    (let loop ([n (bytevector-length bytes)] [left 3])
      (cond
        [(utf8->text (cut-to bytes n)) (builder-add-text! b (cut-to bytes n))]
        [(or (fx= left 0) (fx= n 0)) (builder-add-text! b bytes)]
        [else (loop (fx- n 1) (fx- left 1))])))

  (define (cut-to bytes n)
    (if (fx= n (bytevector-length bytes))
        bytes
        (let ([new (make-bytevector n)]) (bytevector-copy! bytes 0 new 0 n) new)))

  (define (builder-rows b)
    (let ([cells (builder-cells b)] [width (vector-length (builder-columns b))])
      (unless (if (fx= width 0) (fx= cells 0) (fx= 0 (fxmod cells width)))
        (assertion-violation 'builder-rows "the last row lacks cells" cells width))
      (make-rows (builder-columns b) (if (fx= width 0) 0 (fxdiv cells width)) (cut-to (builder-bytes b) (builder-size b))
        (cut-to (builder-ends b) (fx* 4 cells)) (cut-to (builder-kinds b) cells))))

  (define (empty-rows columns) (builder-rows (make-rows-builder columns)))

  (define (rows-size rows)
    (fx+ (bytevector-length (rows-bytes rows)) (fx* 5 (bytevector-length (rows-kinds rows)))))

  (define (rows-within rows bytes)
    (let ([width (vector-length (rows-columns rows))] [count (rows-count rows)])
      (if (or (fx= width 0) (<= (rows-size rows) bytes))
          count
          (let loop ([row 0])
            (cond [(fx= row count) count] [(> (cell-end rows (fx- (fx* (fx+ row 1) width) 1)) bytes) (fx+ row 1)] [else (loop (fx+ row 1))])))))

  (define (cell-index rows row column)
    (let ([width (vector-length (rows-columns rows))])
      (unless (and (fixnum? row) (fx<= 0 row) (fx< row (rows-count rows)))
        (assertion-violation 'rows-ref "not a row" row))
      (unless (and (fixnum? column) (fx<= 0 column) (fx< column width))
        (assertion-violation 'rows-ref "not a column" column))
      (fx+ (fx* row width) column)))

  (define (cell-start rows cell)
    (if (fx= cell 0) 0 (bytevector-u32-native-ref (rows-ends rows) (fx* 4 (fx- cell 1)))))

  (define (cell-end rows cell) (bytevector-u32-native-ref (rows-ends rows) (fx* 4 cell)))

  ;; #f for NULL, a string, an exact integer, a flonum, a bytevector for
  ;; binary data, or damaged text.
  (define (rows-ref rows row column)
    (let* ([cell (cell-index rows row column)] [kind (bytevector-u8-ref (rows-kinds rows) cell)]
           [bytes (rows-bytes rows)] [start (cell-start rows cell)] [end (cell-end rows cell)])
      (define (copy)
        (let ([new (make-bytevector (fx- end start))])
          (bytevector-copy! bytes start new 0 (fx- end start))
          new))
      (cond
        [(fx= kind kind-ascii) (ascii->string bytes start end)]
        [(fx= kind kind-null) #f]
        [(fx= kind kind-integer) (string->number (ascii->string bytes start end))]
        [(fx= kind kind-real) (bytevector-ieee-double-native-ref (copy) 0)]
        [(fx= kind kind-text) (utf8->text (copy))]
        [(fx= kind kind-blob) (copy)]
        [else (make-damaged (copy))])))

  (define (rows-kind rows row column)
    (let ([kind (bytevector-u8-ref (rows-kinds rows) (cell-index rows row column))])
      (vector-ref '#(null integer real text text blob damaged) kind)))

  (define (rows-row rows row)
    (let* ([width (vector-length (rows-columns rows))] [v (make-vector width)])
      (do ([i 0 (fx+ i 1)]) ((fx= i width) v)
        (vector-set! v i (rows-ref rows row i)))))

  (define (rows-select rows first count indexes)
    (let ([b (make-rows-builder (list->vector (map (lambda (i) (vector-ref (rows-columns rows) i)) indexes)))])
      (do ([row first (fx+ row 1)]) ((fx= row (fx+ first count)) (builder-rows b))
        (for-each (lambda (i) (builder-add-cell! b rows row i)) indexes))))

  (define (ascii? bytes)
    (let ([n (bytevector-length bytes)])
      (let loop ([i 0])
        (or (fx= i n) (and (fx< (bytevector-u8-ref bytes i) #x80) (loop (fx+ i 1)))))))

  (define (ascii->string bytes start end)
    (let ([s (make-string (fx- end start))])
      (do ([i start (fx+ i 1)] [j 0 (fx+ j 1)]) ((fx= i end) s)
        (string-set! s j (integer->char (bytevector-u8-ref bytes i))))))

  ;; utf8->string drops a leading U+FEFF as a byte order mark, and puts
  ;; U+FFFD, which valid text may hold too, in place of a byte that is not
  ;; UTF-8.
  (define (utf8->text bytes)
    (let ([s (if (and (fx>= (bytevector-length bytes) 3) (fx= (bytevector-u8-ref bytes 0) #xEF)
                      (fx= (bytevector-u8-ref bytes 1) #xBB) (fx= (bytevector-u8-ref bytes 2) #xBF))
                 (string-append "\xFEFF;" (utf8->string bytes))
                 (utf8->string bytes))])
      (and (or (not (holds-replacement? s)) (equal? (string->utf8 s) bytes)) s)))

  (define (holds-replacement? s)
    (let ([n (string-length s)])
      (let loop ([i 0])
        (and (fx< i n) (or (char=? (string-ref s i) #\xFFFD) (loop (fx+ i 1)))))))

  ;; Keys that hold such text are looked up by it.
  (record-type-equal-procedure (record-type-descriptor damaged)
    (lambda (a b same?) (same? (damaged-bytes a) (damaged-bytes b))))
  (record-type-hash-procedure (record-type-descriptor damaged)
    (lambda (d hash) (hash (damaged-bytes d)))))
