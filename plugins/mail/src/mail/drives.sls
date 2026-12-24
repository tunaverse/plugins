#!tuna
(plugin (mail drives))
(import (mail on-thread) (processes)
        (only (host) host-file-system-space file-system-space-available host-user-name))

(define-record-type (%drive %make-drive drive?)
  (sealed #t)
  (fields device mount free folder))

(define (%check-drive who v) (unless (drive? v) (assertion-violation who "not a drive" v)))

(define (mount v) (%check-drive 'mail/drives:mount v) (%drive-mount v))
(define (free v) (%check-drive 'mail/drives:free v) (%drive-free v))

(define (own-folder v) (%check-drive 'mail/drives:own-folder v) (%drive-folder v))

(define (%words s)
  (let loop ([i 0] [start 0] [words '()])
    (define (with-word) (if (fx= i start) words (cons (substring s start i) words)))
    (cond
      [(fx= i (string-length s)) (reverse (with-word))]
      [(char=? (string-ref s i) #\space) (loop (fx+ i 1) (fx+ i 1) (with-word))]
      [else (loop (fx+ i 1) start words)])))

(define (%lines s)
  (let loop ([i 0] [start 0] [lines '()])
    (cond
      [(fx= i (string-length s)) (reverse lines)]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) lines))]
      [else (loop (fx+ i 1) start lines)])))

(define (%join words) (fold-left (lambda (joined word) (string-append joined " " word)) (car words) (cdr words)))

;; A device's and a folder's name can hold spaces, so the line is read from
;; the column that ends in a percent sign.
(define (%drive-of line)
  (let loop ([before '()] [words (%words line)])
    (cond
      [(or (null? words) (null? (cdr words))) #f]
      [(and (fx>= (length before) 4) (char=? (string-ref (car words) (fx- (string-length (car words)) 1)) #\%)
            (string->number (car before)) (string->number (cadr before)))
       (%make-drive (%join (reverse (cdddr before))) (%join (cdr words)) (* 1024 (string->number (car before))) #f)]
      [else (loop (cons (car words) before) (cdr words))])))

;; df fails when it cannot read one of them, and prints the others.
(define (%df . arguments)
  (let-values ([(status output errors)
                (processes:run "df" (cons "-Pk" arguments) #f (processes:options [separate-stderr #t] [environment '(("LC_ALL" . "C"))]))])
    (let ([lines (%lines (utf8->string output))]) (if (null? lines) '() (filter values (map %drive-of (cdr lines)))))))

(define %c-access
  (begin
    (load-shared-object #f)
    (foreign-procedure "access" (string int) int)))

(define %write-and-enter 3)

(define (%writable? folder) (fx= 0 (%c-access folder %write-and-enter)))

(define (%existing path) (if (or (file-exists? path) (string=? path "/") (string=? path "")) path (%existing (path-parent path))))

(define (writable? path)
  (unless (string? path) (assertion-violation 'mail/drives:writable? "not a path" path))
  (mail/on-thread:call (lambda () (%writable? (%existing path)))))

(define (of path)
  (unless (string? path) (assertion-violation 'mail/drives:of "not a path" path))
  (let ([found (%df (mail/on-thread:call (lambda () (%existing path))))]) (and (pair? found) (car found))))

(define (same? path other)
  (let ([a (of path)] [b (of other)]) (and a b (string=? (%drive-device a) (%drive-device b)))))

(define (%starts-with? s start)
  (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

(define (%holds-files? d)
  (let ([device (%drive-device d)])
    (or (and (%starts-with? device "/dev/") (not (%starts-with? device "/dev/loop")))
        (%starts-with? device "//")
        (exists (lambda (c) (char=? c #\:)) (string->list device)))))

;; A mounted drive's top folder is most often the system administrator's,
;; and each user has a folder of their own name in it.
(define (%find-own-folder d user)
  (let ([mount (if (string=? (%drive-mount d) "/") "" (%drive-mount d))])
    (find (lambda (folder) (and (file-directory? folder) (%writable? folder)))
      (cons (%drive-mount d) (if user (list (string-append mount "/" user)) '())))))

(define %c-getuid (foreign-procedure "getuid" () unsigned-32))

;; A device mounted twice is one drive.
(define (others)
  (let* ([home (of (getenv "HOME"))] [own (and home (%drive-device home))]
         [found (filter (lambda (d) (and (%holds-files? d) (not (equal? (%drive-device d) own)))) (%df))])
    (mail/on-thread:call
      (lambda ()
        (define user (host-user-name (%c-getuid)))
        (fold-left
          (lambda (kept d)
            (cond
              [(exists (lambda (k) (string=? (%drive-device k) (%drive-device d))) kept) kept]
              [(%find-own-folder d user)
               => (lambda (folder) (append kept (list (%make-drive (%drive-device d) (%drive-mount d) (%drive-free d) folder))))]
              [else kept]))
          '() found)))))

(define (room path)
  (unless (string? path) (assertion-violation 'mail/drives:room "not a path" path))
  (mail/on-thread:call (lambda () (file-system-space-available (host-file-system-space (%existing path))))))
