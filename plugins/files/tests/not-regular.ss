(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (options) (ask) (commands) (keys) (buffers)
        (layout) (echo-area) (files) (files-test))

(define c-mkfifo (begin (load-shared-object #f) (foreign-procedure "mkfifo" (string int) int)))
(define c-socket (foreign-procedure "socket" (int int int) int))
(define c-bind (foreign-procedure "bind" (int u8* int) int))
(define c-open (foreign-procedure "open" (string int) int))
(define c-read (foreign-procedure "read" (int u8* size_t) ssize_t))
(define c-write (foreign-procedure "write" (int u8* size_t) ssize_t))
(define c-close (foreign-procedure "close" (int) int))

(define macos? (memq (machine-type) '(ta6osx tarm64osx)))

(define o-nonblock (if macos? 4 #o4000))

(define (fifo! path) (assert (= 0 (c-mkfifo (files-test:expand path) #o600))))

;; macOS's sockaddr_un starts with its length, then a one-byte family;
;; Linux's with a two-byte family. AF_UNIX and SOCK_STREAM are 1 on both.
(define (socket-address path)
  (let* ([name (string->utf8 path)] [n (bytevector-length name)] [address (make-bytevector (+ n 3) 0)])
    (if macos?
        (begin (bytevector-u8-set! address 0 (+ n 3)) (bytevector-u8-set! address 1 1))
        (bytevector-u16-native-set! address 0 1))
    (bytevector-copy! name 0 address 2 n)
    address))

(define (socket! path)
  (let ([fd (c-socket 1 1 0)] [address (socket-address (files-test:expand path))])
    (assert (= 0 (c-bind fd address (bytevector-length address))))
    fd))

(fifo! "~/fifo")
(define socket (socket! "~/socket"))
(files-test:folder! "~/folder")
(files-test:write-text! "~/plain.txt" "plain\n")
(for-each files-test:symlink! '("~/fifo" "/dev/zero" "/dev/null" "~/socket" "~/folder" "~/plain.txt")
                              '("~/to-fifo" "~/to-zero" "~/to-null" "~/to-socket" "~/to-folder" "~/to-plain"))

(commands:define-command (visit-asked [path (ask:file-name "Find file: ")])
  "Visits the file asked for."
  (files:visit path))

(commands:define-command (visit-asked-literally [path (ask:file-name "Find file literally: ")])
  "Visits the file asked for literally."
  (files:visit-literally path))

(keys:bind! keys:global "C-c v" visit-asked)
(keys:bind! keys:global "C-c l" visit-asked-literally)

(define (echoed keys path)
  (options:set! ask:file-name-reader (files-test:answer path))
  (echo-area:message! "")
  (let ([reports (eval-test/caught-reports:during
                   (lambda ()
                     (test-user:press! keys)
                     (test-runner:wait-until echo-area:current-message)))])
    (list (echo-area:current-message) (length reports))))

(define (refused-visit keys path)
  (let* ([before (length (buffers:all))] [echo (echoed keys path)])
    (append echo (list (= before (length (buffers:all))) (files:buffer-visiting path)))))

(define (refusal shown) (list (string-append shown " is not a regular file") 1 #t #f))

(test "C-x C-f of a pipe with no writer, /dev/zero, /dev/null or a socket says it is not a regular file, at once, and leaves no buffer"
  (for-each
    (lambda (path shown)
      (check-equal? (refusal shown) (refused-visit "C-c v" path)))
    '("~/fifo" "/dev/zero" "/dev/null" "~/socket")
    '("~/fifo" "/dev/zero" "/dev/null" "~/socket")))

(test "a symbolic link to a pipe, a device or a socket is refused, naming the file it leads to"
  (for-each
    (lambda (path shown)
      (check-equal? (refusal shown) (refused-visit "C-c v" path)))
    '("~/to-fifo" "~/to-zero" "~/to-null" "~/to-socket")
    '("~/fifo" "/dev/zero" "/dev/null" "~/socket")))

(test "files:visit-literally refuses them too"
  (for-each
    (lambda (path shown)
      (check-equal? (refusal shown) (refused-visit "C-c l" path)))
    '("~/fifo" "~/to-zero" "/dev/null" "~/socket")
    '("~/fifo" "/dev/zero" "/dev/null" "~/socket")))

(test "files:visit-temporarily refuses them, raising an &i/o-filename condition with the whole path"
  (for-each
    (lambda (path file)
      (check-equal? (list 'files:read-document (files-test:expand file))
        (guard (c [(i/o-filename-error? c) (list (condition-who c) (i/o-error-filename c))])
          (files:visit-temporarily path))))
    '("~/fifo" "~/to-socket")
    '("~/fifo" "~/socket")))

(test "a refused pipe keeps the bytes waiting in it: the visit never opened it"
  (let* ([fifo (files-test:expand "~/fifo")]
         [reader (c-open fifo o-nonblock)]
         [writer (c-open fifo (fxior 1 o-nonblock))]
         [bytes (make-bytevector 16 0)])
    (check-equal? 4 (c-write writer (string->utf8 "kept") 4))
    (check-equal? (refusal "~/fifo") (refused-visit "C-c v" "~/to-fifo"))
    (check-equal? "kept" (utf8->string (bytevector-truncate! bytes (c-read reader bytes 16))))
    (c-close writer)
    (c-close reader)))

(test "a folder and a regular file, directly or through a link, visit as before"
  (check-equal? (list (string-append (files:abbreviated-path (files-test:expand "~/folder")) " is a folder") 1)
    (echoed "C-c v" "~/to-folder"))
  (let ([b (files:visit "~/to-plain")])
    (check-equal? (list "plain.txt" "plain\n" (files-test:expand "~/plain.txt"))
      (list (buffers:name b) (files-test:text b) (files:path b)))
    (buffers:kill! b)))

(define swapped #f)

(test "C-x x g of a buffer whose file became a pipe says it is not a regular file and keeps the buffer's text"
  (files-test:write-text! "~/swapped.txt" "before\n")
  (set! swapped (files:visit "~/swapped.txt"))
  (delete-file (files-test:expand "~/swapped.txt"))
  (fifo! "~/swapped.txt")
  (layout:switch-to-buffer swapped)
  (check-equal? '("~/swapped.txt is not a regular file" 1) (echoed "C-x x g" "~/swapped.txt"))
  (check-equal? '("before\n" #f) (list (files-test:text swapped) (buffers:modified? swapped))))

(test "a buffer whose file became a pipe counts as unchanged, and a visit of it returns the buffer as it is"
  (let-values ([(reloaded left) (files:revert-changed-buffers (lambda (b) #t))])
    (check-equal? '(() ()) (list reloaded left)))
  (check-equal? (list swapped "before\n") (let ([b (files:visit "~/swapped.txt")]) (list b (files-test:text b)))))

(c-close socket)
