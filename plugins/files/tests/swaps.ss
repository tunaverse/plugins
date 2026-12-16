(import (tuna) (test) (test-runner) (files) (files disk) (files paths) (files-test)
        (rename (only (chezscheme) fork-thread thread-join) (fork-thread chez:fork-thread) (thread-join chez:thread-join)))

(define c-mkfifo (begin (load-shared-object #f) (foreign-procedure "mkfifo" (string int) int)))

(define (fifo! path) (assert (= 0 (c-mkfifo (files-test:expand path) #o600))))

;; Each source in turn is hard-linked and renamed over the name, and no
;; two in a row are one file, since a rename between two links to one
;; file does nothing.
(define (swapping name sources)
  (assert (= 0 (files-test:link! (vector-ref sources 0) name)))
  (let* ([stop (box #f)]
         [staging (string-append name ".staging")]
         [thread (chez:fork-thread
                   (lambda ()
                     (let loop ([i 1])
                       (unless (unbox stop)
                         (assert (= 0 (files-test:link! (vector-ref sources (mod i (vector-length sources))) staging)))
                         (rename-file (files-test:expand staging) (files-test:expand name))
                         (loop (+ i 1))))))])
    (lambda ()
      (set-box! stop #t)
      (chez:thread-join thread))))

;; A blocked open would hold the main thread, where the wait runs, so the
;; calls run on a thread of their own.
(define (counted-off-main thunk)
  (let ([counts (box #f)])
    (chez:fork-thread (lambda () (set-box! counts (guard (c [#t (list 'raised c)]) (thunk)))))
    (test-runner:wait-until (lambda () (unbox counts)))
    (unbox counts)))

;; The work runs on a job, so a wait on the pipe holds the job and not the
;; main thread, where the wait here gives up.
(define (finished-within-bound thunk)
  (let ([result (box #f)])
    (spawn-task
      (lambda (restore)
        (set-box! result
          (guard (c [(i/o-filename-error? c) (list 'raised (condition-who c) (condition-message c))]) (list 'returned (thunk))))))
    (test-runner:wait-until (lambda () (unbox result)))
    (unbox result)))

(define (message-is? text) (lambda (c) (and (message-condition? c) (string=? text (condition-message c)))))

(files-test:folder! "~/swap")
(files-test:write-text! "~/swap/plain" "plain\n")
(fifo! "~/swap/fifo")

(test "a path swapped between a regular file and a pipe while it is read or looked at gives the file's bytes, or not a regular file, never a wait"
  (let* ([stop (swapping "~/swap/read" (vector "~/swap/plain" "~/swap/fifo"))]
         [path (files-test:expand "~/swap/read")]
         [counts
          (counted-off-main
            (lambda ()
              (let loop ([i 0] [opened 0] [refused 0] [wrong 0])
                (if (= i 4000)
                    (list (> opened 0) (> refused 0) wrong)
                    (guard (c [((message-is? "~a is not a regular file") c) (loop (+ i 1) opened (+ refused 1) wrong)])
                      (let ([right? (if (even? i)
                                        (= 6 (contents-length (read-file path)))
                                        (member (look-at-file path) '((6 . #f) #f)))])
                        (loop (+ i 1) (+ opened 1) refused (if right? wrong (+ wrong 1)))))))))])
    (stop)
    (check-equal? '(#t #t 0) counts)))

(files-test:write-text! "~/swap/a" "a")
(files-test:set-mode! "~/swap/a" #o600)
(files-test:write-text! "~/swap/b" "b")
(files-test:set-mode! "~/swap/b" #o640)

(test "a file put in place of the one copy-path examined is refused, so no copy has one file's bytes and the other's mode"
  (let* ([stop (swapping "~/swap/from" (vector "~/swap/a" "~/swap/b"))]
         [from (files-test:expand "~/swap/from")]
         [to (files-test:expand "~/swap/to")]
         [counts
          (counted-off-main
            (lambda ()
              (let loop ([i 0] [copied 0] [refused 0] [wrong 0])
                (if (= i 4000)
                    (list (> copied 0) (> refused 0) wrong)
                    (guard (c [((message-is? "replaced while being copied") c) (loop (+ i 1) copied (+ refused 1) wrong)])
                      (copy-path from to #t)
                      (let ([right? (member (cons (files-test:read-text "~/swap/to") (files-test:mode "~/swap/to"))
                                            '(("a" . #o600) ("b" . #o640)))])
                        (loop (+ i 1) (+ copied 1) refused (if right? wrong (+ wrong 1)))))))))])
    (stop)
    (check-equal? '(#t #t 0) counts)))

(test "files:copy-file of a pipe says it cannot copy a special file, at once, and copies a regular file as before"
  (check-equal? '(raised files:copy-file "cannot copy a special file")
    (finished-within-bound (lambda () (files:copy-file "~/swap/fifo" "~/swap/fifo-copy"))))
  (check-equal? #f (files-test:exists? "~/swap/fifo-copy"))
  (files:copy-file "~/swap/a" "~/swap/a-copy")
  (check-equal? '("a" #o600) (list (files-test:read-text "~/swap/a-copy") (files-test:mode "~/swap/a-copy"))))

(test "files:write-new! takes the next number over a pipe of the name, at once, and never writes into it"
  (fifo! "~/swap/report.pdf")
  (check-equal? (list 'returned (string-append (true-path "~/swap") "/report (2).pdf"))
    (finished-within-bound (lambda () (files:write-new! "~/swap" "report.pdf" #vu8(1 2 3)))))
  (check-equal? #vu8(1 2 3) (files-test:read-bytes "~/swap/report (2).pdf")))
