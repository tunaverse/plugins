#!tuna
(plugin (files-test trash))
(import (files) (jobs)
        (only (files disk) true-folders-path failure? failure-message failure-irritants failure-base-condition))

(define %folder (string-append (getenv "HOME") "/.local/share/Trash/files"))

(define (path name) (string-append %folder "/" name))

(define (names)
  (if (file-exists? %folder) (list-sort string<? (directory-list %folder)) '()))

(define (holds? name) (file-exists? (path name) #f))

(jobs:define-worker (%trasher path emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (move-to-home-trash path) #t)))

(define (%trash-in-home next path)
  (let ([result (jobs:call %trasher (true-folders-path path))])
    (when (failure? result)
      (raise (condition (failure-base-condition result values) (make-who-condition 'files:move-to-trash)
                        (make-message-condition
                          (apply format (failure-message result) (map files:abbreviated-path (failure-irritants result)))))))))

;; A Mac's Trash is the user's, whatever HOME says, so there a test's
;; files go where another system puts them, in the test's own home. files'
;; own tests cover the Mac's Trash.
(when (memq (machine-type) '(ta6osx tarm64osx))
  (advice-add! files:move-to-trash %trash-in-home))
