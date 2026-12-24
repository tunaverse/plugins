#!tuna
(import (tuna) (test) (test-runner) (options) (downloads) (downloads-test))

(downloads-test:serve!)
(downloads-test:make-tool-archive!)

(define part (string-append (downloads-test:version-folder 'test:tool "1") ".part"))

(test "a quit while a download runs ends it at once, and keeps the partial download, which the next fetch resumes"
  (let ([started (real-time)])
    (let-values ([(status errors) (test-runner:run-file "quitting/fetcher.ss" (string-append (getenv "HOME") "/children/quitting"))])
      (check-equal? '(0 "") (list status errors)))
    (check (< (- (real-time) started) 30000)))
  (check-equal? (fxquotient (downloads-test:size (downloads-test:tool-archive)) 2) (downloads-test:size part))
  (check-equal? #f (file-exists? (downloads-test:version-folder 'test:tool "1")))
  (downloads-test:define-tool! "1")
  (options:set! downloads:when-missing (downloads:missing always))
  (check-equal? (string-append (downloads-test:version-folder 'test:tool "1") "/bin/tool") (downloads-test:fetch 'test:tool))
  (check-equal? #f (file-exists? part)))
