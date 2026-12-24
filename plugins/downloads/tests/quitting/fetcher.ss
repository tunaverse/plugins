#!tuna
(import (tuna) (test-runner) (options) (downloads) (downloads-test))

(downloads-test:launched!)
(downloads-test:define-tool! "1" "stalled")
(options:set! downloads:when-missing (downloads:missing always))

(spawn-task (lambda (restore) (downloads:fetch! 'test:tool)))

(define part (string-append (downloads-test:version-folder 'test:tool "1") ".part"))

;; Ending the file here, with the transfer stalled, makes the quit come
;; mid-download.
(test-runner:wait-until
  (lambda () (and (file-exists? part) (fx= (downloads-test:size part) (fxquotient (downloads-test:size (downloads-test:tool-archive)) 2)))))
