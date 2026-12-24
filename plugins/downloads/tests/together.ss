#!tuna
(import (tuna) (test) (test-runner) (downloads-test))

(downloads-test:serve!)
(downloads-test:make-tool-archive!)

(test "two Tunas fetching one artifact at once download it once, under the version's fill lock, and both get its file"
  (let* ([homes (map (lambda (name) (string-append (getenv "HOME") "/children/" name)) '("one" "two"))]
         [children (map (lambda (child)
                          (spawn-task (lambda (restore) (call-with-values (lambda () (test-runner:run-file "together/fetcher.ss" child)) list))))
                        homes)])
    (test-runner:wait-until
      (lambda ()
        (and (fx= 1 (downloads-test:requests "gated" (downloads-test:tool-archive)))
             (for-all (lambda (child) (file-exists? (string-append child "/downloading"))) homes))))
    (downloads-test:open-gates!)
    (check-equal? '((0 "") (0 "")) (map test-runner:join children))
    (check-equal? 1 (downloads-test:requests "gated" (downloads-test:tool-archive)))
    (for-each
      (lambda (child)
        (check-equal? (string-append (downloads-test:version-folder 'test:tool "1") "/bin/tool")
          (call-with-input-file (string-append child "/result") read)))
      homes)))
