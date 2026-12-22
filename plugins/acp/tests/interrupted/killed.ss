(import (tuna) (test-runner) (processes) (saved) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define idle (acp-test:started (getenv "HOME")))

(define busy (acp-test:started (getenv "HOME")))

(define file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(acp) '%interrupted-sessions)))

(acp-test:turn! idle "(say \"m1\" \"Done\")")
(acp:send! busy "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\")")
(acp-test:permission busy "t1")
(test-runner:wait-until
  (lambda ()
    (and (file-exists? file) (equal? (list (cons 'fake (acp:session-id busy))) (call-with-input-file file read)))))
(processes:run "kill" (list "-KILL" (number->string (get-process-id))))
