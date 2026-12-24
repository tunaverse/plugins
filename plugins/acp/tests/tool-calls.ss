#!tuna
(import (tuna) (test) (test-runner) (hooks) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define ended '())

(hooks:add! acp/client:tool-call-ended
  (lambda (s call) (set! ended (cons (list (acp/client:tool-call-id call) (acp/client:tool-call-status call)) ended))))

(define s (acp-test:started (getenv "HOME")))

(test "acp/client:tool-call-ended runs once for each call the session saw pending or running that becomes done or failed"
  (acp-test:turn! s
    "(tool \"t1\" \"Read notes.txt\" \"read\") (running \"t1\") (done \"t1\") (tool \"t2\" \"Run ls\" \"execute\") (failed \"t2\") (done \"t1\") (say \"m1\" \"Done\")")
  (check-equal? '(("t1" done) ("t2" failed)) (reverse ended))
  (check-equal? '((user "(tool \"t1\" \"Read notes.txt\" \"read\") (running \"t1\") (done \"t1\") (tool \"t2\" \"Run ls\" \"execute\") (failed \"t2\") (done \"t1\") (say \"m1\" \"Done\")")
                  (tool "t1" done) (tool "t2" failed) (reply "Done"))
    (acp-test:transcript s))
  (let ([call (find acp/client:tool-call? (acp/client:session-transcript s))])
    (check-equal? '("Read notes.txt" read done) (list (acp/client:tool-call-title call) (acp/client:tool-call-kind call) (acp/client:tool-call-status call)))
    (check (equal? "t1" (acp/client:item-key call)))))

(test "a loaded session's replay runs acp/client:tool-call-ended for none of its calls"
  (let ([id (acp/client:session-id s)])
    (acp/client:close! s)
    (set! ended '())
    (let ([loaded (acp/client:start 'fake (getenv "HOME") id)])
      (acp-test:idle loaded)
      (check-equal? '((tool "t1" done) (tool "t2" failed) (reply "Done")) (cdr (acp-test:transcript loaded)))
      (check-equal? '() ended))))
