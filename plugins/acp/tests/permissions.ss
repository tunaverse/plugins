#!tuna
(import (tuna) (test) (test-runner) (hooks) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define activities '())

(hooks:add! acp/client:activity-changed (lambda (s old new) (set! activities (cons new activities))))

(define asked '())

(define (allow-edits s p)
  (set! asked (cons (acp/client:tool-call-title (acp/client:permission-tool-call p)) asked))
  (and (eq? (acp/client:tool-call-kind (acp/client:permission-tool-call p)) (acp/client:tool-kind edit))
       (acp-test:option-of p (acp/client:permission-kind allow-always))))

(define (pass s p) #f)

(define s (acp-test:started (getenv "HOME")))

(test "an entry of acp/client:permission-responders that returns an option answers the permission: no question waits, and the session never shows waiting"
  (hooks:add! acp/client:permission-responders pass)
  (hooks:add! acp/client:permission-responders allow-edits)
  (set! activities '())
  (acp-test:turn! s "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\") (say \"m1\" \"Edited\")")
  (check-equal? '("Edit notes.txt") asked)
  (check-equal? '("t1 allow-always") (acp-test/fake:answers (acp-test:agent-pid s)))
  (check-equal? '(working idle) (reverse activities))
  (check-equal? '() (acp/client:session-questions s))
  (check-equal? '(tool "t1" done) (assoc 'tool (acp-test:transcript s)))
  (hooks:remove! acp/client:permission-responders allow-edits))

(test "with no answer from a responder the permission waits, with the tool call, its diff and options; acp/client:answer-permission! answers it once"
  (acp/client:send! s "(tool \"t2\" \"Edit notes.txt\" \"edit\") (ask \"t2\") (say \"m2\" \"Rejected\")")
  (let ([p (acp-test:permission s "t2")])
    (check-equal? 'waiting (acp/client:session-activity s))
    (check (acp/client:permission? p))
    (check (string? (acp/client:question-id p)))
    (check-equal? '(("Yes" allow-once) ("Always" allow-always) ("No" reject-once))
      (map (lambda (o) (list (acp/client:permission-option-name o) (acp/client:permission-option-kind o))) (acp/client:permission-options p)))
    (let ([call (acp/client:permission-tool-call p)])
      (check-equal? '("Edit notes.txt" edit) (list (acp/client:tool-call-title call) (acp/client:tool-call-kind call)))
      (check-equal? '(("/tmp/notes.txt" "apple" "pear"))
        (map (lambda (d) (list (acp/client:diff-path d) (acp/client:diff-old-text d) (acp/client:diff-new-text d)))
             (filter acp/client:diff? (acp/client:tool-call-content call)))))
    (acp/client:answer-permission! s p (acp-test:option-of p (acp/client:permission-kind reject-once)))
    (acp/client:answer-permission! s p (acp-test:option-of p (acp/client:permission-kind allow-once)))
    (acp-test:idle s)
    (check-equal? '("t1 allow-always" "t2 reject") (acp-test/fake:answers (acp-test:agent-pid s)))
    (check-equal? '() (acp/client:session-questions s))
    (check-equal? '("t2" failed) (assoc "t2" (map cdr (filter (lambda (d) (eq? (car d) 'tool)) (acp-test:transcript s)))))))

(test "a permission answered #f is answered cancelled"
  (acp/client:send! s "(tool \"t3\" \"Edit notes.txt\" \"edit\") (ask \"t3\")")
  (let ([p (acp-test:permission s "t3")])
    (acp/client:answer-permission! s p #f)
    (acp-test:idle s)
    (check-equal? "t3 cancelled" (car (reverse (acp-test/fake:answers (acp-test:agent-pid s)))))))

(test "two permissions for one tool call are two, each with an id of its own"
  (acp/client:send! s "(ask-to-run \"t5\" \"echo ok\" () ()) (ask-to-run \"t5\" \"rm -r build\" () ())")
  (let ([first (acp-test:permission s "t5")])
    (acp/client:answer-permission! s first #f)
    (test-runner:wait-until
      (lambda () (exists (lambda (p) (not (eq? p first))) (acp/client:session-questions s))))
    (let ([second (acp-test:permission s "t5")])
      (check-equal? '("echo ok" "rm -r build")
        (map (lambda (p) (acp/client:tool-call-title (acp/client:permission-tool-call p))) (list first second)))
      (check (not (equal? (acp/client:question-id first) (acp/client:question-id second))))
      (acp/client:answer-permission! s second #f)
      (acp-test:idle s))))

(define (described part)
  (cond
    [(string? part) part]
    [(acp/client:diff? part) (list 'diff (acp/client:diff-path part))]
    [(acp/client:image? part) (list (acp/client:image-type part) (acp/client:image-data part))]
    [else (list (acp/client:omission-kind part) (acp/client:omission-name part))]))

(define (content-of . parts)
  (acp/client:send! s (format "(tool \"t4\" \"deploy\" \"execute\") (ask-to-run \"t4\" \"deploy\" ~s ())" parts))
  (let* ([p (acp-test:permission s "t4")] [content (map described (acp/client:tool-call-content (acp/client:permission-tool-call p)))])
    (acp/client:answer-permission! s p #f)
    (acp-test:idle s)
    content))

(define (block . fields) (list '("type" . "content") (cons "content" fields)))

(test "what a tool call holds beside texts and diffs leaves its kind and its name, in its place"
  (check-equal? '("a" ("image/png" "aGk=") (image "file:///a.png") (audio #f) (link "file:///a.pdf") (file "file:///a.md") "b"
                  (terminal "term-1") (session "session-9") (other "video") (other "_hologram"))
    (content-of "a" (block '("type" . "image") '("mimeType" . "image/png") '("data" . "aGk=")) (block '("type" . "image") '("uri" . "file:///a.png"))
      (block '("type" . "audio")) (block '("type" . "resource_link") '("name" . "A") '("uri" . "file:///a.pdf"))
      (block '("type" . "resource") '("resource" . (("uri" . "file:///a.md") ("text" . "A")))) "b"
      '(("type" . "terminal") ("terminalId" . "term-1")) '(("type" . "session") ("sessionId" . "session-9"))
      (block '("type" . "video")) '(("type" . "_hologram")))))

(test "content that does not follow the protocol is one of kind other, never left out"
  (check-equal? '((other #f) (other "text") (other #f) (other "diff") (other "diff") (diff "/a"))
    (content-of 7 (block '("type" . "text") '("text" . 7)) '(("type" . "content")) '(("type" . "diff") ("path" . "/a"))
      '(("type" . "diff") ("path" . "/a") ("oldText" . 7) ("newText" . "x")) '(("type" . "diff") ("path" . "/a") ("newText" . "x")))))
