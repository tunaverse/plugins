#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (options) (views) (buffers) (chat) (chat conversation) (chat drawing)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled))

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(chat/conversation:show! e)

(define b (chat/conversation:buffer e))

(define (call! . spec)
  (chat-test/fake-talks:add! e 'tool spec))

(define long-command
  "set -e; cd /srv/app && nomad job status -json api | jq -r '.[] | select(.Status==\"running\") | .ID' | xargs -I{} aws s3 cp s3://some-very-long-bucket-name/{}.json /tmp/")

(chat-test/fake-talks:add! e 'user "Why?")

(call! (cons 'subject long-command) '(details "1.2 s"))

(call! '(subject . "/srv/app/plugins/chat/src/chat/a-very-long-file-name-that-goes-on-and-on.sls") (cons 'call-kind (chat/drawing:call-kind read)) '(details "12 ms"))

(call! (cons 'subject long-command) '(state . failed) '(details "2.3 s" "failed"))

(call! (cons 'subject long-command) '(state . running) '(details "running") '(output . "halfway"))

(call! '(name . "mcp__codebase-memory-mcp__search_graph_and_trace_path") '(subject . "query") '(state . failed) '(details "2.3 s" "failed"))

(define (open-page width)
  (let ([page (test-browser:open (page-options [width width] [height 800]))])
    (test-browser:wait-for-applied page)
    page))

(define (boxes page selector)
  (test-browser:call (lambda () (map element-box (page-query page selector)))))

(define (right box) (+ (rectangle-x box) (rectangle-width box)))

;; How many of the subjects are cut, which only the page knows.
(define (cut page)
  (views-test/settled:evaluate page "[...document.querySelectorAll('.chat-subject')].filter(e => e.scrollWidth > e.clientWidth).length"))

(define (check-rows page)
  (let ([chat-right (right (car (boxes page ".chat")))] [headers (boxes page ".chat-fold-header")] [words (boxes page ".chat-header .chat-detail")])
    (check (pair? headers))
    ;; One row each, however long the words.
    (check (for-all (lambda (h) (= (rectangle-height h) (rectangle-height (car headers)))) headers))
    (check (< (rectangle-height (car headers)) 32))
    (check (for-all (lambda (x) (<= (right x) (+ chat-right 1))) (append headers words)))
    (check (for-all (lambda (x) (> (rectangle-width x) 0)) words))))

(define narrow (open-page 320))

(define phone (open-page 390))

(define wide (open-page 1000))

(test "a folded call is one row at 320, 390 and 1000 px: its subject cut, its time and state never, and nothing past the chat's edge"
  (for-each check-rows (list narrow phone wide))
  ;; The failed and the running call's commands; the two done calls are a
  ;; group, whose words are not cut.
  (check-equal? 3 (cut phone))
  (check-equal? 3 (cut narrow)))

(test "a short tool's name keeps every letter beside a command that is cut, not a part of a pixel short"
  (for-each
    (lambda (page)
      (check-equal? #t
        (views-test/settled:evaluate page
          "[...document.querySelectorAll('.chat-name')].filter((e) => e.textContent === 'bash').every((e) => { const r = document.createRange(); r.selectNodeContents(e); return r.getBoundingClientRect().width <= e.getBoundingClientRect().width; })")))
    (list narrow phone wide)))

(test "with wrapping off a header stays one row within the view"
  (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
  (chat/conversation:changed! e)
  (test-browser:wait-for-applied phone)
  (check-rows phone)
  (buffers:with-buffer b (options:set-local! views:wrap-lines #t))
  (chat/conversation:changed! e)
  (test-browser:wait-for-applied phone))

(define (group) (car (test-browser:call (lambda () (page-query phone ".chat-group .chat-header")))))

(define (calls) (length (boxes phone ".chat-tool-call")))

(test "a click on a group's header opens it and another folds it; a drag over it selects and folds nothing"
  (check-equal? 3 (calls))
  (test-browser:click! phone (group))
  (test-browser:wait-for-applied phone)
  (check-equal? 5 (calls))
  (check-equal? 5 (cut phone))
  (check-rows phone)
  (test-browser:click! phone (group))
  (test-browser:wait-for-applied phone)
  (check-equal? 3 (calls))
  (let ([box (car (boxes phone ".chat-group .chat-header .chat-subject"))])
    (test-browser:drag! phone (group) (make-point (+ (rectangle-x box) 2) (+ (rectangle-y box) (/ (rectangle-height box) 2))))
    (test-browser:wait-for-applied phone)
    (check-equal? 3 (calls))
    (check (views:mark (chat-test:view)))))

(test "a path is cut before its last name, which a phone shows for a project path"
  (call! '(name . "read") (cons 'subject (chat/drawing:path-subject "plugins/chat/src/chat/conversation.sls"))
    (cons 'call-kind (chat/drawing:call-kind read)) '(state . failed) '(details "12 ms" "failed"))
  (test-browser:wait-for-applied phone)
  (check-equal? '("conversation.sls")
    (test-browser:call (lambda () (map element-text (page-query phone ".chat-subject-end")))))
  (check-equal? 0 (views-test/settled:evaluate phone "[...document.querySelectorAll('.chat-subject-end')].filter(e => e.scrollWidth > e.clientWidth).length"))
  (check-rows phone))

(test "a short tool's name is whole beside a file's name longer than the row"
  (call! '(name . "write") (cons 'subject (chat/drawing:path-subject "plugins/chat/tests/a-very-long-file-name-that-goes-on-and-on-past-any-phone.ss"))
    (cons 'call-kind (chat/drawing:call-kind edit)) '(state . failed) '(details "12 ms" "failed"))
  (for-each
    (lambda (page)
      (test-browser:wait-for-applied page)
      (check-equal? #t
        (views-test/settled:evaluate page
          "[...document.querySelectorAll('.chat-name')].filter((e) => e.textContent === 'write').every((e) => { const r = document.createRange(); r.selectNodeContents(e); return r.getBoundingClientRect().width <= e.getBoundingClientRect().width; })")))
    (list narrow phone)))
