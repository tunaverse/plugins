#!tuna
(import (tuna) (test) (test-runner) (processes) (calendar-test server) (calendar-test account) (calendar-test real))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (calendar-test/server:start!))

(define file (string-append (getenv "HOME") "/account"))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (account! . lines)
  (call-with-port (open-file-output-port file (file-options no-fail perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write)
                    (buffer-mode block) (native-transcoder))
    (lambda (port) (for-each (lambda (l) (put-string port l) (newline port)) lines)))
  (chmod file #o600))

(define (good-account!)
  (account! (calendar-test/server:url server "/") "robin" calendar-test/account:password))

(define (writes)
  (filter (lambda (line) (or (contains? line "PUT ") (contains? line "DELETE "))) (calendar-test/server:requests server)))

(define lines '())

(define (probe!)
  (set! lines '())
  (calendar-test/real:probe! file (lambda (line) (set! lines (cons line lines)))))

(define (refused)
  "Returns why the run was refused, or what it did."
  (guard (c [(not (warning-only? c))
             (apply format (condition-message c) (condition-irritants c))])
    (probe!)
    'ran))

(define (calendars! . test-calendars)
  "A server with a calendar Work holding one event, and TEST-CALENDARS, each a key and its query strings."
  (calendar-test/server:reset! server)
  (calendar-test/server:calendar! server "work" "name=Work")
  (calendar-test/account:put! server "work" "a.ics" "Lunch" "0310")
  (for-each (lambda (c) (apply calendar-test/server:calendar! server c)) test-calendars))

(define (said? part) (exists (lambda (line) (contains? line part)) lines))

(define (untouched!)
  (check-equal? '() (writes))
  (check-equal? '("a.ics") (calendar-test/server:names server "work")))

(test "an account file others can read is not used"
  (calendars! '("t" "name=Tuna%20test"))
  (good-account!)
  (chmod file #o644)
  (check-equal? (format "~a has mode 644, and only mode 600 is read" file) (refused))
  (check-equal? '() (calendar-test/server:requests server)))

(test "a password is not sent over plain HTTP beyond this computer"
  (account! "http://calendar.example/" "robin" "secret")
  (check-equal? "the server must be an address with no user in it, over HTTPS only" (refused)))

(test "without a calendar named Tuna test nothing is written"
  (calendars! '("t" "name=Tuna%20tests"))
  (good-account!)
  (check-equal? "exactly one calendar must be named Tuna test" (refused))
  (untouched!))

(test "with two calendars named Tuna test nothing is written"
  (calendars! '("t" "name=Tuna%20test") '("u" "name=Tuna%20test"))
  (good-account!)
  (check-equal? "exactly one calendar must be named Tuna test" (refused))
  (untouched!))

(test "a read-only Tuna test is not written"
  (calendars! '("t" "name=Tuna%20test" "writable=0"))
  (good-account!)
  (check-equal? "Tuna test is read-only" (refused))
  (untouched!))

(test "a Tuna test that is not empty is left as it is"
  (calendars! '("t" "name=Tuna%20test"))
  (calendar-test/account:put! server "t" "mine.ics" "Mine" "0311")
  (good-account!)
  (check-equal? "Tuna test is not empty" (refused))
  (untouched!)
  (check-equal? '("mine.ics") (calendar-test/server:names server "t")))

(test "with two calendars named Tuna test 2 nothing is written"
  (calendars! '("t" "name=Tuna%20test") '("u" "name=Tuna%20test%202") '("v" "name=Tuna%20test%202"))
  (good-account!)
  (check-equal? "exactly one calendar must be named Tuna test 2" (refused))
  (untouched!))

(test "a read-only Tuna test 2 is not written, nor anything else"
  (calendars! '("t" "name=Tuna%20test") '("u" "name=Tuna%20test%202" "writable=0"))
  (good-account!)
  (check-equal? "Tuna test 2 is read-only" (refused))
  (untouched!))

(test "a Tuna test 2 that is not empty is left as it is, and nothing is written"
  (calendars! '("t" "name=Tuna%20test") '("u" "name=Tuna%20test%202"))
  (calendar-test/account:put! server "u" "mine.ics" "Mine" "0311")
  (good-account!)
  (check-equal? "Tuna test 2 is not empty" (refused))
  (untouched!)
  (check-equal? '("mine.ics") (calendar-test/server:names server "u")))

(test "with Tuna test 2 the run moves an event into it and leaves both empty"
  (calendars! '("t" "name=Tuna%20test") '("u" "name=Tuna%20test%202"))
  (good-account!)
  (check-equal? 'ran (refused))
  (check (for-all (lambda (line) (or (contains? line " /dav/calendars/robin/t/") (contains? line " /dav/calendars/robin/u/")))
           (writes)))
  (check-equal? '() (calendar-test/server:names server "t"))
  (check-equal? '() (calendar-test/server:names server "u"))
  (check-equal? '("a.ics") (calendar-test/server:names server "work"))
  (for-each (lambda (part) (check (said? part)))
    '("PUT the same event in Tuna test 2, while it is in Tuna test: 201" "DELETE from Tuna test: 204"
      "the move leaves it in Tuna test 2" "left in Tuna test 2: 0 events")))

(test "without Tuna test 2 the move is left out and said, and a series with one instance changed and one deleted is tried"
  (calendars! '("t" "name=Tuna%20test"))
  (good-account!)
  (check-equal? 'ran (refused))
  (for-each (lambda (part) (check (said? part)))
    '("move to another calendar: left out, since there is no calendar named Tuna test 2" "PUT, a series: 201"
      "PUT, one instance changed and one deleted: 204" "3 instances (3 expected)" "DELETE the series: 204")))

(test "a run in an empty Tuna test says what the server does, writes there alone and leaves it empty"
  (calendars! '("t" "name=Tuna%20test"))
  (good-account!)
  (check-equal? 'ran (refused))
  (check (for-all (lambda (line) (contains? line " /dav/calendars/robin/t/")) (writes)))
  (check (pair? (writes)))
  (check-equal? '() (calendar-test/server:names server "t"))
  (check-equal? '("a.ics") (calendar-test/server:names server "work"))
  (for-each (lambda (part) (check (said? part)))
    '("PUT If-None-Match, a new event: 201" "PUT If-None-Match over it (412 expected): 412" "PUT If-Match, a change: 204"
      "PUT with a stale If-Match (412 expected): 412" "DELETE with a stale If-Match (412 expected): 412"
      "PUT the same UID under another name (409 expected): 409" "DELETE If-Match, the current version: 204"
      "GET after it: gone" "REPORT sync-collection with a token never given: refused" "left in Tuna test: 0 events"))
  (check (not (said? calendar-test/account:password))))

(test "what another program puts in Tuna test during a run is not deleted, and a server that ignores If-Match on DELETE is named"
  (calendars! '("t" "name=Tuna%20test"))
  (good-account!)
  (calendar-test/server:mode! server "loose-delete" "1")
  (calendar-test/server:mode! server "hold" "REPORT /dav/calendars/robin/t/")
  (let ([other (fork-task (lambda (restore) (calendar-test/server:wait-held! server)
                            (calendar-test/account:put! server "t" "theirs.ics" "Theirs" "0312")
                            (calendar-test/server:release! server)))])
    (check-equal? 'ran (refused))
    (join-task other))
  (check (said? "gone: DELETE ignores If-Match"))
  (check-equal? '("theirs.ics") (calendar-test/server:names server "t"))
  (check (said? "left in Tuna test: 1 events")))
