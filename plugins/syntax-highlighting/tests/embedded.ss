#!tuna
(import (tuna) (test) (test-runner) (buffers) (document) (modes) (options) (tables) (syntax-highlighting)
        (syntax-highlighting-test) (syntax-highlighting-test marks) (syntax-highlighting-test embedding))

(define faces syntax-highlighting-test/marks:faces)
(define faces-become syntax-highlighting-test/marks:faces-become)
(define job-events syntax-highlighting-test:job-events)
(define hosted syntax-highlighting-test/embedding:hosted)
(define sent syntax-highlighting-test/embedding:sent)

(define (settled b)
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch)
  b)

(define (gates name) (string-append (getenv "HOME") "/gates/" name))

(mkdir (string-append (getenv "HOME") "/gates"))

(define (open-gate! b n)
  (call-with-output-file (string-append (gates (buffers:name b)) "/gate-" (number->string n)) (lambda (p) (void))))

(define (started! b n)
  (test-runner:wait-until (lambda () (file-exists? (string-append (gates (buffers:name b)) "/started-" (number->string n))))))

(job-events)

(test "a range in another language shows that language's faces in place of the host's"
  (job-events)
  (let ([b (hosted "plain" "a <<marks #x y>> b")])
    (faces-become b '(("<<marks " string) ("#x" comment) (">>" string)))
    (check-equal? '((start %marks)) (job-events))))

(test "the host's base face lies under the language's faces and alone where it gives none"
  (job-events)
  (let ([b (hosted "based" "a <<marks #x y>> b")])
    (buffers:with-buffer b (options:set-local! syntax-highlighting-test/embedding:base 'shadow))
    (faces-become b '(("<<marks " string) ("#x" (comment shadow)) (" y" shadow) (">>" string)))))

(test "text the host excludes from a range keeps the host's faces, and the language reads the rest as one text"
  (job-events)
  (let ([b (hosted "excluded" "<<marks\n| #a b\n| #c\n>>")])
    (faces-become b '(("<<marks\n| " string) ("#a" comment) ("| " string) ("#c" comment) (">>" string)))))

(test "a range names its language by an alias in any case, and its highlighter's input follows each range's data"
  (job-events)
  (let ([b (hosted "aliased" "<<EC abc>>")])
    (faces-become b '(("<<EC " string) ("abc" number) (">>" string)))
    (check (exists (lambda (d) (and (string=? (car d) "abc") (not (eqv? (caddr d) (get-thread-id)))))
                   (syntax-highlighting-test/embedding:echoed)))))

(test "a name that is no language, or a highlighter whose input is #f, leaves the host's faces; update! tries again"
  (job-events)
  (let ([b (settled (hosted "absent" "<<nosuch #x>> <<absent #y>>"))])
    (faces-become b '(("<<nosuch #x>>" string) ("<<absent #y>>" string)))
    (settled b)
    (check-equal? '() (job-events))
    (options:set! syntax-highlighting-test/embedding:absent-available? #t)
    (syntax-highlighting:update! b)
    (faces-become b '(("<<nosuch #x>>" string) ("<<absent " string) ("#y" comment) (">>" string)))
    (check-equal? '((start %marks)) (job-events))
    (options:set! syntax-highlighting-test/embedding:absent-available? #f)
    (syntax-highlighting:update! b)
    (faces-become b '(("<<nosuch #x>>" string) ("<<absent #y>>" string)))
    (check-equal? '((stop %marks)) (job-events))))

(test "ranges of one language share one job, which stops when the last goes"
  (job-events)
  (let ([b (hosted "shared" "<<marks #a>> <<marks #b>>")])
    (faces-become b '(("<<marks " string) ("#a" comment) (">>" string) ("<<marks " string) ("#b" comment) (">>" string)))
    (check-equal? '((start %marks)) (job-events))
    (buffers:replace! b 13 26 "")
    (faces-become b '(("<<marks " string) ("#a" comment) (">>" string)))
    (check-equal? '() (job-events))
    (buffers:replace! b 1 14 "<<nosuch #a>>")
    (faces-become b '(("<<nosuch #a>>" string)))
    (check-equal? '((stop %marks)) (job-events))))

(test "an edit outside every range sends its language's job nothing; one inside a range is that range's alone"
  (job-events)
  (let ([b (hosted "edits" "<<echo aaa>> <<echo bbb>>")])
    (faces-become b '(("<<echo " string) ("aaa" number) (">>" string) ("<<echo " string) ("bbb" number) (">>" string)))
    (settled b)
    (sent)
    (buffers:insert! b 1 "z ")
    (check-equal? '() (sent))
    (faces-become b '(("<<echo " string) ("aaa" number) (">>" string) ("<<echo " string) ("bbb" number) (">>" string)))
    (buffers:insert! b 11 "a")
    (let ([edits (sent)])
      (check-equal? '(edit) (map car edits)))
    (faces-become b '(("<<echo " string) ("aaaa" number) (">>" string) ("<<echo " string) ("bbb" number) (">>" string)))))

(test "a language's highlighter that raises is reported, its ranges keep the host's faces, and update! tries again"
  (job-events)
  (let* ([b #f]
         [reported (test-runner:reports-during (lambda () (set! b (hosted "raised" "<<raiser #a!>>"))) 1)])
    (check-equal? '("the highlighter raised") (map condition-message reported))
    (faces-become b '(("<<raiser #a!>>" string)))
    (buffers:replace! b 12 13 "")
    (settled b)
    (check-equal? '(("<<raiser #a>>" string)) (faces b))
    (syntax-highlighting:update! b)
    (faces-become b '(("<<raiser " string) ("#a" comment) (">>" string)))))

(test "a language whose highlighter is loaded after the buffer opened is coloured once it loads"
  (job-events)
  (let ([b (settled (hosted "late" "<<late #x>>"))])
    (faces-become b '(("<<late #x>>" string)))
    (load-module! '(syntax-highlighting-test late))
    (faces-become b '(("<<late " string) ("#x" comment) (">>" string)))))

(test "turning a buffer's faces off takes the language's faces too, and turning them on brings them back"
  (job-events)
  (let ([b (hosted "toggled" "<<marks #x>>")])
    (faces-become b '(("<<marks " string) ("#x" comment) (">>" string)))
    (buffers:with-buffer b (options:set-local! syntax-highlighting:mode #f))
    (faces-become b '())
    (buffers:with-buffer b (options:set-local! syntax-highlighting:mode #t))
    (faces-become b '(("<<marks " string) ("#x" comment) (">>" string)))))

(test "killing the host, or changing its mode, stops its ranges' jobs"
  (job-events)
  (let ([b (hosted "killed" "<<marks #x>>")] [c (hosted "remoded" "<<marks #y>>")])
    (faces-become b '(("<<marks " string) ("#x" comment) (">>" string)))
    (faces-become c '(("<<marks " string) ("#y" comment) (">>" string)))
    (job-events)
    (buffers:kill! b)
    (settled c)
    (check-equal? '((stop %marks)) (job-events))
    (modes:set-major-mode modes:fundamental c)
    (settled c)
    (check-equal? '((stop %marks)) (job-events))
    (check-equal? '() (faces c))))

(define (embedded-sent thunk)
  (let* ([count 0]
         [note (lambda (send job message)
                 (when (and (pair? message) (eq? (car message) 'embedded)) (set! count (+ count 1)))
                 (send job message))])
    (advice-add! jobs:send! note)
    (thunk)
    (advice-remove! jobs:send! note)
    count))

(test "an answer read before an edit in its range lands moved through the edit, and the answer after it is laid"
  (job-events)
  (mkdir (gates "late-edit"))
  (let ([b (hosted "late-edit" "<<gatedlang #a #b>>")])
    (started! b 1)
    (buffers:insert! b 13 "xyz ")
    (check-equal? 1 (embedded-sent (lambda () (open-gate! b 1) (started! b 2) (test-runner:wait-for-batch))))
    (faces-become b '(("<<gatedlang xyz " string) ("#a" comment) ("#b" comment) (">>" string)))
    (open-gate! b 2)
    (faces-become b '(("<<gatedlang " string) ("#a" comment) ("#b" comment) (">>" string)))))

(test "an answer read before an edit ahead of its range lands where its range has moved"
  (job-events)
  (mkdir (gates "late-shift"))
  (let ([b (hosted "late-shift" "<<gatedlang #a>>")])
    (started! b 1)
    (buffers:insert! b 1 "moved ")
    (open-gate! b 1)
    (faces-become b '(("<<gatedlang " string) ("#a" comment) (">>" string)))
    (check-equal? "moved <<gatedlang #a>>" (document:text (buffers:document b) 1 23))))

(test "an answer for a range closed since is dropped, and the range opened again is laid alone"
  (job-events)
  (mkdir (gates "late-closed"))
  (let ([b (hosted "late-closed" "<<gatedlang #a>>")])
    (started! b 1)
    (buffers:replace! b 12 14 " x #")
    (check-equal? 1 (embedded-sent
                      (lambda ()
                        (open-gate! b 1)
                        (faces-become b '(("<<gatedlang " string) ("#a" comment) (">>" string))))))
    (check-equal? "<<gatedlang x #a>>" (document:text (buffers:document b) 1 19))))

(test "an answer read before a later edit in its range still lands, moved through that edit, where the later answer covers only its own text"
  (job-events)
  (mkdir (gates "switched"))
  (let ([b (hosted "switched" "<<switched !x #a #b #c>>")])
    (open-gate! b 1)
    (faces-become b '(("<<switched " string) ("#a" string) ("#b" string) ("#c" string) (">>" string)))
    (buffers:replace! b 12 13 "")
    (started! b 2)
    (buffers:insert! b 13 "y")
    (open-gate! b 2)
    (open-gate! b 3)
    (faces-become b '(("<<switched " string) ("#a" comment) ("#b" comment) ("#c" comment) (">>" string)))))

(test "a host's range of the wrong shape is reported once, and the range keeps the host's faces"
  (job-events)
  (let* ([b #f]
         [reported (test-runner:reports-during
                     (lambda ()
                       (set! b (hosted "malformed" "<<marks #x>>"))
                       (buffers:with-buffer b (options:set-local! syntax-highlighting-test/embedding:malformed? #t)))
                     1)])
    (check-equal? '((syntax-highlighting:embedded "not an embedded range's value"))
                  (map (lambda (c) (list (condition-who c) (condition-message c))) reported))
    (faces-become b '(("<<marks #x>>" string)))
    (buffers:insert! b 1 " ")
    (faces-become b '(("<<marks #x>>" string)))
    (check-equal? '() (job-events))))

(test "a language whose highlighter is replaced is coloured by the new one after update!"
  (job-events)
  (let ([b (hosted "swapped" "<<swapped #x y>>")])
    (faces-become b '(("<<swapped " string) ("#x" comment) (">>" string)))
    (check-equal? '((start %marks)) (job-events))
    (tables:set! syntax-highlighting:highlighters syntax-highlighting-test/embedding:swapped
      (tables:ref syntax-highlighting:highlighters syntax-highlighting-test/embedding:echo #f))
    (syntax-highlighting:update! b)
    (faces-become b '(("<<swapped " string) ("#x y" number) (">>" string)))
    (check-equal? '((stop %marks)) (job-events))))

(test "a span of the language that crosses text the host excludes is split around it"
  (job-events)
  (let ([b (hosted "split" "<<ec\n| ab\n| cd\n>>")])
    (faces-become b '(("<<ec\n| " string) ("ab\n" number) ("| " string) ("cd\n" number) (">>" string)))))
