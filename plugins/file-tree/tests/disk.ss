#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (jobs) (buffers) (views) (layout) (files) (files-test) (ui)
        (file-watch) (file-watch-test descriptors) (file-tree) (file-tree-test))

(define make! file-tree-test:make!)
(define delete! file-tree-test:delete!)
(define shown file-tree-test:shown)
(define wait-shown file-tree-test:wait-shown)
(define quiet! file-tree-test:quiet!)
(define messages file-tree-test:messages)
(define expand files-test:expand)

(make! "~/app/src/deep/x.txt" "~/app/a.txt" "~/app/z.txt")

(define watched '())
(advice-add! file-watch:watch!
  (lambda (next path handler) (let ([w (next path handler)]) (set! watched (cons w watched)) w)))
(define (watches) (list-sort string<? (map (lambda (w) (files:abbreviated-path (file-watch:path w))) (filter file-watch:active? watched))))

(define reads '())
(define (note-read tree folder) (set! reads (cons (files:abbreviated-path folder) reads)))
(hooks:add! file-tree:after-read note-read)

(define b (file-tree-test:plant! "Disk" '("~/app") '("~/app/src" "~/app/a.txt" "~/app/z.txt")))
(file-tree-test:open! b "~/app/src" '("~/app/src" "~/app/src/deep" "~/app/a.txt" "~/app/z.txt"))

(test "each open folder is read once as it opens, and after-read is called with the tree current"
  (check-equal? '("~/app/src" "~/app") reads))

(test "a file made, renamed and deleted by another program shows without a key, and point keeps its row"
  (file-tree-test:go! "~/app/z.txt")
  (make! "~/app/new.txt")
  (wait-shown b '("~/app/src" "~/app/src/deep" "~/app/a.txt" "~/app/new.txt" "~/app/z.txt"))
  (check-equal? "~/app/z.txt" (file-tree-test:at))
  (rename-file (expand "~/app/new.txt") (expand "~/app/src/moved.txt"))
  (wait-shown b '("~/app/src" "~/app/src/deep" "~/app/src/moved.txt" "~/app/a.txt" "~/app/z.txt"))
  (delete! "~/app/src/moved.txt")
  (wait-shown b '("~/app/src" "~/app/src/deep" "~/app/a.txt" "~/app/z.txt")))

(test "a folder deleted while it is open goes, and says nothing"
  (file-tree-test:open! b "~/app/src/deep" '("~/app/src" "~/app/src/deep" "~/app/src/deep/x.txt" "~/app/a.txt" "~/app/z.txt"))
  (check-equal? '() (messages (lambda () (delete! "~/app/src") (wait-shown b '("~/app/a.txt" "~/app/z.txt")))))
  (check-equal? '("~/app") (watches))
  (make! "~/app/src/deep/x.txt")
  (wait-shown b '("~/app/src" "~/app/src/deep" "~/app/src/deep/x.txt" "~/app/a.txt" "~/app/z.txt")))

(test "a closed folder holds no watch, nor does any while no view draws the tree, which then shows what it missed"
  (check-equal? '("~/app" "~/app/src" "~/app/src/deep") (watches))
  (ui:collapse-tree-row! b (expand "~/app/src/deep"))
  (check-equal? '("~/app" "~/app/src") (watches))
  (views:set-buffer! (layout:selected-view) (buffers:make "*away*" ""))
  (test-runner:wait-until (lambda () (null? (watches))))
  (make! "~/app/missed.txt")
  (quiet!)
  (check-equal? #f (member "~/app/missed.txt" (shown b)))
  (ui:expand-tree-row! b (expand "~/app/src/deep"))
  (quiet!)
  (check-equal? '() (watches))
  (ui:collapse-tree-row! b (expand "~/app/src/deep"))
  (views:set-buffer! (layout:selected-view) b)
  (wait-shown b '("~/app/src" "~/app/src/deep" "~/app/a.txt" "~/app/missed.txt" "~/app/z.txt"))
  (check-equal? '("~/app" "~/app/src") (watches)))

(test "a burst of 1,000 files is few reads"
  (set! reads '())
  (for-each (lambda (i) (files-test:write-text! (format "~~/app/src/f~a.txt" i) "")) (iota 1000))
  (test-runner:wait-until (lambda () (= 1005 (length (shown b)))))
  (quiet!)
  (check (<= (length reads) 12)))

(test "where the system refuses a watch, g reads the folder again"
  (let ([refuse (lambda (next path handler) (next (expand "~/nowhere/at/all") handler))])
    (advice-add! file-watch:watch! refuse)
    (make! "~/plain/one.txt")
    (let ([p (file-tree-test:plant! "Unwatched" '("~/plain") '("~/plain/one.txt"))])
      (make! "~/plain/two.txt")
      (file-tree-test:press! "g")
      (wait-shown p '("~/plain/one.txt" "~/plain/two.txt")))
    (advice-remove! file-watch:watch! refuse)))

(test "a folder that may not be read closes with one message that names it, and the tree goes on"
  (make! "~/locked/shut/x.txt" "~/locked/y.txt")
  (files-test:set-mode! "~/locked/shut" 0)
  (let ([p (file-tree-test:plant! "Locked" '("~/locked") '("~/locked/shut" "~/locked/y.txt"))])
    (file-tree-test:go! "~/locked/shut")
    (check-equal? '("Cannot read ~/locked/shut: permission denied") (messages (lambda () (file-tree-test:press! "TAB") (quiet!))))
    (check-equal? '(("~/locked/shut" "~/locked/y.txt") ()) (list (shown p) (file-tree-test:open-folders p)))
    (files-test:set-mode! "~/locked/shut" #o755)
    (file-tree-test:press! "TAB")
    (wait-shown p '("~/locked/shut" "~/locked/shut/x.txt" "~/locked/y.txt"))))

(define gate #f)
(define held #f)
(advice-add! jobs:call
  (lambda (next worker input)
    (when (and held (pair? input) (equal? (car input) (string-append (expand held) "/")))
      (suspend (lambda (resume) (set! gate resume))))
    (next worker input)))
(define (open-held! path)
  (set! held path)
  (file-tree-test:go! path)
  (test-user:press! "TAB")
  (test-runner:wait-until (lambda () gate)))
(define (let-go!) (set! held #f) (let ([resume gate]) (set! gate #f) (resume void)) (quiet!))

(test "a folder that vanishes while it is read goes, and says nothing"
  (make! "~/slow/one/x.txt" "~/slow/some/" "~/slow/two/y.txt")
  (let ([p (file-tree-test:plant! "Slow" '("~/slow") '("~/slow/one" "~/slow/some" "~/slow/two"))])
    (check-equal? '()
      (messages
        (lambda ()
          (open-held! "~/slow/one")
          (delete! "~/slow/one")
          (let-go!)
          (wait-shown p '("~/slow/some" "~/slow/two")))))))

(test "keys run while a folder is read; C-g ends the command alone, and the folder's rows still come"
  (let ([p (file-tree:buffer "Slow")])
    (check-equal? '()
      (messages
        (lambda ()
          (open-held! "~/slow/two")
          (test-user:press! "p")
          (check-equal? "~/slow/some" (file-tree-test:at))
          (test-user:press! "C-g")
          (let-go!)
          (wait-shown p '("~/slow/some" "~/slow/two" "~/slow/two/y.txt")))))))

(test "a tree killed while a folder is read has after-read called no more, and says nothing"
  (make! "~/dead/in/x.txt")
  (let ([p (file-tree-test:plant! "Dead" '("~/dead") '("~/dead/in"))])
    (set! reads '())
    (check-equal? '()
      (messages
        (lambda ()
          (open-held! "~/dead/in")
          (views:set-buffer! (layout:selected-view) (file-tree:buffer "Slow"))
          (buffers:kill! p)
          (let-go!)
          (file-tree-test:make! "~/slow/two/later.txt")
          (test-runner:wait-until (lambda () (member "~/slow/two/later.txt" (shown (file-tree:buffer "Slow"))))))))
    (check-equal? #f (member "~/dead/in" reads))))

(test "an only root deleted says so in the tree and with one message, and is followed again once it is back"
  (let ([p (file-tree:buffer "Slow")])
    (check-equal? '("Cannot read ~/slow: no such folder")
      (file-tree-test:awaited-messages 1
        (lambda () (delete! "~/slow") (test-runner:wait-for-value '("No such folder") (lambda () (file-tree-test:labels p))) (file-tree-test:press! "g"))))
    (check-equal? '("~/slow") (shown p))
    (make! "~/slow/one.txt")
    (wait-shown p '("~/slow/one.txt"))
    (make! "~/slow/two.txt")
    (wait-shown p '("~/slow/one.txt" "~/slow/two.txt"))
    (check-equal? '("Cannot read ~/slow: no such folder")
      (file-tree-test:awaited-messages 1 (lambda () (delete! "~/slow") (wait-shown p '("~/slow")))))))

(test "one of several roots deleted while it is open closes with one message"
  (make! "~/one/a.txt" "~/other/b.txt")
  (let ([p (file-tree-test:plant! "Several" '("~/one" "~/other") '("~/one" "~/one/a.txt" "~/other" "~/other/b.txt"))])
    (check-equal? '("Cannot read ~/one: no such folder")
      (file-tree-test:awaited-messages 1 (lambda () (delete! "~/one") (test-runner:wait-for-value '("~/other") (lambda () (file-tree-test:open-folders p))) (quiet!))))
    (check-equal? '("~/one" "~/other" "~/other/b.txt") (shown p))))

(test "a tree killed ends its watches"
  (views:set-buffer! (layout:selected-view) b)
  (wait-shown b (shown b))
  (test-runner:wait-until (lambda () (equal? '("~/app" "~/app/src") (watches))))
  (buffers:kill! b)
  (check-equal? '() (watches)))
