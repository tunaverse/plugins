#!tuna
(import (tuna) (test) (test-user) (options) (views) (layout) (sidebar) (outline-list) (git) (git-mode) (git-changes) (git-status-test) (git-test repositories)
        (git-changes-test))

(define git! git-changes-test:git!)
(define edit! git-changes-test:edit!)
(define visit! git-changes-test:visit!)
(define settle! git-changes-test:settle!)

(sidebar:add! "Outline" 'outline outline-list:buffer)
(sidebar:add! "Source Control" 'source-control git-changes:buffer)

(define (count)
  (test-user:settle)
  (let ([badges (test-user:elements (test-user:screen) "layout-tabs-badge")]) (and (pair? badges) (test-user:element-text (car badges)))))

(define (run! . arguments)
  (git-mode:run (git-changes-test:repository) arguments)
  (settle!))

(git-changes-test:init! "shop" "a.txt" "b.txt" "c.txt")
(for-each edit! '("shop/a.txt" "shop/b.txt"))
(git-changes-test:write! "outside/note.txt" "x\n")

(test "the icon counts the changes with the panel closed, right after each command, a half-staged file twice as the groups do"
  (check-equal? #f (count))
  (visit! "shop/a.txt")
  (check-equal? "2" (count))
  (run! "add" "a.txt")
  (check-equal? "2" (count))
  (test-user:type! "more")
  (git-changes-test:press! "C-x C-s")
  (check-equal? "3" (count))
  (run! "commit" "-qam" "all")
  (check-equal? #f (count)))

(test "it counts with another panel open, and with its own"
  (layout:select! (layout:display-buffer (outline-list:buffer)))
  (edit! "shop/b.txt")
  (git-mode:refresh-repository (git-changes-test:repository))
  (settle!)
  (check-equal? "1" (count))
  (git-changes-test:show!)
  (check-equal? '("1" (("Changes" "b.txt"))) (list (count) (git-changes-test:groups))))

(test "past 99 it says 99+"
  (git-test/repositories:run! "shop" "sh" "-c" "for i in $(seq 1 98); do echo x > new$i.txt; done")
  (git-changes-test:press! "g")
  (check-equal? "99" (count))
  (git-changes-test:write! "shop/new99.txt" "x\n")
  (git-changes-test:press! "g")
  (check-equal? "99+" (count)))

(test "with the option off there is none, and on again it is back"
  (options:set! git-changes:show-count? #f)
  (settle!)
  (check-equal? #f (count))
  (options:unset! git-changes:show-count?)
  (settle!)
  (check-equal? "99+" (count)))

(test "in no repository there is none"
  (visit! "outside/note.txt")
  (git-test/repositories:run! "" "rm" "-rf" "shop")
  (git-changes-test:show!)
  (git-changes-test:press! "g")
  (check-equal? #f (count)))
