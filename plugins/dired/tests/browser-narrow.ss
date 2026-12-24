#!tuna
(import (tuna) (test) (test-browser) (cdp page) (options) (codicons) (layout) (views) (dired) (dired-test) (views-test settled))

(dired-test:folder! "d")
(dired-test:symlink! "a-target-longer-than-its-link" "d/a-link-with-a-long-name")

(define page (test-browser:open (page-options [width 390] [height 600])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(layout:switch-to-buffer (dired:visit (dired-test:home-path "d")))

(dired:open (dired-test:home-path "d"))

(define (settle!) (views-test/settled:settle! page (views:id (layout:selected-view))))

(define (target-clear?)
  (settle!)
  (evaluate
    (string-append
      "(() => { const target = document.querySelector('.dired-target'); const range = document.createRange();"
      " range.selectNodeContents(target.parentElement.querySelector('.dired-name .line'));"
      " return target.getBoundingClientRect().left >= range.getBoundingClientRect().right; })()")))

(test "in a view narrower than the listing a link's target stands after its name, not over it, with icons and without"
  (check (target-clear?))
  (options:set! dired:icons? #f)
  (check (target-clear?))
  (options:unset! dired:icons?))
