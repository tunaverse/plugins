#!tuna
(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (git) (git-mode) (git-status) (git-apply)
        (git-status-test) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(views-test/settled:evaluate page views-test/settled:install-js)

(git-status:show (git-status-test:sample! "repo"))

(define (view) (layout:selected-view))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view))))

(define (caret-painted?)
  (views-test/settled:evaluate page
    (format "document.getElementById('view-~a').shadowRoot.querySelector('#carets > [part~~=\"primary\"]:not([hidden])') !== null"
            (views:id (view)))))

(test "the caret shows on a section heading whose buttons follow its text"
  (settle!)
  (git-status-test:go-to! "Unstaged changes")
  (settle!)
  (check (views-test/settled:evaluate page
           (format "document.getElementById('view-~a').querySelector('.ui-section-heading .git-apply-button') !== null" (views:id (view)))))
  (check (caret-painted?)))
