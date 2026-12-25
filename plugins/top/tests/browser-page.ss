#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (top) (top-test) (processes) (buffers) (views) (layout) (layout-split) (layout-tabs)
        (options) (echo-area) (status-line) (minibuffer) (completion) (command-picker) (design-tokens))

(define many (top-test:start-many! 60))

(options:set! top:interval 1 top:sort 'pid)

(define wide (test-browser:open (page-options [width 1280] [height 720] [color-scheme (color-scheme dark)])))
(define narrow (test-browser:open (page-options [width 500] [height 800] [color-scheme (color-scheme dark)])))

(views:with-view (layout:selected-view) (top:show))
(for-each (lambda (view) (unless (eq? view (top-test:view)) (layout:delete-part! (layout:view-node view)))) (layout:views))
(top-test:wait-for-screen (lambda () (pair? (top-test:shown-pids))))

(define (applied!) (test-user:settle) (for-each test-browser:wait-for-applied (list wide narrow)))

(define (query page selector) (test-browser:call (lambda () (page-query page selector))))

(define (box page selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (text page selector) (test-browser:call (lambda () (element-text (car (page-query page selector))))))

(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))

(define (right r) (+ (rectangle-x r) (rectangle-width r)))

(define (near? a b) (< (abs (- a b)) 2))

(applied!)

(test "in a wide view the page is as high as the view, with the processes beside the rest"
  (let ([view (box wide ".view:has(.top-page)")] [page (box wide ".top-page")])
    (check (near? (rectangle-height view) (rectangle-height page)))
    (check (near? (rectangle-width view) (rectangle-width page))))
  (check (near? (right (box wide ".top-side")) (rectangle-x (box wide ".top-main")))))

(test "in a narrow view the sections stand in one column"
  (check (near? (rectangle-x (box narrow ".top-side")) (rectangle-x (box narrow ".top-main"))))
  (check (<= (bottom (box narrow ".top-side")) (+ 2 (rectangle-y (box narrow ".top-main"))))))

;; A split leaves half of a window this high.
(define low (test-browser:open (page-options [width 1280] [height 330] [color-scheme (color-scheme dark)])))

(test "a low view scrolls, and its sections and their figures stand clear of each other"
  (define (stacked? above below) (<= (bottom (box low above)) (+ 1 (rectangle-y (box low below)))))
  (test-user:settle)
  (test-browser:wait-for-applied low)
  (check (> (rectangle-height (box low ".top-page")) (+ 100 (rectangle-height (box low ".view:has(.top-page)")))))
  (check (stacked? ".top-cpu .top-figure" ".top-cpu .top-cut"))
  (check (stacked? ".top-cpu" ".top-lower"))
  (check (stacked? ".top-memory" ".top-network"))
  (check (stacked? ".top-network .top-up .top-pair" ".top-network .top-down .top-direction"))
  (check (<= (bottom (box low ".top-network .top-down .top-pair")) (bottom (box low ".top-network")))))

(test "the filter takes text where the cursor is, and a click on it starts it"
  (test-browser:click! wide (car (query wide ".top-find")))
  (applied!)
  (check (top-test:setting top:filtering?))
  (test-browser:type! wide (string-append top-test:mark "x"))
  (test-browser:press! wide "DEL")
  (applied!)
  (check-equal? top-test:mark (text wide ".top-filter"))
  (test-browser:press! wide "RET")
  (top-test:wait-for-screen (lambda () (equal? '("61") (map test-user:element-text (top-test:elements "top-count"))))))

(define (selected-inside? page)
  (let ([row (box page ".top-table [aria-current]")] [table (box page ".top-table")])
    (and (>= (rectangle-y row) (rectangle-y table)) (<= (bottom row) (+ 1 (bottom table))))))

(test "with top in two views, n starts from what the selected one shows"
  (test-browser:press! wide "C-x 2")
  (applied!)
  (let ([table (test-browser:call (lambda () (element-box (cadr (page-query wide ".top-table")))))])
    (test-browser:call (lambda () (page-wheel! wide (make-point (+ (rectangle-x table) 50) (+ (rectangle-y table) 30)) 0 200))))
  (test-runner:wait-until
    (lambda ()
      (test-user:settle)
      (exists (lambda (v) (< 5 (or (views:edges-first (views:edges v (test-browser:client wide))) 0))) (views:showing (buffers:find " *top processes*")))))
  (test-browser:press! wide "n")
  (applied!)
  (check-equal? (processes:pid many) (top-test:selected-pid))
  (test-browser:press! wide "C-x 1")
  (applied!))

(test "a page down keeps the selected row whole and in view, with the details too"
  (test-browser:press! wide "n SPC")
  (applied!)
  (check (selected-inside? wide))
  (test-browser:press! wide "RET SPC")
  (applied!)
  (check (selected-inside? wide))
  (test-browser:press! wide "RET"))

;; The first row a page has in view.
(define (first-in-view page)
  (let ([list-view (car (list-sort (lambda (a b) (< (views:id a) (views:id b))) (views:showing (buffers:find " *top processes*"))))])
    (views:edges-first (views:edges list-view (test-browser:client page)))))

;; Home on the wide page, once its list is there.
(define (go-home! keys)
  (test-browser:press! wide keys)
  (applied!)
  (test-runner:wait-until (lambda () (test-user:settle) (eqv? 1 (first-in-view wide))) (lambda () (first-in-view wide))))

;; Held still from here on, so that no reading comes between a scroll or
;; a click and what is checked after it.
(test "a click on a row selects it, on every page"
  (go-home! "z <home>")
  (test-browser:click! wide (car (query wide ".top-rows .node:nth-child(3) .top-row")))
  (applied!)
  (check-equal? 1 (length (query narrow ".top-table [aria-current]")))
  (check-equal? (caddr (top-test:shown-pids)) (top-test:selected-pid)))

(test "the wheel over the list scrolls it"
  (go-home! "<home>")
  (let ([table (box wide ".top-table")])
    (test-browser:call (lambda () (page-wheel! wide (make-point (+ (rectangle-x table) 50) (+ (rectangle-y table) 50)) 0 200))))
  (test-runner:wait-until (lambda () (test-user:settle) (< 5 (or (first-in-view wide) 0))) (lambda () (first-in-view wide))))

;; Chromium answers no touch after a wheel or a click made through the
;; same session, so a page of its own is touched.
(define phone (test-browser:open (page-options [width 390] [height 800] [color-scheme (color-scheme dark)])))

;; A finger down at a height and up again further on, in steps, as a hand
;; moves it.
(define (swipe! from to)
  (define (at y) (make-point 150 y))
  (test-browser:touch-down! phone 1 (at from))
  (for-each (lambda (i) (test-browser:touch-move! phone 1 (at (+ from (* (- to from) (/ i 20.0)))))) (map (lambda (i) (+ i 1)) (iota 20)))
  (test-browser:touch-up! phone 1))

(test "on a phone a swipe scrolls the page, and one on the list scrolls the list"
  (test-browser:emulate-touch! phone)
  (test-user:settle)
  (test-browser:wait-for-applied phone)
  (let* ([below (lambda () (rectangle-y (box phone ".top-table")))] [before (below)])
    ;; From above the list, wherever the page stands.
    (let ([from (min 400 (- before 12))]) (swipe! from (+ from 300)))
    (test-runner:wait-until (lambda () (> (below) (+ before 100))) (lambda () (list before (below))))
    (let up ([n 0])
      (when (and (< n 6) (> (below) 500))
        (swipe! 450 50)
        (up (+ n 1))))
    (test-runner:wait-until (lambda () (< (below) 500)) below)
    (let ([first (first-in-view phone)] [y (+ (below) 200)])
      (swipe! y (- y 180))
      (test-runner:wait-until (lambda () (test-user:settle) (> (or (first-in-view phone) 0) first)) (lambda () (list first (first-in-view phone)))))))
