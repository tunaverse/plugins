#!tuna
(import (tuna) (test))

;; A form of its own, so it loads before echo-area.
(import (echo-area-test beneath))

(import (test-user) (layout) (layout-split) (buffers) (keys) (echo-area) (echo-area-test))

(test "the echo area is drawn below the screen, in no part of the layout, so other-view never selects it"
  (test-user:settle)
  (let* ([page (car (test-user:elements (test-user:screen) "layout-page"))] [screen (car (test-user:elements page "layout-page-screen"))])
    (check-equal? '(1 0) (map (lambda (e) (length (test-user:elements e "echo-area"))) (list page screen))))
  (check-equal? #f (layout:find-view (echo-area-test:echo-buffer)))
  (test-user:press! "C-x o")
  (check (not (eq? (echo-area-test:view) (echo-area-test:echo-view)))))

(test "while C-u C-x 1 zooms to the whole screen the echo area still shows messages"
  (layout:switch-to-buffer (buffers:make "notes" "one\n"))
  (layout-split:split-view! (echo-area-test:view) (layout-split:direction row))
  (test-user:press! "C-u C-x 1")
  (echo-area:message! "while zoomed")
  (test-user:settle)
  (check-equal? "while zoomed" (echo-area-test:echo))
  (test-user:press! "C-x 1"))

(test "echo-area:draw takes a client, on the main thread"
  (check-raises (echo-area-test:raised? 'echo-area:draw "not a client") (echo-area:draw 'nobody))
  (check-equal? '(echo-area:draw "not on the main thread")
    (echo-area-test:on-thread (lambda () (echo-area:draw (test-user:client))))))
