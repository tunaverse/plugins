#!tuna
(import (test) (sidebar) (layout) (layout-tabs) (buffers) (document) (timers) (sidebar-test items))

(buffers:make "*scratch*" "")
(timers:sleep 0)

(define user (layout:selected-view))

(test "Notes is displayed, and the sidebar collapsed"
  (layout:display-buffer (sidebar-test/items:notes))
  (sidebar:toggle)
  (check-equal? #t (document:node-attribute (layout-tabs:side-tabs (layout:direction left) 50) 'collapsed #f))
  (check (eq? user (layout:selected-view))))

(timers:sleep 0)
