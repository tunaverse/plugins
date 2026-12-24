#!tuna
(import (test) (sidebar) (layout) (layout-tabs) (layout-tree) (buffers) (document) (views) (timers)
        (sidebar-test items))

(timers:sleep 0)

(test "after a restart the layout tree's tab is back, after Notes, titled and pictured, and the sidebar open on Notes as it was"
  (let ([tabs (layout-tabs:side-tabs (layout:direction left) 50)])
    (check-equal? '(" *Notes*" " *Layout*")
                  (map (lambda (c) (buffers:name (views:buffer (layout:part-view c)))) (layout-tabs:tabs tabs)))
    (check-equal? '("Layout" layout)
                  (let ([atom (layout:view-node (layout:find-view (layout-tree:buffer)))])
                    (list (document:node-attribute atom 'title #f) (document:node-attribute atom 'icon #f))))
    (check-equal? #f (document:node-attribute tabs 'collapsed #f))
    (check (layout:shown? (layout:view-node (layout:find-view (sidebar-test/items:notes)))))))
