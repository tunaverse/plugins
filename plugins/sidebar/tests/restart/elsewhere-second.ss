#!tuna
(import (test) (sidebar) (layout) (layout-tabs) (layout-tree) (buffers) (document) (views) (status-line) (timers)
        (sidebar-test items))

(timers:sleep 0)

(test "after a restart the sidebar is made with a tab for every item, the layout tree's included, and the user's view of the tree stays as it was"
  (let ([tabs (layout-tabs:side-tabs (layout:direction left) 50)]
        [users (views:find (call-with-input-file (string-append (getenv "HOME") "/expected.ss") read))])
    (check-equal? '((" *Layout*" "Layout" layout) (" *Notes*" "Notes" notebook))
                  (map (lambda (c) (list (buffers:name (views:buffer (layout:part-view c)))
                                         (document:node-attribute c 'title #f) (document:node-attribute c 'icon #f)))
                       (layout-tabs:tabs tabs)))
    (check-equal? (list (layout-tree:buffer) #f #f #t)
                  (list (views:buffer users)
                        (document:node-attribute (layout:view-node users) 'title #f)
                        (document:node-attribute (layout:region-of users) 'depth #f)
                        (views:with-view users (status-line:visible))))
    (check (eq? users (layout:selected-view)))))
