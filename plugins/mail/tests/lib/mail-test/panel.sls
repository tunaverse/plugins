#!tuna
(plugin (mail-test panel))
(import (test-runner) (test-user) (buffers) (layout) (layout-tabs) (views) (mail folders) (mail-test screens))

(define (view) (layout:find-view (mail/folders:buffer)))

(define (rows) (test-user:elements (test-user:screen) "ui-tree-row"))

(define (%part row class) (map test-user:element-text (test-user:elements row class)))

(define (shown) (map (lambda (row) (append (%part row "mail-folder") (%part row "mail-folder-unread"))) (rows)))

;; The panel's rows show before notmuch has counted.
(define (wait-for expected) (test-runner:wait-until (lambda () (test-user:settle) (equal? expected (shown))) shown))

(define (%current? element) (equal? "true" (test-user:element-attribute element "aria-current")))

(define (%names-where keep?) (apply append (map (lambda (row) (%part row "mail-folder")) (filter keep? (rows)))))

(define (marked) (%names-where (lambda (row) (exists %current? (test-user:elements row "mail-folder")))))

(define (at-point) (%names-where %current?))

(define (sidebar) (layout-tabs:side-tabs (layout:direction left)))

(define (open?) (let ([atom (layout:view-node (view))]) (and atom (layout:shown? atom))))

(define (collapse!) (layout-tabs:set-collapsed! (sidebar) #t) (test-user:settle))

(define (go-to-row! name)
  (layout:select! (view))
  (views:set-point! (view) (mail-test/screens:position-of (mail/folders:buffer) name))
  (test-user:settle))
