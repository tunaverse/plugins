#!tuna
(plugin (mail original))
(import (buffers) (document) (views) (keys) (tables) (commands) (web) (haml) (rich-text))

(define (%a node name) (document:node-attribute node name #f))

(define (%draw node view) (views:draw-element view node (%a node 'tag) (%a node 'attributes)))

(define (%width-text width) (number->string (inexact width)))

(define (%draw-page node view)
  (haml
    (:div.mail-original ([data-preserve-attr "style"])
      (:tuna-mail-width ([data-name (%a node 'name)] [data-narrowest (%width-text (%a node 'narrowest))]
                         [data-widest (and (< (%a node 'widest) +inf.0) (%width-text (%a node 'widest)))]
                         ["data-on:tuna-mail-width__prevent" "@tunaReport({type: 'mail-width', ...evt.detail})"]))
      (map (lambda (sheet) (haml (:style sheet))) (%a node 'styles))
      (:div.mail-original-page (views:draw-children view node)))))

(define (%draw-image node view)
  (let ([src (%a node 'src)])
    (views:draw-element view node "img"
      (append (%a node 'attributes)
        (list (cons "alt" (%a node 'alt)) (cons "src" src) '("draggable" . "false") '("loading" . "lazy") '("fetchpriority" . "low")
              '("referrerpolicy" . "no-referrer"))))))

;; A picture that keeps its room, which a browser gives no element
;; without one.
(define %clear-picture "data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7")

(define (%draw-spacer node view)
  (views:draw-element view node "img" (append (%a node 'attributes) (list '("alt" . "") (cons "src" %clear-picture) '("draggable" . "false")))))

(define (%draw-rule node view) (views:draw-element view node "hr" (%a node 'attributes)))
(define (%draw-column node view) (views:draw-element view node "col" (%a node 'attributes)))

(define (%image-text node) (%a node 'alt))

;; A page's links are elements of the sender's, none of ui's.
(define (%link-meant)
  (let* ([event (keys:command-event)] [posn (and (keys:event? event) (keys:event-start event))]
         [view (if posn (views:posn-view posn) (views:current))] [doc (buffers:document (views:buffer view))])
    (let loop ([node (document:enclosing doc (if posn (views:posn-point posn) (views:point view)))])
      (cond
        [(not node) (error 'mail "No link here")]
        [(%a node 'href) node]
        [else (loop (document:enclosing doc (document:node-start node)))]))))

(commands:define-command (%follow [link (%link-meant)])
  "Follows the link at point, or the one clicked."
  (rich-text:follow-link link))

(tables:define-table link-keymap "Keys on a link of a message shown as its sender designed it.")

(buffers:define-kind page (content nodes) (whole) (draw %draw-page))
(buffers:define-kind box (content nodes) (draw %draw))
(buffers:define-kind empty (content nodes) (stops none) (draw %draw))
(buffers:define-kind text (draw %draw))
(buffers:define-kind run (inline) (draw %draw))
(buffers:define-kind link-box (content nodes) (keymap link-keymap) (draw %draw))
(buffers:define-kind link-text (keymap link-keymap) (draw %draw))
(buffers:define-kind link-run (inline) (keymap link-keymap) (draw %draw))
(buffers:define-kind image (content atom) (text %image-text) (draw %draw-image))
(buffers:define-kind spacer (content atom) (stops none) (draw %draw-spacer))
(buffers:define-kind rule (content atom) (draw %draw-rule))
(buffers:define-kind column (content atom) (stops none) (draw %draw-column))

(for-each (lambda (key) (keys:bind! link-keymap key %follow)) '("RET" "<mouse-1>" "<mouse-2>"))
(for-each (lambda (key) (keys:bind! link-keymap key keys:ignore)) '("<down-mouse-1>" "<drag-mouse-1>" "<drag-mouse-2>"))
(tables:set! web:stylesheets 'mail-original "original.css")
(tables:set! web:scripts 'mail-original "original.js")
