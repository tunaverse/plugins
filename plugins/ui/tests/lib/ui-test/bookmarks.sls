#!tuna
(plugin (ui-test bookmarks))
(import (ui) (buffers) (document) (views) (layout) (files) (ask) (commands) (keys) (tables) (saved))

(tables:define-table keymap "Keys on a bookmark's row.")

;; A bookmark is a list of a file's path, a line number and a name.
(saved:define-saved bookmarks '() list?)

(define (%bookmark-row b) (ui:tree-leaf b (caddr b) keymap))

(define (%file-row path) (ui:tree-open-branch path (path-last path) #f))

(define (%files) (fold-right (lambda (b paths) (cons (car b) (remove (car b) paths))) '() (bookmarks)))

(define (%rows row)
  (if row
      (map %bookmark-row (filter (lambda (b) (string=? (car b) (ui:tree-row-key row))) (bookmarks)))
      (map %file-row (%files))))

(define (buffer) (or (buffers:find " *Bookmarks*") (ui:make-tree " *Bookmarks*" %rows)))

(define (%keep! bs)
  (saved:set! bookmarks bs)
  (ui:refresh-tree! (buffer)))

(commands:define-command (add [name (ask:line "Bookmark: ")])
  "Bookmarks the line at point as NAME."
  (let* ([view (views:current)] [b (views:buffer view)])
    (%keep! (append (bookmarks) (list (list (files:path b) (document:line (buffers:document b) (views:point view)) name))))))

(commands:define-command (show)
  "Shows the bookmarks."
  (layout:switch-to-buffer (buffer)))

(commands:define-command (go [mark (ui:tree-row-key (ui:chosen-tree-row))])
  "Goes to the bookmark at point or clicked."
  (let ([b (files:visit (car mark))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) (document:line-start (buffers:document b) (cadr mark)))))

(commands:define-command (delete [rows (ui:tree-operation-rows (views:current))])
  "Deletes the marked bookmarks, or the one at point."
  (let ([gone (map ui:tree-row-key rows)])
    (%keep! (remp (lambda (b) (member b gone)) (bookmarks)))))

(keys:bind! keymap "RET" go)
(keys:bind! keymap "<mouse-1>" go)
(keys:bind! keymap "D" delete)
