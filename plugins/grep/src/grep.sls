#!tuna
(plugin grep)
(import (completion) (commands) (editing) (files) (jump-history) (keys) (layout) (projects) (options) (grep search))

(options:define-option preview-delay 0 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds the selected line must stay selected before grep:grep shows its place.")

(define (%search-folder)
  (let ([folder (files:directory)])
    (cond
      [(projects:find folder) => projects:root]
      [else folder])))

(define (%path-length text path folder)
  (if (char=? (string-ref text 0) #\/) (string-length path) (fx- (string-length path) (string-length folder))))

;; A file's lines share one path string, so the title is cut from the
;; first of them only.
(define (%file-title folder)
  (let ([path #f] [title #f])
    (lambda (text location)
      (unless (eq? (car location) path)
        (set! path (car location))
        (set! title (substring text 0 (%path-length text path folder))))
      title)))

(define (%line-row folder)
  (lambda (text location)
    (substring text (fx+ (%path-length text (car location) folder) 1) (string-length text))))

(define (%read-location)
  (let ([folder (%search-folder)])
    (layout:call-with-display-view
      (lambda (display-view)
        (let-values ([(show end) (completion:location-preview display-view jump-history:after-jump)])
          (completion:read "Grep: "
            (list (completion:source
                    (stream (grep/search:stream 'grep:grep folder (list ".") '() completion:components
                                                completion:async-min-input completion:async-delay))
                    (split grep/search:split)
                    (in-order)
                    (group (%file-title folder) (%line-row folder))
                    (category completion:location-category)
                    (preview show end)
                    (preview-delay (preview-delay))))))))))

(commands:define-command (grep [location (%read-location)])
  "Visits LOCATION, a line found by rg in the files of the current buffer's project, else under its directory, at its match, in a view already showing its file if there is one, as jump-history:jump-to goes."
  (let ([b (files:visit (car location))])
    (jump-history:jump-to b (editing:line-position b (cadr location) (cddr location)))))

(keys:bind! keys:global "M-s r" grep)
