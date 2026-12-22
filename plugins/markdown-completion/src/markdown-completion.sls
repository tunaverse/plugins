#!tuna
(import (markdown) (completion) (files) (languages) (buffers) (document) (views) (modes) (jobs) (hooks) (options)
        (only (markdown anchors) address-parts) (markdown-completion destination))

(define %self (current-owner))

(options:define-option link-destinations #t boolean?
  "When true, completion at point offers files, folders and heading anchors inside a Markdown link's destination.")

(options:define-option trigger-characters (list #\/ #\#) (lambda (v) (and (list? v) (for-all char? v)))
  "The characters after which completion in a link's destination starts by itself, however little is typed, while completion-popup:auto-delay is a number.")

(options:define-option excluded-names (list ".*" "node_modules") (lambda (v) (and (list? v) (for-all string? v)))
  "Patterns of the names a folder's listing leaves out, in which * stands for any characters.")

(options:define-option complete-in-folder #t boolean?
  "When true, accepting a folder with RET starts completion again inside it.")

(jobs:define-worker (%list-folder request emit)
  (import (markdown-completion destination))
  (emit (apply listed-names request)))

(jobs:define-worker (%read-anchors request emit)
  (import (markdown-completion destination))
  (emit (apply file-anchors request)))

;; A newer prefix stops the job still answering an older one, and an
;; answer counts only from the newest job, since one already sent may
;; still be waiting for the main thread.
(define (%stream answer)
  (lambda (emit)
    (let ([current #f])
      (define (stop!)
        (when current
          (let ([job current])
            (set! current #f)
            (jobs:stop! job))))
      (lambda (prefix)
        (stop!)
        (unless (eof-object? prefix)
          (emit 'clear)
          (let ([a (answer prefix)])
            (if (vector? a)
                (begin (emit a) (emit 'done))
                (if a
                    (let ([job #f])
                      (set! job
                        (call-as-owner %self
                          (lambda ()
                            (jobs:start (car a) (cdr a)
                              (lambda (v) (when (eq? job current) (emit v)))
                              (lambda (ended)
                                (when (eq? job current)
                                  (set! current #f)
                                  (emit 'done)))))))
                      (set! current job))
                    (emit 'done)))))))))

(define (%link-parts prefix)
  (address-parts (link-text prefix)))

(define (%markdown-file? path)
  (and (member (path-extension path) (languages:file-names-of "markdown")) #t))

;; files:expanded-path reads ~name as that user's home and raises, so a
;; folder or file named so gets no candidates rather than an error.
(define (%link-path b path)
  (let ([n (string-length path)])
    (and (not (and (fx> n 1) (char=? (string-ref path 0) #\~) (not (char=? (string-ref path 1) #\/))))
         (markdown:link-path b path))))

(define (%other-anchors b path)
  (let* ([full (%link-path b path)] [visiting (and full (files:buffer-visiting full))]
         [parsed (and visiting (modes:derived? (modes:major-mode visiting) markdown:mode) (markdown:anchors visiting))])
    (cond
      [parsed (list->vector parsed)]
      [(and full (%markdown-file? full))
       (cons %read-anchors (list full (markdown:reading b)))]
      [else #f])))

(define (%own-anchors b mark)
  (let ([anchors (markdown:anchors b)])
    (list->vector (map (lambda (a) (string-append mark a)) (or anchors '())))))

(define (%anchors-source b image?)
  (completion:source
    (stream
      (%stream
        (lambda (prefix)
          (let-values ([(kind path fragment) (%link-parts prefix)])
            (cond
              [image? #f]
              [(string=? prefix "") (%own-anchors b "#")]
              [(eq? kind 'anchor) (%own-anchors b "")]
              [(and (eq? kind 'file) fragment) (%other-anchors b path)]
              [else #f])))))
    (split prefix-split)
    (in-order)))

(define (%folder-value? v)
  (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v (fx- (string-length v) 1)) #\/)))

(define (%files-source b angle?)
  (completion:source
    (stream
      (%stream
        (lambda (prefix)
          (let-values ([(kind path fragment) (%link-parts prefix)])
            (and (eq? kind 'file) (not fragment)
                 (let ([folder (%link-path b path)])
                   (and folder
                        (cons %list-folder
                              (list (if (%folder-value? folder) folder (string-append folder "/"))
                                    (buffers:with-buffer b (excluded-names)) angle?)))))))))
    (split prefix-split)
    (in-order)
    (category completion:file-category)
    (exit (lambda (value status)
            (when (and (eq? status 'finished) (%folder-value? value) (complete-in-folder))
              (completion:start-at-point 0))))))

(define (%two-hashes? prefix)
  (let ([hashes (fold-left (lambda (k c) (if (char=? c #\#) (fx+ k 1) k)) 0 (string->list prefix))])
    (fx> hashes 1)))

(define (link-region)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (and b (buffers:with-buffer b (link-destinations))
         (let* ([point (views:point view)] [doc (buffers:document b)])
           (and (not (markdown:literal-at? b point))
                (let* ([line-start (document:line-start doc (document:line doc point))]
                       [line (document:text doc line-start point)])
                  (let-values ([(found image?) (destination-start line)])
                    (and found
                         (let* ([start (fx- point (fx- (string-length line) found))]
                                [prefix (document:text doc start point)])
                           (and (not (%two-hashes? prefix))
                                (memq (let-values ([(kind path fragment) (%link-parts prefix)]) kind) '(anchor file))
                                (completion:fallback-region start point
                                  (list (%anchors-source b image?)
                                        (%files-source b (and (fx> start 0) (eqv? (document:token doc (fx- start 1)) #\<))))
                                  (buffers:with-buffer b (trigger-characters)))))))))))))

(define (%add-link-region) (hooks:add-local! completion:find-region link-region -10))

(hooks:add! markdown:mode-hook %add-link-region)
