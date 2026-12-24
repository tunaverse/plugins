#!tuna
(plugin git-changes-test)
(import (buffers) (document) (files) (views) (layout) (ui) (git) (git-mode) (test-runner) (test-user) (git-changes) (git-status-test)
        (git-test repositories) (files-test trash))

(define path git-test/repositories:path)
(define git! git-test/repositories:git!)
(define write! git-test/repositories:write-file!)

(define (panel) (git-changes:buffer))

(define (repository) (buffers:with-buffer (panel) (git-mode:repository)))

;; Only the panel names a listing of untracked files.
(define %reads 0)

(define (reads) %reads)

(define (%reading-status next repository . listing)
  (when (pair? listing) (set! %reads (+ %reads 1)))
  (apply %counting next repository listing))

(define (repository-name) (let ([r (repository)]) (and r (git:repository-name r))))

;; Git answers a read of the panel in a process, whose end wakes a
;; paused task that nothing else tells from the rest.
(define %reading 0)

(define (reading) %reading)

(define (%counting next . arguments)
  (set! %reading (+ %reading 1))
  (guard (c [#t (set! %reading (- %reading 1)) (raise c)])
    (let ([result (apply next arguments)])
      (set! %reading (- %reading 1))
      result)))

(define (%running?) (exists (lambda (t) (memq (task-state t) '(queued woken))) (live-tasks)))

(define (settle!)
  (git-status-test:settle!)
  (git-mode:wait-until-current (panel))
  (test-user:settle)
  (when (or (%running?) (> %reading 0))
    (test-runner:wait-until (lambda () (= %reading 0)))
    (settle!)))

(define (press! keys) (test-user:press! keys) (settle!))

(define (show!) (git-changes:show) (settle!))

(define (view) (find (lambda (v) (eq? (views:buffer v) (panel))) (layout:views)))

(define (users-view)
  (find (lambda (v) (not (or (eq? (views:buffer v) (panel)) (let ([b (views:buffer v)]) (and b (string=? "*commit message*" (buffers:name b))))))) (layout:selection-order)))

;;; The message box

(define (box) (git-changes:message))

(define (box-view) (find (lambda (v) (eq? (views:buffer v) (box))) (layout:views)))

(define (box-text) (document:text (buffers:document (box))))

(define (go-to-box!) (layout:select! (box-view)) (test-user:settle))

(define (write-message! text)
  (buffers:replace! (box) 1 (- (document:length (buffers:document (box))) 1) text)
  (let ([view (box-view)]) (views:set-point! view (- (document:length (buffers:document (box))) 1)))
  (test-user:settle))

(define (%in-box class) (test-user:settle) (test-user:elements (test-user:screen) class))

(define (%only elements) (and (pair? elements) (car elements)))

(define (%text-in class) (let ([e (%only (%in-box class))]) (and e (test-user:element-text e))))

(define (step) (%text-in "git-changes-step"))

(define (step-why) (test-user:element-attribute (%only (%in-box "git-changes-commit")) "title"))

(define (greyed?) (equal? "true" (test-user:element-attribute (%only (%in-box "git-changes-commit")) "aria-disabled")))

(define (note) (let ([e (%only (%in-box "git-changes-note"))]) (and e (test-user:element-attribute e "title"))))

(define (failure) (map test-user:element-text (%children-in "git-changes-output")))

(define (%children-in class) (let ([e (%only (%in-box class))]) (if e (test-user:elements e "git-changes-output-line") '())))

(define (placeholder) (%text-in "ui-field-placeholder"))

(define (click-in-box! class) (test-user:click-element! (%only (%in-box class))) (test-user:settle))

(define (click-link! text)
  (test-user:click-element! (find (lambda (e) (equal? text (test-user:element-text e))) (%in-box "ui-link")))
  (test-user:settle))

(define (hook! repository name script)
  (let ([file (string-append repository "/.git/hooks/" name)])
    (write! file (string-append "#!/bin/sh\n" script "\n"))
    (git-test/repositories:run! "" "chmod" "+x" (path file))))

(define (log-lines repository . arguments) (%lines (apply git-status-test:git-out repository "log" arguments)))

(define (last-message repository) (git-status-test:git-out repository "log" "-1" "--format=%B"))

(define (visit! name)
  (layout:select! (users-view))
  (layout:switch-to-buffer (files:visit (path name)))
  (settle!))

(define (opened)
  (let ([b (views:buffer (users-view))]) (or (files:path b) (buffers:name b))))

(define (%lines s)
  (let loop ([start 0] [i 0])
    (cond
      [(= i (string-length s)) '()]
      [(char=? (string-ref s i) #\newline) (cons (substring s start i) (loop (+ i 1) (+ i 1)))]
      [else (loop start (+ i 1))])))

(define (label row) (cdr (assq row (map cons (ui:tree-rows (panel)) (%lines (document:text (buffers:document (panel))))))))

(define (group? row) (symbol? (ui:tree-row-key row)))

(define (groups)
  (let loop ([rows (ui:tree-rows (panel))] [lines (%lines (document:text (buffers:document (panel))))] [groups '()])
    (cond
      [(null? rows) (reverse (map reverse groups))]
      [(group? (car rows)) (loop (cdr rows) (cdr lines) (cons (list (car lines)) groups))]
      [else (loop (cdr rows) (cdr lines) (cons (cons (car lines) (car groups)) (cdr groups)))])))

(define (%key group file) (list group (git:repository-root (repository)) file))

(define (title) (map test-user:element-text (apply append (map (lambda (class) (test-user:elements (test-user:screen) class)) %title-classes))))

(define %title-classes '("git-changes-repository" "git-changes-branch" "git-changes-distance" "git-changes-operation"))

(define (%line key)
  (let loop ([rows (ui:tree-rows (panel))] [line 1])
    (cond
      [(null? rows) (error 'git-changes-test:go! "no such row" key)]
      [(equal? key (ui:tree-row-key (car rows))) line]
      [else (loop (cdr rows) (+ line 1))])))

(define go!
  (case-lambda
    [(group) (%go! group)]
    [(group file) (%go! (%key group file))]))

(define (%go! key)
  (layout:select! (view))
  (views:set-point! (view) (+ (document:line-start (buffers:document (panel)) (%line key)) 1)))

(define (mark! group file) (ui:set-tree-mark! (panel) (%key group file) #\*))

(define (marked) (map %place (ui:tree-marked-rows (panel) #\*)))

(define (%place row) (let ([key (ui:tree-row-key row)]) (if (symbol? key) key (list (car key) (caddr key)))))

(define (at) (let ([row (ui:tree-row-at (view))]) (and row (%place row))))

(define (row-elements)
  (test-user:settle)
  (let ([id (number->string (views:id (view)))])
    (test-user:elements (find (lambda (e) (equal? id (test-user:element-attribute e "data-view")))
                              (test-user:elements-with (test-user:screen) "data-view"))
                        "ui-tree-row")))

(define row-element
  (case-lambda
    [(group) (%row-element group)]
    [(group file) (%row-element (%key group file))]))

(define (%row-element key) (list-ref (row-elements) (- (%line key) 1)))

(define (outline)
  (map (lambda (e)
         (string-append (make-string (* 2 (- (string->number (test-user:element-attribute e "aria-level")) 1)) #\space)
                        (test-user:element-text (part e "ui-tree-label"))))
       (row-elements)))

(define (part element class) (let ([found (test-user:elements element class)]) (and (pair? found) (car found))))

(define (click! group file)
  (test-user:click-element! (part (row-element group file) "ui-tree-label"))
  (settle!))

(define (click-button! group file title) (%click-button-in! (row-element group file) title))

(define (%click-button-in! row title)
  (test-user:click-element!
    (find (lambda (e) (equal? title (test-user:element-attribute e "aria-label"))) (test-user:elements row "ui-action")))
  (settle!))

(define (click-group-button! group title) (%click-button-in! (row-element group) title))

(define (short name . paths) (apply git-status-test:short name paths))

(define (init! name . files)
  (git! "" "init" "-q" "-b" "main" name)
  (git! name "config" "user.name" "Tuna")
  (git! name "config" "user.email" "tuna@example.org")
  (for-each (lambda (f) (write! (string-append name "/" f) (string-append f "\n" (git-status-test:numbers 1 9)))) files)
  (git! name "add" ".")
  (git! name "commit" "-qm" "base" "--allow-empty"))

(define (init-with-remote! name . files)
  (apply init! name files)
  (git! "" "init" "-q" "--bare" "-b" "main" (string-append name ".git"))
  (git! name "remote" "add" "origin" (path (string-append name ".git")))
  (git! name "push" "-qu" "origin" "main"))

(define (commit! name file)
  (edit! (string-append name "/" file))
  (git! name "commit" "-qm" file "--" file))

(define (edit! file) (write! file (string-append (git-status-test:read-file file) "edited\n")))

(advice-add! git:status %reading-status)
(for-each (lambda (read) (advice-add! read %counting)) (list git:find-repository git:remotes git:message-template git:pending-message))
