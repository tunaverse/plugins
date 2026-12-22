(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (views) (layout) (layout-split) (layout-tabs) (minibuffer) (files) (files-test)
        (ui) (file-tree) (file-tree-test))

(define make! file-tree-test:make!)
(define shown file-tree-test:shown)
(define wait-shown file-tree-test:wait-shown)
(define plant! file-tree-test:plant!)
(define quiet! file-tree-test:quiet!)
(define messages file-tree-test:messages)

(define (set-roots! b roots) (buffers:with-buffer b (options:set-local! file-tree:roots roots)))

(make! "~/app/.git/" "~/app/a.txt" "~/app/sub/x.txt" "~/notes/n.txt" "~/lib/.git/" "~/lib/l.txt" "~/loose/one.txt" "~/loose/two/")
(files-test:symlink! "~/notes" "~/linked")

(define user (layout:selected-view))

(define scratch (buffers:make "*nothing*" ""))

(views:set-buffer! user scratch)

(define beside (layout-split:split-view! user (layout-split:direction row)))

(define (show-beside! b) (views:set-buffer! beside b))

(define (roots b) (map (lambda (row) (file-tree-test:short (ui:tree-row-key row))) (filter (lambda (row) (not (ui:tree-row-value row))) (ui:tree-rows b))))

(define (wait-roots b expected) (test-runner:wait-for-value expected (lambda () (roots b))) (quiet!))

(test "with nothing pinned and no file, a tree shows the folder of the buffer in the user's window"
  (let ([b (file-tree:buffer)])
    (check-equal? " *Files*" (buffers:name b))
    (check (eq? b (file-tree:buffer "Files")))
    (show-beside! b)
    (wait-roots b '("~"))
    (check-equal? "Files" (layout:part-title (layout:view-node beside)))))

(test "it turns to the project of the file the user turns to, and keeps its folder outside one"
  (let ([b (file-tree:buffer)])
    (file-tree-test:visit! "~/app/a.txt")
    (wait-shown b '("~/app" "~/app/sub" "~/app/a.txt"))
    (file-tree-test:visit! "~/lib/l.txt")
    (wait-shown b '("~/lib" "~/lib/l.txt"))
    (file-tree-test:visit! "~/loose/one.txt")
    (check-equal? '("~/lib") (roots b))
    (views:set-buffer! user scratch)
    (quiet!)
    (check-equal? '("~/lib") (roots b))))

(test "with a folder pinned a tree shows the pinned folders, whichever file is current"
  (let ([b (file-tree:buffer)])
    (views:with-view user (file-tree:pin-folder "~/notes" #f))
    (wait-shown b '("~/notes" "~/notes/n.txt"))
    (file-tree-test:visit! "~/app/a.txt")
    (check-equal? '("~/notes") (roots b))
    (views:with-view beside (file-tree:unpin-folder "~/notes"))
    (wait-roots b '("~/app"))))

(test "a list of roots takes ~, a name, a final slash and a link, each resolved, and a root inside another or met twice is not shown"
  (let ([b (file-tree:buffer "List")])
    (check-equal? " *Files: List*" (buffers:name b))
    (show-beside! b)
    (set-roots! b '("~/app/" ("My notes" . "~/linked") "~/app/sub" "~/notes"))
    (wait-shown b '("~/app" "~/app/sub" "~/app/a.txt" "~/notes" "~/notes/n.txt"))
    (check-equal? '("app" "sub" "a.txt" "My notes" "n.txt") (file-tree-test:labels b))
    (set-roots! b '("~/app/sub" "~/app"))
    (wait-shown b '("~/app" "~/app/sub" "~/app/a.txt"))))

(test "setting the option shows at once, in one tree alone or in every tree without a list of its own"
  (let ([own (file-tree:buffer "List")] [other (file-tree:buffer "Other")])
    (show-beside! other)
    (quiet!)
    (options:set! file-tree:roots '("~/loose"))
    (wait-shown other '("~/loose" "~/loose/two" "~/loose/one.txt"))
    (show-beside! own)
    (quiet!)
    (check-equal? '("~/app") (roots own))
    (options:unset! file-tree:roots)))

(test "a root that does not exist is shown, and opens to one failure that names it"
  (let ([b (file-tree:buffer "Gone")])
    (show-beside! b)
    (check-equal? '("Cannot read ~/gone: no such folder")
      (file-tree-test:awaited-messages 1 (lambda () (set-roots! b '("~/gone" "~/notes")) (wait-shown b '("~/gone" "~/notes" "~/notes/n.txt")))))
    (check-equal? '(("Cannot read ~/gone: no such folder") ("~/notes"))
      (list (messages (lambda ()
                        (guard (c [(message-condition? c) (report c)]) (ui:expand-tree-row! b (files-test:expand "~/gone")))
                        (quiet!)))
            (file-tree-test:open-folders b)))
    (make! "~/gone/back.txt")
    (ui:expand-tree-row! b (files-test:expand "~/gone"))
    (wait-shown b '("~/gone" "~/gone/back.txt" "~/notes" "~/notes/n.txt"))))

(test "a buffer that belongs to no folder does not turn the tree to a home folder that is a project"
  (make! "~/.git/")
  (let ([b (file-tree:buffer)])
    (show-beside! b)
    (file-tree-test:visit! "~/lib/l.txt")
    (wait-roots b '("~/lib"))
    (views:set-buffer! user scratch)
    (quiet!)
    (check-equal? '("~/lib") (file-tree:project-root user '("~/lib")))
    (check-equal? '("~/lib") (roots b)))
  (file-tree-test:delete! "~/.git"))

(define asked '())

(define (choose view roots)
  (set! asked (cons (list (buffers:name (views:buffer view)) (buffers:name (buffers:current)) (map file-tree-test:short roots)) asked))
  (if (eq? (views:buffer view) scratch) roots (list (path-parent (files:path (views:buffer view))))))

(define (take-asked!) (let ([a (reverse asked)]) (set! asked '()) a))

(test "a procedure is asked as the option is set, at g and when the user's window or its buffer changes, with that view current and the roots shown"
  (let ([b (file-tree:buffer "Asked")])
    (show-beside! b)
    (file-tree-test:visit! "~/app/a.txt")
    (set-roots! b choose)
    (wait-roots b '("~/app"))
    (check-equal? '(("a.txt" "a.txt" ("~"))) (map (lambda (a) (list (car a) (cadr a) (if (equal? (caddr a) '("~")) (caddr a) '("~")))) (take-asked!)))
    (file-tree-test:visit! "~/notes/n.txt")
    (wait-roots b '("~/notes"))
    (check-equal? '(("n.txt" "n.txt" ("~/app"))) (take-asked!))
    (test-user:press! "<right> <left>")
    (check-equal? '() (take-asked!))
    (layout:select! beside)
    (quiet!)
    (check-equal? '() (take-asked!))
    (test-user:press! "g")
    (check-equal? '(("n.txt" "n.txt" ("~/notes"))) (take-asked!))
    (layout:select! user)
    (quiet!)
    (check-equal? '() (take-asked!))))

(test "it is asked neither for a prompt, nor for a panel, nor for a view with a tree or without a buffer"
  (let ([prompt (spawn-task (lambda (restore) (guard (c [(cancelled? c) 'quit]) (views:with-view user (minibuffer:read "Name: ")))))])
    (quiet!)
    (check (not (eq? user (layout:selected-view))))
    (check-equal? '() (take-asked!))
    (test-user:press! "C-g")
    (quiet!)
    (check-equal? '() (take-asked!)))
  (let ([panel ((layout-tabs:display-in-side-tabs (layout:direction right) 40 '(columns 20) '((unsplittable . #t) (dedicated . #t)) '((strip . up)))
                (buffers:make "*panel*" "panel\n"))])
    (layout:select! panel)
    (quiet!)
    (check-equal? '() (take-asked!))
    (layout:delete-part! (layout:view-node panel)))
  (layout:select! user)
  (views:set-buffer! user (file-tree:buffer "List"))
  (quiet!)
  (check-equal? '() (take-asked!))
  (views:set-buffer! user scratch)
  (quiet!)
  (check-equal? '(("*nothing*" "*nothing*" ("~/notes"))) (take-asked!)))

(test "a procedure that raises, or returns no list of folders, is reported once and the roots stay"
  (let ([b (file-tree:buffer "Asked")])
    (define (failing-with choice)
      (messages
        (lambda ()
          (set-roots! b choice)
          (file-tree-test:visit! "~/app/a.txt")
          (file-tree-test:visit! "~/lib/l.txt"))))
    (check-equal? '("no idea") (failing-with (lambda (view roots) (error 'choose "no idea"))))
    (check-equal? '("~/notes") (roots b))
    (check-equal? '("the procedure returned what is not a list of folders") (failing-with (lambda (view roots) '(7))))
    (check-equal? '("~/notes") (roots b))))

(test "a value that is neither a procedure nor a list of folders is refused"
  (check-raises (lambda (c) #t) (options:set! file-tree:roots '(("name" . 7))))
  (check-raises (test-runner:raised-with 'file-tree:buffer "not a string") (file-tree:buffer 7)))
