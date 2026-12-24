#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (buffers) (document) (views) (layout) (keys) (modes)
        (files) (auto-mode) (editing) (markdown) (markdown anchors) (markdown-test source) (files-test))

(define (view) (layout:selected-view))

(define (home path) (string-append (getenv "HOME") "/" path))

(define png #vu8(137 80 78 71 13 10 26 10))

(define (media type name bytes) (editing:make-media type name (bytevector-length bytes) (lambda () bytes)))

(define asked '())
(define answers '())

(define (answer! question . rest)
  (set! asked (cons (cons question rest) asked))
  (when (null? answers) (error 'answer! "no answer left for" question))
  (let ([a (car answers)]) (set! answers (cdr answers)) a))

(options:set! ask:file-name-reader
  (case-lambda
    [(question) (answer! question)]
    [(question folder) (answer! question folder)]
    [(question folder initial) (answer! question folder initial)]))

(options:set! ask:line-reader (lambda (question default) (answer! question default)))

(define (visit! path text)
  (files-test:write-text! path text)
  (let ([b (files:visit (home path))])
    (views:set-buffer! (view) b)
    (views:set-point! (view) (document:position (buffers:document b) (string-length text) (document:unit characters)))
    (markdown-test/source:settled b)
    (test-user:settle)
    b))

(define (scratch! text)
  (let ([b (markdown-test/source:markdown-buffer "*notes*" text)])
    (views:set-buffer! (view) b)
    (test-user:settle)
    b))

(define (paste! media-list given)
  (set! asked '())
  (set! answers given)
  (let ([reports (test-runner:reports-during
                   (lambda () (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste-media media-list))))])
    (test-user:settle)
    (list (test-user:text) (reverse asked) (map condition-message reports))))

(define (with-options settings thunk)
  (for-each (lambda (s) (options:set! (car s) (cdr s))) settings)
  (let ([result (thunk)])
    (for-each (lambda (s) (options:unset! (car s))) settings)
    result))

(define (exists? path) (files-test:exists? path))

(test "a pasted PNG asks markdown-mode's questions, offering VS Code's name in the file's folder, writes it and links it at point"
  (files-test:folder! "~/notes")
  (visit! "notes/a.md" "See ")
  (check-equal?
    (list "See ![shot](image.png)|" (list (list "Insert filename for image: " (home "notes/") "image.png") (list "Link text: " #f)) '())
    (paste! (list (media "image/png" "image.png" png)) (list "image.png" "shot")))
  (check-equal? png (files-test:read-bytes "~/notes/image.png")))

(test "a taken name is offered numbered as VS Code numbers it; an answer naming a file that exists is asked again, and that file is kept"
  (files-test:folder! "~/taken")
  (files-test:write-text! "~/taken/image.png" "old")
  (visit! "taken/a.md" "")
  (check-equal?
    (list "![](image-2.png)|"
          (list (list "Insert filename for image: " (home "taken/") "image-1.png")
                (list "image.png exists; Insert filename for image: " (home "taken/") "image-1.png")
                (list "Link text: " #f))
          '())
    (paste! (list (media "image/png" "image.png" png)) (list "image.png" "image-2.png" "")))
  (check-equal? "old" (files-test:read-text "~/taken/image.png")))

(test "in a buffer with no file the name question starts in its folder; with asking off the folder is asked"
  (files-test:folder! "~/loose")
  (scratch! "")
  (let ([folder (files:directory (views:buffer (view)))])
    (check-equal?
      (list "![](loose/shot.png)|" (list (list "Insert filename for image: " folder "image.png") (list "Link text: " #f)) '())
      (paste! (list (media "image/png" "image.png" png)) (list (home "loose/shot.png") "")))
    (scratch! "")
    (check-equal?
      (list "![](loose/image.png)|" (list (list "Folder for pasted files: " folder)) '())
      (with-options (list (cons markdown:ask-media-name? #f))
        (lambda () (paste! (list (media "image/png" "image.png" png)) (list (home "loose/"))))))))

(test "with asking off the offered name is written: an image's text is empty, another file's text is its name"
  (files-test:folder! "~/quiet")
  (visit! "quiet/a.md" "")
  (check-equal? (list "![](image.png) [report.pdf](report.pdf)|" '() '())
    (with-options (list (cons markdown:ask-media-name? #f))
      (lambda ()
        (paste! (list (media "image/png" "image.png" png) (media "application/pdf" "report.pdf" #vu8(37 80)))
                '()))))
  (check (exists? "~/quiet/report.pdf")))

(test "media-folder puts files in a folder relative to the file, made when missing, and the link names the folder as configured"
  (files-test:folder! "~/docs")
  (files-test:folder! "~/real")
  (files-test:symlink! "~/real" "~/docs/img")
  (visit! "docs/a.md" "")
  (check-equal? (list "![](images/image.png)|" '() '())
    (with-options (list (cons markdown:ask-media-name? #f) (cons markdown:media-folder "images"))
      (lambda () (paste! (list (media "image/png" "image.png" png)) '()))))
  (check (exists? "~/docs/images/image.png"))
  (check-equal? (list "![](images/image.png)![](../shared/image.png)|" '() '())
    (with-options (list (cons markdown:ask-media-name? #f) (cons markdown:media-folder "../shared"))
      (lambda () (paste! (list (media "image/png" "image.png" png)) '()))))
  (check (exists? "~/shared/image.png"))
  (check-equal? (list "![](images/image.png)![](../shared/image.png)![](img/image.png)|" '() '())
    (with-options (list (cons markdown:ask-media-name? #f) (cons markdown:media-folder "img"))
      (lambda () (paste! (list (media "image/png" "image.png" png)) '()))))
  (check (exists? "~/real/image.png")))

(test "names: unsafe characters are replaced, white space puts the destination in <>, an image takes its type's extension, other files keep theirs"
  (files-test:folder! "~/names")
  (visit! "names/a.md" "")
  (with-options (list (cons markdown:ask-media-name? #f))
    (lambda ()
      (check-equal? "![](a_b.png)|" (car (paste! (list (media "image/png" "a:b.png" png)) '())))
      (check-equal? "![](a_b.png)![](<my shot.png>)|" (car (paste! (list (media "image/png" "my shot.png" png)) '())))
      (check-equal? "![](a_b.png)![](<my shot.png>)![](photo.jpeg)|" (car (paste! (list (media "image/jpeg" "photo" png)) '())))
      (check-equal? "![](a_b.png)![](<my shot.png>)![](photo.jpeg)![](pic.jpg)|" (car (paste! (list (media "image/jpeg" "pic.jpg" png)) '())))
      (check-equal? "![](a_b.png)![](<my shot.png>)![](photo.jpeg)![](pic.jpg)[notes.txt](notes.txt)|"
        (car (paste! (list (media "text/plain" "notes.txt" #vu8(65))) '())))
      (check-equal? "![](a_b.png)![](<my shot.png>)![](photo.jpeg)![](pic.jpg)[notes.txt](notes.txt)[Makefile](Makefile)|"
        (car (paste! (list (media "" "Makefile" #vu8(65))) '())))))
  (check (exists? "~/names/Makefile")))

(test "an answer with another extension than an image's type takes the type's, as markdown-mode does; a non-image's empty text is its name"
  (files-test:folder! "~/typed")
  (visit! "typed/a.md" "")
  (check-equal? "![x](a.png)|" (car (paste! (list (media "image/png" "image.png" png)) (list "a.jpg" "x"))))
  (check-equal? "![x](a.png)[r.pdf](r.pdf)|" (car (paste! (list (media "application/pdf" "r.pdf" #vu8(1))) (list "r.pdf" ""))))
  (check-equal? (list "Insert filename for file: " (home "typed/") "r-1.pdf")
    (car (cadr (paste! (list (media "application/pdf" "r.pdf" #vu8(1))) (list "r-1.pdf" "")))))
  (check-equal? (list "Link text (default r-1.pdf): " "r-1.pdf") (car asked)))

(test "two files go in with one space between, and one undo takes both out"
  (files-test:folder! "~/two")
  (visit! "two/a.md" "x")
  (check-equal? "x![](image.png) ![](image-1.png)|"
    (with-options (list (cons markdown:ask-media-name? #f))
      (lambda () (car (paste! (list (media "image/png" "image.png" png) (media "image/png" "image.png" png)) '())))))
  (test-user:press! "C-/")
  (check-equal? "x|" (test-user:text)))

(test "a read-only Markdown buffer asks nothing and writes nothing"
  (files-test:folder! "~/locked")
  (let ([b (visit! "locked/a.md" "x")])
    (buffers:set-read-only! b #t)
    (let ([result (paste! (list (media "image/png" "image.png" png)) (list "image.png" ""))])
      (check-equal? (list "x|" '()) (list (car result) (cadr result)))
      (check-equal? 1 (length (caddr result))))
    (check-equal? '("a.md") (files-test:folder-files "~/locked"))))

(define (destinations text)
  (let loop ([i 0] [found '()])
    (let ([open (let search ([j i]) (and (< (+ j 1) (string-length text)) (if (string=? "](" (substring text j (+ j 2))) j (search (+ j 1)))))])
      (if (not open)
          (reverse found)
          (let* ([start (+ open 2)]
                 [end (let search ([j start] [angle? (char=? #\< (string-ref text start))])
                        (if (and (char=? (string-ref text j) (if angle? #\> #\))) (> j start)) j (search (+ j 1) angle?)))]
                 [whole (substring text start (if (char=? #\< (string-ref text start)) (+ end 1) end))]
                 [address (if (char=? #\< (string-ref whole 0)) (substring whole 1 (- (string-length whole) 1)) whole)])
            (loop end (cons address found)))))))

(test "each inserted destination, read as markdown reads a link, names the file written, whatever its name holds"
  (files-test:folder! "~/round")
  (let ([b (visit! "round/a.md" "")]
        [names '("my shot.png" "Invoice #3.pdf" "a#b (1).png" "x%20y.png" "what?.png" "c:d.png")])
    (with-options (list (cons markdown:ask-media-name? #f) (cons markdown:media-folder "../round-files"))
      (lambda ()
        (paste! (map (lambda (name) (media (if (string=? "pdf" (path-extension name)) "application/pdf" "image/png") name png)) names)
                '())))
    (let ([written (map (lambda (name) (string-append (home "round-files/") name))
                        (list "my shot.png" "Invoice #3.pdf" "a#b (1).png" "x%20y.png" "what_.png" "c_d.png"))])
      (check-equal? (map (lambda (path) png) written) (map files-test:read-bytes written))
      (check-equal? (map (lambda (path) (list 'file path #f)) written)
        (map (lambda (address)
               (let-values ([(kind path fragment) (address-parts address)])
                 (list kind (files:expanded-path path (files:directory b)) fragment)))
             (destinations (test-user:text)))))))

(test "the bytes are fetched before a folder is made, so a failed transfer leaves no folder"
  (files-test:folder! "~/failing")
  (visit! "failing/a.md" "")
  (with-options (list (cons markdown:ask-media-name? #f) (cons markdown:media-folder "images"))
    (lambda ()
      (check-equal? '("the page did not send it")
        (caddr (paste! (list (editing:make-media "image/png" "image.png" 8 (lambda () (error 'test "the page did not send it")))) '())))))
  (check-equal? '("a.md") (files-test:folder-files "~/failing")))

(test "a link goes into the buffer the paste was for though the view shows another when the questions end"
  (files-test:folder! "~/moved")
  (let ([b (visit! "moved/a.md" "x")] [other (buffers:make "*other*" "")])
    (options:set! ask:line-reader
      (lambda (question default) (views:set-buffer! (view) other) ""))
    (paste! (list (media "image/png" "image.png" png)) (list "image.png"))
    (options:set! ask:line-reader (lambda (question default) (answer! question default)))
    (check (eq? other (views:buffer (view))))
    (check-equal? "x![](image.png)" (document:text (buffers:document b)))
    (check (files-test:exists? "~/moved/image.png"))))

(test "a folder whose name holds ? and : is linked with them escaped, and read back whole"
  (files-test:folder! "~/odd")
  (let ([b (visit! "odd/a.md" "")])
    (with-options (list (cons markdown:ask-media-name? #f) (cons markdown:media-folder "q?x:y"))
      (lambda () (paste! (list (media "image/png" "image.png" png)) '())))
    (check-equal? "![](q%3Fx%3Ay/image.png)|" (test-user:text))
    (let-values ([(kind path fragment) (address-parts "q%3Fx%3Ay/image.png")])
      (check-equal? (list 'file (home "odd/q?x:y/image.png") #f) (list kind (files:expanded-path path (files:directory b)) fragment)))
    (check-equal? png (files-test:read-bytes "~/odd/q?x:y/image.png"))))

(test "a paste whose second file fails keeps the first file's link, which one undo takes out"
  (files-test:folder! "~/half")
  (visit! "half/a.md" "See ")
  (check-equal? (list "See ![x](image.png)|" '("the page did not send it"))
    (let ([result (paste! (list (media "image/png" "image.png" png)
                                (editing:make-media "image/png" "image.png" 8 (lambda () (error 'test "the page did not send it"))))
                          (list "image.png" "x" "image-1.png" ""))])
      (list (car result) (caddr result))))
  (check (files-test:exists? "~/half/image.png"))
  (check (not (files-test:exists? "~/half/image-1.png")))
  (test-user:press! "C-/")
  (check-equal? "See |" (test-user:text)))
