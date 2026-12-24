#!tuna
(import (tuna) (test) (tables) (file-icons) (file-icons-test marks) (file-icons-test notes))

(define (raised? who message)
  (lambda (c) (and (who-condition? c) (eq? who (condition-who c)) (equal? message (condition-message c)))))

(define (closed name) (file-icons:for-folder name #f))
(define (open name) (file-icons:for-folder name #t))

(test "a closed folder takes folder-NAME when a loaded set draws it, else folder"
  (check-equal? '(folder-src folder) (map closed '("src" "other"))))

(test "where no set draws an open folder, an open one keeps the picture it has closed"
  (check-equal? '(folder-src folder) (map open '("src" "other"))))

(test "a name is looked up as written, then in lowercase, and may be a path or end in a slash"
  (check-equal? '(folder-src folder-src folder-src folder-src) (map closed '("SRC" "/p/src" "src/" "/p/Src//"))))

(define-syntax with-entries
  (syntax-rules ()
    [(_ ([name icon] ...) body1 body2 ...)
     (begin
       (tables:set! file-icons:folder-names name icon) ...
       body1 body2 ...
       (tables:remove! file-icons:folder-names name) ...)]))

(test "a folder's entry comes before folder-NAME, and an entry no loaded set draws gives way to it"
  (check-equal? '(folder-crate folder-crate) (list (closed "store") (closed "/p/Store/")))
  (with-entries (["src" 'folder-chest])
    (check-equal? '(folder-chest folder-chest) (list (closed "src") (open "src"))))
  (with-entries (["src" 'nowhere] ["other" 'nowhere])
    (check-equal? '(folder-src folder folder-src folder) (list (closed "src") (closed "other") (open "src") (open "other")))))

(test "the user's entry replaces a plugin's of the same name, and his removal leaves the folder without one"
  (tables:set! file-icons:folder-names "replaced" 'folder-chest)
  (check-equal? 'folder-chest (closed "replaced"))
  (tables:remove! file-icons:folder-names "replaced")
  (check-equal? 'folder (closed "replaced")))

(test "a folder's glob matches the last part, or with a / the end of the path; an exact name beats it, and the longer of two globs wins"
  (with-entries (["*store" 'folder-chest] ["deep/box" 'folder-src] ["*ox" 'folder-chest])
    (check-equal? '(folder-chest folder-crate folder-src folder-chest)
                  (map closed '("/p/old-store" "/p/store" "/p/deep/box/" "/p/box")))))

(test "odd names raise nothing and take folder"
  (let ([names (list "" "." ".." "/" "été 文件" "a b" "note.d" (make-string 5000 #\x))])
    (check-equal? (map (lambda (name) 'folder) names) (map closed names))
    (check-equal? (map (lambda (name) 'folder) names) (map open names))))

(test "for-folder checks its name"
  (check-raises (raised? 'file-icons:for-folder "not a string") (file-icons:for-folder 'src #f)))
