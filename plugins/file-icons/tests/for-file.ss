(import (tuna) (test) (tables) (auto-mode) (file-icons) (file-icons-test marks) (file-icons-test notes))

(define-syntax with-entries
  (syntax-rules ()
    [(_ ([name icon] ...) body1 body2 ...)
     (begin
       (tables:set! file-icons:names name icon) ...
       body1 body2 ...
       (tables:remove! file-icons:names name) ...)]))

(define (raised? who message)
  (lambda (c) (and (who-condition? c) (eq? who (condition-who c)) (equal? message (condition-message c)))))

(test "a name takes its entry's icon, else the icon of the mode it opens in, else file"
  (check-equal? '(noted notes-lang notes-lang file)
                (map file-icons:for-file '("index.note" "a.note" "Notefile" "a.unknown"))))

(test "the name may be a path, so a mode's rule that reads folders counts"
  (check-equal? '(noted notes-lang file) (map file-icons:for-file '("/p/index.note" "/p/.notes/config" "/p/config"))))

(test "the user's entry replaces a plugin's of the same name, and his removal leaves the file its mode's icon"
  (check-equal? 'noted (file-icons:for-file "replaced.note"))
  (tables:set! file-icons:names "replaced.note" 'shown)
  (check-equal? 'shown (file-icons:for-file "replaced.note"))
  (tables:remove! file-icons:names "replaced.note")
  (check-equal? 'notes-lang (file-icons:for-file "replaced.note")))

(test "an entry no loaded set draws gives way to the mode's icon"
  (with-entries (["a.note" 'nowhere] ["*.gone" 'nowhere])
    (check-equal? '(notes-lang file) (map file-icons:for-file '("a.note" "a.gone")))))

(test "a glob matches the last part, or with a / the end of the path, and an exact name beats it whoever set it"
  (with-entries (["*.note" 'short] ["drafts/*" 'long])
    (check-equal? '(short noted long file)
                  (map file-icons:for-file '("/p/a.note" "/p/index.note" "/p/drafts/x" "/p/drafts/x/y")))))

(test "of two globs the one with more characters that are not * or ? wins, whichever was set first"
  (with-entries (["*.txt" 'short] ["*.long.txt" 'long])
    (check-equal? '(short long) (map file-icons:for-file '("a.txt" "a.long.txt"))))
  (with-entries (["*.long.txt" 'long] ["*.txt" 'short])
    (check-equal? '(short long) (map file-icons:for-file '("a.txt" "a.long.txt")))))

(test "of two globs as long, the user's wins, then the one set first"
  (with-entries (["ab.no*" 'short] ["ab.n*e" 'long])
    (check-equal? 'noted (file-icons:for-file "xb.note"))
    (check-equal? 'short (file-icons:for-file "ab.nose")))
  (with-entries (["ab.not*" 'short])
    (check-equal? 'short (file-icons:for-file "ab.note"))))

(test "a name is looked up as written, then in lowercase"
  (check-equal? '(lower lower) (map file-icons:for-file '("LOWER.note" "lower.NOTE")))
  (with-entries (["Lower.note" 'shown] ["*.png" 'short])
    (check-equal? '(shown lower short) (map file-icons:for-file '("Lower.note" "LOWER.NOTE" "IMG.PNG")))))

(test "an exact name found in lowercase beats a glob that matches the name as written"
  (with-entries (["*.note" 'short])
    (check-equal? 'lower (file-icons:for-file "LOWER.note"))))

(test "odd names raise nothing and take file"
  (check-equal? '(file file file file file file file file)
                (map file-icons:for-file (list "" "." ".." "/" "src/" "été — 文件" "a." (make-string 5000 #\x)))))

(test "for-file checks its argument"
  (check-raises (raised? 'file-icons:for-file "not a string") (file-icons:for-file 'name)))
