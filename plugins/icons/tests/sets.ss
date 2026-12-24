#!tuna
(import (tuna) (test) (test-runner) (haml) (tables) (web) (icons)
        (icons-test glyphs) (icons-test more-glyphs) (icons-test pictures) (icons-test more-pictures))

(define (raised? who message)
  (lambda (c) (and (who-condition? c) (eq? who (condition-who c)) (equal? message (condition-message c)))))

(define (element h) (cadr (html->sxml h)))

(define (attribute h name)
  (let ([a (assq name (cdadr (element h)))])
    (and a (cadr a))))

(define (drawn-by h) (and (html? h) (attribute h 'data-icon-set)))

(define (url set file) (string-append "url(\"" (web:file-url set file) "\")"))

(test "a set is its name, plugin:id, and defining it sets no rank, so it ranks 50"
  (check-equal? 'icons-test/glyphs:glyphs icons-test/glyphs:glyphs)
  (check-equal? 'icons-test/pictures:pictures icons-test/pictures:pictures)
  (check-equal? #f (tables:ref icons:ranks icons-test/glyphs:glyphs #f)))

(test "an interface icon is an element naming the icon and the set, marked where the set is monochrome, with the fallback inside"
  (check-equal? `(span (@ (data-icon "star") (data-icon-set "icons-test/glyphs:glyphs") (data-icon-monochrome "")
                          (style ,(string-append "--icons-url:" (url icons-test/glyphs:glyphs "star.svg"))) (aria-hidden "true"))
                   "*")
                (element (icons:icon 'star "*"))))

(test "a file icon keeps its colours, so it is not marked, and has no fallback"
  (check-equal? `(span (@ (data-icon "console") (data-icon-set "icons-test/pictures:pictures")
                          (style ,(string-append "--icons-url:" (url icons-test/pictures:pictures "console.svg"))) (aria-hidden "true")))
                (element (icons:file-icon 'console))))

(test "every SVG of a set's folder is an icon named by its file, and an alias draws another's picture"
  (check-equal? '(#t #t #t #f) (map icons:has? '(close star sun notes)))
  (check-equal? '(#t #t #t #t #f #f) (map icons:has-file-icon? '(close console toml shellscript toml_light notes)))
  (check-equal? (string-append "--icons-url:" (url icons-test/glyphs:glyphs "star.svg")) (attribute (icons:icon 'sun) 'style))
  (check-equal? (string-append "--icons-url:" (url icons-test/pictures:pictures "console.svg"))
                (attribute (icons:file-icon 'shellscript) 'style)))

(test "a picture with a light picture names both, each served from the set's folder"
  (check-equal? (string-append "--icons-url:" (url icons-test/pictures:pictures "toml.svg")
                               ";--icons-light-url:" (url icons-test/pictures:pictures "toml_light.svg"))
                (attribute (icons:file-icon 'toml) 'style))
  (check-equal? (string-append (path-parent (module-file '(icons-test pictures))) "/pictures/toml_light.svg")
                (web:file-path icons-test/pictures:pictures "toml_light.svg")))

(test "neither kind of set draws the other's icons, whatever its rank"
  (tables:set! icons:ranks icons-test/pictures:pictures 1)
  (check-equal? '("icons-test/glyphs:glyphs" "icons-test/pictures:pictures")
                (list (drawn-by (icons:icon 'close)) (drawn-by (icons:file-icon 'close))))
  (check-equal? '(#f #f) (list (icons:has? 'console) (icons:has-file-icon? 'star)))
  (check-equal? #f (icons:file-icon 'star))
  (tables:remove! icons:ranks icons-test/pictures:pictures))

(test "within a kind a name is drawn by the lowest-ranked set that has it, the first defined among equal ranks"
  (define (drawers) (list (drawn-by (icons:icon 'close)) (drawn-by (icons:file-icon 'close))))
  (check-equal? '("icons-test/glyphs:glyphs" "icons-test/pictures:pictures") (drawers))
  (call-as-owner '(icons-test more-glyphs)
    (lambda () (tables:set! icons:ranks icons-test/more-glyphs:more-glyphs 40)))
  (check-equal? '("icons-test/more-glyphs:more-glyphs" "icons-test/pictures:pictures") (drawers))
  (check-equal? "icons-test/glyphs:glyphs" (drawn-by (icons:icon 'star)))
  (tables:set! icons:ranks icons-test/more-pictures:more-pictures 40)
  (check-equal? '("icons-test/more-glyphs:more-glyphs" "icons-test/more-pictures:more-pictures") (drawers))
  (tables:remove! icons:ranks icons-test/more-pictures:more-pictures))

(test "a user's rank beats a plugin's, whichever was set last"
  (tables:set! icons:ranks icons-test/glyphs:glyphs 10)
  (call-as-owner '(icons-test glyphs)
    (lambda () (tables:set! icons:ranks icons-test/glyphs:glyphs 90)))
  (check-equal? 10 (tables:ref icons:ranks icons-test/glyphs:glyphs))
  (check-equal? "icons-test/glyphs:glyphs" (drawn-by (icons:icon 'close)))
  (tables:remove! icons:ranks icons-test/glyphs:glyphs)
  (check-equal? "icons-test/more-glyphs:more-glyphs" (drawn-by (icons:icon 'close))))

(define (shown c) (list (condition-who c) (condition-message c) (condition-irritants c)))

(test "a rank that is not a real number is reported once and counts as 50, and drawing goes on"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (tables:set! icons:ranks icons-test/glyphs:glyphs 'first)
                      (check-equal? "icons-test/more-glyphs:more-glyphs" (drawn-by (icons:icon 'close)))
                      (check-equal? "icons-test/glyphs:glyphs" (drawn-by (icons:icon 'star)))
                      (tables:set! icons:ranks icons-test/pictures:pictures 95)
                      (check-equal? "icons-test/glyphs:glyphs" (drawn-by (icons:icon 'star)))))])
    (check-equal? '((icons:ranks "~s's rank ~s is not a real number, so it ranks 50" (icons-test/glyphs:glyphs first)))
                  (map shown reported))
    (check (for-all warning? reported)))
  (tables:remove! icons:ranks icons-test/glyphs:glyphs)
  (tables:remove! icons:ranks icons-test/pictures:pictures))

(test "an interface name no loaded set has is its fallback alone, and is warned of once, by name; asking whether a set has it, and a file's name, are not"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (check-equal? '(#f #f #f) (list (icons:has? 'nowhere) (icons:has-file-icon? 'nowhere) (icons:file-icon 'nowhere)))
                      (check-equal? '("?" "" "!") (list (icons:icon 'nowhere "?") (icons:icon 'nowhere) (icons:icon 'elsewhere "!")))))])
    (check-equal? '((icons:icon "no loaded set of interface icons has ~s" (nowhere)) (icons:icon "no loaded set of interface icons has ~s" (elsewhere)))
                  (map shown reported))
    (check (for-all warning? reported))))

(test "a bad set is refused at the form, naming it"
  (check-equal? '("a set needs a for clause and a folder clause" "a set needs a for clause and a folder clause"
                  "a monochrome set takes no light clause" "clause given twice" "invalid clause" "invalid clause")
    (map (lambda (name)
           (guard (c [(syntax-violation? c) (condition-message c)])
             (load-module! (list 'icons-test 'bad name))))
         '(no-folder no-kind monochrome-and-light twice unknown other-kind)))
  (check-raises (raised? 'icons:define-set "no picture in the folder for the alias") (load-module! '(icons-test bad missing-alias)))
  (check-raises (raised? 'icons:define-set "not a string") (load-module! '(icons-test bad folder-number)))
  (check-equal? '(web:files)
    (map condition-who
         (test-runner:reports-during
           (lambda ()
             (check-raises (raised? 'web:file-path "no path inside its plugin's folder is in web:files under the name")
                           (load-module! '(icons-test bad outside))))))))

(test "the procedures that take an icon's name check it"
  (check-raises (raised? 'icons:icon "not an icon's name") (icons:icon "close"))
  (check-raises (raised? 'icons:icon "not a string") (icons:icon 'close 'x))
  (check-raises (raised? 'icons:file-icon "not an icon's name") (icons:file-icon "close"))
  (check-raises (raised? 'icons:has? "not an icon's name") (icons:has? 42))
  (check-raises (raised? 'icons:has-file-icon? "not an icon's name") (icons:has-file-icon? 42)))
