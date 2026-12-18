(import (tuna) (test) (test-runner) (haml) (tables) (web) (icons) (icons-test glyphs) (icons-test more-glyphs) (icons-test pictures))

(define (raised? who message)
  (lambda (c) (and (who-condition? c) (eq? who (condition-who c)) (equal? message (condition-message c)))))

(define (drawn icon . fallback)
  (let ([h (apply icons:icon icon fallback)])
    (if (string? h) h (cadr (html->sxml h)))))

(define (drawn-by icon)
  (let ([h (icons:icon icon)])
    (and (html? h) (cadr (assq 'data-icon-set (cdadr (cadr (html->sxml h))))))))

(test "a set is its name, plugin:id, and defining it sets no rank, so it ranks 50"
  (check-equal? 'icons-test/glyphs:glyphs icons-test/glyphs:glyphs)
  (check-equal? 'icons-test/pictures:pictures icons-test/pictures:pictures)
  (check-equal? #f (tables:ref icons:ranks icons-test/glyphs:glyphs #f)))

(test "a name a stylesheet's set lists is drawn as an element naming the icon and the set, with the fallback inside"
  (check-equal? '(span (@ (data-icon "star") (data-icon-set "icons-test/glyphs:glyphs") (aria-hidden "true")) "*")
                (drawn 'star "*"))
  (check (icons:has? 'star)))

(test "a name no loaded set draws is the fallback alone"
  (check-equal? "?" (drawn 'nowhere "?"))
  (check-equal? "" (drawn 'nowhere))
  (check (not (icons:has? 'nowhere))))

(test "a name is drawn by the lowest-ranked set that has it, the first defined among equal ranks"
  (check-equal? "icons-test/glyphs:glyphs" (drawn-by 'close))
  (call-as-owner '(icons-test more-glyphs)
    (lambda () (tables:set! icons:ranks icons-test/more-glyphs:more-glyphs 40)))
  (check-equal? "icons-test/more-glyphs:more-glyphs" (drawn-by 'close))
  (check-equal? "icons-test/glyphs:glyphs" (drawn-by 'star)))

(test "a user's rank beats a plugin's, whichever was set last"
  (tables:set! icons:ranks icons-test/pictures:pictures 10)
  (call-as-owner '(icons-test pictures)
    (lambda () (tables:set! icons:ranks icons-test/pictures:pictures 90)))
  (check-equal? 10 (tables:ref icons:ranks icons-test/pictures:pictures))
  (check-equal? "icons-test/pictures:pictures" (drawn-by 'close))
  (tables:remove! icons:ranks icons-test/pictures:pictures)
  (check-equal? "icons-test/more-glyphs:more-glyphs" (drawn-by 'close)))

(test "a rank that is not a real number is reported once and counts as 50, and drawing goes on"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (tables:set! icons:ranks icons-test/glyphs:glyphs 'first)
                      (check-equal? "icons-test/more-glyphs:more-glyphs" (drawn-by 'close))
                      (check-equal? "icons-test/glyphs:glyphs" (drawn-by 'star))
                      (tables:set! icons:ranks icons-test/pictures:pictures 95)
                      (check-equal? "icons-test/glyphs:glyphs" (drawn-by 'star))))])
    (check-equal? '((icons:ranks "~s's rank ~s is not a real number, so it ranks 50" (icons-test/glyphs:glyphs first)))
                  (map (lambda (c) (list (condition-who c) (condition-message c) (condition-irritants c))) reported))
    (check (for-all warning? reported)))
  (tables:remove! icons:ranks icons-test/glyphs:glyphs)
  (tables:remove! icons:ranks icons-test/pictures:pictures))

(test "every SVG of a picture set's folder is an icon named by its file, and an alias draws another's picture"
  (check (for-all icons:has? '(close console toml shellscript)))
  (check (not (icons:has? 'toml_light)))
  (check (not (icons:has? 'notes)))
  (check-equal? (list "icons-test/pictures:pictures" (string-append "--icons-url:url(\"" (web:file-url icons-test/pictures:pictures "console.svg") "\")"))
                (let ([attributes (cdadr (drawn 'shellscript))])
                  (map (lambda (a) (cadr (assq a attributes))) '(data-icon-set style)))))

(test "a picture with a light picture names both, each served from the set's folder"
  (let ([style (cadr (assq 'style (cdadr (drawn 'toml))))]
        [url (lambda (file) (web:file-url icons-test/pictures:pictures file))])
    (check-equal? (string-append "--icons-url:url(\"" (url "toml.svg") "\");--icons-light-url:url(\"" (url "toml_light.svg") "\")")
                  style)
    (check-equal? (string-append (path-parent (module-file '(icons-test pictures))) "/pictures/toml_light.svg")
                  (web:file-path icons-test/pictures:pictures "toml_light.svg"))))

(test "a bad set is refused at the form, naming it"
  (check-equal? '("a set has a folder or a stylesheet, not both" "a folder or a stylesheet clause is required"
                  "a folder's names are its pictures' names; names goes with a stylesheet" "light and aliases go with a folder"
                  "a stylesheet's set needs a names clause" "clause given twice" "invalid clause")
    (map (lambda (name)
           (guard (c [(syntax-violation? c) (condition-message c)])
             (load-module! (list 'icons-test 'bad name))))
         '(both neither names-with-folder light-with-stylesheet no-names twice unknown)))
  (check-raises (raised? 'icons:define-set "no picture in the folder for the alias") (load-module! '(icons-test bad missing-alias)))
  (check-raises (raised? 'icons:define-set "not a string") (load-module! '(icons-test bad folder-number)))
  (check-equal? '(web:files)
    (map condition-who
         (test-runner:reports-during
           (lambda ()
             (check-raises (raised? 'web:file-path "no path inside its plugin's folder is in web:files under the name")
                           (load-module! '(icons-test bad outside))))))))

(test "icons:icon and icons:has? check their arguments"
  (check-raises (raised? 'icons:icon "not an icon's name") (icons:icon "close"))
  (check-raises (raised? 'icons:icon "not a string") (icons:icon 'close 'x))
  (check-raises (raised? 'icons:has? "not an icon's name") (icons:has? 42)))
