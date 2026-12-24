#!tuna
(import (tuna) (test) (haml) (tables) (web) (icons) (material-icons))

(define (drawn icon)
  (let ([h (icons:file-icon icon)])
    (and (html? h)
         (let ([attributes (cdadr (cadr (html->sxml h)))])
           (map (lambda (a) (let ([v (assq a attributes)]) (and v (cadr v)))) '(data-icon-set style))))))

(define (style . files)
  (let ([url (lambda (file) (string-append "url(\"" (web:file-url material-icons:material file) "\")"))])
    (if (null? (cdr files))
        (string-append "--icons-url:" (url (car files)))
        (string-append "--icons-url:" (url (car files)) ";--icons-light-url:" (url (cadr files))))))

(test "Material's set ranks 40, so its logo draws a name before a plugin's own"
  (check-equal? 40 (tables:ref icons:ranks material-icons:material))
  (check-equal? (list "material-icons:material" (style "python.svg")) (drawn 'python)))

(test "a language whose id differs from its picture's name takes the picture Material gives the language"
  (check-equal? (map (lambda (f) (list "material-icons:material" (style f))) '("console.svg" "database.svg" "document.svg" "react_ts.svg"))
                (map drawn '(shellscript sql plaintext typescriptreact))))

(test "makefile draws its own picture, not the settings picture upstream gives the language"
  (check-equal? (list "material-icons:material" (style "makefile.svg")) (drawn 'makefile)))

(test "toml and hcl name their light pictures"
  (check-equal? (list (list "material-icons:material" (style "toml.svg" "toml_light.svg"))
                      (list "material-icons:material" (style "hcl.svg" "hcl_light.svg")))
                (map drawn '(toml hcl))))

(test "a folder is drawn with folder-base, and a plain file is left to the interface's icons"
  (check-equal? (list "material-icons:material" (style "folder-base.svg")) (drawn 'folder))
  (check-equal? #f (drawn 'file)))

(test "each picture is a file of the theme's icons folder"
  (check (file-exists? (web:file-path material-icons:material "toml_light.svg")))
  (check-equal? "icons" (path-last (web:file-path material-icons:material))))
