#!tuna
(import (tuna) (test) (tables) (browse-url) (markdown))

;; A module's entry ranks below the configuration's, as a plugin's does,
;; where a test file's would rank above it.
(define plugin '(editing))

(test "a link or image whose address browse-url:openable? refuses is its label, with the label's spans"
  (check-equal?
    '((rich-text:paragraph ((key . 0)) (rich-text:emphasis () "a") " and b " (rich-text:emphasis () "c") " and x\n"))
    (markdown:blocks "[*a*](javascript:x) and ![b *c*](pic.png) and [x](http://%zz/)")))

(test "in a link's label, a refused image is its description's inlines and an image openable? accepts its plain text"
  (check-equal?
    '((rich-text:paragraph ((key . 0)) (rich-text:link ((href . "https://x.example")) "b " (rich-text:emphasis () "c") " d") " "
                           (rich-text:link ((href . "https://x.example")) "b c d") "\n"))
    (markdown:blocks "[![b *c*](pic.png) d](https://x.example) [![b *c*](https://i.example/p.png) d](https://x.example)")))

(test "a mailto image is a link, as openable? accepts its address"
  (check-equal? '((rich-text:paragraph ((key . 0)) (rich-text:link ((href . "mailto:a@b.example")) "m") "\n"))
                (markdown:blocks "![m](mailto:a@b.example)")))

(test "a scheme browse-url:handlers answers for is a link while its handler is there"
  (let ([text "[page](man:ls)"])
    (check-equal? '((rich-text:paragraph ((key . 0)) "page\n")) (markdown:blocks text))
    (call-as-owner plugin (lambda () (tables:set! browse-url:handlers "man" (lambda (address client) (void)))))
    (check-equal? '((rich-text:paragraph ((key . 0)) (rich-text:link ((href . "man:ls")) "page") "\n")) (markdown:blocks text))
    (call-as-owner plugin (lambda () (tables:remove! browse-url:handlers "man")))
    (check-equal? '((rich-text:paragraph ((key . 0)) "page\n")) (markdown:blocks text))))
