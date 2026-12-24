#!tuna
(import (tuna) (test) (markdown) (buffers-test))

(define sample
  "# Title\n\nA *b* ~~c~~ `d`\nwrapped, then hard  \nbreak.\n\n```scheme extra\n(define x 1)\n```\n\n> quote\n\n- [ ] one\n- [x] two\n\n3. a\n4. b\n\n| a | b | c |\n|:-|:-:|-:|\n| 1 | 2 |\n\n---\n")

(test "every kind as datums: markers gone, a soft break a space, each line of text ending in a newline; list markers, task boxes and table lines are no text"
  (check-equal?
    '((rich-text:heading ((key . 0) (level . 1)) "Title\n")
      (rich-text:paragraph ((key . 1)) "A " (rich-text:emphasis () "b") " " (rich-text:strikethrough () "c") " " (rich-text:code () "d")
                           " wrapped, then hard\nbreak.\n")
      (rich-text:code-block ((key . 2) (language . "scheme")) "(define x 1)\n")
      (rich-text:quote ((key . 3)) (rich-text:paragraph ((key . 0)) "quote\n"))
      (rich-text:list ((key . 4) (tight . #t))
                      (rich-text:item ((key . 0) (task . unchecked)) (rich-text:paragraph ((key . 0)) "one\n"))
                      (rich-text:item ((key . 1) (task . checked)) (rich-text:paragraph ((key . 0)) "two\n")))
      (rich-text:list ((key . 5) (tight . #t))
                      (rich-text:item ((key . 0) (marker . "3.")) (rich-text:paragraph ((key . 0)) "a\n"))
                      (rich-text:item ((key . 1) (marker . "4.")) (rich-text:paragraph ((key . 0)) "b\n")))
      (rich-text:table ((key . 6) (columns . 3))
                       (rich-text:table-row ((key . 0)) (rich-text:table-cell ((key . 0) (header . #t) (align . left)) "a\n")
                                            (rich-text:table-cell ((key . 1) (header . #t) (align . center)) "b\n") (rich-text:table-cell ((key . 2) (header . #t) (align . right)) "c\n"))
                       (rich-text:table-row ((key . 1)) (rich-text:table-cell ((key . 0) (align . left)) "1\n")
                                            (rich-text:table-cell ((key . 1) (align . center)) "2\n") (rich-text:table-cell ((key . 2) (align . right)) "\n")))
      #(rich-text:rule ((key . 7))))
    (markdown:blocks sample)))

(test "images are links labelled by their description; other addresses, links in links, raw HTML and entities"
  (check-equal?
    '((rich-text:paragraph ((key . 0)) (rich-text:link ((href . "https://i.example/x.png")) "image") " "
                           (rich-text:link ((href . "https://i.example/y.png")) "a b") " " (rich-text:link ((href . "https://ci.example")) "badge") " "
                           (rich-text:link ((href . "https://z.example")) "see https://x.example now") " main js "
                           (rich-text:link ((href . "mailto:a@b.example")) "mailto:a@b.example") " <script>x</script> & ©\n"))
    (markdown:blocks
      "![](https://i.example/x.png) ![a *b*](https://i.example/y.png) [![badge](https://i.example/b.svg)](https://ci.example) [see https://x.example now](https://z.example) [main](src/main.ss) [js](javascript:alert(1)) <mailto:a@b.example> <script>x</script> &amp; &copy;")))

(test "the page's example of blocks"
  (check-equal? '((rich-text:paragraph ((key . 0)) "See " (rich-text:strong () "TSPL") ".\n")) (markdown:blocks "See **TSPL**.")))

(test "any thread may call either procedure"
  (let ([r #f])
    (join-task (fork-task (lambda (restore) (set! r (list (markdown:blocks "a") (markdown:unfinished-blocks "*a"))))))
    (check-equal? '(((rich-text:paragraph ((key . 0)) "a\n")) ((rich-text:paragraph ((key . 0)) (rich-text:emphasis () "a") "\n"))) r)))

(test "each procedure takes a string"
  (check-raises (buffers-test:raised-with? 'markdown:blocks "not a string" '(text)) (markdown:blocks 'text))
  (check-raises (buffers-test:raised-with? 'markdown:unfinished-blocks "not a string" '(#f)) (markdown:unfinished-blocks #f)))
