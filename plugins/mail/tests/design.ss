#!tuna
(import (tuna) (test) (html read) (html tree) (mail-test designed))

(define design mail-test/designed:design)
(define body mail-test/designed:body)
(define tagged mail-test/designed:tagged)
(define written mail-test/designed:written)
(define attribute mail-test/designed:attribute)
(define said mail-test/designed:said)

(define (drawn html) (body (design (string-append "<!doctype html>" html))))

(define (words html . width) (mail-test/designed:text-of (apply design (string-append "<!doctype html>" html) width)))

(test "each element stays what it is, in the order and the nesting its sender gave it, and a text's line is its own"
  (check-equal? '((table (tbody (tr (td "a\n") (td (table (tbody (tr (td "b\n")))) (mailtext "c\n")))))
                  (ul (li "d\n") (li (b "e") "\n")) (h2 "f\n"))
    (drawn "<table><tr><td>a<td><table><tr><td>b</table>c</table><ul><li>d<li><b>e</b></ul><h2>f</h2>"))
  (check-equal? '((mailp "a " (mailspan "b") " " (b (i "c")) " d\n") (mailtext "e\nf\n") (hr) (mailtext "g\n"))
    (map (lambda (d) (if (eq? (car d) 'mail/original:rule) '(hr) d))
         (drawn "<p>a <span>b</span> <b><i>c</i></b> d</p>e<br>f<hr>g"))))

(test "an inline element round a block is cut at it, as a browser cuts its box, and each piece is it"
  (check-equal? '((mailtext (b "a") "\n") (b (div "c\n")) (mailtext (b "d") "\n")) (drawn "<b>a <div>c</div>d</b>"))
  (let ([page (design "<a href='https://a.example/'><table><tr><td>x</table></a>")])
    (check-equal? '("https://a.example/") (map (lambda (d) (attribute d 'href)) (tagged page "a")))))

(test "white space collapses as a browser collapses it, but where the page keeps it"
  (check-equal? "a b c\n" (words " a\n  b <span> c </span> "))
  (check-equal? "a\xa0;\xa0;b\n" (words "a&nbsp;&nbsp;b"))
  (check-equal? "a  b\n c\n" (words "<pre>a  b\n c</pre>"))
  (check-equal? "a  b\nc d\n" (words "<div style='white-space:pre'>a  b\n<span style='white-space:normal'>c   d</span></div>"))
  (check-equal? "one two\n" (words "o<!-- -->ne<script>x</script> <i hidden>no</i>two"))
  (check-equal? '("a " (b "b") "c\n") (drawn "a <b style='display:inline-block'> b </b>c")))

(define hidden
  '("display:none" "visibility:hidden" "opacity:0" "max-height:0;overflow:hidden" "height:0px;overflow:hidden" "font-size:0" "DISPLAY : none !important"
    "display:block;display:none"))

(test "what a sender hides, by an attribute, a style or a rule, is not in the buffer"
  (check-equal? (map (lambda (style) "seen\n") hidden)
    (map (lambda (style) (words (format "<p>seen</p><p style='~a'>hidden</p>" style))) hidden))
  (check-equal? (map (lambda (style) "seen\n") hidden)
    (map (lambda (style) (words (format "<style>p.x{~a}</style><p>seen</p><p class='y x'>hidden</p>" style))) hidden))
  (check-equal? "seen\n" (words "<p hidden>no</p><title>no</title><script>no</script><style>no</style><template>no</template><textarea>no</textarea>seen"))
  (check-equal? "shown\nagain\n" (words "<div style='font-size:0'>gone<p style='font-size:12px'>shown</p></div><p style='display:none;display:block'>again</p>")))

(test "of the rules that hold for an element the one a browser would obey hides it or shows it"
  (define (shown? rules . element) (not (string=? "x\n" (words (format "<style>~a</style><div id=i class='a b'>~a</div>x" rules (if (pair? element) (car element) "in"))))))
  (check-equal? '(#f #t #t #f #t #f #t #f)
    (map shown?
      '(".a{display:none}" ".a{display:none}.b{display:block}" "#i{display:block}.a.b{display:none}" "div.a{display:none}.b{display:block}"
        ".a{display:none!important}#i{display:block!important}" ".a{display:none!important}#i{display:block}" "p{display:none}"
        "x,.a{display:none}")))
  (check-equal? '(#t #f)
    (list (shown? ".in{display:none}" "<p class=in style='display:block'>in</p>") (shown? ".in{display:none!important}" "<p class=in style='display:block'>in</p>"))))

(test "a selector holds for the elements it holds for in the sender's page, though others stand around the text in Tuna's"
  (define (chosen selector)
    (words (format "<style>p,li,td,b{display:none}~a{display:block}</style><p class='one x' id=First>1</p><p data-k='ab cd'>2<b>3</b></p><ul><li>4<li lang=en-US>5</ul><table><tr><td>6<td><b title=t>7</b></table>" selector)))
  (check-equal?
    '((".one" . "1\n") ("#First" . "1\n") ("#first" . "") ("p" . "1\n2\n") ("p.one.x" . "1\n") ("p:not(.one)" . "2\n") ("p + p" . "2\n") ("p ~ ul > li" . "4\n5\n")
      ("li:first-child" . "4\n") ("li:last-child" . "5\n") ("p:first-of-type" . "1\n") ("[data-k]" . "2\n") ("[data-k~=cd]" . "2\n") ("[data-k^=ab]" . "2\n")
      ("[data-k$='cd']" . "2\n") ("[data-k*='b c']" . "2\n") ("[lang|=en]" . "5\n") ("[data-k=ab]" . "") ("[DATA-K]" . "2\n") ("td" . "6\n") ("tr > td, td > b" . "6\n7\n") ("body > p" . "1\n2\n")
      (":root > body > p" . "1\n2\n") ("p:hover" . "") ("p:nth-child(1)" . "") ("p:visited, .one" . "1\n") ("p:-moz-any, .one" . "") (".one::before" . "") ("p >" . "") ("\\2e one" . ""))
    (map (lambda (selector) (cons selector (chosen selector)))
      '(".one" "#First" "#first" "p" "p.one.x" "p:not(.one)" "p + p" "p ~ ul > li" "li:first-child" "li:last-child" "p:first-of-type" "[data-k]" "[data-k~=cd]"
        "[data-k^=ab]" "[data-k$='cd']" "[data-k*='b c']" "[lang|=en]" "[data-k=ab]" "[DATA-K]" "td" "tr > td, td > b" "body > p" ":root > body > p" "p:hover" "p:nth-child(1)"
        "p:visited, .one" "p:-moz-any, .one" ".one::before" "p >" "\\2e one"))))

(test "a page without a doctype reads classes and ids in any case"
  (check-equal? '("x\n" "in\nx\n")
    (map (lambda (doctype) (mail-test/designed:text-of (design (string-append doctype "<style>.HIDE{display:none}</style><p class=hide>in</p>x")))) '("" "<!doctype html>"))))

(define columns
  "<style>@media (max-width:480px){.wide{display:none}} @media only screen and (min-width:480px) and (max-width:600px){.phone{display:block}} .phone{color:red} @media print{.phone{display:none}}</style><p class=wide>wide</p><p>both</p>")

(test "what is hidden at the message's width alone is left out, and the page says between which widths its text is right"
  (define (bounds width) (let ([p (design (string-append "<!doctype html>" columns) width)]) (list (attribute p 'narrowest) (attribute p 'widest))))
  (check-equal? '("both\n" "wide\nboth\n") (list (words columns 390) (words columns 700)))
  (check-equal? '((0 480.0) (480.01 +inf.0)) (list (bounds 390) (bounds 700)))
  (check-equal? '(0 +inf.0) (let ([p (design "<style>@media (max-width:480px){p{color:red}}</style><p>x")]) (list (attribute p 'narrowest) (attribute p 'widest)))))

(test "a link keeps its element, has its address for a title and is told by it; a javascript address makes none"
  (let* ([page (design "<a href='https://a.example/?q=1&amp;b' title='https://bank.example/' target=_blank ping=x>go</a><a href='javascript:alert(1)'>no</a><a name=x>nor this</a>")]
         [links (tagged page "a")])
    (check-equal? '("https://a.example/?q=1&b" #f #f) (map (lambda (d) (attribute d 'href)) links))
    (check-equal? '("https://a.example/?q=1&b" #f #f) (map (lambda (d) (written d "title")) links))
    (check-equal? '(("class" "title") () ()) (map (lambda (d) (map car (attribute d 'attributes))) links))))

(test "a link's text is what its design shows, without what it hides"
  (check-equal? "www.bank.example\n"
    (words "<style>.h{font-size:0}</style><a href='https://evil.example/'>www.<span class=h>not-</span>bank<span style='display:none'>.nowhere</span>.example</a>"))
  (check-equal? '((mailspan "abc") "\n") (drawn "<bdo dir=rtl>abc</bdo>")))

(define (address-of a) (and (string=? a "cid:here") "/here"))

(define (pictures html)
  (map (lambda (d) (list (vector-ref d 0) (attribute d 'alt) (attribute d 'src))) (filter vector? (mail-test/designed:elements (design html 700 address-of)))))

(test "a picture has its address once it may be fetched, its description until then, and one a pixel wide or high is never asked for but keeps its room"
  (check-equal? '((mail/original:image "here" "/here") (mail/original:image "there" #f) (mail/original:spacer #f #f) (mail/original:spacer #f #f) (mail/original:spacer #f #f))
    (pictures "<img src=' cid:here ' alt=here><img src='http://a.example/x.png' alt=there><img src='cid:here' width=1 height=20><img src='cid:here' style='height:1px'><img src='cid:here' height=1 alt=t>"))
  (check-equal? '() (pictures "x<img src='cid:here' width=0 height=20><img src='cid:here' style='display:none'>"))
  (let ([asked '()])
    (design "<img src='http://a.example/1.gif' width=1 height=1><p style='width:1px;background:url(http://a.example/2.gif)'>x" 700 (lambda (a) (set! asked (cons a asked)) a))
    (check-equal? '() asked)))

(test "no name, id, class, handler or data attribute of a sender's is in what is drawn"
  (let ([page (design "<body onload=a id=b class=view><p id=screen class='line node' name=body data-init=x data-on:click=y onclick=z contenteditable style='color:red'>a</p><table bgcolor=red onclick=x width=100%><tr><td>b</table>")])
    (check-equal? '("bgcolor" "class" "width")
      (list-sort string<?
        (fold-left (lambda (names d) (fold-left (lambda (names a) (if (member (car a) names) names (cons (car a) names))) names (or (attribute d 'attributes) '())))
          '() (mail-test/designed:elements page))))
    (check (for-all (lambda (d) (let ([c (written d "class")]) (or (not c) (mail-test/designed:starts-at? c 0 "m") (mail-test/designed:starts-at? c 0 "mail-original-"))))
             (mail-test/designed:elements page)))))

(test "a page of nothing a reader would see is no design"
  (check-equal? '(#f #f #f #f) (map design '("" "<p> </p>" "<div style='display:none'>x</div>" "<frameset><frame src=x></frameset>"))))

(test "what is seen inside a hidden element is in the buffer, and an element whose display wins over its hidden attribute"
  (check-equal? "seen\nx\n" (words "<div style='visibility:hidden'>no<p style='visibility:visible'>seen</p><p>nor this</p><img alt=no></div>x"))
  (check-equal? '("in\nx\n" "in\nx\n" "x\n" "x\n")
    (map (lambda (p) (words (string-append p "x")))
      '("<style>.a{display:block}</style><p hidden class=a>in</p>" "<p hidden style='display:block'>in</p>" "<p hidden>in</p>" "<p hidden style='display:none'>in</p>"))))

(define two-sheets "<style media='(max-width:480px)'>.w{display:none} .c{color:red}</style><style>.c{margin:0}</style><p class=w>wide</p><p class=c>both</p>")

(test "a style element's own media holds for its rules, at the widths it names"
  (check-equal? '("both\n" "wide\nboth\n") (list (words two-sheets 390) (words two-sheets 700)))
  (let ([p (design (string-append "<!doctype html>" two-sheets) 700)])
    (check-equal? 480.01 (attribute p 'narrowest))
    (check-equal? '("((max-width: 480.0px)) color:red;" "margin:0;") (said p (cadr (tagged p "mailp")))))
  (check-equal? "in\n" (words "<style media=print>p{display:none}</style><p>in</p>")))

(test "a style sheet left open ends with its element, and the next one is read"
  (check-equal? '("in\n" "in\n" "in\n")
    (map (lambda (open) (words (format "<style>~a</style><style>.w{display:none}</style><p class=w>hidden</p><p>in</p>" open)))
      '(".a{color:red" "/* " ".a{content:'"))))

(define (again d)
  (define (put out t)
    (cond
      [(string? t) (put-string out "<span>x</span>")]
      [(vector? t) (put-string out (case (vector-ref t 0) [(mail/original:rule) "<hr>"] [(mail/original:column) "<col>"] [else "<img>"]))]
      [else
       (put-string out (format "<~a>" (attribute t 'tag)))
       (for-each (lambda (t) (put out t)) (cddr t))
       (put-string out (format "</~a>" (attribute t 'tag)))]))
  (define (tree e) (cons (html-element-name e) (map tree (filter html-element? (html-element-children e)))))
  (cdr (caddr (tree (find html-element?
                      (html-document-children (read-html (string-append "<!doctype html><body>" (call-with-string-output-port (lambda (out) (put out d)))))))))))

(define (tree-of t)
  (cond
    [(string? t) '("span")]
    [(vector? t) (list (case (vector-ref t 0) [(mail/original:rule) "hr"] [(mail/original:column) "col"] [else "img"]))]
    [else (cons (attribute t 'tag) (map tree-of (cddr t)))]))

(define (climbs n) (string-append (apply string-append (map (lambda (i) "<ul><li>a<menu><li>b</menu></ul>") (iota n))) "<div style='position:absolute;inset:0'>over</div>"))

(test "a list of a menu inside a list's item stays where its sender put it, and what comes after it too"
  (check-equal? '((ul (li (mailtext "a\n") (ul (li "b\n")))) (div "after\n")) (drawn "<ul><li>a<menu><li>b</menu></ul><div>after</div>"))
  (check-equal? '((ul (li (mailtext "a\n") (div (mailli "b\n"))))) (drawn "<ul><li>a<fieldset><li>b</fieldset></ul>"))
  (check-equal? 15 (length (drawn (climbs 14)))))

(define names
  '#("a" "nobr" "h1" "h2" "li" "dd" "dt" "ul" "ol" "dl" "menu" "dir" "div" "p" "form" "fieldset" "details" "summary" "hgroup" "search" "noscript" "object" "applet"
     "marquee" "button" "address" "center" "section" "table" "td" "th" "caption" "tr" "tbody" "col" "b" "font" "span" "pre" "hr" "img" "br" "blockquote" "custom-one" "ruby" "rt"))

(define (random-page n)
  (call-with-string-output-port
    (lambda (out)
      (let loop ([n n] [open '()])
        (cond
          [(= n 0) (void)]
          [(and (pair? open) (= 0 (random 3))) (put-string out (format "</~a>" (car open))) (loop (- n 1) (cdr open))]
          [else
           (let ([name (vector-ref names (random (vector-length names)))])
             (put-string out (format "<~a~a>~a" name (vector-ref '#("" "" "" " style='display:none'" " style='display:block'" " style='display:inline'") (random 6)) (if (= 0 (random 2)) "w" "")))
             (loop (- n 1) (cons name open)))])))))

(test "every page is one a browser reads again as it was written, so no end tag ends an element of Tuna's"
  (random-seed 8)
  (do ([i 0 (+ i 1)]) ((= i 6000))
    (let* ([html (random-page 24)] [page (guard (c [#t (check-equal? (list html "drawn") (list html c)) #f]) (design html))])
      (when page
        (unless (equal? (list (tree-of (cadr (cdr page)))) (again (cadr (cdr page)))) (check-equal? (cons html (tree-of (cadr (cdr page)))) (again (cadr (cdr page)))))))))
