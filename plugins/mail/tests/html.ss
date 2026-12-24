#!tuna
(import (tuna) (test) (mail html))

(define asked '())

(define (picture address)
  (set! asked (cons address asked))
  (and (string=? address "cid:here") "/here"))

(define (blocks html) (html->blocks html picture link-address))

(define (failure html) (guard (c [(too-much-condition? c) (condition-message c)]) (blocks html) 'shown))

;; A datum less its attributes that say only where it stands and how it
;; is spaced.
(define (bare d)
  (define (kept attributes) (remp (lambda (a) (memq (car a) '(key tight title))) attributes))
  (cond
    [(string? d) d]
    [(vector? d) (vector (vector-ref d 0) (kept (vector-ref d 1)))]
    [else (cons* (car d) (kept (cadr d)) (map bare (cddr d)))]))

(define (shape html) (map bare (blocks html)))

(define (inline html)
  (let ([found (shape html)])
    (check-equal? 1 (length found))
    (let* ([content (reverse (cddr (car found)))] [last (car content)] [text (substring last 0 (- (string-length last) 1))])
      (reverse (if (string=? text "") (cdr content) (cons text (cdr content)))))))

(define (paragraph . content) (cons* 'rich-text:paragraph '() content))

(define (repeat n s) (apply string-append (map (lambda (i) s) (iota n))))

(define (tight-lines blocks) (map (lambda (d) (list (and (assq 'tight (cadr d)) #t) (caddr d))) blocks))

(test "each way of writing a style is that style, whatever it is nested in, and one that takes it off wins"
  (check-equal? '((rich-text:strong () "a") (rich-text:emphasis () "b") (rich-text:underline () "c") (rich-text:strikethrough () "d") (rich-text:code () "e"))
    (inline "<b>a</b><i>b</i><u>c</u><s>d</s><tt>e</tt>"))
  (check-equal? '((rich-text:strong () "a") (rich-text:emphasis () "b") (rich-text:underline () "c") (rich-text:strikethrough () "d"))
    (inline "<span style='font-weight:700'>a</span><span style='font-style: italic'>b</span><span style='text-decoration:underline'>c</span><span style='text-decoration:line-through'>d</span>"))
  (check-equal? '((rich-text:strong () "a ") "b") (inline "<b>a <span style='font-weight:normal'>b</span></b>")))

(test "a style over many elements is one node over each stretch that has it, not one node an element"
  (check-equal? '((rich-text:strong () "abc")) (inline "<b><b>a</b><b>b</b></b><b>c</b>")))

(test "a long stretch of one style is cut into nodes of 1,000 characters, which the page can draw apart"
  (let ([nodes (inline (string-append "<b>" (make-string 2500 #\a) "</b>"))])
    (check-equal? '(1000 1000 500) (map (lambda (d) (string-length (caddr d))) nodes)))
  (let ([nodes (inline (string-append "<a href='https://a.example/'>x<i>" (make-string 1500 #\b) "</i></a>"))])
    (check-equal? '(1000 501)
      (map (lambda (d) (let count ([d d]) (if (string? d) (string-length d) (fold-left + 0 (map count (cddr d)))))) nodes))
    (check (for-all (lambda (d) (equal? '((href . "https://a.example/")) (cadr d))) nodes))))

(test "white space collapses as a browser collapses it, and a no-break space is a space a search can find"
  (check-equal? '("a b c d") (inline " a\n  b <span> c</span>&nbsp;d "))
  (check-equal? (list (paragraph "a\nb\n")) (shape "a<br> b")))

(test "a blank line is space after the block before it, and a div is a line with none"
  (check-equal? '((#f "one\n") (#t "two\n") (#t "three\n")) (tight-lines (blocks "one<br><br>two<div>three</div>")))
  (check-equal? '((#f "one\n") (#t "two\n") (#t "three\n")) (tight-lines (blocks "<p>one</p><p style='margin:0'>two</p>three"))))

(test "headings, rules, lists, quotes and preformatted text are those"
  (check-equal? '((rich-text:heading ((level . 2)) "Title\n") #(rich-text:rule ())
                  (rich-text:list () (rich-text:item () (rich-text:paragraph () "one\n"))
                    (rich-text:item () (rich-text:paragraph () "two\n")
                      (rich-text:list () (rich-text:item ((marker . "7.")) (rich-text:paragraph () "seven\n"))
                        (rich-text:item ((marker . "8.")) (rich-text:paragraph () "eight\n")))))
                  (rich-text:code-block () "x\n  y  z\n")
                  (rich-text:quote () (rich-text:paragraph () "said\n")))
    (shape "<h2><b>Title</b></h2><hr><ul><li>one<li>two<ol start=7><li>seven<li>eight</ol></ul><pre>x\n  y  z\n\n</pre><blockquote>said</blockquote>")))

(test "a link in preformatted text is a link, and what is hidden in it is not shown"
  (check-equal? '((rich-text:code-block () "see " (rich-text:link ((href . "https://a.example/")) "here") "\n"))
    (shape "<pre>see <a href='https://a.example/'>here</a><span style='display:none'>secret</span><script>x</script></pre>")))

(test "a quotation a mail program made is marked cited, and one made by hand is not"
  (check-equal? '(((cited . #t)) ((cited . #t)) ())
    (map cadr
      (filter (lambda (d) (eq? (car d) 'rich-text:quote))
        (shape "<blockquote type=cite>a</blockquote><div class='x gmail_quote'>On Monday:<blockquote>b</blockquote></div><blockquote style='margin:0 40px'>c</blockquote>")))))

(test "centred and right-aligned blocks are those, inherited from around them"
  (check-equal? '(((align . center)) ((align . center)) ((align . right)) ())
    (map cadr (shape "<center>a<div>b</div></center><p align=right>c</p><div style='text-align:center'><p style='text-align:left'>d</p></div>"))))

(test "what the sender hides, and what is no text, is not shown"
  (check-equal? (list (paragraph "seen\n"))
    (shape (string-append "<head><title>t</title><style>x</style></head><script>x</script><svg><text>x</text></svg><iframe>x</iframe>"
             "<div style='display:none'>x</div><p hidden>x</p><span style='visibility:hidden'>x</span><i style='opacity:0'>x</i>"
             "<div style='max-height:0px;overflow:hidden'>x</div><form><input value=x><select><option>x</select><textarea>x</textarea></form>seen<!-- x -->")))
  (check-equal? '() (blocks "<div><br></div><p> &nbsp; </p>"))
  (check-equal? '() (blocks "")))

(test "a table of data is a grid, its heading cells, its spans over the columns kept and its alignment with it"
  (check-equal? '((rich-text:table ((columns . 3))
                    (rich-text:table-row () (rich-text:table-cell ((header . #t)) "Item\n") (rich-text:table-cell ((header . #t)) "Qty\n") (rich-text:table-cell ((header . #t)) "Price\n"))
                    (rich-text:table-row () (rich-text:table-cell () "Tuna\n") (rich-text:table-cell ((align . right)) "2\n") (rich-text:table-cell () "$4\n"))
                    (rich-text:table-row () (rich-text:table-cell ((colspan . 2)) "Total\n") (rich-text:table-cell () "$4\n"))))
    (shape "<table><tr><th>Item<th width=9><th>Qty<th>Price<tr><td>Tuna<td><td align=right>2<td>$4<tr><td colspan=3>Total<td>$4</table>")))

(test "a cell under one that spans rows is empty, and the grid keeps its columns"
  (check-equal? '(("a\n" "b\n") ("\n" "c\n") ("d\n" "e\n"))
    (map (lambda (row) (map (lambda (cell) (car (reverse cell))) (cddr row)))
         (cddr (car (shape "<table><tr><td rowspan=2>a<td>b<tr><td>c<tr><td>d<td>e</table>")))))
  (check-equal? 2 (cdr (assq 'columns (cadr (car (shape "<table><tr><td rowspan=2>a<td>b<tr><td>c<tr><td>d<td>e</table>")))))))

(test "a table that lays a page out is its cells, one after another, and a short row of them one line"
  (check-equal? (list (paragraph "You paid   $154.64\n")) (shape "<table><tr><td>You paid<td>$154.64</table>"))
  (check-equal? '((rich-text:heading ((level . 3)) "Left\n") (rich-text:paragraph () "text\n") (rich-text:list () (rich-text:item () (rich-text:paragraph () "right\n"))))
    (shape "<table><tr><td><h3>Left</h3><p>text</p><td><ul><li>right</ul></table>")))

(test "only http, https and mailto addresses are links, written as the browser reads them, and shown under the pointer; the rest is text"
  (check-equal? '((rich-text:link ((href . "https://a.example/b")) "a") " " (rich-text:link ((href . "mailto:a@b.example")) "b") " c d e f g")
    (inline (string-append "<a href=' HTTPS://A.example/b '>a</a> <a href='mailto:a@b.example'>b</a> <a href='javascript:alert(1)'>c</a> "
              "<a href='file:///etc/passwd'>d</a> <a href='data:text/html,x'>e</a> <a href='/relative'>f</a> <a>g</a>")))
  (check-equal? "https://xn--pypal-4ve.com/" (cdr (assq 'title (cadr (caddr (car (blocks "<a href='https://p&#1072;ypal.com/'>paypal.com</a>")))))))
  (check-equal? 500 (string-length (cdr (assq 'title (cadr (caddr (car (blocks (string-append "<a href='https://a.example/" (make-string 9000 #\a) "'>x</a>"))))))))))

(test "a picture shows its description, one of 0 or 1 pixel is nothing and is never asked for, and one alone in a link shows that it is there"
  (set! asked '())
  (check-equal? '(#(rich-text:image ((alt . "A chart"))) " " #(rich-text:image ((alt . "here") (src . "/here") (width . 20))))
    (inline (string-append "<img src='https://a.example/chart.png' alt=' A\nchart '> <img src='cid:here' alt=here width=20><img src='https://a.example/none.png'>"
              "<img src='https://a.example/open.gif' width=1 height=1 alt=pixel><img src='https://a.example/open.gif' style='height:0' alt=pixel>")))
  (check-equal? '("https://a.example/none.png" "cid:here" "https://a.example/chart.png") asked)
  (check-equal? '((rich-text:link ((href . "https://a.example/")) #(rich-text:image ((alt . "")))))
    (inline "<a href='https://a.example/'><img src='https://a.example/x.png'></a>"))
  (check-equal? '() (blocks "<a href='https://a.example/'><img src='https://a.example/x.png' width=1></a>")))

(test "a picture is 0 or 1 pixel large when either its attribute or its style says so, blanks around the number or not"
  (set! asked '())
  (check-equal? '()
    (blocks (string-append "<img src='https://a.example/1' width=' 1 '><img src='https://a.example/2' width=90 style='width:1px'>"
              "<img src='https://a.example/3' height=1 style='height:90px'><img src='https://a.example/4' height='0px'>")))
  (check-equal? '() asked))

(test "picture-address takes http and https alone, and content-id the id a cid: address names"
  (check-equal? '("https://a.example/x%20y.png" "http://xn--p-bga.example/" #f #f #f #f #f #f)
    (map picture-address
         '(" HTTPS://A.example/x y.png" "http://pé.example" "mailto:a@b.example" "//a.example/x.png" "/published/x" "data:image/png;base64,AA" "ftp://a.example/x" "")))
  (check-equal? '("a@b" "a b" "A" #f #f #f) (map content-id '("cid:a@b" "cid:a%20b" "CID:A" "cid:" "acid:x" "https://a.example/"))))

(test "characters nobody sees and those that turn the direction of writing are left out of a body, and joiners between letters stay"
  (check-equal? '("password invoicefdp.exe") (inline "pass&#8203;word&shy; invoice&#8238;fdp.exe&#8236;"))
  (check-equal? '("\x1F468;\x200D;\x1F469;") (inline "&zwnj;&zwnj;\x1F468;&zwj;\x1F469;"))
  (check-equal? '("ab") (inline "a\x1;\x85;b")))

(define kinds
  '(rich-text:paragraph rich-text:heading rich-text:code-block rich-text:quote rich-text:rule rich-text:list rich-text:item rich-text:table
    rich-text:table-row rich-text:table-cell rich-text:strong rich-text:emphasis rich-text:strikethrough rich-text:underline rich-text:code
    rich-text:link rich-text:image))

(define attributes '(key tight align level cited marker columns header colspan href title alt src width height))

(define (foreign d)
  (define (strange attributes*) (remp (lambda (a) (memq (car a) attributes)) attributes*))
  (cond
    [(string? d) '()]
    [(vector? d) (append (if (memq (vector-ref d 0) kinds) '() (list d)) (strange (vector-ref d 1)))]
    [else (append (if (memq (car d) kinds) '() (list (car d))) (strange (cadr d)) (apply append (map foreign (cddr d))))]))

(test "no element, class, style or attribute of a message's own is ever made, whatever it writes"
  (check-equal? '()
    (apply append
      (map foreign
        (blocks (string-append "<p onclick=x class='ui-button' style='position:fixed' id=screen data-on-load='x()'>a<b onmouseover=x>b</b></p>"
                  "<h1 style='position:fixed;inset:0'>c</h1><table class=mail-row columns=9 style='x'><tr><td data-tuna-at=x>1<td>2<tr><td>3<td>4</table>"
                  "<a href='https://a.example/' target=x onclick=y>d</a><img alt='\"><script>x()</script>' src=x onerror=y><tuna-x>e</tuna-x>"
                  "<div tight=x align='center;position:fixed'>f</div><ol start='1;x'><li value=3>g</ol>"))))))

(test "HTML past 500,000 characters, nested past what the parser opens, or in more than 20,000 pieces raises, saying which"
  (check-equal? 'shown (failure (make-string 500000 #\a)))
  (check-equal? "too large" (failure (make-string 500001 #\a)))
  (check-equal? "nested too deeply" (failure (repeat 1000 "<div>")))
  (check-equal? 'shown (failure (repeat 20000 "<p>a")))
  (check-equal? "in too many pieces" (failure (repeat 20001 "<p>a")))
  (check-equal? "in too many pieces" (failure (repeat 10001 "<b>a</b><i>b</i>")))
  (check-equal? "in too many pieces" (guard (c [(too-much-condition? c) (condition-message c)]) (html->blocks "<p>a<p>b<p>c" picture link-address 2))))

(define (milliseconds thunk)
  (let* ([start (current-time 'time-monotonic)] [value (thunk)] [spent (time-difference (current-time 'time-monotonic) start)])
    (+ (* 1000 (time-second spent)) (quotient (time-nanosecond spent) 1000000))))

(define (at-limit html) (substring html 0 (fxmin (string-length html) 500000)))

(define spanning-table (string-append "<table>" (repeat 60 (string-append "<tr>" (repeat 8 "<td colspan=100 rowspan=500>a"))) "</table>"))

(define hostile
  (map (lambda (c) (cons (car c) (at-limit (cdr c))))
    (list (cons "text in 400 spans" (string-append (repeat 400 "<span>") (repeat 62000 "<i>x</i>")))
          (cons "one style over and over" (repeat 62000 "<i>x</i>"))
          (cons "rows of five" (string-append "<table>" (repeat 18000 "<tr><td>a<td>b<td>c<td>d<td>e") "</table>"))
          (cons "paragraphs" (repeat 11000 "<p>Hello <b>there</b>, this is a paragraph.</p>"))
          (cons "one row of cells" (string-append "<table><tr>" (repeat 100000 "<td>a") "</table>"))
          (cons "style attributes" (repeat 12500 "<b style='a:b;c:d;e:f;g:h;color:red'>x</b>"))
          (cons "120 tables around paragraphs" (string-append (repeat 120 "<table><tr><td>b<td>") (repeat 60000 "<p>a</p>")))
          (cons "breaks" (repeat 125000 "<br>"))
          (cons "items" (string-append "<ul>" (repeat 100000 "<li>a")))
          (cons "a table whose cells span to 28,800" spanning-table)
          (cons "35 of them" (repeat 35 spanning-table))
          (cons "one address over 9,000 paragraphs" (string-append "<a href='https://a.example/" (make-string 400000 #\a) "'>" (repeat 9000 "<p>a"))))))

(test "HTML made to take for ever, or to draw far more than it holds, takes a moment and is at most 20,000 nodes"
  (for-each
    (lambda (c)
      (let ([nodes 0])
        (check-equal? (cons (car c) #t)
          (cons (car c)
            (< (milliseconds (lambda () (guard (c [(too-much-condition? c) (void)]) (set! nodes (node-count (blocks (cdr c)))))))
               10000)))
        (check-equal? (cons (car c) #t) (cons (car c) (<= nodes 20000)))))
    hostile)
  (check (< (node-count (blocks spanning-table)) 500)))

(test "the nodes of one link share its address, however many there are"
  (let ([links (map caddr (blocks (string-append "<a href='https://a.example/" (make-string 9000 #\a) "'><p>a<p>b")))])
    (check (immutable-string? (cdr (assq 'href (cadr (car links))))))
    (check (eq? (cdr (assq 'href (cadr (car links)))) (cdr (assq 'href (cadr (cadr links))))))))

(define (text-shape text) (map bare (text->blocks text link-address)))

(test "plain text keeps its lines, without blank ones at its ends, and its addresses are links"
  (check-equal? (list (paragraph "Hi,\n\n  indented  text\n")) (text-shape "\n\nHi,\r\n\r\n  indented  text\n\n\n"))
  (check-equal? '() (text-shape " \n\n"))
  (check-equal?
    (list (paragraph "See " '(rich-text:link ((href . "https://a.example/x?y=1")) "https://a.example/x?y=1") ", <"
            '(rich-text:link ((href . "http://b.example/c(d)")) "http://b.example/c(d)") "> and "
            '(rich-text:link ((href . "mailto:e@f.example")) "MAILTO:e@f.example") ". xhttp://no https:// javascript:alert(1) file:///etc\n"))
    (text-shape "See https://a.example/x?y=1, <http://b.example/c(d)> and MAILTO:e@f.example. xhttp://no https:// javascript:alert(1) file:///etc"))
  (check-equal? '("https://www.paypal.com@evil.example/")
    (map (lambda (d) (cdr (assq 'href (cadr d)))) (filter pair? (cddr (car (text-shape "https://www.paypal.com@evil.example/")))))))

(test "lines quoted with > are quotations, each inside the one it answers, to eight deep"
  (check-equal? (list (paragraph "Yes.\n\n")
                      (list 'rich-text:quote '((cited . #t)) (paragraph "one\n") (list 'rich-text:quote '((cited . #t)) (paragraph "two\n")) (paragraph "three\n"))
                      (paragraph "Ann\n"))
    (text-shape "Yes.\n\n> one\n>> two\n> three\n\nAnn\n"))
  (let depth ([d (car (text-shape (string-append (make-string 100 #\>) "x")))] [n 0])
    (if (eq? (car d) 'rich-text:quote)
        (depth (caddr d) (+ n 1))
        (begin (check-equal? 8 n) (check-equal? (paragraph (string-append (make-string 92 #\>) "x\n")) d)))))

(test "characters nobody sees are left out of plain text, line breaks and tabs kept"
  (check-equal? (list (paragraph "invoicefdp.exe\n\tb\n")) (text-shape "invoice\x202E;fdp\x200B;.exe\n\tb\x1B;")))

(define (all-text d) (cond [(string? d) d] [(vector? d) ""] [else (apply string-append (map all-text (cddr d)))]))

(test "plain text in more than 20,000 pieces goes on as one paragraph, with nothing lost"
  (let* ([text (repeat 200000 "a\n>b\n")] [found (text->blocks text link-address)])
    (check (<= (node-count found) 20000))
    (check-equal? 200000 (length (filter (lambda (c) (char=? c #\b)) (string->list (apply string-append (map all-text found)))))))
  (let ([found (text->blocks (repeat 50000 "http://a ") link-address)])
    (check (<= (node-count found) 20000))
    (check-equal? 450001 (string-length (apply string-append (map all-text found)))))
  (check-equal? 4 (node-count (text->blocks "a\n>b\nc\n>d\ne" link-address 4))))
