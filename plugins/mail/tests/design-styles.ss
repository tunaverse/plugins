#!tuna
(import (tuna) (test) (base64) (mail-test designed))

(define design mail-test/designed:design)
(define tagged mail-test/designed:tagged)
(define said mail-test/designed:said)

(define (fetch address) (string-append "/served/" (list->string (filter char-alphabetic? (string->list address)))))

(define (escaped s)
  (let-values ([(out done) (open-string-output-port)])
    (string-for-each (lambda (c) (case c [(#\&) (put-string out "&amp;")] [(#\") (put-string out "&quot;")] [else (put-char out c)])) s)
    (done)))

;; What is written of a style attribute, and of the same in a rule.
(define (kept style)
  (let* ([own (let ([p (design (format "<div>x<p style=\"~a\">a" (escaped style)) 700 fetch)]) (said p (car (tagged p "mailp"))))]
         [ruled (let ([p (design (format "<style>p{~a}</style><div>x<p>a" style) 700 fetch)]) (said p (car (tagged p "mailp"))))])
    (check-equal? own ruled)
    (if (null? own) "" (car own))))

(test "a declaration that lays out or paints is written again from what was read of it"
  (check-equal? '("color:red;" "margin:0 auto 1.5em -2px;padding:5%;" "background-color:#FFcc00;" "color:rgb(1, 2, 3);width:calc(100% - (2px + 3em));"
                  "border:1px solid #000;font:italic bold 12px / 1.5 Georgia, serif;" "transform:rotate(3deg) translatey(-50%);" "font-size:24.0px;width:50cqw;"
                  "content:\"“\";" "color:red;" "display:table;")
    (map kept
      '("color:red" "MARGIN : 0 auto 1.5em -2px ; padding:5%;" "background-color:#FFcc00" "color:rgb(1,2,3);width:calc(100% - (2px + 3em))"
        "border:1px solid #000;font:italic bold 12px/1.5 Georgia,serif" "transform:rotate(3deg) translateY(-50%)" "font-size:1.5rem;width:50vw"
        "content:'\\201c'" "c\\6flor:/* x */r\\65 d" "*zoom:1;_height:1px;display:table"))))

(define refused
  '(;; what could name or change something of the page's
    "view-transition-name:x" "anchor-name:--a" "position-anchor:--a" "container-name:x" "container:x / size" "container-type:size" "counter-reset:x" "counter-increment:x"
    "counter-set:x" "animation:x 1s" "transition:all 1s" "all:unset" "contain:none" "will-change:transform" "color:revert-layer" "color:revert" "scroll-timeline-name:--x"
    "content:counter(x)" "content:counters(x,'.')" "content:attr(title)" "--x:red" "color:var(--x)" "color:var(--tuna-text)" "width:env(x)"
    ;; what takes the pointer or the keys, or shows more than its box
    "cursor:none" "pointer-events:none" "-webkit-user-modify:read-only" "user-select:text" "touch-action:none" "caret-color:red" "filter:blur(9px)" "clip-path:inset(0)"
    "unicode-bidi:bidi-override" "mix-blend-mode:difference" "overscroll-behavior:none" "scroll-snap-type:x mandatory" "resize:both" "transform:perspective(1px)"
    ;; what fetches, or would once
    "cursor:url(http://a.example/),auto" "content:url(http://a.example/)" "border-image:url(http://a.example/) 1" "mask:url(http://a.example/)" "src:url(http://a.example/)"
    "background:image-set('http://a.example/' 1x)" "background:-webkit-image-set(url(http://a.example/) 1x)" "background:cross-fade(url(http://a.example/),red)"
    "background:element(#x)" "background:paint(x)" "background:src('http://a.example/')" "behavior:url(http://a.example/)" "-moz-binding:url(http://a.example/)" "list-style:symbols('x')"
    ;; words that are in no buffer
    "content:'www.bank.example'" "content:'.'" "content:'\\202e'" "content:'\\200d'" "content:'\\ff0e'" "content:'\\2024'" "content:'\\24d0'" "content:'\\1f130'"
    "quotes:'www.bank.example' ''" "quotes:'\\202e' ''" "list-style:'www.bank.example' inside" "list-style-type:'a'"
    ;; what is no declaration
    "color" "color:" "color:{red}" "color:[x]" "color:'red'" "color:@x" "width:1vmax" "width:1rlh" "width:1e999rem" "color:#ggg" "color:red blue)" "color:<x" "background:url(a b)" "width:expression(alert(1))"))

(test "nothing is written that could name something of the page's, take the user's pointer or keys, fetch by another way than a picture's, or that is not understood"
  (check-equal? (map (lambda (style) (cons style "")) refused) (map (lambda (style) (cons style (kept style))) refused))
  (check-equal? '(() ()) (map (lambda (style) (let ([p (design (format "x<p style='~a'>a" style))]) (said p (car (tagged p "mailp"))))) '("color:red}" "color:\\"))))

(define (listed n s) (string-append (apply string-append (map (lambda (i) (string-append s ",")) (iota (- n 1)))) s))
(define (nested n) (string-append (apply string-append (map (lambda (i) "calc(") (iota n))) "1px" (make-string n #\))))

(test "nothing is written that could keep a browser busy"
  (let ([styles (list "grid-template-columns:auto auto" "grid:auto/auto" "place-items:center" "order:1" "columns:9" "aspect-ratio:1" "display:block grid" "display:-webkit-box" "display:grid-lanes"
                  "transform:scale(9)" "transform:matrix(9,0,0,9,0,0)" "background:conic-gradient(red,blue)" "background:repeating-linear-gradient(red 0,blue .001px)"
                  (string-append "background:" (listed 3 "linear-gradient(red,blue)")) (string-append "background-image:" (listed 3 "linear-gradient(red,blue)")) (string-append "background:linear-gradient(" (listed 17 "red") ")") (string-append "width:" (nested 7))
                  (string-append "transform:" (apply string-append (map (lambda (i) "rotate(1deg)") (iota 201))))
                  "background:linear-gradient(red,blue) 0 0/.01px 5px" "background-size:15px 20px" "background-size:1%" "background-size:calc(.01px)" "background-size:.1em"
                  (string-append "box-shadow:" (listed 5 "0 0 1px red")) (string-append "text-shadow:" (listed 5 "0 0 1px red")) "box-shadow:0 0 41px red" "box-shadow:0 0 9em red" "box-shadow:0 0 calc(99px) red" "text-shadow:0 0 1px red")])
    (check-equal? (map (lambda (style) (cons style "")) styles) (map (lambda (style) (cons style (kept style))) styles)))
  (check-equal? '("display:block;" "display:block;" "height:auto;" "min-height:auto;" "max-height:none;" "height:auto;" "height:auto;" "height:20px;width:100%;")
    (map kept '("display:grid" "display:INLINE-GRID" "height:100%" "min-height:50%" "max-height:100%" "height:calc(100% - 2px)" "height:-webkit-fill-available" "height:20px;width:100%")))
  (check-equal? '("background:url(\"/served/httpaexamplexpng\") 0 0 / cover, linear-gradient(red, rgba(0, 0, 0, .5)) 0 0 / 100% 20px;" "box-shadow:0 2px 12px rgba(0, 0, 0, 0.12), 0 0 0 2px #6cd7f2;" "text-shadow:0 1px 0 white;")
    (map kept '("background:url(http://a.example/x.png) 0 0/cover,linear-gradient(red,rgba(0,0,0,.5)) 0 0/100% 20px" "box-shadow:0 2px 12px rgba(0,0,0,0.12),0 0 0 2px #6cd7f2" "text-shadow:0 1px 0 white")))
  (check-equal? '(#f #f "30") (map (lambda (tag height) (mail-test/designed:written (car (tagged (design (format "<table height='~a'><tr><td height='~a'>x</table>" height height)) tag)) "height")) '("table" "td" "table") '("100%" "100%" "30"))))

(test "of a message's elements 30 keep a shadow, a turn or what shows through them, those before others, and dashes round no corner"
  (let ([spending (mail-test/designed:make-spending)])
    (define (without class . html)
      (length (filter (lambda (d) (mail-test/designed:starts-at? (or (mail-test/designed:written d "class") "") 4 class))
                (mail-test/designed:elements (mail-test/designed:design-within spending (apply string-append html))))))
    (define (paragraphs n) (apply string-append (map (lambda (i) "<p>a") (iota n))))
    (check-equal? '(0 0 15 1)
      (fold-left (lambda (found html) (append found (list (without "mail-original-without-effect" html)))) '()
        (list "<style>p{color:red}</style><p>a" (string-append "<style>p{box-shadow:0 0 9px red}</style>" (paragraphs 20))
          (string-append "<style>p::before{content:'';transform:rotate(1deg)}</style>" (paragraphs 25)) "<p style='opacity:.5'>a")))
    (check-equal? '(1 1 0 0)
      (map (lambda (style) (without "mail-original-dashed" "<p style='" style "'>a"))
        '("border:1px dashed red;border-radius:9px" "outline:1px dotted;border-top-left-radius:1px" "border:1px dashed red" "border:1px solid red;border-radius:9px")))))

(test "boxes stand on the screen in the order their text has in the buffer"
  (check-equal? '("flex-direction:row;" "flex-direction:column;" "flex-flow:row wrap;" "flex-wrap:wrap;" "flex-direction:column;")
    (map kept '("flex-direction:row-reverse" "flex-direction:COLUMN-REVERSE" "flex-flow:row-reverse wrap-reverse" "flex-wrap:wrap-reverse" "flex-direction:column"))))

(test "the pointer over an element changes its colours alone, and names no picture, so no server is told where the pointer is"
  (let ([asked '()])
    (define p
      (design (string-append "<style>p:hover{color:red;background:url(http://a.example/1.png) blue;background-image:url(http://a.example/2.png);display:list-item;content:'';font-size:9px;text-decoration:underline}"
                "p:hover::before{content:'';background:url(http://a.example/3.png)}p::before{content:'';background:url(http://a.example/4.png)}</style><p>a")
        700 (lambda (address) (set! asked (cons address asked)) #f)))
    (define (said-in state) (said p (car (tagged p "mailp")) state))
    (check-equal? '("color:red;background:none blue;text-decoration:underline;") (said-in ":hover"))
    (check-equal? '("background:none;") (said-in ":hover::before"))
    (check-equal? '("http://a.example/4.png") asked)))

(test "what is fixed to the window or sticks to its edge stands in the message, however it is written"
  (check-equal? '("position:absolute;top:0;" "position:absolute;" "position:relative;" "position:relative;" "position:absolute;")
    (map kept '("position:fixed;top:0" "position:FI\\58 ED" "position:sticky" "position:-webkit-sticky" "position:fixed!important"))))

(test "spaces the buffer holds are never collapsed again"
  (check-equal? '("white-space:pre-wrap;" "white-space:pre;" "white-space:pre;" "white-space:pre-wrap;")
    (map kept '("white-space:normal" "white-space:nowrap" "white-space:pre" "white-space:pre-line"))))

(test "of the fonts named, one a page of Tuna's may have loaded or nobody knows is left out"
  (check-equal? '("font-family:\"Segoe UI\", Arial, sans-serif;" "font-family:serif;" "font-family:Times New Roman;" "font:12px serif;" "font:inherit;" "")
    (map kept '("font-family:'JetBrains Mono',\"Segoe UI\",Inter,Arial,sans-serif" "font-family:Inter" "font-family:Times New Roman" "font:12px Fira Code" "font:inherit" "font:Arial")))
  (check-equal? '("Arial" "serif")
    (map (lambda (face) (mail-test/designed:written (car (tagged (design (format "<font face=\"~a\">x</font>" face)) "font")) "face")) '("Inter,Arial" "Inter;}x"))))

(define addresses
  '("url(http://a.example/x.png)" "url( 'http://a.example/x.png' )" "url(\"http://a.example/x.png\")" "URL(http://a.example/x.png)" "u\\72l(http://a.example/x.png)" "\\75\\72\\6c(http://a.example/x.png)"
    "url(http\\3a //a.example/x.png)" "url(/**/'http://a.example/x.png')"))

(test "a picture's address is told for what it is in every way it can be written, and stands in the style only as what the caller gave for it"
  (let ([asked '()])
    (define (ask address) (set! asked (cons address asked)) #f)
    (for-each
      (lambda (address)
        (set! asked '())
        (let ([page (design (format "<style>.p{background:~a no-repeat}</style><p class=p>x<p style=\"background-image:~a\">x<p background=x>x<table><td background=' http://a.example/x.png'>x" address (escaped address)) 700 ask)])
          (check-equal? (list address '() #f)
            (list address (remp (lambda (a) (member a '("http://a.example/x.png" "x"))) asked)
                  (exists (lambda (s) (mail-test/designed:index-of s "a.example" 0)) (mail-test/designed:attribute page 'styles))))
          (check (pair? asked))))
      addresses))
  (check-equal? "background:url(\"/served/httpaexamplexpng\") no-repeat;" (kept "background:url(http://a.example/x.png) no-repeat")))

(test "an address holds nothing that could end the string it is written in, or the element the styles stand in"
  (let* ([page (design "<style>p{background:url(\"/x\\22 \\a </style\\3e\\5c }<\")}</style><p>x" 700 values)] [styles (car (mail-test/designed:attribute page 'styles))])
    (check-equal? "@layer defaults.mail-original{.m-0{background:url(\"/x\\22 \\A \\3C /style>\\5C }\\3C \");}}" styles)))

(define away "@import url(\"data:text/css;charset=utf-8;base64,")

(define (sheets html)
  (map (lambda (s)
         (if (mail-test/designed:starts-at? s 0 away)
             (cons 'away (utf8->string (base64->bytevector (substring s (string-length away) (mail-test/designed:index-of s "\") layer(defaults.mail-original);" 0)))))
             (cons 'here s)))
       (mail-test/designed:attribute (design html 700 (lambda (a) (if (string=? a "cid:x") "/x" a))) 'styles)))

(test "a rule that names a picture on the network stands in a sheet that is an address of its own, so no server is told whose page it is on, and one with a picture sent in the message does not"
  (check-equal? '((away . ".m-2{background:url(\"http://a.example/é\");}") (here . "@layer defaults.mail-original{.m-0{background:url(\"/x\");}}") (away . ".m-1{color:red;}"))
    (sheets "<style>p{background:url(http://a.example/é)}b{background:url(cid:x)}i{color:red}</style><p>x<b>y</b><i>z</i>"))
  (check-equal? '((away . ".m-0{background:none, url(\"http://a.example/\");}")) (sheets "<style>p{background:url(cid:x),url(http://a.example/)}</style>x<p>y")))

(test "of two rules the later wins, whichever of them names a picture"
  (check-equal? '((away . ".m-1{background:url(\"http://a.example/\");}") (here . "@layer defaults.mail-original{.m-0{color:red;background:url(\"/x\");}}") (away . ".m-0{color:blue;}"))
    (sheets "<style>i{background:url(http://a.example/)} p{color:red;background:url(cid:x)} .a{color:blue}</style>x<p class=a>y</p><div><i>z</i></div>")))

(test "a box that scrolls by itself is as high as its text, so that point is never out of sight in it, and one that only hides is not"
  (define (own style) (let ([p (design (format "x<p style='~a'>a" style))]) (cdr (said p (car (tagged p "mailp"))))))
  (check-equal? '(#t #t #t #f #f #f)
    (map (lambda (style) (equal? '("overflow:visible;height:auto;max-height:none;") (own style)))
      '("overflow:auto;height:80px" "height:80px;overflow-y:scroll" "overflow:hidden scroll" "overflow:hidden;height:80px" "overflow:auto;overflow:hidden" "height:80px"))))

(test "a rule that would win over another in the sender's page is written after it, and none keeps its importance, which would win over Tuna's own"
  (define (order rules own) (let ([p (design (format "<style>~a</style>x<p class=a id=i style='~a'>a" rules own))]) (said p (car (tagged p "mailp")))))
  (check-equal? '("color:red;" "color:blue;" "color:lime;" "color:gold;") (order "#i{color:lime} .a{color:blue} p{color:red}" "color:gold"))
  (check-equal? '("color:lime;" "color:red;" "color:blue;" "color:gold;") (order "#i{color:blue!important} .a{color:red!important} p{color:lime}" "color:gold!important"))
  (check-equal? '("text-align:center;" "text-align:right;") (let ([p (design "<style>p{text-align:right}</style>x<p align=center>a")]) (said p (car (tagged p "mailp"))))))

(test "a rule for a width asks it of the message, and one for other media, or in a rule of the page's own, is left out"
  (define (widths query) (let ([p (design (format "<style>~a{p{color:red}}</style>x<p>a" query))]) (said p (car (tagged p "mailp")))))
  (check-equal? '(("color:red;") ("((max-width: 600.0px)) color:red;") ("((min-width: 480px) and (max-width: 640.0px)) color:red;") ("((max-width: 9.0px)) or ((min-width: 20px)) color:red;") () () () () () () () ())
    (map widths
      '("@media screen" "@media only screen and (max-width:600px)" "@media (min-width:30em) and (max-device-width:40.0em)" "@media (max-width:9px),print,(min-width:20px)"
        "@media print" "@media (prefers-color-scheme:dark)" "@media not all" "@media (min-width:9px) and (max-width:8px)" "@supports (display:grid)" "@layer x" "@container (width>0px)" "@scope (body)")))
  (check-equal? '() (mail-test/designed:rules (design "<style>@import 'http://a.example/'; @namespace x; @keyframes k{from{color:red}} @font-face{font-family:Arial;src:url(x)} @property --x{syntax:'*'} @page{margin:0}</style>x"))))

(test "the pointer over an element, and what a rule writes before or after it, are left to the browser"
  (let* ([p (design "<style>p:hover{color:red} p::before{content:'\\2022'} p:after{content:'word';color:blue} div:hover p{color:lime}</style>x<p>a")] [d (car (tagged p "mailp"))])
    (check-equal? '(("color:red;") ("content:\"•\";") ("color:blue;") ()) (list (said p d ":hover") (said p d "::before") (said p d "::after") (said p d)))))

(test "the page takes its body's colours and margins from its attributes, its background from its body, and a link its colour"
  (let* ([p (design "<body bgcolor=ffeedd text=#123 link=red leftmargin=7 topmargin=x background=cid:b><a href='https://a.example/'>go</a>" 700 (lambda (a) "/b"))])
    (check-equal? '("background-image:url(\"/b\");background-color:#ffeedd;") (said p (cadr (mail-test/designed:elements p))))
    (check-equal? '("background-image:url(\"/b\");background-color:#ffeedd;color:#123;margin-left:7px;" "background:none;") (said p (car (tagged p "mailbody"))))
    (check-equal? '(#f ":where(.m .mail-original-link)" "color:red;") (car (mail-test/designed:rules p)))))

(test "an old page's lines and tables are told from those of one with a doctype, and its lines of pictures and of text with a size of their own from others"
  (define (classes html) (mail-test/designed:written (cadr (mail-test/designed:elements (design html))) "class"))
  (check-equal? '("m mail-original-quirks mail-original-close-lines" "m" "m mail-original-close-lines" "m mail-original-close-lines" "m mail-original-quirks mail-original-close-lines")
    (map (lambda (doctype) (classes (string-append doctype "x")))
      '("" "<!doctype html>" "<!DOCTYPE html PUBLIC '-//W3C//DTD XHTML 1.0 Transitional//EN' 'x'>" "<!DOCTYPE html PUBLIC '-//W3C//DTD HTML 4.01 Transitional//EN' 'x'>" "<!DOCTYPE html PUBLIC '-//W3C//DTD HTML 4.01 Transitional//EN'>")))
  (check-equal? '("mail-original-pictures" "mail-original-sized" "mail-original-sized" #f #f)
    (map (lambda (cell) (mail-test/designed:written (car (tagged (design (format "<table><tr><td>~a</table>" cell)) "td")) "class"))
      '("<img alt=x><b><img alt=y></b>" "<font size=1>a</font><img alt=x>" "<b><span style='font-size:9px'>a</span></b>" "<img alt=x> <img alt=y>" "<font size=1>a</font> b"))))
