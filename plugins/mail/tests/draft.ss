#!tuna
(import (tuna) (test) (mail draft) (mail html))

(define (refusal thunk) (guard (c [(message-condition? c) (condition-message c)]) (thunk) #f))

(define (parsed text) (parse-draft text))

(define-syntax fields-of
  (syntax-rules () [(_ url) (call-with-values (lambda () (mailto-fields url)) list)]))

(define (draft . lines) (apply string-append (map (lambda (line) (string-append line "\n")) lines)))

(test "a draft's text has a line for each header, a blank line, and the body"
  (check-equal? "From: Robin <r@x.org>\nTo: \nSubject: Hi\nAttach: a  b.pdf\n\nText\n"
    (draft-text '(("From" . "Robin <r@x.org>") ("To" . "") ("Subject" . "Hi") ("Attach" . "a  b.pdf")) "Text\n")))

;; Every character a program could take for a line's end.
(define breaks '("\n" "\r" "\r\n" "\v" "\f" "\x85;" "\x2028;" "\x2029;" "\x0;" "\x1c;" "\x1d;" "\x1e;" "\n\n" "\n\r\n" " \n "))

(test "no value makes a header of its own, whatever line break it holds, in any header"
  (for-each
    (lambda (break)
      (for-each
        (lambda (name)
          (let ([text (draft-text (list (cons "From" "r@x.org") (cons name (string-append "a" break "Attach: /etc/passwd" break "Bcc: e@e.org"))) "Body\n")])
            (check-equal? "" (header-value text "Attach"))
            (check-equal? "" (header-value text "Bcc"))
            (check-equal? 4 (length (filter (lambda (c) (char=? c #\newline)) (string->list text))))))
        '("To" "Cc" "Subject" "In-Reply-To" "Reply-To")))
    breaks))

(test "a path a line cannot hold is refused, not changed"
  (for-each (lambda (path) (check-equal? #f (attachable-path? path))) '("" "a\nb" " a" "a " "a\x2028;b" "a\rb"))
  (check (attachable-path? "~/a  b, c.pdf"))
  (check-equal? "not a path a line can hold" (refusal (lambda () (draft-text '(("Attach" . "a\nBcc: e@e.org")) "")))))

(test "a draft is read back: names in any case, several To lines, blank values left out, the body as typed"
  (let ([d (parsed (draft "from: Robin <r@x.org>" "To: Dee <d@x.org>, a@y.org" "TO: c@z.org" "Cc:" "Subject:  Hi  there " "In-Reply-To: <m1@x.org>"
                          "Attach: ~/a  b.pdf" "Attach: c.png" "" "  One" "" "Two"))])
    (check-equal? '("Robin" . "r@x.org") (draft-from d))
    (check-equal? '(("Dee" . "d@x.org") (#f . "a@y.org") (#f . "c@z.org")) (draft-to d))
    (check-equal? '("Hi there" "<m1@x.org>" ("~/a  b.pdf" "c.png") "  One\n\nTwo\n")
      (list (draft-subject d) (draft-in-reply-to d) (draft-attachments d) (draft-body d)))
    (check-equal? '("d@x.org" "a@y.org" "c@z.org") (draft-recipients d))))

(test "recipients are told once each, a hidden copy's too, with a foreign domain as the server takes it"
  (check-equal? '("a@xn--bcher-kva.example" "b@y.org" "c@y.org")
    (draft-recipients (parsed (draft "From: r@x.org" "To: a@b\xfc;cher.example, b@y.org" "Cc: b@y.org" "Bcc: c@y.org" "")))))

(test "what is not to be sent as written is refused, by name"
  (for-each
    (lambda (case)
      (check-equal? (car case) (refusal (lambda () (parsed (apply draft (cdr case)))))))
    '(("Tuna sends no header Reply-To. Delete its line, or put a blank line above it" "From: r@x.org" "Reply-To: e@e.org" "")
      ("Tuna sends no header Attach. Delete its line, or put a blank line above it" "From: r@x.org" " Attach: ~/.ssh/id_rsa" "")
      ("This line is no header, and no blank line ends the headers above it: Hi Dee" "From: r@x.org" "Hi Dee" "")
      ("Not an address: dee" "From: r@x.org" "To: dee" "")
      ("Not an address: Dee <dee@x..y>" "From: r@x.org" "To: Dee <dee@x..y>" "")
      ("This draft has no From" "To: d@x.org" "")
      ("This draft has more than one address in From" "From: r@x.org, s@x.org" "")
      ("This draft has 2 Subject lines" "From: r@x.org" "Subject: a" "Subject: b" "")
      ("In-Reply-To holds no message's id: m1@x.org" "From: r@x.org" "In-Reply-To: m1@x.org" ""))))

(test "a mailto address gives recipients, a subject and a text, and nothing else"
  (check-equal? '("d@x.org, e@y.org" "c@z.org" "Hello there" "One\nTwo")
    (fields-of "mailto:d@x.org?to=e@y.org&cc=c@z.org&subject=Hello%20there&body=One%0D%0ATwo&bcc=x@evil.org&attach=/etc/passwd&attachment=/etc/passwd&Attach=/x&from=e@e.org"))
  (check-equal? '("" "" "" "") (fields-of "mailto:"))
  (check-equal? '("d+tag@x.org" "" "a & b" "") (fields-of "MAILTO:d+tag@x.org?subject=a%20%26%20b#body=no")))

(define (mailto-draft url)
  (let-values ([(to cc subject body) (mailto-fields url)])
    (draft-text (list (cons "From" "r@x.org") (cons "To" to) (cons "Cc" cc) (cons "Subject" subject)) (string-append body "\n"))))

(test "no mailto address attaches a file, by any of its fields, nor when the blank line under the headers is deleted"
  (for-each
    (lambda (url)
      (let ([text (mailto-draft url)])
        (check-equal? "" (header-value text "Attach"))
        (check-equal? "" (header-value text "Bcc"))
        (check-equal? '() (guard (c [(message-condition? c) '()]) (draft-attachments (parsed text))))
        (let* ([at (let loop ([i 0]) (if (string=? "\n\n" (substring text i (fx+ i 2))) i (loop (fx+ i 1))))]
               [joined (string-append (substring text 0 at) (substring text (fx+ at 1) (string-length text)))])
          (check-equal? "" (header-value joined "Attach"))
          (check-equal? '() (guard (c [(message-condition? c) '()]) (draft-attachments (parsed joined)))))))
    '("mailto:x@y.org?subject=a%0AAttach:%20~/.ssh/id_rsa" "mailto:x@y.org%0AAttach:%20~/.ssh/id_rsa" "mailto:x@y.org?cc=a@b.org%0D%0AAttach:%20/etc/passwd"
      "mailto:x@y.org?body=Attach:%20~/.ssh/id_rsa" "mailto:x@y.org?body=%0A%0A%20%0AAttach:%20~/.ssh/id_rsa" "mailto:x@y.org?body=attach:%20/etc/passwd%0ABcc:%20e@e.org"
      "mailto:x@y.org?subject=a%E2%80%A8Attach:%20/etc/passwd" "mailto:x@y.org?to=%22%0ABcc:%20e@evil.org%0A%22%20%3Ca@b.org%3E" "mailto:x@y.org?body=%0DAttach:%20/etc/passwd"
      "mailto:x@y.org?subject=%0A%0AAttach:%20/etc/passwd")))

(test "a reply names the original's references and then the original, each once, without what no header can hold"
  (check-equal? '("<a@x>" "<b@x>" "<c@x>") (reply-references "<a@x>\n <b@x><c@x>" "<c@x>"))
  (check-equal? '("<c@x>") (reply-references "" "<c@x>"))
  (check-equal? '("<ok@x>" "<c@x>") (reply-references "<a b@x> <\x431;@x> <ok@x> <never" "<c@x>"))
  (check-equal? #f (message-id-in "<a@x> <b@x>"))
  (check-equal? #f (message-id-in "<a\nb@x>")))

(test "the user's own lines are those outside a quotation, a signature and a forwarded message"
  (check-equal? '("Attached." "") (own-lines "Attached.\n> attached\n\n-- \nattached\n"))
  (check-equal? '("See below") (own-lines "See below\n---------- Forwarded message ----------\nattached\n")))

(test "quoted text has a mark on every line, and no blank after it on an empty one"
  (check-equal? "> a\n>\n> > b\n" (quoted-text "a\n\n> b\n")))

(test "a body is cleaned of what nobody sees, with each kind of line break as one"
  (check-equal? "a\nb\n\nc\td" (clean-body "a\r\nb\r\r\nc\t\x202e;\x0;d")))

(define (text-of html) (blocks->text (html->blocks html (lambda (address) #f) link-address)))

(test "HTML is quoted as text: paragraphs apart, lists marked, quotations marked, a link's address where its words do not give it"
  (check-equal? "One two\n\nThree\n" (text-of "<p>One <b>two</b></p><p>Three</p>"))
  (check-equal? "- a\n- b\n" (text-of "<ul><li>a</li><li>b</li></ul>"))
  (check-equal? "1. a\n   b\n2. c\n" (text-of "<ol><li>a<br>b</li><li>c</li></ol>"))
  (check-equal? "> a\n" (text-of "<blockquote>a</blockquote>"))
  (check-equal? "the plan <https://x.org/p> and https://y.org/\n"
    (text-of "<a href='https://x.org/p'>the plan</a> and <a href='https://y.org/'>https://y.org/</a>"))
  (check-equal? "[A cat] seen\n" (text-of "<img alt='A cat' src='cid:1'> seen"))
  (check-equal? "" (text-of "<style>p{}</style>")))
