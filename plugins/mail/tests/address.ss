#!tuna
(import (tuna) (test) (mail address))

(define (read person) (call-with-values (lambda () (name-and-address person)) list))

(test "people are parted at commas, but for those inside quotes and angle brackets"
  (check-equal? '("\"Park, Dee\" <dee@x>" " ann@y" " <a,b@z>") (split-people "\"Park, Dee\" <dee@x>, ann@y,, <a,b@z>,"))
  (check-equal? '("\"a \\\", b\" <c@d>") (split-people "\"a \\\", b\" <c@d>"))
  (check-equal? '() (split-people " , ")))

(test "a name is read without its quotes and what they escape, and the address is the last between angle brackets"
  (check-equal? '("Park, Dee" "dee@x") (read "\"Park, Dee\" <dee@x>"))
  (check-equal? '("Dee \"DJ\" Park" "dee@x") (read "\"Dee \\\"DJ\\\" Park\" <dee@x>"))
  (check-equal? '("Bank <help@bank.example>" "eve@evil.example") (read "\"Bank <help@bank.example>\" <eve@evil.example>"))
  (check-equal? '("" "dee@x") (read " dee@x ")))

(test "a mailbox is a name and an address and nothing else, or #f"
  (for-each (lambda (pair) (check-equal? (cdr pair) (mailbox (car pair))))
    '(("dee@x.org" . (#f . "dee@x.org")) ("<dee@x.org>" . (#f . "dee@x.org")) ("Dee Park <dee@x.org>" . ("Dee Park" . "dee@x.org"))
      ("\"Park, Dee\" < dee@x.org >" . ("Park, Dee" . "dee@x.org")) ("Dee\x202e; <de\x200b;e@x.org>" . ("Dee" . "dee@x.org"))
      ("dee" . #f) ("dee@" . #f) ("@x.org" . #f) ("Dee dee@x.org" . #f) ("Dee <dee@x.org> or Ann" . #f) ("\"Dee <dee@x.org>" . #f)
      ("a@b.org <c@d.org> <e@f.org>" . #f) ("undisclosed-recipients:;" . #f) ("Dee <dee@x.org,eve@y.org>" . #f) ("" . #f))))
