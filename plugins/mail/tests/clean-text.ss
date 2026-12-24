#!tuna
(import (tuna) (test) (mail html))

(test "a text is put on one line, its white space as single spaces and none at its ends"
  (check-equal? "Re: the plan, again" (clean-text " Re: the\r\n\tplan,\x2028; again \n")))

(test "control, invisible and direction characters go"
  (check-equal? "invoicefdp.exe" (clean-text "invoice\x202e;fdp.exe"))
  (check-equal? "abcdefgh" (clean-text "a\x0;b\x1b;c\x7f;d\x200b;e\x2066;f\xfeff;g\x200f;\xad;h"))
  (check-equal? "" (clean-text "\x200b;\x202e;\x200d; \x7;")))

(test "a joiner stays where it shapes what it stands in, and goes where it stands in nothing"
  (check-equal? "می\x200c;خواهم" (clean-text "می\x200c;خواهم"))
  (check-equal? "👩\x200d;💻" (clean-text "👩\x200d;💻"))
  (check-equal? "a b" (clean-text "\x200c;a \x200c;\x200d;b")))

(test "letters of every script, accents and emoji stay"
  (for-each (lambda (s) (check-equal? s (clean-text s))) '("דנה כהן" "打ち合わせの日程" "Café ❄️ $92.00" "e\x301;")))

(test "a text is cut at 500 characters, or at the length asked for, and says so"
  (let ([cut (clean-text (make-string 100000 #\a))])
    (check-equal? 500 (string-length cut))
    (check-equal? (string-append (make-string 499 #\a) "…") cut))
  (check-equal? (make-string 500 #\a) (clean-text (make-string 500 #\a)))
  (check-equal? "ab c…" (clean-text "ab cd ef" 5))
  (check-equal? "ab cd" (clean-text "ab cd  " 5))
  (check-equal? 501 (string-length (clean-text (make-string 501 #\a) 1000))))
