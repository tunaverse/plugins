#!tuna
(import (tuna) (test) (files))

(define (safe name) (files:safe-file-name name "attachment"))

(define (utf8-length s) (bytevector-length (string->utf8 s)))

(define (refused-with message)
  (lambda (c)
    (and (assertion-violation? c) (eq? 'files:safe-file-name (condition-who c)) (string=? message (condition-message c)))))

(test "an empty name gives the default"
  (check-equal? "attachment" (safe ""))
  (check-equal? "download" (files:safe-file-name "" "download")))

(test ". .. and ... give the default"
  (check-equal? '("attachment" "attachment" "attachment") (map safe '("." ".." "..."))))

(test "a path keeps only its last part, after / or \\, as RFC 2183 and RFC 6266 ask; a final separator leaves nothing"
  (check-equal? '("authorized_keys" "b" "r.pdf" "attachment" "x")
    (map safe '("../../.ssh/authorized_keys" "a/b" "C:\\Users\\bob\\r.pdf" "dir/" "a\\..\\x"))))

(test "NUL, C0 controls, DEL and C1 controls each become _, so the words they parted stay apart"
  (check-equal? '("a_b" "a_b.pdf" "a_b" "a_b" "a__b")
    (map safe '("a\x0;b" "a\nb.pdf" "a\x7F;b" "a\x85;b" "a\r\tb"))))

(test "format characters, the bidirectional controls among them, and line and paragraph separators each become _"
  (check-equal? '("invoice_fdp.exe" "a_b_" "a_b" "_a" "a_b" "a_b" "a_b")
    (map safe '("invoice\x202E;fdp.exe" "a\x2066;b\x2069;" "a\x200B;b" "\xFEFF;a" "a\x2028;b" "a\x2029;b" "a\xAD;b"))))

(test "noncharacters each become _"
  (check-equal? '("a_b" "a_b" "a_b" "a_b" "a_b")
    (map safe '("a\xFDD0;b" "a\xFDEF;b" "a\xFFFE;b" "a\xFFFF;b" "a\x1FFFF;b"))))

(test ": * ? \" < > and | each become _, as FAT refuses them"
  (check-equal? '("Mtg 10_30.pdf" "a_______b")
    (map safe '("Mtg 10:30.pdf" "a*?\"<>|:b"))))

(test "dots, dashes, ~ and white space are removed from the start"
  (check-equal? '("bashrc" "rf" "foo" "a.pdf" "x" "a.pdf")
    (map safe '(".bashrc" "-rf" "~foo" "  a.pdf" "-.~ x" "\x3000;a.pdf"))))

(test "dots and white space are removed from the end"
  (check-equal? '("x.pdf" "x.pdf" "x-" "x~")
    (map safe '("x.pdf. " "x.pdf...  " "x-" "x~"))))

(test "a name of only _ and - gives the default"
  (check-equal? '("attachment" "attachment" "attachment" "attachment")
    (map safe '("\x1;\x2;" "__" "_-_" "-__"))))

(test "a name over 255 bytes of UTF-8 is cut between characters to 255, keeping its extension"
  (let ([accented (safe (string-append (make-string 300 #\xE9) ".pdf"))]
        [bare (safe (make-string 300 #\xE9))]
        [archive (safe (string-append (make-string 200 #\xE9) ".tar.gz"))])
    (check-equal? (string-append (make-string 125 #\xE9) ".pdf") accented)
    (check-equal? (make-string 127 #\xE9) bare)
    (check-equal? (string-append (make-string 124 #\xE9) ".tar.gz") archive)
    (check-equal? '(254 254 255) (map utf8-length (list accented bare archive)))))

(test "a cut name loses the dots and white space it then ends with"
  (check-equal? (string-append (make-string 240 #\x) ".pdf")
    (safe (string-append (make-string 240 #\x) (make-string 60 #\space) ".pdf"))))

(test "an extension of 255 bytes or more, or one that leaves its base no whole character, is dropped, leaving the base"
  (check-equal? '("a" "a" "\x1F600;")
    (map safe (list (string-append "a." (make-string 300 #\b)) (string-append "a." (make-string 254 #\b))
                    (string-append "\x1F600;." (make-string 252 #\b)))))
  (let ([fits (string-append "a." (make-string 253 #\b))])
    (check-equal? fits (safe fits))))

(test "a name in decomposed Unicode is composed to NFC"
  (check-equal? "\xE9;.txt" (safe "e\x301;.txt")))

(test "U+FFFD, which a decoder puts for bytes that are not UTF-8, is kept"
  (check-equal? '("a\xFFFD;b" "a\xFFFD;b") (list (safe "a\xFFFD;b") (safe (utf8->string #vu8(97 255 98))))))

(test "case, runs of inner spaces and extensions that run programs elsewhere are kept"
  (check-equal? '("Report.PDF" "a   b.pdf" "x.desktop" "x.lnk" "x.url")
    (map safe '("Report.PDF" "a   b.pdf" "x.desktop" "x.lnk" "x.url"))))

(test "a name or default that is not a string raises not a string, and a default this procedure would change raises not a file name"
  (check-raises (refused-with "not a string") (files:safe-file-name 'report "attachment"))
  (check-raises (refused-with "not a string") (files:safe-file-name "report" #f))
  (for-each (lambda (default) (check-raises (refused-with "not a file name") (files:safe-file-name "report" default)))
            '("" "." "a/b" ".hidden" "a:b" "__" "x.")))
