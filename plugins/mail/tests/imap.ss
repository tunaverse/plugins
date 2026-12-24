#!tuna
(import (tuna) (test) (mail imap))

(define (shown folders) (map (lambda (b) (list (server-folder-name b) (server-folder-path b))) folders))

(test "a server's folders are read from its list, and named as they stand on this computer"
  (check-equal? '(("INBOX" "INBOX") ("Sent Items" "Sent Items") ("Work/2026" "Work/2026") ("Entw&APw-rfe" "Entw&APw-rfe") ("a\"b" #f))
    (shown (read-folders '("* LIST (\\HasNoChildren) \"/\" INBOX" "* LIST (\\Sent) \"/\" \"Sent Items\"" "* LIST () \"/\" Work/2026"
                         "* LIST (\\Noselect) \"/\" Shared" "* LIST () \"/\" Entw&APw-rfe" "* LIST () \"/\" \"a\\\"b\"" "250 ok" "* LIST () \"/\" {4}")
             "")))
  (check-equal? '(("INBOX" "INBOX") ("INBOX.Sent" "Sent") ("INBOX.Work.2026" "Work/2026") ("Other.Box" #f))
    (shown (read-folders '("* LIST () \".\" INBOX" "* LIST () \".\" INBOX.Sent" "* LIST () \".\" INBOX.Work.2026" "* LIST () \".\" Other.Box") "INBOX."))))

(test "a folder a server names to lead out of the account's, or into mbsync's file, is none"
  (check-equal? (make-list 12 #f)
    (map server-folder-path
      (read-folders
        (map (lambda (name) (string-append "* LIST (\\Trash) \".\" " name))
             '("\"...home\"" "\"a/../../b\"" "\"../b\"" "\"a.cur\"" "\"new\"" "\"a*\"" "\"100%\"" "\"!INBOX\"" "\"a\tb\"" "&AC8-etc" "&AC4ALgAv-x" "a&AAo-b"))
        ""))))

(test "a folder's name in IMAP's UTF-7 is decoded, and one that is not stays"
  (check-equal? '("Entwürfe" "a&b" "日本語" "&" "&x" "&APw" "plain")
    (map utf7->string '("Entw&APw-rfe" "a&-b" "&ZeVnLIqe-" "&-" "&x" "&APw" "plain"))))

(define (roles . lines) (folder-roles (read-folders lines "")))

(test "a role's folder is the one the server marks, else one with a usual name"
  (check-equal? '((sent . "Verschickt") (drafts . "Drafts") (trash . "Deleted Items") (spam . "Junk"))
    (roles "* LIST () \"/\" Drafts" "* LIST () \"/\" Sent" "* LIST (\\HasNoChildren \\Sent) \"/\" Verschickt" "* LIST () \"/\" \"deleted\""
           "* LIST () \"/\" \"Deleted Items\"" "* LIST (\\Junk) \"/\" Junk"))
  (check-equal? '() (roles "* LIST () \"/\" INBOX")))

(define-syntax values-of (syntax-rules () [(_ e) (call-with-values (lambda () e) list)]))

(test "the namespace, the abilities and a folder's count are read, and what is not told is #f"
  (check-equal? '("INBOX." ".") (values-of (read-namespace '("* NAMESPACE ((\"INBOX.\" \".\")) NIL NIL"))))
  (check-equal? '("" #f) (values-of (read-namespace '("* NAMESPACE NIL NIL NIL"))))
  (check-equal? '("" #f) (values-of (read-namespace '())))
  (check-equal? '("IMAP4rev1" "STATUS=SIZE") (read-capabilities '("* CAPABILITY IMAP4rev1 STATUS=SIZE")))
  (check-equal? '(12 3400) (values-of (read-status '("* STATUS \"a (b\" (MESSAGES 12 SIZE 3400)"))))
  (check-equal? '(12 #f) (values-of (read-status '("* STATUS INBOX (MESSAGES 12)"))))
  (check-equal? '(#f #f) (values-of (read-status '("* STATUS INBOX (MESSAGES x)" "* STATUS INBOX"))))
  (check-equal? '(#f #f) (values-of (read-status '()))))

(test "a name with quotes is quoted for the server"
  (check-equal? "\"a\\\"b\\\\c\"" (quoted-name (car (read-folders '("* LIST () \"/\" \"a\\\"b\\\\c\"") "")))))
