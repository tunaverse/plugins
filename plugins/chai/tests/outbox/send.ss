#!tuna
(import (tuna) (test-user) (chai-test) (chai client) (chai) (chat) (chat conversation) (chat-test) (chat-test pictures))

(define png
  (bytevector 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 6 0 0 0 31 21 196 137 0 0 0 13 73 68 65 84
    120 218 99 252 255 255 63 3 0 5 254 2 254 167 53 107 22 0 0 0 0 73 69 78 68 174 66 96 130))

(chai-test:join!)

(define s (chai-test:started))

(chai-test:ask-and-wait! s "before")
(chai-test:write-file! (string-append (getenv "HOME") "/chai.pid") (number->string (chai-test:hang-chai!)))
(chat-test/pictures:paste! "shot.png" "image/png" png)
(chai-test:waiting-for (lambda () (pair? (chai-test:texts "chat-attachment"))))
(chai-test:say! "written and not answered")
(chai-test:waiting-for (lambda () (pair? (chai-test:texts "chat-queued"))))
