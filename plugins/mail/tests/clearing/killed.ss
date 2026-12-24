#!tuna
(import (tuna) (processes) (mail store) (mail-test maildir))

(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(advice-add! mail/store:%index!
  (lambda (next hooks?) (processes:run "kill" (list "-KILL" (number->string (get-process-id))))))

(mail/store:archive '("m4@shop.example" "m5@example.net") "2 threads")
