#!tuna
(import (tuna) (test) (database definitions))

(test "the definition is as it was put"
  (let ([d (database/definitions:named "live")])
    (check-equal? '(postgres (("host" . "db") ("user" . "app")) (ssh "bastion") production file)
      (list (database/definitions:kind d) (database/definitions:settings d) (database/definitions:reach d) (database/definitions:environment d) (database/definitions:password d)))))
