#!tuna
(import (tuna) (database definitions))

(database/definitions:put! (database/definitions:make "live" 'postgres '(("host" . "db") ("user" . "app")) '(ssh "bastion") 'production 'file))
