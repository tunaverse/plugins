#!tuna
(import (tuna) (test) (processes) (processes-test holding))

(test "a plugin that asks for its programs is told of one whose holder still starts, once it has"
  (let ([id (processes-test/holding:kept "started-program")] [r (processes-test/holding:make-recorder)])
    (check-equal? (list id) (map processes:held-id (processes-test/holding:held)))
    (processes:stop! (processes-test/holding:reattach r id))
    (check-equal? -1 (processes-test/holding:wait-for-exit r))))
