#!tuna
(import (tuna) (test) (mail send))

(test "(mail send) loads with (mail store) and no user-interface module, and without (mail sync)"
  (check (pair? (module-definitions '(mail send))))
  (check (pair? (module-definitions '(mail store))))
  (for-each (lambda (name) (check-equal? '() (module-definitions name)))
            '((mail sync) (mail) (views) (layout) (minibuffer) (completion) (echo-area) (modes) (ui))))
