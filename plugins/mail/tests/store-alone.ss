(import (tuna) (test) (mail store))

(test "(mail store) loads alone, with no user-interface module and without (mail sync)"
  (check (pair? (module-definitions '(mail store))))
  (for-each (lambda (name) (check-equal? '() (module-definitions name)))
            '((mail sync) (mail) (views) (layout) (minibuffer) (completion) (echo-area) (modes) (ui))))
