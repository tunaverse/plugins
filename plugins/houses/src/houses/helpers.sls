(library (houses helpers)
  (export contains? reason)
  (import (chezscheme) (only (plugins conditions) condition-text))

  (define (contains? text part)
    (let ([n (string-length part)] [end (string-length text)])
      (let loop ([i 0])
        (and (<= (+ i n) end)
             (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

  ;; What C says, without the name of who raised it, which means nothing to
  ;; the user.
  (define (reason c)
    (condition-text (if (condition? c) (apply condition (remp who-condition? (simple-conditions c))) c))))
