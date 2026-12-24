#!tuna
(plugin (entries helper))
(define (shout name) (putprop 'entries 'shouted (cons name (getprop 'entries 'shouted '()))))

(define (wrap text name) (string-append "[" (text name) "]"))
