#!tuna
(import (tuna) (test) (languages) (treesit) (program-requests))

(define (begins? prefix s)
  (and (>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(languages:define-grammar python (git "https://example.invalid/python" "293fdc02038ee2bf0e2e206711b69c90ac0d413f"))

(test "a kind of request's launcher is in XDG_CACHE_HOME"
  (check-equal? (string-append (getenv "XDG_CACHE_HOME") "/tuna/request-probe")
    (program-requests:launcher
      (program-requests:define-kind "probe" '() (lambda (request) "") (lambda (request) (void))))))

(test "a grammar built from source goes in Tuna's data folder"
  (check (begins? (string-append (getenv "XDG_DATA_HOME") "/tuna/grammars/") (treesit:grammar-file python))))
