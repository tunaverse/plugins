#!tuna
(import (tuna) (test) (auto-mode) (modes) (python) (buffers) (hooks) (options) (tables) (modes-test text)
        (auto-mode-test declared) (auto-mode-test modes))

(define b (buffers:make "b" "x"))
(define archive auto-mode-test/modes:archive)
(define text modes-test/text:mode)
(define make auto-mode-test/declared:make)

(define (raised? who message)
  (lambda (c) (and (who-condition? c) (eq? who (condition-who c)) (equal? message (condition-message c)))))

(test "mode-for-name gives what choose gives for every rule that reads only the name"
  (tables:set! auto-mode:file-names "tar.gz" archive)
  (tables:set! auto-mode:file-names "*.local" archive)
  (options:set! auto-mode:default-mode text)
  (let ([names '("/p/Makefile" "/p/x.MK" "a.py" "a.py~" "a.py.~1~" "a.py.~HEAD~1~" "a.py.orig.bak" "a.py.1.2" "x.tar.gz" "x.local"
                 "/p/Dockerfile.dev" "/p/.env.example" "/h/.ssh/config" "/p/x.devfile" "plain" "" "." "/" "src/" "été.py")])
    (check-equal? (map (lambda (name) (auto-mode:choose b name)) names) (map auto-mode:mode-for-name names))
    (check-equal? (list make python:mode archive archive text)
                  (map auto-mode:mode-for-name '("/p/Makefile" "a.py.orig.bak" "x.tar.gz" "x.local" "plain"))))
  (options:unset! auto-mode:default-mode)
  (check-equal? modes:fundamental (auto-mode:mode-for-name "plain")))

(test "an entry that is a procedure of a buffer is skipped, and the next rule for the name decides"
  (define (looks buffer name) (error 'looks "called"))
  (tables:set! auto-mode:file-names "conf.py" looks)
  (tables:set! auto-mode:file-names "settings.*" looks)
  (tables:set! auto-mode:file-names "mk" looks)
  (check-equal? (list python:mode python:mode make) (map auto-mode:mode-for-name '("conf.py" "settings.py" "x.mk")))
  (for-each (lambda (name) (tables:remove! auto-mode:file-names name)) '("conf.py" "settings.*" "mk")))

(test "choosers other than the file name's are not asked"
  (define (everything buffer name) text)
  (hooks:add! auto-mode:choosers everything -100)
  (check-equal? (list text python:mode) (list (auto-mode:choose b "a.py") (auto-mode:mode-for-name "a.py")))
  (hooks:remove! auto-mode:choosers everything))

(test "the default mode is the global one, whatever the current buffer sets"
  (buffers:with-buffer b
    (options:set-local! auto-mode:default-mode text)
    (check-equal? (list text modes:fundamental) (list (auto-mode:choose b "plain") (auto-mode:mode-for-name "plain")))))

(test "mode-for-name checks its argument"
  (check-raises (raised? 'auto-mode:mode-for-name "not a string") (auto-mode:mode-for-name 'name)))
