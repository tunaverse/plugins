#!tuna
(import (tuna) (test) (test-runner) (only (plugins library-lines) runs-on?)
        (only (deps manifest) read-manifest manifest-systems))

(define plugins (test-runner:plugins-folder))

(test "the plugins whose own code works on Linux only say so, and no other plugin names a system"
  (check-equal? '(machine sensors system-processes test-browser voice)
    (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b)))
      (filter (lambda (name)
                (let ([file (format "~a/~a/chez.manifest" plugins name)])
                  (and (file-exists? file)
                       (not (runs-on? (manifest-systems (call-with-input-file file (lambda (p) (read-manifest p file))))
                              'macos)))))
              (map string->symbol (filter (lambda (entry) (file-directory? (string-append plugins "/" entry)))
                                          (directory-list plugins)))))))
