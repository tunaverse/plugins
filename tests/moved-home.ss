#!tuna
(import (tuna) (test) (test-runner) (processes))
;; The files this one runs import them, so a system that does not load
;; them skips this file too.
(import (terminal) (runs) (git-changes) (file-tree))

(define (under name) (string-append (getenv "HOME") "/" name))

(define (made-home name)
  (test-runner:make-home! (under name) "moved-home/init.ss")
  (under name))

(define (passes file home data)
  (let-values ([(status output errors)
                (processes:run (car (command-line))
                  (list (string-append "--test-file=" (path-parent (test-runner:plugins-folder)) "/tests/moved-home/" file)) ""
                  (processes:options [directory home] [separate-stderr #t]
                    [environment (append (if data (list (cons "XDG_DATA_HOME" data)) '())
                                         (remp (lambda (v) (and data (string=? (car v) "XDG_DATA_HOME"))) (test-runner:home-environment home)))]))])
    (check-equal? "" (utf8->string errors))
    (check-equal? 0 status)))

(define (files-under folder)
  (apply append
    (map (lambda (name)
           (let ([path (string-append folder "/" name)]) (if (file-directory? path) (files-under path) (list path))))
         (directory-list folder))))

(define (holds? text part)
  (let ([n (string-length part)] [end (string-length text)])
    (let loop ([i 0]) (and (<= (+ i n) end) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define (naming home folder)
  (filter (lambda (file) (holds? (call-with-input-file file get-string-all) home)) (files-under folder)))

(test "a home folder renamed between two starts loses nothing plugins saved about the files in it, and no saved file names it"
  (let ([before (made-home "before")] [after (under "after")])
    (passes "first.ss" before #f)
    (check-equal? '() (naming before (string-append before "/.local/share/tuna/saved")))
    (rename-file before after)
    (passes "second.ss" after #f)))

;; A holder ends once its Tuna's data folder is gone, so only a data
;; folder outside home leaves a held program to find.
(test "a run and a terminal held while home is renamed go on in the renamed folder, and undo logs, scratch buffers and terminal screens are kept in the data folder"
  (let ([before (made-home "held-before")] [after (under "held-after")] [data (under "held-data")])
    (mkdir data)
    (passes "held-first.ss" before data)
    (for-each
      (lambda (name)
        (check (pair? (files-under (string-append data "/tuna/" name))))
        (check (not (file-exists? (string-append before "/.local/share/tuna/" name)))))
      '("undo-log" "scratch" "terminal"))
    (rename-file before after)
    (passes "held-second.ss" after data)))
