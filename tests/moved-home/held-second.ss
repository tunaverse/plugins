#!tuna
(import (tuna) (test) (test-runner) (buffers) (document) (files) (files-test) (undo-log) (scratch) (processes) (terminal) (terminal-test) (runs) (runs-test))

(define folder (files-test:expand "~/work"))

(define (text b) (document:text (buffers:document b)))

(test "a file has its unsaved edits, and a scratch buffer its text"
  (test-runner:wait-until (lambda () (and (files:buffer-visiting (files-test:expand "~/work/open.txt")) (buffers:find "*notes*"))))
  (check-equal? "unsaved open\n" (text (files:buffer-visiting (files-test:expand "~/work/open.txt"))))
  (check-equal? "jotted" (substring (text (buffers:find "*notes*")) 0 6)))

(test "a run goes on, and runs again in its folder"
  (test-runner:wait-until (lambda () (let ([b (buffers:find "*run*")]) (and b (runs:run-buffer? b) (runs:process b)))))
  (let ([b (buffers:find "*run*")])
    (check-equal? folder (processes:options-directory (runs:options b)))
    (files-test:write-text! "~/work/go" "")
    (check-equal? 0 (runs-test:ended b))))

(test "a terminal has its program and its folder"
  (let ([t (terminal-test:running "*sleep*")])
    (check-equal? (list (call-with-input-file "sleep-pid" read) folder) (list (processes:pid (terminal:process t)) (terminal:directory t)))
    (processes:stop! (terminal:process t))))
