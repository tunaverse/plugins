#!tuna
(import (tuna) (test-runner) (buffers) (files) (files-test) (undo-log) (scratch) (processes) (terminal) (runs))

(define folder (files-test:expand "~/work"))
(mkdir folder)
(files-test:write-text! "~/work/open.txt" "open\n")
(buffers:replace! (files:visit (files-test:expand "~/work/open.txt")) 1 1 "unsaved ")
(buffers:replace! (scratch:make "*notes*") 1 1 "jotted")
(define run (runs:start "*run*" "echo one; until [ -e go ]; do sleep 0.1; done; echo two" (processes:options [directory folder])))
(define sleeper (terminal:start '("sleep" "60") (processes:options [directory folder])))
(test-runner:wait-until (lambda () (and (processes:pid (terminal:process sleeper)) (processes:pid (runs:process run)))))
(call-with-output-file "sleep-pid" (lambda (p) (write (processes:pid (terminal:process sleeper)) p)))
