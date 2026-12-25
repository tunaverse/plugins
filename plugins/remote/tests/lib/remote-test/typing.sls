#!tuna
(plugin (remote-test typing))
(import (test-runner) (test-user) (timers) (options) (web) (haml) (files) (layout) (buffers) (processes) (status-line) (terminal) (terminal-test) (remote) (remote-test))

(define folder (string-append "/ssh:box:" remote-test:box "/"))
(define (there name) (string-append remote-test:box "/" name))

(define (start command) (terminal:start command (processes:options [directory folder])))

;; A program there that echoes nothing and keeps what reached it.
(define (keeper! name)
  (let ([t (start (list "sh" "-c" (format "stty raw -echo; echo ready; exec cat > '~a'" (there name))))])
    (terminal-test:show! t)
    (terminal-test:wait-for t "ready")
    t))

(define (reached name) (if (file-exists? (there name)) (remote-test:read-text (there name)) ""))

(define (type! . keys) (for-each (lambda (key) (test-user:press-together! key)) keys))

;; A C-g sooner after a loss goes on with nothing.
(define (go-on!)
  (timers:sleep 1)
  (type! "C-g"))

(define (paste! text) (web:post-input! (test-user:client) (list (cons "type" "paste") (cons "text" text))))

(define (shown? text) (and (terminal-test:index-of (test-user:element-text (test-user:screen)) text) #t))

(define (wait-until-shown text) (test-runner:wait-until (lambda () (shown? text)) (lambda () (test-user:element-text (test-user:screen)))))

;; What waits in the line is lost with it; the login after it is slow for
;; SECONDS.
(define (cut! seconds)
  (remote-test:ssh-first! (format "sleep ~a" seconds))
  (remote-test:signal-line! "-STOP"))

(define (mend!)
  (remote-test:ssh-first! ":")
  (test-runner:wait-until (lambda () (not (shown? "box waiting")))))
