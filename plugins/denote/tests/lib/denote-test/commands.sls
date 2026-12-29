#!tuna
(plugin (denote-test commands))
(import (tuna) (options) (ask) (keys) (commands) (buffers) (document) (views) (layout) (files) (files-test) (hooks) (minibuffer)
        (test-user) (test-runner) (completion) (completion-test picking) (denote) (denote notes)
        (only (host) host-set-modified-time!))

(define %said '())

(define (take-said!)
  (let ([said (reverse %said)])
    (set! %said '())
    said))

(define (home name) (files-test:expand (string-append "~/n/" name)))

(define (write! name text) (files-test:write-text! (home name) text))

(define (read-text name) (files-test:read-text (home name)))

;; Files written one after another share a modified time or differ, as the
;; file system keeps times, so a test that depends on their order sets them.
(define (set-modified! name seconds)
  (let ([errno (host-set-modified-time! (home name) seconds)])
    (unless (eqv? errno 0) (error 'set-modified! "not set" name errno))))

(define (setup!)
  (files-test:folder! "~/n")
  (options:set! denote/notes:folders '("~/n"))
  (options:set! ask:message-writer (lambda (text) (set! %said (cons text %said))))
  (keys:bind! keys:global "C-c n" denote:keymap)
  (denote/notes:refresh!))

(define (current) (views:buffer (layout:selected-view)))

(define (text) (document:text (buffers:document (current))))

(define (visit! name)
  (layout:switch-to-buffer (files:visit (home name))))

;; A command reads before it answers, so a test waits for the prompt the
;; key opens.
(define (press! keys)
  (test-user:press! keys))

(define (prompt-with keys)
  (test-user:press! keys)
  (test-runner:wait-until minibuffer:current-prompt))

(define (type! string)
  (test-user:type! string))

;; The keys, then a wait until the command they ran has ended.
(define (finish! keys command)
  (completion-test/picking:press-until-ended! keys command))

(define (question)
  (minibuffer:prompt-question (minibuffer:current-prompt)))

(define (input)
  (minibuffer:input (minibuffer:current-prompt)))

(define (quit!)
  (test-user:press! "C-g")
  (test-runner:wait-until (lambda () (not (minibuffer:current-prompt)))))
