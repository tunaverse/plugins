#!tuna
(plugin file-operations-test)
(import (test-runner) (test-user) (eval-test caught-reports) (hooks) (tables) (keys) (modes) (buffers) (layout) (files) (files-test) (files-test trash)
        (file-operations))

(tables:define-table keymap "Keys in a buffer whose file commands act on the paths a test chose.")

(hooks:define-hook mode-hook "Called in each such buffer when its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Chosen") (keymap keymap) (hook mode-hook))

(tables:define-table derived-keymap "Keys of the derived mode.")

(hooks:define-hook derived-mode-hook "Called in each buffer of the derived mode when its mode is set.")

(modes:define-major-mode derived-mode (parent mode) (lighter "Derived") (keymap derived-keymap) (hook derived-mode-hook))

(define %chosen '())

(define %prefix #f)

(define (%paths view prefix)
  (set! %prefix prefix)
  (if (null? %chosen) (error 'file-operations-test:paths "nothing is chosen") %chosen))

(define (choose! . paths) (set! %chosen (map files-test:expand paths)))

(define (chosen-with) %prefix)

(define %folders (make-weak-eq-hashtable))

(define (%folder-of b) (eq-hashtable-ref %folders b #f))

(define open!
  (case-lambda
    [(folder) (open! folder mode)]
    [(folder its-mode)
     (let ([b (buffers:make (format "~a in ~a" (modes:lighter its-mode) folder) "")])
       (eq-hashtable-set! %folders b (files-test:expand folder))
       (modes:set-major-mode its-mode b)
       (layout:switch-to-buffer b)
       b)]))

(define (write! . paths) (for-each (lambda (path) (files-test:write-text! path (string-append (path-last path) "\n"))) paths))

;; A command that works on files pauses for a job, so it goes on after the
;; keys have settled.
(define (summary)
  (let ([said '()])
    (test-runner:wait-until (lambda () (set! said (files-test:take-said!)) (pair? said)))
    (test-user:settle)
    said))

(define (said keys)
  (files-test:take-said!)
  (test-user:press! keys)
  (summary))

(define (asked-and-said keys)
  (files-test:questions)
  (let ([said (said keys)])
    (list (files-test:questions) said)))

(define (%sentence c)
  (if (format-condition? c) (apply format (condition-message c) (condition-irritants c)) (condition-message c)))

(define (refusal keys)
  (files-test:take-said!)
  (map %sentence (eval-test/caught-reports:awaited 1 (lambda () (test-user:press! keys)))))

(define %operations '())

(define (%shown path) (and path (files:abbreviated-path path)))

(define (%note operation pairs)
  (set! %operations
    (cons (cons operation (map (lambda (pair) (list (%shown (car pair)) (%shown (cdr pair)))) pairs))
          %operations)))

(define (take-operations!)
  (let ([operations (reverse %operations)])
    (set! %operations '())
    operations))

(define (operations-after keys)
  (take-operations!)
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (pair? %operations)))
  (test-user:settle)
  (take-operations!))

(tables:set! file-operations:path-finders mode %paths)
(hooks:add! files:directory-finders %folder-of)
(hooks:add! file-operations:after-operation %note)
(keys:bind! keymap "D" file-operations:delete)
(keys:bind! keymap "S-<delete>" file-operations:delete-permanently)
(keys:bind! keymap "R" file-operations:rename)
(keys:bind! keymap "C" file-operations:copy)
(keys:bind! keymap "S" file-operations:make-symbolic-link)
(keys:bind! keymap "%" file-operations:rename-matching)
(keys:bind! keymap "+" file-operations:make-folder)
(keys:bind! keymap "f" file-operations:make-file)
(keys:bind! keymap "w" file-operations:copy-names-as-kill)
