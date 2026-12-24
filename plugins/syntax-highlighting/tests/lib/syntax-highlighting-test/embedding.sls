#!tuna
(plugin (syntax-highlighting-test embedding))
(import (test-runner) (document) (languages) (modes) (buffers) (jobs) (syntax-highlighting)
        (syntax-highlighting-test highlight) (syntax-highlighting-test marks) (hooks) (options) (tables))

(options:define-option base #f (lambda (v) (or (not v) (symbol? v))) "The face the host lays under each range's faces.")
(options:define-option absent-available? #f boolean? "Whether the absent language's highlighter can colour.")
(options:define-option malformed? #f boolean? "Whether the host gives its ranges a value of the wrong shape.")

(tables:define-table host-keymap "Keys.")
(hooks:define-hook host-hook "Setup.")
(modes:define-major-mode host (keymap host-keymap) (hook host-hook))
(languages:define-language "host" (mode host))

(tables:define-table echo-keymap "Keys.")
(hooks:define-hook echo-hook "Setup.")
(modes:define-major-mode echo (keymap echo-keymap) (hook echo-hook))
(languages:define-language "echo" (mode echo) (aliases "ec"))

(tables:define-table absent-keymap "Keys.")
(hooks:define-hook absent-hook "Setup.")
(modes:define-major-mode absent (keymap absent-keymap) (hook absent-hook))
(languages:define-language "absent" (mode absent))

(tables:define-table late-keymap "Keys.")
(hooks:define-hook late-hook "Setup.")
(modes:define-major-mode late (keymap late-keymap) (hook late-hook))
(languages:define-language "late" (mode late))

(languages:define-language "gatedlang" (mode syntax-highlighting-test/marks:gated))

(tables:define-table swapped-keymap "Keys.")
(hooks:define-hook swapped-hook "Setup.")
(modes:define-major-mode swapped (keymap swapped-keymap) (hook swapped-hook))
(languages:define-language "swapped" (mode swapped))

(tables:define-table switched-keymap "Keys.")
(hooks:define-hook switched-hook "Setup.")
(modes:define-major-mode switched (keymap switched-keymap) (hook switched-hook))
(languages:define-language "switched" (mode switched))
(languages:define-language "raiser" (mode syntax-highlighting-test/marks:raising))

(jobs:define-worker (%host input emit receive)
  (import (syntax-highlighting job) (syntax-highlighting-test highlight))
  (serve input emit receive make-host-highlight))

(jobs:define-worker (%marks input emit receive)
  (import (syntax-highlighting job) (syntax-highlighting-test highlight))
  (serve input emit receive make-marks-highlight))

(jobs:define-worker (%switched input emit receive)
  (import (syntax-highlighting job) (syntax-highlighting-test highlight))
  (serve input emit receive make-switched-highlight))

(jobs:define-worker (%echo input emit receive)
  (import (syntax-highlighting job) (syntax-highlighting-test highlight))
  (serve input emit receive make-echo-highlight))

(define %echoed '())

(define (echoed)
  (reverse %echoed))

(define (%echo-input buffer language data)
  (when data (set! %echoed (cons data %echoed)))
  (list (if data (string-length (car data)) 0)))

(define (%absent-input buffer language data)
  (and (absent-available?) (list "#")))

(define %sent '())

(define (sent)
  (let ([found (reverse %sent)])
    (set! %sent '())
    found))

(define (%note-send send job message)
  (when (and (pair? message) (memq (car message) '(open edit input close)) (not (string=? (format "~a" job) "#<job %host>")))
    (set! %sent (cons (list (car message) (cadr message)) %sent)))
  (send job message))

(define (hosted name text)
  (let ([b (buffers:make name text)])
    (modes:set-major-mode host b)
    b))

(tables:set! syntax-highlighting:highlighters host
  (syntax-highlighting:make-highlighter %host (list syntax-highlighting:faces syntax-highlighting:embedded)
    (lambda (buffer language data) (list (base) (malformed?)))))
(tables:set! syntax-highlighting:highlighters swapped
  (syntax-highlighting:make-highlighter %marks (list syntax-highlighting:faces syntax-highlighting-test/marks:parens)
    (lambda (buffer language data) (list "#"))))
(tables:set! syntax-highlighting:highlighters switched
  (syntax-highlighting:make-highlighter %switched (list syntax-highlighting:faces)
    (lambda (buffer language data) (list (string-append (getenv "HOME") "/gates/" (buffers:name buffer))))))
(tables:set! syntax-highlighting:highlighters echo
  (syntax-highlighting:make-highlighter %echo (list syntax-highlighting:faces) %echo-input))
(tables:set! syntax-highlighting:highlighters absent
  (syntax-highlighting:make-highlighter %marks (list syntax-highlighting:faces syntax-highlighting-test/marks:parens)
    %absent-input))
(advice-add! jobs:send! %note-send)
