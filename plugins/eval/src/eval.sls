#!tuna
(plugin eval)
(import (hooks) (options) (tables) (saved))
;; The plugin's options take the names of Chez's printer parameters, so
;; Chez's go by others.
(import (plugins) (plugins scripts) (chez-scheme) (chez-scheme-completion) (buffers) (document) (views) (files) (commands) (keys)
        (editing) (syntax) (echo-area) (minibuffer) (completion) (ask)
        (rename (only (chezscheme) print-length print-level)
                (print-length chez-print-length) (print-level chez-print-level)))

(define (%limit? v) (or (not v) (and (fixnum? v) (fx>= v 0))))

(options:define-option print-length 12 %limit?
  "The most elements of a list or vector eval:show-result writes; #f writes them all.")

(options:define-option print-level 4 %limit?
  "The deepest nesting of lists and vectors eval:show-result writes; #f writes every level.")

(saved:define-saved expression-history '() (lambda (v) (and (list? v) (for-all string? v))))

(tables:define-table expression-keymap "Added to the prompt of eval:expression.")

(hooks:define-hook expression-prompt-started
  "Called with the prompt of eval:expression in its setup, before minibuffer:prompt-started.")

(define (%datum form) (if (annotation? form) (annotation-stripped form) form))

(define (%starts-with? prefix s)
  (let ([n (string-length prefix)])
    (and (fx<= n (string-length s)) (string=? prefix (substring s 0 n)))))

(define (%split-path s)
  (let loop ([chars (string->list s)] [part '()] [parts '()])
    (cond
      [(null? chars) (reverse (cons (list->string (reverse part)) parts))]
      [(char=? (car chars) #\/) (loop (cdr chars) '() (cons (list->string (reverse part)) parts))]
      [else (loop (cdr chars) (cons (car chars) part) parts)])))

;; Paths are compared as strings with the library roots, which are
;; absolute and have no "." or ".." parts and no repeated "/".
(define (%normal-path path)
  (let* ([home (getenv "HOME")]
         [path (if (and home (%starts-with? "~/" path))
                   (string-append home (substring path 1 (string-length path)))
                   path)])
    (let loop ([parts (%split-path (if (path-absolute? path) path (string-append (current-directory) "/" path)))]
               [kept '()])
      (cond
        [(null? parts)
         (if (null? kept)
             "/"
             (call-with-string-output-port
               (lambda (p) (for-each (lambda (part) (put-char p #\/) (put-string p part)) (reverse kept)))))]
        [(member (car parts) '("" ".")) (loop (cdr parts) kept)]
        [(string=? (car parts) "..") (loop (cdr parts) (if (null? kept) kept (cdr kept)))]
        [else (loop (cdr parts) (cons (car parts) kept))]))))

(define (%tuna-file? path)
  (and (file-exists? path)
       (call-with-input-file path (lambda (p) (equal? (get-string-n p 6) "#!tuna")))))

;; A file under a library root is the module its path names only if the
;; lookup finds that file for the name; an earlier root may hold another.
(define (%path-module who path)
  (exists
    (lambda (root)
      (let ([prefix (string-append (car root) "/")])
        (and (%starts-with? prefix path)
             (let ([name (map string->symbol
                              (%split-path (path-root (substring path (string-length prefix) (string-length path)))))])
               (let-values ([(source object found?)
                             (default-library-search-handler who name (library-directories) (library-extensions))])
                 (cond
                   [(not source) #f]
                   [(string=? (%normal-path source) path) name]
                   [(%tuna-file? path) (errorf who "~a is not a module: module ~s is ~a" path name source)]
                   [else #f]))))))
    (filter (lambda (root) (string? (car root))) (library-directories))))

;; where is a path, #f, or the name of a loaded plugin.
(define (%evaluator where)
  (let* ([path (and (string? where) (%normal-path where))]
         [module (if (pair? where) where (and path (%path-module 'eval:eval-text path)))])
    (cond
      [module
       (lambda (form)
         (let ([datum (%datum form)])
           (unless (plugin-heading? datum)
             (eval-in-module datum module))))]
      [else
       (let ([owner (%script-owner path)])
         (lambda (form) (call-as-owner owner (lambda () (plugins:eval-form form)))))])))

(define (%script-owner path)
  (if (and path (%configuration? (%normal-path path))) (plugins:configuration-owner) (plugins:repl-owner)))

(define (%evaluate-forms next evaluate)
  (let loop ([results (list (void))])
    (let ([form (next)])
      (if (eof-object? form)
          (apply values results)
          (loop (call-with-values (lambda () (evaluate form)) list))))))

(define (%configuration? path) (string=? path (plugins:configuration-file)))

;; Only a whole text that is no plugin's file, and not the configuration's,
;; can be made a plugin by its first form.
(define (%whole-reader text path)
  (let ([path (and path (%normal-path path))])
    (if (and path (or (%configuration? path) (%path-module 'eval:eval-text path)))
        (form-reader text path)
        (script-reader text (or path "text")))))

(define eval-text
  (case-lambda
    [(text) (eval-text text #f)]
    [(text path)
     (unless (string? text) (assertion-violation 'eval:eval-text "not a string" text))
     (unless (or (not path) (string? path)) (assertion-violation 'eval:eval-text "not a path" path))
     (%evaluate-forms (%whole-reader text path) (%evaluator path))]))

(define (%procedure-definition? form defined)
  (and (pair? form) (eq? (car form) 'define) (pair? (cdr form))
       (let ([head (cadr form)])
         (or (pair? head)
             (and (symbol? head) (pair? (cddr form)) (null? (cdddr form))
                  (or (memq head defined)
                      (let ([expr (caddr form)])
                        (and (pair? expr) (memq (car expr) '(lambda case-lambda))))))))))

(define (%module-forms path)
  (let ([next (form-reader (call-with-input-file path get-string-all) path)])
    (let loop ([forms '()])
      (let ([form (next)])
        (if (eof-object? form)
            (remp plugin-heading? (reverse forms))
            (loop (cons (%datum form) forms)))))))

;; Chez's own definition forms define syntax, record types or values, which
;; the module's compiled code used as it compiled.
(define %chez-definers
  '(define-syntax define-values define-record-type define-record define-enumeration define-condition-type
    define-ftype define-structure))

;; Only procedures change while Tuna runs: a form that defines one with
;; define, or with a definer macro, which defines with define-public, is
;; evaluated in the module. Every other form takes effect when Tuna
;; restarts, a value, a macro, a record type or an import included.
(define (%eval-module-file path module)
  (define (procedure-names)
    (map (lambda (d) (string->symbol (%unqualified (symbol->string (car d))))) (module-definitions module)))
  (let ([before (procedure-names)])
    (let loop ([forms (%module-forms path)] [evaluated '()] [skipped '()])
      (if (null? forms)
          (let ([added (filter (lambda (name) (not (memq name before))) (procedure-names))])
            (values (length evaluated) (length (filter (lambda (name) (memq name added)) evaluated)) (reverse skipped)))
          (let ([form (car forms)])
            (cond
              [(and (pair? form) (eq? (car form) 'begin) (list? form))
               (loop (append (cdr form) (cdr forms)) evaluated skipped)]
              ;; A module file always holds its imports, so counting them
              ;; would name a restart after every evaluation.
              [(and (pair? form) (eq? (car form) 'import))
               (loop (cdr forms) evaluated skipped)]
              [(or (%procedure-definition? form before)
                   (and (pair? form) (symbol? (car form)) (not (eq? (car form) 'define))
                        (not (memq (car form) %chez-definers)) (%definer? (car form))))
               (eval-in-module form module)
               (loop (cdr forms) (cons (%definition-name form) evaluated) skipped)]
              [else (loop (cdr forms) evaluated (cons (%definition-name form) skipped))]))))))

(define (%unqualified s)
  (let loop ([i (fx- (string-length s) 1)])
    (cond
      [(fx< i 0) s]
      [(char=? (string-ref s i) #\:) (substring s (fx+ i 1) (string-length s))]
      [else (loop (fx- i 1))])))

(define (%count n singular) (format "~a ~a~a" n singular (if (= n 1) "" "s")))

(define (%module-file-message module evaluated added skipped)
  (let* ([names (filter values skipped)]
         [shown (if (> (length names) 3) (list-head names 3) names)]
         [others (- (length skipped) (length shown))]
         [parts (append (map symbol->string shown)
                        (if (= others 0) '() (list (%count others (if (null? shown) "form" "other form")))))])
    (string-append
      (format "Evaluated ~a in ~s" (%count evaluated "definition") module)
      (if (= added 0) "" (format ", ~a of them new" added))
      (if (null? parts)
          ""
          (format "; not evaluated: ~a, which ~a when Tuna restarts"
            (if (null? (cdr parts))
                (car parts)
                (format "~{~a~^, ~} and ~a" (reverse (cdr (reverse parts))) (car (reverse parts))))
            (if (= (length skipped) 1) "applies" "apply"))))))

(define (%eval-file path)
  (let* ([path (%normal-path path)] [module (%path-module 'eval:eval-file path)])
    (cond
      [(and module (member module (loaded-modules)))
       (let-values ([(evaluated added skipped) (%eval-module-file path module)])
         (%module-file-message module evaluated added skipped))]
      [module (load-module! module) #f]
      [else
       (%run-script (call-with-input-file path get-string-all) path)])))

;; The forms run as the configuration's do at start: each one that raises is
;; reported and the next runs, up to one that does not read.
(define (%run-script text path)
  (let ([next (%whole-reader text path)] [owner (%script-owner path)])
    (let loop ([forms '()])
      (let ([form (guard (c [(lexical-violation? c) (report c) (eof-object)]) (next))])
        (cond
          [(eof-object? form) (%made-text (reverse forms))]
          [else
           (call-as-owner owner
             (lambda () (plugins:call-reporting form (lambda () (plugins:eval-form form)) void)))
           (loop (cons (%datum form) forms))])))))

(define (eval-file path)
  (unless (string? path) (assertion-violation 'eval:eval-file "not a path" path))
  (%eval-file path)
  (void))

(define (%write-values port vs)
  (unless (null? vs)
    (write (car vs) port)
    (for-each (lambda (v) (newline port) (write v port)) (cdr vs))))

;; Written whole first, since a port such as the echo area's may do work
;; for each write, and a large value is many small writes.
(define (%written vs length level)
  (parameterize ([print-graph #t] [chez-print-length length] [chez-print-level level])
    (call-with-string-output-port (lambda (port) (%write-values port vs)))))

(define (show-result port results)
  (unless (and (output-port? port) (textual-port? port))
    (assertion-violation 'eval:show-result "not a textual output port" port))
  (unless (list? results)
    (assertion-violation 'eval:show-result "not a list" results))
  (let ([shown (remq (void) results)])
    (if (and (null? shown) (not (and (port-has-port-position? port) (> (port-position port) 0))))
        (display "No value" port)
        (display (%written shown (print-length) (print-level)) port))))

(define (%definer? head)
  (let ([name (%unqualified (symbol->string head))])
    (or (string=? name "define")
        (and (fx> (string-length name) 7) (string=? (substring name 0 7) "define-")))))

(define (%first-symbol x)
  (cond
    [(symbol? x) x]
    [(pair? x) (or (%first-symbol (car x)) (%first-symbol (cdr x)))]
    [else #f]))

(define (%definition-name form)
  (and (pair? form) (symbol? (car form)) (%definer? (car form)) (pair? (cdr form))
       (%first-symbol (cadr form))))

;; Only text that eval-text has read already comes here, so it reads.
(define (%last-form text)
  (let ([next (form-reader text "text")])
    (let loop ([last #f])
      (let ([form (next)])
        (if (eof-object? form) (%datum last) (loop form))))))

;; A definition's value is void, where Emacs's defun returns the symbol
;; it defines, which M-: shows; so a definition shows its name.
(define (%shown text results)
  (let ([name (and (for-all (lambda (v) (eq? v (void))) results) (%definition-name (%last-form text)))])
    (if name (list name) results)))

;; Code that reads from the current input port would otherwise wait on
;; Tuna's standard input, in C, where no quit reaches it.
(define (%evaluate thunk)
  (let ([port (echo-area:open-output-port)])
    (let ([results (parameterize ([current-output-port port] [current-input-port (open-input-string "")])
                     (call-with-values thunk list))])
      (values port results))))

(define (%insert! who vs)
  (let ([view (views:current)])
    (unless view
      (error who "no view to insert in"))
    (let ([text (%written vs #f #f)])
      (views:set-point! view (buffers:insert! (views:buffer view) (views:point view) text)))))

;; A warning counts as a report, since what is shown after it would replace
;; it on the echo area's one line.
(define %reports 0)

;; Unlike a definition, a plugin form does nothing that shows until its
;; plugin is imported.
(define (%made-text forms)
  (let ([names (remp (lambda (name) (member name (loaded-modules))) (map plugin-form-name (filter plugin-form? forms)))])
    (and (pair? names)
         (format "Made ~{~s~^ and ~}; (import~{ ~s~}) runs ~a" names names (if (null? (cdr names)) "it" "them")))))

(define (%show-or-insert who text evaluate prefix)
  (let ([reports %reports])
    (let-values ([(port results) (%evaluate evaluate)])
      (let ([shown (%shown text results)])
        (cond
          [(%made-text (list (%last-form text))) => (lambda (made) (display made port))]
          [(and prefix (not (eq? prefix '-))) (%insert! who shown)]
          ;; "No value" would replace what was reported on the way.
          [(or (= reports %reports) (pair? (remq (void) shown))) (show-result port shown)])))))

(define %expression-prompts (make-weak-eq-hashtable))

(define (%read-expression)
  (minibuffer:call-with-setup
    (lambda (p)
      (eq-hashtable-set! %expression-prompts p #t)
      (minibuffer:add-keymap! p expression-keymap)
      (expression-prompt-started p))
    (lambda () (minibuffer:read "Eval: " expression-history #f))))

(commands:define-command (expression [text (%read-expression)] [prefix (commands:prefix-argument)])
  "Evaluates TEXT as (repl) and shows its values, or with a PREFIX other than - inserts them at point."
  (unless (string? text)
    (assertion-violation 'eval:expression "not a string" text))
  (%show-or-insert 'eval:expression text (lambda () (eval-text text)) prefix))

;; Chez's reader ends its message with the position, in a format of its
;; own; the prompt shows the position by moving point there.
(define (%reader-message c)
  (let ([message (condition-message c)] [irritants (if (irritants-condition? c) (condition-irritants c) '())])
    (cond
      [(and (equal? message "~? at char ~a of ~s") (fx= (length irritants) 4))
       (apply format (car irritants) (cadr irritants))]
      [else (guard (e [(not (cancelled? e)) message]) (apply format message irritants))])))

(define (%after-space text from)
  (let loop ([i from])
    (if (and (fx< i (string-length text)) (char-whitespace? (string-ref text i))) (loop (fx+ i 1)) i)))

(define (%expression-problem text)
  (let ([port (open-input-string text)]
        [sfd (make-source-file-descriptor "expression" (open-bytevector-input-port (string->utf8 text)))])
    (guard (c [(lexical-violation? c) (values (%reader-message c) (port-position port))])
      (let-values ([(first end) (get-datum/annotations port sfd 0)])
        (if (eof-object? first)
            (values "no expression" (string-length text))
            (guard (c [(lexical-violation? c) (values "text after the expression" (%after-space text end))])
              (let ([next (car (call-with-values (lambda () (get-datum/annotations port sfd end)) list))])
                (cond
                  [(eof-object? next) (values #f #f)]
                  [(annotation? next) (values "text after the expression" (source-object-bfp (annotation-source next)))]
                  [else (values "text after the expression" (%after-space text end))]))))))))

;; Emacs pushes a mark before moving point to the text after the
;; expression; in Tuna a mark makes an active region, so none is set.
(commands:define-command (exit-expression)
  "Ends the prompt of eval:expression with its input when it reads as one expression; otherwise says why and moves point to where reading stopped."
  (let ([p (minibuffer:current-prompt)])
    (unless p
      (assertion-violation 'eval:exit-expression "no prompt waits"))
    (let ([text (minibuffer:input p)])
      (let-values ([(problem at) (%expression-problem text)])
        (if problem
            (let ([v (minibuffer:prompt-view p)])
              (when v (views:set-point! v (fx+ (minibuffer:input-start p) at)))
              (minibuffer:message! p problem))
            (minibuffer:exit! p text))))))

;; Every prompt is a node of one buffer, so no local entry can tell M-:'s
;; prompt from another.
(define (%expression-name-region)
  (let ([p (minibuffer:current-prompt)] [v (views:current)])
    (and p v (eq-hashtable-ref %expression-prompts p #f)
         (minibuffer:buffer? (views:buffer v))
         (fx<= (minibuffer:input-start p) (views:point v) (minibuffer:input-end p))
         (chez-scheme-completion:name-region))))

(define (%current-region who)
  (let ([view (views:current)])
    (unless view
      (error who "no view"))
    (editing:check-regions who view)
    (let ([p (views:point view)] [m (views:mark view)])
      (values (views:buffer view) (fxmin p m) (fxmax p m)))))

;; A read error's or a syntax error's place is in the text of this name.
(define (%source buffer) (or (files:path buffer) (buffers:name buffer)))

(define (%first-form text path start)
  (let ([form (guard (c [(lexical-violation? c) #f]) ((form-reader text path start)))])
    (and (annotation? form) form)))

;; The plugin form position is inside of, if there is one.
(define (%plugin-form-around buffer position)
  (let-values ([(start end) (syntax:top-level-form buffer position)])
    (and start (fx< start position)
         (let* ([doc (buffers:document buffer)]
                [form (%first-form (document:text doc 0 end) (%source buffer) (string-length (document:text doc 0 start)))])
           (and form (plugin-form? (%datum form)) form)))))

;; The name of the plugin whose text position is in, by the form around it
;; or by the buffer's first form. A plugin's file has its plugin by its
;; path.
(define (%plugin-around buffer position)
  (cond
    [(%plugin-form-around buffer position)
     => (lambda (form)
          (let ([name (plugin-form-name (%datum form))]) (and (member name (loaded-modules)) name)))]
    [(and (files:path buffer) (%path-module 'eval:region (%normal-path (files:path buffer)))) #f]
    [(%first-form (document:text (buffers:document buffer) 0 (document:length (buffers:document buffer))) (%source buffer) 0)
     => (lambda (form)
          (and (plugin-heading? (%datum form))
               (let ([name (plugin-form-name (%datum form))])
                 (unless (member name (loaded-modules))
                   (error 'eval:region "the plugin this buffer makes has not run; evaluate the buffer and import it first" name))
                 name)))]
    [else #f]))

(commands:define-command (region [(buffer start end) (%current-region 'eval:region)])
  "Evaluates the forms of BUFFER's text from START to END, in order, and shows the output and the last form's values."
  (unless (buffers:buffer? buffer)
    (assertion-violation 'eval:region "not a buffer" buffer))
  (let ([doc (buffers:document buffer)])
    (unless (and (fixnum? start) (fixnum? end) (fx<= 0 start end (document:length doc)))
      (assertion-violation 'eval:region "not a range of the buffer" (list start end)))
    (let* ([from (string-length (document:text doc 0 start))] [text (document:text doc 0 end)] [plugin (%plugin-around buffer start)])
      (%show-or-insert 'eval:region (substring text from (string-length text))
        (lambda ()
          (%evaluate-forms (form-reader text (%source buffer) from) (%evaluator (or plugin (files:path buffer)))))
        #f))))

(define (%definition-at-point)
  (let ([view (views:current)])
    (unless view
      (error 'eval:definition "no view"))
    (let*-values ([(buffer point) (values (views:buffer view) (views:point view))]
                  [(start end) (syntax:top-level-form buffer point)])
      (unless start
        (error 'eval:definition "no form at point"))
      (let ([own (%own-form buffer point)])
        (if own
            (let ([position (lambda (i) (document:position (buffers:document buffer) i (document:unit characters)))])
              (values buffer (position (source-object-bfp own)) (position (source-object-efp own))))
            (values buffer start end))))))

;; The place of the form at point among those of a plugin form around it.
;; One whose plugin has not run is evaluated whole, since there is nothing
;; in the plugin to change.
(define (%own-form buffer point)
  (let ([form (%plugin-form-around buffer point)])
    (and form (member (plugin-form-name (%datum form)) (loaded-modules))
         (let ([at (string-length (document:text (buffers:document buffer) 0 point))])
           (exists
             (lambda (part)
               (and (annotation? part)
                    (let ([source (annotation-source part)])
                      (and (fx<= (source-object-bfp source) at (source-object-efp source)) source))))
             (cddr (annotation-expression form)))))))

(commands:define-command (definition [(buffer start end) (%definition-at-point)])
  "Evaluates the top-level form at point, or the next one, as eval:region does the region's. Inside the form of a plugin that has run, it is the plugin's own form at point."
  (region buffer start end))

(define (%note-report report c)
  (set! %reports (+ %reports 1))
  (report c))

(commands:define-command (buffer [buffer (buffers:current)])
  "Evaluates BUFFER whole, as its file when it visits one, asking to save it first, then says so when nothing was reported meanwhile. In a loaded module's file it redefines or adds each procedure the file defines and evaluates nothing else."
  (unless (buffers:buffer? buffer)
    (assertion-violation 'eval:buffer "not a buffer" buffer))
  (let* ([path (files:path buffer)] [file? (and path (file-exists? path))] [reports %reports])
    (when (and file? (buffers:modified? buffer) (ask:y-or-n? (format "Save ~a first? " (buffers:name buffer))))
      (files:save-buffer buffer))
    (let-values ([(port results)
                  (%evaluate
                    (lambda ()
                      (if file?
                          (%eval-file path)
                          (let ([text (document:text (buffers:document buffer))])
                            (if (and path (%path-module 'eval:buffer (%normal-path path)))
                                (begin (eval-text text path) #f)
                                (%run-script text (%source buffer)))))))])
      (when (= reports %reports)
        (let ([told (car results)])
          (if told
              (echo-area:message! "~a" told)
              (echo-area:message! "Evaluated the ~a buffer" (buffers:name buffer))))))))

(keys:bind! keys:global "M-:" expression)
(keys:bind! chez-scheme:keymap "C-M-x" definition)
(keys:bind! chez-scheme:keymap "C-c C-r" region)
(keys:bind! chez-scheme:keymap "C-c C-k" buffer)
(keys:bind! expression-keymap "RET" exit-expression)
(keys:bind! expression-keymap "C-j" exit-expression)
(keys:bind! expression-keymap "TAB" completion:complete-at-point)
(keys:bind! completion:region-action-keymap "e" region)
(keys:bind! completion:expression-action-keymap "e" region)
(keys:bind! completion:expression-action-keymap "RET" region)
(keys:bind! completion:name-action-keymap "e" region)
(tables:set! commands:region-commands region #t)
(hooks:add! completion:find-region %expression-name-region)
(advice-add! report %note-report)
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list region buffer))
(tables:set! commands:command-modes exit-expression (list minibuffer:mode))
