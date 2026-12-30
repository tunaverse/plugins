#!tuna
(plugin shell-commands)
(import (runs) (compilation-errors) (processes) (minibuffer) (ask) (files) (file-operations) (layout) (views) (editing) (kill-ring) (buffers) (document)
        (modes) (commands) (keys) (completion) (hooks) (options) (tables) (saved))

(options:define-option compile-command "make -k " string?
  "The command line shell-commands:compile starts from, and the one shell-commands:recompile runs outside compile's buffers.")

(options:define-option compile-buffer-name (lambda () "*compilation*") procedure?
  "A procedure of no arguments that returns the name of the buffer builds run in.")

(define (%strings? v) (and (list? v) (for-all string? v)))

(saved:define-saved compile-history '() %strings?)

(saved:define-saved shell-command-history '() %strings?)

(tables:define-table compilation-keymap "Keys in the buffers builds run in.")

(hooks:define-hook compilation-mode-hook
  "Called in each buffer that turns on shell-commands:compilation-mode or a mode derived from it.")

(modes:define-major-mode compilation-mode
  (parent compilation-errors:mode)
  (lighter "Compilation")
  (keymap compilation-keymap)
  (hook compilation-mode-hook)
  (plugin-only #t))

(tables:define-table shell-command-keymap "Keys in the buffers shell-commands:async-shell-command runs in.")

(hooks:define-hook shell-command-mode-hook
  "Called in each buffer that turns on shell-commands:shell-command-mode or a mode derived from it.")

(modes:define-major-mode shell-command-mode
  (parent runs:mode)
  (lighter "Shell")
  (keymap shell-command-keymap)
  (hook shell-command-mode-hook)
  (plugin-only #t))

(define %output-buffer-name "*Shell Command Output*")

(define %async-buffer-name "*Async Shell Command*")

(define %text-kind (buffers:kind-name (buffers:constructor-kind buffers:text)))

(define (%read-line question initial history)
  (minibuffer:call-with-setup
    (lambda (p) (when initial (minibuffer:set-input! p initial)))
    (lambda () (minibuffer:read question history #f))))

(define (%check-line who line)
  (unless (string? line)
    (assertion-violation who "not a string" line))
  (when (for-all char-whitespace? (string->list line))
    (error who "no command line")))

(define (%here)
  (processes:options [directory (files:directory)]))

;; The view display-buffer gives may not have shown the buffer when the
;; run started, when runs placed the points of the views showing it.
(define (%show-run b)
  (let ([v (layout:display-buffer b)])
    (when (and (views:view? v) (eq? (views:buffer v) b) (buffers:with-buffer b (runs:follow-output?)))
      (views:set-point! v (fx- (document:length (buffers:document b)) 1)))
    b))

(define (save-buffers) (files:save-some-buffers (lambda (buffer) #t)))

(commands:define-command (compile [line (%read-line "Compile command: " (compile-command) compile-history)])
  "Runs LINE in the buffer shell-commands:compile-buffer-name names, after saving buffers, and offers it the next time."
  (%check-line 'shell-commands:compile line)
  (save-buffers)
  ;; A value that is neither the scope's own nor the setting is bound by
  ;; options:with, which would drop a new value at its end, as Emacs's
  ;; let drops what setq gives its binding; so it is left as it is.
  (unless (string=? line (compile-command))
    (cond
      [(options:local? compile-command) (options:set-local! compile-command line)]
      [(equal? (compile-command) (options:setting compile-command)) (options:set! compile-command line)]))
  (%show-run (runs:start ((compile-buffer-name)) line (%here) compilation-mode)))

(define (%compile-buffer? b)
  (and (runs:run-buffer? b) (modes:derived? (modes:major-mode b) compilation-mode)))

(commands:define-command (recompile [edit (commands:prefix-argument)])
  "Runs a build again: in compile's buffers their own run, elsewhere the current buffer's compile command; with a prefix argument, after editing the line."
  (save-buffers)
  (let ([b (buffers:current)])
    (if (%compile-buffer? b)
        (let ([line (if edit
                        (%read-line "Compile command: " (runs:command-text (runs:command b)) compile-history)
                        (runs:command b))])
          (%show-run (runs:start (buffers:name b) line (runs:options b) (modes:major-mode b))))
        (let* ([name ((compile-buffer-name))]
               [target (buffers:find name)]
               [line (if edit
                         (%read-line "Compile command: " (compile-command) compile-history)
                         (compile-command))])
          (%check-line 'shell-commands:recompile line)
          (%show-run
            (runs:start name line
              (if (and target (runs:run-buffer? target)) (runs:options target) (%here))
              compilation-mode))))))

(define (%compilation-buffer? b)
  (and (runs:run-buffer? b) (modes:derived? (modes:major-mode b) compilation-errors:mode)))

(commands:define-command (kill-compilation)
  "Stops the run in the current buffer when its mode derives from compilation-errors:mode, else the build in the buffer shell-commands:compile-buffer-name names."
  (let ([b (buffers:current)])
    (runs:stop
      (if (%compilation-buffer? b)
          b
          (let* ([name ((compile-buffer-name))] [named (buffers:find name)])
            (unless (and named (%compilation-buffer? named))
              (error 'shell-commands:kill-compilation (format "~a holds no build" name)))
            named)))))

(define (%output-root-line b)
  (let ([root (document:token (buffers:document b) 0)])
    (and (document:node? root) (eq? (document:node-kind root) %text-kind)
         (document:node-attribute root 'shell-command #f))))

(define (%output-directory b)
  (and (%output-root-line b)
       (document:node-attribute (document:token (buffers:document b) 0) 'directory #f)))

(define (%set-revert! b)
  (buffers:with-buffer b (options:set-local! buffers:revert-function shell-command-again)))

(define (%write-output! line directory text)
  (let ([datum (buffers:text (list (cons 'shell-command line) (cons 'directory directory)) text)]
        [b (buffers:find %output-buffer-name)])
    (let ([b (if b
                 (begin
                   (buffers:splice! b 0 (document:length (buffers:document b)) (document:from-datum datum))
                   b)
                 (buffers:make %output-buffer-name datum))])
      (buffers:set-modified! b #f)
      (%set-revert! b)
      b)))

(define (%no-output-message status)
  (cond
    [(eqv? status 0) "(Shell command succeeded with no output)"]
    [(> status 0) (format "(Shell command failed with code ~a and no output)" status)]
    [else (format "(Shell command killed by signal ~a and no output)" (- status))]))

;; One line goes to the echo area, which holds one; more show the buffer.
(define (%show-output! line directory text status)
  (let ([b (%write-output! line directory text)] [n (string-length text)])
    (define (one-line?)
      (let loop ([i 0])
        (cond
          [(fx= i n) #t]
          [(char=? (string-ref text i) #\newline) (fx= i (fx- n 1))]
          [else (loop (fx+ i 1))])))
    (cond
      [(fx= n 0) (ask:message (%no-output-message status))]
      [(one-line?)
       (ask:message (if (char=? (string-ref text (fx- n 1)) #\newline) (substring text 0 (fx- n 1)) text))]
      [else (layout:display-buffer b)])))

(define (%run-line line input)
  (let ([shell (runs:shell-in (files:directory))])
    (let-values ([(status out err)
                  (processes:run (car shell) (append (cdr shell) (list line)) input
                    (processes:options [directory (files:directory)] [environment (runs:environment)]))])
      (values status (utf8->string out)))))

(define (%without-ending line c)
  (let loop ([i (fx- (string-length line) 1)])
    (cond
      [(fx< i 0) #f]
      [(char-whitespace? (string-ref line i)) (loop (fx- i 1))]
      [(char=? (string-ref line i) c) (substring line 0 i)]
      [else #f])))

(define (%check-takes-text who b ranges)
  (for-each (lambda (range) (buffers:check-takes-text who b (car range) (cdr range))) ranges))

(define (%cursor-ranges view c)
  (let ([ranges (views:region-bounds view c)])
    (if (null? ranges) (let ([p (views:cursor-point c)]) (list (cons p p))) ranges)))

(define (%lines text)
  (let loop ([i 0] [from 0] [acc '()])
    (cond
      [(fx= i (string-length text)) (reverse (cons (substring text from i) acc))]
      [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring text from i) acc))]
      [else (loop (fx+ i 1) from acc)])))

(commands:define-command (shell-command [line (%read-line "Shell command: " #f shell-command-history)]
                                        [insert? (commands:prefix-argument)])
  "Runs LINE through the shell and shows its output, or with INSERT? puts it at each cursor; a line ending in & runs as shell-commands:async-shell-command."
  (%check-line 'shell-commands:shell-command line)
  (let ([async (%without-ending line #\&)])
    (if async
        (async-shell-command async)
        (let ([directory (files:directory)] [view (and insert? (views:current))])
          (when insert?
            (unless view
              (error 'shell-commands:shell-command "no view to insert in"))
            (%check-takes-text 'shell-commands:shell-command (views:buffer view)
              (map (lambda (c) (let ([p (views:cursor-point c)]) (cons p p))) (views:cursors view))))
          (let-values ([(status text) (%run-line line #f)])
            (if insert?
                (let ([b (views:buffer view)])
                  (editing:for-each-cursor view
                    (lambda (c p m)
                      (buffers:insert! b p text)
                      (editing:place-cursor! view c p #f))))
                (%show-output! line directory text status)))))))

(define (%anchored-range r) (cons (buffers:anchor-position (car r)) (buffers:anchor-position (cdr r))))

(define (%seen-bounds ranges) (cons (buffers:anchor-position (caar ranges)) (buffers:anchor-position (cdar (last-pair ranges)))))

(commands:define-command (shell-command-on-region [line (%read-line "Shell command on region: " #f shell-command-history)]
                                                  [replace? (commands:prefix-argument)])
  "Runs LINE once for each cursor's region, with the region as input, and shows the outputs, or with REPLACE? replaces each region with its own."
  (%check-line 'shell-commands:shell-command-on-region line)
  (let ([view (views:current)])
    (unless view
      (error 'shell-commands:shell-command-on-region "no view"))
    (editing:check-regions 'shell-commands:shell-command-on-region view)
    (let* ([b (views:buffer view)] [directory (files:directory)]
           [regions (map (lambda (c) (cons c (%cursor-ranges view c))) (views:cursors view))])
      (when replace?
        (%check-takes-text 'shell-commands:shell-command-on-region b (apply append (map cdr regions))))
      ;; A region of several ranges goes in with a final line break and
      ;; comes out with one taken off, so a rectangle's last line is a
      ;; line to the command and adds no empty line back, as Emacs does.
      ;; What a view hides of a range goes in and is replaced only with all
      ;; of the element it is in, or it would be lost with the user never
      ;; having seen it.
      (let* ([anchored (map (lambda (region)
                              (cons (car region)
                                    (map (lambda (r)
                                           (let ([seen (views:taken-ranges view (car r) (cdr r))])
                                             (map (lambda (r) (cons (buffers:anchor b (car r)) (buffers:anchor b (cdr r))))
                                                  (if (null? seen) (list (cons (car r) (car r))) seen))))
                                         (cdr region))))
                            regions)]
             [results
              (map (lambda (region)
                     (let* ([several? (pair? (cddr region))]
                            [input (kill-ring:text (list (editing:extract-region view (car region) (map %seen-bounds (cdr region)))))])
                       (let-values ([(status text) (%run-line line (if several? (string-append input "\n") input))])
                         (list status text several?))))
                   anchored)])
        (if replace?
            (for-each
              (lambda (region result)
                (let* ([bounds (map %anchored-range (apply append (cdr region)))]
                       [start (caar bounds)]
                       [text (cadr result)]
                       [text (if (and (caddr result) (fx> (string-length text) 0)
                                      (char=? (string-ref text (fx- (string-length text) 1)) #\newline))
                                 (substring text 0 (fx- (string-length text) 1))
                                 text)])
                  (for-each (lambda (r) (buffers:replace! b (car r) (cdr r) "")) (reverse bounds))
                  (editing:insert-region! view (car region) start (%lines text))
                  (editing:place-cursor! view (car region) start #f)))
              anchored results)
            (let ([text (apply string-append (map cadr results))]
                  [failure (find (lambda (result) (not (eqv? (car result) 0))) results)])
              (%show-output! line directory text (if failure (car failure) 0))))))))

(define (async-shell-command-buffer)
  (let ([busy (buffers:find %async-buffer-name)])
    (cond
      [(not (and busy (runs:run-buffer? busy) (not (runs:status busy)))) %async-buffer-name]
      [(ask:yes-or-no? "A command is running in the default buffer. Use a new buffer? ")
       (buffers:free-name %async-buffer-name)]
      [else (error 'shell-commands:async-shell-command "a command is running in the default buffer")])))

(commands:define-command (async-shell-command [line (%read-line "Async shell command: " #f shell-command-history)])
  "Runs LINE through the shell as the user's run, in the buffer shell-commands:async-shell-command-buffer names."
  (%check-line 'shell-commands:async-shell-command line)
  (%show-run (runs:start (async-shell-command-buffer) line (%here) shell-command-mode)))

;; As Emacs's dired--star-or-qmark-p, a * or ? alone between blanks, or
;; `?` anywhere, stands for files; the shell reads the others.
(define (%file-marks line)
  (define n (string-length line))
  (define (blank? i) (or (fx< i 0) (fx>= i n) (memv (string-ref line i) '(#\space #\tab))))
  (define (at? i c) (and (fx< i n) (char=? (string-ref line i) c)))
  (let loop ([i 0] [stars '()] [questions '()] [others '()])
    (cond
      [(fx= i n) (values (reverse stars) (reverse questions) others)]
      [(and (at? i #\`) (at? (fx+ i 1) #\?) (at? (fx+ i 2) #\`))
       (loop (fx+ i 3) stars (cons (cons i (fx+ i 3)) questions) others)]
      [(not (or (at? i #\*) (at? i #\?))) (loop (fx+ i 1) stars questions others)]
      [(not (and (blank? (fx- i 1)) (blank? (fx+ i 1)))) (loop (fx+ i 1) stars questions (cons (string-ref line i) others))]
      [(at? i #\*) (loop (fx+ i 1) (cons (cons i (fx+ i 1)) stars) questions others)]
      [else (loop (fx+ i 1) stars (cons (cons i (fx+ i 1)) questions) others)])))

(define (%with-files line marks files)
  (if (null? marks)
      (string-append line " " files)
      (let loop ([at 0] [marks marks] [acc '()])
        (if (null? marks)
            (apply string-append (reverse (cons (substring line at (string-length line)) acc)))
            (loop (cdar marks) (cdr marks) (cons* files (substring line at (caar marks)) acc))))))

(define (%proceed-with? others)
  (or (null? others)
      (let* ([c (if (memv #\* others) #\* #\?)] [n (length (filter (lambda (other) (char=? other c)) others))])
        (ask:y-or-n? (format "~a of `~a` will not be substituted. Proceed? " (if (fx= n 1) "1 occurrence" (format "~a occurrences" n)) c)))))

(define (%joined parts separator)
  (apply string-append (car parts) (fold-right (lambda (part rest) (cons* separator part rest)) '() (cdr parts))))

;; A shell returns once the last command of a list ends, so wait keeps it
;; until those in the background have ended too.
(define (%line-for-files line stars questions names at-once?)
  (let ([files (map runs:shell-quote-argument names)])
    (cond
      [(pair? stars) (%with-files line stars (%joined files " "))]
      [(null? (cdr files)) (%with-files line questions (car files))]
      [else
       (let ([lines (map (lambda (file) (%with-files line questions file)) files)])
         (if at-once?
             (string-append (%joined lines " & ") " & wait")
             (%joined lines "; ")))])))

(define (%holds? folder path)
  (or (string=? folder "/")
      (let ([n (string-length folder)])
        (and (fx> (string-length path) n) (string=? (substring path 0 n) folder) (char=? (string-ref path n) #\/)))))

(define (%common-folder paths)
  (let loop ([folder (path-parent (car paths))])
    (if (for-all (lambda (path) (%holds? folder path)) (cdr paths)) folder (loop (path-parent folder)))))

;; A name that starts with a dash would be read as a switch.
(define (%name-from folder path)
  (let ([name (substring path (if (string=? folder "/") 1 (fx+ (string-length folder) 1)) (string-length path))])
    (if (char=? (string-ref name 0) #\-) (string-append "./" name) name)))

(define (%run-on-files! who paths typed async?)
  (unless (and (list? paths) (pair? paths) (for-all string? paths))
    (assertion-violation who "not a list of paths" paths))
  (%check-line who typed)
  (let* ([background (%without-ending typed #\&)] [async? (or async? (and background #t))] [line (or background typed)]
         [in-turn (%without-ending line #\;)] [line (or in-turn line)])
    (%check-line who line)
    (let-values ([(stars questions others) (%file-marks line)])
      (when (and (pair? stars) (pair? questions))
        (error who "* and ? cannot both stand for files in one line"))
      (if (%proceed-with? others)
          (let* ([folder (%common-folder paths)]
                 [line (%line-for-files line stars questions (map (lambda (path) (%name-from folder path)) paths) (and async? (not in-turn)))])
            (options:with ([files:directory-override (cons (buffers:current) folder)])
              (if async? (async-shell-command line) (shell-command line #f))))
          (ask:message "(No command run)")))))

(define (%read-line-for-files start)
  (let ([paths (file-operations:chosen-paths)])
    (values paths
      (file-operations:ask-about paths
        (lambda (named) (%read-line (format "~a on ~a: " start named) #f shell-command-history))))))

(commands:define-command (shell-command-on-files [(paths line) (%read-line-for-files "!")])
  "Runs LINE on PATHS in the folder that holds them, as shell-commands:shell-command runs a line: once for each, its name at the end or in place of each ?, or once with every name in place of each *."
  (%run-on-files! 'shell-commands:shell-command-on-files paths line #f))

(commands:define-command (async-shell-command-on-files [(paths line) (%read-line-for-files "&")])
  "Runs LINE on PATHS as shell-commands:shell-command-on-files does, as shell-commands:async-shell-command runs a line: for all the files at once, or one after another when LINE ends in ;."
  (%run-on-files! 'shell-commands:async-shell-command-on-files paths line #t))

(commands:define-command (shell-command-again)
  "Runs the command line the current buffer's root holds again, as shell-commands:shell-command does."
  (let ([line (%output-root-line (buffers:current))])
    (unless line
      (error 'shell-commands:shell-command-again "the buffer holds no command line"))
    (shell-command line #f)))

(define (%set-recompile) (options:set-local! buffers:revert-function recompile))

;; A command run with M-& is watched as its output arrives, where a
;; build's errors are read from the top.
(define (%follow-output) (options:set-local! runs:follow-output? #t))

(hooks:add! compilation-mode-hook %set-recompile)
(hooks:add! shell-command-mode-hook %follow-output)
(hooks:add! files:directory-finders %output-directory)
(tables:set! commands:command-modes shell-command-again '())
(keys:bind! keys:global "M-!" shell-command)
(keys:bind! keys:global "M-|" shell-command-on-region)
(keys:bind! keys:global "M-&" async-shell-command)
(keys:bind! completion:region-action-keymap "|" shell-command-on-region)
(tables:set! commands:region-commands shell-command-on-region #t)
;; Loading a module takes back its local values in every scope, and the
;; output buffer has no mode whose hook would set them again.
(for-each (lambda (b) (when (%output-root-line b) (%set-revert! b))) (buffers:all))

(for-each (lambda (command) (tables:set! commands:command-modes command (list file-operations:lists-files?)))
  (list async-shell-command-on-files shell-command-on-files))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list compile kill-compilation recompile))
