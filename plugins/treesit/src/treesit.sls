#!tuna
(plugin treesit)
(import (syntax-highlighting) (syntax) (buffers) (document) (jobs) (languages) (modes) (views) (ask) (treesit highlight) (hooks)
        (options) (tables) (timers) (syntax-tree))

(define %self (current-owner))

(options:define-option excluded-captures
  '(variable variable.member function.call function.method.call constructor module operator
    punctuation.bracket punctuation.delimiter)
  (lambda (v) (and (list? v) (for-all symbol? v)))
  "Capture names drawn plain, each naming exactly one capture. Read in each buffer."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option query-folders '("~/.config/tuna/queries/")
  (lambda (v) (and (list? v) (for-all string? v)))
  "Folders searched first for a grammar's query files, before those of the loaded plugins and nvim-treesitter's."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option max-tree-size (* 2 1024 1024) (lambda (v) (and (integer? v) (exact? v) (>= v 0)))
  "The most bytes of text a buffer may have for its syntax tree to be shown. The whole text is parsed again after each run of edits, in a job that takes many times its size in memory. Read in each buffer; colours have no such limit.")

(module %internals
  (grammars-folder nvim-treesitter-queries plugin-query-folders stamped expanded tell-once! tell-once-for! problem-text)

  (define (grammars-folder)
    (string-append (or (getenv "HOME") "") "/.local/share/tuna/grammars"))

  ;; A plugin's own files sit in its folder beside its module, where Chez
  ;; finds the module's source.
  (define (plugin-folder module)
    (let-values ([(source object found?)
                  (default-library-search-handler 'treesit module (library-directories) (library-extensions))])
      (and source (string-append (path-parent source) "/" (symbol->string (car (last-pair module)))))))

  (define nvim-treesitter-queries
    (string-append (plugin-folder '(treesit)) "/nvim-treesitter/runtime/queries"))

  ;; As Neovim searches every runtime-path entry's queries/, every loaded
  ;; module's folder is searched, in load order, so a language plugin
  ;; ships query files without importing treesit, a language that borrows
  ;; a grammar gets its lender's, and a configuration that changes a fact
  ;; leaves them in use. A module's folder does not move, so it is looked
  ;; up once; whether it holds queries is asked each time.
  (define module-queries (make-hashtable equal-hash equal?))

  (define (plugin-query-folders)
    (filter (lambda (queries) (and queries (file-directory? queries)))
            (map (lambda (module)
                   (unless (hashtable-contains? module-queries module)
                     (hashtable-set! module-queries module
                       (let ([folder (plugin-folder module)]) (and folder (string-append folder "/queries")))))
                   (hashtable-ref module-queries module #f))
                 (loaded-modules))))

  ;; A job compiles its query files again only when what it is sent
  ;; changes, so a file edited in place must change the input. A file gone
  ;; since it was found has no time; the job reports it when reading it.
  (define (stamped file)
    (cons file
          (guard (c [(i/o-error? c) #f])
            (let ([t (file-modification-time file)])
              (cons (time-second t) (time-nanosecond t))))))

  (define (expanded folder)
    (if (and (fx>= (string-length folder) 2) (string=? (substring folder 0 2) "~/"))
        (string-append (or (getenv "HOME") "") (substring folder 1 (string-length folder)))
        folder))

  (define (shown path)
    (let ([home (or (getenv "HOME") "")])
      (if (and (fx> (string-length home) 0)
               (fx> (string-length path) (string-length home))
               (string=? (substring path 0 (string-length home)) home)
               (char=? (string-ref path (string-length home)) #\/))
          (string-append "~" (substring path (string-length home) (string-length path)))
          path)))

  ;; A message told while a batch ends would show only when another
  ;; batch comes, so it goes in a task of its own.
  (define (tell! text)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (ask:message text))))))

  (define told (make-hashtable equal-hash equal?))

  (define (tell-once! key text)
    (unless (hashtable-contains? told key)
      (hashtable-set! told key #t)
      (tell! text)))

  (define told-buffers (make-weak-eq-hashtable))

  (define (tell-once-for! buffer text)
    (unless (eq-hashtable-contains? told-buffers buffer)
      (eq-hashtable-set! told-buffers buffer #t)
      (tell! text)))

  (define (capitalized s)
    (if (fx= (string-length s) 0)
        s
        (string-append (string (char-upcase (string-ref s 0))) (substring s 1 (string-length s)))))

  (define (problem-text grammar-name problem)
    (case (car problem)
      [(grammar-error)
       (format "Loading the tree-sitter grammar for ~a failed: ~a" grammar-name (caddr problem))]
      [(query-error)
       (let-values ([(file row column message) (apply values (cdr problem))])
         (format "~a highlights query: ~a at row ~a, column ~a (~a)" (capitalized grammar-name) message row column
           (shown file)))])))

(import %internals)

(define (grammar-file grammar)
  (unless (languages:grammar? grammar)
    (assertion-violation 'treesit:grammar-file "not a grammar" grammar))
  (or (languages:grammar-prebuilt grammar)
      (format "~a/libtree-sitter-~a-~a.so" (grammars-folder) (languages:grammar-name grammar)
        (substring (languages:grammar-commit grammar) 0 12))))

(define (%grammar-of language) (and language (languages:grammar-of language)))

;; Whether a language has a grammar entry at all: an entry of the wrong
;; shape still chooses this highlighter, whose input reports it once, so
;; a scroll or a choice does not report it again.
(define (%grammar-entry? language) (and language (tables:ref languages:grammar language #f) #t))

(jobs:define-worker (%highlighter input emit receive)
  (import (syntax-highlighting job) (treesit highlight))
  (let ([compiled (make-compiled-queries)])
    (serve input emit receive (lambda () (make-highlight compiled)))))

;; views gives the clients' ranges in no particular order; sorted, the
;; same ranges make an equal input, which is not sent again.
(define (%drawn-ranges buffer)
  (list-sort (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))
    (apply append (map views:drawn-ranges (views:showing buffer)))))

;; tree-sitter counts bytes in 32 bits.
(define (parsable-size? bytes)
  (unless (and (integer? bytes) (exact? bytes) (>= bytes 0))
    (assertion-violation 'treesit:parsable-size? "not a count of bytes" bytes))
  (<= bytes #xFFFFFFFF))

(define (%text-bytes buffer)
  (let ([doc (buffers:document buffer)])
    (document:offset doc (document:length doc) (document:unit bytes))))

(define (%highlight-input buffer language problems)
  (let ([grammar (%grammar-of language)]
        ;; A range of the buffer in another language is a document of its
        ;; own, at positions of its own and with none of the buffer's
        ;; brackets.
        [own? (equal? language (languages:of (modes:major-mode buffer)))])
    ;; A job's problems are the grammar's and its queries', which languages
    ;; may share.
    (when (and grammar problems)
      (for-each
        (lambda (problem)
          (tell-once! (if (eq? (car problem) 'grammar-error) (list 'grammar (cadr problem)) problem)
                      (problem-text (languages:grammar-name grammar) problem)))
        problems))
    (cond
      [(not grammar) #f]
      [(not (file-exists? (grammar-file grammar)))
       (when (languages:grammar-prebuilt grammar)
         (tell-once! (list 'missing (grammar-file grammar))
                     (format "No tree-sitter grammar for ~a at ~a" (languages:grammar-name grammar) (grammar-file grammar))))
       #f]
      [(not (parsable-size? (%text-bytes buffer)))
       (tell-once-for! buffer
         (format "Tree-sitter cannot parse ~a: its text is more than 4 GiB" (buffers:name buffer)))
       #f]
      [else
       (list (grammar-file grammar) (languages:grammar-name grammar)
             (map stamped
                  (query-files (append (map expanded (query-folders)) (plugin-query-folders)
                                       (list nvim-treesitter-queries))
                               (languages:grammar-name grammar) "highlights"))
             (excluded-captures)
             (if own? (%drawn-ranges buffer) '())
             (and own? (syntax:brackets-used? buffer)
                  (let ([pairs (syntax:mode-bracket-pairs (modes:major-mode buffer))]) (and (pair? pairs) pairs))))])))

(define highlighter
  (syntax-highlighting:make-highlighter %highlighter (list syntax-highlighting:faces syntax:brackets) %highlight-input))

(define (%input-changed! buffer)
  (let ([language (languages:of (modes:major-mode buffer))])
    (when (%grammar-entry? language)
      (syntax-highlighting:input-changed! buffer))))

(define (%choose-highlighter mode language)
  (and (%grammar-entry? language) highlighter))

;; A scroll needs only the input read again; update! would also start
;; again a buffer whose highlighter raised, and report it at every scroll.
(define (%drawn-ranges-changed view buffer) (%input-changed! buffer))

;; A plugin that loads may declare a language, or change its query files,
;; under buffers already open.
(define (%module-loaded loaded name)
  (loaded name)
  (for-each %input-changed! (buffers:all)))

(jobs:define-worker (%tree-job input emit receive)
  (import (treesit tree))
  (serve emit receive))

;; asked holds, by its question's number, how to resume each task that
;; waits for an answer.
(define-record-type %tree-reader
  (sealed #t)
  (fields (mutable job) asked (mutable timer)))

(define %current-reader #f)

(define %questions 0)

(define (%end-reader! r)
  (when (eq? %current-reader r) (set! %current-reader #f))
  (let-values ([(ids resumes) (hashtable-entries (%tree-reader-asked r))])
    (hashtable-clear! (%tree-reader-asked r))
    (vector-for-each
      (lambda (resume) (resume (lambda () (error 'treesit "the job that reads syntax trees ended"))))
      resumes)))

(define %rest-seconds 60)

;; A parse of a large text takes many times its size, so the job goes once
;; nobody has asked it for a while.
(define (%rest! r)
  (%tree-reader-timer-set! r
    (call-as-owner %self
      (lambda ()
        (timers:run-after %rest-seconds
          (lambda ()
            (when (eq? %current-reader r) (set! %current-reader #f))
            (jobs:stop! (%tree-reader-job r))))))))

(define (%wake-reader!)
  (let ([r (or %current-reader
               (let ([r (make-%tree-reader #f (make-eqv-hashtable) #f)])
                 (define (take! answer)
                   (let ([resume (hashtable-ref (%tree-reader-asked r) (car answer) #f)])
                     (hashtable-delete! (%tree-reader-asked r) (car answer))
                     (when (fx= (hashtable-size (%tree-reader-asked r)) 0) (%rest! r))
                     (resume (lambda ()
                               (if (and (pair? (cdr answer)) (eq? (cadr answer) 'failed))
                                   (error 'treesit (cddr answer))
                                   (cdr answer))))))
                 (%tree-reader-job-set! r
                   (call-as-owner %self (lambda () (jobs:start %tree-job #f take! (lambda (ended) (%end-reader! r))))))
                 (set! %current-reader r)
                 r))])
    (when (%tree-reader-timer r) (timers:cancel! (%tree-reader-timer r)))
    r))

(define (%ask-tree file name doc question argument)
  (let ([r (%wake-reader!)] [id %questions])
    (set! %questions (+ id 1))
    (suspend
      (lambda (resume)
        (hashtable-set! (%tree-reader-asked r) id resume)
        (jobs:send! (%tree-reader-job r) (list id file name doc question argument))))))

(define (%tree-node file name doc data)
  (define (node data)
    (let-values ([(kind start end role minor? problem count minor-count index children) (apply values data)])
      (syntax-tree:make-node kind start end
        (if children
            (map node children)
            (lambda () (map node (%ask-tree file name doc 'children index))))
        (syntax-tree:node-options [role role] [minor minor?] [problem problem] [count count] [minor-count minor-count]))))
  (node data))

(define (%ask-form buffer position)
  (let* ([grammar (%grammar-of (languages:of (modes:major-mode buffer)))] [doc (buffers:document buffer)]
         [file (grammar-file grammar)] [name (languages:grammar-name grammar)]
         [data (%ask-tree file name doc 'form position)])
    (and data (%tree-node file name doc data))))

(define %grammar-trees (syntax-tree:make-source "tree-sitter" %ask-form))

(define (%tree-source buffer)
  (let ([grammar (%grammar-of (languages:of (modes:major-mode buffer)))])
    (and grammar (file-exists? (grammar-file grammar))
         (if (<= (%text-bytes buffer) (min (max-tree-size) #xFFFFFFFF)) %grammar-trees "This file is too large for a syntax tree"))))

(hooks:add! syntax-tree:sources %tree-source 10)
(hooks:add! syntax-highlighting:choosers %choose-highlighter)
(hooks:add! views:drawn-ranges-changed %drawn-ranges-changed)
(advice-add! module-loaded %module-loaded)
