#!tuna
(plugin file-picker)
(import (paths) (completion) (minibuffer) (files) (file-operations) (projects) (jobs) (ask) (layout) (commands) (keys) (buffers) (document) (views) (faces)
        (only (file-picker folders) name-starts restarted-name) (prefix (paths text) text:) (hooks) (options) (tables) (saved))

(define %self (current-owner))

(saved:define-saved file-name-history '() (lambda (v) (and (list? v) (for-all string? v))))

(options:define-option preview-delay 0 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds the selection of a recent file must rest before the file is previewed in the selected view; 0 previews at once.")

(tables:define-table keymap "Added to each prompt file-picker:read-file-name makes.")

(define (%ends-in-slash? path)
  (let ([n (string-length path)])
    (and (fx> n 0) (char=? (string-ref path (fx- n 1)) #\/))))

(define (%with-slash path) (if (%ends-in-slash? path) path (string-append path "/")))

(define (%after-last-slash input)
  (let loop ([i (string-length input)])
    (cond
      [(fx= i 0) 0]
      [(char=? (string-ref input (fx- i 1)) #\/) i]
      [else (loop (fx- i 1))])))

(define (%computer-name-start input start)
  (let ([colon (let loop ([i (fx+ start 1)])
                 (and (fx< i (string-length input)) (if (char=? (string-ref input i) #\:) i (loop (fx+ i 1)))))])
    (and colon (char=? (string-ref input start) #\/) (tables:ref jobs:computers (substring input (fx+ start 1) colon) #f)
         (fx+ colon 1))))

(define (%typed-lead input)
  (let-values ([(start computer-end name-start) (name-starts input)])
    (let ([after-slash (%after-last-slash input)])
      (or (and (fx= start computer-end) (fx<= after-slash (fx+ start 1)) (%computer-name-start input start))
          (fxmax computer-end after-slash)))))

(jobs:define-disk-worker (%folder-lister start input emit)
  (may-run-late)
  (import (file-picker folders))
  (emit (apply list-folder start input)))

(define-record-type %listing
  (sealed #t)
  (fields path typed (mutable job) (mutable answered?) (mutable answer)))

(define (%list-computers kind)
  (let ([names ((tables:ref jobs:computer-names (substring kind 1 (fx- (string-length kind) 1)) (lambda () '())))])
    (vector (string-length kind) kind (list->vector (map (lambda (name) (cons (string-append name ":/") #f)) names)))))

(define (%start-listing! listing partial? answered!)
  (define (end! answer)
    (%listing-job-set! listing #f)
    (%listing-answer-set! listing answer)
    (%listing-answered?-set! listing #t)
    (answered! listing))
  (let ([path (%listing-path listing)] [typed (%listing-typed listing)] [found #f])
    (call-as-owner %self
      (lambda ()
        (if path
            (guard (c [(not (cancelled? c)) (report c) (end! #f)])
              (%listing-job-set! listing
                (jobs:start %folder-lister path (list typed partial?)
                  (lambda (v)
                    (set! found (and v (vector (vector-ref v 0) (paths:name->path (vector-ref v 1) path) (vector-ref v 2)))))
                  (lambda (ended) (end! found)))))
            (spawn-task
              (lambda (restore)
                (end! (guard (c [(not (cancelled? c)) (report c) #f]) (%list-computers typed))))))))))

;; A folder is asked for once, by a job where it is, until the text leaves
;; it. The candidates of the folder before go at once, since a computer
;; may answer late and RET would take one of them meanwhile. A computer
;; the user has not said yes to is left alone, since a question would take
;; the keys he is typing. AGAIN, a box, is given a procedure that lists the
;; folder once he has.
(define (%folder-stream listing-for partial? again)
  (lambda (emit)
    (let ([current #f] [prefix ""])
      (define (stop!) (when (and current (%listing-job current)) (jobs:stop! (%listing-job current))))
      (define (give! listing)
        (when (eq? listing current)
          (let ([answer (%listing-answer listing)] [typed (%listing-typed listing)])
            (when answer
              (let* ([n (vector-ref answer 0)] [folder (vector-ref answer 1)]
                     [base (fx+ (fx- (string-length prefix) (string-length typed)) n)]
                     [slash? (and (%listing-path listing) (fx> base 0) (not (char=? (string-ref prefix (fx- base 1)) #\/)))])
                (emit (list 'base base))
                (when (and (fx> n 0) (fx= n (string-length typed))) (emit 'prefer-input))
                (emit (vector-map (lambda (entry)
                                    (vector (if slash? (string-append "/" (car entry)) (car entry))
                                            (string-append folder (car entry))
                                            (cdr entry)))
                                  (vector-ref answer 2))))))
          (emit 'done)))
      (define (list-typed! typed)
        (cond
          [(eof-object? typed) (stop!) (set! current #f)]
          [else
           (set! prefix typed)
           (emit 'clear)
           (let-values ([(path name) (listing-for typed)])
             (cond
               [(and path (jobs:needed-consent path)) (stop!) (set! current #f) (emit 'done)]
               [(and current (equal? path (%listing-path current)) (string=? name (%listing-typed current)))
                (when (%listing-answered? current) (give! current))]
               [else
                (stop!)
                (set! current (make-%listing path name #f #f #f))
                (%start-listing! current partial? give!)]))]))
      (set-box! again (lambda () (list-typed! prefix)))
      list-typed!)))

(define (%tail text start) (substring text start (string-length text)))

;; A path starting with / or ~ is this computer's, whichever folder the
;; read started from, as in Emacs. The folder a computer's name alone
;; stands for is asked for as its /, so that the / typed next asks nothing.
(define (%typed-listing start)
  (lambda (typed)
    (let-values ([(from computer-end name-start) (name-starts typed)])
      (let ([name (%tail typed name-start)])
        (cond
          [(fx< from computer-end)
           (values (string-append (substring typed from computer-end) "/") (if (string=? name "") "/" name))]
          [(eqv? (%computer-name-start typed from) (string-length typed)) (values #f name)]
          [(and (fx> (string-length name) 0) (memv (string-ref name 0) '(#\/ #\~))) (values "/" name)]
          [else (values start name)])))))

;; Text in a buffer names files of its file's computer, and no other
;; computer, where a person asked for none. It lists only a folder that
;; exists, as Cape's cape-file-directory-must-exist, so the region gives
;; way to the next entry wherever a slash is no file name.
(define (%listing-in folder)
  (lambda (typed)
    (let-values ([(from computer-end name-start) (name-starts typed)])
      (values folder (%tail typed from)))))

(define discarded 'file-picker.discarded)

(define (substitute-file-name name)
  (unless (string? name)
    (assertion-violation 'file-picker:substitute-file-name "not a string" name))
  (restarted-name name))

(define %file-name-prompts (make-weak-eq-hashtable))
(define %listers (make-weak-eq-hashtable))

(define (file-name-prompt? p)
  (unless (minibuffer:prompt? p)
    (assertion-violation 'file-picker:file-name-prompt? "not a prompt" p))
  (eq-hashtable-contains? %file-name-prompts p))

(buffers:define-layer %discarded (evaporate))

;; The face list draws the part as shadow inside its own face's element,
;; so a rule for file-picker.discarded alone restyles or hides it.
(define (%mark-discarded p)
  (when (file-name-prompt? p)
    (let ([at (minibuffer:input-start p)])
      (let-values ([(start computer-end name-start) (name-starts (minibuffer:input p))])
        (buffers:set-spans! (buffers:layer (views:buffer (minibuffer:prompt-view p)) %discarded)
          at (minibuffer:input-end p)
          (map (lambda (range) (list (fx+ at (car range)) (fx+ at (cdr range)) (list (cons 'face (list discarded faces:shadow)))))
               (filter (lambda (range) (fx< (car range) (cdr range)))
                       (list (cons 0 start) (cons computer-end name-start)))))))))

;; The prompt adds its input as typed, so a recalled entry would bring
;; back the part a ~/ or // discarded.
(define (%substitute-newest! h)
  (let ([entries (h)])
    (when (pair? entries)
      (let ([name (substitute-file-name (car entries))])
        (unless (string=? name (car entries))
          (saved:set! h (cons name (remove name (cdr entries)))))))))

;; Where the listing of what P's input names is asked for, or #f.
(define (%typed-path p)
  (let-values ([(path name) ((%typed-listing (eq-hashtable-ref %file-name-prompts p #f)) (minibuffer:input p))]) path))

(define (%computer-state-spans view client start end)
  (let ([p (minibuffer:current-prompt)])
    (if (and p (file-name-prompt? p) (eq? view (minibuffer:prompt-view p)))
        (let* ([path (%typed-path p)] [consent (and path (jobs:needed-consent path))]
               [text (if consent (string-append "TAB " (car consent)) (and path (jobs:computer-state path)))]
               [from (minibuffer:input-start p)] [to (minibuffer:input-end p)])
          (if (and text (fx< from to))
              (list (list from to (list (cons 'after (string-append " [" text "]")))))
              '()))
        '())))

(define read-file-name
  (case-lambda
    [(question) (read-file-name question (files:directory) #f file-name-history)]
    [(question directory) (read-file-name question directory #f file-name-history)]
    [(question directory initial) (read-file-name question directory initial file-name-history)]
    [(question directory initial h)
     (unless (string? directory)
       (assertion-violation 'file-picker:read-file-name "not a string" directory))
     (unless (or (not initial) (string? initial))
       (assertion-violation 'file-picker:read-file-name "neither a string nor #f" initial))
     (let ([dir (%with-slash (files:expanded-path directory))] [list-again (box void)])
       (let ([name (minibuffer:call-with-setup
                     (lambda (p)
                       (eq-hashtable-set! %file-name-prompts p dir)
                       (eq-hashtable-set! %listers p list-again)
                       (minibuffer:add-keymap! p keymap)
                       (minibuffer:set-input! p (string-append (files:abbreviated-path dir) (or initial ""))))
                     (lambda ()
                       (options:with ([completion:read-preselect (if (ask:naming?) 'none (completion:read-preselect))])
                         (completion:read-or-input question
                           (list (completion:source
                                   (stream (%folder-stream (%typed-listing dir) #t list-again))
                                   (split %typed-lead)
                                   (category completion:file-category)))
                           h))))])
         (when h (%substitute-newest! h))
         ;; Asked here, a no said before is asked about again, which a job
         ;; there would take as said.
         (let-values ([(path typed) ((%typed-listing dir) name)])
           (let ([consent (and path (jobs:needed-consent path))])
             (when consent ((cdr consent)))))
         (files:expanded-path (substitute-file-name name) dir)))]))

(define (%file-name-char? t)
  (and (char? t)
       (or (char-alphabetic? t) (char-numeric? t)
           (memv t '(#\- #\@ #\~ #\/ #\_ #\. #\$ #\{ #\} #\# #\% #\, #\:)))))

(define (%file-name-bounds doc point)
  (values (let loop ([p point])
            (if (and (fx> p 0) (%file-name-char? (document:token doc (fx- p 1)))) (loop (fx- p 1)) p))
          (let loop ([p point])
            (if (and (fx< p (document:length doc)) (%file-name-char? (document:token doc p))) (loop (fx+ p 1)) p))))

(define (%slash-between? doc start end)
  (let loop ([p start])
    (and (fx< p end) (or (eqv? (document:token doc p) #\/) (loop (fx+ p 1))))))

;; Only the slash decides, since the entry runs on the main thread after
;; every command while its session lives; the worker tests the folder.
(define (file-name-region)
  (let ([view (views:current)])
    (and view
         (let* ([b (views:buffer view)] [doc (buffers:document b)] [point (views:point view)])
           (let-values ([(start end) (%file-name-bounds doc point)])
             (and (%slash-between? doc start point)
                  (completion:fallback-region start end
                    (list (completion:source
                            (stream (%folder-stream (%listing-in (files:directory b)) #f (box void)))
                            (split %after-last-slash)
                            (category completion:file-category))))))))))

;; A home folder on another computer is known only there.
(define (%path-in text folder)
  (let* ([n (text:computer-length text)] [there? (or (fx> n 0) (not (string=? (paths:computer folder) "/")))])
    (cond
      [(and there? (fx< n (string-length text)) (char=? (string-ref text n) #\~)) #f]
      [(and there? (fx= n 0)) (paths:name->path text folder)]
      [else (files:expanded-path text folder)])))

;; As for the region, the disk is not read: finders run on the main
;; thread at every C-. A ~user path is left out, since only the user
;; database knows its folder.
(define (file-name-target view)
  (unless (views:view? view)
    (assertion-violation 'file-picker:file-name-target "not a view" view))
  (let* ([b (views:buffer view)] [doc (buffers:document b)])
    (let-values ([(start end) (%file-name-bounds doc (views:point view))])
      (let ([text (document:text doc start end)])
        (and (%slash-between? doc start end)
             (not (and (fx> (string-length text) 1) (char=? (string-ref text 0) #\~) (not (char=? (string-ref text 1) #\/))))
             (let ([path (%path-in text (files:directory b))])
               (and path (completion:make-target completion:file-category path (files:abbreviated-path path) start end))))))))

(commands:define-command (find-file [path (ask:file-name "Find file: ")])
  "Visits PATH and shows its buffer in the selected view."
  (layout:switch-to-buffer (files:visit path)))

(commands:define-command (find-file-literally [path (ask:file-name "Find file literally: ")])
  "Visits PATH as its bytes, each shown as the character of its value, with no question and no plugin's own way of opening it, and shows its buffer in the selected view."
  (layout:switch-to-buffer (files:visit-literally path)))

(commands:define-command (find-file-other-view [path (ask:file-name "Find file in other view: ")])
  "Visits PATH and shows its buffer in another view, which it selects."
  (layout:call-with-overriding-action layout:display-in-other-view (lambda () (find-file path))))

(jobs:define-worker (%existing-files input emit receive)
  (import (file-picker folders))
  (let ([answering (car (receive))])
    (emit (cons answering (existing-files (cdr input) (car input))))
    (emit (cons answering 'done)))
  (let loop () (receive) (loop)))

(define (%recent-items value-of text-of paths)
  (map (lambda (path) (vector path (text-of path) (value-of path))) paths))

(define (%no-line path) (cons path (cons #f #f)))

(define (%read-recent-file)
  (let ([recent (files:recent-files)])
    (when (null? recent)
      (error 'file-picker:find-recent-file "the list is empty"))
    (layout:call-with-display-view
      (lambda (display-view)
        (let-values ([(show end) (completion:file-preview display-view)])
          (completion:read "Find recent file: "
            (list (completion:source
                    (job %existing-files (cons #t (%recent-items values files:abbreviated-path recent)))
                    (in-order)
                    (category completion:file-category)
                    (preview show end)
                    (preview-delay (preview-delay))))
            file-name-history))))))

(commands:define-command (find-recent-file [path (%read-recent-file)])
  "Visits PATH, read from files:recent-files, and shows its buffer in the selected view."
  (find-file path))

(define (%read-recent-to-forget)
  (let ([recent (files:recent-files)])
    (when (null? recent)
      (error 'file-picker:forget-recent-file "the list is empty"))
    (completion:read "Forget recent file: "
      (list (completion:source
              (candidates (list->vector (map (lambda (path) (cons (files:abbreviated-path path) path)) recent)))
              (in-order)
              (category completion:file-category))))))

;; The history too, since a name in it ranks first in the next file read.
(commands:define-command (forget-recent-file [path (%read-recent-to-forget)])
  "Takes PATH off files:recent-files, with files:forget-recent!, and off file-picker:file-name-history, as typed or as files:abbreviated-path writes it."
  (files:forget-recent! path)
  (let ([written (list path (files:abbreviated-path path))])
    (saved:set! file-name-history (remp (lambda (entry) (member entry written)) (file-name-history)))))

(define (%from folder)
  (let ([n (string-length folder)])
    (lambda (path)
      (if (and (fx< n (string-length path)) (string=? folder (substring path 0 n)))
          (substring path n (string-length path))
          (files:abbreviated-path path)))))

(define recent-files
  (case-lambda
    [(display-view) (recent-files display-view (files:recent-files))]
    [(display-view offered) (recent-files display-view offered #f)]
    [(display-view offered folder)
     (unless (or (not display-view) (procedure? display-view))
       (assertion-violation 'file-picker:recent-files "neither a procedure nor #f" display-view))
     (unless (and (list? offered) (for-all string? offered))
       (assertion-violation 'file-picker:recent-files "not a list of paths" offered))
     (unless (or (not folder)
                 (and (string? folder) (%ends-in-slash? folder)))
       (assertion-violation 'file-picker:recent-files "neither a folder ending in a slash nor #f" folder))
     (let-values ([(show end) (if display-view (completion:location-preview display-view) (values #f #f))])
       (completion:source
         (job %existing-files
              (cons #f (%recent-items %no-line (if folder (%from folder) files:abbreviated-path)
                                      (remp files:buffer-visiting offered))))
         (in-order)
         (title "Recent files")
         (narrow #\f)
         (category completion:location-category)
         (preview show end)
         (preview-delay (preview-delay))))]))

(define (%check-folder who folder)
  (unless (and (string? folder) (fx> (string-length folder) 0) (char=? (string-ref folder 0) #\/) (%ends-in-slash? folder))
    (assertion-violation who "not an absolute folder ending in a slash" folder)))

(define (%folder-source folders name key)
  (completion:source
    (candidates (list->vector (map (lambda (folder) (cons (files:abbreviated-path folder) folder)) folders)))
    (in-order)
    (title name)
    (narrow key)
    (category completion:file-category)))

(define (%this-folders folder)
  (let ([project (projects:find folder)])
    (if (and project (not (string=? (projects:root project) folder)))
        (list folder (projects:root project))
        (list folder))))

(define (%unlisted folders listed)
  (remp (lambda (folder) (member folder listed)) folders))

(define (this-folder-and-project folder)
  (%check-folder 'file-picker:this-folder-and-project folder)
  (%folder-source (%this-folders folder) "This folder and project" #\.))

(define (known-projects folder)
  (%check-folder 'file-picker:known-projects folder)
  (%folder-source (%unlisted (projects:known-roots) (%this-folders folder)) "Projects" #\p))

(define (%folders-of paths)
  (let ([seen (make-hashtable string-hash string=?)])
    (let loop ([paths paths] [found '()])
      (if (null? paths)
          (reverse found)
          (let ([folder (substring (car paths) 0 (%after-last-slash (car paths)))])
            (cond
              [(hashtable-contains? seen folder) (loop (cdr paths) found)]
              [else (hashtable-set! seen folder #t) (loop (cdr paths) (cons folder found))]))))))

(define (recent-folders folder)
  (%check-folder 'file-picker:recent-folders folder)
  (%folder-source (%unlisted (%folders-of (files:recent-files)) (append (%this-folders folder) (projects:known-roots)))
                  "Recent folders" #\r))

(options:define-option folder-sources (list this-folder-and-project known-projects recent-folders)
  (lambda (v) (and (list? v) (for-all procedure? v)))
  "Procedures called by file-picker:switch-folder with the folder its file read started in, each returning a source whose values are folders.")

(define (%waiting-file-read who)
  (let ([p (minibuffer:current-prompt)])
    (unless (and p (file-name-prompt? p))
      (error who "no file name is read"))
    p))

(define (%read-folder)
  (let ([start (eq-hashtable-ref %file-name-prompts (%waiting-file-read 'file-picker:switch-folder) #f)])
    (completion:read "Switch folder: " (map (lambda (source) (source start)) (folder-sources)) file-name-history)))

;; The input is kept before the folder, discarded, rather than replaced,
;; as Emacs's file-name shadowing keeps it, so deleting the folder brings
;; it back. After a computer's name one slash would start the folder's
;; name on that computer.
(commands:define-command (switch-folder [folder (%read-folder)])
  "Puts FOLDER in the waiting file read's input, before the name typed after its last slash."
  (unless (string? folder)
    (assertion-violation 'file-picker:switch-folder "not a string" folder))
  (let* ([p (%waiting-file-read 'file-picker:switch-folder)]
         [input (minibuffer:input p)] [after-slash (%after-last-slash input)]
         [name (if (fx= after-slash (%typed-lead input)) (%tail input after-slash) "")]
         [chosen (string-append (files:abbreviated-path (%with-slash folder)) name)])
    (minibuffer:set-input! p
      (if (string=? input "")
          chosen
          (let-values ([(start computer-end name-start) (name-starts input)])
            (string-append input (if (fx= start computer-end) "/" "//") chosen))))))

(commands:define-command (complete)
  "Completes the waiting file read's input as completion:complete does. When it names a computer the user has not said yes to, asks him, and lists the folder after a yes."
  (let* ([p (%waiting-file-read 'file-picker:complete)] [path (%typed-path p)] [consent (and path (jobs:needed-consent path))])
    (cond
      [(not consent) (completion:complete)]
      [((cdr consent)) ((unbox (eq-hashtable-ref %listers p #f)))])))

(options:set! ask:file-name-reader read-file-name)
(hooks:add! minibuffer:input-changed %mark-discarded)
(tables:set! views:span-sources %computer-state-spans 0)
;; A candidate under a folder part that does not exist carries that
;; part, such as c/t/m's code/tuna/main.sls, which only partial matches.
(tables:set! completion:category-styles completion:file-category (list completion:partial))
(keys:bind! keys:global "C-x C-f" find-file)
(keys:bind! keys:global "C-x 4 f" find-file-other-view)
(keys:bind! keymap "C-x C-d" switch-folder)
(keys:remap! keymap completion:complete complete)
(keys:bind! completion:file-action-keymap "f" find-file)
(keys:bind! completion:file-action-keymap "o" find-file-other-view)
(keys:bind! completion:file-action-keymap "\\" forget-recent-file)
(keys:bind! completion:file-action-keymap "d" file-operations:delete-file)
(keys:bind! completion:file-action-keymap "r" file-operations:rename-file)
(keys:bind! completion:file-action-keymap "c" file-operations:copy-file)
(keys:bind! completion:file-action-keymap "+" file-operations:make-folder)
(hooks:add! completion:target-finders file-name-target -10)
(for-each (lambda (command) (tables:set! commands:command-modes command (list minibuffer:mode)))
  (list switch-folder complete))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list find-file-literally find-recent-file forget-recent-file))
