#!tuna
(plugin git-file-tree)
(import (git) (git-mode) (file-tree) (file-operations) (ui) (files) (jobs) (views) (buffers) (buffers key-hash) (modes) (hooks))

(define %self (current-owner))

(define-record-type %repository
  (sealed #t)
  (fields top (mutable git) (mutable watch) (mutable states) (mutable read-began) (mutable reading?) (mutable failure))
  (protocol (lambda (new) (lambda (top) (new top #f #f #f #f #f #f)))))

;; Below a link a folder's path on disk is not its path in the tree. While
;; path is #f, no repository means not yet looked for, rather than none.
(define-record-type %place
  (sealed #t)
  (fields (mutable path) (mutable repository) (mutable read?))
  (protocol (lambda (new) (lambda () (new #f #f #f)))))

(define %repositories (make-hashtable key-hash string=?))

(define %places (make-hashtable key-hash string=?))

(define (%with-slash folder)
  (let ([n (string-length folder)])
    (if (and (fx> n 0) (char=? (string-ref folder (fx- n 1)) #\/)) folder (string-append folder "/"))))

(define (%path-below path folder)
  (let* ([start (%with-slash folder)] [n (string-length start)])
    (cond
      [(string=? (%with-slash path) start) ""]
      [(and (fx> (string-length path) n) (string=? (substring path 0 n) start)) (substring path n (string-length path))]
      [else #f])))

;; A pause leaves a task's winders too.
(define (%finally body cleanup)
  (let ([t (current-task)])
    (dynamic-wind void body (lambda () (unless (memq (task-state t) '(paused woken)) (cleanup))))))

;;; Reading the states

(define (%nanoseconds t) (+ (* (time-second t) 1000000000) (time-nanosecond t)))

(define (%now) (%nanoseconds (current-time 'time-utc)))

;; Git takes a .git that a clone cut short left, or has only begun, for no
;; repository, and gives the one around it, so that answer is not kept.
(define (%read-states r)
  (let* ([top (%repository-top r)] [known (%repository-git r)]
         [git (if (and known (string=? (git:repository-root known) (%with-slash top))) known (git:find-repository top))])
    (unless (eq? git known)
      (%unwatch! r)
      (%repository-git-set! r git)
      (when (and git (eq? r (hashtable-ref %repositories top #f)))
        (%watch! r git)))
    (and git (git:path-states git ""))))

;; A command Tuna ran is heard as it ends, and again from the disk once
;; its states are being read.
(define (%watch! r git)
  (%repository-watch-set! r
    (call-as-owner %self
      (lambda ()
        (git:watch! git
          (lambda (parts time)
            (let ([began (%repository-read-began r)])
              (when (and began (>= (%nanoseconds time) began))
                (%ask! (lambda (top) (string=? top (%repository-top r))))))))))))

(define (%unwatch! r)
  (when (%repository-watch r)
    (git:unwatch! (%repository-watch r))
    (%repository-watch-set! r #f)))

;; A repository deleted and made again needs a watch of its own.
(define (%note-failure! r c)
  (%repository-states-set! r #f)
  (%unwatch! r)
  (%repository-git-set! r #f)
  (when (file-exists? (string-append (%with-slash (%repository-top r)) ".git"))
    (let ([text (if (message-condition? c) (condition-message c) "")])
      (unless (exists (lambda (other) (equal? text (%repository-failure other))) (vector->list (hashtable-values %repositories)))
        (report c))
      (%repository-failure-set! r text))))

;; A change while git runs sets read-began back to #f, and the look that
;; answers it reads again only while a tree of the repository is drawn.
(define (%read! r)
  (unless (%repository-reading? r)
    (%repository-reading?-set! r #t)
    (%repository-read-began-set! r (%now))
    (spawn-task
      (lambda (restore)
        (%finally
          (lambda ()
            (guard (c [(not (cancelled? c)) (%note-failure! r c)])
              (%repository-states-set! r (%read-states r))
              (%repository-failure-set! r #f)))
          (lambda () (%repository-reading?-set! r #f)))
        (unless (%repository-read-began r) (%look!))))))

;;; Finding the repositories of the folders shown

(jobs:define-worker (%locator request emit)
  (import (files paths) (files reading))
  (define (in folder name) (string-append folder (if (string=? folder "/") "" "/") name))
  (define (top folder)
    (let ([above (path-parent folder)])
      (cond
        [(file-exists? (in folder ".git")) folder]
        [(string=? above folder) #f]
        [else (top above)])))
  (define (last-change folder)
    (let ([read (read-folder (in folder ""))])
      (if (failure? read)
          0
          (fold-left (lambda (last e) (if (string=? (listed-name e) "..") last (max last (modification-stamp (listed-attributes e)))))
                     0 (vector->list (folder-read-entries read))))))
  (emit (cons (map (lambda (folder) (let ([path (true-path folder)]) (cons path (top path)))) (car request))
              (map last-change (cdr request)))))

(define (%trees) (filter (lambda (b) (eq? (modes:major-mode b) file-tree:mode)) (buffers:all)))

(define (%open-folders tree) (map ui:tree-row-key (ui:tree-expanded-rows tree)))

(define (%roots-not-in folders tree) (remp (lambda (root) (member root folders)) (file-tree:shown-roots tree)))

;; A closed folder takes its state from the folder above it, which a top
;; folder does not have. An only top folder has no row, and is always
;; open.
(define (%folders-of tree)
  (let ([open (%open-folders tree)]) (append open (%roots-not-in open tree))))

(define (%closed-tops tree)
  (if (fx= (length (file-tree:shown-roots tree)) 1) '() (%roots-not-in (%open-folders tree) tree)))

(define (%place-at! folder)
  (or (hashtable-ref %places folder #f)
      (let ([place (make-%place)]) (hashtable-set! %places folder place) place)))

(define (%repository-at! top)
  (or (hashtable-ref %repositories top #f)
      (let ([r (make-%repository top)]) (hashtable-set! %repositories top r) r)))

(define (%keep-only! table keep?)
  (vector-for-each (lambda (key) (unless (keep? key) (hashtable-delete! table key))) (hashtable-keys table)))

(define %change-tests '())

(define %opened '())

(define %look-again? #f)

(define %looking? #f)

(define %undrawn-trees '())

;; Marked at once and whether drawn or not, since a repository that only
;; undrawn trees show is not read until one of them is drawn.
(define (%mark-changed!)
  (let ([change-tests %change-tests])
    (set! %change-tests '())
    (vector-for-each
      (lambda (r)
        (when (exists (lambda (may-change?) (may-change? (%repository-top r))) change-tests)
          (%repository-read-began-set! r #f)))
      (hashtable-values %repositories))))

(define (%mark-changed-folders! folders last-changes)
  (for-each
    (lambda (folder last-change)
      (let* ([place (hashtable-ref %places folder #f)] [r (and place (%place-repository place))] [began (and r (%repository-read-began r))])
        (when (and began (>= last-change began)) (%repository-read-began-set! r #f))))
    folders last-changes))

(define (%locate! folders places)
  (for-each
    (lambda (folder at)
      (let ([place (%place-at! folder)])
        (%place-path-set! place (car at))
        (%place-repository-set! place (and (cdr at) (%repository-at! (cdr at))))))
    folders places)
  (let ([used (map %place-repository (vector->list (hashtable-values %places)))])
    (vector-for-each (lambda (r) (unless (memq r used) (%unwatch! r))) (hashtable-values %repositories))
    (%keep-only! %repositories (lambda (top) (memq (hashtable-ref %repositories top #f) used)))))

(define (%look-once!)
  (define (drawn? tree) (views:drawn? (car tree)))
  (define (folders-of trees) (apply append (map cdr trees)))
  (%mark-changed!)
  (let*-values ([(trees) (values (map (lambda (tree) (cons tree (%folders-of tree))) (%trees)))]
                [(drawn undrawn) (partition drawn? trees)]
                [(folders) (values (folders-of drawn))]
                [(opened kept) (values %opened (make-hashtable key-hash string=?))])
    (set! %opened '())
    (set! %undrawn-trees (map car undrawn))
    (for-each (lambda (folder) (hashtable-set! kept folder #t)) (folders-of trees))
    (%keep-only! %places (lambda (folder) (hashtable-contains? kept folder)))
    (unless (null? folders)
      (let*-values ([(found) (values (jobs:call %locator (cons folders opened)))]
                    [(drawn hidden) (partition drawn? drawn)])
        (set! %undrawn-trees (append (map car hidden) %undrawn-trees))
        (%locate! folders (car found))
        (%mark-changed-folders! opened (cdr found))
        (let ([shown (map (lambda (folder) (%place-repository (%place-at! folder))) (folders-of drawn))])
          (vector-for-each (lambda (r) (when (and (memq r shown) (not (%repository-read-began r))) (%read! r)))
                           (hashtable-values %repositories)))))))

(define (%look!)
  (set! %look-again? #t)
  (unless %looking?
    (set! %looking? #t)
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (%finally
              (lambda ()
                (let loop ()
                  (when %look-again?
                    (set! %look-again? #f)
                    (%look-once!)
                    (loop))))
              (lambda () (set! %looking? #f)))))))))

(define (%ask! may-change?)
  (set! %change-tests (cons may-change? %change-tests))
  (%look!))

(define (%ask-about! place)
  (%ask! (lambda (top) (and (%place-path place) (%path-below (%place-path place) top)))))

;; Opening a folder changes nothing in it, so it asks for the states only
;; when something in the folder changed while it was closed and unwatched.
(define (%after-read tree folder)
  (let ([place (%place-at! folder)])
    (cond
      [(%place-read? place) (%ask-about! place)]
      [else
       (%place-read?-set! place #t)
       (set! %opened (cons folder %opened))
       (%look!)])))

(define (%rows-changed tree)
  (when (eq? (modes:major-mode tree) file-tree:mode) (%look!)))

;; The tree reads a folder that is open again, and that asks; nothing is
;; read below a top folder that is closed.
(define %refresh
  (case-lambda
    [(next) (%refresh next (buffers:current))]
    [(next tree)
     (next tree)
     (for-each (lambda (folder) (%ask-about! (%place-at! folder))) (%closed-tops tree))]))

(define (%tree-drawn view b)
  (when (and (memq b %undrawn-trees) (views:drawn? b)) (%look!)))

(define (%after-save b)
  (let ([path (files:path b)])
    (when path (%ask! (lambda (top) (%path-below path top))))))

(define (%after-operation operation pairs)
  (let ([paths (filter values (append (map car pairs) (map cdr pairs)))])
    (%ask! (lambda (top) (exists (lambda (path) (%path-below path top)) paths)))))

;; A command in a repository changes what the one around it says of it,
;; and one that updates submodules changes those inside.
(define (%command-ended repository command)
  (let ([root (git:repository-root repository)])
    (%ask! (lambda (top) (or (%path-below root top) (%path-below top root))))))

;;; Drawing

;; A folder's mark stands for what is below it, so it is no letter, which
;; would say the state of the folder itself.
(define %decorations
  (map (lambda (state words)
         (let ([face (git-mode:state-face state)] [ignored? (eq? state (git:file-state ignored))])
           (define (marked mark) (file-tree:decoration face (if ignored? #f mark) words))
           (cons* state (marked (git-mode:state-letter state)) (marked "•"))))
       (list (git:file-state conflict) (git:file-state modified) (git:file-state added) (git:file-state renamed)
             (git:file-state type-changed) (git:file-state untracked) (git:file-state ignored))
       '("conflicted" "modified" "added" "renamed" "type changed" "untracked" "ignored")))

(define (%state-in place name folder?)
  (let* ([r (%place-repository place)] [states (and r (%repository-states r))]
         [path (and states (%path-below (string-append (%with-slash (%place-path place)) name) (git:repository-root (%repository-git r))))])
    (and path (git:path-state states path folder?))))

;; A folder just opened has no place yet, so its rows go by the nearest
;; folder above that has one.
(define (%state-from-above path folder?)
  (let up ([folder (path-parent path)])
    (let ([place (hashtable-ref %places folder #f)])
      (cond
        [(and place (%place-path place)) (%state-in place (%path-below path folder) folder?)]
        [(string=? folder (path-parent folder)) #f]
        [else (up (path-parent folder))]))))

(define (%decorate path folder?)
  (let ([state (or (%state-from-above path folder?)
                   (let ([place (and folder? (hashtable-ref %places path #f))])
                     (and place (%place-path place) (%state-in place "" #t))))])
    (and state ((if folder? cddr cadr) (assq state %decorations)))))

(hooks:add! file-tree:decorators %decorate)
(hooks:add! file-tree:after-read %after-read)
(hooks:add! ui:tree-rows-changed %rows-changed)
(hooks:add! views:drawn-ranges-changed %tree-drawn)
(hooks:add! files:after-save %after-save)
(hooks:add! file-operations:after-operation %after-operation)
(hooks:add! git:command-ended %command-ended)
(advice-add! file-tree:refresh %refresh)
(%look!)
