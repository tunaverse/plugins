#!tuna
(plugin file-operations)
(import (paths) (files) (files paths) (ask) (jobs) (layout) (views) (buffers) (modes) (commands) (kill-ring) (search) (hooks) (options) (tables))

(define %self (current-owner))

(define-enumeration recursion (never top always) %recursions)

(define-enumeration folder-creation (never ask always) %folder-creations)

(define-enumeration operation (delete rename copy link make) %operations)

(define (%one-of names)
  (lambda (v) (and (memq v (enum-set->list (enum-set-universe names))) #t)))

(options:define-option deletion-confirmer ask:yes-or-no? procedure?
  "The procedure of a question that asks whether to delete; deletion goes on when it returns true.")

(options:define-option recursive-deletes (recursion top) (%one-of (%recursions))
  "Whether a folder that holds files is deleted: never, top asking for each, or always, given with file-operations:recursion.")

(options:define-option recursive-copies (recursion top) (%one-of (%recursions))
  "Whether a folder is copied with everything in it: never, top asking for each, or always, given with file-operations:recursion.")

(options:define-option create-destination-folders (folder-creation never) (%one-of (%folder-creations))
  "Whether renaming, copying and linking make the missing folder they put files into: never, ask, or always, given with file-operations:folder-creation.")

(options:define-option target-in-other-view? #f boolean?
  "When true, renaming, copying and linking start in the folder of another view whose mode has an entry in file-operations:path-finders: the first such view after the selected one, in layout:views order, cyclically.")

(options:define-option rename-through-version-control? #f boolean?
  "When true, file-operations:rename and file-operations:rename-file rename with files:rename-file-through-version-control, so a path a version control system tracks moves through it, as Emacs's dired-vc-rename-file.")

(tables:define-table path-finders
  "Maps a major mode to a procedure of a view and the prefix argument that returns the paths the file commands act on there: a list of one or more absolute paths, or it raises. It serves the modes derived from the mode too.")

(hooks:define-hook after-operation
  "Called with a file-operations:operation and a list of pairs (from . to), one for each file done, before the summary is shown: to is #f for a path deleted, or found gone, from is #f for one made. Not called when nothing was done.")

(define (%finder-of b)
  (exists (lambda (mode) (tables:ref path-finders mode #f)) (modes:ancestry (modes:major-mode b))))

(modes:define-minor-mode lists-files?
  "Whether the current buffer's mode has an entry in file-operations:path-finders."
  (state () (let ([b (buffers:current)]) (and b (%finder-of b) #t))))

(define chosen-paths
  (case-lambda
    [()
     (let ([view (views:current)])
       (unless (and view (views:buffer view))
         (error 'file-operations:chosen-paths "no files to act on here"))
       (chosen-paths view (commands:prefix-argument)))]
    [(view prefix)
     (unless (and (views:view? view) (views:buffer view))
       (assertion-violation 'file-operations:chosen-paths "not a view showing a buffer" view))
     (unless (commands:prefix-argument? prefix)
       (assertion-violation 'file-operations:chosen-paths "not a prefix argument" prefix))
     (let ([finder (%finder-of (views:buffer view))])
       (unless finder
         (error 'file-operations:chosen-paths "no files to act on here"))
       (finder view prefix))]))

(jobs:define-worker (%fullnesses paths emit)
  (import (files reading))
  (emit (map folder-fullness paths)))

;; What changes files looks at them on this computer, where a path on
;; another one would name nothing, or another file.
(define (refuse-another-computer who paths)
  (let ([path (find (lambda (path) (not (string=? (paths:computer path) "/"))) paths)])
    (when path
      (error who (format "Not yet on another computer: ~a" (files:abbreviated-path path))))))

(define (%check-paths who paths)
  (unless (and (list? paths) (pair? paths) (for-all string? paths))
    (assertion-violation who "not a list of paths" paths)))

(define (%check-path who path)
  (unless (string? path)
    (assertion-violation who "not a string" path)))

(define (%with-slash folder)
  (let ([n (string-length folder)])
    (if (and (fx> n 0) (char=? (string-ref folder (fx- n 1)) #\/))
        folder
        (string-append folder "/"))))

(define (%without-slash path)
  (let ([n (string-length path)])
    (if (and (fx> n 1) (char=? (string-ref path (fx- n 1)) #\/))
        (substring path 0 (fx- n 1))
        path)))

(define (%named-path who path)
  (%check-path who path)
  (%without-slash (files:expanded-path path (files:directory))))

;; A symbolic link is itself renamed, copied or deleted, so only the
;; folders above it are resolved.
(define (%true-path path)
  (string-append (%with-slash (true-path (path-parent path))) (path-last path)))

(define (%name path) (path-last path))

(define (%count-text n) (if (= n 1) "1 file" (format "~a files" n)))

(define (%count-or-mark)
  (let ([prefix (commands:prefix-argument)])
    (if (and (fixnum? prefix) (not (fx= prefix 0))) prefix #\*)))

(define (%check-chosen-by who chosen-by)
  (unless (or (char? chosen-by) (and (fixnum? chosen-by) (not (fx= chosen-by 0))))
    (assertion-violation who "neither a mark character nor a count" chosen-by)))

;; A view may leave out some of the rows a count took, as a tree does its
;; top folders, so the question counts the paths.
(define (%files-text paths chosen-by)
  (cond
    [(null? (cdr paths)) (%name (car paths))]
    [(fixnum? chosen-by) (format "[next ~a files]" (if (fx< chosen-by 0) (fx- (length paths)) (length paths)))]
    [else (format "~a [~a]" chosen-by (%count-text (length paths)))]))

(define (%path-from folder path)
  (let ([n (string-length folder)])
    (if (and (fx< n (string-length path)) (string=? folder (substring path 0 n)))
        (substring path n (string-length path))
        (files:abbreviated-path path))))

;; The sentence names the path, so the irritants of a refusal, which name
;; it again, are left out; a violation keeps them, as they are what a
;; report of the defect needs.
(define (%reason c)
  (cond
    [(not (message-condition? c)) (format "~s" c)]
    [(and (violation? c) (irritants-condition? c) (pair? (condition-irritants c)))
     (format "~a with irritants ~s" (condition-message c) (condition-irritants c))]
    [else (condition-message c)]))

(define (%failure-text verb path c)
  (let ([name (%name path)] [from (%with-slash (path-parent path))])
    (cond
      [(files:same-file-condition? c) (format "Cannot ~a ~a to itself" verb name)]
      [(files:inside-itself-condition? c)
       (format "Cannot ~a ~a into its own folder ~a" verb name (%path-from from (i/o-error-filename c)))]
      [(files:visited-elsewhere-condition? c)
       (format "Cannot ~a ~a: another buffer visits ~a" verb name (%path-from from (i/o-error-filename c)))]
      [else (format "Cannot ~a ~a: ~a" verb name (%reason c))])))

(define (%tell! operation pairs)
  (unless (null? pairs) (after-operation operation pairs)))

(define (%made path) (cons #f (%true-path path)))

(define-record-type (%rename-under-way %make-rename-under-way %rename-under-way?)
  (sealed #t)
  (fields from to (mutable in-place?)))

;; Weak, since a stopped task ends with no chance to take its rename out;
;; a winder would, but also at the pause in which the file moves.
(define %renames-under-way (make-weak-eq-hashtable))

(define (%note-in-place from to)
  (vector-for-each
    (lambda (rename)
      (when (and (string=? from (%rename-under-way-from rename)) (string=? to (%rename-under-way-to rename)))
        (%rename-under-way-in-place?-set! rename #t)))
    (let-values ([(tasks renames) (hashtable-entries %renames-under-way)]) renames)))

(define (%rename-in-place)
  (let ([rename (eq-hashtable-ref %renames-under-way (current-task) #f)])
    (and rename (%rename-under-way-in-place? rename)
         (cons (%rename-under-way-from rename) (%rename-under-way-to rename)))))

;; Each path is tried alone, so one failure leaves the others done. A
;; quit ends the command, so the hook hears of the files already done
;; first, or the views that show them would stay as they were. A rename
;; across file systems can be quit once its file is in place, while the
;; original is deleted. A path that could not be deleted because it is
;; gone is told as deleted, or the views would keep showing it.
(define (%for-each-path! kind verb done-verb paths folders-made act!)
  (let ([done (reverse (map %made folders-made))] [declined '()] [failures '()])
    (eq-hashtable-delete! %renames-under-way (current-task))
    (guard (c [(cancelled? c)
               (let ([in-place (%rename-in-place)])
                 (%tell! kind (reverse (if (and in-place (not (member in-place done))) (cons in-place done) done))))
               (raise c)])
      (for-each
        (lambda (path)
          (guard (c [(not (cancelled? c))
                     (set! failures (cons (cons path c) failures))
                     (when (and (eq? kind (operation delete)) (not (file-exists? path #f)))
                       (set! done (cons (cons (%true-path path) #f) done)))])
            (let ([pair (act! path)])
              (if pair
                  (set! done (cons pair done))
                  (set! declined (cons path declined))))))
        paths))
    (%tell! kind (reverse done))
    (let ([failures (reverse failures)] [declined (reverse declined)])
      (ask:message
        (string-append
          (if (null? failures)
              (format "~a ~a" done-verb (%count-text (fx- (length paths) (length declined))))
              (format "~a of ~a failed: ~{~a~^; ~}" (length failures) (%count-text (length paths))
                      (map (lambda (f) (%failure-text verb (car f) (cdr f))) failures)))
          (if (null? declined)
              ""
              (format "; declined ~{~a~^, ~}" (map %name declined))))))))

(define (%show-names-while buffer-name names thunk)
  (if (null? (cdr names))
      (thunk)
      (let ([b (begin
                 (let ([old (buffers:find buffer-name)]) (when old (buffers:kill! old)))
                 (buffers:make buffer-name (apply string-append (map (lambda (n) (string-append n "\n")) names))))])
        ;; The winder also runs at each pause of the question, while the
        ;; names are shown, where they must stay.
        (dynamic-wind
          void
          (lambda () (layout:show-while b thunk))
          (lambda ()
            (when (and (buffers:live? b) (not (exists (lambda (v) (eq? (views:buffer v) b)) (layout:views))))
              (buffers:kill! b)))))))

(define (%recursion-allowed? option question paths)
  (let ([fullnesses (map cons paths (call-as-owner %self (lambda () (jobs:call %fullnesses paths))))])
    (lambda (path)
      (let ([fullness (cdr (assoc path fullnesses))])
        (or (memq fullness '(#f empty))
            (case option
              [(never) (error 'file-operations (if (eq? fullness 'unreadable) "it cannot be read and may hold files" "it holds files"))]
              [(always) #t]
              [else (ask:yes-or-no? (format question (%name path)))]))))))

(define (%delete-paths! paths chosen-by trash? adverb)
  (refuse-another-computer 'file-operations:delete paths)
  (if (%show-names-while " *Deletions*" (map %name paths)
        (lambda () ((deletion-confirmer) (format "~a ~a~a? " (if trash? "Trash" "Delete") (%files-text paths chosen-by) adverb))))
      (let ([allowed? (%recursion-allowed? (recursive-deletes)
                        (string-append (if trash? "Recursively trash ~a" "Recursively delete ~a") adverb "? ") paths)])
        (%for-each-path! (operation delete) (if trash? "trash" "delete") (if trash? "Trashed" "Deleted") paths '()
          (lambda (path)
            (and (allowed? path)
                 (let ([from (%true-path path)])
                   (if trash? (files:move-to-trash path) (files:delete-file path))
                   (cons from #f))))))
      (ask:message "(No deletions performed)")))

(commands:define-command (delete [paths (chosen-paths)] [chosen-by (%count-or-mark)])
  "Asks, then deletes PATHS, or moves them to the trash when files:delete-by-moving-to-trash? is true. CHOSEN-BY, the mark or the count that chose the paths, is for the question's words alone."
  (%check-paths 'file-operations:delete paths)
  (%check-chosen-by 'file-operations:delete chosen-by)
  (%delete-paths! paths chosen-by (files:delete-by-moving-to-trash?) ""))

(commands:define-command (delete-permanently [paths (chosen-paths)] [chosen-by (%count-or-mark)])
  "Asks, then deletes PATHS outright, whatever files:delete-by-moving-to-trash? is, as file-operations:delete does with it false."
  (%check-paths 'file-operations:delete-permanently paths)
  (%check-chosen-by 'file-operations:delete-permanently chosen-by)
  (%delete-paths! paths chosen-by #f " permanently"))

;; As Emacs's delete-file, C-u deletes outright where the files would go
;; to the trash.
(define (%read-deletion)
  (let ([trash? (and (files:delete-by-moving-to-trash?) (not (commands:prefix-argument)))])
    (values (ask:file-name (if trash? "Move file to trash: " "Delete file: ")) trash?)))

(commands:define-command (delete-file [(path trash?) (%read-deletion)])
  "Asks, then deletes PATH, a file or a folder, as file-operations:delete deletes one path, or with TRASH? moves it to the trash."
  (%delete-paths! (list (%named-path 'file-operations:delete-file path)) #\* trash? ""))

;; By the views after the selected one, as Emacs's dired-dwim-target-next
;; takes the next windows, rather than by which view was selected last.
;; One file starts in its own folder, whichever is current, so that its
;; name, filled in and left as it is, moves nothing.
(define (target-folder paths)
  (%check-paths 'file-operations:target-folder paths)
  (or (and (target-in-other-view?)
           (let* ([all (layout:views)] [from (memq (layout:selected-view) all)]
                  [next (if from (append (cdr from) (list-head all (fx- (length all) (length from)))) all)])
             (exists (lambda (view)
                       (let ([b (views:buffer view)])
                         (and b (%finder-of b) (files:directory b))))
                     next)))
      (if (null? (cdr paths)) (%with-slash (path-parent (car paths))) (files:directory))))

(define (%ask-target question paths start)
  (if (null? (cdr paths))
      (ask:new-file-name question start (%name (car paths)))
      (ask:file-name question start)))

(define (ask-about paths ask)
  (%check-paths 'file-operations:ask-about paths)
  (unless (procedure? ask)
    (assertion-violation 'file-operations:ask-about "not a procedure" ask))
  (refuse-another-computer 'file-operations:ask-about paths)
  (%show-names-while " *Marked Files*" (map %name paths)
    (lambda () (ask (%files-text paths (%count-or-mark))))))

;; The folder is found before the names are shown, since they may take
;; the other view it is found in.
(define %read-target
  (case-lambda
    [(question) (%read-target question question)]
    [(one-question several-question)
     (let* ([paths (chosen-paths)] [start (target-folder paths)])
       (ask-about paths
         (lambda (named) (%ask-target (format (if (null? (cdr paths)) one-question several-question) named) paths start))))]))

(define (%same-path? a b)
  (string=? (%true-path (%without-slash a)) (%true-path (%without-slash b))))

;; A folder's own path, left as it was filled in, is no order to put the
;; folder inside itself.
(define (%folder-target? paths target)
  (or (pair? (cdr paths))
      (and (not (%same-path? (car paths) target))
           (or (file-directory? target) (char=? (string-ref target (fx- (string-length target) 1)) #\/)))))

(define (%missing-folders path)
  (let loop ([path path] [missing '()])
    (if (file-exists? path) missing (loop (path-parent path) (cons path missing)))))

;; A failure part way leaves the folders already made. A path refused as
;; existing is the last, which another program made.
(define (%call-making operation paths make!)
  (guard (c [#t (let ([tried (if (i/o-file-already-exists-error? c) (list-head paths (fx- (length paths) 1)) paths)])
                  (%tell! operation (map %made (filter file-exists? tried)))
                  (raise c))])
    (make!)))

(define (%make-destination! operation paths target)
  (let* ([folder (%without-slash (if (%folder-target? paths target) target (path-parent target)))]
         [missing (%missing-folders folder)])
    (cond
      [(null? missing) '()]
      [(case (create-destination-folders)
         [(always) #t]
         [(ask) (ask:yes-or-no? (format "Create destination folder ~a? " (%with-slash (files:abbreviated-path folder))))]
         [else #f])
       (%call-making operation missing (lambda () (files:make-folder folder)))
       missing]
      [else '()])))

(define (%targets who paths target)
  (if (%folder-target? paths target)
      (begin
        (unless (file-directory? target)
          (errorf who "~a is not a folder" (files:abbreviated-path target)))
        (map (lambda (p) (cons p (string-append (%with-slash target) (%name p)))) paths))
      (list (cons (car paths) target))))

;; Overwriting is asked only when files refuses the target, so its
;; refusals of the same file and of a file another buffer visits come
;; before the question.
(define (%act-replacing! act! path to)
  (guard (c [(i/o-file-already-exists-error? c)
             (and (ask:y-or-n? (format "Overwrite ~a? " (files:abbreviated-path to)))
                  (begin (act! path to (file-options no-fail)) #t))])
    (act! path to (file-options))
    #t))

(define (%put! act! path to)
  (let ([from (%true-path path)])
    (and (%act-replacing! act! path to)
         (cons from (%true-path to)))))

(define (%operate! who operation verb done-verb paths target allowed? act!)
  (let* ([target (let ([target (files:expanded-path target (files:directory))])
                   (refuse-another-computer who (append paths (list target)))
                   target)]
         [made (%make-destination! operation paths target)]
         [pairs (%targets who paths target)])
    (if (and (null? (cdr paths)) (%same-path? (car paths) (cdar pairs)))
        (ask:message (format "~a is already there: nothing ~a" (%name (car paths)) (string-downcase done-verb)))
        (%for-each-path! operation verb done-verb paths made
          (lambda (path)
            (and (allowed? path)
                 (%put! act! path (cdr (assoc path pairs)))))))))

(define (%rename-noting! from to options)
  (let ([task (current-task)])
    (eq-hashtable-set! %renames-under-way task (%make-rename-under-way (%true-path from) (%true-path to) #f))
    (guard (c [(not (cancelled? c)) (eq-hashtable-delete! %renames-under-way task) (raise c)])
      ((if (rename-through-version-control?) files:rename-file-through-version-control files:rename-file) from to options))))

(define (%rename! who paths target)
  (%check-paths who paths)
  (%check-path who target)
  (%operate! who (operation rename) "move" "Moved" paths target (lambda (path) #t) %rename-noting!))

(define (%copy! who paths target)
  (%check-paths who paths)
  (%check-path who target)
  (refuse-another-computer who paths)
  (%operate! who (operation copy) "copy" "Copied" paths target
    (%recursion-allowed? (recursive-copies) "Recursive copies of ~a? " paths)
    files:copy-file))

(commands:define-command (rename [paths (chosen-paths)] [target (%read-target "Rename ~a to: " "Move ~a to: ")])
  "Renames the one path of PATHS to TARGET, or moves each into the folder TARGET; buffers visiting them follow."
  (%rename! 'file-operations:rename paths target))

(commands:define-command (copy [paths (chosen-paths)] [target (%read-target "Copy ~a to: ")])
  "Copies the one path of PATHS to TARGET, or each into the folder TARGET."
  (%copy! 'file-operations:copy paths target))

(commands:define-command (make-symbolic-link [paths (chosen-paths)] [target (%read-target "Symlink ~a from: ")])
  "Makes TARGET a symbolic link to the one path of PATHS, or puts a link to each in the folder TARGET."
  (%check-paths 'file-operations:make-symbolic-link paths)
  (%check-path 'file-operations:make-symbolic-link target)
  (%operate! 'file-operations:make-symbolic-link (operation link) "link" "Linked" paths target (lambda (path) #t)
    files:make-symbolic-link))

;; search matches the text of a buffer alone.
(define (%map-matches pattern names proc)
  (let ([query (search:make-query pattern search:regexp)]
        [b (buffers:make (buffers:free-name " *File Names*") (apply string-append (map (lambda (n) (string-append n "\n")) names)))])
    (dynamic-wind
      void
      (lambda ()
        (guard (c [(search:pattern-error? c)
                   (error 'file-operations (format "Bad pattern ~a: ~a" pattern (search:pattern-error-description c pattern)))])
          (search:query-group-count query b)
          (let loop ([names names] [start 1] [results '()])
            (if (null? names)
                (reverse results)
                (let ([end (fx+ start (string-length (car names)))])
                  (loop (cdr names) (fx+ end 1)
                        (cons (proc b start (search:find b query start (search:direction forward) start end)) results)))))))
      (lambda () (when (buffers:live? b) (buffers:kill! b))))))

(define (%read-pattern question)
  (let ([pattern (ask:line-with-history question #f search:prompt-regexp-history)])
    (when (string=? pattern "")
      (error 'file-operations "No pattern given"))
    (%map-matches pattern '() void)
    pattern))

(define (read-marking-pattern question)
  (unless (string? question)
    (assertion-violation 'file-operations:read-marking-pattern "not a string" question))
  (%read-pattern (if (commands:prefix-argument) "Unmark files (regexp): " question)))

(define (tell-marked count kind mark)
  (unless (and (fixnum? count) (fx>= count 0))
    (assertion-violation 'file-operations:tell-marked "not a count" count))
  (unless (string? kind)
    (assertion-violation 'file-operations:tell-marked "not a string" kind))
  (unless (or (not mark) (char? mark))
    (assertion-violation 'file-operations:tell-marked "neither a mark character nor #f" mark))
  (ask:message (format "~a ~a~a ~a" count kind (if (fx= count 1) "" "s") (case mark [(#f) "unmarked"] [(#\D) "flagged"] [else "marked"]))))

(define (matching-paths pattern paths)
  (unless (string? pattern)
    (assertion-violation 'file-operations:matching-paths "not a string" pattern))
  (unless (and (list? paths) (for-all string? paths))
    (assertion-violation 'file-operations:matching-paths "not a list of paths" paths))
  (filter values
    (map (lambda (path matched?) (and matched? path)) paths (%map-matches pattern (map %name paths) (lambda (b start match) match)))))

;; As Emacs's expand-file-name takes it, so the file goes where the
;; question says; a name such as ~old is a name of its own. One that names
;; no file is kept as it is, for its refusal to show.
(define (%place-in folder name)
  (define (starts? prefix)
    (let ([n (string-length prefix)]) (and (fx>= (string-length name) n) (string=? prefix (substring name 0 n)))))
  (if (and (not (%no-name? name)) (or (starts? "/") (starts? "~/")))
      (files:expanded-path name)
      (string-append folder name)))

(define (%no-name? path) (and (member (path-last path) '("" "." "..")) #t))

(define (%renamings paths pattern replacement whole-path?)
  (let* ([texts (if whole-path? paths (map %name paths))] [count -1]
         [renamed (%map-matches pattern texts
                    (lambda (b start match)
                      (and match
                           (begin
                             (set! count (fx+ count 1))
                             (list (fx- (search:match-start match) start) (search:expand b match replacement count)
                                   (fx- (search:match-end match) start))))))])
    (filter values
      (map (lambda (path text r)
             (and r
                  (let ([new (string-append (substring text 0 (car r)) (cadr r) (substring text (caddr r) (string-length text)))])
                    (cons path (%place-in (if whole-path? (files:directory) (%with-slash (path-parent path))) new)))))
           paths texts renamed))))

(define (%read-renaming)
  (let* ([paths (let ([paths (chosen-paths)]) (refuse-another-computer 'file-operations:rename-matching paths) paths)]
         [whole-path? (eqv? (commands:prefix-argument) 0)]
         [pattern (%read-pattern (if whole-path? "Rename whole paths from (regexp): " "Rename from (regexp): "))])
    (values paths pattern (ask:line (format "Rename ~a to: " pattern)) whole-path?)))

(define %renaming-answers
  (list (ask:option "y" "yes" 'yes) (ask:option "n" "no" 'no) (ask:option "!" "all the rest" 'all) (ask:option "q" "quit" 'quit)))

(define (%renaming-question path to whole-path?)
  (if whole-path?
      (format "Rename ~a to ~a? " (files:abbreviated-path path) (files:abbreviated-path to))
      (format "Rename ~a to ~a? " (%name path) (%path-from (%with-slash (path-parent path)) to))))

(commands:define-command (rename-matching [(paths pattern replacement whole-path?) (%read-renaming)])
  "Renames each of PATHS whose name the regexp PATTERN matches, asking for each: REPLACEMENT, a template of search:expand, takes the place of the first match; with WHOLE-PATH?, given as C-u 0, of the first in the whole path."
  (%check-paths 'file-operations:rename-matching paths)
  (%check-path 'file-operations:rename-matching pattern)
  (%check-path 'file-operations:rename-matching replacement)
  (let ([renamings (%renamings paths pattern replacement whole-path?)] [answer #f])
    (define (agreed? path to)
      (unless (memq answer '(all quit))
        (set! answer (ask:multiple-choice (%renaming-question path to whole-path?) %renaming-answers)))
      (memq answer '(yes all)))
    (refuse-another-computer 'file-operations:rename-matching (append paths (map cdr renamings)))
    (if (null? renamings)
        (ask:message (format "No name matches ~a" pattern))
        (%for-each-path! (operation rename) "move" "Moved" (map car renamings) '()
          (lambda (path)
            (let ([to (cdr (assoc path renamings))])
              (when (%no-name? to)
                (error 'file-operations (format "its new name would be ~s" (path-last to))))
              (and (or (%same-path? path to) (agreed? path to))
                   (%put! %rename-noting! path to))))))))

(define (%read-path-and-target who verb)
  (let* ([path (ask:file-name (string-append verb " file: "))] [paths (list (%named-path who path))])
    (refuse-another-computer who paths)
    (values path (%ask-target (format "~a ~a to: " verb (%name (car paths))) paths (target-folder paths)))))

(commands:define-command (rename-file [(path target) (%read-path-and-target 'file-operations:rename-file "Rename")])
  "Renames PATH to TARGET, or moves it into the folder TARGET, as file-operations:rename does."
  (%rename! 'file-operations:rename-file (list (%named-path 'file-operations:rename-file path)) target))

(commands:define-command (copy-file [(path target) (%read-path-and-target 'file-operations:copy-file "Copy")])
  "Copies PATH to TARGET, or into the folder TARGET, as file-operations:copy does."
  (%copy! 'file-operations:copy-file (list (%named-path 'file-operations:copy-file path)) target))

(define (%read-new-file who question)
  (let ([folder (files:directory)])
    (refuse-another-computer who (list folder))
    (ask:new-file-name question folder)))

(define (%make! who refusal path make!)
  (refuse-another-computer who (list path))
  (let ([paths (append (%missing-folders (path-parent path)) (list path))])
    (guard (c [(i/o-file-already-exists-error? c)
               (raise (condition (make-i/o-file-already-exists-error path) (make-who-condition who) (make-format-condition)
                                 (make-message-condition refusal)
                                 (make-irritants-condition (list (files:abbreviated-path path)))))])
      (%call-making (operation make) paths (lambda () (make! path))))
    (%tell! (operation make) (map %made paths))))

(commands:define-command (make-folder [path (%read-new-file 'file-operations:make-folder "Create folder: ")])
  "Makes the folder PATH and any missing folder above it."
  (%make! 'file-operations:make-folder "Cannot create folder ~a: it exists"
    (%named-path 'file-operations:make-folder path) files:make-folder))

(commands:define-command (make-file [path (%read-new-file 'file-operations:make-file "Create empty file: ")])
  "Makes the empty file PATH and any missing folder above it."
  (%check-path 'file-operations:make-file path)
  (%make! 'file-operations:make-file "Cannot create file ~a: it exists"
    (files:expanded-path path (files:directory)) files:make-file))

;; Dired's C-u w names the marked files from an inserted subfolder, which
;; no view here holds, so C-u picks the paths as no prefix does.
(define (%paths-to-name)
  (let ([view (views:current)] [prefix (commands:prefix-argument)])
    (if (and view (pair? prefix)) (chosen-paths view #f) (chosen-paths))))

(commands:define-command (copy-names-as-kill [paths (%paths-to-name)])
  "Pushes the names of PATHS, joined by spaces, onto the kill ring; with the prefix argument 0, their whole paths."
  (%check-paths 'file-operations:copy-names-as-kill paths)
  (let ([text (fold-left (lambda (s p) (if (string=? s "") p (string-append s " " p))) ""
                         (if (eqv? (commands:prefix-argument) 0) paths (map %name paths)))])
    (kill-ring:push! (list text))
    (ask:message text)))

(hooks:add! files:after-rename %note-in-place)

(for-each (lambda (command) (tables:set! commands:command-modes command (list lists-files?)))
  (list copy copy-names-as-kill delete delete-permanently make-symbolic-link rename rename-matching))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list copy-file delete-file make-file make-folder rename-file))
