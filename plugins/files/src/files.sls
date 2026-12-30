#!tuna
(plugin files)
(import (paths) (buffers) (document) (jobs) (commands) (keys) (ask) (ending) (files disk) (files paths) (hooks) (options) (tables)
        (saved) (web) (prefix (paths text) text:) (only (host) host-real-path))

(define %self (current-owner))

(options:define-option require-final-newline #f boolean?
  "When true, saving a file buffer whose text does not end in a line break adds one, as an edit.")

(options:define-option trim-trailing-whitespace? #f boolean?
  "When true, saving a file buffer deletes the spaces and tabs ending each line and the empty lines ending the text, as edits, before files:require-final-newline adds a line break.")

(hooks:define-hook after-visit
  "Called with a buffer after it has visited a file, before files:visit returns.")

(hooks:define-hook after-temporary-visit
  "Called with a buffer after it has visited a file temporarily, before files:visit-temporarily returns, in place of files:after-visit: the work a temporary visit allows.")

(hooks:define-hook before-save
  "Called with a buffer as a save of it starts; an entry may edit it. The save may still ask the user something, and the edits stay when the user says no.")

(hooks:define-hook write-begins
  "Called with a buffer as a save takes the text it writes. An entry may neither edit the buffer nor wait, since the text is taken once every entry has returned.")

(hooks:define-hook after-save
  "Called with a buffer after its file has been written.")

(hooks:define-hook after-revert
  "Called with a buffer after its file has been read into it again.")

(hooks:define-hook unsaved-kept
  "Called with a modified buffer when Tuna is asked to exit or to kill the buffer; an entry that returns true keeps the buffer's unsaved edits, so neither asks about it.")

(hooks:define-hook folder-visitors
  "Called with a folder's resolved path when files:visit finds a folder; the first entry, by depth, that returns a buffer gives files:visit its result.")

(hooks:define-hook content-visitors
  "Called with a file's resolved path and its first bytes, a bytevector, when files:visit opens a file of this computer that no buffer visits, before it asks whether to open a binary or a large one. The first entry, by depth, that returns a buffer and not #f gives files:visit its result, and the file is not read as text; files:visit-literally calls none.")

(hooks:define-hook after-rename
  "Called with the old and new paths after files:rename-file has renamed a file or folder and moved the buffers visiting it.")

(hooks:define-hook renamers
  "Procedures of a path and its new path, both absolute, that move the path themselves, as a version control system's own move does, and return #t; return #f when the path is not theirs; or raise to refuse. files:rename-file-through-version-control asks them by depth.")

(hooks:define-hook visited-path-changed
  "Called with a buffer, the path it visited or #f, and the path it visits after it has started visiting another file, by files:write-file or files:rename-file; before the write that may follow.")

(hooks:define-hook directory-finders
  "Called with a buffer by files:directory; the first entry, by depth, that returns a folder, a string starting with /, gives the buffer's folder. files' own entry, files:file-directory, is at depth -10.")

(define (%absolute-folder? v)
  (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/)))

(options:define-option directory-override #f
  (lambda (v)
    (or (not v)
        (and (pair? v) (buffers:buffer? (car v)) (%absolute-folder? (cdr v)))))
  "#f, or a pair of a buffer and a folder starting with /, which files:directory of that buffer returns; a command binds it with options:with for the commands it runs.")

(define (%within? path folder)
  (let ([n (string-length folder)])
    (and (fx>= (string-length path) n) (string=? (substring path 0 n) folder)
         (or (fx= (string-length path) n) (char=? (string-ref path n) #\/)))))

(define (renamed-path path from to)
  (for-each (lambda (x) (unless (string? x) (assertion-violation 'files:renamed-path "not a string" x)))
            (list path from to))
  (and (%within? path from)
       (string-append to (substring path (string-length from) (string-length path)))))

(define (%without-final-slash folder)
  (let ([n (string-length folder)])
    (if (and (fx> n 1) (char=? (string-ref folder (fx- n 1)) #\/))
        (substring folder 0 (fx- n 1))
        folder)))

;; Files are named by their true paths, so the home folder is matched
;; resolved through symbolic links, the form ~ stands for, and as HOME
;; gives it too. A home of / is left alone, as Emacs leaves it, since
;; every path would start with ~.
(define (%home-forms home)
  (let ([given (and home (%without-final-slash home))])
    (if (and given (fx> (string-length given) 1))
        (let ([true (host-real-path given)])
          (if (or (not true) (string=? true given) (fx<= (string-length true) 1)) (list given) (list true given)))
        '())))

;; Resolving the home folder reads the disk, so it is done as this body
;; runs, and again only for another value of HOME.
(define %home-folders-of
  (let ([home (getenv "HOME")]) (cons home (%home-forms home))))

(define (%home-folders)
  (let ([home (getenv "HOME")] [known %home-folders-of])
    (if (equal? (car known) home)
        (cdr known)
        (let ([forms (%home-forms home)])
          (set! %home-folders-of (cons home forms))
          forms))))

(define (portable-path path)
  (unless (string? path)
    (assertion-violation 'files:portable-path "not a string" path))
  (let ([home (find (lambda (home) (%within? path home)) (%home-folders))])
    (if home
        (string-append "~" (substring path (string-length home) (string-length path)))
        path)))

;; Users advise this one to show folders under other names, which
;; expanded-path cannot undo, so a path is never saved as this gives it.
(define (abbreviated-path path)
  (unless (string? path)
    (assertion-violation 'files:abbreviated-path "not a string" path))
  (portable-path path))

;; The disk is not read, as Emacs's expand-file-name does not read it, so
;; a .. after a symbolic link leaves the link's text, not its target. A
;; ~user path raises: the user database may wait on a network, and only
;; processes looks a user up, off the main thread.
(define expanded-path
  (case-lambda
    [(path) (expanded-path path (current-directory))]
    [(path folder)
     (unless (string? path)
       (assertion-violation 'files:expanded-path "not a string" path))
     (unless (%absolute-folder? folder)
       (assertion-violation 'files:expanded-path "not a folder starting with /" folder))
     (let* ([n (text:computer-length path)] [computer (string-append (substring path 0 n) "/")] [name (substring path n (string-length path))])
       (cond
         [(string=? name "") (if (fx= n 0) (paths:name->path "" folder) computer)]
         [(char=? (string-ref name 0) #\~)
          (unless (or (fx= (string-length name) 1) (char=? (string-ref name 1) #\/))
            (assertion-violation 'files:expanded-path "a path starting with ~user" path))
          (let ([home (if (fx= n 0) (if (null? (%home-folders)) "" (car (%home-folders))) (jobs:call %home-finder computer #f))])
            (paths:name->path (if (fx= (string-length name) 1) home (string-append home (substring name 1 (string-length name)))) computer))]
         [(char=? (string-ref name 0) #\/) (paths:name->path name computer)]
         [else (paths:name->path name folder)]))]))

(jobs:define-disk-worker (%home-finder top input emit)
  (may-run-late)
  (emit (or (getenv "HOME") "/")))

(define (%noncharacter? c)
  (let ([n (char->integer c)])
    (or (fx<= #xFDD0 n #xFDEF) (fx= (fxand n #xFFFE) #xFFFE))))

;; A control or format character hides in a name as it is shown, as
;; U+202E turns an extension round; the punctuation is what FAT and
;; Windows refuse, so the file can be copied to a USB stick.
(define (%unsafe-in-name? c)
  (or (memq (char-general-category c) '(Cc Cf Zl Zp))
      (%noncharacter? c)
      (memv c '(#\: #\* #\? #\" #\< #\> #\|))))

(define (%unsafe-at-start? c) (or (memv c '(#\. #\- #\~)) (char-whitespace? c)))

(define (%unsafe-at-end? c) (or (char=? c #\.) (char-whitespace? c)))

(define (%without-unsafe-end s)
  (let loop ([end (string-length s)])
    (if (and (fx> end 0) (%unsafe-at-end? (string-ref s (fx- end 1))))
        (loop (fx- end 1))
        (substring s 0 end))))

(define (%without-unsafe-ends s)
  (let ([n (string-length s)])
    (let loop ([start 0])
      (if (and (fx< start n) (%unsafe-at-start? (string-ref s start)))
          (loop (fx+ start 1))
          (%without-unsafe-end (substring s start n))))))

;; RFC 2183 and RFC 6266 keep only a name's last part, and a name
;; written on Windows separates its parts with \.
(define (%last-part name)
  (let loop ([i (string-length name)])
    (cond
      [(fx= i 0) name]
      [(memv (string-ref name (fx- i 1)) '(#\/ #\\)) (substring name i (string-length name))]
      [else (loop (fx- i 1))])))

;; An extension that leaves its base no room is dropped rather than kept
;; alone, which would make a hidden file.
(define (%within-name-limit name)
  (if (fx<= (bytevector-length (string->utf8 name)) name-limit)
      name
      (let* ([start (file-name-extension-start name)]
             [base (substring name 0 start)]
             [extension (substring name start (string-length name))]
             [room (fx- name-limit (bytevector-length (string->utf8 extension)))]
             [kept (if (fx> room 0) (%without-unsafe-end (utf8-prefix base room)) "")])
        (if (string=? kept "")
            (%without-unsafe-end (utf8-prefix base name-limit))
            (string-append kept extension)))))

(define (%safe-name name)
  (let ([s (%without-unsafe-ends
             (list->string (map (lambda (c) (if (%unsafe-in-name? c) #\_ c))
                                (string->list (string-normalize-nfc (%last-part name))))))])
    (and (not (for-all (lambda (c) (memv c '(#\_ #\-))) (string->list s)))
         (%within-name-limit s))))

(define (safe-file-name name default)
  (unless (string? name)
    (assertion-violation 'files:safe-file-name "not a string" name))
  (unless (string? default)
    (assertion-violation 'files:safe-file-name "not a string" default))
  (unless (equal? (%safe-name default) default)
    (assertion-violation 'files:safe-file-name "not a file name" default))
  (or (%safe-name name) default))

(options:define-option offer-save? #t boolean?
  "When false in a buffer that visits no file, the buffer holds nothing to save: killing it asks nothing, and files:save-buffer leaves it alone.")

(options:define-option delete-by-moving-to-trash? #t boolean?
  "When true, commands that delete files for the user move them to the trash with files:move-to-trash; otherwise they delete them outright.")

(define (%joined parts separator)
  (if (null? parts)
      ""
      (fold-left (lambda (s part) (string-append s separator part)) (car parts) (cdr parts))))

(define (%angle-brackets base folders)
  (string-append base "<" (%joined folders "/") ">"))

(options:define-option buffer-name-style %angle-brackets procedure?
  "The name of a file's buffer when another file's buffer would share it: a procedure of the file's name and the names of the folders that tell it apart, outermost first and \"\" first when they reach the root, that returns a string."
  (lambda (style) (rename-groups!)))

(options:define-option large-file-threshold 10000000 (lambda (v) (or (not v) (and (integer? v) (exact? v) (>= v 0))))
  "The size in bytes past which files:visit asks before it reads a file whether to open it, not to, or to open it literally; #f never asks, as Emacs's large-file-warning-threshold.")

;; A file opened literally is saved as (literal PATH), so a restart opens
;; it as it was opened.
(define (%saved-visit? v)
  (or (string? v)
      (and (list? v) (fx= (length v) 2) (eq? (car v) 'literal) (string? (cadr v)))))

(define (%saved-visit-path v) (if (string? v) v (cadr v)))

(define (%saved-visits-with change)
  (lambda (visits) (map (lambda (v) (if (string? v) (change v) (list 'literal (change (cadr v))))) visits)))

(saved:define-saved %visits '() (lambda (v) (and (list? v) (for-all %saved-visit? v)))
  (%saved-visits-with portable-path) (%saved-visits-with expanded-path))

(define-condition-type &canceled &error %make-canceled %canceled?)

(define-condition-type %&folder &i/o-filename %make-folder %folder?)

(define-condition-type %&visited-elsewhere &i/o-filename %make-visited-elsewhere %visited-elsewhere?)

(define-condition-type %&confirmation-needed &i/o-filename %make-confirmation-needed %confirmation-needed?)

;; Raised by an answer of the disk, so not when its computer gave none.
(define-condition-type %&answered &condition %make-answered %answered?)

(define (%raise-visited-elsewhere who path buffer)
  (raise (condition (%make-visited-elsewhere path) (make-who-condition who) (make-format-condition)
                    (make-message-condition "Buffer ~a already visits ~a")
                    (make-irritants-condition (list (buffers:name buffer) (abbreviated-path path))))))

;; A job's raise would go to report as well as to the task waiting for
;; it, so a worker hands back its failure as data.
(jobs:define-disk-worker (%opener name input emit)
  (may-run-late)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (open-raw name (car input) (cadr input)))))

(jobs:define-worker (%decoder input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (raw->contents (car input) (cdr input)))))

(jobs:define-worker (%differ input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (apply raw-changes input))))

(jobs:define-worker (%encoder input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (encode-document (car input) (cdr input)))))

;; It writes over nothing but the text last read or written, or what the
;; user has allowed, so it does no harm late.
(jobs:define-disk-worker (%saver name input emit)
  (may-run-late)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (apply save-raw name input))))

(jobs:define-disk-worker (%folder-maker folder input emit)
  (may-run-late)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (make-folders folder))))

(jobs:define-disk-worker (%renamer names replace? emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (rename-path (car names) (cadr names) replace? (lambda () (emit 'moved))))))

(jobs:define-disk-worker (%rename-checker names replace? emit)
  (may-run-late)
  (import (files disk))
  (emit (guard (c [#t (failure c)])
          (check-rename (car names) (cadr names) replace?)
          (if (file-directory? (cadr names) #f) 'folder 'checked))))

(jobs:define-disk-worker (%copier names replace? emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (copy-path (car names) (cadr names) replace?))))

(jobs:define-disk-worker (%deleter name input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (delete-path name))))

(jobs:define-disk-worker (%linker name input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (make-link (car input) name (cadr input)))))

(jobs:define-disk-worker (%trasher name input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (trash-path name))))

(jobs:define-disk-worker (%folder-creator name input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (make-new-folder name))))

(jobs:define-disk-worker (%new-file-writer folder input emit)
  (import (files disk) (files paths))
  (emit (guard (c [#t (failure c)]) (apply write-new-file (true-path folder) input))))

;; A file that cannot be read counts as unchanged, so its buffer is left
;; as a gone file's is.
(jobs:define-disk-worker (%fingerprinter names input emit)
  (may-run-late)
  (import (files disk))
  (emit (map (lambda (name)
               (or (guard (c [#t #f]) (disk-fingerprint name))
                   (and (not (kind-on-disk name)) 'missing)))
             names)))

(jobs:define-disk-worker (%file-creator name input emit)
  (import (files disk))
  (emit (guard (c [#t (failure c)]) (make-new-file name))))

(jobs:define-disk-worker (%unreadable-finder names input emit)
  (may-run-late)
  (import (files disk))
  (emit (filter (lambda (name) (not (readable? name))) names)))

(jobs:define-disk-worker (%kind-finder name input emit)
  (may-run-late)
  (import (files disk))
  (emit (kind-on-disk name)))

(jobs:define-disk-worker (%kinds-finder names input emit)
  (may-run-late)
  (import (files disk))
  (emit (map kind-of-path names)))

(jobs:define-disk-worker (%resolver name input emit)
  (may-run-late)
  (import (files disk) (files paths))
  (emit (let ([true (true-path name)]) (cons true (kind-on-disk true)))))

(jobs:define-disk-worker (%folders-resolver name input emit)
  (may-run-late)
  (import (files disk))
  (emit (true-folders-path name)))

(module %internals
  (check-main-thread check-buffer check-path check-task file-entry entry-of entry-path entry-length entry-hash entry-format
   entry-left-alone entry-left-alone-set! entry-missing
   entry-live? literal-entry? visited-buffers buffer-at open-buffer! remember-read! take-read!
   move-entry! move-entries-under! check-not-visited-under with-entry-lock disk-job data-job run-operation record-read!
   prepare-save! save! forget-killed! rename-groups!
   remember-raw! take-raw!
   open-pending! save-visits! mark-temporary! end-temporary! temporary-buffer?)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  (define (check-buffer who b)
    (unless (buffers:buffer? b)
      (assertion-violation who "not a buffer" b))
    (check-main-thread who))

  (define (check-path who path)
    (unless (string? path)
      (assertion-violation who "not a string" path))
    (check-main-thread who))

  (define (check-task who)
    (unless (current-task)
      (assertion-violation who "not in a task")))

  (define-record-type entry
    (sealed #t)
    (fields buffer (mutable path) (mutable given-name) (mutable length) (mutable hash)
            (mutable format) (mutable holder) (mutable job) (mutable waiters) (mutable left-alone)
            (mutable missing)))

  (define by-buffer (make-eq-hashtable))
  (define by-path (make-hashtable string-hash string=?))
  (define visited '())
  (define pending (%visits))
  ;; Keyed by the reading task, so concurrent visits of one file keep
  ;; their reads apart; weak, so a read no visit takes is dropped with its
  ;; task.
  (define last-reads (make-weak-eq-hashtable))
  (define last-raws (make-weak-eq-hashtable))

  (define (entry-of b) (eq-hashtable-ref by-buffer b #f))

  (define (file-entry who b)
    (check-buffer who b)
    (or (entry-of b) (assertion-violation who "the buffer visits no file" b)))

  (define (entry-live? e) (eq? (entry-of (entry-buffer e)) e))

  (define (literal-entry? e) (text-format-literal? (entry-format e)))

  (define (visited-buffers) (reverse (map entry-buffer visited)))

  (define (buffer-at path)
    (let ([e (hashtable-ref by-path path #f)])
      (and e (entry-buffer e))))

  ;; A temporary visit is no visit a restart should open again.
  (define temporary (make-weak-eq-hashtable))

  (define (mark-temporary! b)
    (eq-hashtable-set! temporary b #t)
    (save-visits!))

  (define (end-temporary! b)
    (and (eq-hashtable-ref temporary b #f)
         (begin
           (eq-hashtable-delete! temporary b)
           (save-visits!)
           #t)))

  (define (temporary-buffer? b) (eq-hashtable-ref temporary b #f))

  (define (saved-visit e) (if (literal-entry? e) (list 'literal (entry-path e)) (entry-path e)))

  (define (save-visits!)
    (saved:set! %visits (append (map saved-visit (reverse (remp (lambda (e) (temporary-buffer? (entry-buffer e))) visited)))
                                pending)))

  (define (add-entry! e)
    (eq-hashtable-set! by-buffer (entry-buffer e) e)
    (hashtable-set! by-path (entry-path e) e)
    (set! visited (cons e visited)))

  (define (folder-names folder)
    (let loop ([chars (string->list folder)] [part '()] [parts '()])
      (define (close) (if (null? part) parts (cons (list->string (reverse part)) parts)))
      (cond
        [(null? chars) (reverse (close))]
        [(char=? (car chars) #\/) (loop (cdr chars) '() (close))]
        [else (loop (cdr chars) (cons (car chars) part) parts)])))

  (define (styled-name base folders)
    (let ([name ((buffer-name-style) base folders)])
      (unless (and (string? name) (fx> (string-length name) 0))
        (assertion-violation 'files:buffer-name-style "not a name" name))
      name))

  (define (name-at path parts k)
    (let ([base (let ([last (path-last path)])
                  (if (buffers:internal-name? last) (string-append "|" last) last))])
      (if (fx= k 0)
          base
          (let ([n (length parts)])
            (styled-name base (if (fx>= k n) (cons "" parts) (list-tail parts (fx- n k))))))))

  ;; As uniquify-strip-common-suffix, on by default in Emacs: folders that
  ;; end every path alike tell none apart, so files in parallel trees,
  ;; such as two checkouts, are named by the folders where the trees part.
  (define (without-common-ends folder-lists)
    (let loop ([reversed (map reverse folder-lists)])
      (if (and (pair? (cdr reversed))
               (for-all pair? reversed)
               (for-all (lambda (r) (string=? (car r) (caar reversed))) (cdr reversed)))
          (loop (map cdr reversed))
          (map reverse reversed))))

  (define (distinct? names)
    (let ([seen (make-hashtable string-hash string=?)])
      (for-all (lambda (name)
                 (and (not (hashtable-contains? seen name))
                      (begin (hashtable-set! seen name #t) #t)))
               names)))

  (define (free-name name taken?)
    (if (taken? name)
        (let loop ([n 2])
          (let ([candidate (format "~a<~a>" name n)])
            (if (taken? candidate) (loop (fx+ n 1)) candidate)))
        name))

  (define (group-names paths taken?)
    (let* ([folder-lists (without-common-ends (map (lambda (p) (folder-names (path-parent p))) paths))]
           [top (fx+ 1 (apply fxmax 0 (map length folder-lists)))])
      (let loop ([k (if (null? (cdr paths)) 0 1)])
        (let ([names (map (lambda (p parts) (name-at p parts k)) paths folder-lists)])
          (cond
            [(and (distinct? names) (not (exists taken? names))) names]
            [(fx>= k top) (map (lambda (name) (free-name name taken?)) names)]
            [else (loop (fx+ k 1))])))))

  ;; A buffer the user renamed keeps its name.
  (define (group base)
    (filter (lambda (e)
              (and (string=? (path-last (entry-path e)) base)
                   (string=? (buffers:name (entry-buffer e)) (entry-given-name e))))
            (reverse visited)))

  (define (taken-by-others members)
    (let ([mine (map entry-buffer members)])
      (lambda (name)
        (let ([b (buffers:find name)])
          (and b (not (memq b mine)))))))

  ;; Renaming one buffer to the name another is about to leave would
  ;; clash, so when any new name is held, every buffer first moves aside.
  (define (rename-members! members names)
    (let ([changes (filter (lambda (c) (not (string=? (buffers:name (entry-buffer (car c))) (cdr c))))
                           (map cons members names))])
      (when (exists (lambda (c) (buffers:find (cdr c))) changes)
        (for-each (lambda (c) (buffers:rename! (entry-buffer (car c)) (string-append (cdr c) "\x0;")))
                  changes))
      (for-each (lambda (c)
                  (buffers:rename! (entry-buffer (car c)) (cdr c))
                  (entry-given-name-set! (car c) (cdr c)))
                changes)))

  (define (rename-group! base)
    (let ([members (group base)])
      (unless (null? members)
        (rename-members! members (group-names (map entry-path members) (taken-by-others members))))))

  ;; Every group's names are found before any is renamed, so a style that
  ;; raises for one group leaves every name as it was. Each group is named
  ;; against the names the groups before it will take, not the ones their
  ;; buffers hold now, since they are renamed first.
  (define (rename-groups!)
    (let loop ([bases (fold-left (lambda (bases e) (let ([base (path-last (entry-path e))]) (if (member base bases) bases (cons base bases))))
                                 '() visited)]
               [planned '()] [earlier '()] [renames '()])
      (if (null? bases)
          (without-cancels
            (lambda ()
              (for-each (lambda (r) (rename-members! (car r) (cdr r))) (reverse renames))))
          (let* ([members (group (car bases))]
                 [mine (map entry-buffer members)]
                 [taken? (lambda (name)
                           (or (member name planned)
                               (let ([b (buffers:find name)])
                                 (and b (not (memq b mine)) (not (memq b earlier))))))]
                 [names (if (null? members) '() (group-names (map entry-path members) taken?))])
            (loop (cdr bases) (append names planned) (append mine earlier) (cons (cons members names) renames))))))

  (define (name-for! path)
    (let* ([members (group (path-last path))]
           [names (group-names (append (map entry-path members) (list path)) (taken-by-others members))])
      (rename-members! members (list-head names (length members)))
      (list-ref names (length members))))

  (define (remember-raw! path raw) (eq-hashtable-set! last-raws (current-task) (cons path raw)))

  (define (take-raw! path)
    (let ([last (eq-hashtable-ref last-raws (current-task) #f)])
      (eq-hashtable-delete! last-raws (current-task))
      (and last (string=? path (car last)) (cdr last))))

  (define (remember-read! read) (eq-hashtable-set! last-reads (current-task) read))

  (define (take-read!)
    (let ([read (eq-hashtable-ref last-reads (current-task) #f)])
      (eq-hashtable-delete! last-reads (current-task))
      read))

  ;; Tuna's dynamic-wind holds cancels off while its in runs, so bookkeeping
  ;; done there is never left half done.
  (define (without-cancels thunk)
    (let ([result #f])
      (dynamic-wind (lambda () (set! result (thunk))) void void)
      result))

  ;; A document other than the one read carries edits made on the way,
  ;; so the buffer starts modified.
  (define (open-buffer! path doc length hash read)
    (without-cancels
      (lambda ()
        (let* ([b (buffers:make (name-for! path) doc)]
               [e (make-entry b path (buffers:name b) length hash
                    (if read (contents-format read) plain-text-format) #f #f '() #f
                    (and read (contents-missing? read)))])
          (unless (and read (eq? doc (contents-document read)))
            (buffers:set-modified! b #t))
          (when (and read (contents-write-protected? read))
            (buffers:set-read-only! b #t))
          (add-entry! e)
          (set! pending (filter (lambda (v) (not (string=? (%saved-visit-path v) path))) pending))
          (save-visits!)
          b))))

  ;; Entries no buffer has any more, whose files a job still writes: the
  ;; next write of such a file waits for it.
  (define left-writing '())

  (define (leave-entry! e)
    (when (entry-job e) (set! left-writing (cons e left-writing))))

  (define (forget-entry! e)
    (without-cancels
      (lambda ()
        (leave-entry! e)
        (eq-hashtable-delete! by-buffer (entry-buffer e))
        (hashtable-delete! by-path (entry-path e))
        (set! visited (remq e visited))
        (rename-group! (path-last (entry-path e)))
        (save-visits!))))

  (define (move-entry! b path)
    (let* ([old (let ([e (entry-of b)]) (and e (entry-path e)))]
           [e (move-entry-quietly! b path)])
      (unless (equal? old path)
        (buffers:with-buffer b (visited-path-changed b old path)))
      e))

  ;; The buffer leaves its name first, so a file named as the buffer is
  ;; not given a name made distinct from the buffer's own. Another path
  ;; gets an entry of its own, so that a save still writing the old path,
  ;; which may wait for its computer, neither holds the new one up nor
  ;; counts as a write of it.
  (define (move-entry-quietly! b path)
    (without-cancels
      (lambda ()
        (buffers:rename! b (string-append (buffers:name b) "\x0;"))
        (let ([e (entry-of b)])
          (when e
            (hashtable-delete! by-path (entry-path e))
            (set! visited (remq e visited)))
          (let ([name (name-for! path)])
            (buffers:rename! b name)
            (let ([new (cond
                         [(not e) (make-entry b path name 0 fnv-basis plain-text-format #f #f '() #f #t)]
                         [(string=? path (entry-path e))
                          (entry-given-name-set! e name)
                          (entry-left-alone-set! e #f)
                          e]
                         [else
                          (leave-entry! e)
                          (make-entry b path name (entry-length e) (entry-hash e) (entry-format e) #f #f '() #f (entry-missing e))])])
              (add-entry! new)
              (when e (rename-group! (path-last (entry-path e))))
              (save-visits!)
              new))))))

  ;; The hook is called as the save is recorded, not when the saving task
  ;; resumes, since a cancel can reach that task after the file is written.
  (define (record-save! e version result)
    (when (and (entry-live? e) (pair? result) (number? (car result)))
      (let ([b (entry-buffer e)])
        (without-cancels
          (lambda ()
            (entry-length-set! e (car result))
            (entry-hash-set! e (cadr result))
            (entry-left-alone-set! e #f)
            (entry-missing-set! e #f)
            ;; Set again when an edit came during the write, so the mark of
            ;; the save before goes: its text is no longer the file's.
            (buffers:set-modified! b #f)
            (unless (= version (buffers:version b))
              (buffers:set-modified! b #t))
            (save-visits!)))
        (ask:message (string-append "Wrote " (abbreviated-path (entry-path e))))
        (buffers:with-buffer b (after-save b)))))

  ;; Recorded before the edit, so a cancel between them leaves the buffer
  ;; modified against the file now on disk rather than against the old one.
  (define (record-read! e read)
    (without-cancels
      (lambda ()
        (entry-length-set! e (contents-length read))
        (entry-hash-set! e (contents-hash read))
        (entry-left-alone-set! e #f)
        (entry-missing-set! e #f)
        (entry-format-set! e (contents-format read)))))

  ;; As Emacs's delete-trailing-whitespace, text the buffer refuses to
  ;; change is left as it is and the rest is trimmed. Lines go last first,
  ;; so each deletion leaves the positions of the lines above it.
  (define (trim-trailing-whitespace! b)
    (define (delete! start end)
      (guard (c [(buffers:refused? c) (void)])
        (buffers:replace! b start end "")))
    (unless (buffers:read-only? b)
      (let* ([doc (buffers:document b)] [end (fx- (document:length doc) 1)])
        (let loop ([line (document:line doc end)] [line-end end])
          (let* ([start (fxmax 1 (document:line-start doc line))]
                 [blanks (let back ([p line-end])
                           (if (and (fx> p start) (memv (document:token doc (fx- p 1)) '(#\space #\tab))) (back (fx- p 1)) p))])
            (when (fx< blanks line-end) (delete! blanks line-end))
            (when (fx> line 1) (loop (fx- line 1) (fx- start 1))))))
      (let* ([doc (buffers:document b)] [end (fx- (document:length doc) 1)]
             [text-end (let back ([p end])
                         (if (and (fx> p 1) (eqv? (document:token doc (fx- p 1)) #\newline)) (back (fx- p 1)) p))])
        (when (fx>= (fx- end text-end) 2)
          (delete! (fx+ text-end 1) end)))))

  (define (add-final-newline! b)
    (let* ([doc (buffers:document b)] [n (document:length doc)])
      (when (and (fx> n 2) (not (buffers:read-only? b)) (not (eqv? (document:token doc (fx- n 2)) #\newline)))
        (buffers:replace! b (fx- n 1) (fx- n 1) "\n"))))

  ;; Whoever takes a waiter out of this list resumes it, so none is
  ;; resumed twice.
  (define waiting '())

  (define (take-waiter! w)
    (and (memq w waiting)
         (begin (set! waiting (remq w waiting)) #t)))

  (define (wake-waiters! e)
    (let ([waiters (entry-waiters e)])
      (entry-waiters-set! e '())
      (for-each (lambda (w) (when (take-waiter! w) ((cdr w) void))) waiters)))

  ;; A task that holds the lock, or a job still writing the file, makes
  ;; others wait. Tuna's dynamic-wind runs its out at each pause as well as
  ;; at the end, so the lock goes only once the body has returned or a
  ;; raise is leaving it; the in and out hold cancels off. Two handlers note
  ;; the raise: a cancel landing in the inner one as it starts reaches the
  ;; outer, and cancels come a thousand calls apart.
  (define (with-entry-lock who e thunk)
    (let ([me (current-task)])
      (if (and me (eq? (entry-holder e) me))
          (thunk)
          (let ([entered #f] [leaving #f])
            (define (note c)
              (set! leaving #t)
              (let ([v (raise-continuable c)])
                (set! leaving #f)
                v))
            (let wait ()
              (let ([busy (if (or (entry-holder e) (entry-job e))
                              e
                              (find (lambda (left) (string=? (entry-path left) (entry-path e))) left-writing))])
                (when busy
                  (suspend
                    (lambda (resume)
                      (without-cancels
                        (lambda ()
                          (let ([w (cons who resume)])
                            (set! waiting (cons w waiting))
                            (entry-waiters-set! busy (cons w (entry-waiters busy))))))))
                  (wait))))
            (dynamic-wind
              (lambda ()
                (entry-holder-set! e me)
                (unless entered
                  (set! entered #t)
                  (set! leaving #t)))
              (lambda ()
                (with-exception-handler note
                  (lambda ()
                    (with-exception-handler note
                      (lambda ()
                        (set! leaving #f)
                        (call-with-values thunk
                          (lambda results (set! leaving #t) (apply values results))))))))
              (lambda ()
                (when (and leaving (eq? (entry-holder e) me))
                  (entry-holder-set! e #f)
                  (wake-waiters! e))))))))

  (define (failed result who path)
    (define (as-path x)
      (if (and path (string? x) (%absolute-folder? x)) (paths:name->path x (if (string? path) path (car path))) x))
    (and (failure? result)
         (let ([irritants (map (lambda (x) (let ([x (as-path x)]) (if (string? x) (abbreviated-path x) x))) (failure-irritants result))]
               [format? (failure-format? result)])
           (raise (condition (failure-base-condition result as-path) (%make-answered)
                             (make-who-condition who)
                             (make-message-condition
                               (if format? (apply format (failure-message result) irritants) (failure-message result)))
                             (make-irritants-condition (if format? '() irritants)))))))

  ;; Its result is recorded as it arrives, so a save is known even
  ;; when the waiting task has been signalled; and the entry stays busy
  ;; until the job ends, so another save cannot read the file mid-write.
  ;; The job, its waiter and the mark start with cancels held off, so none
  ;; is left without the others.
  (define (run-job who path e record! start)
    (let ([result #f])
      (suspend
        (lambda (resume)
          (let ([w (cons who resume)])
            (without-cancels
              (lambda ()
                (call-as-owner %self
                  (lambda ()
                    (start
                      (lambda (v) (set! result v) (record! v))
                      (lambda (ended)
                        (when e
                          (entry-job-set! e #f)
                          (set! left-writing (remq e left-writing))
                          (wake-waiters! e))
                        (when (take-waiter! w)
                          (resume
                            (lambda ()
                              (cond
                                [(condition? ended) (raise ended)]
                                [ended (assertion-violation who "the job was stopped")])
                              (failed result who path)
                              result)))))))
                (set! waiting (cons w waiting))
                (when e (entry-job-set! e #t)))))))))

  (define (disk-job who worker path input e)
    (run-job who path e (lambda (v) (void)) (lambda (on-result on-end) (jobs:start worker path input on-result on-end))))

  (define (data-job who worker input e)
    (run-job who #f e (lambda (v) (void)) (lambda (on-result on-end) (jobs:start worker input on-result on-end))))

  ;; Unlike a save, an operation on files may run long, so a cancel of the
  ;; task waiting for it stops the job; the files already done stay done.
  ;; Each value is recorded as it arrives, as a save's is, since a cancel
  ;; can reach the task after the job has done its work but before the
  ;; task resumes.
  (define run-operation
    (case-lambda
      [(who worker path input) (run-operation who worker path input (lambda (v) (void)))]
      [(who worker path input record!)
       (let ([job #f] [result #f])
         (guard (c [#t (when job (jobs:stop! job)) (raise c)])
           (suspend
             (lambda (resume)
               (let ([w (cons who resume)])
                 (without-cancels
                   (lambda ()
                     (call-as-owner %self
                       (lambda ()
                         (set! job
                           (jobs:start worker path input
                             (lambda (v) (set! result v) (record! v))
                             (lambda (ended)
                               (when (take-waiter! w)
                                 (resume
                                   (lambda ()
                                     (cond
                                       [(condition? ended) (raise ended)]
                                       [ended (assertion-violation who "the job was stopped")])
                                     (failed result who path)
                                     result))))))))
                     (set! waiting (cons w waiting)))))))))]))

  ;; Moving the renamed buffers onto a path another buffer visits would
  ;; leave two buffers on one file, so the rename is refused first, as
  ;; write-file refuses that file.
  (define (check-not-visited-under who from to)
    (for-each
      (lambda (e)
        (let ([path (entry-path e)])
          (when (and (%within? path to) (not (%within? path from)))
            (%raise-visited-elsewhere who path (entry-buffer e)))))
      visited))

  (define (move-entries-under! from to)
    (for-each
      (lambda (e)
        (let ([path (renamed-path (entry-path e) from to)])
          (when path (move-entry! (entry-buffer e) path))))
      (reverse visited)))

  ;; A file read literally is written back byte for byte, as Emacs's
  ;; find-file-literally adds no final newline.
  (define (prepare-save! e)
    (let ([b (entry-buffer e)])
      (buffers:with-buffer b (before-save b))
      (when (and (entry-live? e) (not (literal-entry? e)) (buffers:with-buffer b (trim-trailing-whitespace?)))
        (trim-trailing-whitespace! b))
      (when (and (entry-live? e) (not (literal-entry? e)) (buffers:with-buffer b (require-final-newline)))
        (add-final-newline! b))))

  ;; EXPECTED is the fingerprint the file may have, or any. Returns the new
  ;; one, or what the user must allow first: no-folder, write-protected, or
  ;; changed and the fingerprint the file has.
  (define (save! who e expected allowed)
    (and (entry-live? e)
         (let* ([b (entry-buffer e)] [path (entry-path e)] [version (begin (buffers:with-buffer b (write-begins b)) (buffers:version b))])
           (run-job who path e (lambda (result) (record-save! e version result))
             (lambda (on-result on-end)
               ;; The second job starts as the first gives its bytes, not
               ;; when the saving task resumes, which a cancel can end. It
               ;; fails as a job only when what runs it on another computer
               ;; ended, and is made once more, since saving twice does no
               ;; harm.
               (let ([bytes #f])
                 (jobs:start %encoder (cons (buffers:document b) (entry-format e))
                   (lambda (v) (set! bytes v))
                   (lambda (ended)
                     (cond
                       [(bytevector? bytes)
                        (let save ([again? (not (string=? (paths:computer path) "/"))])
                          (jobs:start %saver path (list bytes expected allowed) on-result
                            (lambda (ended) (if (and again? (condition? ended)) (save #f) (on-end ended)))))]
                       [else (when bytes (on-result bytes)) (on-end ended)])))))))))

  (define (forget-killed! buffer)
    (let ([e (entry-of buffer)])
      (when e (forget-entry! e))))

  ;; Each computer's files are opened in a task of their own, so one that
  ;; does not answer holds back no other's. Its files are kept for the next
  ;; start.
  (define (open-pending! reopen)
    (define (forget! v) (set! pending (remq v pending)))
    (let loop ([left pending])
      (unless (null? left)
        (let*-values ([(computer-of) (lambda (v) (paths:computer (%saved-visit-path v)))]
                      [(computer) (computer-of (car left))]
                      [(these others) (partition (lambda (v) (string=? (computer-of v) computer)) left)])
          (spawn-task
            (lambda (restore)
              (for-each (lambda (v)
                          (guard (c [(%confirmation-needed? c) (ask:message (condition-message c)) (forget! v)]
                                    [(not (cancelled? c))
                                     (report c)
                                     (when (or (string=? computer "/") (%answered? c) (%folder? c)) (forget! v))])
                            (reopen v)
                            (forget! v)))
                        these)))
          (loop others))))))

(import %internals)

(define (%raw who path limit any?) (disk-job who %opener path (list limit any?) #f))

(define (%folder-condition who path)
  (condition (%make-folder path) (make-who-condition who) (make-format-condition)
             (make-message-condition "~a is a folder") (make-irritants-condition (list (abbreviated-path path)))))

;; A visit has read the file already, in the one job that also said what
;; to ask about it, and leaves the bytes to this procedure, which advice
;; may add unsaved edits to.
(define (read-document path)
  (check-path 'files:read-document path)
  (check-task 'files:read-document)
  (let* ([path (expanded-path path)] [raw (or (take-raw! path) (%raw 'files:read-document path #f #t))])
    (when (raw-folder? raw) (raise (%folder-condition 'files:read-document path)))
    (let ([read (data-job 'files:read-document %decoder (cons raw #f) #f)])
      (remember-read! read)
      (values (contents-document read) (contents-length read) (contents-hash read) (contents-format read)))))

(define (%visit-folder who path)
  (let ([b (exists (lambda (entry) (entry path)) (hooks:entries folder-visitors))])
    (unless b (raise (%folder-condition who path)))
    (unless (buffers:buffer? b)
      (assertion-violation 'files:visit "a folder visitor returned no buffer" b))
    b))

(define (%visited-by-content path start)
  (let ([b (exists (lambda (entry) (entry path start)) (hooks:entries content-visitors))])
    (unless (or (not b) (buffers:buffer? b))
      (assertion-violation 'files:visit "an entry of files:content-visitors returned what is neither a buffer nor #f" b))
    b))

(define (%tell-reverted b)
  (ask:message (format "Reverted ~a" (buffers:name b))))

(define (%completed b)
  (when (end-temporary! b)
    (buffers:with-buffer b (after-visit b)))
  b)

;; Emacs's find-file asks before it reads an unmodified buffer again;
;; the reread loses nothing of the user's, so it is made without asking.
;; The file is looked at under the entry lock, so a save still writing
;; it is recorded first, and its write is no other program's change.
(define (%revisited b)
  (let ([e (entry-of b)])
    (with-entry-lock 'files:visit e
      (lambda ()
        (when (entry-live? e)
          (let-values ([(reloaded left missing) (%revert-changed 'files:visit (list b))])
            (cond
              [(memq b reloaded) (%tell-reverted b)]
              [(memq b left) (ask:message (format "~a changed on disk; unsaved edits kept" (buffers:name b)))]
              [(and (memq b missing) (not (entry-missing e)))
               (ask:message (format "File ~a no longer exists" (abbreviated-path (entry-path e))))])))))
    (%completed b)))

;; As Emacs's file-size-human-readable-iec, which its question about a
;; large file uses.
(define (%size-text bytes)
  (let loop ([size (inexact bytes)] [units '("B" "KiB" "MiB" "GiB" "TiB" "PiB")])
    (if (and (>= size 1024.) (pair? (cdr units)))
        (loop (/ size 1024.) (cdr units))
        (let ([fraction (- size (floor size))])
          (if (and (< size 10.) (>= fraction .05) (< fraction .95))
              (format "~,1f ~a" size (car units))
              (format "~a ~a" (exact (round size)) (car units)))))))

(define (%described path kind size)
  (if size
      (format "File ~a is ~a (~a)" (path-last path) kind (%size-text size))
      (format "File ~a is ~a" (path-last path) kind)))

;; A binary file is not offered y: its bytes read as text are what
;; costs, a node for each byte that is not UTF-8.
(define (%ask-large who path size)
  (case (ask:multiple-choice (string-append (%described path "large" size) ", really open? ")
          (list (ask:option "y" "yes" 'yes) (ask:option "n" "no" 'no) (ask:option "l" "literally" 'literally)))
    [(yes) 'text]
    [(literally) 'literally]
    [else (%cancel who)]))

(define (%ask-binary who path size)
  (case (ask:multiple-choice (string-append (%described path "binary" size) ", really open? ")
          (list (ask:option "n" "no" 'no) (ask:option "l" "literally" 'literally)))
    [(literally) 'literally]
    [else (%cancel who)]))

(define (%refuse-unasked who path kind size)
  (raise (condition (%make-confirmation-needed path) (make-who-condition who)
                    (make-message-condition (string-append (%described path kind size) ", so it is not opened without asking")))))

(define (%tell-read path read)
  (cond
    [(contents-missing? read)
     (ask:message (cond
                    [(contents-folder-missing? read)
                     (format "(New file; folder ~a does not exist)" (abbreviated-path (path-parent path)))]
                    [(contents-write-protected? read) "File not found and directory write-protected"]
                    [else "(New file)"]))]
    [(contents-write-protected? read)
     (ask:message "Note: file is write protected")]))

;; HOW is ask, for a visit the user makes; text or literally, what the
;; user chose for a large or binary file, or a caller that asks nothing;
;; reopen or reopen-literally, for a restart, which reads a large file as
;; it was opened; or temporarily, which opens only what ask opens without
;; asking.
(define (%visit-as who path how)
  (let* ([raw (%raw who path (and (memq how '(ask temporarily)) (large-file-threshold)) (and (memq how '(text literally reopen-literally)) #t))]
         [true (paths:name->path (raw-true-name raw) path)])
    (define (refuse kind) (%refuse-unasked who true kind (raw-size raw)))
    (cond
      [(raw-folder? raw) (if (memq how '(ask text)) (%visit-folder who true) (raise (%folder-condition who true)))]
      [(buffer-at true)
       => (lambda (b)
            (cond
              [(eq? how 'temporarily) b]
              ;; Opened by another visit as this one read the file.
              [(string=? path true) (%completed b)]
              [else (%revisited b)]))]
      [(and (eq? how 'ask) (not (raw-missing? raw)) (string=? "/" (paths:computer true)) (%visited-by-content true (raw-start raw)))]
      [(and (eq? how 'reopen-literally) (raw-missing? raw))
       (ask:message (format "File ~a no longer exists, so it is not opened" (abbreviated-path true)))]
      [(raw-unread? raw)
       (if (eq? how 'ask)
           (%visit-as who path (if (raw-binary? raw) (%ask-binary who true (raw-size raw)) (%ask-large who true (raw-size raw))))
           (refuse (if (raw-binary? raw) "binary" "large")))]
      [(memq how '(literally reopen-literally)) (%show-literally who true raw)]
      [else
       (or (%show-text true raw how)
           (if (memq how '(ask text)) (%visit-as who path (%ask-binary who true (raw-size raw))) (refuse "binary")))])))

;; The bytes, once read, can prove not to be text past what the look at
;; the file's start could tell; then there is no buffer.
(define (%show-text path raw how)
  (remember-raw! path raw)
  (let-values ([(doc length hash format) (guard (c [(document:not-text-condition? c) (values #f #f #f #f)]) (read-document path))])
    (and doc
         (let ([read (take-read!)] [temporarily? (eq? how 'temporarily)])
           (cond
             [(buffer-at path) => (if temporarily? values %completed)]
             [else
              (let ([b (open-buffer! path doc length hash read)])
                (when temporarily? (mark-temporary! b))
                (when (and read (not temporarily?)) (%tell-read path read))
                (buffers:with-buffer b (if temporarily? (after-temporary-visit b) (after-visit b)))
                b)])))))

;; A literal buffer runs no files:after-visit entry, as Emacs's
;; find-file-literally runs no find-file-hook, so no mode or other
;; per-character work starts on bytes that are not text.
(define (%show-literally who path raw)
  (let ([read (data-job who %decoder (cons raw #t) #f)])
    (cond
      [(buffer-at path) => %completed]
      [else
       (let ([b (open-buffer! path (contents-document read) (contents-length read) (contents-hash read) read)])
         (%tell-read path read)
         b)])))

;; As Emacs's find-file-literally, which opens any file so, to see a
;; byte-order mark or the CRs of CR LF line ends.
(define (visit-literally path)
  (check-path 'files:visit-literally path)
  (let ([path (expanded-path path)])
    (cond
      [(buffer-at path) => %revisited]
      [else (%visit-as 'files:visit-literally path 'literally)])))

(define (visit path)
  (check-path 'files:visit path)
  (let ([path (expanded-path path)])
    (cond
      [(buffer-at path) => %revisited]
      [else
       (%visit-as 'files:visit path 'ask)])))

;; A restart opens each file as it was opened, without asking, since
;; neither text read as text nor bytes read literally cost much. As
;; Emacs's desktop does, a file gone since is skipped, where a literal
;; visit would make a new file of it.
(define (%reopen saved-visit)
  (let ([path (%saved-visit-path saved-visit)])
    (cond
      [(buffer-at path) => %revisited]
      [(string? saved-visit)
       (%visit-as 'files:visit path 'reopen)]
      [else (%visit-as 'files:visit path 'reopen-literally)])))

;; A temporary visit serves a preview or a search through many files,
;; where a question would interrupt, so it opens only what files:visit
;; opens without asking.
(define (visit-temporarily path)
  (check-path 'files:visit-temporarily path)
  (let ([path (expanded-path path)])
    (or (buffer-at path) (%visit-as 'files:visit-temporarily path 'temporarily))))

(define (temporary? buffer)
  (check-buffer 'files:temporary? buffer)
  (and (temporary-buffer? buffer) #t))

(define (text-format buffer)
  (entry-format (file-entry 'files:text-format buffer)))

(define (path buffer)
  (check-buffer 'files:path buffer)
  (let ([e (entry-of buffer)])
    (and e (entry-path e))))

;; A temporary buffer is no visit to anyone outside, so a report to its
;; file stays the file's until a visit completes it.
(define (buffer-visiting path)
  (check-path 'files:buffer-visiting path)
  (let ([b (buffer-at (let ([path (expanded-path path)]) (if (string=? (paths:computer path) "/") (true-path path) path)))])
    (and b (not (temporary-buffer? b)) b)))

(define (buffers)
  (check-main-thread 'files:buffers)
  (visited-buffers))

(define (%with-final-slash folder)
  (let ([n (string-length folder)])
    (if (and (fx> n 0) (char=? (string-ref folder (fx- n 1)) #\/))
        folder
        (string-append folder "/"))))

(define (%home-folder) (%with-final-slash (or (getenv "HOME") "/")))

(define (file-directory buffer)
  (check-buffer 'files:file-directory buffer)
  (let ([e (entry-of buffer)])
    (and e (%with-final-slash (path-parent (entry-path e))))))

;; Commands hand the folder to projects:find, which walks it upward as
;; text and takes only an absolute one, so a finder's answer follows the
;; override's rule, and a wrong one is refused here, at its source.
(define (%found-directory buffer)
  (exists
    (lambda (entry)
      (let ([folder (entry buffer)])
        (unless (or (not folder) (%absolute-folder? folder))
          (assertion-violation 'files:directory "a directory finder returned no absolute folder" folder))
        (and folder (%with-final-slash folder))))
    (hooks:entries directory-finders)))

(define directory
  (case-lambda
    [() (let ([b (buffers:current)]) (if b (directory b) (%home-folder)))]
    [(buffer)
     (check-buffer 'files:directory buffer)
     (let ([override (directory-override)])
       (if (and override (eq? (car override) buffer))
           (%with-final-slash (cdr override))
           (or (%found-directory buffer) (%home-folder))))]))

(define (%cancel who)
  (raise (condition (%make-canceled) (make-who-condition who) (make-message-condition "Canceled"))))

(jobs:define-disk-worker (%writable name input emit)
  (may-run-late)
  (import (files disk))
  (emit (writable? name)))

;; A key typed while the disk is asked is for the question that may follow.
(define (%before-question who worker path)
  (web:holding-input who (lambda () (run-operation who worker path #f))))

;; What PATH, or each of a list of paths on one computer, is now: file,
;; folder, other, #f when there is nothing, or unknown when that cannot be
;; told.
(define (kind paths)
  (check-task 'files:kind)
  (cond
    [(string? paths) (check-path 'files:kind paths) (car (disk-job 'files:kind %kinds-finder (list paths) #f #f))]
    [(null? paths) '()]
    [else (for-each (lambda (path) (check-path 'files:kind path)) paths) (disk-job 'files:kind %kinds-finder paths #f #f)]))

(define (%confirm-overwrite who path)
  (when (and (%before-question who %kind-finder path) (not (ask:y-or-n? (format "File ~a exists; overwrite? " (abbreviated-path path)))))
    (%cancel who)))

(define (%allow who path what)
  (unless (case what
            [(no-folder) (ask:y-or-n? (format "Folder ~a does not exist; create? " (abbreviated-path (path-parent path))))]
            [(write-protected) (ask:yes-or-no? (format "File ~a is write-protected; try to save anyway? " (abbreviated-path path)))])
    (%cancel who)))

(define (%confirm-save who path)
  (let ([folder (path-parent path)])
    (cond
      [(not (%before-question who %kind-finder folder))
       (%allow who path 'no-folder)
       (disk-job who %folder-maker folder #f #f)]
      [(and (%before-question who %kind-finder path) (not (%before-question who %writable path)))
       (%allow who path 'write-protected)])))

(define (%check-file-to-save who path kind buffer)
  (let ([other (buffer-at path)])
    (when (eq? kind 'folder)
      (errorf who "~a is a folder" (abbreviated-path path)))
    (when (and other (not (eq? other buffer)))
      (%raise-visited-elsewhere who path other))
    path))

(define (%path-to-save who path buffer)
  (define (in-folder path) (string-append (%with-final-slash path) (path-last (let ([e (entry-of buffer)]) (if e (entry-path e) (buffers:name buffer))))))
  (define (looked-up path)
    (let ([found (%before-question who %resolver path)]) (values (paths:name->path (car found) path) (cdr found))))
  (let ([path (expanded-path path)] [final-slash? (let ([n (string-length path)]) (and (fx> n 0) (char=? (string-ref path (fx- n 1)) #\/)))])
    (let*-values ([(true kind) (looked-up (if final-slash? (in-folder path) path))]
                  [(true kind) (if (and (eq? kind 'folder) (not final-slash?)) (looked-up (in-folder true)) (values true kind))])
      (%check-file-to-save who true kind buffer))))

(define (%ask-file-name who question buffer)
  (let ([path (ask:file-name question)])
    (check-path who path)
    (let* ([path (expanded-path path)] [found (%before-question who %resolver path)])
      (%check-file-to-save who (paths:name->path (car found) path) (cdr found) buffer))))

(define (%read-file-to-write)
  (let ([buffer (buffers:current)] [path (ask:new-file-name "Write file: ")])
    (check-path 'files:write-file path)
    (let ([path (%path-to-save 'files:write-file path buffer)])
      (unless (commands:prefix-argument)
        (%confirm-overwrite 'files:write-file path))
      (%confirm-save 'files:write-file path)
      path)))

;; One job checks the file and writes it, so what the user must allow is
;; asked only when it comes back unwritten. The questions are asked outside
;; the entry lock, so other saves of the buffer do not wait on the user.
(define (%save! who buffer e)
  (with-entry-lock who e
    (lambda () (when (and (entry-live? e) (buffers:modified? buffer)) (prepare-save! e))))
  (let try ([overwritten #f] [allowed '()])
    (let ([answer (with-entry-lock who e
                    (lambda ()
                      (and (entry-live? e) (buffers:modified? buffer)
                           (save! who e (or overwritten (list (entry-length e) (entry-hash e))) allowed))))])
      (cond
        [(not (entry-live? e)) (void)]
        [(symbol? answer) (%allow who (entry-path e) answer) (try overwritten (cons answer allowed))]
        [(and (pair? answer) (eq? (car answer) 'changed))
         (case (ask:multiple-choice (format "~a changed on disk since it was read; save anyway? " (abbreviated-path (entry-path e)))
                 (list (ask:option "y" "yes" 'yes) (ask:option "n" "no" 'no)
                       (ask:option "r" "reload and discard your edits" 'reload)))
           [(yes) (try (cdr answer) allowed)]
           [(reload) (revert-from-file buffer) (%tell-reverted buffer)]
           [else (%cancel who)])]))))

(commands:define-command (save-buffer [buffer (buffers:current)])
  "Saves BUFFER to its file when it is modified, asking for a file when it visits none and files:offer-save? is true there."
  (check-buffer 'files:save-buffer buffer)
  (check-task 'files:save-buffer)
  (let ([e (entry-of buffer)])
    (cond
      [(or (not (buffers:modified? buffer)) (and (not e) (not (buffers:with-buffer buffer (offer-save?)))))
       (when (eq? (commands:this-command) save-buffer)
         (ask:message "(No changes need to be saved)"))]
      [e (%save! 'files:save-buffer buffer e)]
      [else
       (let ([path (%ask-file-name 'files:save-buffer "File to save in: " buffer)])
         (%confirm-overwrite 'files:save-buffer path)
         (%confirm-save 'files:save-buffer path)
         (write-file path buffer))])))

(commands:define-command (write-file [path (%read-file-to-write)] [buffer (buffers:current)])
  "Makes BUFFER visit PATH, renaming it after the file, and saves it there. A PATH that names a folder means the file in it named as BUFFER's file, or as the last part of BUFFER's name when it visits none."
  (check-path 'files:write-file path)
  (check-buffer 'files:write-file buffer)
  (check-task 'files:write-file)
  (let ([e (move-entry! buffer (%path-to-save 'files:write-file path buffer))])
    (with-entry-lock 'files:write-file e
      (lambda ()
        (when (entry-live? e)
          (prepare-save! e)
          (when (eq? (save! 'files:write-file e 'any '(write-protected)) 'no-folder)
            (let ([folder (path-parent (entry-path e))])
              (raise (condition (make-i/o-file-does-not-exist-error folder) (make-who-condition 'files:write-file)
                                (make-message-condition "no such folder") (make-irritants-condition (list (abbreviated-path folder))))))))))))

(define (%every-buffer buffer) #t)

(commands:define-command (save-some-buffers [predicate %every-buffer])
  "Asks, for each modified file buffer PREDICATE accepts, whether to save it, and saves each answered y."
  (check-main-thread 'files:save-some-buffers)
  (unless (procedure? predicate)
    (assertion-violation 'files:save-some-buffers "not a procedure" predicate))
  (for-each
    (lambda (b)
      (when (and (entry-of b) (buffers:modified? b) (predicate b)
                 (ask:y-or-n? (format "Save file ~a? " (abbreviated-path (path b))))
                 (entry-of b))
        (save-buffer b)))
    (visited-buffers)))

(define (%by-computer answer paths)
  (let ([answers (make-hashtable string-hash string=?)])
    (let loop ([left paths])
      (unless (null? left)
        (let*-values ([(computer) (paths:computer (car left))]
                      [(these others) (partition (lambda (p) (string=? (paths:computer p) computer)) left)])
          (for-each (lambda (p a) (hashtable-set! answers p a)) these (answer these))
          (loop others))))
    (map (lambda (p) (hashtable-ref answers p #f)) paths)))

(define (%disk-fingerprints who buffers)
  (%by-computer (lambda (paths) (run-operation who %fingerprinter paths #f))
    (map (lambda (b) (entry-path (entry-of b))) buffers)))

;; The hunks go in last first, so each one's positions are still those of
;; the text they were found in; with no pause between them they are one
;; group to undo. The text is the file's, not the user's edit, so a
;; read-only buffer takes it too.
(define (%apply-hunks! buffer new hunks)
  (buffers:with-read-only-inhibited buffer
    (for-each (lambda (hunk)
                (apply (lambda (start end new-start new-end)
                         (buffers:replace! buffer start end (document:slice new new-start new-end)))
                       hunk))
              (reverse hunks))))

(define (%read-changes who e old)
  (let ([raw (disk-job who %opener (entry-path e) (list #f #t) e)])
    (data-job who %differ (list raw old (literal-entry? e)) e)))

;; Typing goes on while a job reads the file, so the new text goes in only
;; if the buffer still has the text it was read against.
(define (%reload-unmodified! buffer checked)
  (let ([e (entry-of buffer)])
    (with-entry-lock 'files:revert-changed-buffers e
      (lambda ()
        (cond
          [(not (entry-live? e)) 'unchanged]
          [(buffers:modified? buffer) (entry-left-alone-set! e checked) 'left]
          [else
           (let* ([version (buffers:version buffer)]
                  [read (guard (c [(or (i/o-error? c) (document:not-text-condition? c)) #f])
                          (%read-changes 'files:revert-changed-buffers e (buffers:document buffer)))]
                  [fingerprint (and read (list (contents-length (car read)) (contents-hash (car read))))])
             (cond
               [(or (not read) (not (entry-live? e))) 'unchanged]
               [(equal? fingerprint (list (entry-length e) (entry-hash e))) 'unchanged]
               [(and (= version (buffers:version buffer)) (not (buffers:modified? buffer)))
                (record-read! e (car read))
                (%apply-hunks! buffer (contents-document (car read)) (cdr read))
                (buffers:set-modified! buffer #f)
                (buffers:set-read-only! buffer (contents-write-protected? (car read)))
                (buffers:with-buffer buffer (after-revert buffer))
                'reloaded]
               [else (entry-left-alone-set! e fingerprint) 'left]))])))))

(define (revert-changed-buffers predicate)
  (check-main-thread 'files:revert-changed-buffers)
  (unless (procedure? predicate)
    (assertion-violation 'files:revert-changed-buffers "not a procedure" predicate))
  (check-task 'files:revert-changed-buffers)
  (let-values ([(reloaded left missing) (%revert-changed 'files:revert-changed-buffers (filter predicate (visited-buffers)))])
    (values reloaded left)))

(define (%revert-changed who candidates)
  (let loop ([buffers candidates]
             [fingerprints (if (null? candidates) '() (%disk-fingerprints who candidates))]
             [reloaded '()]
             [left '()]
             [missing '()])
    (if (null? buffers)
        (values (reverse reloaded) (reverse left) missing)
        (let* ([b (car buffers)] [fingerprint (car fingerprints)] [e (and (buffers:live? b) (entry-of b))])
          (define (next reloaded left) (loop (cdr buffers) (cdr fingerprints) reloaded left missing))
          (cond
            [(or (not e) (not fingerprint)) (next reloaded left)]
            [(eq? fingerprint 'missing) (loop (cdr buffers) (cdr fingerprints) reloaded left (cons b missing))]
            [(equal? fingerprint (list (entry-length e) (entry-hash e)))
             (entry-left-alone-set! e #f)
             (next reloaded left)]
            ;; A change left alone stays left alone, even once the buffer is
            ;; undone back to unmodified, since its edits were kept on
            ;; purpose; the file's next change is a change again.
            [(or (buffers:modified? b) (equal? fingerprint (entry-left-alone e)))
             (entry-left-alone-set! e fingerprint)
             (next reloaded (cons b left))]
            [else
             (case (%reload-unmodified! b fingerprint)
               [(reloaded) (next (cons b reloaded) left)]
               [(left) (next reloaded (cons b left))]
               [else (next reloaded left)])])))))

(commands:define-command (revert-from-file [buffer (buffers:current)])
  "Reads BUFFER's file again and replaces the lines that differ, as one edit."
  (check-buffer 'files:revert-from-file buffer)
  (let ([e (entry-of buffer)])
    (unless e
      (errorf 'files:revert-from-file "~a visits no file" (buffers:name buffer)))
    (check-task 'files:revert-from-file)
    (with-entry-lock 'files:revert-from-file e
      (lambda ()
        (let retry ([tries 0])
          (let* ([version (buffers:version buffer)]
                 [old (buffers:document buffer)]
                 [read (%read-changes 'files:revert-from-file e old)])
            (cond
              [(not (entry-live? e)) (void)]
              [(and (not (= version (buffers:version buffer))) (fx< tries 2)) (retry (fx+ tries 1))]
              [else
               (let ([new (contents-document (car read))])
                 (record-read! e (car read))
                 (if (= version (buffers:version buffer))
                     (%apply-hunks! buffer new (cdr read))
                     (buffers:with-read-only-inhibited buffer
                       (buffers:replace! buffer 1 (fx- (document:length (buffers:document buffer)) 1)
                         (document:slice new 1 (fx- (document:length new) 1)))))
                 (buffers:set-modified! buffer #f)
                 (buffers:set-read-only! buffer (contents-write-protected? (car read)))
                 (buffers:with-buffer buffer (after-revert buffer))
                 (when (eq? (commands:this-command) revert-from-file)
                   (ask:message "Reverted buffer")))])))))))

(commands:define-command (not-modified [buffer (buffers:current)])
  "Marks BUFFER unmodified, as a save does, without writing; run as a command with a prefix argument, marks it modified."
  (check-buffer 'files:not-modified buffer)
  (if (eq? (commands:this-command) not-modified)
      (let ([modified? (and (commands:prefix-argument) #t)])
        (buffers:set-modified! buffer modified?)
        (ask:message (if modified? "Modification-flag set" "Modification-flag cleared")))
      (buffers:set-modified! buffer #f)))

(define (%unsaved-kept? buffer)
  (exists (lambda (entry) (entry buffer)) (hooks:entries unsaved-kept)))

(define (%modified-buffers-question verb)
  (and (exists (lambda (b) (and (buffers:modified? b) (not (%unsaved-kept? b)))) (visited-buffers))
       (format "Modified buffers exist; ~a anyway? " verb)))

(define (confirmation-needed-condition? v)
  (%confirmation-needed? v))

(define (fingerprint buffer)
  (let ([e (file-entry 'files:fingerprint buffer)])
    (values (entry-length e) (entry-hash e))))

(define (canceled-condition? v)
  (%canceled? v))

(define (same-file-condition? v)
  (same-file? v))

(define (inside-itself-condition? v)
  (inside-itself? v))

(define (visited-elsewhere-condition? v)
  (%visited-elsewhere? v))

(saved:define-saved recent-files '() (lambda (v) (and (list? v) (for-all string? v)))
  (lambda (v) (map portable-path v)) (lambda (v) (map expanded-path v)))

(options:define-option recent-limit 20 (lambda (v) (or (not v) (and (fixnum? v) (fx>= v 0))))
  "How many paths files:recent-files keeps, the most recent; #f keeps every one.")

(hooks:define-hook recent-excluded
  "Called with a path before files:recent-files records it; an entry that returns true keeps it out.")

(define (%record-recent! buffer)
  (let ([p (path buffer)])
    (when (and p (not (exists (lambda (entry) (entry p)) (hooks:entries recent-excluded))))
      (let ([kept (cons p (remove p (recent-files)))] [n (recent-limit)])
        (saved:set! recent-files (if (and n (> (length kept) n)) (list-head kept n) kept))))))

(define (forget-recent! path)
  (check-path 'files:forget-recent! path)
  (when (member path (recent-files))
    (saved:set! recent-files (remove path (recent-files)))))

;; The list is filtered as it is when the job ends, since visits may have
;; changed it meanwhile. A file on another computer stays, since asking
;; about it could log in there.
(define (%forget-unreadable! paths)
  (let ([paths (filter (lambda (p) (string=? (paths:computer p) "/")) paths)])
    (unless (null? paths)
      (let ([gone (run-operation 'files:cleanup-recent %unreadable-finder paths #f)])
        (unless (null? gone)
          (saved:set! recent-files (remp (lambda (p) (member p gone)) (recent-files))))))))

(commands:define-command (cleanup-recent)
  "Removes the paths of files:recent-files whose files cannot be read; a file on another computer is not asked about."
  (check-main-thread 'files:cleanup-recent)
  (check-task 'files:cleanup-recent)
  (%forget-unreadable! (recent-files)))

;; Only the killed buffer's file is looked at, as Emacs's
;; recentf-track-closed-file does, so a kill reads nothing else.
(define (%forget-killed! buffer)
  (let ([p (path buffer)])
    (forget-killed! buffer)
    (when (and p (member p (recent-files)))
      (spawn-task (lambda (restore) (%forget-unreadable! (list p)))))))

;; A name that starts with a space marks an internal buffer, such as a
;; prompt's, which its plugin kills inside a command.
(define (%confirm-kill buffer)
  (let ([name (buffers:name buffer)])
    (or (not (commands:this-command))
        (not (buffers:modified? buffer))
        (%unsaved-kept? buffer)
        (and (not (entry-of buffer)) (not (buffers:with-buffer buffer (offer-save?))))
        (and (fx> (string-length name) 0) (char=? (string-ref name 0) #\space))
        (case (ask:multiple-choice (format "Buffer ~a has unsaved text; kill anyway? " name)
                (list (ask:option "y" "yes" 'yes) (ask:option "n" "no" 'no) (ask:option "s" "save and then kill" 'save)))
          [(yes) #t]
          [(save) (save-buffer buffer) #t]
          [else #f]))))

(define (%operation-path who path)
  (check-path who path)
  (check-task who)
  (let ([path (expanded-path path)])
    (paths:name->path (run-operation who %folders-resolver path #f) path)))

(define (%replace? who options)
  (unless (enum-set? options)
    (assertion-violation who "not file options" options))
  (enum-set-member? 'no-fail options))

(define (%rename-path! who from to replace?)
  (run-operation who %renamer (list from to) replace?
    (lambda (v)
      (when (eq? v 'moved)
        (move-entries-under! from to)
        (after-rename from to)))))

(define rename-file
  (case-lambda
    [(from to) (rename-file from to (file-options))]
    [(from to options)
     (let* ([from (%operation-path 'files:rename-file from)] [to (%operation-path 'files:rename-file to)]
            [replace? (%replace? 'files:rename-file options)])
       (check-not-visited-under 'files:rename-file from to)
       (%rename-path! 'files:rename-file from to replace?)
       (void))]))

;; A version control system's move replaces an existing target without
;; asking, so the target is checked before any entry is asked.
(define rename-file-through-version-control
  (case-lambda
    [(from to) (rename-file-through-version-control from to (file-options))]
    [(from to options)
     (let* ([who 'files:rename-file-through-version-control]
            [from (%operation-path who from)] [to (%operation-path who to)] [replace? (%replace? who options)])
       (check-not-visited-under who from to)
       ;; A version control system's move puts a folder inside an existing
       ;; one, where rename(2) replaces it when empty, so it goes first.
       (when (eq? (run-operation who %rename-checker (list from to) replace?) 'folder)
         (run-operation who %deleter to #f))
       (if (exists (lambda (entry) (entry from to)) (hooks:entries renamers))
           (begin
             (move-entries-under! from to)
             (after-rename from to))
           (%rename-path! who from to replace?))
       (void))]))

(define copy-file
  (case-lambda
    [(from to) (copy-file from to (file-options))]
    [(from to options)
     (let* ([from (%operation-path 'files:copy-file from)] [to (%operation-path 'files:copy-file to)]
            [replace? (%replace? 'files:copy-file options)])
       (run-operation 'files:copy-file %copier (list from to) replace?)
       (void))]))

(define make-symbolic-link
  (case-lambda
    [(target path) (make-symbolic-link target path (file-options))]
    [(target path options)
     (check-path 'files:make-symbolic-link target)
     (let ([path (%operation-path 'files:make-symbolic-link path)] [replace? (%replace? 'files:make-symbolic-link options)])
       (run-operation 'files:make-symbolic-link %linker path (list target replace?))
       (void))]))

(define (delete-file path)
  (run-operation 'files:delete-file %deleter (%operation-path 'files:delete-file path) #f)
  (void))

(define (move-to-trash path)
  (run-operation 'files:move-to-trash %trasher (%operation-path 'files:move-to-trash path) #f)
  (void))

(define (trash-or-delete path)
  (if (delete-by-moving-to-trash?) (move-to-trash path) (delete-file path)))

(define (make-folder path)
  (run-operation 'files:make-folder %folder-creator (%operation-path 'files:make-folder path) #f)
  (void))

;; Resolving a path drops its final slash, which would make a file of the
;; folder it names.
(define (make-file path)
  (check-path 'files:make-file path)
  (unless (string=? path (%without-final-slash path))
    (raise (condition (make-i/o-filename-error path) (make-who-condition 'files:make-file) (make-format-condition)
                      (make-message-condition "~a names a folder")
                      (make-irritants-condition (list (abbreviated-path path))))))
  (run-operation 'files:make-file %file-creator (%operation-path 'files:make-file path) #f)
  (void))

(define %permission-options
  (file-options perm-set-user-id perm-set-group-id perm-sticky perm-no-user-read perm-no-user-write perm-user-execute
                perm-no-group-read perm-no-group-write perm-group-execute perm-no-other-read perm-no-other-write
                perm-other-execute))

(define (%one-name? name)
  (and (not (member name '("" "." "..")))
       (not (exists (lambda (c) (memv c '(#\/ #\nul))) (string->list name)))))

(define write-new!
  (case-lambda
    [(folder name bytes) (write-new! folder name bytes (file-options))]
    [(folder name bytes options)
     (let ([who 'files:write-new!])
       (check-path who folder)
       (unless (string? name)
         (assertion-violation who "not a string" name))
       (unless (%one-name? name)
         (assertion-violation who "not a file name" name))
       (unless (bytevector? bytes)
         (assertion-violation who "not a bytevector" bytes))
       (unless (enum-set? options)
         (assertion-violation who "not file options" options))
       (unless (enum-set-subset? options %permission-options)
         (assertion-violation who "only permission options" options))
       (check-task who)
       (let ([folder (expanded-path folder)])
         (paths:name->path (run-operation who %new-file-writer folder (list name bytes (permission-mode options))) folder)))]))

(hooks:add! buffers:killed %forget-killed!)
(hooks:add! after-visit %record-recent!)
(hooks:add! after-save %record-recent!)
(hooks:add! buffers:kill-queries %confirm-kill)
;; Below processes' -10 and the default 0, so the buffers are asked about
;; first, as in Emacs.
(hooks:add! ending:questions %modified-buffers-question -20)
(options:set! buffers:revert-function revert-from-file)
(hooks:add! directory-finders file-directory -10)
(tables:set! commands:command-modes revert-from-file '())
(keys:bind! keys:global "C-x C-w" write-file)
(keys:bind! keys:global "C-x C-s" save-buffer)
(keys:bind! keys:global "C-x s" save-some-buffers)
(keys:bind! keys:global "M-~" not-modified)
(keys:bind! keys:global "C-x x g" buffers:revert-buffer)
(on-exit save-visits!)
(open-pending! %reopen)
(spawn-task (lambda (restore) (%forget-unreadable! (recent-files))))

(tables:set! commands:command-modes cleanup-recent #t)
