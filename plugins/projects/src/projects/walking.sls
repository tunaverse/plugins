(library (projects walking)
  (export find-roots find-marked-folders find-linked-worktrees present-folders repositories-under walk-files)
  (import (chezscheme) (projects text) (projects globs) (only (host) host-path-owner-and-mode host-open-regular-file))

  ;; Folders asked about together share the folders above them, and each
  ;; look at a disk may be slow, so a job looks at a path once.
  (define-record-type disk
    (sealed #t)
    (fields seen lines)
    (protocol
      (lambda (new)
        (lambda () (new (make-hashtable string-hash string=?) (make-hashtable string-hash string=?))))))

  (define (looked-up table path look)
    (let ([answer (hashtable-ref table path 'none)])
      (if (eq? answer 'none)
          (let ([answer (look path)])
            (hashtable-set! table path answer)
            answer)
          answer)))

  ;; Chez's own file procedures hold up every thread's collection while a
  ;; disk does not answer; these of (host) do not.
  (define (there? disk path)
    (looked-up (disk-seen disk) path (lambda (path) (and (host-path-owner-and-mode path) #t))))

  (define (call-with-text path proc)
    (guard (c [(i/o-error? c) #f])
      (let ([port (host-open-regular-file path)])
        (and port (call-with-port (transcoded-port port (native-transcoder)) proc)))))

  (define (first-line disk file)
    (looked-up (disk-lines disk) file
      (lambda (file)
        (let ([line (call-with-text file get-line)]) (and (string? line) line)))))

  ;; A name ending in / names only a folder, or a link to one.
  (define (folder? disk path) (there? disk (with-slash path)))

  (define (home)
    (let ([h (getenv "HOME")])
      (if (absolute? h) (with-slash h) "/")))

  ;; A repository of / or /home would otherwise hold every folder in the
  ;; home folder, and looking in /net/ or /afs/ can mount a network folder.
  (define (walk folder found?)
    (let ([stop (home)])
      (let loop ([dir folder])
        (cond
          [(member dir '("/net/" "/afs/")) #f]
          [(found? dir) dir]
          [(or (string=? dir "/") (string=? dir stop)) #f]
          [else (loop (folder-above dir))]))))

  (define (holds? disk dir name) (there? disk (string-append dir name)))

  (define version-control-markers '(".svn" ".bzr" ".git" ".hg"))

  (define (find-marked disk folder markers)
    (walk folder (lambda (dir) (exists (lambda (marker) (holds? disk dir marker)) markers))))

  (define (backend disk root)
    (exists (lambda (marker) (and (holds? disk root marker) marker)) version-control-markers))

  ;; The parts are joined and not worked out, since a link among them would
  ;; make .. name another folder.
  (define (folder-named-in line from)
    (with-slash (if (absolute? line) line (string-append from line))))

  ;; A repository's own .git is a folder, which has no first line.
  (define (git-folder disk root)
    (let ([line (first-line disk (string-append root ".git"))])
      (and line (starts-with? line "gitdir: " 0)
           (folder-named-in (substring line 8 (string-length line)) root))))

  ;; Git keeps this file only for a worktree that git worktree added. The
  ;; path does not tell one of a submodule from a submodule whose name
  ;; holds worktrees.
  (define (common-folder disk git)
    (let ([line (first-line disk (string-append git "commondir"))]) (and line (folder-named-in line git))))

  ;; A submodule of a worktree has its own folder in the worktree's.
  (define (in-modules? git)
    (let loop ([i 0])
      (and (fx<= (fx+ i 6) (string-length git))
           (or (and (starts-with? git "/.git/" i)
                    (or (starts-with? git "modules/" (fx+ i 6))
                        (and (starts-with? git "worktrees/" (fx+ i 6))
                             (index-of git "modules/" (fx+ i 16)))))
               (loop (fx+ i 1))))))

  (define (submodule? disk root)
    (let ([git (git-folder disk root)])
      (and git (in-modules? git) (not (common-folder disk git)))))

  (define (merged disk root merge?)
    (let loop ([root root])
      (cond
        [(not (and merge? (submodule? disk root))) root]
        [(string=? root "/") #f]
        [(find-marked disk (folder-above root) '(".git")) => loop]
        [else #f])))

  (define (find-root disk folder extra-markers merge?)
    (let* ([top (find-marked disk folder (append version-control-markers extra-markers))]
           [vc (and top (backend disk top))])
      (cond
        [(not top) #f]
        [(not vc)
         (let* ([vc-top (find-marked disk top version-control-markers)] [vc (and vc-top (backend disk vc-top))])
           (cons top (if (and (equal? vc ".git") (merged disk vc-top merge?)) 'git 'find)))]
        [(string=? vc ".git")
         (let ([top (merged disk top merge?)]) (and top (cons top 'git)))]
        [else (cons top 'find)])))

  (define (repository-top disk folder)
    (let loop ([dir folder])
      (cond
        [(holds? disk dir ".git") dir]
        [(string=? dir "/") folder]
        [else (loop (folder-above dir))])))

  (define (skip-blanks line i)
    (if (and (fx< i (string-length line)) (memv (string-ref line i) '(#\space #\tab))) (skip-blanks line (fx+ i 1)) i))

  (define (skip-spaces line i)
    (if (and (fx< i (string-length line)) (char=? (string-ref line i) #\space)) (skip-spaces line (fx+ i 1)) i))

  (define (setting line name)
    (let ([i (skip-blanks line 0)])
      (and (starts-with? line name i)
           (let ([i (skip-spaces line (fx+ i (string-length name)))])
             (and (fx< i (string-length line))
                  (char=? (string-ref line i) #\=)
                  (let ([i (skip-spaces line (fx+ i 1))])
                    (and (fx< i (string-length line)) (substring line i (string-length line)))))))))

  ;; .gitmodules names paths from the repository's top, which a root found
  ;; by an extra marker inside the repository is not.
  (define (gitmodule-paths disk folder)
    (let* ([top (repository-top disk folder)]
           [under (substring folder (string-length top) (string-length folder))]
           [paths (or (call-with-text (string-append top ".gitmodules")
                        (lambda (p)
                          (let loop ([acc '()])
                            (let ([line (get-line p)])
                              (cond
                                [(eof-object? line) (reverse acc)]
                                [(setting line "path") => (lambda (path) (loop (cons path acc)))]
                                [else (loop acc)])))))
                      '())])
      (fold-right
        (lambda (path acc)
          (if (and (starts-with? path under 0) (fx> (string-length path) (string-length under)))
              (cons (substring path (string-length under) (string-length path)) acc)
              acc))
        '() paths)))

  (define (without-dots folder)
    (let loop ([parts (folder-parts folder)] [dir "/"])
      (cond
        [(null? parts) dir]
        [(member (car parts) '("" ".")) (loop (cdr parts) dir)]
        [(string=? (car parts) "..") (loop (cdr parts) (folder-above dir))]
        [else (loop (cdr parts) (string-append dir (car parts) "/"))])))

  (define (folder-parts folder)
    (let loop ([i 0] [from 0] [parts '()])
      (cond
        [(fx= i (string-length folder)) (reverse parts)]
        [(char=? (string-ref folder i) #\/) (loop (fx+ i 1) (fx+ i 1) (cons (substring folder from i) parts))]
        [else (loop (fx+ i 1) from parts)])))

  ;; A submodule keeps its repository in that of its parent, and names
  ;; there the folder it is checked out in.
  (define (submodule-folder disk common)
    (let ([named (call-with-text (string-append common "config")
                   (lambda (p)
                     (let loop ()
                       (let ([line (get-line p)])
                         (and (string? line) (or (setting line "worktree") (loop)))))))])
      (and named
           (let ([folder (without-dots (folder-named-in named common))])
             (and (folder? disk folder) folder)))))

  (define (main-folder disk common)
    (let ([common (without-dots common)])
      (if (string=? (folder-name common) ".git") (folder-above common) (submodule-folder disk common))))

  (define (find-linked-worktree disk folder)
    (let* ([top (find-marked disk folder '(".git"))]
           [git (and top (git-folder disk top))]
           [common (and git (common-folder disk git))]
           [main (and common (main-folder disk common))])
      (and main (cons top main))))

  (define (find-roots folders extra-markers merge?)
    (let ([disk (make-disk)])
      (map (lambda (folder) (find-root disk folder extra-markers merge?)) folders)))

  (define (find-marked-folders folders markers)
    (let ([disk (make-disk)])
      (map (lambda (folder) (find-marked disk folder markers)) folders)))

  (define (find-linked-worktrees folders)
    (let ([disk (make-disk)])
      (map (lambda (folder) (find-linked-worktree disk folder)) folders)))

  (define (present-folders folders)
    (let ([disk (make-disk)])
      (map (lambda (folder) (folder? disk folder)) folders)))

  (define (repositories-under folder nested?)
    (let ([disk (make-disk)])
      (let loop ([folder folder] [prefix ""])
        (let ([submodules (gitmodule-paths disk folder)])
          (cons (cons prefix submodules)
                (apply append
                  (map (lambda (path)
                         (let ([sub (string-append folder path "/")])
                           (if (and nested? (folder? disk sub)) (loop sub (string-append prefix path "/")) '())))
                       submodules)))))))

  ;; What projects:list-with-find's find gives, for where find cannot
  ;; start: a link is followed to a file but never into a folder.
  (define (walk-files folder patterns emit)
    (let ([globs (map glob-tokens patterns)] [found '()] [count 0])
      (define (left-out? path) (exists (lambda (glob) (glob-matches? glob path)) globs))
      (define (flush!)
        (unless (null? found)
          (emit (list->vector (reverse found)))
          (set! found '())
          (set! count 0)))
      (define (failed c)
        (emit (call-with-string-output-port (lambda (port) (display-condition c port)))))
      (define (visit under)
        (for-each
          (lambda (name)
            (let* ([path (string-append under name)] [full (string-append folder path)])
              (unless (left-out? (string-append "./" path))
                (cond
                  [(and (not (file-symbolic-link? full)) (file-directory? full))
                   (visit (string-append path "/"))]
                  [(file-regular? full)
                   (set! found (cons path found))
                   (set! count (fx+ count 1))
                   (when (fx= count 512) (flush!))]))))
          (guard (c [(i/o-error? c) (failed c) '()])
            (directory-list (string-append folder under)))))
      (unless (left-out? ".") (visit ""))
      (flush!))))
