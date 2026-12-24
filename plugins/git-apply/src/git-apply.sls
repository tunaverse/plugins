#!tuna
(plugin git-apply)
(import (editing) (git-mode) (git) (diff) (diff-sections) (conflicts) (ui) (buffers) (document) (views) (layout) (modes) (keys) (commands) (files)
        (ask) (transient) (web) (haml) (options) (tables) (hooks) (only (host) host-open-regular-file))

(options:define-option unstage-committed? #t boolean?
  "Whether u on a committed change reverses it in the index and leaves the working tree; #f raises Cannot unstage committed changes.")

(options:define-option reverse-atomically? #f boolean?
  "Whether v reverses nothing when part of the selection cannot be reversed; #f reverses what it can and leaves .rej files for the rest.")

(define (%git-view who)
  (let ([v (views:current)])
    (unless (and v (views:buffer v) (modes:derived? (modes:major-mode (views:buffer v)) git-mode:mode))
      (error who "Not in a Git buffer"))
    v))

(define (%repository-of view) (buffers:with-buffer (views:buffer view) (git-mode:repository)))

(define (%side view section) (and section (git-mode:section-side section view)))

(define (%path-bytes b file-section)
  (let ([path (document:node-attribute file-section 'path #f)])
    (or path (diff:file-path-bytes (diff-sections:file file-section b)))))

(define (%change-list? section) (memq (ui:section-type section) '(untracked unstaged staged)))

(define-record-type %selection
  (sealed #t)
  (fields side kind sections hunk first last))

(define (%of-section view section)
  (cond
    [(not section) (make-%selection #f 'none '() #f #f #f)]
    [(%change-list? section)
     (make-%selection (%side view section) 'list
                      (filter (lambda (s) (eq? (ui:section-type s) 'file)) (ui:section-children section)) #f #f #f)]
    [else
     (case (ui:section-type section)
       [(file) (make-%selection (%side view section) 'files (list section) #f #f #f)]
       [(hunk) (make-%selection (%side view section) 'hunks (list section) #f #f #f)]
       [else (make-%selection (%side view section) 'none '() #f #f #f)])]))

(define (%selection-of view section)
  (cond
    [section (%of-section view section)]
    [(ui:section-selection view)
     => (lambda (ss)
          (make-%selection (%side view (car ss)) (if (eq? (ui:section-type (car ss)) 'hunk) 'hunks 'files) ss #f #f #f))]
    [else
     (let-values ([(hunk first last) (diff-sections:selected-lines view)])
       (if hunk
           (make-%selection (%side view hunk) 'lines (list hunk) hunk first last)
           (%of-section view (ui:section-at view))))]))

(define (%buffer-arguments b) (buffers:with-buffer b (git:diff-arguments)))

(define (%context-zero? repository b)
  (or (member "-U0" (%buffer-arguments b)) (equal? (git:config repository "diff.context") "0")))

(define (%ignoring-whitespace? b)
  (exists (lambda (a) (member a '("-w" "-b" "--ignore-space-at-eol" "--ignore-blank-lines" "--ignore-all-space" "--ignore-space-change")))
          (%buffer-arguments b)))

(define (%check-context repository b who)
  (when (%context-zero? repository b)
    (error who "Not enough context to apply patch.  Increase the context")))

;; A textconv'd diff holds the filter's text, not the file's, so a patch
;; of it would not apply.
(define (%check-patchable b who)
  (when (exists (lambda (a) (member a '("--textconv" "-T"))) (%buffer-arguments b))
    (error who "This diff was made with textconv and cannot be applied")))

(define (%hunks-of sections) (map diff-sections:hunk sections))

(define (%lines-patch-file b selection)
  (diff-sections:file (%selection-hunk selection) b))

(define-record-type %place
  (sealed #t)
  (fields container path file-index hunk-index))

(define (%index-of x xs)
  (let loop ([xs xs] [i 0])
    (cond [(null? xs) #f] [(fx= (document:node-start (car xs)) (document:node-start x)) i] [else (loop (cdr xs) (fx+ i 1))])))

(define (%files-in b container)
  (filter (lambda (s) (eq? (ui:section-type s) 'file))
          (if container (ui:section-children container) (ui:top-sections b))))

(define (%place-of b selection)
  (let* ([first (and (pair? (%selection-sections selection)) (car (%selection-sections selection)))]
         [file (and first (diff-sections:file-section-of first b))]
         [container (and file (ui:section-parent file b))])
    (and file (memq (%selection-kind selection) '(files hunks lines))
         (make-%place (and container (ui:section-identity container b)) (ui:section-value file)
                      (%index-of file (%files-in b container))
                      (and (eq? (ui:section-type first) 'hunk) (%index-of first (ui:section-children file)))))))

(define (%go-to-place! view place)
  (let* ([b (views:buffer view)] [identity (%place-container place)]
         [container (and identity (ui:find-section b identity))])
    (unless (and identity (not container))
      (let* ([files (%files-in b container)]
             [same (find (lambda (f) (equal? (ui:section-value f) (%place-path place))) files)]
             [target
              (or (and (%place-hunk-index place) same
                       (let ([hunks (ui:section-children same)])
                         (and (> (length hunks) (%place-hunk-index place)) (list-ref hunks (%place-hunk-index place)))))
                  (let ([i (if (and same (%place-hunk-index place)) (+ (%index-of same files) 1) (%place-file-index place))])
                    (and i (> (length files) i) (list-ref files i)))
                  container)])
        (if target
            (views:set-point! view (ui:section-heading-start target))
            (views:set-point! view 0))))))

(define (%changed! view place)
  (when place (editing:clear-marks! view))
  (git-mode:wait-until-current (views:buffer view))
  (when (and place (buffers:live? (views:buffer view)))
    (%go-to-place! view place)))

(define (%stage-files! repository b sections)
  (let-values ([(patched added)
                (partition (lambda (s)
                             (and (%ignoring-whitespace? b) (not (document:node-attribute s 'path #f))
                                  (let ([f (diff-sections:file s b)])
                                    (not (or (diff:file-binary? f) (eq? (diff:file-status f) 'unmerged))))))
                           sections)])
    (for-each (lambda (s) (git:apply repository (diff:file-patch (diff-sections:file s b)) '("--cached" "--ignore-space-change")))
              patched)
    (unless (null? added)
      (git:stage repository (map (lambda (s) (%path-bytes b s)) added)))))

;; A commit takes everything staged, so the question is asked whatever
;; files the buffer is limited to.
(define (%stage-all! repository files all?)
  (when (pair? (git:diff repository '("--cached")))
    (git-mode:confirm (git-mode:confirmation stage-all-changes) "Stage all changes? "))
  (let ([paths (and (pair? files) files)])
    (if all? (git:stage-all repository paths) (git:stage-tracked repository paths))))

(define (%split-names answer)
  (let loop ([start 0] [i 0])
    (cond
      [(fx= i (string-length answer)) (if (fx< start i) (list (substring answer start i)) '())]
      [(char=? (string-ref answer i) #\,)
       (if (fx< start i) (cons (substring answer start i) (loop (fx+ i 1) (fx+ i 1))) (loop (fx+ i 1) (fx+ i 1)))]
      [else (loop start (fx+ i 1))])))

(define (%file-at view)
  (let* ([s (ui:section-at view)] [f (and s (diff-sections:file-section-of s (views:buffer view)))])
    (and f (ui:section-value f))))

(define (%apply-to-index! repository b selection reverse?)
  (let ([arguments (if reverse? '("--reverse" "--cached") '("--cached"))])
    (case (%selection-kind selection)
      [(hunks)
       (%check-context repository b 'git-apply:stage)
       (let ([file (diff-sections:file (car (%selection-sections selection)) b)] [hunks (%hunks-of (%selection-sections selection))])
         (git:apply repository (if reverse? (diff:reverse-hunks-patch file hunks) (diff:hunks-patch file hunks)) arguments))]
      [(lines)
       (%check-context repository b 'git-apply:stage)
       (let ([file (%lines-patch-file b selection)] [hunk (diff-sections:hunk (%selection-hunk selection))])
         (git:apply repository
                    (if reverse?
                        (diff:reverse-lines-patch file hunk (%selection-first selection) (%selection-last selection))
                        (diff:lines-patch file hunk (%selection-first selection) (%selection-last selection)))
                    arguments))])))

(define (%stage! view section intent?)
  (let* ([b (views:buffer view)] [repository (%repository-of view)])
    (git-mode:wait-until-current b)
    (let* ([selection (%selection-of view section)] [side (%selection-side selection)] [kind (%selection-kind selection)]
           [place (and (not section) (%place-of b selection))])
      (git-mode:call-with-failures-reported repository
        (lambda ()
          (cond
            [(or (eq? kind 'none) (not side)) (error 'git-apply:stage "Cannot apply this, it's not a change")]
            [(eq? side 'staged) (error 'git-apply:stage "Already staged")]
            [(eq? side 'committed) (error 'git-apply:stage "Cannot stage committed changes")]
            [(eq? side 'untracked)
             (let ([paths (map (lambda (s) (%path-bytes b s)) (%selection-sections selection))])
               (unless (null? paths)
                 (if intent? (git:stage-intent-to-add repository paths) (git:stage repository paths))))]
            [else
             (%check-patchable b 'git-apply:stage)
             (case kind
               [(list) (%stage-all! repository (%files-of view) #f)]
               [(files) (%stage-files! repository b (%selection-sections selection))]
               [else (%apply-to-index! repository b selection #f)])])
          (%changed! view place))))))

(commands:define-command (stage [intent (commands:prefix-argument)])
  "Stages the files, hunks or lines selected; with C-u, stages untracked files with --intent-to-add."
  (%stage! (%git-view 'git-apply:stage) #f (and intent #t)))

(commands:define-command (stage-files [names (%split-names (ask:line-with-candidates "Stage file,s: " (%stage-candidates) (%file-at (views:current))))])
  "Reads files, Stage file,s:, and stages them: s where no change is at point."
  (unless (and (list? names) (for-all string? names))
    (assertion-violation 'git-apply:stage-files "not a list of strings" names))
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda () (unless (null? names) (git:stage repository names))))))

(define (%stage-candidates)
  (let ([repository (git-mode:current-repository)])
    (append (map diff:file-path (git:diff repository '()))
            (map utf8->string (git:untracked repository #f)))))

(define (%unstage-candidates)
  (map diff:file-path (git:diff (git-mode:current-repository) '("--cached"))))

(commands:define-command (unstage-files [names (%split-names (ask:line-with-candidates "Unstage file,s: " (%unstage-candidates) (%file-at (views:current))))])
  "Reads staged files, Unstage file,s:, and unstages them: u where no change is at point."
  (unless (and (list? names) (for-all string? names))
    (assertion-violation 'git-apply:unstage-files "not a list of strings" names))
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda () (unless (null? names) (git:unstage repository names))))))

(define (%intent-to-add? repository file)
  (and (eq? (diff:file-status file) 'added)
       (exists (lambda (e) (and (equal? (git:entry-path-bytes e) (diff:file-path-bytes file)) (eq? (git:entry-worktree e) 'added)))
               (git:status-entries (git:status repository)))))

(define (%unstage-all! repository files)
  (when (null? (git:diff repository (if (pair? files) (append '("--cached" "--") files) '("--cached"))))
    (error 'git-apply:unstage-all "Nothing to unstage"))
  (when (or (pair? (git:diff repository '())) (pair? (git:untracked repository #f)))
    (git-mode:confirm (git-mode:confirmation unstage-all-changes) "Unstage all changes? "))
  (git:unstage repository (and (pair? files) files)))

(define (%files-of view) (buffers:with-buffer (views:buffer view) (git-mode:files)))

(define (%unstage! view section)
  (let* ([b (views:buffer view)] [repository (%repository-of view)])
    (git-mode:wait-until-current b)
    (let* ([selection (%selection-of view section)] [side (%selection-side selection)] [kind (%selection-kind selection)]
           [place (and (not section) (%place-of b selection))])
      (git-mode:call-with-failures-reported repository
        (lambda ()
          (cond
            [(or (eq? kind 'none) (not side)) (error 'git-apply:unstage "Cannot apply this, it's not a change")]
            [(eq? side 'untracked) (error 'git-apply:unstage "Cannot unstage untracked changes")]
            [(and (eq? side 'unstaged) (eq? kind 'files)
                  (for-all (lambda (s) (let ([f (diff-sections:file s b)]) (and f (%intent-to-add? repository f))))
                           (%selection-sections selection)))
             (git:unstage repository (map (lambda (s) (%path-bytes b s)) (%selection-sections selection)))]
            [(eq? side 'unstaged) (error 'git-apply:unstage "Already unstaged")]
            [(eq? side 'committed)
             (unless (unstage-committed?)
               (error 'git-apply:unstage "Cannot unstage committed changes"))
             (%check-patchable b 'git-apply:unstage)
             (if (memq kind '(list files))
                 (git:apply repository (%joined-patch (map (lambda (s) (diff-sections:file s b)) (%selection-sections selection)))
                            '("--reverse" "--cached"))
                 (%apply-to-index! repository b selection #t))]
            [else
             (%check-patchable b 'git-apply:unstage)
             (case kind
               [(list) (%unstage-all! repository (%files-of view))]
               [(files) (git:unstage repository (map (lambda (s) (%path-bytes b s)) (%selection-sections selection)))]
               [else (%apply-to-index! repository b selection #t)])])
          (%changed! view place))))))

(commands:define-command (unstage)
  "Unstages the files, hunks or lines selected; on a committed change, reverses it in the index."
  (%unstage! (%git-view 'git-apply:unstage) #f))

(commands:define-command (stage-all [all (commands:prefix-argument)])
  "Stages every change to tracked files, and with C-u untracked files too, asking first when something is staged."
  (let* ([v (%git-view 'git-apply:stage-all)] [repository (%repository-of v)])
    (git-mode:wait-until-current (views:buffer v))
    (git-mode:call-with-failures-reported repository
      (lambda () (%stage-all! repository (%files-of v) (and all #t)) (%changed! v #f)))))

(commands:define-command (unstage-all)
  "Unstages everything, asking first when there are also unstaged or untracked changes."
  (let* ([v (%git-view 'git-apply:unstage-all)] [repository (%repository-of v)])
    (git-mode:wait-until-current (views:buffer v))
    (git-mode:call-with-failures-reported repository
      (lambda () (%unstage-all! repository (%files-of v)) (%changed! v #f)))))

(define (%quoted path) (string-append "\"" path "\""))

(define (%refuse-tilde! path)
  (when (and (fx> (string-length path) 0) (char=? (string-ref path 0) #\~))
    (error 'git-apply:discard (string-append "Refusing to delete " (%quoted path) ", too dangerous"))))

;; Both of git status's columns decide, as in Magit's table: a staged
;; change judged by the diff alone would be restored from HEAD, losing
;; the file's unstaged changes. #f is a change %refuse-changes! names.
(define (%kind-of-file side entry)
  (if (eq? side 'untracked)
      'delete
      (let ([x (git:entry-index entry)] [y (git:entry-worktree entry)])
        (cond
          [(or (eq? x 'unmerged) (eq? y 'unmerged) (and (eq? x y) (memq x '(added deleted)))) 'resolve]
          [(eq? side 'unstaged) (case y [(modified) 'discard] [(deleted) 'resurrect] [else #f])]
          [else
           (case x
             [(modified) (and (memq y '(unmodified modified deleted)) 'discard)]
             [(added copied) (case y [(modified) 'discard-new] [(unmodified deleted) 'delete] [else #f])]
             [(deleted) (and (memq y '(unmodified modified)) 'resurrect)]
             [(renamed) (and (memq y '(unmodified modified deleted)) 'rename)]
             [else #f])]))))

(define-record-type %file-change
  (sealed #t)
  (fields path-bytes kind entry))

(define (%change-path change) (utf8->string (%file-change-path-bytes change)))

(define (%change-original change)
  (let ([entry (%file-change-entry change)]) (and entry (git:entry-original-path-bytes entry))))

(define (%path-table) (make-hashtable equal-hash equal?))

(define (%first-and-more paths)
  (string-append (%quoted (car paths)) (if (null? (cdr paths)) "" (format " and ~a more" (length (cdr paths))))))

(define (%unchanged-sentence side paths)
  (let ([one? (null? (cdr paths))])
    (string-append (%first-and-more paths)
      (if (eq? side 'untracked)
          (if one? " is not an untracked file" " are not untracked files")
          (format " ~a no ~a change" (if one? "has" "have") side)))))

(define (%renamed-sentence paths new-path-of)
  (let ([more (length (cdr paths))])
    (string-append (%quoted (utf8->string (car paths))) " was renamed to " (%quoted (utf8->string (new-path-of (car paths))))
      (if (= more 0) "" (format ", and ~a more ~a renamed too" more (if (= more 1) "was" "were"))))))

(define (%refresh-and-refuse! repository sentence)
  (git-mode:refresh-repository repository)
  (error 'git-apply:discard-files sentence))

;; Git gives a folder with nothing tracked in it whole, or each of its
;; files, as the user's settings say, so a file not listed one way is
;; looked for the other way.
(define (%untracked-paths repository paths)
  (let ([listed (%path-table)])
    (define (list! listing)
      (for-each (lambda (path) (hashtable-set! listed path #f)) (git:untracked repository listing)))
    (list! (git:untracked-listing normal))
    (unless (for-all (lambda (path) (hashtable-contains? listed path)) paths)
      (list! (git:untracked-listing all)))
    listed))

(define (%changed-paths repository side)
  (let ([changed (%path-table)] [renamed (%path-table)] [change-of (if (eq? side 'staged) git:entry-index git:entry-worktree)])
    (for-each
      (lambda (entry)
        (unless (eq? (change-of entry) 'unmodified)
          (hashtable-set! changed (git:entry-path-bytes entry) entry))
        (when (eq? (change-of entry) 'renamed)
          (hashtable-set! renamed (git:entry-original-path-bytes entry) (git:entry-path-bytes entry))))
      (git:status-entries (git:status repository)))
    (values changed renamed)))

;; Git's status lists a rename under its new path alone, though a diff
;; made without rename detection shows the old path as a deletion.
(define (%file-changes repository side paths)
  (let*-values ([(changed renamed) (if (eq? side 'untracked)
                                       (values (%untracked-paths repository paths) (%path-table))
                                       (%changed-paths repository side))]
                [(old-paths unchanged) (partition (lambda (path) (hashtable-contains? renamed path))
                                                  (remp (lambda (path) (hashtable-contains? changed path)) paths))])
    (unless (null? unchanged)
      (%refresh-and-refuse! repository (%unchanged-sentence side (map utf8->string unchanged))))
    (unless (null? old-paths)
      (%refresh-and-refuse! repository (%renamed-sentence old-paths (lambda (path) (hashtable-ref renamed path #f)))))
    (map (lambda (path)
           (let ([entry (hashtable-ref changed path #f)])
             (make-%file-change path (%kind-of-file side entry) entry)))
         paths)))

;; A question can stay open while a file changes, so each answer is
;; followed by a fresh read, and an answer about another change than the
;; one on disk is not acted on.
(define (%current-changes repository side changes)
  (let* ([current (%file-changes repository side (map %file-change-path-bytes changes))]
         [other (filter values
                        (map (lambda (asked now)
                               (and (not (and (eq? (%file-change-kind asked) (%file-change-kind now))
                                              (equal? (%change-original asked) (%change-original now))))
                                    (%change-path asked)))
                             changes current))])
    (unless (null? other)
      (%refresh-and-refuse! repository (string-append (%first-and-more other) " changed while the question was open")))
    current))

(define (%stage-options)
  (list (ask:option "o" "our stage" (git:conflict-stage ours)) (ask:option "t" "their stage" (git:conflict-stage theirs))
        (ask:option "c" "conflict" (git:conflict-stage merge))))

(define (%read-stage file) (ask:multiple-choice (string-append "For " file " checkout: ") (%stage-options)))

;; As Magit's magit-discard-files--resolve: one question for several
;; files, or one each.
(define (%resolve-files! repository side changes current confirm!)
  (let* ([files (map %change-path changes)]
         [stage (and (pair? (cdr files))
                     (ask:multiple-choice
                       (format "For these ~a files\n~acheckout:\n" (length files)
                               (fold-right (lambda (f acc) (string-append "  " f "\n" acc)) "" files))
                       (append (%stage-options) (list (ask:option "i" "decide individually" #f)))))])
    (if stage
        (begin
          (current changes)
          (for-each (lambda (f) (git:checkout-stage repository f stage)) files))
        (let loop ([changes changes])
          (unless (null? changes)
            (let* ([file (%change-path (car changes))] [stage (%read-stage file)])
              (current changes)
              (git:checkout-stage repository file stage)
              (loop (cdr changes))))))))

(define (%resurrect-files! repository side changes current confirm!)
  (confirm! (git-mode:confirmation resurrect)
    (if (= (length changes) 1)
        (string-append "Resurrect " (%quoted (%change-path (car changes))) "? ")
        (format "Resurrect ~a files? " (length changes))))
  (let ([paths (map %file-change-path-bytes (current changes))])
    (if (eq? side 'staged)
        (git:unstage repository paths)
        (git:restore-from-index repository paths))))

(define (%delete-question files)
  (let ([verb (if (files:delete-by-moving-to-trash?) "Trash" "Delete")])
    (if (null? (cdr files))
        (string-append verb " " (%quoted (car files)) "? ")
        (string-append (fold-right (lambda (file listed) (string-append file "\n" listed)) "" files)
                       verb " " (number->string (length files)) " files? "))))

(define (%raise-undeleted count failures)
  (let ([verb (if (files:delete-by-moving-to-trash?) "trash" "delete")])
    (raise
      (condition (make-i/o-error) (make-who-condition 'git-apply:discard-files)
                 (make-message-condition
                   (format "~a of ~a failed: ~{~a~^; ~}" (length failures) (if (= count 1) "1 file" (format "~a files" count))
                           (map (lambda (failure) (format "Cannot ~a ~a: ~a" verb (%quoted (car failure)) (condition-message (cdr failure))))
                                failures)))))))

(define (%delete-files! repository side changes current confirm!)
  (let ([files (map %change-path changes)] [root (git:repository-root repository)])
    (confirm! (if (files:delete-by-moving-to-trash?) (git-mode:confirmation trash) (git-mode:confirmation delete))
      (%delete-question files))
    (current changes)
    (when (eq? side 'staged)
      (git:run repository (append '("rm" "--cached" "--force" "-q" "--") files)))
    (let ([failures (fold-left
                      (lambda (failures file)
                        (guard (c [(i/o-error? c) (append failures (list (cons file c)))])
                          (let ([path (string-append root file)])
                            (when (or (file-exists? path #f) (file-directory? path)) (files:trash-or-delete path))
                            failures)))
                      '() files)])
      ;; Deleting an untracked file runs no git command, so nothing else
      ;; refreshes the repository's buffers.
      (unless (eq? side 'staged)
        (git-mode:refresh-repository repository))
      (unless (null? failures)
        (%raise-undeleted (length files) failures)))))

(define (%undo-renames! repository side changes current confirm!)
  (let ([root (git:repository-root repository)])
    (confirm! (git-mode:confirmation rename)
      (if (= (length changes) 1)
          (string-append "Undo rename " (git:entry-original-path (%file-change-entry (car changes))) " -> " (%change-path (car changes)) "? ")
          (format "Undo ~a renames? " (length changes))))
    (for-each
      (lambda (change)
        (let ([old (git:entry-original-path (%file-change-entry change))] [new (%change-path change)])
          (if (file-exists? (string-append root new) #f)
              (let ([folder (path-parent (string-append root old))])
                (unless (file-directory? folder) (files:make-folder folder))
                (git:run repository (list "mv" "--" new old)))
              (git:unstage repository (list (%file-change-path-bytes change) (%change-original change))))))
      (current changes))))

(define (%discard-changes! repository side changes current confirm! staged-files)
  (confirm! (git-mode:confirmation discard)
    (if (= (length changes) 1)
        (format "Discard ~a changes in ~a? " side (%quoted (%change-path (car changes))))
        (format "Discard ~a changes in ~a files? " side (length changes))))
  (let ([changes (current changes)])
    (if (eq? side 'unstaged)
        (git:restore-from-index repository (map %file-change-path-bytes changes))
        (%discard-staged-files! repository changes staged-files))))

;; As Magit's magit-call-smerge: the keep acts in the file at the place
;; the diff line maps to, or at the first conflict after it; the file is
;; saved, and a buffer opened only for this is killed.
(define (%keep-in-file! who view keep)
  (let-values ([(path line column) (git-mode:worktree-place view)])
    (let* ([kept (files:buffer-visiting path)] [b (files:visit path)] [doc (buffers:document b)]
           [p (document:column-position doc (fxmax 1 (fxmin line (document:line doc (fx- (document:length doc) 1)))) column
                                        (buffers:with-buffer b (views:tab-width)))]
           [at (conflicts:conflict-at b p)]
           [c (or at (find (lambda (c) (fx>= (conflicts:conflict-start c) p)) (conflicts:conflicts b)))])
      (unless c (error who "Point not in conflict region"))
      (conflicts:mark! b)
      (keep b c (and at p))
      (files:save-buffer b)
      (unless kept (buffers:kill! b)))))

(define (%upper c) (car (conflicts:conflict-sides c)))

(define (%lower c) (car (last-pair (conflicts:conflict-sides c))))

(define (%keeping pick)
  (lambda (b c p) (conflicts:keep! b c (pick c))))

;; As smerge-keep-current, which Magit runs at the place itself: outside
;; a conflict it keeps nothing, where the other keeps take the next one.
(define (%keep-current who)
  (lambda (b c p)
    (unless p (error who "Point not in conflict region"))
    (conflicts:keep! b c (or (conflicts:side-at c p) (error who "Not inside a version")))))

(define (%keep-command! who keep)
  (let* ([v (%git-view who)] [repository (%repository-of v)])
    (git-mode:call-with-failures-reported repository
      (lambda () (%keep-in-file! who v keep) (git-mode:refresh-repository repository)))))

(commands:define-command (keep-current)
  "Keeps, in the file, the side of the conflict that the diff line at point maps to, as Magit's C-c ^ RET on a hunk."
  (%keep-command! 'git-apply:keep-current (%keep-current 'git-apply:keep-current)))

(commands:define-command (keep-upper)
  "Keeps, in the file, the upper side of the conflict at the diff line's place, or the first after it."
  (%keep-command! 'git-apply:keep-upper (%keeping %upper)))

(commands:define-command (keep-lower)
  "Keeps, in the file, the lower side of the conflict at the diff line's place, or the first after it."
  (%keep-command! 'git-apply:keep-lower (%keeping %lower)))

(commands:define-command (keep-base)
  "Keeps, in the file, the base of the conflict at the diff line's place, or the first after it."
  (%keep-command! 'git-apply:keep-base
    (%keeping (lambda (c) (or (conflicts:conflict-base c) (error 'git-apply:keep-base "No base"))))))

(commands:define-command (keep-all)
  "Keeps, in the file, every side of the conflict at the diff line's place, or the first after it."
  (%keep-command! 'git-apply:keep-all (lambda (b c p) (conflicts:keep-all! b c))))

(define (%unmerged-at? view)
  (let* ([b (views:buffer view)] [s (ui:section-at view)] [f (and s (diff-sections:file-section-of s b))])
    (and f (memq (git-mode:section-side f view) '(unstaged staged))
         (let ([file (diff-sections:file f b)]) (and file (eq? (diff:file-status file) 'unmerged))))))

(commands:define-command (merge-view)
  "On a conflicted file or one of its hunks, visits the file and shows its merge view."
  (let ([v (%git-view 'git-apply:merge-view)])
    (unless (%unmerged-at? v)
      (error 'git-apply:merge-view "Nothing to resolve here"))
    (git-mode:visit-file #f)
    (let ([b (views:buffer (layout:selected-view))])
      (conflicts:mark! b)
      (commands:run conflicts:merge-view))))

(define (%utf8? path) (equal? path (string->utf8 (utf8->string path))))

;; These discards name the file to the file system or to git as a string,
;; which a name that is not UTF-8 does not survive.
(define (%refuse-names! changes)
  (let ([others (remp %utf8?
                  (fold-right
                    (lambda (change paths)
                      (case (%file-change-kind change)
                        [(delete resolve) (cons (%file-change-path-bytes change) paths)]
                        [(rename) (cons* (%file-change-path-bytes change) (%change-original change) paths)]
                        [else paths]))
                    '() changes))])
    (unless (null? others)
      (error 'git-apply:discard-files
             (format "Cannot discard ~a: ~a not UTF-8" (%first-and-more (map utf8->string others))
                     (if (null? (cdr others)) "its name is" "their names are")))))
  (for-each (lambda (change) (when (eq? (%file-change-kind change) 'delete) (%refuse-tilde! (%change-path change)))) changes))

(define (%type-changed? change)
  (let ([entry (%file-change-entry change)])
    (or (eq? (git:entry-index entry) 'type-changed) (eq? (git:entry-worktree entry) 'type-changed))))

;; Leaving out a file no discard fits without a word, as Magit does,
;; looks like a key that did nothing.
(define (%refuse-changes! changes)
  (let ([others (remp %file-change-kind changes)])
    (unless (null? others)
      (let*-values ([(type?) (values (%type-changed? (car others)))]
                    [(alike) (values (filter (lambda (change) (eq? (%type-changed? change) type?)) others))]
                    [(one?) (values (null? (cdr alike)))])
        (error 'git-apply:discard-files
               (format "Cannot discard ~a: ~a" (%first-and-more (map %change-path alike))
                       (if type?
                           (if one? "its type changed" "their types changed")
                           (if one? "it is added with intent to add" "they are added with intent to add"))))))))

;; A diff shows a change of type as two files of one path, the old one
;; removed and the new one added.
(define (%each-once paths)
  (let ([seen (%path-table)])
    (fold-right (lambda (path kept)
                  (if (hashtable-contains? seen path) kept (begin (hashtable-set! seen path #t) (cons path kept))))
                '() paths)))

(define (%discard-files! repository side paths confirm! staged-files)
  (let ([changes (%file-changes repository side (%each-once paths))])
    (%refuse-changes! changes)
    (%refuse-names! changes)
    (let loop ([changes changes]
               [steps (list (cons '(resolve) %resolve-files!) (cons '(resurrect) %resurrect-files!) (cons '(delete) %delete-files!)
                            (cons '(rename) %undo-renames!)
                            (cons '(discard discard-new)
                                  (lambda (repository side changes current confirm!)
                                    (%discard-changes! repository side changes current confirm! staged-files))))])
      (unless (null? steps)
        (let-values ([(asked rest) (partition (lambda (change) (memq (%file-change-kind change) (caar steps))) changes)])
          (unless (null? asked)
            ((cdar steps) repository side asked
              (lambda (left)
                (list-head (%current-changes repository side (append left rest)) (length left)))
              confirm!))
          (loop rest (cdr steps)))))))

(define discard-files
  (case-lambda
    [(repository side paths) (discard-files repository side paths #t)]
    [(repository side paths ask?)
     (unless (git:repository? repository)
       (assertion-violation 'git-apply:discard-files "not a repository" repository))
     (unless (memq side '(staged unstaged untracked))
       (assertion-violation 'git-apply:discard-files "not staged, unstaged or untracked" side))
     (unless (and (list? paths) (for-all (lambda (path) (or (string? path) (bytevector? path))) paths))
       (assertion-violation 'git-apply:discard-files "not a list of paths, strings or bytevectors" paths))
     (unless (boolean? ask?)
       (assertion-violation 'git-apply:discard-files "not a boolean" ask?))
     (%discard-files! repository side (map (lambda (path) (if (string? path) (string->utf8 path) path)) paths)
       (if ask? git-mode:confirm (lambda (action question) (void)))
       (lambda () (git:diff repository '("--cached"))))]))

;; A buffer's diff may hide part of a staged change, as one made with -w
;; does, or start from another revision than HEAD, so the patch reversed
;; is the one the user sees.
(define (%discard-sections! repository b side sections)
  (let ([files (if (eq? side 'staged) (map (lambda (s) (diff-sections:file s b)) sections) '())])
    (%discard-files! repository side (map (lambda (s) (%path-bytes b s)) sections) git-mode:confirm (lambda () files))))

;; As magit-discard-files--discard: a new file changed since it was
;; staged leaves the index and keeps its content; a binary file has no
;; patch to reverse, so it is unstaged, and refused when it also has
;; unstaged changes, which unstaging would mix with the staged one.
;; Files with unstaged changes need their own patch, since --index
;; refuses a file whose worktree differs from its index; Magit checks
;; only the first file, so its one patch fails when a later one has some.
(define (%discard-staged-files! repository changes staged-files)
  (let-values ([(new changed) (partition (lambda (c) (eq? (%file-change-kind c) 'discard-new)) changes)])
    (unless (null? new)
      (let ([paths (map %file-change-path-bytes new)])
        (git:stage repository paths)
        (git:unstage repository paths)))
    (unless (null? changed)
      (let* ([entries (%path-table)] [entry-of (lambda (file) (hashtable-ref entries (diff:file-path-bytes file) #f))]
             [unstaged? (lambda (file) (not (eq? (git:entry-worktree (entry-of file)) 'unmodified)))])
        (for-each (lambda (c) (hashtable-set! entries (%file-change-path-bytes c) (%file-change-entry c))) changed)
        (let*-values ([(binaries patched) (partition diff:file-binary? (filter entry-of (staged-files)))]
                      [(mixed clean) (partition unstaged? patched)])
          (unless (null? clean)
            (git:apply repository (%joined-patch clean) '("--reverse" "--index")))
          (unless (null? mixed)
            (let ([patch (%joined-patch mixed)])
              (git:apply repository patch '("--reverse" "--cached"))
              (git:apply repository patch '("--reverse" "--reject"))))
          (let-values ([(kept unstage) (partition unstaged? binaries)])
            (unless (null? unstage)
              (git:unstage repository (map diff:file-path-bytes unstage)))
            (unless (null? kept)
              (error 'git-apply:discard
                     "Cannot discard staged changes to binary files, which also have unstaged changes.  Unstage instead"))))))))

(define (%joined-patch files)
  (call-with-bytevector-output-port
    (lambda (p) (for-each (lambda (f) (put-bytevector p (diff:file-patch f))) files))))

(define (%has-unstaged? repository file)
  (exists (lambda (f) (equal? (diff:file-path-bytes f) (diff:file-path-bytes file))) (git:diff repository '())))

(define (%apply-discard! repository side file patch)
  (cond
    [(eq? side 'unstaged) (git:apply repository patch '("--reverse"))]
    [(%has-unstaged? repository file)
     (git:apply repository patch '("--reverse" "--cached"))
     (git:apply repository patch '("--reverse" "--reject"))]
    [else (git:apply repository patch '("--reverse" "--index"))]))

;; A path through a file, or a link loop, holds no conflicts, where the
;; open would raise.
(define (%holds-conflicts? view)
  (let-values ([(path line column) (git-mode:worktree-place view)])
    (and (file-exists? path)
         (let ([port (guard (c [(i/o-file-does-not-exist-error? c) #f]) (host-open-regular-file path))])
           (and port
                (pair? (conflicts:document-conflicts (document:from-utf8 (call-with-port port get-bytevector-all)))))))))

(define (%discard! view section)
  (let* ([b (views:buffer view)] [repository (%repository-of view)])
    (git-mode:wait-until-current b)
    (let* ([selection (%selection-of view section)] [side (%selection-side selection)] [kind (%selection-kind selection)]
           [place (and (not section) (%place-of b selection))])
      (git-mode:call-with-failures-reported repository
        (lambda ()
          (cond
            [(eq? side 'committed) (error 'git-apply:discard "Cannot discard committed changes")]
            [(or (eq? kind 'none) (not side)) (error 'git-apply:discard "Cannot apply this, it's not a change")]
            [(memq kind '(list files)) (%discard-sections! repository b side (%selection-sections selection))]
            [(and (eq? kind 'hunks) (null? (cdr (%selection-sections selection)))
                  (diff:file-combined? (diff-sections:file (car (%selection-sections selection)) b))
                  (%holds-conflicts? view))
             (git-mode:confirm (git-mode:confirmation discard) "Discard hunk? ")
             (%keep-in-file! 'git-apply:discard view
               (lambda (b c p)
                 (if p
                     ((%keep-current 'git-apply:discard) b c p)
                     (conflicts:keep! b c
                       (case (ask:multiple-choice "Keep side: "
                               (list (ask:option "o" "ours/upper" 'upper) (ask:option "b" "base" 'base) (ask:option "t" "theirs/lower" 'lower)))
                         [(upper) (%upper c)]
                         [(lower) (%lower c)]
                         [else (or (conflicts:conflict-base c) (error 'git-apply:discard "No base"))])))))]
            [(eq? kind 'hunks)
             (%check-patchable b 'git-apply:discard)
             (%check-context repository b 'git-apply:discard)
             (let* ([sections (%selection-sections selection)] [file (diff-sections:file (car sections) b)]
                    [patch (diff:reverse-hunks-patch file (%hunks-of sections))])
               (git-mode:confirm (git-mode:confirmation discard)
                 (if (= (length sections) 1) "Discard hunk? " (format "Discard ~a hunks from ~a? " (length sections) (diff:file-path file))))
               (%apply-discard! repository side file patch))]
            [(eq? kind 'lines)
             (%check-patchable b 'git-apply:discard)
             (%check-context repository b 'git-apply:discard)
             (let* ([file (%lines-patch-file b selection)]
                    [patch (diff:reverse-lines-patch file (diff-sections:hunk (%selection-hunk selection))
                                                     (%selection-first selection) (%selection-last selection))])
               (git-mode:confirm (git-mode:confirmation discard) "Discard region? ")
               (%apply-discard! repository side file patch))])
          (%changed! view place))))))

(commands:define-command (discard)
  "Discards the files, hunks or lines selected, asking first."
  (%discard! (%git-view 'git-apply:discard) #f))

(define (%selection-patch b selection reverse?)
  (let ([sections (%selection-sections selection)])
    (case (%selection-kind selection)
      [(lines)
       (let ([file (%lines-patch-file b selection)] [hunk (diff-sections:hunk (%selection-hunk selection))])
         ((if reverse? diff:reverse-lines-patch diff:lines-patch) file hunk (%selection-first selection) (%selection-last selection)))]
      [(hunks)
       (let ([file (diff-sections:file (car sections) b)])
         ((if reverse? diff:reverse-hunks-patch diff:hunks-patch) file (%hunks-of sections)))]
      [else (%joined-patch (map (lambda (s) (diff-sections:file s b)) sections))])))

(define (%apply! view section three-way?)
  (let* ([b (views:buffer view)] [repository (%repository-of view)])
    (git-mode:wait-until-current b)
    (let* ([selection (%selection-of view section)] [side (%selection-side selection)] [kind (%selection-kind selection)])
      (git-mode:call-with-failures-reported repository
        (lambda ()
          (cond
            [(or (eq? kind 'none) (not side)) (error 'git-apply:apply "Cannot apply this, it's not a change")]
            [(memq side '(unstaged staged untracked)) (error 'git-apply:apply "Change is already in the working tree")]
            [else
             (%check-patchable b 'git-apply:apply)
             (unless (memq kind '(list files))
               (%check-context repository b 'git-apply:apply))
             (git:apply repository (%selection-patch b selection #f) (if three-way? '("--3way") '()))])
          (%changed! view #f))))))

(commands:define-command (apply [three-way (commands:prefix-argument)])
  "Applies the selected change of a committed diff to the working tree; with C-u, with --3way, which stages the result too."
  (%apply! (%git-view 'git-apply:apply) #f (and three-way #t)))

(define (%reverse-question b selection)
  (let ([sections (%selection-sections selection)])
    (case (%selection-kind selection)
      [(lines) "Reverse region? "]
      [(hunks)
       (if (= (length sections) 1)
           "Reverse hunk? "
           (format "Reverse ~a hunks from ~a? " (length sections) (ui:section-value (ui:section-parent (car sections) b))))]
      [else
       (if (= (length sections) 1)
           (string-append "Reverse " (%quoted (ui:section-value (car sections))) "? ")
           (format "Reverse ~a files? " (length sections)))])))

(define (%reverse! view section three-way?)
  (let* ([b (views:buffer view)] [repository (%repository-of view)])
    (git-mode:wait-until-current b)
    (let* ([selection (%selection-of view section)] [side (%selection-side selection)] [kind (%selection-kind selection)])
      (git-mode:call-with-failures-reported repository
        (lambda ()
          (cond
            [(or (eq? kind 'none) (not side)) (error 'git-apply:reverse "Cannot apply this, it's not a change")]
            [(eq? side 'untracked) (error 'git-apply:reverse "Cannot reverse untracked changes")]
            [(eq? side 'unstaged) (error 'git-apply:reverse "Cannot reverse unstaged changes")]
            [else
             (%check-patchable b 'git-apply:reverse)
             (let-values ([(binaries selection)
                           (if (memq kind '(list files))
                               (let-values ([(binaries rest) (partition (lambda (s) (diff:file-binary? (diff-sections:file s b)))
                                                                        (%selection-sections selection))])
                                 (values binaries (make-%selection side 'files rest #f #f #f)))
                               (values '() selection))])
               (unless (null? (%selection-sections selection))
                 (unless (memq kind '(list files))
                   (%check-context repository b 'git-apply:reverse))
                 (git-mode:confirm (git-mode:confirmation reverse) (%reverse-question b selection))
                 (git:apply repository (%selection-patch b selection #t)
                            (append '("--reverse")
                                    (if three-way? '("--3way") '())
                                    (if (or three-way? (reverse-atomically?)) '() '("--reject")))))
               (unless (null? binaries)
                 (error 'git-apply:reverse "Cannot reverse binary files")))])
          (%changed! view #f))))))

(commands:define-command (reverse [three-way (commands:prefix-argument)])
  "Reverses the selected change of a staged or committed diff in the working tree, asking first; with C-u, with --3way."
  (%reverse! (%git-view 'git-apply:reverse) #f (and three-way #t)))

(define (%clicked-section who)
  (let* ([event (keys:command-event)] [posn (and (keys:event? event) (keys:event-start event))]
         [v (and posn (views:posn-view posn))] [p (and posn (views:posn-point posn))])
    (unless (and v p (views:buffer v) (modes:derived? (modes:major-mode (views:buffer v)) git-mode:mode))
      (error who "no row at the click"))
    (values v (ui:section-at v p))))

(define (%run-on-click! who action)
  (let-values ([(v s) (%clicked-section who)])
    (views:call-with-view v (lambda () (action v s)))))

(commands:define-command (stage-button)
  "Stages the row whose button was clicked."
  (%run-on-click! 'git-apply:stage-button (lambda (v s) (%stage! v s #f))))

(commands:define-command (unstage-button)
  "Unstages the row whose button was clicked."
  (%run-on-click! 'git-apply:unstage-button (lambda (v s) (%unstage! v s))))

(commands:define-command (discard-button)
  "Discards the row whose button was clicked, asking first."
  (%run-on-click! 'git-apply:discard-button (lambda (v s) (%discard! v s))))

(tables:define-table stage-button-keys "Clicks on a row's stage button.")
(tables:define-table unstage-button-keys "Clicks on a row's unstage button.")
(tables:define-table discard-button-keys "Clicks on a row's discard button.")

(define (%button keymap label title)
  (haml (:button.ui-button.git-apply-button ([type "button"] [tabindex "-1"] [title title]
                                             [data-tuna-at (views:keymap-mark keymap)])
          label)))

(define (%row-buttons view section)
  (let ([b (views:buffer view)])
    (and b (modes:derived? (modes:major-mode b) git-mode:mode)
         (memq (ui:section-type section) '(file hunk untracked unstaged staged))
         (let ([side (%side view section)])
           (and (memq side '(untracked unstaged staged))
                (let ([first (if (eq? side 'staged)
                                 (%button unstage-button-keys "−" "Unstage")
                                 (%button stage-button-keys "+" "Stage"))])
                  (haml (:span.git-apply-buttons first (%button discard-button-keys "⟲" "Discard")))))))))

(for-each
  (lambda (keymap command)
    (keys:bind! keymap "<mouse-1>" command)
    (keys:bind! keymap "<mouse-2>" command)
    (keys:bind! keymap "<down-mouse-1>" keys:ignore)
    (keys:bind! keymap "<drag-mouse-1>" keys:ignore)
    (keys:bind! keymap "<drag-mouse-2>" keys:ignore))
  (list stage-button-keys unstage-button-keys discard-button-keys)
  (list stage-button unstage-button discard-button))

(hooks:add! ui:section-heading-adornments %row-buttons)
(for-each (lambda (k) (keys:bind! git-mode:file-section-keys (string-append "C-c ^ " (car k)) (cdr k)))
  (list (cons "RET" keep-current) (cons "a" keep-all) (cons "u" keep-upper) (cons "b" keep-base) (cons "l" keep-lower)))
(keys:bind! git-mode:keymap "e" merge-view)
(keys:bind! git-mode:keymap "s" stage-files)
(keys:bind! git-mode:keymap "u" unstage-files)
(keys:bind! git-mode:keymap "S" stage-all)
(keys:bind! git-mode:keymap "U" unstage-all)
(for-each
  (lambda (keymap)
    (keys:remap! keymap stage-files stage)
    (keys:remap! keymap unstage-files unstage)
    (keys:remap! keymap git-mode:delete-thing discard)
    (keys:bind! keymap "a" apply)
    (keys:bind! keymap "v" reverse))
  (list git-mode:file-section-keys git-mode:change-list-section-keys))
(transient:add! git-mode:dispatch-menu "Applying changes"
  (transient:command "s" "Stage" stage)
  (transient:command "u" "Unstage" unstage)
  (transient:command "k" "Discard" discard)
  (transient:command "S" "Stage all" stage-all)
  (transient:command "U" "Unstage all" unstage-all))
(transient:set-group-depth! git-mode:dispatch-menu "Applying changes" 50)
(tables:set! web:stylesheets 'git-apply "git-apply/git-apply.css")
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list stage-files unstage-files))
(for-each (lambda (command) (tables:set! commands:command-modes command (list git-mode:mode)))
  (list stage unstage discard apply reverse keep-current keep-upper keep-lower keep-base keep-all))
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list stage-button unstage-button discard-button))
