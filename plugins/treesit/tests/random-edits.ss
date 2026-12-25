#!tuna
(import (tuna) (test) (property) (options) (languages) (treesit) (treesit highlight) (tree-sitter) (python) (treesit-test) (treesit-test grammar)
        (treesit-test session) (buffers-test edits))

(define grammar (treesit:grammar-file python:python))
(treesit-test/grammar:build-python! (languages:grammar-commit python:python) grammar)

(define fragments
  (let ([p (open-input-string (treesit-test:sample "sample"))])
    (let loop ([part ""] [parts '()])
      (let ([line (get-line p)])
        (cond
          [(eof-object? line) (reverse (cons part parts))]
          [(string=? line "") (loop "" (cons (string-append part "\n") parts))]
          [else (loop (string-append part line "\n") parts)])))))

(define pieces
  '("x" "(" ")" "[" "]" "{" "}" "'" "\"" "\"\"\"" "\"\"\"\n" "#" "\n" " " ":" "    " "f(" "f\"{" "{a}" "é"))

(define compiled (make-compiled-queries))

(define language (load-language grammar "python"))

;; tree-sitter may read broken text after an edit otherwise than afresh,
;; and then the faces differ too, so each session has a tree of its own
;; that follows the edits, and a case where it does is skipped. So is one
;; where a word in broken text turns from an operator into a name, or back,
;; and tree-changed-ranges, which says what to colour again, leaves it out.
(define-record-type followed
  (sealed #t)
  (fields session (mutable text) (mutable tree) (mutable edit)))

(define (parsed text . edited-tree) (apply parser-parse (make-parser language) (string->utf8 text) edited-tree))

;; node-sexp leaves out the anonymous nodes, such as an operator's name,
;; which take faces too.
(define (shape node)
  (cons* (node-type node) (node-start-byte node) (node-end-byte node) (map shape (node-children node))))

(define (leaves-outside ranges node)
  (define (inside? r)
    (and (<= (car r) (node-end-byte node)) (<= (node-start-byte node) (cdr r))))
  (cond
    [(pair? (node-children node)) (apply append (map (lambda (child) (leaves-outside ranges child)) (node-children node)))]
    [(exists inside? ranges) '()]
    [else (list (shape node))]))

(define (assume-changes-told! edited-tree tree edit-start edit-end)
  (let ([ranges (cons (cons edit-start edit-end)
                      (map (lambda (r) (cons (range-start-byte r) (range-end-byte r))) (tree-changed-ranges edited-tree tree)))])
    (assume (equal? (leaves-outside ranges (tree-root-node edited-tree)) (leaves-outside ranges (tree-root-node tree))))))

(define (byte text i) (bytevector-length (string->utf8 (substring text 0 i))))

(define (point text i)
  (let ([lines (or (memv #\newline (reverse (string->list (substring text 0 i)))) '())])
    (make-point (length (filter (lambda (c) (char=? c #\newline)) lines)) (- (byte text i) (byte text (length lines))))))

(define (text s) (treesit-test/session:text (followed-session s)))

(define (follow-edits! s)
  (let ([old (followed-text s)] [new (text s)] [tree (followed-tree s)])
    (when (or (followed-edit s) (not tree))
      (followed-tree-set! s
        (if tree
            (let*-values ([(start old-end new-end) (apply values (followed-edit s))]
                          [(edited) (values (tree-edit tree (make-input-edit (byte old start) (byte old old-end) (byte new new-end)
                                                              (point old start) (point old old-end) (point new new-end))))]
                          [(tree) (values (parsed new edited))])
              (assume-changes-told! edited tree (byte new start) (byte new new-end))
              tree)
            (parsed new)))
      (followed-text-set! s new)
      (followed-edit-set! s #f))
    (assume (equal? (shape (tree-root-node (parsed new))) (shape (tree-root-node (followed-tree s)))))))

(define (replace! s start end new)
  (let*-values ([(from old-end new-end) (apply values (or (followed-edit s) (list start start start)))]
                [(reach) (max new-end end)])
    (followed-edit-set! s (list (min from start) (+ old-end (- reach new-end)) (+ reach (- (string-length new) (- end start)))))
    (treesit-test/session:replace! (followed-session s) start end new)))

;; No edit touches the first line, so that no string becomes a module's
;; first statement or stops being it: changes.ss has that known fault.
(define first-line "import os\n")

(define (open rest)
  (make-followed
    (treesit-test/session:open grammar (string-append first-line rest) (treesit-test/session:shipped)
      (options:default treesit:excluded-captures) '((#\( . #\)) (#\[ . #\]) (#\{ . #\})) compiled)
    #f #f #f))

(define (text-after-first-line s) (substring (text s) (string-length first-line) (string-length (text s))))

(define (first-and-last-place s) (values (string-length first-line) (string-length (text s))))

(define (after-settling read)
  (lambda (s p)
    (treesit-test/session:settle! (followed-session s))
    (follow-edits! s)
    (read (followed-session s))))

(test "after any edits, the faces and the brackets are those a highlight from nothing gives"
  (parameterize ([property-cases 300])
    (buffers-test/edits:check-edits fragments pieces open text-after-first-line first-and-last-place replace!
      (list (after-settling treesit-test/session:faces) (after-settling treesit-test/session:brackets)) 0)))
