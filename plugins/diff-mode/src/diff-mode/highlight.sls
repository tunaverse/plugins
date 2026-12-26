(library (diff-mode highlight)
  (export make-highlight)
  (import (chezscheme) (document) (diff-mode lines))

  (define (text-lines text)
    (let loop ([i 0] [start 0] [lines '()])
      (cond
        [(fx= i (string-length text)) (reverse (cons (substring text start i) lines))]
        [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring text start i) lines))]
        [else (loop (fx+ i 1) start lines)])))

  (define (make-highlight)
    (lambda (doc faces edits)
      (let ([lines (text-lines (document:text doc 0 (document:length doc)))] [spans '()])
        (define (span! a z kind)
          (when (fx< a z) (set! spans (cons (list a z (list (cons 'face (cdr (assq kind faces))))) spans))))
        (fold-left
          (lambda (start line kind)
            (let ([end (fx+ start (string-length line))])
              (paint-line kind start end (lambda (column) (fx+ start column)) span!)
              (fx+ end 1)))
          0 lines (piece-kinds lines))
        (values (list (list->vector (reverse spans))) #f)))))
